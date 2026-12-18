# Function for simulating research participants on an instance of ChatDashboard

# Requires RSelenium. Use synthetic chats and a test instance with donations enabled.

plan_chats <- function(n, n_messages, languages, operating_systems, time_formats,
                       media_excluded, chat_types, time_zones) {
  if (!is.logical(media_excluded) || anyNA(media_excluded) ||
      !all(chat_types %in% c("individual", "group"))) {
    stop("Use TRUE/FALSE for media_excluded and individual/group for chat_types.")
  }

  # WhatsR only generates clocks observed for that locale and platform.
  formats <- read.csv(system.file("extdata", "parser", "TimestampFormats.csv",
                                  package = "WhatsR", mustWork = TRUE),
                      fileEncoding = "UTF-8", colClasses = "character", na.strings = character())
  keep <- nzchar(formats$Format) & formats$Language %in% languages &
    formats$OS %in% operating_systems & formats$TimestampFormat %in% time_formats
  clocks <- formats[keep, c("Language", "OS", "TimestampFormat")]
  names(clocks) <- c("language", "os", "time_format")
  options <- expand.grid(media_excluded = media_excluded, chat_type = chat_types,
                         stringsAsFactors = FALSE)
  cases <- unique(merge(clocks, options, by = NULL))
  if (!nrow(cases)) stop("No supported WhatsR export formats match the requested settings.")
  missing <- setdiff(languages, cases$language)
  if (length(missing)) warning("No matching export format for ", paste(missing, collapse = ", "))

  # Cover each language/OS pair first. Break ties in favour of less-used settings.
  used <- integer(nrow(cases))
  counts <- function(x) ave(used, x, FUN = sum)
  pair <- paste(cases$language, cases$os)
  chosen <- integer(min(n, nrow(cases)))
  for (i in seq_along(chosen)) {
    j <- order(used, counts(pair), counts(cases$language) + counts(cases$os),
               counts(cases$time_format) + counts(cases$media_excluded) + counts(cases$chat_type),
               runif(nrow(cases)))[1L]
    chosen[i] <- j
    used[j] <- used[j] + 1L
  }
  # Repeat the balanced order, moving each export to the next zone on each pass.
  time_zones <- unique(time_zones)
  index <- seq_len(n) - 1L
  position <- index %% length(chosen)
  pass <- index %/% length(chosen)
  plan <- cases[chosen[position + 1L], ]
  plan$tz <- time_zones[(position + pass) %% length(time_zones) + 1L]
  plan$n_messages <- n_messages
  plan$n_chatters <- ifelse(plan$chat_type == "group", 3L, 2L)
  rownames(plan) <- NULL
  plan
}

# Use the same driver manager as RSelenium::rsDriver, with a separate server
# handle so cancellation during the browser connection can release the port.
dashboard_selenium <- function(browser, version, port, selenium_version, check = FALSE, retcommand = FALSE) {
  wdman::selenium(
    port = port, version = selenium_version,
    geckover = if (browser == "firefox") version,
    chromever = if (browser == "chrome") version, phantomver = NULL,
    check = check, retcommand = retcommand, verbose = check,
    selargs = c("-host", "127.0.0.1")
  )
}

prepare_driver <- function(browser, version, port, selenium_version) {
  # An empty cache directory can produce a command with no driver argument.
  resolve <- function(check) {
    cmd <- dashboard_selenium(browser, version, port, selenium_version, check = check, retcommand = TRUE)
    if (!grepl("-Dwebdriver[.](gecko|chrome)[.]driver=", cmd)) {
      stop("Missing ", browser, " driver. Check version_set and the driver cache.")
    }
  }
  tryCatch(resolve(FALSE), error = function(e) {
    message("Checking downloads for Selenium and the ", browser, " driver...")
    resolve(TRUE)
  })
}

start_selenium_server <- function(browser, version, port, selenium_version) {
  # Ubuntu's Firefox Snap has a private /tmp. Only the server and its children
  # need this shared profile location. Restore R's environment immediately.
  if (browser == "firefox" && file.exists("/snap/bin/firefox") &&
      Sys.which("firefox") %in% c("/usr/bin/firefox", "/bin/firefox", "/snap/bin/firefox")) {
    profiles <- path.expand("~/snap/firefox/common/DashboardTester")
    dir.create(profiles, recursive = TRUE, showWarnings = FALSE, mode = "0700")
    if (file.access(profiles, 2) != 0L) stop("Cannot write Firefox profiles in ", profiles)
    previous <- Sys.getenv("TMPDIR", unset = NA_character_)
    on.exit(if (is.na(previous)) Sys.unsetenv("TMPDIR") else Sys.setenv(TMPDIR = previous))
    Sys.setenv(TMPDIR = profiles)
  }
  dashboard_selenium(browser, version, port, selenium_version)
}

check_confirmation_timeout <- function(seconds) {
  if (!is.numeric(seconds) || length(seconds) != 1L || !is.finite(seconds) || seconds <= 0) {
    stop("Set confirmation_timeout to a positive number of seconds.")
  }
}

SimulateChatDashboardParticipant <- function(url = "URL-TO-YOUR-SHINY-APP", # url of the ChatDashboard instance you want to test,
                                             # e.g. https://l.linklyhq.com/l/1kUiI/?id=
                                             id = "SimulatedParticipant", # Name for the simulated participant, will be appended to the /?id= part of the url and used as a username
                                             pw = "password", # Password for accessing the ChatDashboard instance
                                             browser = "firefox", # web driver for simulating participants
                                             version = "latest", # version of web driver to use, needs to match a browser version currently installed on your system
                                             port = 4567L, # port to use for RSelenium session
                                             filePath = "PATH-TO-YOUR-TEST-FILES", # Assigned TXT file, or a folder for a standalone call.
                                             tz = "Europe/Berlin",
                                             confirmation_timeout = 120,
                                             expected_senders = NULL,
                                             selenium_version = "4.0.0-alpha-2"
){
  check_confirmation_timeout(confirmation_timeout)
  # Record the session boundaries in UTC so validation can run in another zone.
  session_time <- function() format(Sys.time(), "%Y-%m-%d %H:%M:%OS3 UTC", tz = "UTC")
  Output <- list(
    Setup = c(url = url, id = id, browser = browser, version = version,
              selenium_version = selenium_version, port = port,
              tz = tz, time_start = session_time()),
    UserActions = character(),
    SelectedDonor = NA_character_,
    SelectedColumns = character(),
    ExcludedRows = integer(),
    ServersideMessages = character(),
    Saved = FALSE
  )

  result <- tryCatch({
    if (dir.exists(filePath)) {
      files <- list.files(filePath, pattern = "[.]txt$", ignore.case = TRUE, full.names = TRUE)
      if (!length(files)) stop("No TXT test chats in ", filePath)
      filePath <- sample(files, 1)
    }
    if (!grepl("[.]txt$", filePath, ignore.case = TRUE)) stop("Expected a TXT test chat.")
    filePath <- normalizePath(filePath, winslash = "/", mustWork = TRUE)
    # Selenium needs an absolute path. Keep chats inside DashboardTester portable in the log.
    project <- paste0(normalizePath(".", winslash = "/"), "/")
    Output$Setup["filePath"] <- if (startsWith(filePath, project)) {
      substring(filePath, nchar(project) + 1L)
    } else filePath

    suspendInterrupts({
      server <- start_selenium_server(browser, version, port, selenium_version)
      on.exit(suspendInterrupts(server$stop()), add = TRUE)
    })
    remDr <- RSelenium::remoteDriver(remoteServerAddr = "127.0.0.1", browserName = browser, port = port)
    on.exit(if (length(remDr$sessionInfo)) try(remDr$close(), silent = TRUE), add = TRUE, after = FALSE)
    for (attempt in 1:6) {
      if (!server$process$is_alive()) stop("Selenium stopped during startup.")
      if (!inherits(try(remDr$getStatus(), silent = TRUE), "try-error")) break
      if (attempt == 6L) stop("Selenium did not respond on port ", port)
      Sys.sleep(1)
    }
    remDr$open(silent = TRUE)
    if (!length(remDr$sessionInfo)) stop("Could not start ", browser)

    # Re-query after redraws. A hidden element can exist before webR is ready.
    elements <- function(css) remDr$findElements("css selector", css)
    wait_for <- function(css, timeout = 30, visible = TRUE, text = NULL,
                         timeout_message = paste("Timed out waiting for", css)) {
      deadline <- Sys.time() + timeout
      repeat {
        ready <- try({
          el <- elements(css)[[1]]
          (is.na(visible) || el$isElementDisplayed()[[1]] == visible) &&
            (is.null(text) || identical(el$getElementAttribute("textContent")[[1]], text))
        }, silent = TRUE)
        if (isTRUE(ready)) return(el)
        if (Sys.time() > deadline) stop(timeout_message)
        Sys.sleep(0.25)
      }
    }
    click <- function(css) wait_for(css)$clickElement()

    #### Simulate Participant Behavior ####
    remDr$navigate(paste0(url, id))
    login <- wait_for("#auth-user_id.shiny-bound-input")
    # Extensions can open welcome tabs while this fresh browser profile starts.
    dashboard_tab <- remDr$getCurrentWindowHandle()[[1]]
    close_startup_tabs <- function() {
      tabs <- unlist(remDr$getWindowHandles(), use.names = FALSE)
      if (!dashboard_tab %in% tabs) stop("ChatDashboard tab is no longer open.")
      for (tab in setdiff(tabs, dashboard_tab)) {
        tryCatch({
          remDr$switchToWindow(tab)
          remDr$closeWindow()
        }, error = function(e) {
          # A welcome tab may already have closed itself.
          if (tab %in% unlist(remDr$getWindowHandles())) stop(e)
        })
      }
      remDr$switchToWindow(dashboard_tab)
    }
    close_startup_tabs()
    login$sendKeysToElement(list(id))
    wait_for("#auth-user_pwd")$sendKeysToElement(list(pw))
    Sys.sleep(2) # Allow Shiny to receive both text inputs before authentication.
    click("#auth-go_auth.shiny-bound-input")
    Sys.sleep(2)
    click("#IntroCheck.shiny-bound-input")
    close_startup_tabs()
    remDr$switchToFrame(wait_for("iframe#workspace[src]"))
    wait_for("#file", visible = NA)$sendKeysToElement(list(filePath))
    wait_for("#tz")
    zone <- wait_for(sprintf("#tz option[value='%s']", tz), visible = NA)
    zone$clickElement()
    if (!isTRUE(zone$isElementSelected()[[1]])) stop("Could not select time zone ", tz)
    click("#submit")
    Output$UserActions <- "File processing button clicked"

    wait_for("#selection_frame .sender-tile, #status.error:not([hidden])", timeout = 180)
    tiles <- elements("#selection_frame .sender-tile")
    if (!length(tiles)) {
      stop("No selectable senders. Check the test chat and consent_message in both projects.")
    }
    if (!is.null(expected_senders) && length(tiles) != expected_senders) {
      stop("Expected ", expected_senders, " consenting senders, found ", length(tiles),
           ". Check consent_message in ChatDashboard.")
    }
    tile <- tiles[[sample.int(length(tiles), 1)]]
    # Read only the pseudonym, not the name alongside it.
    alias <- tile$findChildElement("css selector", "small")$getElementAttribute("textContent")[[1]]
    tile$clickElement()
    if (!identical(tile$getElementAttribute("aria-pressed")[[1]], "true") ||
        !isTRUE(nzchar(alias, keepNA = TRUE))) stop("Could not confirm the selected pseudonym.")
    Output$SelectedDonor <- alias
    Output$UserActions <- c(Output$UserActions, "Random person selected from tiles")
    click("#person_submit")

    # Only populated rows have a selection state. Ignore the loading placeholder.
    cells_css <- "#frame tbody tr[aria-selected] > td:first-child"
    wait_for(cells_css)
    # Read WhatsR field names from the underlying picker, independent of language.
    columns <- function(css = "") {
      unname(vapply(elements(paste0("#show_vars option", css)),
                    function(el) el$getElementAttribute("value")[[1]], ""))
    }
    Output$SelectedColumns <- columns(":checked")
    check_columns <- function(expected) {
      actual <- columns(":checked")
      if (!identical(actual, expected)) {
        stop("Column selection failed. Expected [", paste(expected, collapse = ", "),
             "], selected [", paste(actual, collapse = ", "), "].")
      }
    }

    ##### SELECTING COLUMNS FUNCTION ####
    Column_select <- function() {
      toggle <- "#review button[data-id='show_vars']"
      all_cols <- columns()
      selected <- which(all_cols %in% Output$SelectedColumns)
      candidates <- setdiff(seq_along(all_cols), selected)
      # ChatDashboard marks eligible options in bold. Prefer an order column
      # for row identity, but allow a single eligible column of any kind.
      eligible <- which(all_cols %in% columns("[style*='bold']"))
      if (!length(eligible)) stop("No eligible donation columns in the picker.")
      keep <- intersect(selected, eligible)
      order_cols <- intersect(keep, which(all_cols %in% c("TimeOrder", "DisplayOrder")))
      if (length(order_cols)) keep <- order_cols
      if (!length(keep)) keep <- eligible
      anchor <- keep[sample.int(length(keep), 1L)]
      subset_indices <- function(x) {
        size <- sample.int(length(x) + 1L, 1L) - 1L
        x[sample.int(length(x), size)]
      }
      add <- union(setdiff(anchor, selected), subset_indices(candidates))
      drop <- subset_indices(setdiff(selected, anchor))
      picks <- c(add, drop)
      if (length(picks)) {
        expected <- all_cols[sort(c(setdiff(selected, drop), add))]
        click(toggle)
        items <- "#review .bootstrap-select .dropdown-menu li a"
        wait_for(items)
        if (length(elements(items)) != length(all_cols)) stop("Unexpected column menu")
        for (j in picks) elements(items)[[j]]$clickElement()
        click(toggle)
        check_columns(expected)
        Output$SelectedColumns <<- expected
        wait_for(cells_css)
        Output$UserActions <<- c(Output$UserActions, "Selected Columns")
      }
    }

    ##### SELECTING ROWS FUNCTION ####
    Row_select <- function() {
      pages <- "#frame .dataTables_paginate a.paginate_button:not(.previous):not(.next):not(.current)"
      click_rows_and_remove <- function() {
        wait_for(cells_css)
        cells <- elements(cells_css)
        n <- length(cells)
        if (n < 2L) return(invisible(NULL))
        idx <- sample.int(n, max(1L, floor(n / 3)))
        # The first column holds original chat row numbers even after exclusions.
        row_ids <- function(cells) {
          ids <- vapply(cells, function(el) as.integer(el$getElementAttribute("textContent")[[1]]),
                        integer(1), USE.NAMES = FALSE)
          if (anyNA(ids) || anyDuplicated(ids)) stop("Invalid row IDs in the chat table.")
          ids
        }
        selected_ids <- function() {
          row_ids(elements("#frame tbody tr[aria-selected='true'] > td:first-child"))
        }
        ids <- row_ids(cells[idx])
        for (el in cells[idx]) el$clickElement()
        marked <- selected_ids()
        # A second click would undo a successful selection. Retry only missed rows.
        if (length(marked) < length(ids) && all(marked %in% ids)) {
          for (el in cells[idx[!(ids %in% marked)]]) {
            row <- el$findChildElement("xpath", "..")
            if (identical(row$getElementAttribute("aria-selected")[[1]], "false"))
              row$sendKeysToElement(list(key = "enter"))
          }
          marked <- selected_ids()
        }
        if (!identical(sort(ids), sort(marked))) {
          stop("Row selection failed. Expected [", paste(ids, collapse = ", "),
               "], marked [", paste(marked, collapse = ", "), "].")
        }
        click("#excludeRows:enabled")
        wait_for(cells_css)
        Output$ExcludedRows <<- union(Output$ExcludedRows, ids)
      }

      click_rows_and_remove()
      for (i in seq_len(3L)) {
        links <- elements(pages)
        if (!length(links)) break
        link <- links[[sample.int(length(links), 1)]]
        page <- link$getElementAttribute("textContent")[[1]]
        link$clickElement()
        wait_for("#frame .paginate_button.current", text = page)
        click_rows_and_remove()
      }
      Output$UserActions <<- c(Output$UserActions, "Excluded Rows")
    }

    Row_restore <- function() {
      if (!length(Output$ExcludedRows)) return(invisible(NULL))
      click("#RestoreRows:enabled")
      wait_for(cells_css)
      Output$ExcludedRows <<- integer()
      Output$UserActions <<- c(Output$UserActions, "Restored Rows")
    }

    #### RANDOM ORDER OF SELECTING COLUMNS,ROWS, AND RESTORING THEM. ####
    
    # initial random value to determine next step of participant
    DataSelection <- function(RandVal = sample(100:200,1)) {
      
      while (RandVal >= 100) {
        
        if (RandVal > 166) {
          
          Column_select()
          RandVal <- sample(0:200,1)
          
        }
        
        if (RandVal > 133 && RandVal <= 166) {
          
          Row_select()
          RandVal <- sample(0:200,1)
          
        }
        
        if (RandVal <= 133 && RandVal >= 100) {
          
          Row_restore()
          RandVal <- sample(0:200,1)
          
        }
        
      }
      
    }
    
    # A participant can return from the confirmation dialog and change the selection.
    repeat {
      DataSelection()
      check_columns(Output$SelectedColumns)
      click("#donation:enabled")
      Output$UserActions <- c(Output$UserActions, "Data Donation button clicked")
      wait_for(".sweet-alert.visible button.confirm")
      if (sample(1:200, 1) > 100) break
      click(".sweet-alert.visible button.cancel")
      wait_for(".sweet-overlay", visible = FALSE)
    }

    confirm <- wait_for(".sweet-alert.visible button.confirm")
    # Once the click is sent, losing the connection leaves the outcome unknown.
    Output$Saved <- NA
    confirm$clickElement()
    Output$UserActions <- c(Output$UserActions, "Gave Donation consent")
    # A definite failure reopens review. A timeout keeps it hidden, so a
    # delayed receipt can still arrive within the tester's waiting period.
    outcome <- wait_for(paste("#results:not([hidden]) #receipt:not([hidden]),",
                              "#status.error:not([hidden]) ~ main #review:not([hidden])"),
                        timeout = confirmation_timeout,
                        timeout_message = paste("No receipt within", confirmation_timeout, "seconds."))
    state <- outcome$getElementAttribute("id")[[1]]
    if (identical(state, "review")) {
      Output$Saved <- FALSE
      stop("ChatDashboard reported that the donation was not saved.")
    }
    if (!identical(state, "receipt")) stop("No donation receipt.")
    Output$Saved <- TRUE
    Output
  }, error = function(cond) {
    Output$ServersideMessages <- conditionMessage(cond)
    if (is.na(Output$Saved)) {
      message("Donation unconfirmed for ", id, ". Check the downloaded files during validation.")
    } else {
      message("Simulation failed for ", id, ": ", conditionMessage(cond))
    }
    Output
  })
  result$Setup["time_finish"] <- session_time()
  result
}
