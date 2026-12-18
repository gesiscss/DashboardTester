# Run from the DashboardTester folder. Use synthetic TXT chats only.
simulate_n_users <- 10
seed <- NULL  # Use a fresh seed, or enter a previous run's seed to repeat its random choices.
url_set <- "http://127.0.0.1:8000/?id="
filePath_set <- "UploadData"
# Test each generated export combination in every listed time zone before repeating.
time_zones <- c("Europe/Berlin", "America/New_York", "Asia/Tokyo", "Asia/Kolkata", "UTC")

# Set to FALSE to use existing TXT files directly inside filePath_set.
generate_chats <- TRUE
n_messages <- 500
languages <- c("de-DE", "en-US", "fr-FR", "es-ES", "ja-JP")
operating_systems <- c("android", "ios")
time_formats <- c("24h", "ampm")
media_excluded <- c(TRUE, FALSE)
chat_types <- c("individual", "group")

# Match consent_message in ChatDashboard's app.R. NA keeps all senders.
consent_message <- NA_character_
n_consent <- 1L  # Number of senders who post the phrase in each generated chat

# Advanced settings. Each participant gets a unique ID with this prefix.
id_set <- "SimulatedParticipant"
browser_set <- "firefox"
version_set <- "0.37.1"  # Browser driver version, or "latest" for the newest cached version
selenium_version <- "4.0.0-alpha-2"  # Selenium Server version, independent of the browser driver
port_set <- 4567L
confirmation_timeout <- 120  # Seconds from confirmation, including preparation and encryption

library(RSelenium)
source("SimulateChatDashboardParticipant.R")
check_confirmation_timeout(confirmation_timeout)

if (!"tz" %in% names(formals(WhatsR::parse_chat))) {
  stop("Install the WhatsR build with parse_chat(tz = ...) and restart R. See README.md.")
}
if (generate_chats && !"tz" %in% names(formals(WhatsR::create_chatlog))) {
  stop("Install the WhatsR build with create_chatlog(tz = ...) and restart R. See README.md.")
}
if (!is.character(time_zones) || !length(time_zones) ||
    !all(time_zones %in% setdiff(OlsonNames(), "Factory"))) {
  stop("Set time_zones to one or more time zones available in ChatDashboard.")
}
if (length(consent_message) != 1L || !(is.character(consent_message) || identical(consent_message, NA)) ||
    (!is.na(consent_message) && (!nzchar(consent_message) || consent_message != trimws(consent_message) ||
                                grepl("[\r\n]", consent_message)))) {
  stop("Set consent_message to NA or a single line without surrounding spaces.")
}
pw_set <- Sys.getenv("CHATDASHBOARD_FORWARD_PASSWORD")
if (!nzchar(pw_set)) stop("Set CHATDASHBOARD_FORWARD_PASSWORD to the test server's forwarding password.")
if (!grepl("[?&]id=$", url_set)) stop("Include the forwarding parameter ?id= at the end of url_set.")
if (!nzchar(Sys.which("java"))) stop("Install Java and restart R before running the simulation.")
if (!browser_set %in% c("firefox", "chrome")) stop("Choose firefox or chrome.")
if (!is.numeric(simulate_n_users) || length(simulate_n_users) != 1L ||
    !is.finite(simulate_n_users) || simulate_n_users < 1 || simulate_n_users != floor(simulate_n_users)) {
  stop("Set simulate_n_users to a positive whole number.")
}

# Record the seed even when the researcher leaves it to R.
if (is.null(seed)) seed <- sample.int(.Machine$integer.max, 1L)
if (!is.numeric(seed) || length(seed) != 1L || !is.finite(seed) ||
    seed != trunc(seed) || abs(seed) > .Machine$integer.max) {
  stop("Set seed to NULL or a single whole number in R's integer range.")
}
set.seed(seed)

# Assign one chat to each participant before opening any browser.
if (generate_chats) {
  if (!is.numeric(n_messages) || length(n_messages) != 1L || !is.finite(n_messages) ||
      n_messages != floor(n_messages) || n_messages < 1L) {
    stop("Set n_messages to a positive whole number.")
  }
  chat_settings <- plan_chats(simulate_n_users, n_messages, languages, operating_systems,
                              time_formats, media_excluded, chat_types, time_zones)
  participant_zones <- chat_settings$tz
  if (!is.na(consent_message) &&
      (!is.numeric(n_consent) || length(n_consent) != 1L || !is.finite(n_consent) ||
       n_consent != floor(n_consent) || n_consent < 1L || n_consent > min(chat_settings$n_chatters))) {
    stop("Set n_consent to a whole number from 1 to ", min(chat_settings$n_chatters),
         ". Each chat needs at least one selectable sender.")
  }
  chat_settings$n_consent <- if (is.na(consent_message)) 0L else n_consent
} else {
  participant_zones <- rep(time_zones, length.out = simulate_n_users)
  manual_files <- list.files(filePath_set, "[.]txt$", ignore.case = TRUE, full.names = TRUE)
  manual_files <- manual_files[!dir.exists(manual_files)]
  if (!length(manual_files)) stop("Place synthetic TXT chats in ", filePath_set, " before starting.")
  chat_files <- rep(sample(manual_files), length.out = simulate_n_users)
}

# Keep chat generation and browser actions reproducible independently.
if (generate_chats) chat_seeds <- sample.int(.Machine$integer.max, simulate_n_users)
participant_seeds <- sample.int(.Machine$integer.max, simulate_n_users)

SimulationResults <- list()
attr(SimulationResults, "planned") <- simulate_n_users
attr(SimulationResults, "seed") <- seed
attr(SimulationResults, "WhatsR_version") <- as.character(getNamespaceVersion("WhatsR"))
run_id <- format(Sys.time(), "%Y%m%d%H%M%S")
log_path <- file.path("AnalyzingSimulation", "SimulationLogs", paste0("SimulationLog_", run_id, ".rds"))
if (file.exists(log_path)) stop("A simulation log already exists for this run ID.")
if (file.access(dirname(log_path), 2) != 0L) stop("Cannot write to ", dirname(log_path))
pending_log <- paste0(log_path, ".part")
message("Simulation seed ", seed, " with WhatsR ", attr(SimulationResults, "WhatsR_version"))

# Let WhatsR check each export's message requirements before preparing Selenium.
if (generate_chats) {
  chat_dir <- file.path(filePath_set, run_id)
  if (!dir.create(chat_dir, recursive = TRUE)) stop("Cannot create new chat folder ", chat_dir)
  chat_files <- file.path(chat_dir, paste0("Chat_", seq_len(simulate_n_users), ".txt"))
  message("Generating ", simulate_n_users, " test chats in ", chat_dir)
  for (i in seq_len(simulate_n_users)) {
    set.seed(chat_seeds[i])
    settings <- chat_settings[i, ]
    tryCatch(WhatsR::create_chatlog(
      path = chat_dir, chatname = paste0("Chat_", i),
      n_messages = settings$n_messages, n_chatters = settings$n_chatters,
      consent = consent_message, n_consent = settings$n_consent,
      language = settings$language, os = settings$os, time_format = settings$time_format,
      tz = participant_zones[[i]],
      media_excluded = settings$media_excluded,
      chat_type = if (settings$chat_type == "group") "group" else NULL
    ), error = function(e) {
      stop("Chat ", i, " (", settings$language, ", ", settings$os, ", ",
           settings$chat_type, ") failed. ", conditionMessage(e), call. = FALSE)
    })
  }
}

# Check the port without stopping any other service. Prepare missing drivers once per run.
tryCatch(close(serverSocket(port_set)), error = function(e) {
  stop("Selenium port ", port_set, " is unavailable. Choose a free port_set in RunningSimulation.R.")
})
prepare_driver(browser_set, version_set, port_set, selenium_version)
message("Saving progress to ", log_path)

for (i in seq_len(simulate_n_users)) {
  set.seed(participant_seeds[i])
  SimulationResults[[i]] <- SimulateChatDashboardParticipant(
    url = url_set,
    id = paste(id_set, run_id, i, sep = "_"),
    pw = pw_set,
    browser = browser_set,
    version = version_set,
    selenium_version = selenium_version,
    port = port_set,
    filePath = chat_files[i],
    tz = participant_zones[[i]],
    confirmation_timeout = confirmation_timeout,
    expected_senders = if (generate_chats && !is.na(consent_message)) n_consent
  )
  SimulationResults[[i]]$Setup["consent_message"] <- consent_message
  if (generate_chats) SimulationResults[[i]]$Generation <- chat_settings[i, ]

  # Replace the previous log only after the new copy is fully written.
  suspendInterrupts({
    saveRDS(SimulationResults, pending_log)
    if (!file.rename(pending_log, log_path)) stop("Cannot update ", log_path)
  })
  message("Participant ", i, " saved: ", SimulationResults[[i]]$Saved)
}
