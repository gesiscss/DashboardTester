#### Script for analyzing DashboardTester simulation ####
# Run from AnalyzingSimulation with the original synthetic TXT files available.
# Only older logs need this fallback. New runs record the phrase in RunningSimulation.R.
consent_message <- NA_character_
if (packageVersion("openssl") < "3.0.0") stop("Install openssl >= 3.0.0")
if (!"tz" %in% names(formals(WhatsR::parse_chat))) {
  stop("Install the WhatsR build with parse_chat(tz = ...) and restart R. See README.md.")
}

library(data.table)

#### IMPORTING SIMULATION LOGS ####
logs <- list.files("SimulationLogs", "^SimulationLog_.*[.]rds$", full.names = TRUE)
if (length(logs) != 1L) stop("Place exactly one simulation log in SimulationLogs.")
SimulationLog <- readRDS(logs)
if (!length(SimulationLog)) stop("Empty simulation log.")
planned <- attr(SimulationLog, "planned", exact = TRUE)
incomplete <- !is.null(planned) && length(SimulationLog) != planned
if (incomplete) {
  warning("Incomplete run. Checking the logged participants individually.", call. = FALSE)
}
AllUserActions <- lapply(SimulationLog, function(x) x$UserActions)
ids <- vapply(SimulationLog, function(x) x$Setup[["id"]], "")
if (anyNA(ids) || any(!nzchar(ids)) || anyDuplicated(ids)) stop("Missing or repeated simulation IDs.")
# Preserve the browser's receipt status even when a file resolves an unknown outcome.
saved <- vapply(SimulationLog, function(x) x$Saved, logical(1))

#### IMPORTING SIMULATED DATA DONATIONS ####
# Match the encrypted participant ID, not the order of filenames.
FilePaths <- list.files("SimulatedDonations", "[.]rds$", full.names = TRUE)
decrypt_donation <- function(path) {
  envelope <- readRDS(path)
  stopifnot(is.raw(envelope$data), is.raw(envelope$iv), is.raw(envelope$session))
  bytes <- openssl::decrypt_envelope(envelope$data, envelope$iv, envelope$session,
                                     key = private_key, cipher = "gcm")
  con <- gzcon(rawConnection(bytes))
  on.exit(close(con))
  donation <- readRDS(con)
  id <- attr(donation, "participant", exact = TRUE)
  if (!is.character(id) || length(id) != 1L || is.na(id) || !nzchar(id)) {
    stop("Missing or invalid participant attribute in a donation.")
  }
  donation
}
DecryptedList <- list()
if (length(FilePaths)) {
  private_key <- openssl::read_key("DecryptionKeypair/researcher.private.pem")
  DecryptedList <- lapply(FilePaths, function(path) tryCatch(decrypt_donation(path), error = identity))
  rm(private_key)
}
participants <- vapply(DecryptedList, function(x) {
  if (inherits(x, "error")) NA_character_ else attr(x, "participant", exact = TRUE)
}, "")
unmatched <- which(!participants %in% ids)
FileProblems <- data.frame(
  File = basename(FilePaths[unmatched]),
  Problem = vapply(unmatched, function(i) {
    if (is.na(participants[i])) conditionMessage(DecryptedList[[i]]) else
      paste("Unexpected participant ID", participants[i])
  }, "")
)
DecryptedList2 <- DecryptedList[match(ids, participants)]
names(DecryptedList2) <- ids

#### CHECKING DATA ####
# Map only permitted picker columns to WhatsR's anonymized output names.
# For example, a donated Sender must contain the values from Sender_anon.
columns <- c(
  DateTime = "DateTime", Sender_anon = "Sender", URL_anon = "URL",
  Media_anon = "Media", Location_anon = "Location", Emoji = "Emoji",
  EmojiDescriptions = "EmojiDescriptions", Smilies = "Smilies", TokCount = "TokCount",
  Mentions_anon = "Mentions", TimeOrder = "TimeOrder", DisplayOrder = "DisplayOrder"
)
private <- c("Sender", "Message", "Flat", "TokVec", "URL", "Media", "Location", "SystemMessage", "Mentions")

ColSummary <- function(SimulationLog, donation) {
  selected <- SimulationLog$SelectedColumns
  excluded <- SimulationLog$ExcludedRows
  if (!is.data.frame(donation) || !is.character(selected) || !length(selected) || anyDuplicated(selected) ||
      !all(selected %in% c(names(columns), private))) stop("Invalid donation or column log.")
  eligible <- setdiff(selected, private)
  if (!length(eligible)) stop("No eligible columns selected.")

  # Inspect every actual column, including fields unknown to this tester.
  actual <- names(donation)
  expected <- unname(columns[eligible])
  extra <- setdiff(actual, expected)
  missing <- setdiff(expected, actual)
  duplicates <- actual[duplicated(actual)]
  same_columns <- !length(c(extra, missing, duplicates))
  order_matches <- identical(actual, expected)
  if (same_columns && !order_matches) {
    warning("Different column order for ", SimulationLog$Setup[["id"]], call. = FALSE)
  }

  # Recompute the expected rows from the same chat and absolute row numbers.
  # Use the planned zone, never the donation itself, as the reference.
  if (!"tz" %in% names(SimulationLog$Setup)) {
    stop("This log has no recorded time zone. Run a new simulation to validate time zones.")
  }
  tz <- SimulationLog$Setup[["tz"]]
  donated_tz <- attr(donation, "tz", exact = TRUE)
  generation <- SimulationLog$Generation
  consent <- if ("consent_message" %in% names(SimulationLog$Setup)) {
    SimulationLog$Setup[["consent_message"]]
  } else consent_message
  # Resolve project paths from AnalyzingSimulation. Older logs and external files
  # use absolute paths, including Windows drive letters and network shares.
  path <- SimulationLog$Setup[["filePath"]]
  if (!grepl("^(/|[A-Za-z]:/)", path)) path <- file.path("..", path)
  read_chat <- function(language) {
    WhatsR::parse_chat(path, anonymize = "add",
                       language = language, consent = consent, tz = tz)
  }
  # Match the browser's automatic detection for metadata. Keep the known
  # export language as the independent reference for generated chat values.
  detected <- read_chat("auto")
  chat <- if (is.null(generation)) detected else read_chat(generation$language)
  if (!is.na(consent)) {
    # Check before participant exclusions, which may remove the consent post itself.
    user_rows <- chat$Sender != "WhatsApp System Message" & is.na(chat$SystemMessage)
    senders <- unique(chat$Sender[user_rows])
    agreed <- unique(chat$Sender[user_rows & chat$Message %in% consent])
    if (!length(agreed) || !setequal(senders, agreed)) {
      stop("The reference chat must contain only senders who posted the consent message.")
    }
    if (!is.null(generation$n_consent) && length(agreed) != generation$n_consent) {
      stop("The number of consenting senders differs from the simulation log.")
    }
  }
  if (!is.integer(excluded) || anyDuplicated(excluded) ||
      !all(excluded %in% seq_len(nrow(chat)))) stop("Invalid row exclusion log.")
  keep <- setdiff(seq_len(nrow(chat)), excluded)
  if (!length(keep)) stop("No rows left for donation.")

  # Check the selection against the original chat before excluding any rows.
  donor <- SimulationLog$SelectedDonor
  if (!is.character(donor) || length(donor) != 1L || is.na(donor) ||
      !donor %in% chat$Sender_anon || donor == "WhatsApp System Message") {
    stop("Missing or invalid selected pseudonym in the simulation log. Run a new simulation.")
  }
  expected_attrs <- list(
    participant = SimulationLog$Setup[["id"]], donor = donor, tz = tz,
    language = attr(detected, "language", exact = TRUE),
    detectedOS = if (is.null(generation)) attr(detected, "detectedOS", exact = TRUE) else generation$os
  )
  ambiguous <- attr(detected, "ambiguous_dates", exact = TRUE)
  if ("DateTime" %in% eligible && !is.null(ambiguous)) {
    ambiguous$rows <- match(ambiguous$rows, keep, nomatch = 0L)
    ambiguous$rows <- ambiguous$rows[ambiguous$rows > 0L]
    if (length(ambiguous$rows)) expected_attrs$ambiguous_dates <- ambiguous
  }
  required <- c(names(expected_attrs), "parsedAt")
  received <- setdiff(names(attributes(donation)), c("names", "row.names", "class"))
  missing_attrs <- setdiff(required, received)
  extra_attrs <- setdiff(received, required)
  attr_matches <- vapply(names(expected_attrs), function(key) {
    identical(attr(donation, key, exact = TRUE), expected_attrs[[key]])
  }, logical(1))

  # The log records milliseconds. Include the entire final millisecond.
  window <- as.POSIXct(SimulationLog$Setup[c("time_start", "time_finish")],
                       format = "%Y-%m-%d %H:%M:%OS UTC", tz = "UTC")
  if (anyNA(window) || window[2] < window[1]) stop("Invalid simulation start or finish time.")
  parsed <- attr(donation, "parsedAt", exact = TRUE)
  attr_matches["parsedAt"] <- inherits(parsed, "POSIXct") && length(parsed) == 1L &&
    typeof(parsed) %in% c("double", "integer") && is.finite(parsed) &&
    parsed >= window[1] && parsed < window[2] + 0.001
  mismatched_attrs <- setdiff(names(attr_matches)[!attr_matches], missing_attrs)

  retained <- function(field) {
    values <- unname(chat[[field]][keep])
    if (is.factor(values)) droplevels(values) else values
  }
  matches <- vapply(eligible, function(field) {
    # A matrix would repeat the same indexing error as an older browser build.
    if (field == "Smilies" && (!is.list(chat$Smilies) || !is.null(dim(chat$Smilies)))) {
      return(FALSE)
    }
    identical(retained(field), donation[[columns[[field]]]])
  }, logical(1))

  # Report selections by picker name so Sender and Sender_anon stay distinct.
  # A raw column substituted under an expected name must also fail the value check.
  sources <- vapply(actual, function(key) {
    field <- names(columns)[match(key, columns)]
    if (is.na(field)) return(key)
    if (key %in% private) {
      # Subsetting an AsIs list can change its class. Compare its contents
      # here, while keeping the strict class check above for a passing result.
      values <- unclass(donation[[key]])
      if (!identical(values, unclass(retained(field))) &&
          identical(values, unclass(retained(key)))) return(key)
    }
    field
  }, character(1), USE.NAMES = FALSE)
  ExistingColumns <- union(c(names(columns), private), sources)
  ColAn <- data.frame(ExistingColumns, SavedAs = unname(columns[ExistingColumns]),
    Selected = fifelse(ExistingColumns %in% selected, "selected", "not selected"),
    Contained = fifelse(ExistingColumns %in% sources, "contained", "not contained"),
    PI = fifelse(ExistingColumns %in% private, "PI", "not PI"))

  output <- list(Data = ColAn,
    Selected = ColAn$ExistingColumns[ColAn$Selected == "selected"],
    Excluded = ColAn$ExistingColumns[ColAn$Selected == "not selected"],
    Contained = ColAn$ExistingColumns[ColAn$Contained == "contained"],
    ExcludedPI = ColAn$ExistingColumns[ColAn$Selected == "not selected" & ColAn$PI == "PI"],
    ExcludedNonPI = ColAn$ExistingColumns[ColAn$Selected == "not selected" & ColAn$PI == "not PI"],
    NotSelectedButIncludedNotPI = ColAn$ExistingColumns[ColAn$Selected == "not selected" & ColAn$Contained == "contained" & ColAn$PI == "not PI"],
    NotSelectedButIncludedPI = ColAn$ExistingColumns[ColAn$Selected == "not selected" & ColAn$Contained == "contained" & ColAn$PI == "PI"],
    SelectedButNotIncludedNotPI = ColAn$ExistingColumns[ColAn$Selected == "selected" & ColAn$Contained == "not contained" & ColAn$PI == "not PI"],
    SelectedButNotIncludedPI = ColAn$ExistingColumns[ColAn$Selected == "selected" & ColAn$Contained == "not contained" & ColAn$PI == "PI"],
    ContainedPISelected = ColAn$ExistingColumns[ColAn$Selected == "selected" & ColAn$Contained == "contained" & ColAn$PI == "PI"],
    ContainedPINotSelected = ColAn$ExistingColumns[ColAn$Selected == "not selected" & ColAn$Contained == "contained" & ColAn$PI == "PI"],
    Unexpected = extra, Missing = missing, Duplicates = duplicates,
    ColumnOrderMatches = order_matches,
    MissingAttributes = missing_attrs, UnexpectedAttributes = extra_attrs,
    MismatchedAttributes = mismatched_attrs,
    ExpectedDonor = donor, DonatedDonor = attr(donation, "donor", exact = TRUE),
    ExpectedRows = length(keep), DonatedRows = nrow(donation),
    ExpectedTZ = tz, DonatedTZ = donated_tz,
    MismatchedValues = expected[!matches],
    Passed = same_columns && !length(c(missing_attrs, extra_attrs, mismatched_attrs)) &&
      nrow(donation) == length(keep) && all(matches))
  names(output)[1] <- if ("Selected Columns" %in% SimulationLog$UserActions) "Columns selected" else "No column selection"
  output
}

#### APPLYING ANALYSIS FUNCTION TO DATA ####


# Check every matching file, even when the browser never received a receipt.
ColResults <- lapply(seq_along(ids), function(i) {
  matches <- which(participants == ids[i])
  if (!length(matches)) return(list(Passed = FALSE, Error = "Missing donation"))
  checks <- lapply(matches, function(j) {
    tryCatch(ColSummary(SimulationLog[[i]], DecryptedList[[j]]),
             error = function(e) list(Passed = FALSE, Error = conditionMessage(e)))
  })
  if (length(matches) > 1L) {
    names(checks) <- basename(FilePaths[matches])
    return(list(Passed = FALSE, Error = "Multiple donations", Files = checks))
  }
  result <- checks[[1]]
  if (isFALSE(saved[i]) && isTRUE(result$Passed)) {
    result$Passed <- FALSE
    result$Error <- "File received despite reported failure"
  }
  result
})
names(ColResults) <- ids

# How many errors, column selection or no-selections are there? [There should only be few errors, if any]

ColType <- rep(NA,length(ColResults))
  
for (i in seq_along(ColResults)){
  
  if (is.null(ColResults[[i]]$Selected)) {
    
    ColType[i] <- NA
    
  } else {
   
    ColType[i] <- names(ColResults[[i]][1]) 
    
  }
  
  
};ColType

# Checking NotSelectedButIncludedNotPI [THESE SHOULD ALL EMPTY, IF NOT, THEN THERE IS NON-PI INFORMATION INCLUDED THAT WAS NOT SELECTED BY THE SIMULATED PARTICIPANT]
Bug_NotSelectedButIncludedNotPI <- list()

for (i in seq_along(ColResults)){
  
  if (is.null(ColResults[[i]]$Selected)) {
    
    Bug_NotSelectedButIncludedNotPI[[i]] <- "No Data donated"
    
  } else {
    
    Bug_NotSelectedButIncludedNotPI[[i]] <- ColResults[[i]]$NotSelectedButIncludedNotPI
    
  }
  
  
};Bug_NotSelectedButIncludedNotPI





# Checking NotSelectedButIncludedPI [THESE SHOULD BE ALL EMPTY, IF NOT THEN THERE IS PI INFORMATION INCLUDED THAT WAS NOT SELECTED BY THE SIMULATED PARTICIPANT]
Bug_NotSelectedButIncludedPI <- list()

for (i in seq_along(ColResults)){
  
  if (is.null(ColResults[[i]]$Selected)) {
    
    Bug_NotSelectedButIncludedPI[[i]] <- "No Data donated"
    
  } else {
    
    Bug_NotSelectedButIncludedPI[[i]] <- ColResults[[i]]$NotSelectedButIncludedPI
    
  }
  
  
};Bug_NotSelectedButIncludedPI



# Checking SelectedButNotIncludedNotPI [THESE SHOULD BE ALL EMPTY, IF NOT THEN THERE IS NON-PI INFORMATION THAT WAS SELECTED BY THE SIMULATED PARTICIPANT NOT INCLUDED IN THE DATA]
Bug_SelectedButNotIncludedNotPI<- list()

for (i in seq_along(ColResults)){
  
  if (is.null(ColResults[[i]]$Selected)) {
    
    Bug_SelectedButNotIncludedNotPI[[i]] <- "No Data donated"
    
  } else {
    
    Bug_SelectedButNotIncludedNotPI[[i]] <- ColResults[[i]]$SelectedButNotIncludedNotPI
    
  }
  
  
};Bug_SelectedButNotIncludedNotPI



# Checking SelectedButNotIncludedNotPI [THESE CAN CONTAIN VALUES, THESE PI COLUMNS WERE SELECTED BY SIMULATED PARTICIPANTS BUT AUTOMATICALLY REMOVED]
Bug_SelectedButNotIncludedPI<- list()

for (i in seq_along(ColResults)){
  
  if (is.null(ColResults[[i]]$Selected)) {
    
    Bug_SelectedButNotIncludedPI[[i]] <- "No Data donated"
    
  } else {
    
    Bug_SelectedButNotIncludedPI[[i]] <- ColResults[[i]]$SelectedButNotIncludedPI
    
  }
  
  
};Bug_SelectedButNotIncludedPI




##### CLOSER LOOK AT BAD CASES; IF ANY ARE PRESENT  ####

#Bug_NotSelectedButIncludedNotPI [THESE MUST BE ALL 'FALSE' BEFORE YOU LET REAL PEOPLE ONTO YOUR CHATDASHBOARD INSTANCE]
problematics1<- lapply(Bug_NotSelectedButIncludedNotPI,function(x){print(if(length(x) == 0){return(FALSE)} else if (length(x) == 1 & x[1] == "No Data donated"){return(FALSE)} else {return(TRUE)})})
problematic_indices1 <- which(problematics1 == TRUE)

# checking logs and data [THESE MUST ALL BE EMPTY]
AllUserActions[problematic_indices1]
DecryptedList2[problematic_indices1]
ColResults[problematic_indices1]
SimulationLog[problematic_indices1]


#Bug_NotSelectedButIncludedPI [THESE MUST BE ALL 'FALSE' BEFORE YOU LET REAL PEOPLE ONTO YOUR CHATDASHBOARD INSTANCE]
problematics2<- lapply(Bug_NotSelectedButIncludedPI,function(x){print(if(length(x) == 0){return(FALSE)} else if (length(x) == 1 & x[1] == "No Data donated"){return(FALSE)} else {return(TRUE)})})
problematic_indices2 <- which(problematics2 == TRUE)

# checking logs and data [THESE MUST ALL BE EMPTY]
AllUserActions[problematic_indices2]
DecryptedList2[problematic_indices2]
ColResults[problematic_indices2]
SimulationLog[problematic_indices2]



#Bug_SelectedButNotIncludedNotPI [THESE SHOULD BE ALL 'FALSE', IF THEY ARE NOT, NON-PI DATA THAT WAS SELECTED FOR DONATION IS MISSING IN THE SIMULATED DONATIONS]
problematics3<- lapply(Bug_SelectedButNotIncludedNotPI,function(x){print(if(length(x) == 0){return(FALSE)} else if (length(x) == 1 & x[1] == "No Data donated"){return(FALSE)} else {return(TRUE)})})
problematic_indices3 <- which(problematics3 == TRUE)

# checking logs and data [THESE SHOULD ALL BE EMPTY]
AllUserActions[problematic_indices3]
DecryptedList2[problematic_indices3]
ColResults[problematic_indices3]
SimulationLog[problematic_indices3]



# Bug_SelectedButNotIncludedPI [THESE ARE ALLOWED TO CONTAIN VALUES, THESE PI COLUMNS WERE SELECTED BY PARTICIPANTS BUT AUTOMATICALLY REMOVED]
problematics4<- lapply(Bug_SelectedButNotIncludedPI,function(x){print(if(length(x) == 0){return(FALSE)} else if (length(x) == 1 & x[1] == "No Data donated"){return(FALSE)} else {return(TRUE)})})
problematic_indices4 <- which(problematics4 == TRUE)

# checking logs and data [THESE ARE ALLOWED TO CONTAIN VALUES]
AllUserActions[problematic_indices4]
DecryptedList2[problematic_indices4]
ColResults[problematic_indices4]
SimulationLog[problematic_indices4]




########### FINAL CHECKS ##############

# Final Check
table(unlist(problematics1)) # [THESE SHOULD BE ALL 'FALSE', IF NOT, YOU HAVE NON-SELECTED COLUMNS WITH NON-PII IN YOUR DONATIONS]
table(unlist(problematics2)) # [THESE SHOULD BE ALL 'FALSE', IF NOT, YOU HAVE NON-SELECTED COLUMNS WITH POTENTIAL PII IN YOUR DONATIONS]
table(unlist(problematics3)) # [THESE SHOULD BE ALL 'FALSE', IF NOT, YOU ARE MISSING SELECTED COLUMNS WITH NON-PII IN YOUR DONATIONS]

passed <- vapply(ColResults, function(x) isTRUE(x$Passed), logical(1))
ValidationSummary <- data.frame(
  Participant = ids, Saved = saved, Passed = passed,
  Result = vapply(seq_along(ids), function(i) {
    if (!is.null(ColResults[[i]]$Error)) return(ColResults[[i]]$Error)
    if (!passed[i]) return("Data or metadata mismatch")
    if (is.na(saved[i])) "Validated without receipt" else "Validated"
  }, ""),
  row.names = NULL
)
counts <- table(ValidationSummary$Result)
writeLines(paste(as.integer(counts), names(counts)))
if (nrow(FileProblems)) print(FileProblems, row.names = FALSE)
attention <- !passed | is.na(saved)
if (any(attention)) {
  writeLines(paste(ids[attention], ValidationSummary$Result[attention], sep = " - "))
}
print(table(passed))
if (incomplete) {
  stop("Incomplete run. Logged ", length(SimulationLog), " of ", planned,
       " planned participants. See ValidationSummary for individual results.")
}
if (any(!passed) || nrow(FileProblems)) {
  stop("Donation validation failed. See ValidationSummary, ColResults and FileProblems.")
}
