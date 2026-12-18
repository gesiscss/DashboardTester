[Overview](../README.md) | [Setup](setup.md) | [ChatDashboard Settings](prepare-chatdashboard.md) | [Run Simulation](run-simulation.md) | **Data Validation**

# Data Validation

Copy the private key you created in [ChatDashboard Settings](prepare-chatdashboard.md) to `AnalyzingSimulation/DecryptionKeypair/researcher.private.pem`.

**If ChatDashboard runs on a server**, download this run’s encrypted `.rds` files from `Donations/` into `AnalyzingSimulation/SimulatedDonations/` using SFTP.

**If ChatDashboard runs on your computer** and the two project folders are side by side, run the following in the same R session you used for the [simulation](run-simulation.md).

```r
# Find the encrypted donations in ChatDashboard
files <- list.files(
  path = "../ChatDashboard/Donations",
  pattern = "[.]rds$",
  full.names = TRUE
)

# Keep only files from the current simulation
prefix <- paste0(id_set, "_", run_id, "_")
run_files <- files[startsWith(basename(files), prefix)]

# Copy the files into DashboardTester
destination <- "AnalyzingSimulation/SimulatedDonations"
copied <- file.copy(run_files, destination)

if (!all(copied)) {
  stop("Some donations could not be copied.")
}
```

Run this from the DashboardTester folder and enter the key passphrase if prompted.

```r
# Decrypt and validate the donations
source(
  "AnalyzingSimulation/AnalyzingSimulation.R",
  chdir = TRUE
)
```

The final `TRUE` count should match the number of participants you planned. DashboardTester checks every matching file, including donations without a receipt. It checks for private, missing or unexpected columns and compares the donated rows and values with the original chats.

Open `View(ValidationSummary)` for one row per logged participant. `Saved` keeps the original browser result. A donation with `Saved = NA` can still pass if exactly one file matches and all checks succeed. Missing or multiple donations and conflicts with a reported failure are listed separately. `FileProblems` lists unreadable files and unexpected participant IDs. Unresolved problems stop validation after the summary prints.

In `ColResults[[1]][[1]]`, `ExistingColumns` shows the names in the selection menu’s underlying data. `SavedAs` shows the expected donation names. For example, `Sender_anon` is saved as `Sender`. DashboardTester checks that the values are the selected chat’s pseudonyms. The original `Sender` is blocked, even if selected. A blank mapping (`NA`) means the column cannot be donated under the default settings.

WhatsR reads each original TXT file again using the time zone recorded in the simulation log. For chats generated during the simulation, the log also contains the export language. If you supplied your own TXT files in `UploadData/`, WhatsR detects the export language from each file.

Validation uses the logged consent phrase automatically. It keeps messages from senders who posted the exact phrase, plus system notices, then applies the participant’s row exclusions. Only older logs without this setting need `consent_message` set in the [analysis script](../AnalyzingSimulation/AnalyzingSimulation.R).

DashboardTester checks the participant ID, selected pseudonym, phone platform, automatically detected language and time zone. The parsing time must fall within the logged session. The time zone is required even if `DateTime` was excluded. If donated dates are ambiguous, the affected row numbers and date orders must match the retained timestamps.

Inspect `ColResults[[1]]` for the first participant. `MissingAttributes`, `UnexpectedAttributes` and `MismatchedAttributes` identify metadata errors. Compare `ExpectedDonor` with `DonatedDonor` and `ExpectedTZ` with `DonatedTZ`. Logs created before the simulator recorded pseudonyms require a new run.

The simulator keeps an order column to distinguish identical rows. An incomplete log or a change in column order triggers a warning. If column order is the only difference, `ColumnOrderMatches` is `FALSE` and `Passed` remains `TRUE`.

---

[← Run Simulation](run-simulation.md)
