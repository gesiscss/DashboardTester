[Overview](../README.md) | [Setup](setup.md) | [ChatDashboard Settings](prepare-chatdashboard.md) | **Run Simulation** | [Data Validation](validate-run.md)

# Run Simulation

Open [RunningSimulation.R](../RunningSimulation.R) and check `url_set` against the option you chose in [ChatDashboard Settings](prepare-chatdashboard.md).

- **ChatDashboard on a server (recommended).** Use the app’s HTTPS address followed by `?id=`, for example `https://study.example.org/ChatDashboard/?id=`.
- **ChatDashboard on your computer.** Leave the app running in a separate R session and keep the default `http://127.0.0.1:8000/?id=`.

**Generate chats automatically (default).** Leave `generate_chats <- TRUE`. `WhatsR::create_chatlog()` creates a new 500-message TXT file for each participant in `UploadData/<run_id>/`. The default 10 participants cover German, English, French, Spanish and Japanese exports on both Android and iPhone. The runner varies supported clock formats, media markers and individual or group chats. These settings describe the simulated WhatsApp exports. The browser still runs on your computer.

Change `simulate_n_users`, `n_messages` or the setting lists at the top of the script as needed. Use locale tags such as `"de-DE"`. The runner covers each available language and phone combination before repeating one. With the default settings, 68 participants cover all supported export formats once.

**Use your own synthetic chats.** Set `generate_chats <- FALSE` and place your TXT files directly in `UploadData/`. You can create them in advance with `WhatsR::create_chatlog()`. Set `path = "UploadData"`, give each chat a unique `chatname` and vary parameters such as `language`, `os`, `time_format` and `n_messages`.

DashboardTester uses each file once in random order before repeating any files. It ignores subfolders from previous runs.

**Time zones.** The runner cycles through `time_zones` independently of the export language. For generated chats, it uses the same time zone to create the chat and to process it in ChatDashboard. By default, ten participants test Berlin, New York, Tokyo, Kolkata and UTC twice each. To test just one zone, set `time_zones <- "Europe/Berlin"`.

## Optional consent filter

Leave `consent_message <- NA_character_` for the default ChatDashboard setup. To test filtering, use the exact phrase from ChatDashboard’s `app.R` in `RunningSimulation.R`.

```r
# Match the study's consent phrase
consent_message <- "Ich stimme der Datenspende zu."

# One sender per generated chat posts the phrase
n_consent <- 1L
```

Choose 1 or 2 senders for individual or mixed runs. Group-only runs also allow 3. DashboardTester checks how many pseudonyms ChatDashboard offers. If you supply your own TXT files, at least one sender must already have posted the phrase. The runner ignores `n_consent` for these files.

## Start the simulation

Save the script. In the DashboardTester Console, run the following and leave the automated browser untouched.

```r
source("RunningSimulation.R")
```

The runner downloads missing Selenium and browser drivers on first use and reuses the cache. With Firefox Snap, only temporary browser profiles go under `~/snap/firefox/common/DashboardTester`. Your project stays in place.

- If the Selenium port is busy, choose a free `port_set` in the runner. Stopping a run releases the Selenium process it started.
- If you change browsers, set `browser_set` and a matching driver in `version_set`. Set `selenium_version` separately to choose the Selenium Server version.

**Confirmation timeout.** DashboardTester waits up to `confirmation_timeout <- 120` seconds after clicking confirm. This includes preparation and encryption. If you increase `donation_timeout` in ChatDashboard, allow extra time for those steps in DashboardTester.

| Console output | Meaning |
|---|---|
| `saved: TRUE` | ChatDashboard confirmed the save. |
| `saved: FALSE` | The simulation failed before submission or ChatDashboard reported a failure. |
| `saved: NA` | The outcome is unknown. Include any matching file in validation. |

For details, inspect `SimulationResults[[1]]$ServersideMessages`, replacing 1 with the participant number. The runner updates one log in `AnalyzingSimulation/SimulationLogs/` after each participant. Stopping in Positron preserves completed entries. A new run starts a new log.

**Keep the original TXT files in place for validation.** The local log records the selected pseudonym and the start and finish of each session in UTC. Review the selections and the export settings for generated chats.

```r
# Check each simulated participant’s pseudonym and time zone
vapply(SimulationResults, function(x) x$SelectedDonor, "")
vapply(SimulationResults, function(x) x$Setup[["tz"]], "")
if (generate_chats) do.call(rbind, lapply(SimulationResults, function(x) x$Generation))
```

---

[← ChatDashboard Settings](prepare-chatdashboard.md) | [Data Validation →](validate-run.md)
