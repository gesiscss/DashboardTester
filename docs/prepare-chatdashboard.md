[Overview](../README.md) | [Setup](setup.md) | **ChatDashboard Settings** | [Run Simulation](run-simulation.md) | [Data Validation](validate-run.md)

# ChatDashboard Settings

DashboardTester runs on your computer in both cases. **We recommend testing against a running server** so you can check that participants can reach the app, sign in and save donations through your study URL. For a first trial, you can run both programs on the same computer.

## Settings for both options

Follow the [ChatDashboard setup](https://github.com/gesiscss/ChatDashboard#readme) to build the browser files and generate an RSA key pair. Place the public key in `EncryptionKey/researcher-public.pem` inside ChatDashboard. Keep the private key on your computer for validation.

In `app.R`, check the following settings and replace `your-test-password` with a password of your choice. DashboardTester checks ChatDashboard’s 12 default donation columns. Keep these settings for the simulation, including the rule that blocks original names and message text.

```r
# Save encrypted donations in Donations/
save_to_server <- TRUE

# Let DashboardTester pass each simulated participant's ID in the URL
use_forwarding <- TRUE
forwarding_parameter <- "id"
forwarding_password <- "your-test-password"
```

With ID forwarding, you do not need to create individual logins for simulated participants.

By default, ChatDashboard keeps messages from all senders. If your study uses a consent phrase, set the same `consent_message` in `app.R` and [RunningSimulation.R](run-simulation.md#optional-consent-filter).

## Option 1. Test against a running server (recommended)

1. Check that the server is running ChatDashboard with the settings above. Open the app’s HTTPS address in your browser to confirm it loads.
2. In [RunningSimulation.R](../RunningSimulation.R), set `url_set` to the app’s address followed by `?id=`. For example, if the app opens at `https://study.example.org/ChatDashboard/`, use the following line.

```r
# DashboardTester adds a different participant ID for each login
url_set <- "https://study.example.org/ChatDashboard/?id="
```

## Option 2. Run both programs on your computer

Open a second R session and set its working directory to the ChatDashboard folder. Start the app in that session and leave it running.

```r
# Serve ChatDashboard locally while DashboardTester runs
shiny::runApp(port = 8000, launch.browser = FALSE)
```

Return to the DashboardTester session. Keep the default `url_set` in [RunningSimulation.R](../RunningSimulation.R) at `http://127.0.0.1:8000/?id=`.

## Set the password in DashboardTester

For either option, run this in the **DashboardTester R console**. Use the same password you entered in `app.R`.

```r
# Set the password for this R session
Sys.setenv(CHATDASHBOARD_FORWARD_PASSWORD = "your-test-password")
```

---

[← Setup](setup.md) | [Run Simulation →](run-simulation.md)
