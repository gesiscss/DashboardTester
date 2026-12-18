[Overview](../README.md) | **Setup** | [ChatDashboard Settings](prepare-chatdashboard.md) | [Run Simulation](run-simulation.md) | [Data Validation](validate-run.md)

# Setup

Install [R 4.3 or later](https://cran.r-project.org/) and [Firefox](https://www.firefox.com/). DashboardTester uses Java to run Selenium, which controls Firefox during the simulation.

## Install the requirements

**Windows.** If Java is missing, install the [Eclipse Temurin JRE](https://adoptium.net/temurin/releases/?os=windows&package=jre). Keep the [option to add Java to PATH](https://adoptium.net/installation/windows/) selected so R can find it. Restart Positron after installing Java. Skip the terminal commands below. If R needs to compile a package from source, install the [Rtools version for your R release](https://cran.r-project.org/bin/windows/Rtools/).

**Ubuntu and Debian only.** Install Java and these system libraries in a terminal first. Use the same repository for R and `r-base-dev`.

```sh
# Refresh the package index
sudo apt update

# Install Java and the libraries needed to build R packages from source
sudo apt install --no-install-recommends \
  default-jre-headless r-base-dev build-essential pkg-config \
  libcurl4-openssl-dev libssl-dev libxml2-dev libicu-dev libuv1-dev zlib1g-dev \
  libfontconfig-dev libfreetype-dev libharfbuzz-dev libfribidi-dev \
  libpng-dev libtiff-dev libjpeg-dev libwebp-dev
```

**All systems.** Open the DashboardTester folder in Positron. Set R’s working directory to the folder containing [RunningSimulation.R](../RunningSimulation.R). Start both the simulation and the analysis from this folder.

DashboardTester requires **WhatsR 1.1.1 or later** and **openssl 3.0.0 or later**.

Run this block in the R console. R installs only missing packages and their required dependencies.

```r
# Packages for running and validating the simulation
packages <- c("RSelenium", "data.table", "openssl", "WhatsR")

# Install only the packages missing from your R library
installed <- rownames(installed.packages())
missing_packages <- setdiff(packages, installed)

if (length(missing_packages) > 0) {
  install.packages(missing_packages)
}
```

## Check the installation

Restart R and run this check in the R console. Each line should return `TRUE`.

```r
# Check that R can find Java and load the simulation packages
nzchar(Sys.which("java"))
requireNamespace("RSelenium", quietly = TRUE)
requireNamespace("data.table", quietly = TRUE)

# Check support for encrypted donations and time zones
packageVersion("openssl") >= "3.0.0"
packageVersion("WhatsR") >= "1.1.1"
```

The installation block leaves existing versions in place. If either of the last two checks returns `FALSE`, update only the affected package.

- **openssl.** Run `install.packages("openssl")`.
- **WhatsR.** Run `install.packages("WhatsR")`.

Restart R after an update and repeat the checks.

---

[← Overview](../README.md) | [ChatDashboard Settings →](prepare-chatdashboard.md)
