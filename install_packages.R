# Install Required Packages for Market Movers Dashboard
# Run this script before running the app for the first time

cat("Installing required packages for Market Movers Dashboard...\n\n")

# List of required packages
packages <- c(
  "shiny",
  "tidyverse",
  "plotly",
  "DT",
  "rvest",
  "lubridate",
  "bslib",
  "httr",
  "jsonlite",
  "janitor",
  "readr",
  "quantmod",
  "xml2"
)

# Function to check and install packages
install_if_missing <- function(package) {
  if (!require(package, character.only = TRUE, quietly = TRUE)) {
    cat("Installing", package, "...\n")
    install.packages(package, dependencies = TRUE)
    library(package, character.only = TRUE)
    cat(package, "installed successfully!\n\n")
  } else {
    cat(package, "is already installed.\n")
  }
}

# Install all packages
for (pkg in packages) {
  install_if_missing(pkg)
}

cat("\n==============================================\n")
cat("All packages installed successfully!\n")
cat("You can now run the app with: runApp()\n")
cat("==============================================\n")
