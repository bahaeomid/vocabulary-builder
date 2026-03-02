# Install required packages for Vocabulary Builder
# Run this script once before running the app for the first time

required_packages <- c("shiny", "xml2", "tidyverse", "stringi", "tools")

# Check and install missing packages
new_packages <- required_packages[!(required_packages %in% installed.packages()[, "Package"])]

if (length(new_packages) > 0) {
  message("Installing missing packages: ", paste(new_packages, collapse = ", "))
  install.packages(new_packages, repos = "https://cloud.r-project.org/")
} else {
  message("All required packages are already installed!")
}

message("\n✓ Dependencies installed successfully!")
message("Now run: shiny::runApp('.')")
