# Vocabulary Builder

An R Shiny application for managing and studying vocabulary exported from Notion. The app parses HTML files containing vocabulary lists and provides an interactive interface for browsing, searching, and learning words with definitions, examples, and related terms.

## Features

- **HTML File Import**: Upload vocabulary HTML files exported from Notion or use local files from the `data/` folder
- **Category Filtering**: Browse vocabulary by high-level categories and subcategories
- **Word Navigation**: Search for words or navigate through the list using Next/Previous buttons with progress tracking
- **Detailed Word View**: Each word displays:
  - Category
  - Word (with copy and text-to-speech functionality)
  - Definition(s)
  - Example(s)
  - Related words with external dictionary links
  - Personal commentary (if available)
- **Text-to-Speech**: Pronounce words using browser's speech synthesis
- **Copy to Clipboard**: One-click copy for any word
- **External Dictionary Integration**: Direct links to Merriam-Webster dictionary with fuzzy matching for misspellings
- **Unmatched Comments Tracking**: Alerts when commentary references can't be matched to vocabulary
- **Keep-Alive & Wake Lock**: Prevents app from timing out on mobile devices

## Getting Started

### Prerequisites

- R (version 4.0 or higher recommended)
- RStudio (optional, but recommended)

### Installation

1. Clone or download this repository
2. Open R or RStudio
3. Run the dependency installer:
   ```r
   source("install_dependencies.R")
   ```
   This will automatically install all required packages if not already installed.

### Running the App

Open `app.R` in RStudio and click the "Run App" button, or run from R:

```r
shiny::runApp(".")
```

### Using the App

1. **Upload a File**: Click "Upload Your HTML File" to select an HTML vocabulary file exported from Notion, or place an HTML file in the `data/` folder for automatic loading
2. **Select Category**: Use the dropdown menus to filter by category and subcategory
3. **Browse Words**: Select a word from the dropdown or use Next/Previous buttons
4. **Study**: View definitions, examples, and related words. Click the speaker icon to hear pronunciation, or use the copy button to copy words

## Project Structure

```
Vocabulary Builder/
├── app.R                      # Main Shiny application
├── install_dependencies.R     # Script to install required packages
├── data/                     # Sample HTML vocabulary files
│   └── Vocabulary Builder*.html
├── README.md                 # This file
├── .gitignore                # Git ignore patterns
└── LICENSE                   # MIT License
```

## Tech Stack

- **R** - Programming language
- **Shiny** - Web application framework
- **xml2** - HTML/XML parsing
- **tidyverse** - Data manipulation
- **stringi** - String processing
- **tools** - File utilities

## Data Format

The app expects HTML files exported from Notion with a specific structure:
- Words organized under category headings (H2)
- Each word in a collapsible `<details>` element
- Definitions, examples, and related words as bullet points within each word entry

## License

This project is licensed under the MIT License - see the [LICENSE](LICENSE) file for details.

## Acknowledgments

- Uses Merriam-Webster dictionary for external references
- Built with R Shiny framework
