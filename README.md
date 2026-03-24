# classifier.cds

An R package for AI-powered data classification using Anthropic's Claude API. Built by [Caputi Data Solutions](https://caputidatasolutions.com).

## Features

- **Auto-generate or manually build** classification definitions
- **Mirror ID privacy masking** — sensitive columns are anonymised before the AI sees them, with built-in verification
- **Batch classification** with token usage tracking
- **Interactive Shiny app** with a clean professional interface
- Supports Excel (.xlsx, .xls) and CSV input

## Installation

```r
# Install devtools if you don't have it
install.packages("devtools")

# Install classifier.cds from GitHub
devtools::install_github("caputidatasolutions/classifier.cds")
```

## Quick Start

```r
library(classifier.cds)

# Set your Anthropic API key (get one at console.anthropic.com)
Sys.setenv(ANTHROPIC_API_KEY = "sk-ant-...")

# Launch the Shiny app
run_classifier()
```

## Use Programmatically

```r
library(classifier.cds)
Sys.setenv(ANTHROPIC_API_KEY = "sk-ant-...")

# Load your data
df <- read.csv("my_data.csv")

# Generate definitions automatically
result <- generate_definitions(
  df       = df,
  cols     = c("category", "description", "amount"),
  min_cls  = 3,
  max_cls  = 7,
  context  = "Grant applications at a community foundation",
  guidance = "Classify by grant type and size"
)

# Run classification
classified <- classify_data(
  df          = df,
  cols        = c("category", "description", "amount"),
  definitions = result$definitions,
  batch_size  = 40
)

# Results
head(classified$result)
classified$summary
format_usage(classified$usage)
```

## Mirror ID Privacy

```r
# Build a map for a sensitive column
map <- build_mirror_map(df$organization_name)

# Apply before sending to AI
df_masked <- df
df_masked$organization_name <- apply_mirror(df$organization_name, map)

# Verify the masking worked correctly
original  <- df$organization_name
mirrored  <- df_masked$organization_name
restored  <- reverse_mirror(mirrored, map)

check <- verify_mirror(original, mirrored, restored, col_name = "organization_name")
print(check$summary)
```

## Requirements

- R >= 4.0
- An Anthropic API key ([console.anthropic.com](https://console.anthropic.com))

## Dependencies

`httr`, `jsonlite`, `dplyr`, `readr`, `readxl`, `writexl`, `lubridate`, `shiny`, `shinyjs`, `DT`
