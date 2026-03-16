# NASA Astronomy Picture of the Day — Archive Explorer

An interactive Shiny app for exploring NASA's Astronomy Picture of the Day (APOD) archive from 2007 to 2025.

**[Live Demo →](https://artie.shinyapps.io/nasa_apod/)**

![App Preview](preview.png)

## Features

- **Date range slider** — narrow the archive to any window between 2007 and 2025
- **Word frequency chart** — tracks how often the top 6 title keywords (Nebula, NGC, Galaxy, Moon, Comet, Star) appear per year
- **Keyword filtering** — click any word to filter the image gallery to matching entries
- **Paginated image gallery** — browse 4,000+ APOD images with titles and dates
- **Image detail modal** — click any thumbnail to view the full image and NASA's original description

## Tech Stack

| Tool | Purpose |
|---|---|
| R / Shiny | App framework |
| Plotly | Interactive trend chart |
| tidytext | Tokenizing and filtering title text |
| tidyverse | Data wrangling |
| lubridate | Date handling |

## Data

This project uses the [NASA APOD dataset](https://github.com/rfordatascience/tidytuesday/blob/main/data/2026/2026-01-20/readme.md) from [Tidy Tuesday](https://github.com/rfordatascience/tidytuesday) (2026-01-20). The dataset is loaded directly from GitHub at runtime — no local data file needed.

## Run Locally

```r
# Install dependencies
install.packages(c("shiny", "tidyverse", "lubridate", "tidytext", "plotly"))

# Run the app
shiny::runApp("app.R")
```
