# Sarasota Traffic Accidents — Final Project
Jorge Urbaez | Data Visualization | May 2026

**Read the story:** https://jorgeurbaez.github.io/sarasota-traffic-accidents/public_story.html

---

## Project Files

`public_story.Rmd` — The final public-facing visualization. Knit this file to reproduce the HTML output.

`public_story.html` — The pre-rendered HTML. Open this directly in a browser to view the visualization without running any code.

`visualizations.Rmd` — All chart development and iteration. Contains the full visualization workflow.

`Data cleaning And exploration.R` — Data cleaning, EDA, and AADT processing.

`Part_2_Design_Brief.pdf` — The Part 2 design brief document from Data Viz Final Project.

`data/` — All data files used in the project. See data sources below.

---

## Required R Packages

Run this in R before knitting any file:

```r
install.packages(c("tidyverse", "ggmap", "patchwork", "pdftools", "cleanrmd"))
```

- `tidyverse` — data cleaning, manipulation, and ggplot2 charts
- `ggmap` — pulling and rendering Stadia Maps basemaps
- `patchwork` — combining multiple ggplot charts into one layout
- `pdftools` — reading the FDOT AADT data from PDF
- `cleanrmd` — clean HTML theme used for the final visualization output

---

## Data Sources

**US Accidents dataset**
Download from Kaggle and place `US_Accidents_March23.csv` inside the `data/` folder:
https://www.kaggle.com/datasets/sobhanmoosavi/us-accidents

Dataset paper: https://arxiv.org/abs/1909.09638

**AADT (Traffic Volume)**
Florida Department of Transportation, 2024. Download the PDF from the link below and place it inside the `data/` folder with the filename `1_17_CAADT.pdf`:
https://tdaappsprod.dot.state.fl.us/fto/reports/622UPD_Combined_AADT_Report_2024/1_17_CAADT.pdf

The processed output `caadt_srq.csv` is already included in the `data/` folder so you do not need to re-run the AADT processing step to reproduce the final visualization.

---

## Stadia Maps API Key

The maps in `public_story.Rmd` require a free Stadia Maps API key. Follow this video for setup instructions: https://youtu.be/6jUSyI6x3xg

Once you have your key, set it as an environment variable in R:

```r
Sys.setenv(STADIA_KEY = "your_key_here")
```

Or add it to your `.Renviron` file so it loads automatically.

---

## AI Use

Claude Sonnet 4.6 (Anthropic) was used to assist with cleaning, processing the FDOT AADT data and writing improvements
All visualization code, design decisions, and narrative were produced by the author(Jorge Urbaez).
