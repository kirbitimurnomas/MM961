# Residue Explorer - ThinTin Toy Traders

An R Shiny app for analysing lubricant residue results.

## Required packages

Install these once in the R console before running the app:

```r
install.packages(c("shiny", "shinydashboard", "ggiraph", "ggplot2", "nortest", "scales"))
```

## How to run

1. Download or clone this repository.
2. Open the project folder in RStudio.
3. Open `app.R` and click **Run App**, or run `shiny::runApp()` in the console.
4. Upload a CSV file, then choose a product and date range.

## Files

| File | Purpose |
|---|---|
| `app.R` | The Shiny app |
| `functions.R` | Functions provided by the client's statistician (unmodified) |
| `www/thin.css` | Branding and accessibility styles |

## Data format

Upload a CSV file with:

- a column named `date` (any of: `YYYY-MM-DD`, `YYYY/MM/DD`, `M/D/YYYY`, `D/M/YYYY`,
  `M-D-YYYY`, `D-M-YYYY`; one format per file). If a file could be read as either
  month/day or day/month, the app assumes month/day and shows a warning.
- one column per product (e.g. `TT101`), containing whole-number results in µg per part.
  Leave the cell empty on days when that product was not made.

The app works with any file in this format, with one or several products, covering any period.
