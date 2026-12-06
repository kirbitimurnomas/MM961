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

A CSV file with a `date` column (MM-DD-YYYY) and one column of results per product, in µg per part. Cells are left empty on days when a product was not made.
