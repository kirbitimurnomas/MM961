R Shiny app for MM961 that lets analysts upload a lubricant residue file,
pick a product and date range, and see the results needed for reporting.

## Requirements
R with these packages:

```r
install.packages(c("shiny", "ggplot2", "nortest"))
```

## Run the app
From a local copy of this repository:

```r
shiny::runApp()
```

Or directly from GitHub at a specific commit:

```r
shiny::runGitHub("MM961", "kirbitimurnomas")
```

## Files
- `app.R` - the Shiny app
- `functions.R` - the statistician's functions (`flag_points`, `ad_pvalue`), used unmodified
- `www/styles.css` - ThinTin branding and accessibility styling


## Using the app

1. **Upload** a CSV with a `date` column and one column per product (blank cells = product not made that day). A message confirms the file loaded or explains what is wrong.
2. **Choose** a product and a date range (defaults to the full range of the file).
3. **Set the limits** if needed: single result above 140, run level 70, run length 3. Runs are counted over the days the product was made.
4. **Read the results:**
   - Time series: flagged points are orange triangles, others blue circles, removed points grey crosses. Click a point to see its date and row in the file.
   - Flagged-points table: date, row in file, result and reason for every flagged point.
   - Summary: count of zero results, count of positive results and the Anderson-Darling p-value (needs at least 8 positive results).
   - Density plot of positive results.
5. **Keep or remove** flagged points by ticking them and pressing the button. Removed points are excluded from the summary and density plot. Decisions reset on a new upload.
6. **Download** each plot as a PNG with the button underneath it.
