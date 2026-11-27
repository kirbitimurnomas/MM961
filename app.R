library(shiny)
library(ggplot2)

# Statistician's functions - used exactly as provided (flag_points, ad_pvalue)
source("functions.R")

# ---- Constants -------------------------------------------------------------
TEAL <- "#2F7F7B"
CREAM <- "#FFFCF7"          # lightened Cream (see www/styles.css for why)
STATUS_LEVELS <- c("Not flagged", "Flagged, kept", "Flagged, removed")
# Colour-blind-safe (Okabe-Ito) colours AND different shapes, so status is
# never conveyed by colour alone (WCAG 1.4.1). No red/green used.
STATUS_COLOURS <- c("Not flagged" = "#0072B2", "Flagged, kept" = "#D55E00",
                    "Flagged, removed" = "#444444")
STATUS_SHAPES <- c("Not flagged" = 16, "Flagged, kept" = 17, "Flagged, removed" = 4)

# ---- Helpers ---------------------------------------------------------------

# Read a file in the ThinTin format: a date column + one column per product.
# Blank cells (days a product was not made) become NA. Stops with a readable
# message if the file is not in the expected format.
load_data <- function(path) {
  raw <- tryCatch(
    read.csv(path, colClasses = "character", na.strings = c("", "NA", "N/A"),
             strip.white = TRUE, check.names = FALSE, fileEncoding = "UTF-8-BOM"),
    error = function(e) stop("The file could not be read as a CSV file.", call. = FALSE)
  )
  if (ncol(raw) < 2) stop("The file needs a date column and at least one product column.", call. = FALSE)
  if (nrow(raw) < 1) stop("The file has no data rows.", call. = FALSE)

  date_col <- which(tolower(names(raw)) == "date")[1]
  if (is.na(date_col)) date_col <- 1
  dates <- as.Date(raw[[date_col]], optional = TRUE, tryFormats = c("%Y-%m-%d", "%d/%m/%Y", "%Y/%m/%d"))
  if (anyNA(dates)) stop("Some entries in the date column could not be read as dates.", call. = FALSE)

  prod_names <- names(raw)[-date_col]
  prods <- lapply(raw[prod_names], function(x) suppressWarnings(as.numeric(x)))
  for (p in prod_names) {
    bad <- !is.na(raw[[p]]) & is.na(prods[[p]])
    if (any(bad)) stop(sprintf("Column '%s' contains values that are not numbers.", p), call. = FALSE)
  }
  out <- data.frame(date = dates, row = seq_len(nrow(raw)) + 1L, # +1: row 1 of the file is the header
                    as.data.frame(prods, check.names = FALSE), check.names = FALSE)
  attr(out, "products") <- prod_names
  out
}

theme_residue <- function() {
  theme_minimal(base_size = 14) +
    theme(text = element_text(colour = TEAL), axis.text = element_text(colour = TEAL),
          plot.title = element_text(colour = TEAL, face = "bold"),
          plot.subtitle = element_text(colour = TEAL),
          legend.position = "bottom", legend.title = element_blank(),
          panel.grid.minor = element_blank(),
          panel.grid.major = element_line(colour = "#D9E8E7"),
          plot.background = element_rect(fill = CREAM, colour = NA),
          panel.background = element_rect(fill = CREAM, colour = NA),
          legend.background = element_rect(fill = CREAM, colour = NA))
}

# ---- UI --------------------------------------------------------------------
ui <- fluidPage(
  lang = "en",
  title = "Residue Explorer - ThinTin Toy Traders",
  tags$head(
    tags$link(rel = "stylesheet", type = "text/css", href = "styles.css"),
    # Nunito if it can be loaded; the CSS falls back to system fonts otherwise
    tags$link(rel = "stylesheet",
              href = "https://fonts.googleapis.com/css2?family=Nunito:wght@400;700;800&display=swap")
  ),
  tags$header(class = "app-header",
              h1("Residue Explorer"),
              p("Lubricant residue (\u00b5g per part) by product")),
  div(class = "app-body",
    tags$aside(class = "app-sidebar", `aria-label` = "Controls",
      h2("Data and settings"),
      fileInput("file", "Upload data file (CSV)", accept = c(".csv", "text/csv")),
      div(role = "status", `aria-live` = "polite", textOutput("file_msg")),
      selectInput("product", "Product", choices = character(0)),
      dateRangeInput("dates", "Date range", format = "yyyy-mm-dd", weekstart = 1),
      h3("Investigation limits"),
      numericInput("single_threshold", "Single result above (\u00b5g)", value = 140, min = 0, step = 1),
      numericInput("run_threshold", "Run: results above (\u00b5g)", value = 70, min = 0, step = 1),
      numericInput("run_length", "Run: this many results in a row", value = 3, min = 1, step = 1)
    ),
    tags$main(class = "app-main",
      div(class = "panel-box",
        h2("Results over time"),
        uiOutput("msg_main"),
        plotOutput("ts_plot", click = "ts_click", height = "420px"),
        downloadButton("dl_ts", "Download plot as PNG"),
        h3(style = "margin-top:16px;", "Clicked point"),
        p(class = "small-note", "Click a point on the plot to see its date and row. Row 1 of the file is the header line."),
        tableOutput("click_table")
      ),
      div(class = "panel-box",
        h2("Points to investigate"),
        p(class = "small-note", "All points flagged by the limits above. Row numbers refer to the uploaded file (row 1 is the header line)."),
        tableOutput("flag_table"),
        h3(style = "margin-top:16px;", "Keep or remove flagged points"),
        p(class = "small-note", "Tick points, then choose an action. Removed points are left out of the numbers and density plot below."),
        div(class = "scroll-box", uiOutput("pick_ui")),
        actionButton("remove_btn", "Remove ticked points"),
        actionButton("keep_btn", "Keep ticked points")
      ),
      div(class = "panel-box",
        h2("Summary"),
        uiOutput("stats")
      ),
      div(class = "panel-box",
        h2("Density of positive results"),
        plotOutput("dens_plot", height = "360px"),
        downloadButton("dl_dens", "Download plot as PNG")
      )
    )
  )
)

# ---- Server ----------------------------------------------------------------
server <- function(input, output, session) {

  # Load and validate uploaded file ----
  load_result <- reactive({
    req(input$file)
    tryCatch(list(data = load_data(input$file$datapath)),
             error = function(e) list(error = conditionMessage(e)))
  })
  dat <- reactive({
    res <- load_result()
    validate(need(is.null(res$error), res$error))
    res$data
  })

  output$file_msg <- renderText({
    if (is.null(input$file)) return("Upload a CSV file to begin.")
    res <- load_result()
    if (!is.null(res$error)) return(paste("Problem with file:", res$error))
    d <- res$data
    sprintf("Loaded %d rows, %d product(s), %s to %s.", nrow(d), length(attr(d, "products")),
            format(min(d$date)), format(max(d$date)))
  })

  # Decisions about flagged points: set of keys "product|row". Reset on new upload.
  removed <- reactiveVal(character(0))

  observeEvent(dat(), {
    d <- dat()
    removed(character(0))
    updateSelectInput(session, "product", choices = attr(d, "products"))
    updateDateRangeInput(session, "dates", start = min(d$date), end = max(d$date),
                         min = min(d$date), max = max(d$date))
  })

  # Validated limits ----
  limits <- reactive({
    ok <- function(x) !is.null(x) && !is.na(x) && is.finite(x) && x >= 0
    validate(
      need(ok(input$single_threshold) && ok(input$run_threshold),
           "Enter a number (0 or more) for both limits."),
      need(ok(input$run_length) && input$run_length >= 1 && input$run_length == round(input$run_length),
           "The run length must be a whole number, 1 or more.")
    )
    list(single = input$single_threshold, run = input$run_threshold, len = input$run_length)
  })

  # Data for the chosen product and date range ----
  prod_data <- reactive({
    d <- dat()
    req(input$product %in% attr(d, "products"), input$dates)
    lim <- limits()
    validate(need(!anyNA(input$dates) && input$dates[1] <= input$dates[2], "Choose a valid date range."))
    x <- data.frame(date = d$date, row = d$row, value = d[[input$product]])
    x <- x[!is.na(x$value) & x$date >= input$dates[1] & x$date <= input$dates[2], ]
    validate(need(nrow(x) > 0, "This product has no results in the selected date range."))
    x <- x[order(x$date, x$row), ]
    # Runs are counted over the days this product was made, within the date range.
    x$flag <- flag_points(x$value, run_threshold = lim$run, run_length = lim$len,
                          single_threshold = lim$single)
    single <- x$value > lim$single
    in_run <- flag_points(x$value, run_threshold = lim$run, run_length = lim$len,
                          single_threshold = Inf)
    x$reason <- ifelse(single & in_run, "Above single limit and in a run",
                ifelse(single, "Above single limit", ifelse(in_run, "In a run above run threshold", "")))
    x$key <- paste(input$product, x$row, sep = "|")
    x$is_removed <- x$flag & x$key %in% removed()
    x$status <- factor(ifelse(!x$flag, "Not flagged",
                       ifelse(x$is_removed, "Flagged, removed", "Flagged, kept")),
                       levels = STATUS_LEVELS)
    x
  })

  # Time series plot ----
  ts_obj <- reactive({
    x <- prod_data(); lim <- limits()
    ymax <- max(c(x$value, lim$single, lim$run)) * 1.1
    xmin <- min(x$date)
    ggplot(x, aes(date, value)) +
      geom_line(colour = "#8FB8B5", linewidth = 0.5) +
      geom_hline(yintercept = lim$single, linetype = "dashed", colour = TEAL) +
      geom_hline(yintercept = lim$run, linetype = "dotted", colour = TEAL) +
      annotate("text", x = xmin, y = lim$single, hjust = 0, vjust = -0.5, colour = TEAL,
               label = paste0("Single-result limit (", lim$single, ")")) +
      annotate("text", x = xmin, y = lim$run, hjust = 0, vjust = -0.5, colour = TEAL,
               label = paste0("Run threshold (", lim$run, ")")) +
      geom_point(aes(colour = status, shape = status), size = 3) +
      scale_colour_manual(values = STATUS_COLOURS, drop = FALSE) +
      scale_shape_manual(values = STATUS_SHAPES, drop = FALSE) +
      scale_y_continuous(limits = c(0, ymax)) +
      labs(title = paste("Lubricant residue for", input$product),
           subtitle = paste(format(input$dates[1]), "to", format(input$dates[2]),
                            "(days the product was made)"),
           x = "Date", y = "Residue (\u00b5g per part)") +
      theme_residue()
  })
  ts_alt <- reactive({
    x <- prod_data()
    sprintf(paste("Time series of lubricant residue for product %s with %d results from %s to %s.",
                  "%d points are flagged for investigation, of which %d have been removed.",
                  "Dashed line at %s, dotted line at %s."),
            input$product, nrow(x), format(min(x$date)), format(max(x$date)),
            sum(x$flag), sum(x$is_removed), limits()$single, limits()$run)
  })
  output$ts_plot <- renderPlot(ts_obj(), alt = ts_alt, res = 96)

  output$dl_ts <- downloadHandler(
    filename = function() sprintf("%s_residue_over_time_%s_to_%s.png", input$product,
                                  format(input$dates[1]), format(input$dates[2])),
    content = function(file) ggsave(file, ts_obj(), device = "png", width = 9, height = 5.5, dpi = 300)
  )

  # Clicked point ----
  output$click_table <- renderTable({
    req(input$ts_click)
    x <- prod_data()
    hit <- nearPoints(x, input$ts_click, xvar = "date", yvar = "value",
                      threshold = 12, maxpoints = 3)
    validate(need(nrow(hit) > 0, "No point near the click. Try clicking closer to a point."))
    data.frame(Date = format(hit$date), `Row in file` = hit$row, `Result (µg)` = hit$value,
               Status = as.character(hit$status), check.names = FALSE)
  }, align = "l")

  # Flagged points table and decisions ----
  flagged <- reactive({
    x <- prod_data()
    x[x$flag, ]
  })

  output$flag_table <- renderTable({
    f <- flagged()
    validate(need(nrow(f) > 0, "No points are flagged with the current limits and date range."))
    data.frame(Date = format(f$date), `Row in file` = f$row, `Result (µg)` = f$value,
               Reason = f$reason, Decision = ifelse(f$is_removed, "Removed", "Kept"),
               check.names = FALSE)
  }, align = "l")

  output$pick_ui <- renderUI({
    f <- flagged()
    if (nrow(f) == 0) return(p("No flagged points."))
    choices <- setNames(f$key, sprintf("%s (row %d): %d \u00b5g", format(f$date), f$row, as.integer(f$value)))
    checkboxGroupInput("pick", "Flagged points", choices = choices)
  })

  observeEvent(input$remove_btn, {
    removed(union(removed(), intersect(input$pick, flagged()$key)))
    updateCheckboxGroupInput(session, "pick", selected = character(0))
  })
  observeEvent(input$keep_btn, {
    removed(setdiff(removed(), input$pick))
    updateCheckboxGroupInput(session, "pick", selected = character(0))
  })

  # Numbers: zero count, positive count, AD p-value (removed points excluded) ----
  kept_values <- reactive({
    x <- prod_data()
    x$value[!x$is_removed]
  })
  ad_text <- reactive({
    pos <- kept_values(); pos <- pos[pos > 0]
    if (length(pos) < 8) return("Not available (needs at least 8 positive results)")
    p <- tryCatch(ad_pvalue(pos), error = function(e) NA_real_)
    if (is.na(p)) return("Not available (test could not be computed)")
    format(p, digits = 3)
  })
  output$stats <- renderUI({
    x <- prod_data(); v <- kept_values()
    card <- function(num, lbl) div(class = "stat", div(class = "num", num), div(class = "lbl", lbl))
    tagList(
      div(class = "stat-grid",
          card(sum(v == 0), "results with exactly zero residue"),
          card(sum(v > 0), "results with positive residue"),
          card(ad_text(), "Anderson\u2013Darling p-value (positive results)")),
      p(class = "small-note", style = "margin-top:10px;",
        sprintf("Based on %d results in the date range (%d flagged; %d removed and excluded).",
                length(v), sum(x$flag), sum(x$is_removed)))
    )
  })

  # Density plot ----
  dens_obj <- reactive({
    pos <- kept_values(); pos <- pos[pos > 0]
    validate(need(length(pos) >= 2 && length(unique(pos)) >= 2,
                  "At least two different positive results are needed for a density plot."))
    ggplot(data.frame(value = pos), aes(value)) +
      geom_density(fill = "#9CC3E0", colour = "#0072B2", linewidth = 0.8) +
      geom_rug(colour = "#0072B2") +
      coord_cartesian(xlim = c(0, NA)) +
      labs(title = paste("Density of positive residue results for", input$product),
           subtitle = paste0(length(pos), " results, ", format(input$dates[1]), " to ", format(input$dates[2])),
           x = "Residue (\u00b5g per part)", y = "Density") +
      theme_residue()
  })
  dens_alt <- reactive(sprintf("Density plot of the %d positive residue results for product %s.",
                               sum(kept_values() > 0), input$product))
  output$dens_plot <- renderPlot(dens_obj(), alt = dens_alt, res = 96)

  output$dl_dens <- downloadHandler(
    filename = function() sprintf("%s_residue_density_%s_to_%s.png", input$product,
                                  format(input$dates[1]), format(input$dates[2])),
    content = function(file) ggsave(file, dens_obj(), device = "png", width = 9, height = 5, dpi = 300)
  )

  # Message shown above the main plot when nothing has been uploaded yet
  output$msg_main <- renderUI({
    if (is.null(input$file)) p("Upload a data file in the sidebar to see results.")
  })
}

shinyApp(ui, server)
