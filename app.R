

source("functions.R")
library(nortest)  
library(ggplot2)

 # dat <- read.csv("thintin_site_A.csv")
 # dat$date <- as.Date(dat$date)
 # dat$row <- seq_len(nrow(dat)) + 1   # spreadsheet row number
# 
# #first
# tt101 <- dat[!is.na(dat$TT101), c("date", "TT101", "row")]
# head(tt101)
# 
# tt101$flagged <- flag_points(tt101$TT101)
# 
# summary(tt101$TT101)
# sum(tt101$flagged)  
# 
# tt101[tt101$flagged, ]
# 
# #second
# tt204 <- dat[!is.na(dat$TT204), c("date", "TT204", "row")]
# head(tt204)
# 
# tt204$flagged <- flag_points(tt204$TT204)
# 
# summary(tt204$TT204)
# sum(tt204$flagged)  
# 
# tt204[tt204$flagged, ]
# 
# 
# #third
# tt317 <- dat[!is.na(dat$TT317), c("date", "TT317", "row")]
# 
# tt317$flagged <- flag_points(tt317$TT317)
# 
# summary(tt317$TT317)
# sum(tt317$flagged)  
# 
# tt317[tt317$flagged, ]



#untuk fungsi ganti harcoded di atas dan memanggil function.r
## fungsi bantu: ambil hasil satu produk (tanpa cell kosong), lalu tandai titik pakai flag_points
prep_product <- function(dat, product,  run_threshold = 70,
                         run_length = 3,
                         single_threshold = 140) {
  out <- dat[!is.na(dat[[product]]), c("date", product, "row")]
  out$flagged <- flag_points(out[[product]],
                             run_threshold = run_threshold,
                             run_length = run_length,
                             single_threshold = single_threshold)
  out
}

# sum(prep_product(dat, "TT101")$flagged)                          # 9
# sum(prep_product(dat, "TT204")$flagged)                          # 1
# sum(prep_product(dat, "TT317")$flagged)                          # 0


#the static plot check
# library(ggplot2)
# out <- prep_product(dat, "TT317")
# out$status <- factor(out$flagged,
#                      levels = c(FALSE, TRUE),
#                      labels = c("OK", "Investigate"))
# 
# ggplot(out, aes(x = date, y = TT317)) +
#   geom_hline(yintercept = 70, linetype = "dashed") +
#   geom_hline(yintercept = 140, linetype = "dashed") +
#   geom_line() +
#   geom_point(aes(colour = status, shape = status)) +
#   scale_colour_manual(
#     values = c("OK" = "#0072B2", "Investigate" = "#D55E00"),
#     drop = FALSE
#   ) +
#   scale_shape_manual(
#     values = c("OK" = 16, "Investigate" = 17),
#     drop = FALSE
#   ) +
#   labs(colour = "Status", shape = "Status")




#SHINY
library(shiny)
library(shinydashboard)
library(ggiraph)


#UI FLUIDPAGE
# ui <- fluidPage(
#   fileInput("file", "Upload CSV", accept = ".csv"),
#   uiOutput("product_ui"),
#   uiOutput("date_ui"),
#   numericInput("run_threshold", "Run threshold (µg)", value = 70, min = 0, step = 1),
#   numericInput("run_length", "Run length (results in a row)", value = 3, min = 0, step = 1),
#   numericInput("single_threshold", "Single result limit (µg)", value = 140, min = 0, step = 1),
#   
#   textOutput("which"),
#   tableOutput("clicked_table"),
#   #tableOutput("check"),
#   girafeOutput("plot")
# )


ui <- dashboardPage(
  title = "Residue Explorer - ThinTin Toy Traders" ,   
  dashboardHeader(title = tagList("Residue Explorer", tags$br(), "ThinTin Toy Traders"), titleWidth = 300),
  dashboardSidebar(
    width=300,
    fileInput("file", "Upload CSV", accept = ".csv"),
    uiOutput("product_ui"),
    uiOutput("date_ui"),
    numericInput("run_threshold", "Run threshold (µg)", value = 70, min = 0, step = 1),
    numericInput("run_length", "Run length (results in a row)", value = 3, min = 0, step = 1),
    numericInput("single_threshold", "Single result limit (µg)", value = 140, min = 0, step = 1)
  ),
  dashboardBody(
    tags$head(
      # Google Fonts for Nunito
      tags$link(
        rel = "stylesheet",
        href = "https://fonts.googleapis.com/css2?family=Nunito:wght@400;700&display=swap"
      ),
      #stylesheet
      tags$link(
        rel = "stylesheet",
        type = "text/css",
        href = "thin.css"
      ),
      tags$script(HTML("
        $(function() {
          $('#file').closest('.input-group')
            .find('input[type=text]')
            .attr('tabindex', '-1');
        });
      "))
    ),
    
    
    tags$html(lang = "en"),
    tags$h1("Residue Explorer", class = "sr-only"),
    girafeOutput("plot",  width = "100%", height = "500px"),
    downloadButton("dl_ts", "Download plot (PNG)"),
    uiOutput("pick_ui"), #buat fungsi keyboard friendly     
    tableOutput("clicked_table"),
    textOutput("zero_count"),
    actionButton("remove_btn", "Remove selected"),
    actionButton("restore_btn", "Restore all"),
    h4("This table shows what rows already been deleted by user:"),
    tableOutput("removed_check"), #tabel berisi poin2 yang sudah diremoved
    plotOutput("density"),
    textOutput("ad_p"),
    downloadButton("dl_density", "Download density plot (PNG)")
   
    
  )
  
)


#SERVER
server <- function(input, output, session) {

  #fungsi remove ini akan dipanggil oleh removed react dibawah
  # menyimpan daftar key (produk + nomor baris) yang dihapus user
  removed <- reactiveVal(character(0)) 
  
  #untuk memastikan date yang diinput lewat file formatnya bisa dibaca sesuai ini
  parse_dates <- function(x) {
    x <- trimws(as.character(x))
    x_ne <- x[nzchar(x)]
    fmts <- list(
      list(re = "^\\d{4}-\\d{1,2}-\\d{1,2}$", f = "%Y-%m-%d"),
      list(re = "^\\d{4}/\\d{1,2}/\\d{1,2}$", f = "%Y/%m/%d"),
      list(re = "^\\d{1,2}/\\d{1,2}/\\d{4}$", f = "%m/%d/%Y"),
      list(re = "^\\d{1,2}/\\d{1,2}/\\d{4}$", f = "%d/%m/%Y"),
      list(re = "^\\d{1,2}-\\d{1,2}-\\d{4}$", f = "%m-%d-%Y"),
      list(re = "^\\d{1,2}-\\d{1,2}-\\d{4}$", f = "%d-%m-%Y")
    )
    ok <- Filter(function(m) {
      all(grepl(m$re, x_ne)) && !anyNA(as.Date(x_ne, format = m$f))
    }, fmts)
    if (length(ok) == 0) return(NULL)
    d <- as.Date(x, format = ok[[1]]$f)
    attr(d, "ambiguous") <- length(ok) > 1   # day/month and month/day both fit
    d
  }
  
  
  
  
  #fungsi ini untuk menampung data input awal dari upload file
  # membaca CSV yang diupload, mengubah kolom date, dan menambah nomor baris file
  data_in <- reactive({
    req(input$file)
    
    df <- read.csv(input$file$datapath)   # 1. read the CSV
    #df$date <- as.Date(df$date)           # 2. convert date to class Date
    df$date <- parse_dates(df$date)
    validate(need(!is.null(df$date), "Could not read the dates in the 'date' column."))
    if (isTRUE(attr(df$date, "ambiguous")))
      showNotification("Dates could be month/day or day/month; assuming month/day.",
                       type = "warning", duration = 10)
    
    
    
    
    
    
    df$row <- seq_len(nrow(df)) + 1       # 3. spreadsheet row number
    df                                    # return the data frame
  })
  
  #fungsi lazy hanya bekerja kalau dipanggil dari tombol remove button
  # saat Remove ditekan: simpan key titik yang diklik/di-highlight, lalu kosongkan pilihan di plot
  observeEvent(input$remove_btn, {
    req(input$plot_selected)
    removed(union(removed(), paste(input$product, input$plot_selected))) #menyimpan key value removed ketika di trigger button karena g ada yang dihapus dan g ada yg dikasih label juga
    session$sendCustomMessage("plot_set", character(0)) #Only the selection. Without it, after Remove the point's id can stay in input$plot_selected, so the click table may still show a stale row until you click another point to observed
  })
  
  # saat Restore ditekan: kosongkan daftar hapus sehingga semua data kembali
  observeEvent(input$restore_btn, removed(character(0)))
  
  
  #Fungsi untuk panggil dashboard UI
  # membuat dropdown produk berdasarkan nama kolom di file
  output$product_ui <- renderUI({
    req(data_in())
    products <- setdiff(names(data_in()), c("date", "row"))
    selectInput("product", "Choose a product to analyse", choices = products)
  })
  
  
  #fungsi agar input datenya sesuai di UI
  # membuat input rentang tanggal sesuai tanggal awal dan akhir di file
  output$date_ui <- renderUI({
    req(data_in())
    dateRangeInput("dates", "Date range",
                   start = min(data_in()$date), end = max(data_in()$date),
                   min = min(data_in()$date), max = max(data_in()$date)
  )})
  
  #fungsi agar menghasilkan product data
  # data produk terpilih: buang baris yang dihapus, hitung flag, lalu filter tanggal
  product_data <- reactive({
    req(data_in(), input$product, input$dates,
        input$run_threshold, input$run_length, input$single_threshold)
    
    dat  <- data_in()
    dat$removed <- paste(input$product, dat$row) %in% removed() #key removed dipanggil disini lagi
    kept <- dat[!dat$removed,] #ini menyimpan selain yang ga dihapus 
    

    #untuk dimasukan lagi ke fungsi ini dari kept datanya, jadi datanya ga ada yg dihapus cuman disimpan di key removed aja.
    #disini fungsi prep_product untuk manggil function dan nanti untuk nampilin ke plot hasil analisisnya
    out <- prep_product(kept, input$product,
                        run_threshold    = input$run_threshold,
                        run_length       = input$run_length,
                        single_threshold = input$single_threshold)
    
    out[out$date >= input$dates[1] & out$date <= input$dates[2], ]
  })
  
  #fungsi untuk menghapus data untuk  ts_plot, namun data aslinya test tetap ada
  # mengambil baris yang sudah dihapus (untuk lingkaran abu-abu dan tabel); file asli tidak berubah
  removed_data <- reactive({
    req(data_in(), input$product, input$dates)
    dat <- data_in()
    dat <- dat[paste(input$product, dat$row) %in% removed() &
                 !is.na(dat[[input$product]]), c("date", input$product, "row")]
    dat[dat$date >= input$dates[1] & dat$date <= input$dates[2], ]
  })
  
  
  # keyboard-accessible alternative hanya untuk flagged points yang tertampil di ts plot kalau mau diremove 
  # dropdown flagged points sebagai alternatif keyboard untuk memilih titik
  output$pick_ui <- renderUI({
    out <- product_data()
    f <- out[out$flagged, ]
    selectInput("pick", "Select flagged results (file row)", multiple = TRUE,
                choices = setNames(f$row,
                                   sprintf("Row %d: %s, %s µg",
                                           f$row, format(f$date), f[[input$product]])))
  })
  
  #fungsi agar ketika selectable row mau diremove pake keyboard maka titik di ts plot juga berubah mengikuti
  # pilihan di dropdown ikut di-highlight pada time plot
  observeEvent(input$pick, {
    session$sendCustomMessage("plot_set", as.character(input$pick))
  }, ignoreNULL = FALSE, ignoreInit = TRUE)
  
  
  # fungsi untuk memilih clicked points dan dropdown choices pake keyboard untuk kemudian di removed
  # menggabungkan pilihan klik dan dropdown
  selected <- reactive(unique(c(input$plot_selected, input$pick)))
  
  
  
  #untuk menampilkan tabel ketika plot diklik
  # menampilkan tanggal, nomor baris, dan hasil dari titik yang dipilih di plot
  output$clicked_table <- renderTable({
    req(input$plot_selected)                                  
    out <- product_data()
    out <- out[out$row %in% input$plot_selected, c("date", "row", input$product)]
    out$date <- format(out$date, "%Y-%m-%d")
    out$row <- as.integer(out$row)
    out
  })
  
  #untuk menghitung jumlah zero
  # menghitung jumlah hasil yang tepat nol
  output$zero_count <- renderText({
    req(product_data())
    paste("Results with exactly zero residue:",
          sum(product_data()[[input$product]] == 0))
  })
  
  #untuk menghitung jumlah residue yang lebih dari 0 utk dipake density  dan ad_p
  # mengambil nilai residue > 0 untuk density plot dan AD test
  positive_vals <- reactive({
    req(product_data())
    x <- product_data()[[input$product]]
    x[x > 0]
  })
  
  #untuk menghitung density
  # membuat density plot dari nilai positif (minimal 2 nilai)
  # Reactive that returns the ggplot object
  density_plot <- reactive({
    validate(need(length(positive_vals()) >= 2,
                  "At least 2 positive results are needed for a density plot."))
    ggplot(data.frame(x = positive_vals()), aes(x = x)) +
      geom_density() +
      labs(
        x = paste(input$product, "residue (µg per part)"),
        y = "Density",
        title = paste("Density of positive results for", input$product)
      )
  })
  
  # Render from the reactive
  # menampilkan density plot
  output$density <- renderPlot({
    density_plot()
  })
  
  # Download the same reactive
  # download density plot sebagai PNG
  output$dl_density <- downloadHandler(
    filename = function() paste0("residue_density_", input$product, ".png"),
    content = function(file) {
      ggsave(file, plot = density_plot(), device = "png",
             width = 9, height = 5, dpi = 150)
    }
  )
  
  
  #untuk menghitung nilai AD_P
  # menghitung p-value Anderson-Darling pada nilai positif (minimal 8 nilai)
  output$ad_p <- renderText({
    validate(need(length(positive_vals()) >= 8,
                  "At least 8 positive results are needed for the Anderson-Darling test."))
    p <- tryCatch(ad_pvalue(positive_vals()), error = function(e) 
            {message("AD test error:",conditionMessage(e))
          NA
          }) 
    validate(need(!is.na(p), "The test could not be computed for these values."))
    
    paste("Anderson-Darling p-value:",
          
          if (p < 0.001) signif(p, 3)  else round(p, 3))
  })
  
  #untuk download button ts_plot
  # download time plot sebagai PNG
  output$dl_ts <- downloadHandler(
    filename = function() paste0("residue_", input$product, ".png"),
    content = function(file) {
      ggsave(file, plot = ts_plot(), device = "png", width = 9, height = 5, dpi = 150)
    }
  )
  

  
  #untuk menampilkan plot disini butuh product_data di atas
  # membuat time plot: garis batas, status titik, dan titik yang dihapus
  ts_plot <- reactive({
    req(product_data())
    out <- product_data()
    validate(need(nrow(out) > 0,
                  "No results for this product in this date range."))
    out$status <- factor(out$flagged, levels = c(FALSE, TRUE),
                         labels = c("OK", "Investigate"))
    ggplot(out, aes(x = date, y = .data[[input$product]])) +
      geom_hline(yintercept = input$run_threshold, linetype = "dashed") +
      geom_hline(yintercept = input$single_threshold, linetype = "dashed") +
      geom_line() +
      geom_point_interactive(aes(colour = status, shape = status,
                                 data_id = row,
                                 tooltip = paste0("Date: ", date,
                                                  "\nRow: ", row,
                                                  "\nResult: ", .data[[input$product]]))) +
      scale_colour_manual(values = c("OK" = "#0072B2", "Investigate" = "#D55E00"), drop = FALSE) +
      scale_shape_manual(values = c("OK" = 16, "Investigate" = 17), drop = FALSE) +
      
      labs(x = "Date",
           y = paste(input$product, "residue (µg per part)"),
           title = paste("Lubricant residue for", input$product),
           colour = "Status", shape = "Status")+
      scale_x_date(breaks = scales::breaks_pretty(n = 8)) +
      geom_point(data = removed_data(),
                 aes(x = date, y = .data[[input$product]]),
                 shape = 1, size = 3, colour = "grey40")
  })
  
  #untuk memungkinan plot bisa diklik interaktif dan bisa diremoved
  # menampilkan time plot interaktif; titik bisa dipilih lebih dari satu
  output$plot <- renderGirafe({
    girafe(ggobj = ts_plot(),
    width_svg=9,
    height_svg=5,
    options = list(opts_selection(type = "multiple",
    css = "stroke: #4B0082 ; fill: #4B0082 ; stroke-width: 3px ;")))
  })
  
  #tabel yang berisi tabel dari data yang sudah diremoved
  # menampilkan tabel baris yang sudah dihapus
  output$removed_check <- renderTable({ removed_data() })
  
  
}
  
  


shinyApp(ui, server)