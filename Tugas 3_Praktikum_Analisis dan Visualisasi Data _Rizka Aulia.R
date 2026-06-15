
install.packages("shiny")
install.packages("plotly")
install.packages("DT")
install.packages("dplyr")
install.packages("readxl")

library(shiny)
library(plotly)
library(DT)
library(dplyr)
library(readxl)

# ---- Load Data ----
df <- read_excel("C:/Users/ASUS/Downloads/Data.xlsx")

# Tambahkan kolom index sebagai proxy untuk "waktu/urutan"
df$Index <- seq_len(nrow(df))

# Pisahkan kolom numerik dan kategorik
numeric_cols <- names(df)[sapply(df, is.numeric)]
numeric_cols <- numeric_cols[numeric_cols != "Index"]


# UI
ui <- fluidPage(
  
  titlePanel(
    div(
      h2("🌦 Aplikasi Visualisasi Data Cuaca Interaktif"),
      h5("Dataset: Weather Australia | STSI4204 - Analisis dan Visualisasi Data"),
      style = "background-color: #2c3e50; color: white; padding: 15px; border-radius: 8px; margin-bottom: 20px;"
    )
  ),
  
  sidebarLayout(
    
    # ---- Sidebar ----
    sidebarPanel(
      width = 3,
      
      h4("⚙️ Pengaturan Visualisasi", style = "color: #2c3e50;"),
      hr(),
      
      # Pilih jenis plot
      radioButtons(
        inputId = "plot_type",
        label   = "📊 Pilih Jenis Plot:",
        choices = c(
          "Scatter Plot" = "scatter",
          "Line Plot"    = "line",
          "Bar Plot"     = "bar",
          "Tabel Data"   = "table"
        ),
        selected = "scatter"
      ),
      
      hr(),
      
      # Pilih variabel X
      conditionalPanel(
        condition = "input.plot_type != 'table'",
        selectInput(
          inputId  = "var_x",
          label    = "📌 Variabel Sumbu X:",
          choices  = c("Index (Urutan Data)" = "Index", setNames(numeric_cols, numeric_cols)),
          selected = "Index"
        ),
        
        # Pilih variabel Y
        selectInput(
          inputId  = "var_y",
          label    = "📌 Variabel Sumbu Y:",
          choices  = setNames(numeric_cols, numeric_cols),
          selected = "MaxTemp"
        ),
        
        # Pilih variabel warna (opsional)
        selectInput(
          inputId  = "var_color",
          label    = "🎨 Warnai berdasarkan (opsional):",
          choices  = c("Tidak Ada" = "none", "RainToday", "RainTomorrow"),
          selected = "none"
        )
      ),
      
      # Pengaturan khusus bar plot
      conditionalPanel(
        condition = "input.plot_type == 'bar'",
        selectInput(
          inputId  = "bar_group",
          label    = "📦 Kelompokkan Bar berdasarkan:",
          choices  = c("RainToday", "RainTomorrow"),
          selected = "RainToday"
        )
      ),
      
      hr(),
      
      # Pengaturan tabel
      conditionalPanel(
        condition = "input.plot_type == 'table'",
        checkboxGroupInput(
          inputId  = "tabel_kolom",
          label    = "📋 Pilih Kolom yang Ditampilkan:",
          choices  = numeric_cols,
          selected = c("MinTemp", "MaxTemp", "Rainfall", "Humidity9am", "Humidity3pm")
        )
      ),
      
      hr(),
      p("💡 Semua grafik bersifat interaktif — arahkan kursor, zoom, dan klik untuk eksplorasi.", 
        style = "font-size: 12px; color: #7f8c8d;")
    ),
    
    # ---- Main Panel ----
    mainPanel(
      width = 9,
      
      # Info ringkasan dataset
      fluidRow(
        column(3, div(class = "info-box",
          style = "background:#3498db; color:white; padding:12px; border-radius:8px; text-align:center;",
          h4(nrow(df), style="margin:0;"), p("Total Observasi", style="margin:0; font-size:12px;")
        )),
        column(3, div(
          style = "background:#2ecc71; color:white; padding:12px; border-radius:8px; text-align:center;",
          h4(length(numeric_cols), style="margin:0;"), p("Variabel Numerik", style="margin:0; font-size:12px;")
        )),
        column(3, div(
          style = "background:#e67e22; color:white; padding:12px; border-radius:8px; text-align:center;",
          h4(sum(df$RainToday == "Yes", na.rm=TRUE), style="margin:0;"), p("Hari Hujan", style="margin:0; font-size:12px;")
        )),
        column(3, div(
          style = "background:#9b59b6; color:white; padding:12px; border-radius:8px; text-align:center;",
          h4(paste0(round(mean(df$MaxTemp, na.rm=TRUE), 1), "°C"), style="margin:0;"), 
          p("Rata-rata MaxTemp", style="margin:0; font-size:12px;")
        ))
      ),
      
      br(),
      
      # Output Plot / Tabel
      conditionalPanel(
        condition = "input.plot_type != 'table'",
        div(
          style = "background: white; padding: 15px; border-radius: 8px; box-shadow: 0 2px 8px rgba(0,0,0,0.1);",
          plotlyOutput("main_plot", height = "500px")
        )
      ),
      
      conditionalPanel(
        condition = "input.plot_type == 'table'",
        div(
          style = "background: white; padding: 15px; border-radius: 8px; box-shadow: 0 2px 8px rgba(0,0,0,0.1);",
          h4("📋 Tabel Data Interaktif"),
          DTOutput("data_table")
        )
      ),
      
      br(),
      
      # Statistik deskriptif variabel terpilih
      conditionalPanel(
        condition = "input.plot_type != 'table'",
        div(
          style = "background: #ecf0f1; padding: 15px; border-radius: 8px;",
          h5("📈 Statistik Deskriptif Variabel Terpilih"),
          fluidRow(
            column(6, tableOutput("stat_x")),
            column(6, tableOutput("stat_y"))
          )
        )
      )
    )
  )
)


# SERVER
server <- function(input, output, session) {
  
  # ---- Reactive: data dengan warna ----
  plot_data <- reactive({
    d <- df
    if (input$var_color != "none") {
      d$color_var <- as.factor(d[[input$var_color]])
    } else {
      d$color_var <- factor("Data")
    }
    d
  })
  
  # ---- Plot Utama ----
  output$main_plot <- renderPlotly({
    
    d      <- plot_data()
    x_var  <- input$var_x
    y_var  <- input$var_y
    x_vals <- if (x_var == "Index") d$Index else d[[x_var]]
    y_vals <- d[[y_var]]
    
    colors <- c("#3498db", "#e74c3c", "#2ecc71", "#f39c12", "#9b59b6")
    
    # ---- Scatter Plot ----
    if (input$plot_type == "scatter") {
      p <- plot_ly(
        data   = d,
        x      = ~x_vals,
        y      = ~y_vals,
        color  = ~color_var,
        colors = colors,
        type   = "scatter",
        mode   = "markers",
        marker = list(size = 7, opacity = 0.7),
        text   = ~paste("X:", round(x_vals, 2), "<br>Y:", round(y_vals, 2)),
        hoverinfo = "text"
      ) %>%
        layout(
          title  = paste("Scatter Plot:", y_var, "vs", x_var),
          xaxis  = list(title = x_var),
          yaxis  = list(title = y_var),
          legend = list(title = list(text = input$var_color))
        )
      
    # ---- Line Plot ----
    } else if (input$plot_type == "line") {
      d_sorted <- d[order(x_vals), ]
      xs_sorted <- sort(x_vals)
      
      if (input$var_color != "none") {
        p <- plot_ly()
        for (lvl in levels(d_sorted$color_var)) {
          sub  <- d_sorted[d_sorted$color_var == lvl, ]
          xs   <- if (x_var == "Index") sub$Index else sub[[x_var]]
          ys   <- sub[[y_var]]
          p    <- add_trace(p,
            x    = xs, y = ys,
            name = lvl,
            type = "scatter", mode = "lines+markers",
            marker = list(size = 5)
          )
        }
      } else {
        p <- plot_ly(
          x    = xs_sorted,
          y    = d_sorted[[y_var]],
          type = "scatter",
          mode = "lines+markers",
          line = list(color = "#3498db"),
          marker = list(size = 5, color = "#3498db")
        )
      }
      p <- p %>% layout(
        title = paste("Line Plot:", y_var, "vs", x_var),
        xaxis = list(title = x_var),
        yaxis = list(title = y_var)
      )
      
    # ---- Bar Plot ----
    } else if (input$plot_type == "bar") {
      grp_var <- input$bar_group
      bar_df  <- d %>%
        filter(!is.na(.data[[grp_var]])) %>%
        group_by(.data[[grp_var]]) %>%
        summarise(mean_val = mean(.data[[y_var]], na.rm = TRUE), .groups = "drop")
      
      p <- plot_ly(
        data  = bar_df,
        x     = ~.data[[grp_var]],
        y     = ~mean_val,
        type  = "bar",
        color = ~.data[[grp_var]],
        colors = colors,
        text  = ~paste("Rata-rata:", round(mean_val, 2)),
        hoverinfo = "text"
      ) %>%
        layout(
          title = paste("Bar Plot: Rata-rata", y_var, "berdasarkan", grp_var),
          xaxis = list(title = grp_var),
          yaxis = list(title = paste("Rata-rata", y_var))
        )
    }
    
    p
  })
  
  # ---- Tabel Data ----
  output$data_table <- renderDT({
    cols <- c(input$tabel_kolom, "RainToday", "RainTomorrow")
    cols <- intersect(cols, names(df))
    datatable(
      df[, cols, drop = FALSE],
      options = list(
        pageLength = 15,
        scrollX    = TRUE,
        dom        = "Bfrtip"
      ),
      filter = "top",
      rownames = FALSE
    )
  })
  
  # ---- Statistik Deskriptif ----
  stat_summary <- function(col_name) {
    v <- df[[col_name]]
    v <- v[!is.na(v)]
    data.frame(
      Statistik = c("N", "Min", "Maks", "Rata-rata", "Median", "Std. Dev"),
      Nilai     = c(
        length(v),
        round(min(v), 2),
        round(max(v), 2),
        round(mean(v), 2),
        round(median(v), 2),
        round(sd(v), 2)
      )
    )
  }
  
  output$stat_x <- renderTable({
    x_var <- if (input$var_x == "Index") "Index" else input$var_x
    if (x_var == "Index") return(data.frame(Variabel = "Index (Urutan Data)"))
    s <- stat_summary(x_var)
    s$Variabel <- x_var
    s[, c("Variabel", "Statistik", "Nilai")]
  })
  
  output$stat_y <- renderTable({
    s <- stat_summary(input$var_y)
    s$Variabel <- input$var_y
    s[, c("Variabel", "Statistik", "Nilai")]
  })
}


# Run App
shinyApp(ui = ui, server = server)
