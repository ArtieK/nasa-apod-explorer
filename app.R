library(shiny)
library(tidyverse)
library(lubridate)
library(tidytext)
library(plotly)

# ── Data ──────────────────────────────────────────────────────────────────────
apod_raw <- read_csv("https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-01-20/apod.csv") |>
  mutate(
    date = as.Date(date),
    year = year(date)
  ) |>
  filter(media_type == "image", !is.na(url))

data("stop_words")

custom_stops <- tibble(word = c("image", "photo", "picture", "apod", "nasa",
                                "credit", "scale", "light", "000", "large"))

all_word_trends <- apod_raw |>
  unnest_tokens(word, title) |>
  anti_join(stop_words, by = "word") |>
  anti_join(custom_stops, by = "word") |>
  filter(!str_detect(word, "^[0-9]+$")) |>
  count(year, word, sort = TRUE)

top6_words <- all_word_trends |>
  group_by(word) |>
  summarise(total = sum(n)) |>
  slice_max(total, n = 6) |>
  pull(word)

word_colors <- c(
  "#7eb8f7",
  "#f28b5a",
  "#7de8a0",
  "#f7d76b",
  "#c97ef5",
  "#f76b8a"
)
names(word_colors) <- top6_words

trend_data <- all_word_trends |>
  filter(word %in% top6_words) |>
  complete(year = min(apod_raw$year):max(apod_raw$year), word, fill = list(n = 0))

# ── UI ────────────────────────────────────────────────────────────────────────
ui <- fluidPage(
  tags$head(
    tags$style(HTML("
      @import url('https://fonts.googleapis.com/css2?family=Inter:wght@300;400;500;600&display=swap');

      * { box-sizing: border-box; }

      body {
        background-color: #060608;
        color: #cccccc;
        font-family: 'Inter', sans-serif;
        font-weight: 300;
        margin: 0;
      }

      /* Header */
      .app-header {
        padding: 32px 32px 8px 32px;
        border-bottom: 1px solid #1a1a2e;
        margin-bottom: 24px;
      }
      .app-title {
        font-size: 22px;
        font-weight: 500;
        letter-spacing: 0.12em;
        text-transform: uppercase;
        color: #ffffff;
        margin: 0 0 4px 0;
      }
      .app-subtitle {
        font-size: 12px;
        letter-spacing: 0.08em;
        text-transform: uppercase;
        color: #444466;
        margin: 0;
      }

      /* Panels */
      .well {
        background-color: #0c0c18;
        border: 1px solid #1a1a2e;
        border-radius: 2px;
        box-shadow: none;
      }

      /* Section labels */
      .section-label {
        font-size: 10px;
        letter-spacing: 0.15em;
        text-transform: uppercase;
        color: #444466;
        margin-bottom: 12px;
      }
      .section-hint {
        font-size: 11px;
        letter-spacing: 0.04em;
        color: #8888aa;
        margin-bottom: 8px;
      }

      /* Slider */
      .slider-container { padding: 16px 8px 4px 8px; }
      .irs--shiny .irs-bar { background: #3a4a7a; border-top: 1px solid #3a4a7a; border-bottom: 1px solid #3a4a7a; }
      .irs--shiny .irs-handle { background: #7eb8f7; border: 1px solid #7eb8f7; }
      .irs--shiny .irs-from, .irs--shiny .irs-to, .irs--shiny .irs-single { background: #1a1a2e; font-size: 11px; }
      .irs--shiny .irs-line { background: #1a1a2e; }
      .irs--shiny .irs-grid-text { color: #444466; }

      /* Word filter buttons below chart */
      .word-btn-row {
        display: flex;
        flex-wrap: wrap;
        gap: 8px;
        padding: 12px 0 4px 0;
      }
      .word-btn {
        padding: 4px 14px;
        border-radius: 2px;
        font-size: 11px;
        font-family: 'Inter', sans-serif;
        letter-spacing: 0.1em;
        text-transform: uppercase;
        cursor: pointer;
        border: 1px solid;
        background: transparent;
        transition: opacity 0.15s;
      }
      .word-btn:hover { opacity: 0.85; }
      .word-btn.inactive { opacity: 0.25; }

      /* Active word badge */
      .active-word-badge {
        display: inline-block;
        padding: 3px 10px;
        border-radius: 2px;
        font-size: 11px;
        letter-spacing: 0.08em;
        text-transform: uppercase;
        margin-right: 6px;
        cursor: pointer;
      }

      /* Gallery */
      .gallery-grid {
        display: grid;
        grid-template-columns: repeat(auto-fill, minmax(180px, 1fr));
        gap: 8px;
        padding: 8px 0;
      }
      .thumb-card {
        cursor: pointer;
        border-radius: 2px;
        overflow: hidden;
        background: #0c0c18;
        border: 1px solid #1a1a2e;
        transition: border-color 0.2s;
      }
      .thumb-card:hover { border-color: #3a4a7a; }
      .thumb-card img { width: 100%; height: 140px; object-fit: cover; display: block; }
      .thumb-label {
        padding: 6px 8px;
        font-size: 10px;
        letter-spacing: 0.03em;
        color: #666688;
        white-space: nowrap;
        overflow: hidden;
        text-overflow: ellipsis;
      }
      .thumb-title { color: #aaaacc; }

      /* Modal */
      .modal-content {
        background-color: #0c0c18 !important;
        color: #cccccc !important;
        border: 1px solid #1a1a2e;
        border-radius: 2px;
      }
      .modal-header {
        background-color: #0c0c18 !important;
        border-bottom: 1px solid #1a1a2e;
      }
      .modal-footer {
        background-color: #0c0c18 !important;
        border-top: 1px solid #1a1a2e;
      }
      .modal-title { color: #ffffff !important; font-weight: 400; letter-spacing: 0.04em; }
      .modal-body { background-color: #0c0c18 !important; }
      .modal-body p { color: #888899; font-size: 13px; line-height: 1.7; font-weight: 300; }
      .btn-default { background: #1a1a2e; color: #aaaacc; border: 1px solid #2a2a4a; border-radius: 2px; }
      .btn-default:hover { background: #2a2a4a; color: #ffffff; }

      /* Pagination */
      .pagination-bar { text-align: center; padding: 20px 0 8px 0; }
      .btn-page {
        margin: 0 4px;
        background: transparent;
        color: #444466;
        border: 1px solid #1a1a2e;
        border-radius: 2px;
        font-size: 11px;
        letter-spacing: 0.08em;
        text-transform: uppercase;
      }
      .btn-page:hover { color: #aaaacc; border-color: #3a4a7a; background: transparent; }

      /* Stats bar */
      .stats-bar {
        font-size: 10px;
        letter-spacing: 0.1em;
        text-transform: uppercase;
        color: #333355;
        padding: 4px 0 8px 0;
      }

      /* Divider */
      .section-divider {
        border: none;
        border-top: 1px solid #1a1a2e;
        margin: 0 0 20px 0;
      }
    "))
  ),
  
  # Header
  tags$div(class = "app-header",
           tags$p(class = "app-title", "NASA Astronomy Picture of the Day"),
           tags$p(class = "app-subtitle", "Archive Explorer — 2007 to 2025")
  ),
  
  tags$div(
    style = "padding: 0 32px 32px 32px;",
    
    # Slider
    fluidRow(
      column(12,
             tags$p(class = "section-label", "Date Window"),
             wellPanel(
               tags$div(class = "slider-container",
                        sliderInput("date_range", label = NULL,
                                    min        = as.Date("2007-01-01"),
                                    max        = as.Date("2025-12-31"),
                                    value      = c(as.Date("2007-01-01"), as.Date("2025-12-31")),
                                    width      = "100%",
                                    timeFormat = "%b %Y"
                        )
               )
             )
      )
    ),
    
    # Trend chart
    fluidRow(
      column(12,
             tags$p(class = "section-label", "Word Frequency Over Time"),
             tags$p(class = "section-hint", "Select a word below to filter the image gallery"),
             wellPanel(
               style = "padding: 12px 16px;",
               plotlyOutput("trend_chart", height = "220px"),
               uiOutput("word_buttons")
             )
      )
    ),
    
    tags$hr(class = "section-divider"),
    
    # Gallery
    fluidRow(
      column(12,
             uiOutput("active_filter_badge"),
             tags$div(class = "stats-bar", textOutput("stats_bar")),
             uiOutput("gallery"),
             tags$div(class = "pagination-bar", uiOutput("pagination"))
      )
    )
  ),
  
  tags$script(HTML("
    $(document).on('click', '.thumb-card', function() {
      var idx = $(this).data('idx');
      Shiny.setInputValue('thumb_click', idx, {priority: 'event'});
    });
    $(document).on('click', '.word-btn', function() {
      var word = $(this).data('word');
      Shiny.setInputValue('word_btn_click', word, {priority: 'event'});
    });
  "))
)

# ── Server ────────────────────────────────────────────────────────────────────
server <- function(input, output, session) {
  
  PAGE_SIZE <- 24
  
  selected_word <- reactiveVal("")
  
  observeEvent(input$date_range, {
    selected_word("")
    current_page(1)
  })
  
  # ── Trend chart ──────────────────────────────────────────────────────────────
  output$trend_chart <- renderPlotly({
    sel <- selected_word()
    d1  <- as.numeric(format(input$date_range[1], "%Y"))
    d2  <- as.numeric(format(input$date_range[2], "%Y"))
    
    p <- plot_ly(source = "trend") |>
      layout(
        paper_bgcolor = "#0c0c18",
        plot_bgcolor  = "#0c0c18",
        font  = list(color = "#666688", family = "Inter"),
        xaxis = list(
          title     = "",
          gridcolor = "#13132a",
          tickcolor = "#1a1a2e",
          tickfont  = list(color = "#444466", size = 10),
          shapes    = list(
            list(type = "rect", xref = "x", yref = "paper",
                 x0 = d1, x1 = d2, y0 = 0, y1 = 1,
                 fillcolor = "#ffffff", opacity = 0.03,
                 line = list(width = 0))
          )
        ),
        yaxis = list(
          title     = "mentions per year",
          gridcolor = "#13132a",
          tickcolor = "#1a1a2e",
          tickfont  = list(color = "#444466", size = 10),
          titlefont = list(color = "#444466", size = 10)
        ),
        legend = list(showlegend = FALSE),
        margin    = list(t = 8, b = 8, l = 55, r = 10),
        hovermode = "x unified"
      ) |>
      config(displayModeBar = FALSE)
    
    for (w in top6_words) {
      df_w   <- trend_data |> filter(word == w)
      is_sel <- nchar(sel) > 0 && w == sel
      no_sel <- nchar(sel) == 0
      
      p <- add_trace(p,
                     data        = df_w,
                     x           = ~year,
                     y           = ~n,
                     name        = w,
                     type        = "scatter",
                     mode        = "lines+markers",
                     showlegend  = FALSE,
                     line        = list(color = word_colors[w],
                                        width = if (is_sel) 3 else 1.5),
                     marker      = list(color = word_colors[w],
                                        size  = if (is_sel) 7 else 3),
                     opacity     = if (no_sel || is_sel) 1 else 0.15,
                     hovertemplate = paste0("<b>", w, "</b>: %{y}<extra></extra>")
      )
    }
    p
  })
  
  # Word button click → select / deselect
  observeEvent(input$word_btn_click, {
    w   <- input$word_btn_click
    cur <- selected_word()
    if (length(cur) == 1 && nchar(cur) > 0 && cur == w) {
      selected_word("")
    } else {
      selected_word(w)
    }
    current_page(1)
  })
  
  # ── Word buttons below chart ─────────────────────────────────────────────────
  output$word_buttons <- renderUI({
    sel <- selected_word()
    buttons <- lapply(top6_words, function(w) {
      col     <- word_colors[w]
      is_sel  <- nchar(sel) > 0 && w == sel
      no_sel  <- nchar(sel) == 0
      cls     <- paste0("word-btn", if (!no_sel && !is_sel) " inactive" else "")
      tags$button(
        class        = cls,
        `data-word`  = w,
        style        = paste0(
          "color:", col, ";",
          "border-color:", col, if (is_sel) ";" else "44;",
          "background:", if (is_sel) paste0(col, "22") else "transparent", ";"
        ),
        toupper(w)
      )
    })
    tags$div(class = "word-btn-row", buttons)
  })
  
  # ── Data filtering ───────────────────────────────────────────────────────────
  filtered_data <- reactive({
    req(input$date_range)
    apod_raw |>
      filter(date >= input$date_range[1], date <= input$date_range[2]) |>
      arrange(desc(date))
  })
  
  gallery_data <- reactive({
    df  <- filtered_data()
    sel <- selected_word()
    if (nchar(sel) > 0) {
      df <- df |>
        filter(str_detect(tolower(title), sel) |
                 str_detect(tolower(explanation), sel))
    }
    df
  })
  
  # ── Pagination ───────────────────────────────────────────────────────────────
  current_page <- reactiveVal(1)
  
  observeEvent(input$page_prev, {
    current_page(max(1, current_page() - 1))
  })
  observeEvent(input$page_next, {
    total <- ceiling(nrow(gallery_data()) / PAGE_SIZE)
    current_page(min(total, current_page() + 1))
  })
  
  page_data <- reactive({
    df <- gallery_data()
    if (nrow(df) == 0) return(df)
    start <- (current_page() - 1) * PAGE_SIZE + 1
    end   <- min(nrow(df), current_page() * PAGE_SIZE)
    df[start:end, ]
  })
  
  # ── Outputs ──────────────────────────────────────────────────────────────────
  output$active_filter_badge <- renderUI({
    sel <- selected_word()
    if (nchar(sel) == 0) return(NULL)
    col <- word_colors[sel]
    if (is.na(col)) col <- "#7090a0"
    tags$div(
      style = "padding: 0 0 10px 0;",
      tags$span(
        class = "active-word-badge",
        style = paste0("background:", col, "18; color:", col,
                       "; border: 1px solid ", col, "44;"),
        paste0(toupper(sel), "  x"),
        onclick = "Shiny.setInputValue('clear_filter', Math.random(), {priority:'event'})"
      )
    )
  })
  
  observeEvent(input$clear_filter, {
    selected_word("")
    current_page(1)
  })
  
  output$stats_bar <- renderText({
    n     <- nrow(gallery_data())
    page  <- current_page()
    total <- ceiling(n / PAGE_SIZE)
    sel   <- selected_word()
    filter_str <- if (nchar(sel) > 0) paste0(" — filtered by \"", sel, "\"") else ""
    paste0(n, " images", filter_str, "  /  page ", page, " of ", max(1, total))
  })
  
  output$gallery <- renderUI({
    df <- page_data()
    if (nrow(df) == 0) {
      return(tags$p("No images found for this selection.",
                    style = "color:#333355; padding:40px 0; font-size:12px; letter-spacing:0.08em; text-transform:uppercase;"))
    }
    cards <- lapply(seq_len(nrow(df)), function(i) {
      row <- df[i, ]
      tags$div(class = "thumb-card", `data-idx` = i,
               tags$img(src     = row$url,
                        alt     = row$title,
                        onerror = "this.style.display='none'"),
               tags$div(class = "thumb-label thumb-title", row$title),
               tags$div(class = "thumb-label", as.character(row$date))
      )
    })
    tags$div(class = "gallery-grid", cards)
  })
  
  output$pagination <- renderUI({
    total <- ceiling(nrow(gallery_data()) / PAGE_SIZE)
    if (total <= 1) return(NULL)
    tagList(
      actionButton("page_prev", "Prev",
                   class = "btn btn-page"),
      tags$span(paste(current_page(), "/", total),
                style = "color:#333355; margin: 0 12px; font-size:11px; letter-spacing:0.1em;"),
      actionButton("page_next", "Next",
                   class = "btn btn-page")
    )
  })
  
  # Thumbnail → modal
  observeEvent(input$thumb_click, {
    idx <- as.integer(input$thumb_click)
    df  <- page_data()
    if (idx >= 1 && idx <= nrow(df)) {
      row <- df[idx, ]
      showModal(modalDialog(
        title = row$title,
        tags$img(src    = row$url,
                 alt    = row$title,
                 style  = "width:100%; border-radius:2px; margin-bottom:16px;"),
        tags$p(as.character(row$date),
               style = "font-size:11px; letter-spacing:0.08em; text-transform:uppercase; color:#444466;"),
        tags$p(row$explanation),
        footer    = modalButton("Close"),
        size      = "l",
        easyClose = TRUE
      ))
    }
  })
}

shinyApp(ui, server)