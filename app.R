library(shiny)
library(bslib)
library(readr)
library(dplyr)
library(ggplot2)
library(plotly)
library(DT)
library(leaflet)
library(sf)
library(viridis)

# 1. Load Dataset
idx_path <- "output/tables/state_ev_readiness_index.csv"
idx_df <- if (file.exists(idx_path)) {
  read_csv(idx_path, show_col_types = FALSE)
} else {
  read_csv("data/cleaned/merged_state_ev_infrastructure.csv", show_col_types = FALSE) %>%
    mutate(ev_readiness_index = stations_per_lakh_2026, index_rank = row_number())
}

all_states <- sort(unique(idx_df$state_clean))

# Helper to normalize state names for GeoJSON matching
norm_name <- function(x) {
  x <- tolower(trimws(as.character(x)))
  x <- gsub("\\s*\\(ut\\)\\s*$", "", x)
  x <- gsub("&", "and", x)
  x <- gsub("[^a-z0-9 ]", " ", x)
  x <- gsub("\\s+", " ", x)
  x <- gsub("^nct of delhi$", "delhi", x)
  x <- gsub("^orissa$", "odisha", x)
  x <- gsub("^uttaranchal$", "uttarakhand", x)
  trimws(x)
}

idx_df$join_key <- norm_name(idx_df$state_clean)

# 2. Load India States GeoJSON (local file preferred)
geojson_path <- "data/india_states.geojson"
india_sf <- if (file.exists(geojson_path)) {
  tryCatch(st_read(geojson_path, quiet = TRUE), error = function(e) NULL)
} else {
  NULL
}

# 3. Custom Dark Theme
dark_theme <- bs_theme(
  version = 5,
  bg = "#0b0f19",
  fg = "#f1f5f9",
  primary = "#00e5ff",
  secondary = "#64748b",
  success = "#00e676",
  info = "#38bdf8",
  warning = "#ffab00",
  danger = "#ff5252",
  base_font = font_google("Inter")
)

# 4. UI with Sections (page_navbar + Sidebar)
ui <- page_navbar(
  title = span(style = "font-weight:700; color:#00e5ff;", "India EV Infrastructure & Readiness"),
  theme = dark_theme,
  bg = "#0f172a",
  header = tags$style(HTML("
    .navbar .nav-link {
      color: #cbd5e1 !important;
      font-weight: 500;
      margin-right: 8px;
      border-radius: 6px;
      padding: 6px 14px !important;
    }
    .navbar .nav-link:hover {
      color: #00e5ff !important;
      background-color: #1e293b !important;
    }
    .navbar .nav-link.active {
      color: #0b0f19 !important;
      background-color: #00e5ff !important;
      font-weight: 700 !important;
    }
  ")),
  
  sidebar = sidebar(
    bg = "#111827",
    selectInput(
      "metric",
      "Select Metric (Map & Charts):",
      choices = c(
        "EV Readiness Index (0-100)" = "ev_readiness_index",
        "Stations per Lakh (2026)"   = "stations_per_lakh_2026",
        "Total Charging Stations"    = "charging_stations_count",
        "EV Share (%)"               = "ev_share_pct"
      ),
      selected = "ev_readiness_index"
    ),
    sliderInput(
      "top_n",
      "Top N States/UTs:",
      min = 5,
      max = min(36, nrow(idx_df)),
      value = 15,
      step = 1
    ),
    selectizeInput(
      "selected_states",
      "Filter Specific States:",
      choices = all_states,
      multiple = TRUE,
      options = list(placeholder = "All States/UTs")
    ),
    checkboxInput(
      "exclude_zero_veh",
      "Treat zero-registration states as NA for EV share",
      value = TRUE
    ),
    hr(style = "border-color:#334155;"),
    downloadButton("download_csv", "Download Filtered CSV", class = "btn-primary w-100")
  ),
  # --- SECTION: COMPARE STATES ---
  nav_panel(
    "Compare States",
    card(
      style = "background:#111827; border:1px solid #1f2937; margin-bottom:12px;",
      layout_columns(
        col_widths = c(6, 6),
        selectInput("cmp_state_1", "Select State 1:", choices = all_states, selected = "Karnataka"),
        selectInput("cmp_state_2", "Select State 2:", choices = all_states, selected = "Madhya Pradesh")
      )
    ),
    layout_columns(
      col_widths = c(6, 6),
      card(
        style = "background:#111827; border:1px solid #1f2937;",
        card_header("EV Readiness Index & Core Metrics"),
        plotlyOutput("compare_bar_plot", height = "400px")
      ),
      card(
        style = "background:#111827; border:1px solid #1f2937;",
        card_header("Side-by-Side Comparison Summary"),
        DTOutput("compare_table")
      )
    )
  ),
  
  # --- SECTION 1: OVERVIEW ---
  nav_panel(
    "Overview",
    layout_columns(
      col_widths = c(3, 3, 3, 3),
      value_box(
        title = "States/UTs Shown",
        value = textOutput("kpi_states"),
        theme = value_box_theme(bg = "#131c31", fg = "#00e5ff")
      ),
      value_box(
        title = "Total Charging Stations",
        value = textOutput("kpi_stations"),
        theme = value_box_theme(bg = "#131c31", fg = "#00e676")
      ),
      value_box(
        title = "Avg Readiness Index",
        value = textOutput("kpi_avg_index"),
        theme = value_box_theme(bg = "#131c31", fg = "#ffab00")
      ),
      value_box(
        title = "Top State/UT",
        value = textOutput("kpi_top_state"),
        theme = value_box_theme(bg = "#131c31", fg = "#f472b6")
      )
    ),
    layout_columns(
      col_widths = c(6, 6),
      card(
        style = "background:#111827; border:1px solid #1f2937;",
        card_header("Top Performers (Selected Metric)"),
        plotlyOutput("overview_top_bar", height = "380px")
      ),
      card(
        style = "background:#111827; border:1px solid #1f2937;",
        card_header("EV Share (%) vs. Charging Density"),
        plotlyOutput("scatter_plot", height = "380px")
      )
    )
  ),
  
  # --- SECTION 2: LIVE INDIA MAP ---
  nav_panel(
    "India Map",
    card(
      full_screen = TRUE,
      style = "background:#111827; border:1px solid #1f2937;",
      card_header("Interactive State-Wise EV Map (Hover for live numbers)"),
      leafletOutput("india_map", height = "650px")
    )
  ),
  
  
  
  # --- SECTION 3: RANKINGS & ANALYSIS ---
  nav_panel(
    "Rankings & Inequality",
    layout_columns(
      col_widths = c(7, 5),
      card(
        style = "background:#111827; border:1px solid #1f2937;",
        card_header("State Ranking (Hover for details)"),
        plotlyOutput("rank_plot", height = "460px")
      ),
      card(
        style = "background:#111827; border:1px solid #1f2937;",
        card_header("Lorenz Curve (Charging Stations Inequality)"),
        plotlyOutput("lorenz_plot", height = "460px")
      )
    )
  ),
  
  # --- SECTION 4: DATA TABLE ---
  nav_panel(
    "Data Table",
    card(
      full_screen = TRUE,
      style = "background:#111827; border:1px solid #1f2937;",
      card_header("Interactive State Readiness Table"),
      DTOutput("state_table")
    )
  )
)

# 5. Server Logic
server <- function(input, output, session) {
  filtered_df <- reactive({
    d <- idx_df
    if (isTRUE(input$exclude_zero_veh) && "total_vehicle_registrations" %in% names(d)) {
      d$ev_share_pct[!is.na(d$total_vehicle_registrations) & d$total_vehicle_registrations == 0] <- NA_real_
    }
    if (!is.null(input$selected_states) && length(input$selected_states) > 0) {
      d <- d %>% filter(state_clean %in% input$selected_states)
    }
    d
  })
  
  # KPIs
  output$kpi_states <- renderText({ nrow(filtered_df()) })
  output$kpi_stations <- renderText({
    format(sum(filtered_df()$charging_stations_count, na.rm = TRUE), big.mark = ",")
  })
  output$kpi_avg_index <- renderText({
    round(mean(filtered_df()$ev_readiness_index, na.rm = TRUE), 1)
  })
  output$kpi_top_state <- renderText({
    d <- filtered_df()
    if (nrow(d) == 0) return("N/A")
    d %>% arrange(desc(ev_readiness_index)) %>% slice(1) %>% pull(state_clean)
  })
  
  # Dark Plotly Helper
  style_dark <- function(p) {
    p %>% layout(
      paper_bgcolor = "#111827",
      plot_bgcolor  = "#111827",
      font = list(color = "#e2e8f0"),
      xaxis = list(gridcolor = "#1e293b", zerolinecolor = "#334155"),
      yaxis = list(gridcolor = "#1e293b", zerolinecolor = "#334155")
    ) %>% config(displayModeBar = FALSE)
  }
  
  # Bar Chart helper
  make_bar <- function(d, metric_col, top_n) {
    d_top <- d %>%
      filter(!is.na(.data[[metric_col]])) %>%
      arrange(desc(.data[[metric_col]])) %>%
      slice_head(n = top_n)
    
    plot_ly(
      data = d_top,
      x = ~.data[[metric_col]],
      y = ~reorder(state_clean, .data[[metric_col]]),
      type = "bar",
      orientation = "h",
      marker = list(color = ~.data[[metric_col]], colorscale = "Viridis"),
      text = ~paste0(
        "<b>", state_clean, "</b><br>",
        "Rank: #", index_rank, "<br>",
        "Readiness Index: ", round(ev_readiness_index, 2), "<br>",
        "Stations/Lakh: ", round(stations_per_lakh_2026, 2), "<br>",
        "Total Stations: ", format(charging_stations_count, big.mark = ","), "<br>",
        "EV Share: ", ifelse(is.na(ev_share_pct), "NA", paste0(round(ev_share_pct, 2), "%"))
      ),
      hoverinfo = "text"
    ) %>%
      layout(xaxis = list(title = metric_col), yaxis = list(title = "")) %>%
      style_dark()
  }
  
  output$overview_top_bar <- renderPlotly({ make_bar(filtered_df(), input$metric, input$top_n) })
  output$rank_plot <- renderPlotly({ make_bar(filtered_df(), input$metric, input$top_n) })
  
  # Scatter Plot
  output$scatter_plot <- renderPlotly({
    d <- filtered_df() %>% filter(!is.na(stations_per_lakh_2026), !is.na(ev_share_pct))
    plot_ly(
      data = d,
      x = ~stations_per_lakh_2026,
      y = ~ev_share_pct,
      type = "scatter",
      mode = "markers",
      size = ~charging_stations_count,
      sizes = c(10, 45),
      color = ~ev_readiness_index,
      colors = viridis(100, option = "plasma"),
      text = ~paste0(
        "<b>", state_clean, "</b><br>",
        "Stations/Lakh: ", round(stations_per_lakh_2026, 2), "<br>",
        "EV Share: ", round(ev_share_pct, 2), "%<br>",
        "Total Stations: ", format(charging_stations_count, big.mark = ","), "<br>",
        "Readiness Index: ", round(ev_readiness_index, 2)
      ),
      hoverinfo = "text"
    ) %>%
      layout(
        xaxis = list(title = "Charging Stations per Lakh (2026)"),
        yaxis = list(title = "EV Share (%)")
      ) %>%
      style_dark()
  })
  
  # Lorenz Curve
  output$lorenz_plot <- renderPlotly({
    d <- filtered_df()
    x <- sort(d$charging_stations_count[!is.na(d$charging_stations_count)])
    n <- length(x)
    if (n == 0 || sum(x) == 0) return(NULL)
    gini <- round((2 * sum((1:n) * x)) / (n * sum(x)) - (n + 1) / n, 3)
    cum_p <- c(0, (1:n) / n)
    cum_y <- c(0, cumsum(x) / sum(x))
    
    plot_ly() %>%
      add_trace(x = cum_p, y = cum_y, type = "scatter", mode = "lines",
                name = paste0("Lorenz (Gini = ", gini, ")"),
                line = list(color = "#00e5ff", width = 3)) %>%
      add_trace(x = c(0, 1), y = c(0, 1), type = "scatter", mode = "lines",
                name = "Line of Equality",
                line = list(color = "#ff5252", dash = "dash", width = 2)) %>%
      layout(
        xaxis = list(title = "Cumulative Share of States/UTs"),
        yaxis = list(title = "Cumulative Share of Stations"),
        legend = list(x = 0.05, y = 0.95)
      ) %>%
      style_dark()
  })
  
  # Live Interactive India Map
  output$india_map <- renderLeaflet({
    base_map <- leaflet() %>%
      addTiles(
        urlTemplate = "https://server.arcgisonline.com/ArcGIS/rest/services/Canvas/World_Dark_Gray_Base/MapServer/tile/{z}/{y}/{x}",
        options = tileOptions(maxZoom = 16)
      ) %>%
      
      setView(lng = 78.9629, lat = 22.5937, zoom = 5)
    
    if (is.null(india_sf)) return(base_map)
    
    d <- filtered_df()
    metric_col <- input$metric
    
    # Auto-detect state name column in GeoJSON
    name_col <- intersect(c("ST_NM", "NAME_1", "state", "STATE", "st_nm", "name"), names(india_sf))[1]
    if (is.na(name_col)) return(base_map)
    
    map_sf <- india_sf %>%
      mutate(join_key = norm_name(.data[[name_col]])) %>%
      left_join(d, by = "join_key")
    
    pal <- colorNumeric(palette = viridis(100, option = "plasma"), domain = map_sf[[metric_col]], na.color = "#1f2937")
    
    labels <- sprintf(
      "<div style='font-size:13px;'>
       <b>%s</b><br/>
       Charging Stations: %s<br/>
       Readiness Index: %s<br/>
       Stations/Lakh (2026): %s<br/>
       EV Share: %s%%
       </div>",
      map_sf[[name_col]],
      ifelse(is.na(map_sf$charging_stations_count), "NA", format(map_sf$charging_stations_count, big.mark = ",")),
      ifelse(is.na(map_sf$ev_readiness_index), "NA", round(map_sf$ev_readiness_index, 2)),
      ifelse(is.na(map_sf$stations_per_lakh_2026), "NA", round(map_sf$stations_per_lakh_2026, 2)),
      ifelse(is.na(map_sf$ev_share_pct), "NA", round(map_sf$ev_share_pct, 2))
    ) %>% lapply(htmltools::HTML)
    
    base_map %>%
      addPolygons(
        data = map_sf,
        fillColor = ~pal(map_sf[[metric_col]]),
        weight = 1,
        opacity = 1,
        color = "#0f172a",
        fillOpacity = 0.85,
        highlightOptions = highlightOptions(weight = 2, color = "#00e5ff", bringToFront = TRUE),
        label = labels
      ) %>%
      addLegend(pal = pal, values = map_sf[[metric_col]], opacity = 0.85, title = metric_col, position = "bottomright")
  })
  
  # Data Table
  output$state_table <- renderDT({
    d <- filtered_df() %>%
      arrange(index_rank) %>%
      select(any_of(c(
        "index_rank", "state_clean", "ev_readiness_index",
        "charging_stations_count", "stations_per_lakh_2026", "ev_share_pct"
      )))
    
    datatable(
      d,
      rownames = FALSE,
      options = list(pageLength = 10, scrollX = TRUE)
    ) %>%
      formatRound(columns = intersect(c("ev_readiness_index", "stations_per_lakh_2026", "ev_share_pct"), names(d)), digits = 2)
  })
  # --- Two-State Comparison Logic ---
  compare_data <- reactive({
    req(input$cmp_state_1, input$cmp_state_2)
    idx_df %>%
      filter(state_clean %in% c(input$cmp_state_1, input$cmp_state_2))
  })
  
  output$compare_bar_plot <- renderPlotly({
    d <- compare_data()
    if (nrow(d) == 0) return(NULL)
    
    s1 <- d %>% filter(state_clean == input$cmp_state_1) %>% slice(1)
    s2 <- d %>% filter(state_clean == input$cmp_state_2) %>% slice(1)
    
    metrics <- c("Readiness Index", "Stations / Lakh", "EV Share (%)")
    v1 <- c(
      round(s1$ev_readiness_index, 2),
      round(s1$stations_per_lakh_2026, 2),
      ifelse(is.na(s1$ev_share_pct), 0, round(s1$ev_share_pct, 2))
    )
    v2 <- c(
      round(s2$ev_readiness_index, 2),
      round(s2$stations_per_lakh_2026, 2),
      ifelse(is.na(s2$ev_share_pct), 0, round(s2$ev_share_pct, 2))
    )
    
    plot_ly(x = ~metrics, y = ~v1, type = "bar", name = input$cmp_state_1,
            marker = list(color = "#00e5ff")) %>%
      add_trace(y = ~v2, name = input$cmp_state_2,
                marker = list(color = "#00e676")) %>%
      layout(
        barmode = "group",
        xaxis = list(title = ""),
        yaxis = list(title = "Value"),
        legend = list(orientation = "h", x = 0.25, y = 1.12)
      ) %>%
      style_dark()
  })
  
  output$compare_table <- renderDT({
    d <- compare_data()
    s1 <- d %>% filter(state_clean == input$cmp_state_1) %>% slice(1)
    s2 <- d %>% filter(state_clean == input$cmp_state_2) %>% slice(1)
    
    tbl <- data.frame(
      Metric = c("Index Rank", "EV Readiness Index", "Total Charging Stations",
                 "Stations per Lakh (2026)", "EV Share (%)"),
      State_1 = c(
        paste0("#", s1$index_rank),
        round(s1$ev_readiness_index, 2),
        format(s1$charging_stations_count, big.mark = ","),
        round(s1$stations_per_lakh_2026, 2),
        ifelse(is.na(s1$ev_share_pct), "NA", paste0(round(s1$ev_share_pct, 2), "%"))
      ),
      State_2 = c(
        paste0("#", s2$index_rank),
        round(s2$ev_readiness_index, 2),
        format(s2$charging_stations_count, big.mark = ","),
        round(s2$stations_per_lakh_2026, 2),
        ifelse(is.na(s2$ev_share_pct), "NA", paste0(round(s2$ev_share_pct, 2), "%"))
      ),
      stringsAsFactors = FALSE
    )
    names(tbl) <- c("Metric", input$cmp_state_1, input$cmp_state_2)
    
    datatable(tbl, rownames = FALSE, options = list(dom = "t", pageLength = 10))
  })
  
  
  # Download CSV
  output$download_csv <- downloadHandler(
    filename = function() paste0("ev_readiness_filtered_", Sys.Date(), ".csv"),
    content = function(file) write.csv(filtered_df(), file, row.names = FALSE)
  )
}

shinyApp(ui = ui, server = server)
