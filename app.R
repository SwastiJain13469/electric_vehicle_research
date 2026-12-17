library(shiny)
library(bslib)
library(readr)
library(dplyr)
library(ggplot2)
library(plotly)
library(DT)

idx_path <- "output/tables/state_ev_readiness_index.csv"
idx_df <- if (file.exists(idx_path)) {
  read_csv(idx_path, show_col_types = FALSE)
} else {
  read_csv("data/cleaned/merged_state_ev_infrastructure.csv", show_col_types = FALSE) %>%
    mutate(ev_readiness_index = stations_per_lakh_2026, index_rank = row_number())
}

all_states <- sort(unique(idx_df$state_clean))

ui <- page_sidebar(
  title = "India EV Infrastructure & Readiness Dashboard",
  theme = bs_theme(version = 5, bootswatch = "flatly"),
  sidebar = sidebar(
    selectInput(
      "metric",
      "Bar Chart Metric:",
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
      "Filter Specific States (optional):",
      choices = all_states,
      multiple = TRUE,
      options = list(placeholder = "All States/UTs")
    ),
    checkboxInput(
      "exclude_zero_veh",
      "Treat zero-registration states as NA for EV share",
      value = TRUE
    ),
    hr(),
    downloadButton("download_csv", "Download Filtered CSV", class = "btn-primary w-100")
  ),
  layout_columns(
    col_widths = c(3, 3, 3, 3),
    value_box(
      title = "States/UTs Shown",
      value = textOutput("kpi_states"),
      theme = "primary"
    ),
    value_box(
      title = "Total Charging Stations",
      value = textOutput("kpi_stations"),
      theme = "success"
    ),
    value_box(
      title = "Avg Readiness Index",
      value = textOutput("kpi_avg_index"),
      theme = "info"
    ),
    value_box(
      title = "Top State/UT",
      value = textOutput("kpi_top_state"),
      theme = "secondary"
    )
  ),
  layout_columns(
    col_widths = c(6, 6),
    card(
      full_screen = TRUE,
      card_header("State Ranking (Hover for details)"),
      plotlyOutput("rank_plot", height = "400px")
    ),
    card(
      full_screen = TRUE,
      card_header("EV Share (%) vs. Charging Density"),
      plotlyOutput("scatter_plot", height = "400px")
    )
  ),
  card(
    full_screen = TRUE,
    card_header("Interactive State Readiness Table"),
    DTOutput("state_table")
  )
)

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
  
  # KPI Outputs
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
  
  # Interactive Bar Chart
  output$rank_plot <- renderPlotly({
    metric_col <- input$metric
    d <- filtered_df() %>%
      filter(!is.na(.data[[metric_col]])) %>%
      arrange(desc(.data[[metric_col]])) %>%
      slice_head(n = input$top_n)
    
    p <- ggplot(
      d,
      aes(
        x = reorder(state_clean, .data[[metric_col]]),
        y = .data[[metric_col]],
        text = paste0(
          "<b>", state_clean, "</b><br>",
          "Rank: #", index_rank, "<br>",
          "Readiness Index: ", round(ev_readiness_index, 2), "<br>",
          "Stations/Lakh: ", round(stations_per_lakh_2026, 2), "<br>",
          "Total Stations: ", format(charging_stations_count, big.mark = ","), "<br>",
          "EV Share: ", ifelse(is.na(ev_share_pct), "NA", paste0(round(ev_share_pct, 2), "%"))
        )
      )
    ) +
      geom_col(fill = "#2c3e50") +
      coord_flip() +
      labs(x = NULL, y = names(which(c(
        "EV Readiness Index (0-100)" = "ev_readiness_index",
        "Stations per Lakh (2026)"   = "stations_per_lakh_2026",
        "Total Charging Stations"    = "charging_stations_count",
        "EV Share (%)"               = "ev_share_pct"
      ) == metric_col))) +
      theme_minimal()
    
    ggplotly(p, tooltip = "text") %>% config(displayModeBar = FALSE)
  })
  
  # Interactive Scatter Plot
  output$scatter_plot <- renderPlotly({
    d <- filtered_df() %>%
      filter(!is.na(stations_per_lakh_2026), !is.na(ev_share_pct))
    
    p <- ggplot(
      d,
      aes(
        x = stations_per_lakh_2026,
        y = ev_share_pct,
        size = charging_stations_count,
        color = ev_readiness_index,
        text = paste0(
          "<b>", state_clean, "</b><br>",
          "Stations/Lakh: ", round(stations_per_lakh_2026, 2), "<br>",
          "EV Share: ", round(ev_share_pct, 2), "%<br>",
          "Total Stations: ", format(charging_stations_count, big.mark = ","), "<br>",
          "Readiness Index: ", round(ev_readiness_index, 2)
        )
      )
    ) +
      geom_point(alpha = 0.85) +
      scale_color_viridis_c(option = "plasma") +
      labs(
        x = "Charging Stations per Lakh Population (2026)",
        y = "EV Share (%)",
        color = "Index",
        size = "Stations"
      ) +
      theme_minimal()
    
    ggplotly(p, tooltip = "text")
  })
  
  # Searchable & Sortable Table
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
  
  # Download Handler
  output$download_csv <- downloadHandler(
    filename = function() paste0("ev_readiness_filtered_", Sys.Date(), ".csv"),
    content = function(file) write.csv(filtered_df(), file, row.names = FALSE)
  )
}

shinyApp(ui = ui, server = server)
