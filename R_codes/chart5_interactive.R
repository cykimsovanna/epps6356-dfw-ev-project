# ============================================================
# CHART 5: INTERACTIVE CIRCULAR BAR CHART
# EPPS 6356 - DFW EV Final Project
# ============================================================

# ============================================================
# 1. LOAD LIBRARIES
# ============================================================

library(shiny)
library(ggplot2)
library(dplyr)
library(scales)

# ============================================================
# 2. LOAD DATA
# ============================================================

chart5_data <- read.csv(
  "data/data_compiled/dfw_combined_circular_area_data.csv"
)

# ============================================================
# 3. PREPARE CHART DATA
# ============================================================

county_order <- unique(chart5_data$County)

metric_order <- c(
  "EV Registrations",
  "Charging Stations",
  "Charging Ports",
  "EV Adoption Rate (%)"
)

metric_colors <- c(
  "EV Registrations" = "purple4",
  "Charging Stations" = "darkorchid3",
  "Charging Ports" = "violet",
  "EV Adoption Rate (%)" = "thistle2"
)

total_positions <- length(county_order) * 6
inner_radius <- 30

county_labels <- chart5_data %>%
  group_by(County) %>%
  summarise(
    label_position = mean(bar_id),
    .groups = "drop"
  ) %>%
  mutate(
    angle = 90 -
      360 * (label_position - 0.5) / total_positions,
    hjust = ifelse(angle < -90, 1, 0),
    angle = ifelse(angle < -90, angle + 180, angle)
  )

county_dividers <- data.frame(
  boundary = (seq_along(county_order) - 1) * 6 + 5.5
)

# ============================================================
# 4. CREATE SHINY USER INTERFACE
# ============================================================

ui <- fluidPage(
  
  titlePanel(
    "EV Adoption and Charging Infrastructure Across 16 DFW Counties"
  ),
  
  p("Date: January 1, 2026"),
  p("Normalized to a 0–100 scale"),
  
  sidebarLayout(
    
    sidebarPanel(
      
      selectInput(
        inputId = "county",
        label = "Select County:",
        choices = c("All Counties", county_order),
        selected = "All Counties"
      ),
      
      checkboxGroupInput(
        inputId = "metrics",
        label = "Select Metrics:",
        choices = metric_order,
        selected = metric_order
      ),
      
      actionButton(
        inputId = "reset",
        label = "Reset Filters"
      ),
      
      hr(),
      
      h4("County-Level Measurements"),
      
      tableOutput("county_summary"),
      
      width = 3
    ),
    
    mainPanel(
      
      plotOutput(
        outputId = "circular_chart",
        height = "700px"
      ),
      
      p(
        "Sources: DFW Clean Cities EV Registration Report
        and Alternative Fuels Data Center (AFDC)",
        style = "text-align: center; color: grey;"
      ),
      
      width = 9
    )
  )
)

# ============================================================
# 5. CREATE SHINY SERVER
# ============================================================

server <- function(input, output, session) {
  
  # Reset all filters
  
  observeEvent(input$reset, {
    
    updateSelectInput(
      session,
      "county",
      selected = "All Counties"
    )
    
    updateCheckboxGroupInput(
      session,
      "metrics",
      selected = metric_order
    )
  })
  
  # Prepare reactive chart data
  
  interactive_data <- reactive({
    
    chart5_data %>%
      mutate(
        
        metric = factor(
          metric,
          levels = metric_order
        ),
        
        highlight = case_when(
          !metric %in% input$metrics ~ 0,
          input$county == "All Counties" ~ 1,
          County == input$county ~ 1,
          TRUE ~ 0.15
        )
      )
  })
  
  # ==========================================================
  # 6. RENDER INTERACTIVE CIRCULAR CHART
  # ==========================================================
  
  output$circular_chart <- renderPlot({
    
    ggplot(
      interactive_data(),
      aes(
        x = bar_id,
        y = bar_height,
        fill = metric,
        alpha = highlight
      )
    ) +
      
      geom_segment(
        data = county_dividers,
        aes(
          x = boundary,
          xend = boundary,
          y = 0,
          yend = 110
        ),
        inherit.aes = FALSE,
        color = "grey92",
        linewidth = 0.3
      ) +
      
      geom_col(
        width = 0.92,
        color = "white",
        linewidth = 0.2
      ) +
      
      geom_text(
        data = county_labels,
        aes(
          x = label_position,
          y = 116,
          label = County,
          angle = angle,
          hjust = hjust
        ),
        inherit.aes = FALSE,
        size = 4,
        color = "grey15",
        fontface = "bold"
      ) +
      
      coord_polar(
        theta = "x",
        start = 0,
        clip = "off"
      ) +
      
      scale_y_continuous(
        limits = c(-inner_radius, 130),
        breaks = c(0, 25, 50, 75, 100),
        expand = c(0, 0)
      ) +
      
      scale_x_continuous(
        limits = c(0.5, total_positions + 0.5),
        breaks = NULL,
        expand = c(0, 0)
      ) +
      
      scale_fill_manual(
        values = metric_colors,
        name = NULL,
        drop = FALSE
      ) +
      
      scale_alpha_identity() +
      
      guides(
        fill = guide_legend(
          override.aes = list(alpha = 1)
        )
      ) +
      
      theme_minimal() +
      
      theme(
        axis.text = element_blank(),
        axis.ticks = element_blank(),
        axis.title = element_blank(),
        
        panel.grid.major.x = element_blank(),
        panel.grid.minor = element_blank(),
        
        panel.grid.major.y = element_line(
          color = "grey90",
          linewidth = 0.35
        ),
        
        legend.position = "bottom",
        
        panel.background = element_rect(
          fill = "white",
          color = NA
        ),
        
        plot.background = element_rect(
          fill = "white",
          color = NA
        ),
        
        plot.margin = margin(
          30, 40, 30, 40
        )
      )
  })
  
  # ==========================================================
  # 7. DISPLAY ACTUAL COUNTY MEASUREMENTS
  # ==========================================================
  
  output$county_summary <- renderTable({
    
    if (input$county == "All Counties") {
      
      return(
        data.frame(
          Information = "Select a county to view its actual measurements."
        )
      )
    }
    
    chart5_data %>%
      filter(
        County == input$county,
        metric %in% input$metrics
      ) %>%
      mutate(
        Value = ifelse(
          metric == "EV Adoption Rate (%)",
          paste0(round(actual_value, 2), "%"),
          scales::comma(actual_value, accuracy = 1)
        )
      ) %>%
      select(
        Metric = metric,
        Value
      )
    
  }, striped = TRUE, spacing = "s")
  
}

# ============================================================
# 8. LAUNCH INTERACTIVE APPLICATION
# ============================================================

shiny::runApp(
  shinyApp(ui = ui, server = server)
)