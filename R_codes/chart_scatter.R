library(dplyr)
library(ggplot2)
library(readr)

source("R_codes/theme_settings.R")

scatter_data <- read_csv(
  "data/data_compiled/dfw_ev_annual.csv",
  show_col_types = FALSE
) %>%
  filter(Year == 2026)

chart_scatter <- ggplot(
  data = scatter_data,
  mapping = aes(
    x = Charging_Ports,
    y = EV_Registrations,
    text = paste0(
      "<b>", County, " County</b>",
      "<br>No. of Charging Ports: <b>",
      scales::comma(Charging_Ports), "</b>",
      "<br>EV Registrations: <b>",
      scales::comma(EV_Registrations), "</b>"
    )
  )
) +
  geom_point(
    color = ev_colors[["primary"]],
    size = 3
  ) +
  scale_x_continuous(
    labels = scales::label_comma()
  ) +
  scale_y_continuous(
    labels = scales::label_comma()
  ) +
  labs(
    title = "EV Registrations vs. EV Charging Availability",
    subtitle = "Across all 16 DFW counties (January 2026)",
    x = "Number of Public EV Charging Ports",
    y = "Number of Registered EVs",
    caption = "Sources: DFW Clean Cities; Alternative Fuels Data Center (AFDC)"
  ) +
  ev_theme()

## chart_scatter

# Interactive version
chart_scatter_interactive <- plotly::ggplotly(
  chart_scatter,
  tooltip = "text"
)

## chart_scatter_interactive
