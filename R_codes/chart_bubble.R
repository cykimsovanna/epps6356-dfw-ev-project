library(dplyr)
library(ggplot2)
library(readr)

source("R_codes/theme_settings.R")

bubble_data <- read_csv(
  "data/data_compiled/dfw_ev_annual.csv",
  show_col_types = FALSE
) %>%
  filter(Year == 2026) %>%
  left_join(
    read_csv(
      "data/data_compiled/dfw_counties_income.csv",
      show_col_types = FALSE
    ),
    by = "County"
  )

chart_bubble <- ggplot(
  data = bubble_data,
  mapping = aes(
    x = median_household_income,
    y = EV_Registrations,
    size = Charging_Stations,
    text = paste0(
      "<b>", County, " County</b>",
      "<br>Median Household Income: <b>",
      scales::dollar(median_household_income), "</b>",
      "<br>EV Registrations: <b>",
      scales::comma(EV_Registrations), "</b>",
      "<br>No. of Charging Stations: <b>",
      scales::comma(Charging_Stations), "</b>"
    )
  )
) +
  geom_point(
    color = ev_colors[["primary"]],
    alpha = 0.7
  ) +
  scale_size_area(
    max_size = 18
  ) +
  scale_x_continuous(
    labels = scales::label_dollar()
  ) +
  scale_y_continuous(
    labels = scales::label_comma()
  ) +
  labs(
    title = "EV Registrations vs. Median Household Income",
    subtitle = "Bubble size shows the number of public charging stations in each DFW county",
    x = "Median Household Income (2024 USD)",
    y = "Number of Registered EVs",
    size = "Charging Stations",
    caption = paste0(
      "Sources: U.S. Census Bureau (2020–2024 ACS); ",
      "DFW Clean Cities and AFDC (January 2026)"
    )
  ) +
  ev_theme()

## chart_bubble

# Interactive version
chart_bubble_interactive <- plotly::ggplotly(
  chart_bubble,
  tooltip = "text"
)

## chart_bubble_interactive