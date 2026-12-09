# ==============================================================================
# Home Page

home_page <- function() {
  nav_panel(
    title = "Home",
    value = "home",
    
    div(
      style = "max-width: 1200px; margin: auto; padding: 25px;",
      
      h1(
        "Electric Vehicle Adoption & Infrastructure in North Central Texas",
        style = "color: purple4; font-weight: bold; text-align: center;"
      ),
      div(
        style = "text-align: center;",
        h5("Rose Mikame, Susan Mohammad & Chakrayuddh Kimsovanna"),
        div(
          style = "line-height: 1.3;",
          div("The University of Texas at Dallas"),
          div("EPPS 6356 - Data Visualization"),
          div("December 9, 2026")
        )
      ),
      hr(),
      
      layout_columns(
        fill = FALSE, col_widths = c(4, 8),
      
      ## Introduction
      card(
        fill = TRUE,
        style = "text-align: justify;",
        card_header("About the Project"),
        p("As electric vehicle (EV) ownership continues to grow within North Central Texas, the availability of public charging ports becomes an important variable to investigate due to their necessity in supporting EV adoption and growth. The distribution of charging infrastructure may not align with the growing demand in certain areas which could potentially make electric vehicle ownership less attainable in certain populations. Understanding the geographical differences within the DFW metroplex could help identify areas where additional charging infrastructure may be needed.")
      ),
      
      ## Research objectives
      card(
        fill = TRUE,
        style = "text-align: justify;",
        card_header("Research Objectives"),
        p("This research project examines the relationship between electric vehicle adoption and public charging infrastructure across the 16 counties identified through the North Central Texas Council of Governments (NCTCOG) within the DFW metroplex using data for the years 2022-2026. Our research aims to answer the following question of whether electric vehicle charging infrastructure is expanding in areas where EV demand is increasing, as well as whether the growth of public charging infrastructure has kept pace with EV registrations over time. In this dashboard, we will also look into whether wealthier counties are more likely to have higher EV adoption and whether the prevalence of public charging ports/stations corresponds to population density."),
        p("Note that the scope of our project centers around public infrastructure, so data on home or other private charging ports are excluded. Additionally, there is no reliable way to measure how frequent each individual EV owner charge their car, so to determine how much demand for charging is, we would look into the number of EV registrations instead.")
      ),
      
      ),
      
      ## Data sources
      card(
        fill = FALSE,
        card_header("Data Sources"),
        
        div(
          style = "font-size: 0.9rem; line-height: 1.5;",
          
          p(
            class = "mb-2",
            "Dallas-Fort Worth Clean Cities Coalition. (n.d.). ",
            tags$em("Electric vehicle registration data"),
            ". North Central Texas Council of Governments. ",
            tags$a(
              href = "https://dfwcleancities.nctcog.org/registration-data-and-maps",
              target = "_blank", "Source"
            )
          ),
          
          p(
            class = "mb-2",
            "U.S. Department of Energy. (n.d.). ",
            tags$em("Alternative fuel stations historical data"),
            ". Alternative Fuels Data Center. ",
            tags$a(
              href = "https://afdc.energy.gov/data_download",
              target = "_blank", "Source"
            )
          ),
          
          p(
            class = "mb-2",
            "U.S. Census Bureau. (2026a). ",
            tags$em("2020–2024 American Community Survey 5-year estimates"),
            ". ",
            tags$a(
              href = "https://www.census.gov/data/developers/data-sets/acs-5year/2024.html",
              target = "_blank", "Source"
            )
          ),
          
          p(
            class = "mb-2",
            "U.S. Census Bureau. (2026b). ",
            tags$em("2025 cartographic boundary files"),
            ". ",
            tags$a(
              href = "https://www.census.gov/geographies/mapping-files/2025/geo/carto-boundary-file.html",
              target = "_blank", "Source"
            )
          ),
          
          p(
            class = "mb-0",
            "U.S. Census Bureau. (2026c). ",
            tags$em("County population totals and components of change: 2020–2025"),
            ". ",
            tags$a(
              href = "https://www.census.gov/data/tables/time-series/demo/popest/2020s-counties-total.html",
              target = "_blank", "Source"
            )
          )
        )
      )
    )
  )
}