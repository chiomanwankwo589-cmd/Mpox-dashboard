

ui <- page_navbar(
  title = "Mpox Global Surveillance Portal",
  theme = bs_theme(
    version = 5,
    bootswatch = "lux",
    primary = "#e74c3c",
    secondary = "#2c3e50",
    base_font = font_google("Inter")
  ),
  
  # Sidebar
  sidebar = sidebar(
    title = "Analysis Controls",
    selectInput("country", "Select Region/Country:", choices = c("World", ALL_COUNTRIES), selected = "World"),
    dateRangeInput("dates", "Date Range:", start = min(mpox_data$date), end = max(mpox_data$date)),
    selectInput("classification", "Case Type:", choices = c("Total Cases", "Confirmed", "New Cases"), selected = "Total Cases"),
    checkboxGroupInput("age_filter", "Age Groups:", choices = AGE_GROUPS, selected = AGE_GROUPS),
    radioButtons("sex_filter", "Biological Sex:", choices = c("All", "Male", "Female", "Other"), selected = "All"),
    hr(),
    downloadButton("downloadData", "Export CSV", class = "btn-primary w-100")
  ),
  
  # Tab 1: Overview
  nav_panel("Overview",
            layout_column_wrap(
              width = 1/5,
              value_box(title = "Total Cases", value = textOutput("total_cases_val"), showcase = icon("virus"), theme = "primary"),
              value_box(title = "Confirmed", value = textOutput("confirmed_val"), showcase = icon("check-circle"), theme = "success"),
              value_box(title = "Total Deaths", value = textOutput("deaths_val"), showcase = icon("skull"), theme = "danger"),
              value_box(title = "Active (Est.)", value = textOutput("active_val"), showcase = icon("hospital"), theme = "warning"),
              value_box(title = "CFR (%)", value = textOutput("cfr_val"), showcase = icon("percent"), theme = "secondary")
            ),
            layout_column_wrap(
              width = 1/2,
              card(full_screen = TRUE, card_header("Epidemic Curve"), plotlyOutput("cases_time_plot")),
              card(full_screen = TRUE, card_header("Global Case Distribution"), leafletOutput("main_map"))
            )
  ),
  
  # Tab 2: Demographics
  nav_panel("Demographics",
            layout_column_wrap(
              width = 1/2,
              card(card_header("Age Group Distribution"), plotlyOutput("age_dist_plot")),
              card(card_header("Sex vs Age Correlation"), plotlyOutput("sex_age_plot"))
            )
  ),
  
  # Tab 3: Geographic
  nav_panel("Geographic",
            card(card_header("Heatmap of Cases"), leafletOutput("geo_heat_map"), height = "600px")
  ),
  
  # Tab 4: Temporal
  nav_panel("Temporal Trends",
            card(card_header("Weekly Growth Velocity"), plotlyOutput("temporal_trend_plot"))
  ),
  
  # Tab 5: Clinical
  nav_panel("Clinical",
            layout_column_wrap(
              width = 1/2,
              card(card_header("Reported Symptoms Frequency"), plotlyOutput("symptoms_plot")),
              card(card_header("Severity Matrix"), plotlyOutput("severity_plot"))
            )
  ),
  
  # Tab 6: Transmission
  nav_panel("Transmission",
            card(card_header("Probable Transmission Chains"), plotlyOutput("transmission_plot"))
  ),
  
  # Tab 7: Outcomes
  nav_panel("Outcomes",
            card(card_header("Recovery vs Fatality Progress"), plotlyOutput("outcomes_plot"))
  ),
  
  # Tab 8: Surveillance
  nav_panel("Surveillance",
            card(card_header("Testing Capacity vs Positivity"), plotlyOutput("positivity_plot"))
  ),
  
  # Tab 9: Data Explorer
  nav_panel("Data Viewer",
            card(card_header("Raw Filtered Data"), DTOutput("raw_table"))
  )
)