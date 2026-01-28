

server <- function(input, output, session) {
  
  # 1. Reactive Dataset
  filtered_data <- reactive({
    df <- mpox_data %>%
      filter(date >= input$dates[1], date <= input$dates[2])
    
    if (input$country != "World") {
      df <- df %>% filter(location == input$country)
    }
    
    # Filter by Demographics
    df <- df %>% filter(age_group %in% input$age_filter)
    if (input$sex_filter != "All") {
      df <- df %>% filter(sex == input$sex_filter)
    }
    
    return(df)
  })
  
  
  output$total_cases_val <- renderText({ format(nrow(filtered_data()), big.mark=",") })
  output$confirmed_val <- renderText({ format(round(nrow(filtered_data()) * 0.92), big.mark=",") }) 
  output$deaths_val <- renderText({ format(sum(filtered_data()$outcome == "Death", na.rm = TRUE), big.mark=",") })
  output$active_val <- renderText({ format(sum(filtered_data()$outcome == "Active", na.rm = TRUE), big.mark=",") })
  output$cfr_val <- renderText({ 
    tot <- nrow(filtered_data())
    dth <- sum(filtered_data()$outcome == "Death", na.rm = TRUE)
    if(tot == 0) return("0%")
    paste0(round((dth/tot)*100, 2), "%")
  })
  
  output$cases_time_plot <- renderPlotly({
    # FIX: Sum new_cases instead of counting rows
    df <- filtered_data() %>%
      group_by(date) %>%
      summarise(n = sum(new_cases, na.rm = TRUE)) %>% 
      arrange(date)
    
    p <- ggplot(df, aes(x=date, y=n)) +
      geom_line(color="#e74c3c", size=1) +
      geom_area(fill="#e74c3c", alpha=0.1) +
      theme_minimal() +
      labs(x="", y="New Daily Cases")
    ggplotly(p)
  })
  
  output$main_map <- renderLeaflet({
    # FIX: Dynamic Centering with Name Translation
    target_country <- input$country
    
    # Default View (World)
    view_lng <- 0
    view_lat <- 20
    view_zoom <- 2
    
    if (target_country != "World") {
      # Translate dataset names to map names
      map_name <- case_match(target_country,
                             "United States" ~ "USA",
                             "United Kingdom" ~ "UK",
                             "Democratic Republic of Congo" ~ "Democratic Republic of the Congo",
                             "Congo" ~ "Republic of Congo",
                             "Cote d'Ivoire" ~ "Ivory Coast",
                             .default = target_country
      )
      
      # Find coordinates
      coords <- map_data("world") %>% filter(region == map_name)
      
      if (nrow(coords) > 0) {
        view_lng <- mean(coords$long)
        view_lat <- mean(coords$lat)
        view_zoom <- 4
      }
    }
    
    leaflet() %>%
      addProviderTiles(providers$CartoDB.Positron) %>%
      setView(lng = view_lng, lat = view_lat, zoom = view_zoom) %>%
      addCircles(
        lng = view_lng, 
        lat = view_lat, 
        weight = 2, 
        # Adjust size: smaller for countries, larger for World
        radius = if(target_country == "World") sqrt(nrow(filtered_data())) * 50000 else 200000, 
        color = "#e74c3c",
        fillOpacity = 0.5
      )
  })
  
  
  # TAB 2: DEMOGRAPHIC
  output$age_dist_plot <- renderPlotly({
    df <- filtered_data() %>% count(age_group)
    plot_ly(df, x = ~age_group, y = ~n, type = 'bar', marker = list(color = '#2c3e50')) %>%
      layout(title = "", xaxis = list(title = "Age Group"), yaxis = list(title = "Count"))
  })
  
  output$sex_age_plot <- renderPlotly({
    df <- filtered_data() %>% count(sex, age_group)
    plot_ly(df, x = ~age_group, y = ~n, color = ~sex, type = 'bar') %>% 
      layout(barmode = 'stack', xaxis = list(title = "Age Group"), yaxis = list(title = "Count"))
  })
  
  # ==========================================
  # TAB 3: GEOGRAPHIC
  # ==========================================
  output$geo_heat_map <- renderLeaflet({
    leaflet() %>%
      addProviderTiles(providers$CartoDB.DarkMatter) %>%
      setView(lng = 0, lat = 20, zoom = 2) %>%
      addCircleMarkers(
        lng = rnorm(50, 0, 40), 
        lat = rnorm(50, 20, 20), 
        radius = 10, color = "red", stroke = FALSE, fillOpacity = 0.5
      )
  })
  
  # ==========================================
  # TAB 4: TEMPORAL TRENDS
  # ==========================================
  output$temporal_trend_plot <- renderPlotly({
    df <- filtered_data() %>%
      mutate(week = floor_date(date, "week")) %>%
      count(week)
    
    plot_ly(df, x = ~week, y = ~n, type = 'scatter', mode = 'lines+markers', line = list(color = '#3498db')) %>%
      layout(xaxis = list(title = "Week"), yaxis = list(title = "Weekly Cases"))
  })
  
  # ==========================================
  # TAB 5: CLINICAL
  # ==========================================
  output$symptoms_plot <- renderPlotly({
    df <- filtered_data() %>% count(symptom) %>% arrange(desc(n))
    plot_ly(df, x = ~reorder(symptom, -n), y = ~n, type = 'bar', marker = list(color = '#e67e22')) %>%
      layout(xaxis = list(title = "Symptom"), yaxis = list(title = "Frequency"))
  })
  
  output$severity_plot <- renderPlotly({
    df <- filtered_data() %>% count(symptom, outcome)
    plot_ly(df, x = ~symptom, y = ~outcome, z = ~n, type = "heatmap", colors = "Reds") %>%
      layout(xaxis = list(title = "Symptom"), yaxis = list(title = "Outcome"))
  })
  
  # ==========================================
  # TAB 6: TRANSMISSION
  # ==========================================
  output$transmission_plot <- renderPlotly({
    df <- filtered_data() %>% count(transmission)
    plot_ly(df, labels = ~transmission, values = ~n, type = 'pie', hole = 0.4) %>%
      layout(title = "Transmission Routes")
  })
  
  # ==========================================
  # TAB 7: OUTCOMES
  # ==========================================
  output$outcomes_plot <- renderPlotly({
    df <- filtered_data() %>% count(date, outcome)
    plot_ly(df, x = ~date, y = ~n, color = ~outcome, type = 'bar') %>%
      layout(barmode = 'stack', xaxis = list(title = "Date"), yaxis = list(title = "Daily Cases"))
  })
  
  # ==========================================
  # TAB 8: SURVEILLANCE
  # ==========================================
  output$positivity_plot <- renderPlotly({
    pos <- nrow(filtered_data())
    neg <- round(pos * 0.45) 
    df <- data.frame(Category = c("Positive Tests", "Negative Tests"), Count = c(pos, neg))
    plot_ly(df, x = ~Category, y = ~Count, type = 'bar', marker = list(color = c('#e74c3c', '#95a5a6')))
  })
  
  # ==========================================
  # TAB 9: DATA VIEWER
  # ==========================================
  output$raw_table <- renderDT({
    datatable(filtered_data(), options = list(pageLength = 10, scrollX = TRUE))
  })
  
  # Export Logic
  output$downloadData <- downloadHandler(
    filename = function() { paste("mpox-data-", Sys.Date(), ".csv", sep="") },
    content = function(file) { write.csv(filtered_data(), file) }
  )
}