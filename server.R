server <- shinyServer(function(input, output, session) {
  
  output$severity_text1 <- renderText({
    paste("Accidents by severity in state", input$state1)
  })
  
  output$time_text1 <- renderText({
    paste("Accidents by hour in state", input$state1)
  })
  
  output$stat <- renderText({
    "Statistics"
  })
  
  filtered_data_1 <- reactive({
    data <- dataset %>%
      filter(date >= input$date1[1],
             date <= input$date1[2],
             Severity %in% input$severity1)
    
    if (input$sun_time1 == "Day") {
      data <- data %>% filter(Sunrise_Sunset == "Day")
    } else if (input$sun_time1 == "Night") {
      data <- data %>% filter(Sunrise_Sunset == "Night")
    }
    
    return(data)
  })
  
  output$L_map <- renderGirafe({
    state_border <- us_states %>% filter(region == input$state1)
    data_filtered <- filtered_data_1() %>% filter(State == input$state1)
    
    p <- ggplot() +
      geom_path(data = state_border, aes(x = long, y = lat, group = group), 
                color = "black", linewidth = 0.5) +
      geom_point_interactive(
        data = data_filtered,
        aes(
          x = Start_Lng,
          y = Start_Lat,
          color = factor(Severity),
          tooltip = paste("Severity:", Severity, "<br>Lat:", Start_Lat, "<br>Lng:", Start_Lng),
          data_id = as.character(ID)
        ),
        size = 0.75
      ) +
      scale_color_manual(values = c("1" = "#5B9BD5", "2" = "#6b8e10", "3" = "#F4A460", "4" = "#B22222")) +
      labs(color = "Severity") +
      guides(color = guide_legend(override.aes = list(size = 4))) +
      theme_void() + 
      theme(
        legend.position = "bottom",
        legend.text = element_text(size = 14),
        legend.title = element_text(size = 14),
        plot.margin = margin(10, 10, 10, 10)
      )
    
    girafe(
      ggobj = p,
      options = list(
        opts_toolbar(saveaspng = FALSE),
        opts_selection(type = 'multiple', selected = character(0)),
        opts_hover(css = "fill-opacity:1;stroke:black;"),
        opts_tooltip(css = "background:white;padding:5px;border-radius:5px;")
      )
    )
  }) %>% bindCache(
    input$state1, input$date1, input$severity1, input$sun_time1
  )
  
  output$L_time <- renderGirafe({
    data <- filtered_data_1() %>% filter(State == input$state1)
    
    if (!is.null(input$L_map_selected) && length(input$L_map_selected) > 1) {
      data <- data %>% filter(as.character(ID) %in% input$L_map_selected)
    }
    
    data <- data %>%
      group_by(Hour) %>%
      summarise(accidents = n(), .groups = "drop") %>%
      mutate(tooltip = paste0("Hour: ", Hour, "<br>Count: ", accidents))
    
    if (sum(data$accidents, na.rm = TRUE) > 0) {
      q <- ggplot(data, aes(x = Hour, y = accidents)) +
        geom_bar_interactive(stat = "identity", aes(tooltip = tooltip, data_id = accidents), fill = "black", color = "white") +
        xlab("Hour") +
        ylab("Number of accidents") +
        theme_minimal()
    } else {
      q <- ggplot(data, aes(x = Hour, y = accidents)) +
        xlab("Hour") +
        ylab("Number of accidents") +
        geom_blank()
    }
    
    girafe(
      ggobj = q,
      options = list(
        opts_sizing(rescale = FALSE),
        opts_hover(css = girafe_css_bicolor())
      ),
      width_svg = 8,
      height_svg = 3
    )
  }) %>% bindCache(
    input$state1, input$date1, input$severity1, input$sun_time1, input$L_map_selected
  )
  
  output$text_selected_accidents <- renderText({
    data <- filtered_data_1() %>% filter(State == input$state1)
    
    if (!is.null(input$L_map_selected) && length(input$L_map_selected) > 1) {
      selected_data <- data %>% filter(as.character(ID) %in% input$L_map_selected)
      nrow(selected_data)
    } else {
      nrow(data)
    }
  })
  
  output$accident_note <- renderText({
    if (!is.null(input$L_map_selected) && length(input$L_map_selected) > 1) {
      "Selected interactively"
    } else {
      "No selection – showing all"
    }
  })
  
  output$max_day <- renderText({
    data <- filtered_data_1() %>% filter(State == input$state1)
    if (nrow(data) == 0 || is.null(data$Start_Time)) return("")
    
    day_summary <- data %>%
      mutate(date = as.Date(Start_Time)) %>%
      group_by(date) %>%
      summarise(n = n(), .groups = 'drop') %>%
      arrange(desc(n)) %>%
      slice(1)
    
    as.character(format(day_summary$date, "%d-%m"))
  })
  
  output$max_day_n <- renderText({
    data <- filtered_data_1() %>% filter(State == input$state1)
    if (nrow(data) == 0 || is.null(data$Start_Time)) return("")
    
    day_summary <- data %>%
      mutate(date = as.Date(Start_Time)) %>%
      group_by(date) %>%
      summarise(n = n(), .groups = 'drop') %>%
      arrange(desc(n)) %>%
      slice(1)
    
    paste0('Count: ', day_summary$n)
  })
  
  selected_accident <- reactive({
    sel <- input$L_map_selected 
    if (is.null(sel)) return(NULL)
    if (length(sel) != 1) return(NULL)
    
    dataset %>% filter(ID == sel)
  })
  
  output$accident_details <- renderUI({
    d <- selected_accident()
    
    if (is.null(d) || nrow(d) == 0) {
      city <- ""
      date <- ""
      hour <- ""
      ints <- ""
    } else {
      city <- d$City
      date <- format(d$Start_Time, "%Y-%m-%d")
      hour <- format(d$Start_Time, "%H:%M")
      ints <- d$Severity
    }
    
    text_line <- paste0(
      "City: ", city, " | ",
      "Date: ", date, " | ",
      "Time: ", hour, " | ",
      "Severity: ", ints
    )
    
    tags$p(text_line, style = "font-size: 18px;")
  })
  
  output$temp_value <- renderText({
    d <- selected_accident()
    if (is.null(d) || nrow(d) == 0) return("")
    paste0(round(d$Temperature_F, 1), " °F")
  })
  
  output$temp_percent <- renderText({
    d <- selected_accident()
    if (is.null(d) || nrow(d) == 0) return("")
    data <- filtered_data_1() %>% filter(State == input$state1)
    temp_percent <- sum(data$Temperature_F >= d$Temperature_F, na.rm = TRUE) / nrow(data) * 100
    paste0('top ', round(temp_percent, 0), "%")
  })
  
  output$dist_value <- renderText({
    d <- selected_accident()
    if (is.null(d) || nrow(d) == 0) return("")
    paste0(round(d$Distance_mi, 1), " mi")
  })
  
  output$dist_percent <- renderText({
    d <- selected_accident()
    if (is.null(d) || nrow(d) == 0) return("")
    data <- filtered_data_1() %>% filter(State == input$state1)
    dist_percent <- sum(data$Distance_mi >= d$Distance_mi, na.rm = TRUE) / nrow(data) * 100
    paste0('top ', round(dist_percent, 0), "%")
  })
  
  output$humidity_value <- renderText({
    d <- selected_accident()
    if (is.null(d) || nrow(d) == 0) return("")
    paste0(round(d$Humidity, 1), " %")
  })
  
  output$humidity_percent <- renderText({
    d <- selected_accident()
    if (is.null(d) || nrow(d) == 0) return("")
    data <- filtered_data_1() %>% filter(State == input$state1)
    humidity_percent <- sum(data$Humidity >= d$Humidity, na.rm = TRUE) / nrow(data) * 100
    paste0('top ', round(humidity_percent, 0), "%")
  })
  
  output$visibility_value <- renderText({
    d <- selected_accident()
    if (is.null(d) || nrow(d) == 0) return("")
    paste0(round(d$Visibility, 1), " mi")
  })
  
  output$visibility_percent <- renderText({
    d <- selected_accident()
    if (is.null(d) || nrow(d) == 0) return("")
    data <- filtered_data_1() %>% filter(State == input$state1)
    visibility_percent <- sum(data$Visibility >= d$Visibility, na.rm = TRUE) / nrow(data) * 100
    paste0('top ', round(visibility_percent, 0), "%")
  })
  
})