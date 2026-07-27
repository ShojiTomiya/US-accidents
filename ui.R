ui <- fluidPage(
  
  tags$style(HTML("
    .tittle {
      font-size: 16px;
      font-weight: bold;
    }
    .well-section {
      margin-bottom: 10px;
    }
    .main {
      font-size: 24px;
      font-weight: bold;
      text-align: left;
      margin: 20px 0;
    }
    .ex {
      color: lightblue;
      text-align: center;
      font-size: 80px;
    }
    .ex2 {
      color: lightblue;
      text-align: center;
      font-size: 30px;
    }
    .ex3 {
      color: black;
      text-align: center;
      font-size:20px;
    }
    .base {
      text-align: center;
      font-size: 24px;
      font-weight: bold;
    }
    .base2 {
      text-align: center;
      font-size: 20px;
      font-weight: bold;
    }
    .note {
      text-align: center;
      font-size: 14px;
      font-weight: bold;
    }
    .det {
      text-align: left;
      font-size: 24px;
      font-weight: bold;
    }
    .quant {
      color: lightblue;
      text-align: center;
      font-size: 30px;
    }
    .val {
      text-align: center;
      font-size: 10px;
      font-weight: bold;
    }
  ")),
  
  tags$div("Road accident summary for the selected state", class = "main"),
  
  fluidRow(
    column(6,
           wellPanel(
             class = "well-section",
             dateRangeInput("date1", "Date range:",
                            start = min(dataset$date),
                            end = max(dataset$date),
                            min = min(dataset$date),
                            max = max(dataset$date),
                            format = "yyyy-mm-dd",
                            separator = " to "),
             selectInput("state1", "State:",
                         choices = unique(dataset$State),
                         selected = unique(dataset$State)[2]),
             fluidRow(
               column(6,
                      checkboxGroupInput("severity1", "Severity:",
                                         choices = sort(unique(dataset$Severity)),
                                         selected = sort(unique(dataset$Severity)),
                                         inline = TRUE)
               ),
               column(6,
                      radioButtons("sun_time1", "Time of day:",
                                   choices = list("All" = "Wszystkie", "Day" = "Day", "Night" = "Night"),
                                   selected = "Wszystkie",
                                   inline = TRUE)
               )
             )
           ),
           span(class = 'tittle', textOutput('severity_text1')),
           girafeOutput("L_map")
    ),
    
    column(6,
           
           fluidRow(
             column(6,
                    p(class = "base", "Number of accidents:"),
                    span(class = "ex", textOutput("text_selected_accidents")),
                    span(class = 'note', textOutput('accident_note'))
             ),
             column(6,
                    br(),
                    p(class = "base2", "Most accidents on:"),
                    span(class = "ex2", textOutput("max_day")),
                    span(class = "note", textOutput("max_day_n"))
             )
           ),
           
           br(), br(), br(),
           
           span(class = 'tittle', textOutput('time_text1')),
           girafeOutput("L_time"),
           
           br(),
           
           tags$div(style = "margin-top: 20px;",
                    h4("Selected accident details:", class = 'det'),
                    uiOutput("accident_details")
           ),
           br(),
           fluidRow(
             column(3,
                    p(class = "note", "Temperature:"),
                    span(class = "quant", textOutput("temp_value")),
                    span(class = 'val', textOutput("temp_percent"))
             ),
             column(3,
                    p(class = "note", "Distance:"),
                    span(class = "quant", textOutput("dist_value")),
                    span(class = 'val', textOutput("dist_percent"))
             ),
             column(3,
                    p(class = "note", "Humidity:"),
                    span(class = "quant", textOutput("humidity_value")),
                    span(class = 'val', textOutput("humidity_percent"))
             ),
             column(3,
                    p(class = "note", "Visibility:"),
                    span(class = "quant", textOutput("visibility_value")),
                    span(class = 'val', textOutput("visibility_percent"))
             )
           )
    )
  )
)
