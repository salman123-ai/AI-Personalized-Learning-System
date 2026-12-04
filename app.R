library(data.table)
library(ggplot2)
library(shiny)

theme_set(theme_minimal())

keys <- c("code_module", "code_presentation", "id_student")

outcomes <- c("Pass", "Distinction", "Fail", "Withdrawn")

clean <- fread("output/clean_data.csv")
weekly <- fread("output/weekly_activity.csv")
main_effects <- fread("output/engagement_model_results.csv")
diagnostics <- fread("output/model_diagnostics.csv")

clean[, final_result := factor(final_result, levels = outcomes)]

clean[, total_clicks := as.numeric(total_clicks)]
clean[, active_days := as.numeric(active_days)]
clean[, submissions := as.numeric(submissions)]
clean[, mean_score := as.numeric(mean_score)]

# 19. R Shiny dashboard interface

ui <- fluidPage(
  
  titlePanel("OULAD Student Engagement Dashboard"),
  
  sidebarLayout(
    
    sidebarPanel(
      
      selectInput(
        "module",
        "Select Module:",
        choices = c("All", sort(unique(clean$code_module)))
      ),
      
      selectInput(
        "presentation",
        "Select Presentation:",
        choices = c(
          "All",
          sort(unique(clean$code_presentation))
        )
      ),
      
      selectInput(
        "metric",
        "Engagement Indicator:",
        choices = c(
          "Total Clicks" = "total_clicks",
          "Active Days" = "active_days",
          "Assessment Submissions" = "submissions"
        )
      ),
      
      hr(),
      
      h4("Selected Student Records"),
      
      textOutput("student_count"),
      
      h4("Academic Success Rate"),
      
      textOutput("success_rate"),
      
      helpText("Success includes Pass and Distinction."),
      
      downloadButton("download", "Download Summary")
    ),
    
    mainPanel(
      
      tabsetPanel(
        
        tabPanel(
          "Overview",
          br(),
          plotOutput("outcome_plot"),
          tableOutput("outcome_table")
        ),
        
        tabPanel(
          "Engagement",
          br(),
          plotOutput("engagement_plot"),
          tableOutput("engagement_table")
        ),
        
        tabPanel(
          "Weekly Trends",
          br(),
          plotOutput("weekly_plot")
        ),
        
        tabPanel(
          "Regression",
          br(),
          h3("Multinomial Regression Results"),
          p("Reference academic outcome: Pass."),
          p("Regression results use the full analytical sample and do not change with the filters."),
          tableOutput("regression_table"),
          h3("Model Diagnostics"),
          tableOutput("diagnostics_table")
        ),
        
        tabPanel(
          "Data Quality",
          br(),
          tableOutput("quality_table")
        ),
        
        tabPanel(
          "About",
          br(),
          h3("Open University Learning Analytics Dataset"),
          p("Source: Kuzilek, Hlosta and Zdrahal (2017)."),
          p("Historical Open University records from 2013-2014."),
          p("The dashboard examines associations between recorded VLE engagement and academic outcomes."),
          p("Recorded clicks do not directly measure learning quality or student motivation.")
        )
      )
    )
  )
)


# 20. Dashboard server

server <- function(input, output, session) {
  
  filtered_data <- reactive({
    
    d <- copy(clean)
    
    if (!is.null(input$module) &&
        input$module != "All") {
      
      d <- d[code_module == input$module]
    }
    
    if (!is.null(input$presentation) &&
        input$presentation != "All") {
      
      d <- d[
        code_presentation == input$presentation
      ]
    }
    
    d
  })
  
  
  filtered_outcomes <- reactive({
    
    d <- filtered_data()
    
    result <- d[, .(
      Students = .N
    ), by = final_result]
    
    result[, Percentage :=
             round(Students / sum(Students) * 100, 2)]
    
    result
  })
  
  
  output$student_count <- renderText({
    
    format(nrow(filtered_data()), big.mark = ",")
    
  })
  
  
  output$success_rate <- renderText({
    
    d <- filtered_data()
    
    if (nrow(d) == 0) {
      return("No records")
    }
    
    rate <- mean(
      d$final_result %in% c("Pass", "Distinction")
    ) * 100
    
    paste0(round(rate, 2), "%")
    
  })
  
  
  output$outcome_plot <- renderPlot({
    
    d <- filtered_outcomes()
    
    validate(need(nrow(d) > 0, "No matching records."))
    
    ggplot(
      d,
      aes(final_result, Students, fill = final_result)
    ) +
      geom_col() +
      geom_text(
        aes(label = Students),
        vjust = -0.4
      ) +
      labs(
        title = "Academic Outcomes",
        x = "Outcome",
        y = "Student-Module Records"
      ) +
      theme(legend.position = "none")
    
  })
  
  
  output$outcome_table <- renderTable({
    
    filtered_outcomes()
    
  })
  
  
  output$engagement_plot <- renderPlot({
    
    d <- filtered_data()
    
    req(input$metric)
    
    d <- d[!is.na(get(input$metric))]
    
    validate(need(nrow(d) > 0, "No valid engagement records."))
    
    if (input$metric == "total_clicks") {
      
      d[, plot_value := log10(total_clicks + 1)]
      axis_label <- "Log10(Total Clicks + 1)"
      
    } else {
      
      d[, plot_value := get(input$metric)]
      axis_label <- input$metric
      
    }
    
    ggplot(
      d,
      aes(final_result, plot_value, fill = final_result)
    ) +
      geom_boxplot() +
      labs(
        title = "Engagement by Academic Outcome",
        x = "Outcome",
        y = axis_label
      ) +
      theme(legend.position = "none")
    
  })
  
  
  output$engagement_table <- renderTable({
    
    d <- filtered_data()
    
    d[, .(
      Students = .N,
      Valid_Records = sum(!is.na(total_clicks)),
      Median_Clicks = median(total_clicks, na.rm = TRUE),
      Median_Active_Days = median(active_days, na.rm = TRUE),
      Mean_Score = mean(mean_score, na.rm = TRUE)
    ), by = final_result]
    
  })
  
  
  output$weekly_plot <- renderPlot({
    
    w <- copy(weekly)
    
    if (!is.null(input$module) &&
        input$module != "All") {
      
      w <- w[code_module == input$module]
    }
    
    if (!is.null(input$presentation) &&
        input$presentation != "All") {
      
      w <- w[
        code_presentation == input$presentation
      ]
    }
    
    validate(need(nrow(w) > 0, "No matching activity."))
    
    w <- w[, .(
      Clicks = sum(total_clicks)
    ), by = .(code_module, week)]
    
    ggplot(
      w,
      aes(week, Clicks, colour = code_module)
    ) +
      geom_line(linewidth = 0.9) +
      labs(
        title = "Weekly Engagement Trends",
        x = "Teaching Week",
        y = "Recorded Clicks",
        colour = "Module"
      )
    
  })
  
  
  output$regression_table <- renderTable({
    
    main_effects[, .(
      Model,
      Outcome,
      Relative_Risk_Ratio,
      Lower_CI,
      Upper_CI,
      P_Value
    )]
    
  }, digits = 4)
  
  
  output$diagnostics_table <- renderTable({
    
    diagnostics
    
  })
  
  
  output$quality_table <- renderTable({
    
    d <- filtered_data()
    
    data.table(
      Measure = c(
        "Student-module records",
        "Missing click values",
        "Missing assessment scores",
        "Zero recorded clicks",
        "Duplicate student-module keys"
      ),
      Count = c(
        nrow(d),
        sum(is.na(d$total_clicks)),
        sum(is.na(d$mean_score)),
        sum(d$total_clicks == 0, na.rm = TRUE),
        sum(duplicated(d[, ..keys]))
      )
    )
    
  })
  
  
  output$download <- downloadHandler(
    
    filename = function() {
      "outcome_summary.csv"
    },
    
    content = function(file) {
      fwrite(filtered_outcomes(), file)
    }
  )
}

shinyApp(ui = ui, server = server)