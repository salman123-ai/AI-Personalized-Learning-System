
#If packages not installed: Run
#install.packages(c("data.table", "ggplot2", "nnet", "shiny"))


# 1. Setup

library(data.table)
library(ggplot2)
library(nnet)
library(shiny)

# Set the working directory to the project folder before execution.

dir.create("output", showWarnings = FALSE)

keys <- c("code_module", "code_presentation", "id_student")
mp <- c("code_module", "code_presentation")

outcomes <- c("Pass", "Distinction", "Fail", "Withdrawn")

theme_set(theme_minimal())


# 2. Import dataset

student <- fread("data/studentInfo.csv", na.strings = c("", "NA", "?"))
clicks <- fread("data/studentVle.csv", na.strings = c("", "NA", "?"))
registration <- fread("data/studentRegistration.csv", na.strings = c("", "NA", "?"))
courses <- fread("data/courses.csv", na.strings = c("", "NA", "?"))
assessment <- fread("data/assessments.csv", na.strings = c("", "NA", "?"))
marks <- fread("data/studentAssessment.csv", na.strings = c("", "NA", "?"))
vle <- fread("data/vle.csv", na.strings = c("", "NA", "?"))

registration[, date_registration := as.numeric(date_registration)]
registration[, date_unregistration := as.numeric(date_unregistration)]
marks[, score := as.numeric(score)]

datasets <- list(
  studentInfo = student,
  studentVle = clicks,
  studentRegistration = registration,
  courses = courses,
  assessments = assessment,
  studentAssessment = marks,
  vle = vle
)

dataset_summary <- data.table(
  Dataset = names(datasets),
  Rows = sapply(datasets, nrow),
  Columns = sapply(datasets, ncol)
)

print(dataset_summary)

fwrite(dataset_summary, "output/dataset_summary.csv")


# 3. Data quality checks

missing_values <- rbindlist(
  lapply(names(datasets), function(n) {
    data.table(
      Dataset = n,
      Variable = names(datasets[[n]]),
      Missing = colSums(is.na(datasets[[n]]))
    )
  })
)

print(missing_values)

fwrite(missing_values, "output/missing_values.csv")

duplicates <- data.table(
  Dataset = c("studentInfo", "studentRegistration",
              "courses", "assessments", "studentVle"),
  Duplicate_Keys = c(
    sum(duplicated(student[, ..keys])),
    sum(duplicated(registration[, ..keys])),
    sum(duplicated(courses[, ..mp])),
    sum(duplicated(assessment$id_assessment)),
    sum(duplicated(clicks[, c(keys, "id_site", "date"),
                          with = FALSE]))
  )
)

print(duplicates)

fwrite(duplicates, "output/duplicate_checks.csv")

stopifnot(all(duplicates$Duplicate_Keys[1:4] == 0))


# 4. Merge student and course information

student <- student[final_result %in% outcomes]

base <- merge(
  student,
  registration,
  by = keys,
  all.x = TRUE
)

base <- merge(
  base,
  courses,
  by = mp,
  all.x = TRUE
)

stopifnot(nrow(base) == nrow(student))
stopifnot(!anyNA(base$module_presentation_length))

limits <- base[, c(
  keys,
  "date_registration",
  "date_unregistration",
  "module_presentation_length"
), with = FALSE]


# 5. Clean VLE activity

clicks[, valid := !is.na(date) &
         !is.na(sum_click) &
         sum_click >= 0 &
         sum_click == floor(sum_click)]

invalid <- clicks[
  valid == FALSE,
  .(invalid_rows = .N),
  by = keys
]

activity <- merge(
  clicks[valid == TRUE, c(keys, "date", "sum_click"),
         with = FALSE],
  limits,
  by = keys
)

activity <- activity[
  date >= 0 &
    date <= module_presentation_length &
    (is.na(date_registration) | date >= date_registration) &
    (is.na(date_unregistration) | date <= date_unregistration)
]

print(nrow(activity))


# 6. Calculate engagement indicators

engagement <- activity[, .(
  total_clicks = sum(sum_click),
  active_days = uniqueN(date[sum_click > 0]),
  early_clicks = sum(sum_click[date <= 27]),
  early_active_days = uniqueN(
    date[date <= 27 & sum_click > 0]
  )
), by = keys]

weekly <- activity[, .(
  total_clicks = sum(sum_click)
), by = .(
  code_module,
  code_presentation,
  week = date %/% 7 + 1
)]

clean <- merge(
  base,
  engagement,
  by = keys,
  all.x = TRUE
)

clean <- merge(
  clean,
  invalid,
  by = keys,
  all.x = TRUE
)

clean[is.na(invalid_rows), invalid_rows := 0]

variables <- c(
  "total_clicks",
  "active_days",
  "early_clicks",
  "early_active_days"
)

# Zero recorded activity and missing activity are different.

for (v in variables) {
  
  clean[
    is.na(get(v)) & invalid_rows == 0,
    (v) := 0
  ]
  
  clean[
    invalid_rows > 0,
    (v) := NA_real_
  ]
}

clean[, presentation := paste(
  code_module,
  code_presentation,
  sep = "_"
)]

clean[, early_eligible :=
        !is.na(date_registration) &
        date_registration <= 0 &
        module_presentation_length >= 27 &
        (is.na(date_unregistration) |
           date_unregistration > 27) &
        !(final_result == "Withdrawn" &
            is.na(date_unregistration))]

fwrite(weekly, "output/weekly_activity.csv")


# 7. Prepare assessment data

assessment_data <- merge(
  marks,
  assessment[, .(
    id_assessment,
    code_module,
    code_presentation
  )],
  by = "id_assessment"
)

assessment_data <- merge(
  assessment_data,
  limits,
  by = keys
)

assessment_data <- assessment_data[
  is_banked == 0 &
    !is.na(date_submitted) &
    date_submitted >= 0 &
    date_submitted <= module_presentation_length &
    (is.na(date_registration) |
       date_submitted >= date_registration) &
    (is.na(date_unregistration) |
       date_submitted <= date_unregistration)
]

assessment_data[, score := as.numeric(score)]

assessment_data[, valid_score :=
                  !is.na(score) &
                  score >= 0 &
                  score <= 100]

assessment_summary <- assessment_data[, .(
  submissions = uniqueN(id_assessment),
  mean_score = if (any(valid_score)) {
    mean(score[valid_score])
  } else {
    NA_real_
  }
), by = keys]

clean <- merge(
  clean,
  assessment_summary,
  by = keys,
  all.x = TRUE
)

clean[is.na(submissions), submissions := 0]

stopifnot(nrow(clean) == nrow(base))
stopifnot(anyDuplicated(clean[, ..keys]) == 0)

fwrite(clean, "output/clean_data.csv")


# 8. Data preparation summary

preparation_summary <- data.table(
  Stage = c(
    "Student-module records",
    "Original VLE records",
    "Invalid VLE records",
    "Eligible VLE records",
    "Final analytical records",
    "Records with missing engagement",
    "Records with zero recorded clicks",
    "Eligible early-engagement records"
  ),
  Count = c(
    nrow(student),
    nrow(clicks),
    sum(clicks$valid == FALSE),
    nrow(activity),
    nrow(clean),
    sum(is.na(clean$total_clicks)),
    sum(clean$total_clicks == 0, na.rm = TRUE),
    sum(clean$early_eligible)
  )
)

print(preparation_summary)

fwrite(
  preparation_summary,
  "output/preparation_summary.csv"
)


# 9. Descriptive statistics

clean[, total_clicks := as.numeric(total_clicks)]
clean[, active_days := as.numeric(active_days)]
clean[, early_clicks := as.numeric(early_clicks)]
clean[, early_active_days := as.numeric(early_active_days)]
clean[, submissions := as.numeric(submissions)]
clean[, mean_score := as.numeric(mean_score)]

clean[, final_result := factor(
  final_result,
  levels = outcomes
)]

summary(clean[, .(
  total_clicks,
  active_days,
  submissions,
  mean_score
)])

outcome_summary <- clean[, .(
  Students = .N
), by = final_result]

outcome_summary[, Percentage :=
                  round(Students / sum(Students) * 100, 2)]

print(outcome_summary)

fwrite(
  outcome_summary,
  "output/outcome_summary.csv"
)

engagement_summary <- clean[, .(
  Students = .N,
  Valid_Engagement_Records = sum(!is.na(total_clicks)),
  Mean_Clicks = mean(total_clicks, na.rm = TRUE),
  Median_Clicks = median(total_clicks, na.rm = TRUE),
  SD_Clicks = sd(total_clicks, na.rm = TRUE),
  IQR_Clicks = IQR(total_clicks, na.rm = TRUE),
  Mean_Active_Days = mean(active_days, na.rm = TRUE),
  Median_Active_Days = median(active_days, na.rm = TRUE),
  Mean_Submissions = mean(submissions, na.rm = TRUE),
  Average_Score = mean(mean_score, na.rm = TRUE)
), by = final_result]

print(engagement_summary)

fwrite(
  engagement_summary,
  "output/engagement_summary.csv"
)


# 10. Module and presentation comparison

module_summary <- clean[, .(
  Students = .N,
  Mean_Clicks = mean(total_clicks, na.rm = TRUE),
  Median_Clicks = median(total_clicks, na.rm = TRUE),
  Mean_Active_Days = mean(active_days, na.rm = TRUE),
  Success_Rate = mean(
    final_result %in% c("Pass", "Distinction")
  ) * 100
), by = .(code_module, code_presentation)]

print(module_summary)

fwrite(
  module_summary,
  "output/module_summary.csv"
)

presentation_outcomes <- clean[, .(
  Students = .N,
  Median_Clicks = median(total_clicks, na.rm = TRUE)
), by = .(presentation, final_result)]

presentation_outcomes[, Percentage :=
                        Students / sum(Students) * 100,
                      by = presentation]

fwrite(
  presentation_outcomes,
  "output/presentation_outcomes.csv"
)


# 11. Data visualisation

p1 <- ggplot(
  outcome_summary,
  aes(final_result, Students, fill = final_result)
) +
  geom_col() +
  geom_text(aes(label = Students), vjust = -0.4) +
  labs(
    title = "Distribution of Academic Outcomes",
    x = "Academic Outcome",
    y = "Student-Module Records"
  ) +
  theme(legend.position = "none")

print(p1)

ggsave(
  "output/01_academic_outcomes.png",
  p1, width = 8, height = 5, dpi = 300
)


p2 <- ggplot(
  clean[!is.na(total_clicks)],
  aes(final_result, log10(total_clicks + 1),
      fill = final_result)
) +
  geom_boxplot() +
  labs(
    title = "VLE Engagement by Academic Outcome",
    x = "Academic Outcome",
    y = "Log10(Total Clicks + 1)"
  ) +
  theme(legend.position = "none")

print(p2)

ggsave(
  "output/02_clicks_by_outcome.png",
  p2, width = 8, height = 5, dpi = 300
)


p3 <- ggplot(
  clean[!is.na(active_days)],
  aes(final_result, active_days, fill = final_result)
) +
  geom_boxplot() +
  labs(
    title = "Active Learning Days by Academic Outcome",
    x = "Academic Outcome",
    y = "Active Days"
  ) +
  theme(legend.position = "none")

print(p3)

ggsave(
  "output/03_active_days.png",
  p3, width = 8, height = 5, dpi = 300
)


p4 <- ggplot(
  presentation_outcomes,
  aes(presentation, Percentage, fill = final_result)
) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Academic Outcomes across Presentations",
    x = "Module Presentation",
    y = "Percentage",
    fill = "Outcome"
  )

print(p4)

ggsave(
  "output/04_presentation_outcomes.png",
  p4, width = 9, height = 7, dpi = 300
)


weekly_summary <- weekly[, .(
  Clicks = sum(total_clicks)
), by = .(code_module, week)]

p5 <- ggplot(
  weekly_summary,
  aes(week, Clicks, colour = code_module)
) +
  geom_line(linewidth = 0.8) +
  labs(
    title = "Weekly VLE Engagement",
    x = "Teaching Week",
    y = "Recorded Clicks",
    colour = "Module"
  )

print(p5)

ggsave(
  "output/05_weekly_engagement.png",
  p5, width = 9, height = 5, dpi = 300
)


# 12. Kruskal-Wallis tests

click_test <- kruskal.test(
  total_clicks ~ final_result,
  data = clean
)

days_test <- kruskal.test(
  active_days ~ final_result,
  data = clean
)

submission_test <- kruskal.test(
  submissions ~ final_result,
  data = clean
)

print(click_test)
print(days_test)
print(submission_test)

test_results <- data.table(
  Variable = c(
    "Total Clicks",
    "Active Days",
    "Assessment Submissions"
  ),
  Statistic = c(
    click_test$statistic,
    days_test$statistic,
    submission_test$statistic
  ),
  df = c(
    click_test$parameter,
    days_test$parameter,
    submission_test$parameter
  ),
  P_Value = c(
    click_test$p.value,
    days_test$p.value,
    submission_test$p.value
  )
)

print(test_results)

fwrite(
  test_results,
  "output/kruskal_wallis_results.csv"
)


# 13. Multinomial logistic regression

model_variables <- c(
  "id_student",
  "final_result",
  "total_clicks",
  "active_days",
  "studied_credits",
  "num_of_prev_attempts",
  "highest_education",
  "presentation"
)

model_data <- as.data.frame(
  clean[, ..model_variables]
)

model_data <- model_data[complete.cases(model_data), ]

model_data$final_result <- relevel(
  factor(model_data$final_result),
  ref = "Pass"
)

model_data$highest_education <- factor(
  model_data$highest_education
)

model_data$presentation <- factor(
  model_data$presentation
)

model_data$log_clicks <- log2(
  model_data$total_clicks + 1
)

model_data$days_per_week <- model_data$active_days / 7
model_data$credits_30 <- model_data$studied_credits / 30

print(table(model_data$final_result))

model_clicks <- multinom(
  final_result ~ log_clicks +
    credits_30 +
    num_of_prev_attempts +
    highest_education +
    presentation,
  data = model_data,
  maxit = 500,
  MaxNWts = 10000,
  Hess = TRUE,
  trace = FALSE
)

print(summary(model_clicks))


model_days <- multinom(
  final_result ~ days_per_week +
    credits_30 +
    num_of_prev_attempts +
    highest_education +
    presentation,
  data = model_data,
  maxit = 500,
  MaxNWts = 10000,
  Hess = TRUE,
  trace = FALSE
)

print(summary(model_days))


# 14. Regression coefficients and confidence intervals

regression_table <- function(model, model_name) {
  
  s <- summary(model)
  
  b <- s$coefficients
  se <- s$standard.errors
  
  result <- data.table(
    Model = model_name,
    Outcome = rep(rownames(b), each = ncol(b)),
    Variable = rep(colnames(b), times = nrow(b)),
    Coefficient = as.vector(t(b)),
    Standard_Error = as.vector(t(se))
  )
  
  result[, Relative_Risk_Ratio := exp(Coefficient)]
  
  result[, Lower_CI := exp(
    Coefficient - 1.96 * Standard_Error
  )]
  
  result[, Upper_CI := exp(
    Coefficient + 1.96 * Standard_Error
  )]
  
  result[, P_Value := 2 * pnorm(
    -abs(Coefficient / Standard_Error)
  )]
  
  return(result)
}

regression_results <- rbindlist(list(
  regression_table(model_clicks, "Total Clicks"),
  regression_table(model_days, "Active Days")
))

print(regression_results)

fwrite(
  regression_results,
  "output/regression_results.csv"
)

main_effects <- regression_results[
  Variable %in% c("log_clicks", "days_per_week")
]

print(main_effects)

fwrite(
  main_effects,
  "output/engagement_model_results.csv"
)


# 15. Model diagnostics

diagnostics <- data.table(
  Model = c("Total Clicks", "Active Days"),
  Observations = nrow(model_data),
  AIC = c(AIC(model_clicks), AIC(model_days)),
  Deviance = c(model_clicks$deviance,
               model_days$deviance),
  Convergence = c(model_clicks$convergence,
                  model_days$convergence),
  Maximum_SE = c(
    max(summary(model_clicks)$standard.errors),
    max(summary(model_days)$standard.errors)
  )
)

print(diagnostics)

fwrite(
  diagnostics,
  "output/model_diagnostics.csv"
)

correlation <- cor(
  model_data[, c(
    "log_clicks",
    "days_per_week",
    "credits_30",
    "num_of_prev_attempts"
  )],
  use = "complete.obs"
)

print(correlation)

write.csv(
  correlation,
  "output/correlation_matrix.csv"
)

model_matrix <- model.matrix(
  ~ log_clicks + credits_30 +
    num_of_prev_attempts +
    highest_education + presentation,
  data = model_data
)

rank_check <- data.table(
  Columns = ncol(model_matrix),
  Rank = qr(model_matrix)$rank,
  Condition_Number = kappa(model_matrix)
)

print(rank_check)

fwrite(rank_check, "output/model_rank_check.csv")


# 16. Presentation interaction analysis (H2)

cell_counts <- table(
  model_data$presentation,
  model_data$final_result
)

print(cell_counts)

if (all(cell_counts >= 10) &&
    model_clicks$convergence == 0) {
  
  interaction_model <- multinom(
    final_result ~ log_clicks * presentation +
      credits_30 +
      num_of_prev_attempts +
      highest_education,
    data = model_data,
    maxit = 500,
    MaxNWts = 10000,
    trace = FALSE
  )
  
  if (interaction_model$convergence == 0) {
    
    interaction_test <- anova(
      model_clicks,
      interaction_model,
      test = "Chisq"
    )
    
    print(interaction_test)
    
    write.csv(
      as.data.frame(interaction_test),
      "output/presentation_interaction_test.csv"
    )
    
  } else {
    
    message("Interaction model did not converge.")
    
  }
  
} else {
  
  message("Interaction model skipped due to sparse cells or convergence.")
  
}


# 17. Early-engagement sensitivity analysis

early_data <- clean[
  early_eligible == TRUE &
    !is.na(early_clicks)
]

early_summary <- early_data[, .(
  Students = .N,
  Median_Clicks = median(early_clicks),
  Median_Active_Days = median(early_active_days)
), by = final_result]

print(early_summary)

fwrite(
  early_summary,
  "output/early_engagement_summary.csv"
)

early_model_data <- as.data.frame(
  early_data[, .(
    final_result,
    early_clicks,
    studied_credits,
    num_of_prev_attempts,
    highest_education,
    presentation
  )]
)

early_model_data <- early_model_data[
  complete.cases(early_model_data), ]

early_model_data$final_result <- factor(
  early_model_data$final_result,
  levels = c("Pass", "Distinction", "Fail", "Withdrawn")
)

print(table(early_model_data$final_result))

early_model_data$log_clicks <- log2(
  early_model_data$early_clicks + 1
)

early_model_data$credits_30 <-
  early_model_data$studied_credits / 30

if (nrow(early_model_data) > 0 &&
    all(table(early_model_data$final_result) >= 10)) {
  
  early_model <- multinom(
    final_result ~ log_clicks +
      credits_30 +
      num_of_prev_attempts +
      highest_education +
      presentation,
    data = early_model_data,
    maxit = 500,
    MaxNWts = 10000,
    Hess = TRUE,
    trace = FALSE
  )
  
  early_results <- regression_table(
    early_model,
    "First 28 Days"
  )
  
  print(early_results[Variable == "log_clicks"])
  print(early_model$convergence)
  
  fwrite(
    early_results,
    "output/early_regression_results.csv"
  )
  
} else {
  
  message("Insufficient outcome records for early model.")
  
}


# 18. Sensitivity analysis for repeated students

single_student <- model_data[
  order(model_data$id_student,
        model_data$presentation), ]

single_student <- single_student[
  !duplicated(single_student$id_student), ]

single_model <- multinom(
  final_result ~ log_clicks +
    credits_30 +
    num_of_prev_attempts +
    highest_education +
    presentation,
  data = single_student,
  maxit = 500,
  MaxNWts = 10000,
  Hess = TRUE,
  trace = FALSE
)

single_results <- regression_table(
  single_model,
  "One Record per Student"
)

print(single_results[Variable == "log_clicks"])
print(single_model$convergence)

fwrite(
  single_results,
  "output/repeated_student_sensitivity.csv"
)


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


# 21. Software testing

checks <- data.table(
  Test = c(
    "All seven datasets loaded",
    "Student-module key uniqueness",
    "Student records preserved after merging",
    "Valid academic outcomes",
    "Non-negative click counts",
    "Non-negative active days",
    "Valid assessment scores",
    "Outcome percentages total 100",
    "Click regression convergence",
    "Active days regression convergence"
  ),
  
  Passed = c(
    length(datasets) == 7,
    anyDuplicated(clean[, ..keys]) == 0,
    nrow(clean) == nrow(student),
    all(clean$final_result %in% outcomes),
    all(clean$total_clicks >= 0, na.rm = TRUE),
    all(clean$active_days >= 0, na.rm = TRUE),
    all(clean$mean_score >= 0 &
          clean$mean_score <= 100, na.rm = TRUE),
    abs(sum(outcome_summary$Percentage) - 100) < 0.1,
    model_clicks$convergence == 0,
    model_days$convergence == 0
  )
)


# Independently verify one student's click total

sample_record <- clean[!is.na(total_clicks)][1]

original_rows <- clicks[
  id_student == sample_record$id_student &
    code_module == sample_record$code_module &
    code_presentation == sample_record$code_presentation &
    valid == TRUE &
    date >= 0 &
    date <= sample_record$module_presentation_length
]

if (!is.na(sample_record$date_registration)) {
  
  original_rows <- original_rows[
    date >= sample_record$date_registration
  ]
}

if (!is.na(sample_record$date_unregistration)) {
  
  original_rows <- original_rows[
    date <= sample_record$date_unregistration
  ]
}

independent_total <- sum(original_rows$sum_click)

checks <- rbind(
  checks,
  data.table(
    Test = "Independent click aggregation",
    Passed = independent_total ==
      sample_record$total_clicks
  )
)


# Test dashboard filtering

dashboard_test <- function() {
  
  testServer(server, {
    
    session$setInputs(
      module = "All",
      presentation = "All",
      metric = "total_clicks"
    )
    
    stopifnot(
      nrow(filtered_data()) == nrow(clean)
    )
    
    stopifnot(
      sum(filtered_outcomes()$Students) == nrow(clean)
    )
    
    selected_module <- as.character(clean$code_module[1])
    
    session$setInputs(module = selected_module)
    
    expected <- sum(
      clean$code_module == selected_module
    )
    
    stopifnot(
      nrow(filtered_data()) == expected
    )
    
    stopifnot(
      sum(filtered_outcomes()$Students) == expected
    )
  })
  
  TRUE
}

dashboard_pass <- tryCatch(
  dashboard_test(),
  error = function(e) {
    message(conditionMessage(e))
    FALSE
  }
)

checks <- rbind(
  checks,
  data.table(
    Test = "Dashboard filtering and outcome totals",
    Passed = dashboard_pass
  )
)

checks[, Status := ifelse(Passed, "PASS", "FAIL")]

print(checks)

fwrite(
  checks,
  "output/software_test_results.csv"
)

capture.output(
  sessionInfo(),
  file = "output/session_information.txt"
)


# 22. Launch dashboard

runApp(shinyApp(ui = ui, server = server))