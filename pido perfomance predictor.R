#############################################
#  STUDENT PERFORMANCE PREDICTION SYSTEM   #
#############################################

# 0. LOAD PACKAGES -------------------------------------------------------

library(shiny)
library(randomForest)
library(readr)
library(dplyr)
library(ggplot2)
library(lubridate)  # not critical here but useful if you add dates later

# 1. LOAD OR CREATE STUDENT DATA ----------------------------------------

data_file <- "students_data.csv"

if (file.exists(data_file)) {
  message("✔ Found students_data.csv in: ", getwd(), " — loading it...\n")
  students <- read_csv(data_file, show_col_types = FALSE)
} else {
  message("⚠ 'students_data.csv' NOT found in: ", getwd())
  message("➡ Creating a SMALL SAMPLE dataset so the app can run.")
  message("   Later you can open students_data.csv and replace with your real data.\n")
  
  students <- tibble::tibble(
    student_id          = c("S001","S002","S003","S004","S005","S006","S007","S008","S009","S010"),
    age                 = c(17,18,17,19,18,17,18,19,17,18),
    gender              = c("Male","Female","Female","Male","Male","Female","Male","Male","Female","Male"),
    parental_education  = c("Bachelor","Secondary","Primary","Diploma","Bachelor",
                            "Secondary","Primary","Diploma","Bachelor","Secondary"),
    study_hours         = c(3,5,2,1,4,4,2,1,3,5),
    attendance          = c(85,92,70,55,95,88,60,55,90,96),
    final_grade         = c("B","A","C","D","A","B","C","D","A","A")
  )
  
  # Save sample as CSV so you can edit it later
  write_csv(students, data_file)
  message("✔ Sample 'students_data.csv' has been created in: ", getwd(), "\n")
}

# 2. CHECK REQUIRED COLUMNS ---------------------------------------------

needed_cols <- c(
  "student_id",
  "age",
  "gender",
  "parental_education",
  "study_hours",
  "attendance",
  "final_grade"
)
missing_cols <- setdiff(needed_cols, names(students))

if (length(missing_cols) > 0) {
  stop(paste(
    "These required columns are missing in students_data.csv:",
    paste(missing_cols, collapse = ", ")
  ))
}

# 3. CLEAN & PREP DATA --------------------------------------------------

students <- students %>%
  mutate(
    age                = as.numeric(age),
    study_hours        = as.numeric(study_hours),
    attendance         = as.numeric(attendance),
    gender             = factor(gender),
    parental_education = factor(parental_education),
    final_grade        = factor(final_grade)  # classification target
  ) %>%
  filter(
    !is.na(age),
    !is.na(study_hours),
    !is.na(attendance),
    !is.na(final_grade)
  )

# 4. TRAIN / TEST SPLIT --------------------------------------------------

set.seed(123)

n <- nrow(students)
if (n < 30) {
  warning("You have few rows of data; model accuracy may be limited.")
}

train_idx  <- sample(seq_len(n), size = floor(0.8 * n))
train_data <- students[train_idx, ]
test_data  <- students[-train_idx, ]

# 5. TRAIN RANDOM FOREST CLASSIFIER -------------------------------------

rf_formula <- final_grade ~ age + gender + parental_education + study_hours + attendance

rf_model <- randomForest(
  formula    = rf_formula,
  data       = train_data,
  ntree      = 500,
  mtry       = 3,
  importance = TRUE
)

# 6. EVALUATE ON TEST SET (prints in console) ---------------------------

if (nrow(test_data) > 0) {
  test_pred <- predict(rf_model, newdata = test_data, type = "class")
  accuracy  <- mean(test_pred == test_data$final_grade)
  message("Test Accuracy: ", round(accuracy * 100, 2), "%")
}

# 7. SHINY UI -----------------------------------------------------------

ui <- fluidPage(
  titlePanel("Student Academic Performance Prediction System"),
  
  sidebarLayout(
    sidebarPanel(
      numericInput(
        "age", "Student Age:",
        value = round(mean(students$age, na.rm = TRUE)),
        min   = min(students$age, na.rm = TRUE),
        max   = max(students$age, na.rm = TRUE)
      ),
      selectInput(
        "gender", "Gender:",
        choices = sort(unique(as.character(students$gender)))
      ),
      selectInput(
        "parental_education", "Parental Education Level:",
        choices = sort(unique(as.character(students$parental_education)))
      ),
      sliderInput(
        "study_hours", "Average Study Hours per Day:",
        min   = 0,
        max   = max(students$study_hours, na.rm = TRUE),
        value = round(mean(students$study_hours, na.rm = TRUE), 1),
        step  = 0.5
      ),
      sliderInput(
        "attendance", "Attendance (%)",
        min   = 0,
        max   = 100,
        value = round(mean(students$attendance, na.rm = TRUE)),
        step  = 1
      ),
      actionButton("predict_btn", "Predict Grade", class = "btn-primary")
    ),
    
    mainPanel(
      h3("Predicted Final Grade"),
      verbatimTextOutput("prediction_text"),
      hr(),
      h3("Predicted Grade Probabilities"),
      tableOutput("prob_table"),
      hr(),
      h3("Grade Distribution in Dataset"),
      plotOutput("grade_plot")
    )
  )
)

# 8. SHINY SERVER -------------------------------------------------------

server <- function(input, output, session) {
  
  # Reactive prediction
  pred_result <- eventReactive(input$predict_btn, {
    req(input$age, input$gender, input$parental_education,
        input$study_hours, input$attendance)
    
    new_data <- data.frame(
      age                = as.numeric(input$age),
      gender             = factor(input$gender, levels = levels(students$gender)),
      parental_education = factor(input$parental_education,
                                  levels = levels(students$parental_education)),
      study_hours        = as.numeric(input$study_hours),
      attendance         = as.numeric(input$attendance)
    )
    
    pred_class <- predict(rf_model, newdata = new_data, type = "response")
    pred_prob  <- predict(rf_model, newdata = new_data, type = "prob")
    
    list(
      class = pred_class,
      prob  = pred_prob
    )
  })
  
  # Text output: predicted grade
  output$prediction_text <- renderText({
    req(pred_result())
    res <- pred_result()
    
    paste0(
      "Predicted Final Grade: ",
      as.character(res$class)
    )
  })
  
  # Table: class probabilities
  output$prob_table <- renderTable({
    req(pred_result())
    res <- pred_result()
    
    prob_df <- as.data.frame(res$prob)
    prob_df <- t(round(prob_df, 3))
    colnames(prob_df) <- "Probability"
    prob_df
  }, rownames = TRUE)
  
  # Plot: grade distribution in dataset
  output$grade_plot <- renderPlot({
    students %>%
      ggplot(aes(x = final_grade)) +
      geom_bar() +
      labs(
        x = "Final Grade",
        y = "Number of Students",
        title = "Distribution of Final Grades in the Dataset"
      )
  })
}

# 9. RUN APP ------------------------------------------------------------

shinyApp(ui, server)
