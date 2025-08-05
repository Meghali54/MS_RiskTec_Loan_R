library(tidyverse)
library(caret)
library(randomForest)
library(DALEX)
library(plotly)
library(shiny)
library(DT)
library(ggplot2)
library(dplyr)

set.seed(1234)

# Create synthetic data
n <- 100
Data <- data.frame(
  CustomerID = 1:n,
  Age = sample(25:65, n, replace = TRUE),
  Income = sample(20000:150000, n, replace = TRUE),
  Occupation = sample(c("Engineer", "Teacher", "Doctor", "Lawyer", "Others"), n, replace = TRUE),
  LoanAmount = sample(5000:50000, n, replace = TRUE),
  LoanTerm = sample(12:60, n, replace = TRUE),
  RepaymentHistory = sample(c("On Time", "Delayed", "Defaulted"), n, replace = TRUE, prob = c(0.7, 0.2, 0.1)),
  CreditScore = sample(300:850, n, replace = TRUE),
  SavingsBalance = round(runif(n, 500, 10000), 2),
  UnusualTransactions = sample(0:6, n, replace = TRUE),
  ResidentialChanges = sample(0:3, n, replace = TRUE),
  EmploymentStability = sample(1:5, n, replace = TRUE),
  IncomeStability = sample(1:5, n, replace = TRUE),
  ExpenseToIncomeRatio = round(runif(n, 0.3, 1), 2),
  TransactionData = sample(1000:50000, n, replace = TRUE)
)

# Creating Default logic
Data$Default <- with(Data, ifelse(CreditScore > 700 & RepaymentHistory == "On Time", 0, 
                                  ifelse(CreditScore < 600 | RepaymentHistory == "Defaulted", 1,
                                         ifelse(LoanAmount > 30000 & SavingsBalance < 1000, 1, 
                                                ifelse(UnusualTransactions > 2 | EmploymentStability < 3, 1,
                                                       ifelse(ExpenseToIncomeRatio > 0.5 & SavingsBalance < 1000, 1,
                                                              ifelse(Occupation == "Others" & Income < 25000, 1,
                                                                     ifelse(LoanAmount > 0.6 * Income & RepaymentHistory == "Delayed", 1, 0))))))))

# Convert categorical columns to factors
Data$Default<-as.factor(Data$Default)
Data$Occupation <- factor(Data$Occupation)
Data$RepaymentHistory <- factor(Data$RepaymentHistory)

# Split data into training and test sets
trainIndex <- sample(1:n, 0.8 * n)
testData <- Data[-trainIndex, ]
trainData <- Data[trainIndex, ]

# Train the random forest model, including all relevant variables
rfModel <- randomForest(Default ~ Age + Income + Occupation + LoanAmount + LoanTerm + RepaymentHistory +
                          CreditScore + SavingsBalance + UnusualTransactions + ResidentialChanges +
                          EmploymentStability + IncomeStability + ExpenseToIncomeRatio + TransactionData, 
                        data = trainData, ntree = 100, importance = TRUE)

# Create DALEX explainer
explainer_rf <- explain(
  rfModel, 
  data = trainData[, -which(names(trainData) %in% c("CustomerID", "Default", "RiskGroup"))], 
  y = as.numeric(trainData$Default) - 1,
  label = "Random Forest", 
  verbose = FALSE
)

# Define UI
ui <- fluidPage(
  titlePanel("AI-powered Early Warning Signal for Loan Default"),
  sidebarLayout(
    sidebarPanel(
      numericInput("age", "Age:", min = 21, max = 65, value = 30),
      numericInput("income", "Income:", min = 20000, max = 150000, value = 50000),
      selectInput("occupation", "Occupation:", choices = c("Engineer", "Teacher", "Doctor", "Lawyer", "Others")),
      numericInput("loanamount", "Loan Amount:", min = 5000, max = 50000, value = 10000),
      numericInput("loanterm", "Loan Term (months):", min = 12, max = 60, value = 24),
      selectInput("repaymenthistory", "Repayment History:", choices = c("On Time", "Delayed", "Defaulted")),
      numericInput("creditscore", "Credit Score:", min = 300, max = 850, value = 650),
      numericInput("transactiondata", "Transaction Data (spending habits):", min = 1000, max = 50000, value = 10000),
      numericInput("savingsbalance", "Savings Balance:", min = 500, max = 10000, value = 1000),
      numericInput("unusualtransactions", "Unusual Transactions:", min = 0, max = 6, value = 2),
      numericInput("residentialchanges", "Residential Changes:", min = 0, max = 3, value = 1),
      numericInput("employmentstability", "Employment Stability:", min = 1, max = 5, value = 3),
      numericInput("incomestability", "Income Stability:", min = 1, max = 5, value = 3),
      numericInput("expensetoincomeratio", "Expense to Income Ratio:", min = 0.3, max = 1, value = 0.5),
      actionButton("predict", "Predict Risk")
    ),
    mainPanel(
      textOutput("risk"),
      plotlyOutput("shap_plot"),
      plotlyOutput("behavior_plot"),
      DTOutput("summary_table")
    )
  )
)
# Define Server
server <- function(input, output) {
  
  # Update the RiskGroup column for training data
  trainData$RiskGroup <- ifelse(trainData$Default == 0, "Low Risk", 
                                ifelse(trainData$CreditScore < 400, "High Risk", "Medium Risk"))
  
  trainData$RiskGroup<-as.factor(trainData$RiskGroup)
  
  # Define the Risk Group classification based on the new criteria
  predictRisk <- eventReactive(input$predict, {
    new_data <- data.frame(
      Age = input$age,
      Income = input$income,
      Occupation = factor(input$occupation, levels = levels(trainData$Occupation)),  # Ensure factor levels match
      LoanAmount = input$loanamount,
      LoanTerm = input$loanterm,
      RepaymentHistory = factor(input$repaymenthistory, levels = levels(trainData$RepaymentHistory)),  # Ensure factor levels match
      CreditScore = input$creditscore,
      TransactionData = input$transactiondata,
      SavingsBalance = input$savingsbalance,
      UnusualTransactions = input$unusualtransactions,
      ResidentialChanges = input$residentialchanges,
      EmploymentStability = input$employmentstability,
      IncomeStability = input$incomestability,
      ExpenseToIncomeRatio = input$expensetoincomeratio
    )
    
    # Predict using the Random Forest model
    prob <- predict(rfModel, new_data, type = "prob")[, 2]
    
    # Segmentation logic
    segment <- ifelse(prob < 0.25, "Low Risk", 
                      ifelse(prob >= 0.3 & prob <= 0.6, "Medium Risk", 
                             ifelse(prob > 0.65, "High Risk", "Medium Risk")))
    
    return(list(prob = prob, segment = segment))
  })
  
  # Render the predicted risk information
  output$risk <- renderText({
    req(input$predict)
    prediction <- predictRisk()
    paste("Predicted Default Probability:", round(prediction$prob, 3),
          "\nRisk Segment:", prediction$segment)
  })
  
  output$shap_plot <- renderPlotly({
    req(input$predict)
    
    tryCatch({
      new_data <- data.frame(
        Age = input$age,
        Income = input$income,
        Occupation = factor(input$occupation, levels = levels(trainData$Occupation)),
        LoanAmount = input$loanamount,
        LoanTerm = input$loanterm,
        RepaymentHistory = factor(input$repaymenthistory, levels = levels(trainData$RepaymentHistory)),
        CreditScore = input$creditscore,
        TransactionData = input$transactiondata,
        SavingsBalance = input$savingsbalance,
        UnusualTransactions = input$unusualtransactions,
        ResidentialChanges = input$residentialchanges,
        EmploymentStability = input$employmentstability,
        IncomeStability = input$incomestability,
        ExpenseToIncomeRatio = input$expensetoincomeratio
      )
      
      # Use break_down instead of shap for more reliable results
      breakdown <- predict_parts(explainer_rf, 
                                new_observation = new_data, 
                                type = "break_down")
      
      # Create the plot
      p <- plot(breakdown) + 
           ggtitle("Feature Contributions for New Customer") +
           theme_minimal() +
           theme(axis.text.y = element_text(size = 9),
                 axis.title = element_text(size = 10))
      
      ggplotly(p, tooltip = c("x", "y"))
      
    }, error = function(e) {
      # Fallback: Show variable importance from the model
      importance_df <- data.frame(
        Variable = rownames(importance(rfModel)),
        Importance = importance(rfModel)[, "MeanDecreaseGini"]
      )
      importance_df <- importance_df[order(-importance_df$Importance), ][1:10, ]
      
      p <- ggplot(importance_df, aes(x = reorder(Variable, Importance), y = Importance)) +
        geom_col(fill = "steelblue", alpha = 0.7) +
        coord_flip() +
        labs(title = "Top 10 Variable Importance", 
             x = "Variables", 
             y = "Importance (Mean Decrease Gini)") +
        theme_minimal()
      
      ggplotly(p)
    })
  })
  
  output$behavior_plot <- renderPlotly({
    plot_ly(data = trainData, x = ~LoanAmount, y = ~CreditScore, color = ~RiskGroup,
            colors = c("Low Risk" = "green", "High Risk" = "red"),
            type = "scatter", mode = "markers") %>%
      layout(title = "Customer Behavior Plot",
             xaxis = list(title = "Loan Amount"),
             yaxis = list(title = "Credit Score"))
  })
  
  output$summary_table <- renderDT({
    summary_data <- trainData %>%
      mutate(RiskGroup = factor(RiskGroup)) %>%
      group_by(RiskGroup) %>%
      summarise(
        Count = n(),
        Avg_Age = round(mean(Age, na.rm = TRUE), 1),
        Avg_Income = round(mean(Income, na.rm = TRUE), 0),
        Avg_LoanAmount = round(mean(LoanAmount, na.rm = TRUE), 0),
        Avg_CreditScore = round(mean(CreditScore, na.rm = TRUE), 1),
        .groups = "drop"
      )
    
    datatable(summary_data, 
              options = list(pageLength = 5, dom = 't'),
              rownames = FALSE) %>%
      formatStyle(
        columns = "RiskGroup",
        backgroundColor = styleEqual(
          c("Low Risk", "Medium Risk", "High Risk"),
          c("lightgreen", "yellow", "lightcoral")
        )
      )
  })
}

# Run the app
shinyApp(ui = ui, server = server)