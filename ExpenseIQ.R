# ExpenseIQ - Improved Version
# Author: Deepak (Enhanced)
# Dependencies: shiny, shinydashboard, DT, plotly, shinyjs

# install.packages(c("shiny","shinydashboard","DT","plotly","shinyjs"))

library(shiny)
library(shinydashboard)
library(DT)
library(plotly)
library(shinyjs)

# =============================================================================
# HELPER FUNCTIONS
# =============================================================================

format_indian <- function(x) {
  x[is.na(x)] <- 0
  format(as.numeric(x), big.mark = ",", scientific = FALSE)
}

safe_numeric <- function(input_val, default = 0) {
  val <- suppressWarnings(as.numeric(input_val))
  if (is.na(val)) return(default)
  return(val)
}

is_valid_positive <- function(input_val) {
  val <- safe_numeric(input_val, default = NA)
  !is.na(val) && val > 0
}

get_budget <- function(category, input) {
  budgets <- list(
    "Food" = input$food_budget,
    "Travel" = input$travel_budget,
    "Rent" = input$rent_budget,
    "Shopping" = input$shopping_budget,
    "Bills" = input$bills_budget
  )
  safe_numeric(budgets[[category]], default = 0)
}

get_all_budgets <- function(input) {
  sapply(c("food", "travel", "rent", "shopping", "bills"), function(cat) {
    safe_numeric(input[[paste0(cat, "_budget")]], default = 0)
  })
}

save_data <- function(data, filepath = "expense_data.rds") {
  tryCatch({
    saveRDS(data, filepath)
    TRUE
  }, error = function(e) {
    message("Error saving data: ", e$message)
    FALSE
  })
}

load_data <- function(filepath = "expense_data.rds") {
  tryCatch({
    if (file.exists(filepath)) {
      readRDS(filepath)
    } else {
      data.frame(
        ID = integer(),
        Month = character(),
        Category = character(),
        Amount = numeric(),
        Date = as.Date(character()),
        Note = character(),
        stringsAsFactors = FALSE
      )
    }
  }, error = function(e) {
    message("Error loading data: ", e$message)
    data.frame(
      ID = integer(),
      Month = character(),
      Category = character(),
      Amount = numeric(),
      Date = as.Date(character()),
      Note = character(),
      stringsAsFactors = FALSE
    )
  })
}

# =============================================================================
# CUSTOM CSS
# =============================================================================

custom_css <- HTML("
  .content-wrapper { 
    background-color: #000000; 
  }
  
  .sidebar {
    background: linear-gradient(180deg, #0a0a0a 0%, #1a1a1a 100%);
  }
  
  .small-box {
    border-radius: 12px;
    background-color: #000 !important;
    transition: transform 0.3s ease, box-shadow 0.3s ease;
  }
  
  .small-box:hover {
    transform: translateY(-2px);
  }
  
  .bg-red { 
    border: 2px solid #FF0033; 
    box-shadow: 0 0 15px rgba(255, 0, 51, 0.5); 
  }
  
  .bg-green { 
    border: 2px solid #00FF66; 
    box-shadow: 0 0 15px rgba(0, 255, 102, 0.5); 
  }
  
  .bg-blue { 
    border: 2px solid #00BFFF; 
    box-shadow: 0 0 15px rgba(0, 191, 255, 0.5); 
  }
  
  .bg-yellow {
    border: 2px solid #FFD700;
    box-shadow: 0 0 15px rgba(255, 215, 0, 0.5);
  }
  
  .box { 
    background-color: #0a0a0a; 
    border-radius: 10px;
    border: 1px solid #333;
  }
  
  .box-title {
    color: #00BFFF !important;
  }
  
  table.dataTable {
    background-color: #ffffff !important;
    color: #000000 !important;
    border-radius: 8px;
    overflow: hidden;
  }
  
  table.dataTable thead th {
    background-color: #1a1a1a !important;
    color: #00BFFF !important;
    border-bottom: 2px solid #00BFFF !important;
  }
  
  table.dataTable tbody tr:hover {
    background-color: #f0f8ff !important;
  }
  
  .form-control {
    background-color: #1a1a1a !important;
    border: 1px solid #333 !important;
    color: #fff !important;
    border-radius: 8px;
  }
  
  .form-control:focus {
    border-color: #00BFFF !important;
    box-shadow: 0 0 10px rgba(0, 191, 255, 0.3);
  }
  
  .control-label {
    color: #ccc !important;
  }
  
  .btn-success {
    background: linear-gradient(135deg, #00FF66, #00cc52) !important;
    border: none !important;
    border-radius: 8px;
    font-weight: 600;
    transition: all 0.3s ease;
  }
  
  .btn-success:hover {
    transform: scale(1.02);
    box-shadow: 0 0 15px rgba(0, 255, 102, 0.5);
  }
  
  .btn-primary {
    background: linear-gradient(135deg, #00BFFF, #0099cc) !important;
    border: none !important;
    border-radius: 8px;
  }
  
  .btn-danger {
    background: linear-gradient(135deg, #FF0033, #cc0029) !important;
    border: none !important;
    border-radius: 8px;
  }
  
  .btn-warning {
    background: linear-gradient(135deg, #FFD700, #ccac00) !important;
    border: none !important;
    color: #000 !important;
    border-radius: 8px;
  }
  
  .progress-bar-container {
    height: 12px;
    background: #111;
    border-radius: 6px;
    overflow: hidden;
    margin-top: 10px;
  }
  
  .progress-bar-fill {
    height: 100%;
    border-radius: 6px;
    transition: width 0.5s ease;
  }
  
  .alert-success-custom {
    background-color: rgba(0, 255, 102, 0.1);
    border: 1px solid #00FF66;
    border-radius: 8px;
    padding: 10px 15px;
    color: #00FF66;
  }
  
  .alert-danger-custom {
    background-color: rgba(255, 0, 51, 0.1);
    border: 1px solid #FF0033;
    border-radius: 8px;
    padding: 10px 15px;
    color: #FF0033;
  }
  
  .selectize-input {
    background-color: #1a1a1a !important;
    border: 1px solid #333 !important;
    border-radius: 8px;
  }
  
  .selectize-dropdown {
    background-color: #1a1a1a !important;
    border: 1px solid #333 !important;
  }
  
  .selectize-dropdown .option {
    color: #fff !important;
  }
  
  .selectize-dropdown .option:hover {
    background-color: #00BFFF !important;
    color: #000 !important;
  }
  
  .section-header {
    color: #00BFFF;
    font-weight: 700;
    font-size: 1.1em;
    margin-bottom: 10px;
    padding-bottom: 5px;
    border-bottom: 1px solid #333;
  }
  
  .footer-text {
    text-align: center;
    padding: 15px;
    color: #00BFFF;
    font-size: 0.9em;
  }
  
  @keyframes pulse {
    0%, 100% { opacity: 1; }
    50% { opacity: 0.8; }
  }
  
  .stat-negative {
    animation: pulse 1.5s infinite;
  }
")

# =============================================================================
# UI DEFINITION
# =============================================================================

ui <- dashboardPage(
  skin = "black",
  
  dashboardHeader(
    title = tags$span("💰 ExpenseIQ",
                      style = "font-weight: 700; color: #00BFFF;")
  ),
  
  dashboardSidebar(
    useShinyjs(),
    
    tags$head(tags$style(custom_css)),
    
    # --- STEP 1: SALARY ---
    div(class = "section-header", "STEP 1️⃣ Enter Monthly Salary"),
    textInput("income", "Monthly Salary (₹)", "", placeholder = "e.g., 50000"),
    uiOutput("income_status"),
    
    hr(),
    
    # --- STEP 2: BUDGETS ---
    conditionalPanel(
      condition = "output.salary_valid == true",
      div(class = "section-header", "STEP 2️⃣ Set Expected Budgets"),
      
      numericInput("food_budget", "Food Budget (₹)", NULL, min = 0),
      numericInput("travel_budget", "Travel Budget (₹)", NULL, min = 0),
      numericInput("rent_budget", "Rent Budget (₹)", NULL, min = 0),
      numericInput("shopping_budget", "Shopping Budget (₹)", NULL, min = 0),
      numericInput("bills_budget", "Bills Budget (₹)", NULL, min = 0),
      
      uiOutput("budget_status"),
      uiOutput("budget_progress")
    ),
    
    hr(),
    
    # --- STEP 3: ADD EXPENSE ---
    conditionalPanel(
      condition = "output.budget_valid == true",
      div(class = "section-header", "STEP 3️⃣ Add Expense"),
      
      selectInput("month", "Select Month",
                  choices = month.name,
                  selected = format(Sys.Date(), "%B")),
      
      selectInput("category", "Category",
                  choices = c("Select Category" = "",
                              "Food", "Travel", "Rent",
                              "Shopping", "Bills", "Other")),
      
      conditionalPanel(
        condition = "input.category == 'Other'",
        textInput("custom_category", "Enter Category Name", placeholder = "e.g., Healthcare")
      ),
      
      numericInput("amount", "Expense Amount (₹)", NULL, min = 0),
      textInput("note", "Note (Optional)", placeholder = "e.g., Monthly groceries"),
      
      hidden(actionButton("add_hidden", "Add Hidden")),
      
      div(
        style = "display: flex; gap: 5px;",
        actionButton("add", "Save Entry", class = "btn-success"),
        actionButton("clear_form", "Clear", class = "btn-warning btn-sm")
      ),
      
      # JavaScript to enable Enter key
      tags$script(HTML("
        $(document).ready(function() {
          $(document).on('keypress', '#amount', function(e) {
            if(e.which == 13) {
              e.preventDefault();
              $('#add').click();
            }
          });
          $(document).on('keypress', '#note', function(e) {
            if(e.which == 13) {
              e.preventDefault();
              $('#add').click();
            }
          });
          $(document).on('keypress', '#custom_category', function(e) {
            if(e.which == 13) {
              e.preventDefault();
              $('#add').click();
            }
          });
        });
      "))
    )
  ),
  
  dashboardBody(
    
    # Stats Row
    fluidRow(
      valueBoxOutput("total", width = 4),
      valueBoxOutput("balance", width = 4),
      valueBoxOutput("planned_savings", width = 4)
    ),
    
    # Category Budget Status
    fluidRow(
      box(
        title = "Budget Status by Category",
        width = 12,
        status = "primary",
        uiOutput("category_status")
      )
    ),
    
    # Expenses Table
    fluidRow(
      box(
        title = "Expense History",
        width = 12,
        status = "primary",
        div(
          style = "margin-bottom: 10px;",
          selectInput("filter_month", "Filter by Month",
                      choices = c("All Months", month.name),
                      selected = "All Months", width = "200px")
        ),
        DTOutput("table")
      )
    ),
    
    # Overspending Alerts
    fluidRow(
      box(
        title = "Overspending Alerts",
        width = 12,
        status = "warning",
        uiOutput("overspend_warning")
      )
    ),
    
    # Pie Chart
    fluidRow(
      box(
        title = "Expense Distribution",
        width = 12,
        status = "primary",
        plotlyOutput("piechart")
      )
    ),
    
    # Footer
    tags$div(
      class = "footer-text",
      HTML("ExpenseIQ | Built by Deepak")
    )
  )
)

# =============================================================================
# SERVER LOGIC
# =============================================================================

server <- function(input, output, session) {
  
  # --- REACTIVE VALUES ---
  
  rv <- reactiveValues(
    expenses = load_data(),
    editing_id = NULL
  )
  
  # --- SALARY VALIDATION ---
  
  salary_valid <- reactive({
    is_valid_positive(input$income)
  })
  
  output$salary_valid <- reactive({ salary_valid() })
  outputOptions(output, "salary_valid", suspendWhenHidden = FALSE)
  
  output$income_status <- renderUI({
    if (input$income == "" || is.null(input$income)) {
      return(NULL)
    }
    
    if (!salary_valid()) {
      div(class = "alert-danger-custom", "⚠️ Enter a valid positive number")
    } else {
      div(class = "alert-success-custom",
          "✅ Salary: ₹", format_indian(input$income))
    }
  })
  
  # --- BUDGET VALIDATION ---
  
  budget_valid <- reactive({
    budgets <- get_all_budgets(input)
    salary <- safe_numeric(input$income, default = 0)
    
    if (all(budgets == 0)) return(FALSE)
    sum(budgets) <= salary && salary > 0
  })
  
  output$budget_valid <- reactive({ budget_valid() })
  outputOptions(output, "budget_valid", suspendWhenHidden = FALSE)
  
  output$budget_status <- renderUI({
    budgets <- get_all_budgets(input)
    salary <- safe_numeric(input$income, default = 0)
    
    if (salary == 0) return(NULL)
    
    total_budget <- sum(budgets)
    remaining <- salary - total_budget
    
    if (total_budget > salary) {
      exceeded <- total_budget - salary
      div(class = "alert-danger-custom",
          tags$strong("⚠️ Over Budget!"),
          br(),
          "Exceeded by: ₹", format_indian(exceeded))
    } else if (total_budget == 0) {
      div(class = "alert-success-custom",
          "💡 Set your category budgets")
    } else {
      div(class = "alert-success-custom",
          tags$strong("✅ Budget Set"),
          br(),
          "Remaining for savings: ₹", format_indian(remaining))
    }
  })
  
  output$budget_progress <- renderUI({
    budgets <- get_all_budgets(input)
    salary <- safe_numeric(input$income, default = 0)
    
    if (salary == 0) return(NULL)
    
    total_budget <- sum(budgets)
    percent_used <- round((total_budget / salary) * 100)
    display_percent <- min(percent_used, 100)
    
    color <- if (percent_used < 60) "#00FF66"
    else if (percent_used <= 85) "#FFD700"
    else if (percent_used <= 100) "#FFA500"
    else "#FF0033"
    
    tagList(
      div(class = "progress-bar-container",
          div(class = "progress-bar-fill",
              style = paste0("width:", display_percent, "%; background:", color, ";")
          )
      ),
      div(style = "margin-top: 5px; color: #ccc; font-size: 0.9em;",
          "Budget Usage: ", percent_used, "%")
    )
  })
  
  # --- EXPENSE MANAGEMENT ---
  
  observeEvent(input$add, {
    if (is.null(input$category) || input$category == "") {
      showNotification("Please select a category!", type = "error")
      return()
    }
    
    amount <- safe_numeric(input$amount, default = NA)
    if (is.na(amount) || amount <= 0) {
      showNotification("Please enter a valid amount!", type = "error")
      return()
    }
    
    final_cat <- if (input$category == "Other") {
      if (input$custom_category == "") {
        showNotification("Please enter custom category name!", type = "error")
        return()
      }
      trimws(input$custom_category)
    } else {
      input$category
    }
    
    new_id <- if (nrow(rv$expenses) == 0) 1 else max(rv$expenses$ID) + 1
    
    new_entry <- data.frame(
      ID = new_id,
      Month = input$month,
      Category = final_cat,
      Amount = amount,
      Date = Sys.Date(),
      Note = if (is.null(input$note) || input$note == "") "-" else input$note,
      stringsAsFactors = FALSE
    )
    
    rv$expenses <- rbind(rv$expenses, new_entry)
    save_data(rv$expenses)
    
    updateNumericInput(session, "amount", value = NULL)
    updateTextInput(session, "note", value = "")
    updateSelectInput(session, "category", selected = "")
    updateTextInput(session, "custom_category", value = "")
    
    showNotification("Expense added successfully!", type = "message")
  })
  
  observeEvent(input$clear_form, {
    updateNumericInput(session, "amount", value = NULL)
    updateTextInput(session, "note", value = "")
    updateSelectInput(session, "category", selected = "")
    updateTextInput(session, "custom_category", value = "")
  })
  
  observeEvent(input$delete_row, {
    row_id <- input$delete_row
    if (!is.null(row_id) && row_id > 0) {
      rv$expenses <- rv$expenses[rv$expenses$ID != row_id, ]
      save_data(rv$expenses)
      showNotification("Expense deleted!", type = "message")
    }
  })
  
  # --- FILTERED DATA ---
  
  filtered_data <- reactive({
    df <- rv$expenses
    if (nrow(df) == 0) return(df)
    
    if (input$filter_month != "All Months") {
      df <- df[df$Month == input$filter_month, ]
    }
    df
  })
  
  monthly_data <- reactive({
    df <- rv$expenses
    if (nrow(df) == 0) return(df)
    df[df$Month == input$month, ]
  })
  
  # --- OUTPUTS ---
  
  output$total <- renderValueBox({
    df <- monthly_data()
    total_val <- if (nrow(df) > 0) sum(df$Amount, na.rm = TRUE) else 0
    
    valueBox(
      paste("₹", format_indian(total_val)),
      "Total Spent This Month",
      icon = icon("money-bill"),
      color = "red"
    )
  })
  
  output$balance <- renderValueBox({
    income_val <- safe_numeric(input$income, default = 0)
    df <- monthly_data()
    spent <- if (nrow(df) > 0) sum(df$Amount, na.rm = TRUE) else 0
    balance <- income_val - spent
    
    valueBox(
      paste("₹", format_indian(balance)),
      "Remaining Balance",
      icon = icon("wallet"),
      color = if (balance < 0) "red" else "green"
    )
  })
  
  output$planned_savings <- renderValueBox({
    income_val <- safe_numeric(input$income, default = 0)
    total_budget <- sum(get_all_budgets(input))
    savings <- income_val - total_budget
    
    valueBox(
      paste("₹", format_indian(savings)),
      "Planned Savings",
      icon = icon("piggy-bank"),
      color = "blue"
    )
  })
  
  output$category_status <- renderUI({
    df <- monthly_data()
    if (nrow(df) == 0) {
      return(div(style = "color: #888;", "No expenses recorded for this month."))
    }
    
    categories <- c("Food", "Travel", "Rent", "Shopping", "Bills")
    
    status_cards <- lapply(categories, function(cat) {
      budget <- get_budget(cat, input)
      spent <- sum(df[df$Category == cat, "Amount"], na.rm = TRUE)
      
      if (budget == 0 && spent == 0) return(NULL)
      
      percent <- if (budget > 0) round((spent / budget) * 100) else 0
      remaining <- budget - spent
      
      if (remaining < 0) {
        status_color <- "#FF0033"
        status_text <- paste0("Over by ₹", format_indian(abs(remaining)))
      } else if (percent >= 80) {
        status_color <- "#FFD700"
        status_text <- paste0("₹", format_indian(remaining), " left")
      } else {
        status_color <- "#00FF66"
        status_text <- paste0("₹", format_indian(remaining), " left")
      }
      
      div(
        style = "display: inline-block; width: 18%; margin: 1%; padding: 10px; background: #111; border-radius: 8px; border-left: 3px solid {status_color};",
        tags$strong(style = "color: #00BFFF;", cat),
        br(),
        span(style = "color: #888;", "Budget: ₹", format_indian(budget)),
        br(),
        span(style = "color: #fff;", "Spent: ₹", format_indian(spent)),
        br(),
        span(style = paste0("color:", status_color), status_text)
      )
    })
    
    do.call(tagList, status_cards)
  })
  
  output$overspend_warning <- renderUI({
    df <- monthly_data()
    if (nrow(df) == 0) {
      return(div(style = "color: #888;", "Add expenses to see overspending alerts."))
    }
    
    categories <- c("Food", "Travel", "Rent", "Shopping", "Bills")
    warnings <- list()
    
    for (cat in categories) {
      budget <- get_budget(cat, input)
      spent <- sum(df[df$Category == cat, "Amount"], na.rm = TRUE)
      
      if (budget > 0 && spent > budget) {
        exceeded <- spent - budget
        warnings[[length(warnings) + 1]] <- div(
          style = "color: #FF0033; padding: 5px 0;",
          icon("exclamation-triangle"),
          " ", cat, " exceeded by ₹", format_indian(exceeded)
        )
      }
    }
    
    if (length(warnings) == 0) {
      div(class = "alert-success-custom",
          icon("check-circle"), " All categories within budget limits!")
    } else {
      do.call(tagList, warnings)
    }
  })
  
  output$table <- renderDT({
    df <- filtered_data()
    if (nrow(df) == 0) {
      return(datatable(
        data.frame(Message = "No expenses recorded"),
        options = list(dom = 't'),
        rownames = FALSE
      ))
    }
    
    df_display <- df
    df_display$Amount <- paste("₹", format_indian(df_display$Amount))
    df_display$Date <- as.character(df_display$Date)
    df_display$Delete <- sprintf(
      '<button class="btn btn-danger btn-sm delete-btn" data-id="%d">Delete</button>',
      df_display$ID
    )
    
    datatable(
      df_display,
      escape = FALSE,
      selection = "none",
      rownames = FALSE,
      options = list(
        searching = TRUE,
        pageLength = 10,
        order = list(list(4, 'desc')),
        columnDefs = list(
          list(targets = 0, visible = FALSE)
        )
      ),
      callback = JS("
        table.on('click', '.delete-btn', function() {
          var id = $(this).data('id');
          Shiny.setInputValue('delete_row', id, {priority: 'event'});
        });
      ")
    )
  })
  
  output$piechart <- renderPlotly({
    df <- monthly_data()
    if (nrow(df) == 0) {
      return(plotly_empty(type = "pie") %>%
               layout(title = "No data for selected month"))
    }
    
    summary_df <- aggregate(Amount ~ Category, df, sum)
    
    plot_ly(
      summary_df,
      labels = ~Category,
      values = ~Amount,
      type = 'pie',
      textinfo = 'label+percent',
      textposition = 'outside',
      marker = list(
        colors = c('#FF6B6B', '#4ECDC4', '#45B7D1', '#96CEB4', '#FFEAA7', '#DDA0DD'),
        line = list(color = '#000', width = 2)
      )
    ) %>%
      layout(
        title = paste("Expenses for", input$month),
        showlegend = TRUE,
        paper_bgcolor = 'transparent',
        plot_bgcolor = 'transparent'
      ) %>%
      config(
        displayModeBar = FALSE,
        responsive = TRUE
      )
  })
  
  # Update filter month choices based on data
  observe({
    df <- rv$expenses
    if (nrow(df) > 0) {
      months_in_data <- unique(df$Month)
      choices <- c("All Months", intersect(month.name, months_in_data))
      updateSelectInput(session, "filter_month", choices = choices, selected = input$filter_month)
    }
  })
}

shinyApp(ui, server)