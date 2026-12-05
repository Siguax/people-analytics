library(shiny)
library(bslib)
library(tidyverse)
library(plotly)
library(reactable)

# R buscará automáticamente en la carpeta del proyecto
people <- read_csv("WA_Fn-UseC_-HR-Employee-Attrition.csv", show_col_types = FALSE) %>%
  mutate(
    attrition_num = if_else(Attrition == "Yes", 1, 0),
    replacement_cost = if_else(Attrition == "Yes", MonthlyIncome * 6, 0),
    tenure_group = case_when(
      YearsAtCompany < 1 ~ "Less than 1 year",
      YearsAtCompany <= 3 ~ "1 to 3 years",
      YearsAtCompany <= 6 ~ "4 to 6 years",
      TRUE ~ "More than 6 years"
    ) %>% factor(levels = c("Less than 1 year", "1 to 3 years", "4 to 6 years", "More than 6 years"))
  )


ui <- page_sidebar(
  title = "People Analytics | Retention & Talent Monitor",
  theme = bs_theme(version = 5, bootswatch = "zephyr"),
  
  sidebar = sidebar(
    title = "Global Filters",
    selectizeInput(
      "filter_dept", 
      "Department:", 
      choices = unique(people$Department),
      selected = unique(people$Department),
      multiple = TRUE
    ),
    sliderInput(
      "filter_age", 
      "Age Range:", 
      min = min(people$Age), 
      max = max(people$Age), 
      value = c(min(people$Age), max(people$Age))
    ),
    actionButton("reset_filters", "Reset Filters", class = "btn-outline-secondary btn-sm")
  ),
  
  # Top KPI Value Boxes
  layout_columns(
    fill = FALSE,
    value_box(
      title = "Total Employees",
      value = textOutput("kpi_total"),
      showcase = bsicons::bs_icon("people-fill"),
      theme = "primary"
    ),
    value_box(
      title = "Attrition Rate",
      value = textOutput("kpi_attrition"),
      showcase = bsicons::bs_icon("person-dash-fill"),
      theme = "danger"
    ),
    value_box(
      title = "Estimated Turnover Cost",
      value = textOutput("kpi_cost"),
      showcase = bsicons::bs_icon("cash-coin"),
      theme = "warning"
    )
  ),
  
  # Tabs with Charts and Table
  navset_card_underline(
    nav_panel(
      "General Overview",
      layout_columns(
        card(
          card_header("Attrition Rate by Tenure"), 
          plotlyOutput("plot_tenure")
        ),
        card(
          card_header("Monthly Income vs. Tenure (Talent Churn)"), 
          plotlyOutput("plot_income")
        )
      )
    ),
    nav_panel(
      "Department Breakdown",
      card(
        card_header("Executive Summary by Department"), 
        reactableOutput("summary_table")
      )
    )
  )
)

# --- 2. SERVER LOGIC ---
server <- function(input, output, session) {
  
  # Reactive filtered dataset, lo mas importante
  filtered_data <- reactive({
    req(input$filter_dept)
    people %>%
      filter(
        Department %in% input$filter_dept,
        Age >= input$filter_age[1],
        Age <= input$filter_age[2]
      )
  })
  
  # Reset button logic
  observeEvent(input$reset_filters, {
    updateSelectizeInput(session, "filter_dept", selected = unique(people$Department))
    updateSliderInput(session, "filter_age", value = c(min(people$Age), max(people$Age)))
  })
  
  # KPIs
  output$kpi_total <- renderText({
    nrow(filtered_data()) %>% format(big.mark = ",")
  })
  
  output$kpi_attrition <- renderText({
    rate <- mean(filtered_data()$attrition_num) * 100
    paste0(round(rate, 1), "%")
  })
  
  output$kpi_cost <- renderText({
    cost <- sum(filtered_data()$replacement_cost)
    paste0("$", format(round(cost / 1000, 1), big.mark = ","), "K")
  })
  
  # Chart 1: Bar chart of attrition by tenure
  output$plot_tenure <- renderPlotly({
    df_plot <- filtered_data() %>%
      group_by(tenure_group) %>%
      summarise(
        attrition_rate = round(mean(attrition_num) * 100, 1),
        employees = n(),
        .groups = "drop"
      )
    
    p <- ggplot(df_plot, aes(x = tenure_group, y = attrition_rate, 
                             text = paste0("Tenure: ", tenure_group, "<br>",
                                           "Attrition Rate: ", attrition_rate, "%<br>",
                                           "Employees: ", employees))) +
      geom_col(fill = "#2c3e50", width = 0.6) +
      labs(x = "", y = "Attrition Rate (%)") +
      theme_minimal()
    
    ggplotly(p, tooltip = "text")
  })
  
  # Chart 2: Scatter plot of Monthly Income vs. Tenure colored by Attrition
  output$plot_income <- renderPlotly({
    p <- ggplot(filtered_data(), aes(x = YearsAtCompany, y = MonthlyIncome, color = Attrition,
                                     text = paste0("Department: ", Department, "<br>",
                                                   "Monthly Income: $", MonthlyIncome, "<br>",
                                                   "Tenure: ", YearsAtCompany, " years<br>",
                                                   "Attrition: ", Attrition))) +
      geom_point(alpha = 0.65, size = 2) +
      scale_color_manual(values = c("No" = "#95a5a6", "Yes" = "#e74c3c"), name = "Left Company?") +
      labs(x = "Years at Company", y = "Monthly Income ($)") +
      theme_minimal()
    
    ggplotly(p, tooltip = "text")
  })
  
  # Interactive Executive Table
  output$summary_table <- renderReactable({
    df_table <- filtered_data() %>%
      group_by(Department) %>%
      summarise(
        Employees = n(),
        Leavers = sum(attrition_num),
        `Attrition Rate (%)` = round(mean(attrition_num) * 100, 1),
        `Avg Monthly Income` = round(mean(MonthlyIncome), 0),
        `Est. Turnover Cost` = sum(replacement_cost),
        .groups = "drop"
      )
    
    reactable(
      df_table,
      striped = TRUE,
      highlight = TRUE,
      defaultSorted = list(`Attrition Rate (%)` = "desc"),
      columns = list(
        `Avg Monthly Income` = colDef(format = colFormat(prefix = "$", separators = TRUE)),
        `Est. Turnover Cost` = colDef(format = colFormat(prefix = "$", separators = TRUE))
      )
    )
  })
}

# --- 3. RUN APP ---
shinyApp(ui, server)