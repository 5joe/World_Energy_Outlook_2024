library(shiny)
library(shinyjs)
library(DT)
library(plotly)
library(shinydashboard)
library(shinyWidgets)
library(plotly)
library(htmltools)
library(IRdisplay)
library(flexdashboard)
library(readr)
library(tidyverse)
library(ggplot2)
library(scales)
library(RColorBrewer)
library(RMySQL)
library(bcrypt)

source("00_scripts/scripts.R")
region_df <- readRDS("datasets/final_df_cleaned.rds")



ui <- fluidPage(
  useShinyjs(),
  
  tags$head(
    tags$meta(charset = "UTF-8"),
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
    tags$link(rel = "stylesheet", href = "https://cdnjs.cloudflare.com/ajax/libs/font-awesome/6.4.0/css/all.min.css"),
    includeCSS("www/dashboard.css")  
  ),
  
 
  div(id = "loginPage",
      div(class = "login-container",
          div(class = "login-header",
              div(class = "login-logo", tags$i(class = "fas fa-chart-line")),
              div(class = "login-title", "World Energy Outlook")
          ),
          
          div(class = "login-form",
              textInput("username", "Username", placeholder = "Enter your username"),
              passwordInput("password", "Password", placeholder = "Enter your password"),
              
              div(id = "errorMessage", class = "error-message", 
                  HTML("&nbsp;")),
              
              actionButton("login", "Login", class = "btn-primary login-button",
                           icon = icon("sign-in-alt"))
          )
      )
  ),
  
  # Main 
  div(id = "mainApp", style = "display: none;",
      tags$body(
        div(class = "dashboard",
            # Sidebar 
            tags$aside(class = "sidebar", id = "sidebar",
                       div(class = "logo",
                           div(class = "logo-icon",
                               tags$i(class = "fas fa-chart-line")
                           ),
                           div(class = "logo-text", "World Energy Outlook")
                       ),
                       
                       tags$nav(
                         tags$ul(class = "nav-menu",
                                 tags$li(class = "nav-item",
                                         tags$a(href = "#", class = "nav-link active",
                                                tags$i(class = "fas fa-home nav-icon"),
                                                span("Dashboard")
                                         )
                                 )
                         )
                       ),
                       
                       # Date Range Filter 
                       div(class = "sidebar-date-filter",
                           pickerInput(
                             inputId = "year_picker",
                             label = h4("Year"),
                             choices = unique(region_df$YEAR),
                             selected = unique(region_df$YEAR),
                             multiple = TRUE,
                             options = list(`actions-box` = TRUE,
                                            `live-search` = TRUE,
                                            title = "select the year")
                           ),
                           
                           pickerInput(
                             inputId = "scenario_picker",
                             label = h4("Scenario"),
                             choices = unique(region_df$SCENARIO),
                             selected = unique(region_df$SCENARIO),
                             multiple = TRUE,
                             options = list(`actions-box` = TRUE, 
                                            `live-search` = TRUE,
                                            title = "select the scenario")
                           ),
                           
                           pickerInput(
                             inputId = "category_picker",
                             label = h4("Category"),
                             choices = unique(region_df$CATEGORY),
                             selected = unique(region_df$CATEGORY),
                             multiple = TRUE,
                             options = list(`actions-box` = TRUE,
                                            `live-search` = TRUE,
                                            title = "select the category")
                           ),
                           
                           pickerInput(
                             inputId = "product_picker",
                             label = h4("Product"),
                             choices = unique(region_df$PRODUCT),
                             selected = unique(region_df$PRODUCT),
                             multiple = TRUE,
                             options = list(`actions-box` = TRUE, 
                                            `live-search` = TRUE,
                                            title = "select the product")
                           ),
                           
                           br(),
                           
                           actionButton(
                             inputId = "apply", label = "Apply", icon = icon("play")
                           ),
                           
                           actionButton(
                             inputId = "reset", label= "Reset", icon = icon("sync")
                           )
                       ),
                       
                       div(class = "sidebar-footer",
                           div(class = "user-profile",
                               div(class = "user-avatar", "JD"),
                               div(class = "user-info",
                                   tags$h4("Ochwo Edrian Jude"),
                                   tags$p("Administrator")
                               )
                           )
                       )
            ),
            
            # Header
            tags$header(class = "header",
                        div(class = "header-left",
                            tags$button(class = "menu-toggle", id = "menuToggle",
                                        tags$i(class = "fas fa-bars")
                            ),
                            div(class = "search-bar",
                                tags$i(class = "fas fa-search"),
                                textInput("search", "", placeholder = "Search...")
                            )
                        ),
                        
                        div(class = "header-right",
                            div(class = "notification-icon",
                                tags$i(class = "fas fa-bell"),
                                span(class = "notification-badge", "3")
                            ),
                            div(class = "notification-icon",
                                tags$i(class = "fas fa-envelope")
                            ),
                            div(class = "user-avatar", "JD"),
                            # Logout button added here
                            actionButton("logout", "", icon = icon("sign-out-alt"), 
                                         class = "btn btn-link")
                        )
            ),
            
            # Main Content
            tags$main(class = "main-content",
                      tags$h1(class = "page-title", "Analytics Dashboard"),
                      
                      # Stats Cards
                      div(
                        class = "stats-grid",
                        
                        #Transactions
                        div(
                          class = "stat-card",
                          div(
                            class = "stat-header",
                            div(class = "stat-title", "Total Transactions"),
                            div(
                              class = "stat-icon primary",
                              tags$i(class = "fas fa-exchange-alt")
                            )
                          ),
                          div(class = "stat-value", textOutput("transactions")),
                          div(
                            class = "stat-change positive",
                            tags$i(class = "fas fa-arrow-up"),
                            span("+5.2%")
                          )
                        ),
                        
                        # Total Value
                        div(
                          class = "stat-card",
                          div(
                            class = "stat-header",
                            div(class = "stat-title", "Total Value"),
                            div(
                              class = "stat-icon success",
                              tags$i(class = "fas fa-dollar-sign")
                            )
                          ),
                          div(class = "stat-value", textOutput("total_value")),
                          div(
                            class = "stat-change positive",
                            tags$i(class = "fas fa-arrow-up"),
                            span("+12.3%")
                          )
                        ),
                        
                        #Products
                        div(
                          class = "stat-card",
                          div(
                            class = "stat-header",
                            div(class = "stat-title", "Unique Products"),
                            div(
                              class = "stat-icon warning",
                              tags$i(class = "fas fa-box")
                            )
                          ),
                          div(class = "stat-value", textOutput("products")),
                          div(
                            class = "stat-change negative",
                            tags$i(class = "fas fa-arrow-down"),
                            span("-2.1%")
                          )
                        ),
                        
                        #Regions
                        div(
                          class = "stat-card",
                          div(
                            class = "stat-header",
                            div(class = "stat-title", "Active Regions"),
                            div(
                              class = "stat-icon danger",
                              tags$i(class = "fas fa-globe")
                            )
                          ),
                          div(class = "stat-value", textOutput("regions")),
                          div(
                            class = "stat-change positive",
                            tags$i(class = "fas fa-arrow-up"),
                            span("+1")
                          )
                        )
                      ),
                      
                      # Charts 
                      div(class = "charts-grid",
                          div(class = "chart-card_chart-3",
                              div(class = "chart-card",
                                  div(class = "chart-header",
                                      div(class = "chart-title", "Total Value by Region"),
                                      div(class = "chart-options",
                                          tags$button(class = "chart-option",
                                                      tags$i(class = "fas fa-ellipsis-h")
                                          )
                                      )
                                  ),
                                  div(class = "chart-container",
                                      plotlyOutput("region_summary")
                                  )
                              )
                          ),
                          
                          div(class = "chart-card_chart-4",
                              div(class = "chart-card-1",
                                  div(class = "chart-header-1",
                                      div(class = "chart-title-1", "Total Value by Category"),
                                      div(class = "chart-options-1",
                                          tags$button(class = "chart-option-1",
                                                      tags$i(class = "fas fa-ellipsis-h-1")
                                          )
                                      )
                                  ),
                                  div(class = "chart-container-1",
                                      plotlyOutput("fig_category")
                                  )
                              )
                          )
                      ),
                      
                      # Additional charts
                      div(class = "charts-grid",
                          div(class = "chart-card_chart-1",
                              div(class = "chart-card",
                                  div(class = "chart-header",
                                      div(class = "chart-title", "Total Value by Region"),
                                      div(class = "chart-options",
                                          tags$button(class = "chart-option",
                                                      tags$i(class = "fas fa-ellipsis-h")
                                          )
                                      )
                                  ),
                                  div(class = "chart-container",
                                      plotlyOutput("region_product_summary")
                                  )
                              )
                          ),
                          
                          div(class= "chart-card_chart-2",
                              div(class = "chart-card",
                                  div(class = "chart-header",
                                      div(class = "chart-title", "Product Value over years"),
                                      div(class = "chart-options",
                                          tags$button(class = "chart-option",
                                                      tags$i(class = "fas fa-ellipsis-h")
                                          )
                                      )
                                  ),
                                  div(class = "chart-container",
                                      plotlyOutput("year_product_counts")
                                  )
                              )
                          )
                      ),
                      
                      # Data Table 
                      div(class = "data-table",
                          div(class = "table-header",
                              div(class = "table-title", "World Energy Outlook 2024 Table"),
                              div(class = "table-actions",
                                  tags$button(class = "btn btn-secondary", "Export"),
                                  tags$button(class = "btn btn-primary", "Add New")
                              )
                          ),
                          
                          DTOutput("region_table")
                      )
            )
        ),
        
        # Js
        tags$script(HTML("
          // Toggle sidebar on mobile
          const menuToggle = document.getElementById('menuToggle');
          const sidebar = document.getElementById('sidebar');
          
          menuToggle.addEventListener('click', () => {
            sidebar.classList.toggle('active');
          });
          
          // Close sidebar when clicking outside on mobile
          document.addEventListener('click', (e) => {
            if (window.innerWidth <= 992 && 
                !sidebar.contains(e.target) && 
                !menuToggle.contains(e.target) &&
                sidebar.classList.contains('active')) {
              sidebar.classList.remove('active');
            }
          });
        "))
      )
  )
)

server <- function(input, output, session) {
  

  source("db_auth.R")
  
  
  logged_in <- reactiveVal(FALSE)
  user_credentials <- reactiveValues(username = NULL)
  
  
  client_ip <- reactive({

    if (is.null(input$login)) {
      return("unknown")
    }
    return("127.0.0.1") 
  })
  
  # confirm logins
  observeEvent(input$login, {
    
    shinyjs::addClass("login", "loading")
    
   
    Sys.sleep(0.5)
    
    username <- input$username
    password <- input$password
    ip <- client_ip()
    
    
    if (is_account_locked(username)) {
      shinyjs::html("errorMessage", "Account temporarily locked due to too many failed attempts. Try again later.")
      shinyjs::removeClass("login", "loading")
      return()
    }
    
   
    if (verify_credentials(username, password)) {
    
      logged_in(TRUE)
      user_credentials$username <- username
      
      
      log_login_attempt(username, ip, TRUE)
      
      
      update_last_login(username)
      
     
      shinyjs::hide("loginPage")
      shinyjs::show("mainApp")
      
   
      shinyjs::html("errorMessage", "&nbsp;")
    } else {
    
      log_login_attempt(username, ip, FALSE)
      shinyjs::html("errorMessage", "Invalid username or password")
    }
   
    shinyjs::removeClass("login", "loading")
  })
  
 
  observeEvent(input$logout, {
    logged_in(FALSE)
    user_credentials$username <- NULL
    
   
    shinyjs::show("loginPage")
    shinyjs::hide("mainApp")
    
  
    updateTextInput(session, "username", value = "")
    updateTextInput(session, "password", value = "")
  })
  
  
  observe({
    if (!logged_in()) {
      return()
    }
    
    
    filtered_data <- eventReactive(input$apply, {
      req(input$year_picker, input$scenario_picker, input$category_picker, input$product_picker)
      
      region_df %>%
        filter(
          YEAR %in% input$year_picker,
          SCENARIO %in% input$scenario_picker,
          CATEGORY %in% input$category_picker,
          PRODUCT %in% input$product_picker
        )
    }, ignoreNULL = FALSE)
    
    # Reactive metrics calculation
    metrics <- reactive({
      data <- filtered_data()
      list(
        transactions = nrow(data),
        total_value = sum(data$VALUE, na.rm = TRUE),
        products = length(unique(data$PRODUCT)),
        regions = length(unique(data$REGION))
      )
    })
    
    # Stat card outputs
    output$transactions <- renderText({
      format(metrics()$transactions, big.mark = ",")
    })
    
    output$total_value <- renderText({
      paste0("$", format(metrics()$total_value, nsmall = 2, big.mark = ","))
    })
    
    output$products <- renderText({
      format(metrics()$products, big.mark = ",")
    })
    
    output$regions <- renderText({
      format(metrics()$regions, big.mark = ",")
    })
    
    
    output$region_summary <- renderPlotly({
      plot_region_summary(filtered_data())
    })
    
    output$region_product_summary <- renderPlotly({
      plot_region_product_summary(filtered_data())
    })
    
    output$year_product_counts <- renderPlotly({
      plot_year_product_counts(filtered_data())
    })
    
    output$fig_category <- renderPlotly({
      plot_fig_category(filtered_data())
    })
    
  
    output$region_table <- renderDT({
      datatable(
        filtered_data(),
        options = list(
          pageLength = 10,
          scrollX = TRUE,
          searching = TRUE,
          dom = 'Bfrtip',
          buttons = c('copy', 'csv', 'excel')
        ),
        caption = "Region Data",
        rownames = FALSE
      )
    })
    
   
    observeEvent(input$reset, {
    
      updatePickerInput(session, "year_picker", selected = unique(region_df$YEAR))
      updatePickerInput(session, "scenario_picker", selected = unique(region_df$SCENARIO))
      updatePickerInput(session, "category_picker", selected = unique(region_df$CATEGORY))
      updatePickerInput(session, "product_picker", selected = unique(region_df$PRODUCT))
      
     
      shinyjs::click("apply")
    })
    
    # Handle search
    observeEvent(input$search, {
      if (input$search != "") {
        showNotification(paste("Searching for:", input$search), duration = 3)
      }
    })
  })
}

shinyApp(ui, server)