library(shiny)
library(shinydashboard)
library(DT)
library(plotly)
library(dplyr)
library(shinyjs)
library(htmlwidgets)
library(webshot)
library(jsonlite)
library(viridisLite)

# Initialize user CSV if missing
user_db <- "users.csv"
load_users <- function() {
  if (!file.exists(user_db)) {
    write.csv(data.frame(username=character(), password=character()), user_db, row.names = FALSE)
  }
  read.csv(user_db, stringsAsFactors = FALSE)
}

# UI
ui <- dashboardPage(
  dashboardHeader(title = tags$div(
    tags$img(src = "logo.png", height = "30px", style = "margin-right:10px;"),
    "Data Portal"
  )),
  dashboardSidebar(
    sidebarMenu(id = "tabs",
                menuItem("Dashboard", tabName = "dashboard", icon = icon("dashboard")),
                menuItem("Upload Dataset", tabName = "upload", icon = icon("upload")),
                menuItem("Manage Datasets", tabName = "manage", icon = icon("database")),
                menuItem("Visualize", tabName = "visual", icon = icon("chart-bar")),
                menuItem("Export Plot", tabName = "export", icon = icon("download")),
                menuItem("Live Data", tabName = "live", icon = icon("rss")),
                conditionalPanel(
                  condition = "output.isAdmin == true",
                  menuItem("User Management", tabName = "usermgmt", icon = icon("users"))
                )
    )
  ),
  dashboardBody(
    useShinyjs(),
    tags$footer("© 2025 Your Company | Contact: support@example.com",
                style = "position:fixed; bottom:0; width:100%; text-align:center;
                         padding:10px; background:#f4f4f4; font-size:14px;"),
    uiOutput("main_ui")
  )
)

server <- function(input, output, session) {
  users <- reactiveVal(load_users())
  current_user <- reactiveVal(NULL)
  user_data <- reactiveValues(dataset = NULL)
  observe({ dir.create("data", showWarnings = FALSE) })
  
  output$main_ui <- renderUI({
    if (is.null(current_user())) {
      fluidPage(
        fluidRow(
          column(4, offset = 4,
                 box(title = "Login / Sign Up", width = 12, solidHeader = TRUE, status = "primary",
                     textInput("login_user", "Username"),
                     passwordInput("login_pass", "Password"),
                     actionButton("loginBtn", "Login"),
                     tags$hr(),
                     textInput("new_user", "New Username"),
                     passwordInput("new_pass", "New Password"),
                     actionButton("signupBtn", "Sign Up")
                 )
          )
        )
      )
    } else {
      tabItems(
        tabItem("dashboard", h2("Welcome,", current_user())),
        
        tabItem("upload",
                fileInput("file", "Upload CSV Dataset", accept = ".csv"),
                textInput("dataset_name", "Save As (Dataset Name)"),
                actionButton("loadBtn", "Upload"),
                verbatimTextOutput("upload_status"),
                DTOutput("preview_table")
        ),
        
        tabItem("manage",
                h4("Your Uploaded Datasets"),
                DTOutput("dataset_table"),
                actionButton("delete_dataset", "Delete Selected Dataset"),
                textInput("new_col", "Add Column Name"),
                actionButton("add_col", "Add Column"),
                DTOutput("editable_table"),
                actionButton("save_changes", "Save Changes")
        ),
        
        tabItem("visual",
                fluidRow(
                  box(width = 12, solidHeader = TRUE, status = "primary",
                      fluidRow(
                        column(3, uiOutput("dataset_picker")),
                        column(3, uiOutput("x_selector")),
                        column(3, uiOutput("y_selector")),
                        column(3, selectInput("color_var", "Color by:", choices = NULL))
                      ),
                      fluidRow(
                        column(6, selectInput("plot_type", "Plot Type:",
                                              choices = c("Bar Chart", "Histogram", "Pie Chart", "Line Chart", "Scatter Plot", "Box Plot"))),
                        column(6, uiOutput("color_picker"))
                      ),
                      uiOutput("filter_selector")
                  )
                ),
                fluidRow(
                  box(width = 12, plotlyOutput("visual_plot", height = "auto"))
                )
        ),
        
        tabItem("export",
                plotlyOutput("visual_plot_export", height = "500px"),
                downloadButton("download_plot", "Download Plot as PNG")
        ),
        
        tabItem("live",
                textInput("symbol", "Enter Stock Symbol", value = "AAPL"),
                actionButton("get_stock", "Get Live Stock Data"),
                verbatimTextOutput("stock_output")
        ),
        
        tabItem("usermgmt",
                DTOutput("user_list"),
                textInput("remove_user", "Username to Remove"),
                actionButton("delete_user", "Delete User")
        )
      )
    }
  })
  
  observeEvent(input$loginBtn, {
    user_df <- users()
    if (input$login_user %in% user_df$username &&
        input$login_pass == user_df$password[user_df$username == input$login_user]) {
      current_user(input$login_user)
      dir.create(file.path("data", input$login_user), showWarnings = FALSE)
    } else {
      showModal(modalDialog("Invalid login or password!", easyClose = TRUE))
    }
  })
  
  observeEvent(input$signupBtn, {
    if (input$new_user %in% users()$username) {
      showModal(modalDialog("Username already exists!", easyClose = TRUE))
    } else {
      new_entry <- data.frame(username = input$new_user, password = input$new_pass)
      write.table(new_entry, user_db, sep = ",", row.names = FALSE, col.names = FALSE, append = TRUE)
      users(load_users())
      dir.create(file.path("data", input$new_user), showWarnings = FALSE)
      showModal(modalDialog("Account created! Please log in.", easyClose = TRUE))
    }
  })
  
  observeEvent(input$loadBtn, {
    req(input$file, input$dataset_name)
    df <- read.csv(input$file$datapath, stringsAsFactors = FALSE)
    saveRDS(df, file.path("data", current_user(), paste0(input$dataset_name, ".rds")))
    output$upload_status <- renderText("Dataset uploaded!")
    output$preview_table <- renderDT(head(df, 10))
  })
  
  output$dataset_table <- renderDT({
    files <- list.files(file.path("data", current_user()), pattern = ".rds$")
    datatable(data.frame(Dataset = gsub(".rds", "", files)), selection = "single")
  })
  
  observeEvent(input$delete_dataset, {
    sel <- input$dataset_table_rows_selected
    if (!is.null(sel)) {
      files <- list.files(file.path("data", current_user()), pattern = ".rds$")
      file.remove(file.path("data", current_user(), files[sel]))
    }
  })
  
  observeEvent(input$dataset_table_rows_selected, {
    sel <- input$dataset_table_rows_selected
    if (!is.null(sel)) {
      files <- list.files(file.path("data", current_user()), pattern = ".rds$")
      user_data$dataset <- readRDS(file.path("data", current_user(), files[sel]))
    }
  })
  
  output$editable_table <- renderDT({
    req(user_data$dataset)
    datatable(user_data$dataset, editable = TRUE)
  })
  
  observeEvent(input$add_col, {
    req(input$new_col)
    user_data$dataset[[input$new_col]] <- NA
  })
  
  observeEvent(input$save_changes, {
    sel <- input$dataset_table_rows_selected
    if (!is.null(sel)) {
      files <- list.files(file.path("data", current_user()), pattern = ".rds$")
      saveRDS(user_data$dataset, file.path("data", current_user(), files[sel]))
    }
  })
  
  output$dataset_picker <- renderUI({
    files <- list.files(file.path("data", current_user()), pattern = ".rds$")
    selectInput("selected_dataset", "Select Dataset:", gsub(".rds", "", files))
  })
  
  observe({
    req(user_data$dataset)
    updateSelectInput(session, "color_var", choices = names(user_data$dataset))
  })
  
  output$x_selector <- renderUI({
    req(input$selected_dataset)
    df <- readRDS(file.path("data", current_user(), paste0(input$selected_dataset, ".rds")))
    user_data$dataset <- df
    selectInput("xvar", "X-axis:", choices = names(df))
  })
  
  output$y_selector <- renderUI({
    if (input$plot_type %in% c("Bar Chart", "Line Chart", "Scatter Plot", "Box Plot")) {
      selectInput("yvar", "Y-axis:", choices = names(user_data$dataset))
    } else {
      return(NULL)
    }
  })
  
  output$filter_selector <- renderUI({
    req(input$xvar)
    vals <- unique(user_data$dataset[[input$xvar]])
    checkboxGroupInput("x_filter", "Filter:", choices = vals, selected = vals)
  })
  
  output$color_picker <- renderUI({
    colourInput <- shinyWidgets::colourInput
    colourInput("selected_color", "Base Color:", value = "#69b3a2", showColour = "both")
  })
  
  renderCustomPlot <- function() {
    req(input$xvar, input$plot_type)
    df <- user_data$dataset
    if (!is.null(input$x_filter)) {
      df <- df[df[[input$xvar]] %in% input$x_filter, ]
    }
    
    color_var <- input$color_var
    base_color <- input$selected_color
    
    generate_color <- function(vals) {
      if (!is.numeric(vals)) {
        return(rep(base_color, length(vals)))
      } else {
        pal <- viridisLite::viridis(100)
        bins <- cut(vals, breaks = 100, labels = FALSE, include.lowest = TRUE)
        return(pal[bins])
      }
    }
    
    colors <- if (!is.null(color_var) && color_var != "") generate_color(df[[color_var]]) else base_color
    
    if (input$plot_type == "Histogram") {
      p <- ggplot(df, aes_string(x = input$xvar)) +
        geom_histogram(fill = base_color, bins = 30) + theme_minimal()
      return(ggplotly(p))
      
    } else if (input$plot_type == "Bar Chart") {
      if (!is.null(input$yvar) && input$yvar != "") {
        p <- ggplot(df, aes_string(x = input$xvar, y = input$yvar, fill = color_var)) +
          geom_col() + theme_minimal()
        return(ggplotly(p))
      } else {
        df_count <- df %>% group_by(.data[[input$xvar]]) %>% summarise(count = n())
        plot_ly(df_count, x = ~get(input$xvar), y = ~count, type = "bar",
                marker = list(color = generate_color(df_count$count))) %>%
          layout(title = paste("Count of", input$xvar))
      }
      
    } else if (input$plot_type == "Line Chart") {
      p <- ggplot(df, aes_string(x = input$xvar, y = input$yvar, color = color_var)) +
        geom_line(size = 1.2) + theme_minimal()
      return(ggplotly(p))
      
    } else if (input$plot_type == "Pie Chart") {
      df_pie <- df %>% group_by(.data[[input$xvar]]) %>% summarise(count = n())
      plot_ly(df_pie, labels = ~get(input$xvar), values = ~count, type = "pie",
              textinfo = 'label+value+percent', marker = list(colors = generate_color(df_pie$count)))
      
    } else if (input$plot_type == "Scatter Plot") {
      p <- ggplot(df, aes_string(x = input$xvar, y = input$yvar, color = color_var)) +
        geom_point(size = 2.5) + theme_minimal()
      return(ggplotly(p))
      
    } else if (input$plot_type == "Box Plot") {
      p <- ggplot(df, aes_string(x = input$xvar, y = input$yvar, fill = color_var)) +
        geom_boxplot() + theme_minimal()
      return(ggplotly(p))
    }
  }
  
  output$visual_plot <- renderPlotly({ renderCustomPlot() })
  output$visual_plot_export <- renderPlotly({ renderCustomPlot() })
  
  output$download_plot <- downloadHandler(
    filename = function() {
      paste0("plot_", Sys.Date(), ".png")
    },
    content = function(file) {
      temp <- tempfile(fileext = ".html")
      saveWidget(renderCustomPlot(), temp)
      webshot::webshot(temp, file)
    }
  )
  
  observeEvent(input$get_stock, {
    symbol <- input$symbol
    url <- paste0("https://www.alphavantage.co/query?function=GLOBAL_QUOTE&symbol=", symbol, "&apikey=demo")
    res <- try(fromJSON(url), silent = TRUE)
    if (inherits(res, "try-error")) {
      output$stock_output <- renderText("Error fetching data. Check your internet or symbol.")
    } else {
      quote <- res[["Global Quote"]]
      output$stock_output <- renderPrint({ quote })
    }
  })
  
  output$user_list <- renderDT({
    datatable(users())
  })
  
  observeEvent(input$delete_user, {
    if (input$remove_user != "adminmaster") {
      updated <- users()[users()$username != input$remove_user, ]
      write.csv(updated, user_db, row.names = FALSE)
      users(load_users())
    }
  })
  
  output$isAdmin <- reactive({
    current_user() == "adminmaster"
  })
  outputOptions(output, "isAdmin", suspendWhenHidden = FALSE)
}

shinyApp(ui, server)
