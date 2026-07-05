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
library(shinyWidgets)
library(colourpicker)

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
  skin = "blue",
  dashboardHeader(title = tags$div(
    tags$img(src = "logo.png", height = "30px", style = "margin-right:10px;"),
    "Professional Data Portal"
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
    tags$head(tags$style(HTML(".skin-blue .main-header .logo { background-color: #1e282c; } .skin-blue .main-header .navbar { background-color: #1e282c; } .content-wrapper { background-color: #f5f7fa; } .box { border-radius: 8px; } .box-header { background: #337ab7; color: white; padding: 10px; } .tab-content { padding: 15px; }"))),
    tags$footer("© 2025 Your Company | Contact: support@example.com",
                style = "position:fixed; bottom:0; width:100%; text-align:center; padding:10px; background:#f4f4f4; font-size:14px;"),
    uiOutput("main_ui")
  )
)

server <- function(input, output, session) {
  users <- reactiveVal(load_users())
  current_user <- reactiveVal(NULL)
  user_data <- reactiveValues(dataset = NULL)
  observe({ dir.create("data", showWarnings = FALSE) })
  
  # Render login/signup or main app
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
                DTOutput("editable_table"),
                actionButton("save_changes", "Save Changes")
        ),
        tabItem("visual",
                fluidRow(
                  column(4, uiOutput("dataset_picker")),
                  column(4, uiOutput("x_selector")),
                  column(4, uiOutput("y_selector"))
                ),
                fluidRow(
                  column(4, uiOutput("filter_selector")),
                  column(4, selectInput("plot_type", "Plot Type:",
                                        choices = c("Bar Chart", "Histogram", "Pie Chart", "Line Chart", "Scatterplot", "Box Plot"))),
                  column(4, colourInput("plot_color", "Base Color:", value = "#1f77b4"))
                ),
                plotlyOutput("visual_plot", height = "600px")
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
    datatable(user_data$dataset, editable = TRUE, options = list(scrollX = TRUE))
  })
  
  observeEvent(input$editable_table_cell_edit, {
    info <- input$editable_table_cell_edit
    i <- info$row
    j <- info$col
    v <- info$value
    user_data$dataset[i, j] <- isolate(coerceValue(v, user_data$dataset[i, j]))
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
  
  output$x_selector <- renderUI({
    req(input$selected_dataset)
    df <- readRDS(file.path("data", current_user(), paste0(input$selected_dataset, ".rds")))
    user_data$dataset <- df
    selectInput("xvar", "X-axis:", choices = names(df))
  })
  
  output$y_selector <- renderUI({
    if (input$plot_type %in% c("Bar Chart", "Line Chart", "Scatterplot", "Box Plot")) {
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
  
  renderCustomPlot <- function() {
    req(input$xvar, input$plot_type)
    df <- user_data$dataset
    df <- df[df[[input$xvar]] %in% input$x_filter, ]
    
    if (input$plot_type == "Histogram") {
      p <- ggplot(df, aes_string(x = input$xvar)) +
        geom_histogram(fill = input$plot_color, bins = 30) + theme_minimal()
      return(ggplotly(p))
      
    } else if (input$plot_type == "Bar Chart") {
      if (!is.null(input$yvar)) {
        p <- ggplot(df, aes_string(x = input$xvar, y = input$yvar, fill = input$yvar)) +
          geom_col() + scale_fill_viridis_c() + theme_minimal()
        return(ggplotly(p))
      }
      
    } else if (input$plot_type == "Line Chart") {
      p <- ggplot(df, aes_string(x = input$xvar, y = input$yvar)) +
        geom_line(color = input$plot_color, size = 1.5) + theme_minimal()
      return(ggplotly(p))
      
    } else if (input$plot_type == "Scatterplot") {
      p <- ggplot(df, aes_string(x = input$xvar, y = input$yvar, color = input$yvar)) +
        geom_point(size = 3) + scale_color_viridis_c() + theme_minimal()
      return(ggplotly(p))
      
    } else if (input$plot_type == "Box Plot") {
      p <- ggplot(df, aes_string(x = input$xvar, y = input$yvar, fill = input$xvar)) +
        geom_boxplot() + theme_minimal()
      return(ggplotly(p))
      
    } else if (input$plot_type == "Pie Chart") {
      df_pie <- df %>% group_by(.data[[input$xvar]]) %>% summarise(count = n())
      plot_ly(df_pie, labels = ~get(input$xvar), values = ~count, type = "pie",
              textinfo = 'label+value+percent')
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
#shiny::runApp(host = "0.0.0.0",port = 4081)
