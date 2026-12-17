# Start with shiny::runApp() from this project directory.
source("global.R", local = TRUE)
 
    library(shiny)
    library(shinydashboard)
    library(bslib)
    library(plotly)
    library(DT)
    library(readxl)
    library(openxlsx)
    library(dplyr)
    library(tidyr)
    library(blastula)
    library(htmltools)



analysis_ns <- NS("analysis")

inputdata_tab <- tabItem("inputdata",
  fluidRow(
    box(width = 8, title = "Load the monthly resource workbook",
      status = "primary", solidHeader = TRUE,
      p("Upload a workbook with Team Member, Email, Manager, Study Number and month columns. Optional fields include SLP, Name and Manager Email."),
      fileInput("source_file", "Excel workbook or CSV",
        accept = c(".xlsx", ".xls", ".csv")),
      tags$hr(),
      textInput("source_url", "Or load a direct file URL",
        placeholder = "https://server/path/resource-plan.xlsx"),
      actionButton("load_url", "Load URL", icon = icon("download"),
        class = "btn-primary"),
      br(), br(), uiOutput("input_status")
    ),
    box(width = 4, title = "Input checks",
      status = "info", solidHeader = TRUE,
      p("Month cells are converted to hours. Blank cells become 0. Missing emails, non-numeric hour values and duplicate assignments appear in the validation log."),
      p("Monthly target is 160 hours per team member, summed across all studies.")
    )
  ),
  fluidRow(box(width = 12, title = "Validation log", status = "primary",
    solidHeader = TRUE, DTOutput("validation_log")))
)
analytics_tabs <- mod_analytics_ui("analysis")
email_tab <- tabItem("email", mod_email_ui("mail"))
reports_tab <- tabItem("reports", mod_reports_ui("reports"))
all_tabs <- do.call(tabItems, c(list(inputdata_tab), analytics_tabs,
  list(email_tab, reports_tab)))

ui <- dashboardPage(
  skin = "blue",
  title = "Clinical Resource Utilization",
  header = dashboardHeader(title = "Clinical Resource Utilization"),
  sidebar = dashboardSidebar(
    width = 285,
    shiny::uiOutput("navigation"),
    shiny::uiOutput("role_badge"),
    mod_filters_ui("filters")
  ),
  body = dashboardBody(
    tags$head(
      tags$style(HTML("
      body,.content-wrapper,.right-side{background:#F7F8FC;color:#344054}
      .main-header .logo,.main-header .navbar{background:#7899B6!important}
      .main-sidebar{background:#F1F4F8}
      .sidebar-menu>li>a{color:#475467;font-weight:600}
      .sidebar-menu>li.active>a{background:#DCE8F2!important;color:#344054!important;border-left-color:#7899B6!important}
      .box{border:0;border-radius:14px;box-shadow:0 3px 14px rgba(52,64,84,.07)}
      .box.box-solid.box-primary>.box-header{background:#DCE8F2;color:#344054;border-radius:14px 14px 0 0}
      .box-header .box-title{font-weight:700}
      .small-box{border-radius:14px;box-shadow:0 3px 14px rgba(52,64,84,.07)}
      .small-box h3,.small-box p{color:#344054!important}
      .small-box .icon-large{color:rgba(52,64,84,.18)!important}
      .sidebar-role{padding:12px 15px;color:#667085;font-size:12px}
      .home-intro{padding:8px 4px 14px;color:#475467}
      .home-intro h2{color:#344054;font-weight:700}
      .home-intro p{font-size:15px;line-height:1.6}
      .dataTables_wrapper{overflow-x:auto}
      .email-preview{background:#fff;border:1px solid #e4e7ec;border-radius:10px;padding:16px;margin:12px 0}
      .content-header h1{font-weight:700}
    "))),
    all_tabs
  )
)

ui <- htmltools::attachDependencies(ui,
  bslib::bs_theme_dependencies(bslib::bs_theme(version = 3,
    bootswatch = "flatly", primary = "#7899B6")),
  append = TRUE)

server <- function(input, output, session) {
  identity <- reactiveVal(get_user_context(session))
  raw_data <- reactiveVal(empty_resource_data())
  source_label <- reactiveVal("No data loaded")
  validation_issues <- reactiveVal(data.frame(
    Severity=character(), Issue=character(), Rows=character(), Details=character()))

  scoped_data <- reactive({
    scope_data_for_user(raw_data(), identity())
  })
  filter_values <- mod_filters_server("filters", scoped_data)

  load_path <- function(path, label, extension = tools::file_ext(label)) {
    if (identity()$role != "Admin") {
      showNotification("Only an Admin role can load or replace input data.", type = "error")
      return(invisible(NULL))
    }
    tryCatch({
      extension <- tolower(extension)
      reader <- if (extension == "csv") {
        function(p) utils::read.csv(p, check.names = FALSE, stringsAsFactors = FALSE,
          na.strings = c("", "NA"))
      } else {
        function(p) as.data.frame(readxl::read_excel(p, .name_repair = "minimal"),
          check.names = FALSE)
      }
      loaded <- load_resource_data(path, reader = reader)
      raw_data(loaded$data)
      validation_issues(loaded$issues)
      source_label(label)
      showNotification(paste("Loaded", label, "—", nrow(loaded$data), "member-study-month rows."),
        type = "message")
    }, error = function(e) {
      showNotification(paste("Could not load data:", conditionMessage(e)),
        type = "error", duration = NULL)
    })
  }

  observeEvent(input$source_file, {
    req(input$source_file)
    load_path(input$source_file$datapath, input$source_file$name,
      tools::file_ext(input$source_file$name))
  })
  observeEvent(input$load_url, {
    req(input$source_url)
    url <- trimws(input$source_url)
    if (!grepl("^https?://", url, ignore.case = TRUE)) {
      showNotification("Enter a direct http:// or https:// file URL.", type = "error")
      return()
    }
    ext <- tolower(tools::file_ext(sub("[?#].*$", "", url)))
    if (!ext %in% c("xlsx", "xls", "csv")) {
      showNotification("The URL must end in .xlsx, .xls, or .csv.", type = "error")
      return()
    }
    temp_path <- tempfile(fileext = paste0(".", ext))
    tryCatch({
      utils::download.file(url, temp_path, mode = "wb", quiet = TRUE)
      load_path(temp_path, paste("URL:", basename(sub("[?#].*$", "", url))))
    }, error = function(e) {
      showNotification(paste("URL load failed:", conditionMessage(e)), type = "error")
    }, finally = unlink(temp_path))
  })

  base_data <- reactive({
    f <- filter_values()
    shiny::validate(shiny::need(f$full_limit > f$under_limit,
      "The fully utilized upper band must be higher than the under-utilized lower band."))
    apply_global_filters(scoped_data(), f)
  })
  member_summary_all <- reactive({
    f <- filter_values()
    summarize_members(base_data(), DEFAULT_MONTHLY_TARGET,
      f$under_limit, f$full_limit)
  })
  member_summary <- reactive({
    filter_status(member_summary_all(), filter_values()$status)
  })
  filtered_data <- reactive({
    add_member_status(base_data(), member_summary())
  })

  output$navigation <- renderUI({
    role <- identity()$role
    item <- function(label, tab, icon_name) menuItem(label, tabName = tab, icon = icon(icon_name))
    nav <- list()
    if (role == "Admin") nav <- c(nav, list(item("Input Data", "inputdata", "upload")))
    nav <- c(nav, list(
      item("Overview", analysis_ns("overview"), "dashboard"),
      item("Team Member vs Hours", analysis_ns("memberhours"), "bar-chart"),
      item("Team Member vs Studies", analysis_ns("memberstudies"), "th"),
      item("Multi-study Distribution", analysis_ns("multistudy"), "tasks")
    ))
    if (role %in% c("Admin", "Manager"))
      nav <- c(nav, list(item("Manager View", analysis_ns("manager"), "users")))
    nav <- c(nav, list(
      item("Trends and Peaks", analysis_ns("trends"), "line-chart"),
      item("Study View", analysis_ns("study"), "book"),
      item("Exceptions", analysis_ns("exceptions"), "exclamation-triangle")
    ))
    if (role %in% c("Admin", "Manager")) nav <- c(nav, list(item("Email Alerts", "email", "envelope")))
    nav <- c(nav, list(item("Reports and Export", "reports", "file-excel")))
    do.call(sidebarMenu, c(list(id = "main_tabs",
      selected = if (role == "Admin") "inputdata" else analysis_ns("overview")), nav))
  })
  output$role_badge <- renderUI({
    tags$div(class = "sidebar-role",
      tags$b(paste(identity()$role, "access")),
      if (nzchar(identity()$name)) tags$span(paste(" · ", identity()$name)))
  })
  output$input_status <- renderUI({
    if (!nrow(raw_data())) return(tags$div(class = "alert alert-info",
      "No input loaded. Select an Excel/CSV file or provide a direct file URL."))
    tags$div(class = "alert alert-success",
      tags$b("Loaded: "), source_label(), " · ",
      dplyr::n_distinct(raw_data()$Member), " members · ",
      dplyr::n_distinct(raw_data()$Study), " studies · ",
      dplyr::n_distinct(raw_data()$Month), " months")
  })
  output$validation_log <- renderDT({
    datatable(validation_issues(), rownames = FALSE,
      options = list(pageLength = 10, scrollX = TRUE))
  })

  mod_analytics_server("analysis", filtered_data, member_summary,
    DEFAULT_MONTHLY_TARGET)
  mod_email_server("mail", member_summary_all, base_data, identity)
  mod_reports_server("reports", filtered_data, member_summary)
}

shinyApp(ui, server)
