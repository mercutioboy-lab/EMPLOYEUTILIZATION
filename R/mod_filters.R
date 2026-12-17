mod_filters_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::h4("Global filters"),
    shiny::selectizeInput(ns("month"), "Month", choices = "All months",
      selected = "All months", multiple = TRUE),
    shiny::selectizeInput(ns("manager"), "Manager", choices = "All managers",
      selected = "All managers", multiple = TRUE),
    shiny::selectizeInput(ns("study"), "Study", choices = "All studies",
      selected = "All studies", multiple = TRUE),
    shiny::selectizeInput(ns("member"), "Team member", choices = "All members",
      selected = "All members", multiple = TRUE),
    shiny::selectizeInput(ns("status"), "Utilization status",
      choices = "All statuses", selected = "All statuses", multiple = TRUE),
    shiny::tags$hr(),
    shiny::numericInput(ns("under_limit"), "Under-utilized below (%)", 90,
      min = 0, max = 300, step = 1),
    shiny::numericInput(ns("full_limit"), "Fully utilized up to (%)", 110,
      min = 1, max = 400, step = 1),
    shiny::uiOutput(ns("band_message"))
  )
}

mod_filters_server <- function(id, data) {
  shiny::moduleServer(id, function(input, output, session) {
    shiny::observeEvent(data(), {
      x <- data()
      update_choices <- function(id, values, all_label, selected) {
        options <- sort(unique(as.character(values)))
        options <- options[!is.na(options) & nzchar(options)]
        current <- selected
        if (is.null(current) || !length(current) ||
            (!all_label %in% current && !any(current %in% options))) current <- all_label
        updateSelectizeInput(session, id, choices = c(all_label, options),
          selected = current, server = TRUE)
      }
      update_choices("month", x$Month, "All months", input$month)
      update_choices("manager", x$Manager, "All managers", input$manager)
      update_choices("study", x$Study, "All studies", input$study)
      update_choices("member", x$Member, "All members", input$member)
    }, ignoreInit = TRUE)

    output$band_message <- shiny::renderUI({
      if (is.null(input$under_limit) || is.null(input$full_limit)) return(NULL)
      if (input$full_limit <= input$under_limit)
        shiny::tags$span("Full limit must be higher than under limit.", class = "text-danger")
    })

    clean_selection <- function(x, all_label) {
      if (is.null(x) || !length(x) || all_label %in% x) character() else x
    }
    shiny::reactive({
      list(
        month = clean_selection(input$month, "All months"),
        manager = clean_selection(input$manager, "All managers"),
        study = clean_selection(input$study, "All studies"),
        member = clean_selection(input$member, "All members"),
        status = clean_selection(input$status, "All statuses"),
        under_limit = if (is.null(input$under_limit)) 90 else input$under_limit,
        full_limit = if (is.null(input$full_limit)) 110 else input$full_limit
      )
    })
  })
}

