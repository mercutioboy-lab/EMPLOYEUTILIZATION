mod_email_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::fluidRow(
      shinydashboard::box(width = 7, title = "Utilization email alerts",
        status = "primary", solidHeader = TRUE,
        shiny::p("Select under- or over-utilized members to preview the HTML alert before sending."),
        shiny::selectInput(ns("alert_status"), "Members to alert",
          choices = c("Under-utilized", "Over-utilized"), selected = "Under-utilized"),
        shiny::selectizeInput(ns("alert_members"), "Team members", choices = NULL,
          multiple = TRUE, options = list(plugins = list("remove_button"))),
        shiny::textInput(ns("subject"), "Email subject", "Monthly resource utilization alert"),
        shiny::uiOutput(ns("preview")),
        shiny::actionButton(ns("send"), "Send to selected",
          icon = shiny::icon("paper-plane"), class = "btn-primary"),
        shiny::br(), shiny::br(), shiny::verbatimTextOutput(ns("status"))
      ),
      shinydashboard::box(width = 5, title = "Recipients and delivery",
        status = "info", solidHeader = TRUE,
        shiny::p("Each member receives their own message. Their manager email and the leadership list are added as CC recipients when present."),
        shiny::tags$ul(
          shiny::tags$li("Set OUTLOOK_SMTP_USER and OUTLOOK_SMTP_PASSWORD in the server environment."),
          shiny::tags$li("Optional: set OUTLOOK_SMTP_HOST, OUTLOOK_SMTP_PORT, OUTLOOK_SMTP_FROM and LEADERSHIP_EMAILS."),
          shiny::tags$li("The workbook needs a Manager Email column for manager copies.")
        )
      )
    )
  )
}

mod_email_server <- function(id, members, data, identity) {
  shiny::moduleServer(id, function(input, output, session) {
    status_message <- shiny::reactiveVal("")
    shiny::observeEvent(list(members(), input$alert_status), {
      x <- members()
      eligible <- x$Member[x$Status == input$alert_status]
      eligible <- sort(unique(eligible))
      selected <- intersect(input$alert_members, eligible)
      shiny::updateSelectizeInput(session, "alert_members",
        choices = eligible, selected = selected, server = TRUE)
    }, ignoreInit = TRUE)

    chosen <- shiny::reactive({
      x <- members()
      shiny::req(input$alert_members)
      dplyr::filter(x, Member %in% input$alert_members,
        Status == input$alert_status)
    })
    leadership_recipients <- function() {
      x <- trimws(unlist(strsplit(Sys.getenv("LEADERSHIP_EMAILS", ""),
        "[,;]", perl = TRUE)))
      unique(x[nzchar(x)])
    }
    recipient_row <- function(member, email) {
      rows <- dplyr::filter(data(), Member == member,
        tolower(Email) == tolower(email))
      member_to <- unique(rows$Email[nzchar(rows$Email)])
      manager_cc <- unique(rows$Manager_Email[nzchar(rows$Manager_Email)])
      if (!length(member_to) && length(manager_cc)) {
        to <- manager_cc[1]
        cc <- unique(c(manager_cc[-1], leadership_recipients()))
      } else {
        to <- member_to
        cc <- unique(c(manager_cc, leadership_recipients()))
      }
      list(to = to, cc = setdiff(cc, to), rows = rows,
        manager_fallback = !length(member_to) && length(manager_cc) > 0)
    }

    output$preview <- shiny::renderUI({
      x <- chosen()
      rows <- lapply(seq_len(nrow(x)), function(i) {
        recipients <- recipient_row(x$Member[i], x$Email[i])
        shiny::tags$tr(
          shiny::tags$td(x$Member[i]),
          shiny::tags$td(paste(recipients$to, collapse = "; ")),
          shiny::tags$td(paste(recipients$cc, collapse = "; ")),
          shiny::tags$td(x$Status[i]),
          shiny::tags$td(sprintf("%.1f%%", x$Utilization_Percent[i])),
          shiny::tags$td(sprintf("%.1f / 160 hours", x$Avg_Month_Hours[i]))
        )
      })
      shiny::tags$div(class = "email-preview",
        shiny::tags$h4("Preview"),
        shiny::tags$p("Resource utilization alert"),
        shiny::tags$table(class = "table table-striped",
          shiny::tags$thead(shiny::tags$tr(
            shiny::tags$th("Member"), shiny::tags$th("To"), shiny::tags$th("CC"),
            shiny::tags$th("Status"),
            shiny::tags$th("Utilization"), shiny::tags$th("Monthly hours"))),
          shiny::tags$tbody(rows))
      )
    })

    output$status <- shiny::renderText(status_message())
    shiny::observeEvent(input$send, {
      ctx <- identity()
      if (!ctx$role %in% c("Admin", "Manager")) {
        status_message("Your role cannot send group alerts.")
        return()
      }
      selected <- tryCatch(chosen(), error = function(e) data.frame())
      if (!nrow(selected)) {
        status_message("Select at least one eligible member.")
        return()
      }
      smtp_user <- Sys.getenv("OUTLOOK_SMTP_USER", "")
      smtp_password <- Sys.getenv("OUTLOOK_SMTP_PASSWORD", "")
      if (!nzchar(smtp_user) || !nzchar(smtp_password)) {
        status_message("SMTP is not configured. Set OUTLOOK_SMTP_USER and OUTLOOK_SMTP_PASSWORD.")
        return()
      }
      sent <- character()
      failed <- character()
      for (i in seq_len(nrow(selected))) {
        member <- selected$Member[i]
        recipients <- recipient_row(member, selected$Email[i])
        member_data <- recipients$rows
        to <- recipients$to
        cc <- recipients$cc
        if (!length(to)) {
          failed <- c(failed, paste(member, "(no member or manager email)"))
          next
        }
        study_rows <- member_data |>
          dplyr::group_by(Study) |>
          dplyr::summarise(Hours = sum(Hours, na.rm = TRUE), .groups = "drop")
        study_lines <- paste0("- ", study_rows$Study, ": ",
          round(study_rows$Hours, 1), " hours", collapse = "\n")
        body_text <- paste0(
          "## Resource utilization alert\n\n",
          "Member: ", member, "\n\n",
          "Status: ", selected$Status[i], "\n\n",
          "Utilization: ", round(selected$Utilization_Percent[i], 1), "%\n\n",
          "Average monthly hours: ", round(selected$Avg_Month_Hours[i], 1),
          " of 160\n\n",
          if (recipients$manager_fallback) "Member email was unavailable; this alert was addressed to the manager.\n\n" else "",
          "### Hours by study\n\n", study_lines
        )
        email <- blastula::compose_email(
          body = blastula::md(body_text),
          footer = blastula::md("Clinical Programming Resource Utilization")
        )
        credentials <- blastula::creds_envvar(
          user = smtp_user, pass_envvar = "OUTLOOK_SMTP_PASSWORD",
          host = Sys.getenv("OUTLOOK_SMTP_HOST", "smtp.office365.com"),
          port = as.integer(Sys.getenv("OUTLOOK_SMTP_PORT", "587")),
          use_ssl = identical(tolower(Sys.getenv("OUTLOOK_SMTP_USE_SSL", "false")), "true")
        )
        tryCatch({
          blastula::smtp_send(email,
            from = Sys.getenv("OUTLOOK_SMTP_FROM", smtp_user),
            to = to, cc = cc, subject = input$subject,
            credentials = credentials, verbose = FALSE)
          sent <- c(sent, if (recipients$manager_fallback)
            paste(member, "(manager fallback)") else member)
        }, error = function(e) {
          failed <<- c(failed, paste(member, conditionMessage(e)))
        })
      }
      status_message(paste(
        if (length(sent)) paste("Sent:", paste(sent, collapse = ", ")) else "No alerts sent.",
        if (length(failed)) paste("Failed:", paste(failed, collapse = "; ")) else ""
      ))
    })
  })
}

