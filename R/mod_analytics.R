chart_png <- function(plot, filename) {
  plotly::config(plot, displaylogo = FALSE,
    toImageButtonOptions = list(format = "png", filename = filename,
      width = 1400, height = 900, scale = 2))
}

matrix_from_long <- function(data, row_col, col_col, value_col) {
  if (!nrow(data)) return(list(x = character(), y = character(), z = matrix(numeric(), 0, 0)))
  wide <- tidyr::pivot_wider(data,
    names_from = dplyr::all_of(col_col),
    values_from = dplyr::all_of(value_col),
    values_fill = 0)
  y <- as.character(wide[[row_col]])
  wide[[row_col]] <- NULL
  z <- as.matrix(wide)
  storage.mode(z) <- "numeric"
  list(x = names(wide), y = y, z = z)
}

mod_analytics_ui <- function(id) {
  ns <- shiny::NS(id)
  list(
    tabItem(ns("overview"),
      fluidRow(box(width = 12, class = "home-intro",
        shiny::h2("Clinical Resource Utilization | Overview"),
        shiny::p("Purpose: show how clinical programming capacity is distributed across team members, studies, and managers, and highlight workload that needs rebalancing."),
        shiny::p("How to use this dashboard: load the monthly workbook in Input Data, review the status cards, then use the global filters and the team, manager, study, trend, and exception views to investigate workload. Email Alerts previews a message before sending; Reports and Export downloads the filtered Excel report."),
        shiny::p("Member status is calculated from all study hours against the 160-hour monthly target."))),
      fluidRow(
        valueBoxOutput(ns("kpi_members"), width = 3),
        valueBoxOutput(ns("kpi_studies"), width = 3),
        valueBoxOutput(ns("kpi_hours"), width = 3),
        valueBoxOutput(ns("kpi_average"), width = 3)
      ),
      fluidRow(
        valueBoxOutput(ns("kpi_under"), width = 4),
        valueBoxOutput(ns("kpi_full"), width = 4),
        valueBoxOutput(ns("kpi_over"), width = 4)
      ),
      fluidRow(
        box(width = 5, title = "Monthly utilization status split", status = "primary",
          solidHeader = TRUE, plotlyOutput(ns("status_donut"), height = 340)),
        box(width = 7, title = "Hours by month", status = "primary",
          solidHeader = TRUE, plotlyOutput(ns("overview_monthly"), height = 340))
      )
    ),
    tabItem(ns("memberhours"),
      fluidRow(box(width = 12, title = "Team member vs monthly hours",
        status = "primary", solidHeader = TRUE,
        p("Bars show average hours per selected month. The dashed line marks the 160-hour monthly target."),
        plotlyOutput(ns("member_hours"), height = 580)))
    ),
    tabItem(ns("memberstudies"),
      fluidRow(
        box(width = 12, title = "Member × study hours heatmap",
          status = "primary", solidHeader = TRUE, plotlyOutput(ns("member_study_heatmap"), height = 540))
      ),
      fluidRow(
        box(width = 12, title = "Study workload split by team member",
          status = "primary", solidHeader = TRUE, plotlyOutput(ns("member_study_stack"), height = 420))
      )
    ),
    tabItem(ns("multistudy"),
      fluidRow(
        box(width = 7, title = "Studies per team member",
          status = "primary", solidHeader = TRUE, plotlyOutput(ns("study_count_hist"), height = 360)),
        box(width = 5, title = "Context-switching risk (3+ studies)",
          status = "primary", solidHeader = TRUE, DTOutput(ns("context_risk")))
      )
    ),
    tabItem(ns("manager"),
      fluidRow(
        box(width = 7, title = "Manager hours split by team member",
          status = "primary", solidHeader = TRUE, plotlyOutput(ns("manager_hours"), height = 440)),
        box(width = 5, title = "Manager × utilization status",
          status = "primary", solidHeader = TRUE, plotlyOutput(ns("manager_status"), height = 440))
      ),
      fluidRow(box(width = 12, title = "Manager → SLP → team member",
        status = "primary", solidHeader = TRUE, plotlyOutput(ns("manager_structure"), height = 360)))
    ),
    tabItem(ns("trends"),
      fluidRow(
        box(width = 4, title = "Trend series", selectInput(ns("trend_group"), NULL,
          choices = c("Overall" = "overall", "Per manager" = "manager", "Per member" = "member"),
          selected = "overall")),
        valueBoxOutput(ns("kpi_forecast"), width = 4),
        box(width = 4, title = "Forecast method",
          p("Next month estimate is the average of the last three selected monthly totals, or all available months when fewer than three are present."))
      ),
      fluidRow(box(width = 12, title = "Monthly hours and peaks",
        status = "primary", solidHeader = TRUE, plotlyOutput(ns("monthly_trend"), height = 430))),
      fluidRow(box(width = 12, title = "Month-over-month change",
        status = "primary", solidHeader = TRUE, DTOutput(ns("monthly_change")))
      )
    ),
    tabItem(ns("study"),
      fluidRow(
        box(width = 12, title = "Study hours by team member",
          status = "primary", solidHeader = TRUE, plotlyOutput(ns("study_members"), height = 440))
      ),
      fluidRow(
        box(width = 12, title = "Study × month hours heatmap",
          status = "primary", solidHeader = TRUE, plotlyOutput(ns("study_month_heatmap"), height = 480))
      )
    ),
    tabItem(ns("exceptions"),
      fluidRow(box(width = 12, title = "Utilization exceptions",
        status = "primary", solidHeader = TRUE,
        p("Ranked by monthly hours away from the target. Positive gap is under-utilized; negative gap is over-utilized."),
        DTOutput(ns("exceptions")))
      )
    )
  )
}

mod_analytics_server <- function(id, data, members, monthly_target) {
  moduleServer(id, function(input, output, session) {
    status_colors <- c("Under-utilized" = "#A9C9E8",
      "Fully utilized" = "#A9D8CE", "Over-utilized" = "#E6A0A0",
      "No assigned hours" = "#D2C4E8")

    output$kpi_members <- renderValueBox({
      valueBox(if (nrow(members())) nrow(members()) else "—", "Team members",
        icon("users"), color = "aqua")
    })
    output$kpi_studies <- renderValueBox({
      valueBox(if (nrow(data())) dplyr::n_distinct(data()$Study) else "—",
        "Studies", icon("book"), color = "purple")
    })
    output$kpi_hours <- renderValueBox({
      valueBox(if (nrow(data())) format(round(sum(data()$Hours), 1), big.mark = ",") else "—",
        "Hours allocated", icon("clock"), color = "teal")
    })
    output$kpi_average <- renderValueBox({
      x <- members()
      avg <- if (nrow(x)) mean(x$Utilization_Percent, na.rm = TRUE) else NA_real_
      valueBox(if (is.finite(avg)) paste0(round(avg, 1), "%") else "—",
        "Average utilization", icon("bar-chart"), color = "blue")
    })
    output$kpi_under <- renderValueBox({
      valueBox(sum(members()$Status == "Under-utilized", na.rm = TRUE),
        "Under-utilized", icon("arrow-down"), color = "light-blue")
    })
    output$kpi_full <- renderValueBox({
      valueBox(sum(members()$Status == "Fully utilized", na.rm = TRUE),
        "Fully utilized", icon("check-circle"), color = "teal")
    })
    output$kpi_over <- renderValueBox({
      valueBox(sum(members()$Status == "Over-utilized", na.rm = TRUE),
        "Over-utilized", icon("exclamation-triangle"), color = "red")
    })

    output$status_donut <- renderPlotly({
      counts <- as.data.frame(table(factor(members()$Status,
        levels = names(status_colors))), stringsAsFactors = FALSE)
      names(counts) <- c("Status", "Members")
      counts <- dplyr::filter(counts, Members > 0)
      validate(need(nrow(counts) > 0, "Load data to see the status split."))
      chart_png(plot_ly(counts, labels = ~Status, values = ~Members,
        type = "pie", hole = 0.62, sort = FALSE,
        marker = list(colors = unname(status_colors[counts$Status]))) |>
        layout(showlegend = TRUE, margin = list(t = 20, b = 20)), "utilization-status")
    })
    output$overview_monthly <- renderPlotly({
      x <- make_monthly_summary(data())
      validate(need(nrow(x) > 0, "Load data to see monthly hours."))
      chart_png(plot_ly(x, x = ~Month, y = ~Hours, type = "scatter",
        mode = "lines+markers", line = list(color = "#7899B6", width = 3),
        marker = list(color = ifelse(x$Peak, "#F4C9B8", "#A9C9E8"),
          size = ifelse(x$Peak, 13, 8), symbol = ifelse(x$Peak, "star", "circle")),
        hovertemplate = "%{x}<br>%{y:.1f} hours<extra></extra>") |>
        layout(yaxis = list(title = "Hours"), xaxis = list(title = "Month")), "monthly-hours")
    })

    output$member_hours <- renderPlotly({
      x <- members()
      validate(need(nrow(x) > 0, "No members match these filters."))
      x <- x[order(x$Avg_Month_Hours), , drop = FALSE]
      x$Status <- factor(x$Status, levels = names(status_colors))
      chart_png(plot_ly(x, x = ~Avg_Month_Hours,
        y = ~factor(Member, levels = Member), color = ~Status, type = "bar",
        orientation = "h", colors = unname(status_colors),
        text = ~paste0(round(Utilization_Percent, 1), "%"),
        textposition = "outside",
        hovertemplate = "%{y}<br>%{x:.1f} hours/month<extra></extra>") |>
        layout(barmode = "overlay", xaxis = list(title = "Average hours per month"),
          yaxis = list(title = "Team member"),
          shapes = list(list(type = "line", x0 = monthly_target, x1 = monthly_target,
            y0 = 0, y1 = 1, yref = "paper", line = list(color = "#344054", dash = "dash")))),
        "member-monthly-hours")
    })

    output$member_study_heatmap <- renderPlotly({
      x <- data() |>
        dplyr::group_by(Member, Study) |>
        dplyr::summarise(Hours = sum(Hours), .groups = "drop")
      validate(need(nrow(x) > 0, "No member-study records match these filters."))
      mat <- matrix_from_long(x, "Member", "Study", "Hours")
      chart_png(plot_ly(x = mat$x, y = mat$y, z = mat$z, type = "heatmap",
        colorscale = list(c(0, "#F7F8FC"), c(0.5, "#A9C9E8"), c(1, "#7899B6")),
        hovertemplate = "%{y}<br>%{x}<br>%{z:.1f} hours<extra></extra>") |>
        layout(xaxis = list(title = "Study"), yaxis = list(title = "Team member")), "member-study-heatmap")
    })
    output$member_study_stack <- renderPlotly({
      x <- data() |>
        dplyr::group_by(Member, Study) |>
        dplyr::summarise(Hours = sum(Hours), .groups = "drop")
      validate(need(nrow(x) > 0, "No member-study records match these filters."))
      chart_png(plot_ly(x, x = ~Member, y = ~Hours, color = ~Study, type = "bar",
        text = ~paste0(Study, ": ", round(Hours, 1), " h"),
        hovertemplate = "%{x}<br>%{text}<extra></extra>") |>
        layout(barmode = "stack", xaxis = list(title = "Team member", tickangle = -30),
          yaxis = list(title = "Hours")), "member-study-hours")
    })

    output$study_count_hist <- renderPlotly({
      x <- members()
      validate(need(nrow(x) > 0, "No members match these filters."))
      chart_png(plot_ly(x, x = ~Studies, type = "histogram",
        xbins = list(size = 1), marker = list(color = "#D2C4E8"),
        hovertemplate = "%{x} studies<br>%{y} members<extra></extra>") |>
        layout(xaxis = list(title = "Number of studies", dtick = 1),
          yaxis = list(title = "Number of members")), "studies-per-member")
    })
    output$context_risk <- renderDT({
      x <- dplyr::filter(members(), Studies >= 3)
      datatable(x[, c("Member", "Email", "Managers", "Studies",
        "Avg_Month_Hours", "Utilization_Percent", "Status"), drop = FALSE],
        rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE))
    })

    output$manager_hours <- renderPlotly({
      x <- data() |>
        dplyr::group_by(Manager, Member) |>
        dplyr::summarise(Hours = sum(Hours), .groups = "drop")
      validate(need(nrow(x) > 0, "No manager records match these filters."))
      chart_png(plot_ly(x, x = ~Manager, y = ~Hours, color = ~Member,
        type = "bar", hovertemplate = "%{x}<br>%{legendgroup}: %{y:.1f} hours<extra></extra>") |>
        layout(barmode = "stack", xaxis = list(title = "Manager"),
          yaxis = list(title = "Team hours")), "manager-team-hours")
    })
    output$manager_status <- renderPlotly({
      x <- data() |>
        dplyr::distinct(Manager, Member, Status) |>
        dplyr::count(Manager, Status, name = "Members")
      validate(need(nrow(x) > 0, "No manager status records match these filters."))
      mat <- matrix_from_long(x, "Manager", "Status", "Members")
      chart_png(plot_ly(x = mat$x, y = mat$y, z = mat$z, type = "heatmap",
        colorscale = list(c(0, "#F7F8FC"), c(0.5, "#A9D8CE"), c(1, "#7899B6")),
        hovertemplate = "%{y}<br>%{x}: %{z} members<extra></extra>") |>
        layout(xaxis = list(title = "Status"), yaxis = list(title = "Manager")), "manager-status")
    })
    output$manager_structure <- renderPlotly({
      x <- data() |>
        dplyr::group_by(Manager, SLP, Member) |>
        dplyr::summarise(Hours = sum(Hours), .groups = "drop") |>
        dplyr::filter(Hours > 0)
      validate(need(nrow(x) > 0, "No positive-hour manager, SLP, and member paths match these filters."))
      x$Manager_Node <- paste("Manager:", x$Manager)
      x$SLP_Node <- paste("SLP:", x$SLP)
      x$Member_Node <- paste("Member:", x$Member)
      manager_slp <- x |>
        dplyr::group_by(Manager_Node, SLP_Node) |>
        dplyr::summarise(Hours = sum(Hours), .groups = "drop")
      slp_member <- x |>
        dplyr::group_by(SLP_Node, Member_Node) |>
        dplyr::summarise(Hours = sum(Hours), .groups = "drop")
      nodes <- unique(c(x$Manager_Node, x$SLP_Node, x$Member_Node))
      chart_png(plot_ly(type = "sankey", orientation = "h",
        node = list(label = nodes, pad = 14, thickness = 18,
          color = rep(c("#A9C9E8", "#D2C4E8", "#F4C9B8"), length.out = length(nodes))),
        link = list(
          source = c(match(manager_slp$Manager_Node, nodes) - 1,
            match(slp_member$SLP_Node, nodes) - 1),
          target = c(match(manager_slp$SLP_Node, nodes) - 1,
            match(slp_member$Member_Node, nodes) - 1),
          value = c(manager_slp$Hours, slp_member$Hours))) |>
        layout(font = list(size = 11)), "manager-slp-member-flow")
    })

    output$monthly_trend <- renderPlotly({
      x <- data()
      validate(need(nrow(x) > 0, "No monthly records match these filters."))
      group <- if (is.null(input$trend_group)) "overall" else input$trend_group
      if (group == "manager") {
        trend <- x |>
          dplyr::group_by(Month, Series = Manager) |>
          dplyr::summarise(Hours = sum(Hours), .groups = "drop")
      } else if (group == "member") {
        trend <- x |>
          dplyr::group_by(Month, Series = Member) |>
          dplyr::summarise(Hours = sum(Hours), .groups = "drop")
      } else {
        trend <- x |>
          dplyr::group_by(Month) |>
          dplyr::summarise(Hours = sum(Hours), .groups = "drop") |>
          dplyr::mutate(Series = "Overall")
      }
      trend <- trend |>
        dplyr::group_by(Series) |>
        dplyr::mutate(Peak = Hours == max(Hours, na.rm = TRUE)) |>
        dplyr::ungroup()
      chart_png(plot_ly(trend, x = ~Month, y = ~Hours, color = ~Series,
        type = "scatter", mode = "lines+markers",
        marker = list(size = ifelse(trend$Peak, 13, 7),
          symbol = ifelse(trend$Peak, "star", "circle")),
        hovertemplate = "%{x}<br>%{y:.1f} hours<extra></extra>") |>
        layout(xaxis = list(title = "Month"), yaxis = list(title = "Hours"),
          legend = list(orientation = "h", y = -0.2)), "monthly-trends-peaks")
    })
    output$monthly_change <- renderDT({
      x <- make_monthly_summary(data())
      x$Change <- round(x$Change, 1)
      x$Change_Percent <- round(x$Change_Percent, 1)
      datatable(x, rownames = FALSE, options = list(pageLength = 12, scrollX = TRUE))
    })
    output$kpi_forecast <- renderValueBox({
      monthly <- make_monthly_summary(data())
      if (!nrow(monthly)) return(valueBox("—", "Next month forecast (hours)", icon("line-chart"), color = "purple"))
      value <- mean(tail(monthly$Hours, 3), na.rm = TRUE)
      valueBox(format(round(value, 1), big.mark = ","), "Next month forecast (hours)",
        icon("line-chart"), color = "purple")
    })

    output$study_members <- renderPlotly({
      x <- data() |>
        dplyr::group_by(Study, Member) |>
        dplyr::summarise(Hours = sum(Hours), .groups = "drop")
      validate(need(nrow(x) > 0, "No study records match these filters."))
      chart_png(plot_ly(x, x = ~Study, y = ~Hours, color = ~Member,
        type = "bar", hovertemplate = "%{x}<br>%{legendgroup}: %{y:.1f} hours<extra></extra>") |>
        layout(barmode = "stack", xaxis = list(title = "Study", tickangle = -25),
          yaxis = list(title = "Hours")), "study-members-hours")
    })
    output$study_month_heatmap <- renderPlotly({
      x <- data() |>
        dplyr::group_by(Study, Month) |>
        dplyr::summarise(Hours = sum(Hours), .groups = "drop")
      validate(need(nrow(x) > 0, "No study-month records match these filters."))
      mat <- matrix_from_long(x, "Study", "Month", "Hours")
      chart_png(plot_ly(x = mat$x, y = mat$y, z = mat$z, type = "heatmap",
        colorscale = list(c(0, "#F7F8FC"), c(0.5, "#D2C4E8"), c(1, "#7899B6")),
        hovertemplate = "%{y}<br>%{x}<br>%{z:.1f} hours<extra></extra>") |>
        layout(xaxis = list(title = "Month"), yaxis = list(title = "Study")), "study-month-heatmap")
    })

    output$exceptions <- renderDT({
      x <- make_exceptions(members())
      if (!nrow(x)) return(datatable(data.frame(Note = "No utilization exceptions match these filters."),
        rownames = FALSE, options = list(dom = "t")))
      x$Monthly_Gap <- monthly_target - x$Avg_Month_Hours
      x <- dplyr::arrange(x, dplyr::desc(Hours_to_Rebalance))
      datatable(x[, c("Member", "Email", "Managers", "Hours", "Target_Hours",
        "Avg_Month_Hours", "Utilization_Percent", "Status",
        "Monthly_Gap", "Hours_to_Rebalance"), drop = FALSE],
        rownames = FALSE, options = list(pageLength = 20, scrollX = TRUE))
    })
  })
}

