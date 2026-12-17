mod_reports_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::fluidRow(
      shinydashboard::box(width = 8, title = "Excel report",
        status = "primary", solidHeader = TRUE,
        shiny::p("Exports the current global-filter selection into three worksheets: Summary, Detail, and Exceptions."),
        shiny::downloadButton(ns("download_excel"), "Download Excel workbook",
          class = "btn-primary")
      ),
      shinydashboard::box(width = 4, title = "Chart images",
        status = "info", solidHeader = TRUE,
        shiny::p("Use the camera icon in any chart toolbar to save that interactive chart as a PNG image.")
      )
    )
  )
}

mod_reports_server <- function(id, data, members) {
  shiny::moduleServer(id, function(input, output, session) {
    output$download_excel <- shiny::downloadHandler(
      filename = function() paste0("resource_utilization_", Sys.Date(), ".xlsx"),
      content = function(file) {
        summary <- members()
        exceptions <- make_exceptions(summary)
        if (nrow(exceptions)) {
          exceptions$Monthly_Gap <- DEFAULT_MONTHLY_TARGET - exceptions$Avg_Month_Hours
        }
        workbook <- openxlsx::createWorkbook()
        openxlsx::addWorksheet(workbook, "Summary")
        openxlsx::addWorksheet(workbook, "Detail")
        openxlsx::addWorksheet(workbook, "Exceptions")
        sheets <- list(Summary = summary, Detail = data(), Exceptions = exceptions)
        for (sheet in names(sheets)) {
          if (nrow(sheets[[sheet]])) {
            openxlsx::writeDataTable(workbook, sheet, sheets[[sheet]])
          } else {
            openxlsx::writeData(workbook, sheet, sheets[[sheet]], colNames = TRUE)
          }
        }
        header_style <- openxlsx::createStyle(
          fgFill = "#DCE8F2", textDecoration = "bold", border = "Bottom")
        for (sheet in c("Summary", "Detail", "Exceptions")) {
          openxlsx::addStyle(workbook, sheet, header_style,
            rows = 1, cols = seq_len(max(1, ncol(sheets[[sheet]]))),
            gridExpand = TRUE, stack = TRUE)
          openxlsx::freezePane(workbook, sheet, firstRow = TRUE)
          openxlsx::setColWidths(workbook, sheet,
            cols = seq_len(max(1, ncol(sheets[[sheet]]))), widths = "auto")
        }
        openxlsx::saveWorkbook(workbook, file, overwrite = TRUE)
      }
    )
  })
}

