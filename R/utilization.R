DEFAULT_MONTHLY_TARGET <- 160

status_from_utilization <- function(utilization, under_limit = 90, full_limit = 110) {
  if (full_limit <= under_limit) stop("The full utilization limit must exceed the under-utilization limit.")
  ifelse(is.na(utilization), "No assigned hours",
    ifelse(utilization < under_limit, "Under-utilized",
      ifelse(utilization <= full_limit, "Fully utilized", "Over-utilized")))
}

summarize_members <- function(data, monthly_target = DEFAULT_MONTHLY_TARGET,
                              under_limit = 90, full_limit = 110) {
  if (!nrow(data)) {
    return(data.frame(Member=character(), Email=character(), Managers=character(),
      Hours=numeric(), Target_Hours=numeric(), Avg_Month_Hours=numeric(),
      Utilization_Percent=numeric(), Studies=integer(), Status=character()))
  }
  periods <- length(unique(as.character(data$Month)))
  if (!periods) periods <- 1L
  summary <- data |>
    dplyr::group_by(Member, Email) |>
    dplyr::summarise(
      Managers = paste(sort(unique(Manager[nzchar(Manager)])), collapse = ", "),
      Hours = sum(Hours, na.rm = TRUE),
      Studies = dplyr::n_distinct(Study),
      .groups = "drop"
    )
  summary$Target_Hours <- monthly_target * periods
  summary$Avg_Month_Hours <- summary$Hours / periods
  summary$Utilization_Percent <- 100 * summary$Hours / summary$Target_Hours
  summary$Status <- status_from_utilization(summary$Utilization_Percent,
    under_limit, full_limit)
  summary$Hours_to_Rebalance <- abs(monthly_target - summary$Avg_Month_Hours)
  summary
}

summarize_manager_members <- function(data, monthly_target = DEFAULT_MONTHLY_TARGET,
                                      under_limit = 90, full_limit = 110) {
  if (!nrow(data)) return(data.frame())
  periods <- max(1L, length(unique(as.character(data$Month))))
  x <- data |>
    dplyr::group_by(Manager, Member, Email) |>
    dplyr::summarise(Hours = sum(Hours, na.rm = TRUE),
      Studies = dplyr::n_distinct(Study), .groups = "drop")
  x$Target_Hours <- monthly_target * periods
  x$Utilization_Percent <- 100 * x$Hours / x$Target_Hours
  x$Status <- status_from_utilization(x$Utilization_Percent, under_limit, full_limit)
  x
}

apply_global_filters <- function(data, filters) {
  x <- data
  if (length(filters$month)) x <- dplyr::filter(x, as.character(Month) %in% filters$month)
  if (length(filters$manager)) x <- dplyr::filter(x, Manager %in% filters$manager)
  if (length(filters$study)) x <- dplyr::filter(x, Study %in% filters$study)
  if (length(filters$member)) x <- dplyr::filter(x, Member %in% filters$member)
  x
}

filter_status <- function(summary, statuses) {
  if (!length(statuses)) return(summary)
  dplyr::filter(summary, Status %in% statuses)
}

add_member_status <- function(data, summary) {
  if (!nrow(data) || !nrow(summary)) {
    out <- data[0, , drop = FALSE]
    out$Status <- character()
    out$Utilization_Percent <- numeric()
    out$Avg_Month_Hours <- numeric()
    out$Target_Hours <- numeric()
    return(out)
  }
  status <- dplyr::select(summary, Member, Email, Status, Utilization_Percent,
                          Avg_Month_Hours, Target_Hours)
  dplyr::inner_join(data, status, by = c("Member", "Email"))
}

make_monthly_summary <- function(data) {
  if (!nrow(data)) return(data.frame(Month=character(), Hours=numeric(),
    Change=numeric(), Change_Percent=numeric(), Peak=logical()))
  m <- data |>
    dplyr::group_by(Month) |>
    dplyr::summarise(Hours = sum(Hours, na.rm = TRUE), .groups = "drop") |>
    dplyr::arrange(Month)
  m$Change <- c(NA_real_, diff(m$Hours))
  previous <- c(NA_real_, head(m$Hours, -1))
  m$Change_Percent <- ifelse(is.na(previous) | previous == 0, NA_real_,
                             100 * m$Change / previous)
  m$Peak <- m$Hours == max(m$Hours, na.rm = TRUE)
  m
}

make_exceptions <- function(summary) {
  if (!nrow(summary)) return(summary)
  x <- dplyr::filter(summary, Status %in% c("Under-utilized", "Over-utilized"))
  x <- dplyr::arrange(x, dplyr::desc(Hours_to_Rebalance))
  x
}

