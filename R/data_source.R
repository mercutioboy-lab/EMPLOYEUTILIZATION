# Replace resource_data_source() to connect CSV, SharePoint, REST, a database,
# or Azure Storage. Every adapter returns a data.frame with the source columns.
resource_data_source <- function(path) {
  ext <- tolower(tools::file_ext(path))
  if (ext %in% c("xlsx", "xls")) {
    return(as.data.frame(readxl::read_excel(path, .name_repair = "minimal"),
                         check.names = FALSE))
  }
  if (ext == "csv") {
    return(utils::read.csv(path, check.names = FALSE, stringsAsFactors = FALSE,
                           na.strings = c("", "NA")))
  }
  stop("Unsupported file type. Please provide an .xlsx, .xls, or .csv file.")
}

load_resource_data <- function(path, reader = resource_data_source) {
  raw <- reader(path)
  normalize_resource_data(raw)
}

empty_resource_data <- function() {
  data.frame(Member=character(), Email=character(), Manager=character(),
    Manager_Email=character(), Study=character(), SLP=character(), Name=character(),
    Month=factor(character()), Hours=numeric(), stringsAsFactors=FALSE)
}

normalize_column_names <- function(x) {
  x <- tolower(trimws(x))
  x <- gsub("[^a-z0-9]+", "_", x)
  gsub("(^_+|_+$)", "", x)
}

find_source_column <- function(data, candidates) {
  hit <- candidates[candidates %in% names(data)]
  if (length(hit)) hit[[1]] else NULL
}

month_column_names <- function(nms) {
  month_words <- c("jan", "january", "feb", "february", "mar", "march",
                   "apr", "april", "may", "jun", "june", "jul", "july",
                   "aug", "august", "sep", "sept", "september", "oct",
                   "october", "nov", "november", "dec", "december")
  nms[grepl(paste0("^(", paste(month_words, collapse = "|"),
                   ")(_[0-9]{2,4})?$"), nms)]
}

normalize_resource_data <- function(raw, email_role = Sys.getenv("EMAIL_COLUMN_ROLE", "auto")) {
  raw <- as.data.frame(raw, check.names = FALSE, stringsAsFactors = FALSE)
  original_names <- names(raw)
  names(raw) <- make.unique(normalize_column_names(original_names), sep = "_")

  member_col <- find_source_column(raw, c("team_member", "member", "employee",
                                          "employee_name", "team_member_name"))
  email_col <- find_source_column(raw, c("email", "email_address", "member_email",
                                         "employee_email", "work_email"))
  manager_col <- find_source_column(raw, c("manager", "manager_name"))
  manager_email_col <- find_source_column(raw, c("manager_email", "manager_email_address"))
  study_col <- find_source_column(raw, c("study_number", "study", "study_id",
                                         "study_name", "protocol", "project"))
  slp_col <- find_source_column(raw, c("slp", "study_lead", "study_lead_person",
                                       "slp_name", "supervisor"))
  name_col <- find_source_column(raw, c("name", "full_name"))
  months <- month_column_names(names(raw))

  required <- list(Member = member_col, Email = email_col, Manager = manager_col,
                   Study = study_col)
  missing_required <- names(required)[vapply(required, is.null, logical(1))]
  if (!length(months)) missing_required <- c(missing_required, "month columns (e.g. Nov, Dec, Jan)")
  if (length(missing_required)) {
    stop("Missing required columns: ", paste(missing_required, collapse = ", "),
         ". Expected Team Member, Email, Manager, Study Number, and monthly hour columns.")
  }

  issues <- data.frame(Severity = character(), Issue = character(),
                       Rows = character(), Details = character(),
                       stringsAsFactors = FALSE)
  add_issue <- function(severity, issue, rows, details) {
    issues <<- rbind(issues, data.frame(Severity = severity, Issue = issue,
      Rows = rows, Details = details, stringsAsFactors = FALSE))
  }

  row_ids <- seq_len(nrow(raw)) + 1L
  missing_email <- is.na(raw[[email_col]]) | !nzchar(trimws(as.character(raw[[email_col]])))
  if (any(missing_email)) {
    add_issue("Warning", "Missing email", paste(row_ids[missing_email], collapse = ", "),
              paste(sum(missing_email), "row(s) have no email address."))
  }

  for (month in months) {
    values <- trimws(as.character(raw[[month]]))
    blank <- is.na(values) | !nzchar(values)
    parsed <- suppressWarnings(as.numeric(values))
    invalid <- !blank & (is.na(parsed) | !is.finite(parsed))
    if (any(invalid)) {
      add_issue("Warning", "Non-numeric hours",
        paste(row_ids[invalid], collapse = ", "),
        paste(sum(invalid), "non-numeric value(s) in", month, "were set to 0."))
    }
    parsed[blank | invalid | is.na(parsed)] <- 0
    raw[[month]] <- parsed
  }

  # Exact duplicate spreadsheet rows are counted once to avoid double counting.
  duplicate_exact <- duplicated(raw)
  if (any(duplicate_exact)) {
    add_issue("Warning", "Exact duplicate rows",
      paste(row_ids[duplicate_exact], collapse = ", "),
      paste(sum(duplicate_exact), "exact duplicate row(s) were removed."))
    raw <- raw[!duplicate_exact, , drop = FALSE]
    row_ids <- row_ids[!duplicate_exact]
  }

  key <- paste(raw[[member_col]], raw[[manager_col]], raw[[study_col]], sep = "\r")
  duplicate_assignment <- duplicated(key) | duplicated(key, fromLast = TRUE)
  if (any(duplicate_assignment)) {
    add_issue("Warning", "Repeated member-manager-study assignment",
      paste(row_ids[duplicate_assignment], collapse = ", "),
      paste(sum(duplicate_assignment),
            "rows share a member, manager, and study; monthly hours are summed."))
  }

  # Repeated addresses across different people are treated as manager/group
  # addresses so an alert is not accidentally sent to a shared mailbox as if
  # it were an individual's personal address. The behavior can be overridden.
  email_values <- tolower(trimws(as.character(raw[[email_col]])))
  manager_email_rows <- rep(identical(tolower(email_role), "manager"), nrow(raw))
  if (identical(tolower(email_role), "auto") && is.null(manager_email_col)) {
    pairs <- unique(data.frame(Email=email_values,
      Member=trimws(as.character(raw[[member_col]])), stringsAsFactors=FALSE))
    pairs <- pairs[!is.na(pairs$Email) & nzchar(pairs$Email),,drop=FALSE]
    if (nrow(pairs)) {
      members_per_email <- tapply(pairs$Member, pairs$Email,
        function(x) length(unique(x)))
      repeated_addresses <- names(members_per_email[members_per_email > 1])
      manager_email_rows <- !is.na(email_values) & email_values %in% repeated_addresses
    }
  }
  if (any(manager_email_rows)) {
    add_issue("Info", "Email treated as manager email",
      paste(row_ids[manager_email_rows], collapse = ", "),
      "Email values repeat across different team members. Those values are kept as Manager Email.")
    add_issue("Warning", "Member email unavailable",
      paste(row_ids[manager_email_rows], collapse = ", "),
      "The source has no separate member email for these rows; individual alerts require a personal email address.")
  }

  get_text <- function(column, fallback = "") {
    if (is.null(column)) return(rep(fallback, nrow(raw)))
    value <- trimws(as.character(raw[[column]]))
    value[is.na(value)] <- fallback
    value[!nzchar(value)] <- fallback
    value
  }
  wide <- data.frame(
    Member = get_text(member_col, "Unknown member"),
    Email = ifelse(manager_email_rows, "", tolower(get_text(email_col, ""))),
    Manager = get_text(manager_col, "Unassigned"),
    Manager_Email = if (!is.null(manager_email_col)) tolower(get_text(manager_email_col, "")) else
      ifelse(manager_email_rows, email_values, ""),
    Study = get_text(study_col, "Unspecified study"),
    SLP = get_text(slp_col, "Not specified"),
    Name = get_text(name_col, ""),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  for (month in months) wide[[month]] <- raw[[month]]
  long <- tidyr::pivot_longer(wide, cols = dplyr::all_of(months),
    names_to = "Month", values_to = "Hours")
  long$Month <- factor(long$Month, levels = months, ordered = TRUE)
  long <- dplyr::summarise(
    dplyr::group_by(long, Member, Email, Manager, Manager_Email, Study, SLP, Name, Month),
    Hours = sum(Hours, na.rm = TRUE), .groups = "drop"
  )
  list(data = long, issues = issues, month_levels = months)
}

