first_present <- function(...) {
  values <- list(...)
  for (x in values) {
    if (!is.null(x) && length(x) && !is.na(x[[1]]) && nzchar(as.character(x[[1]])))
      return(x[[1]])
  }
  ""
}

get_user_context <- function(session) {
  supplied <- session$userData$identity
  if (is.null(supplied)) supplied <- list()
  require_auth <- identical(tolower(Sys.getenv("APP_REQUIRE_AUTH", "false")), "true")
  session_user <- tryCatch(session$user, error = function(e) NULL)
  session_groups <- tryCatch(session$groups, error = function(e) character())
  user_email <- if (!is.null(session_user) && grepl("@", as.character(session_user)))
    as.character(session_user) else ""
  email <- first_present(supplied$email, session$userData$email,
                         Sys.getenv("APP_USER_EMAIL", ""), user_email)
  role_default <- if (require_auth && !nzchar(email)) "Employee" else "Admin"
  role_from_groups <- if (Sys.getenv("APP_ADMIN_GROUP", "") %in% session_groups) "Admin" else
    if (Sys.getenv("APP_MANAGER_GROUP", "") %in% session_groups) "Manager" else
      if (Sys.getenv("APP_EMPLOYEE_GROUP", "") %in% session_groups) "Employee" else ""
  role <- first_present(supplied$role, role_from_groups,
                         Sys.getenv("APP_ROLE", role_default))
  manager <- first_present(supplied$manager, session$userData$manager,
                           Sys.getenv("APP_MANAGER", ""))
  name <- first_present(supplied$name, session$userData$name, session_user, email)
  list(email = tolower(trimws(as.character(email))),
       role = tools::toTitleCase(tolower(as.character(role))),
       manager = trimws(as.character(manager)),
       name = trimws(as.character(name)))
}

scope_data_for_user <- function(data, identity) {
  role <- identity$role
  if (identical(role, "Admin")) return(data)
  email <- tolower(identity$email)
  if (identical(role, "Manager")) {
    by_name <- nzchar(identity$manager) & data$Manager == identity$manager
    by_email <- nzchar(email) & tolower(data$Manager_Email) == email
    return(data[(!is.na(by_name) & by_name) | (!is.na(by_email) & by_email), , drop = FALSE])
  }
  by_email <- nzchar(email) & tolower(data$Email) == email
  by_name <- nzchar(identity$name) & data$Member == identity$name
  data[(!is.na(by_email) & by_email) | (!is.na(by_name) & by_name), , drop = FALSE]
}

