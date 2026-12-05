supabase_auth_config <- function() {
  supabase_url <- sub(
    "/+$",
    "",
    trimws(Sys.getenv("SUPABASE_URL", unset = ""))
  )
  publishable_key <- trimws(
    Sys.getenv("SUPABASE_PUBLISHABLE_KEY", unset = "")
  )

  problem <- NULL
  if (!nzchar(supabase_url)) {
    problem <- "SUPABASE_URL is not set"
  } else if (!nzchar(publishable_key)) {
    problem <- "SUPABASE_PUBLISHABLE_KEY is not set"
  } else {
    is_https <- grepl("^https://", supabase_url, ignore.case = TRUE)
    is_loopback_http <- grepl(
      "^http://(localhost|127\\.0\\.0\\.1)(:[0-9]+)?$",
      supabase_url,
      ignore.case = TRUE
    )
    if (!is_https && !is_loopback_http) {
      problem <- paste(
        "SUPABASE_URL must use https:// (or http://localhost",
        "for local development)"
      )
    } else if (!requireNamespace("curl", quietly = TRUE)) {
      problem <- "the R package 'curl' is not installed"
    }
  }

  list(
    url = supabase_url,
    key = publishable_key,
    problem = problem
  )
}

supabase_auth_config_problem <- function() {
  supabase_auth_config()$problem
}

validate_supabase_access_token <- function(token) {
  config <- supabase_auth_config()
  if (!is.null(config$problem)) return(NA)

  handle <- curl::new_handle()
  curl::handle_setheaders(
    handle,
    Authorization = paste("Bearer", token),
    apikey = config$key
  )
  curl::handle_setopt(
    handle,
    connecttimeout_ms = 3000,
    timeout_ms = 5000,
    followlocation = FALSE
  )
  response <- tryCatch(
    curl::curl_fetch_memory(
      paste0(config$url, "/auth/v1/user"),
      handle = handle
    ),
    error = function(e) NULL
  )
  if (is.null(response)) return(NA)
  if (response$status_code %in% c(401L, 403L)) return(FALSE)
  if (response$status_code != 200L) return(NA)

  user <- tryCatch(
    jsonlite::fromJSON(rawToChar(response$content), simplifyVector = FALSE),
    error = function(e) NULL
  )
  is.list(user) && is.character(user$id) &&
    length(user$id) == 1L && nzchar(user$id)
}

is_local_reference_auth_bypass_request <- function(request) {
  if (!identical(
    Sys.getenv("GENLYZER_LOCAL_REFERENCE_AUTH_BYPASS", unset = ""),
    "1"
  )) {
    return(FALSE)
  }

  host <- request$get_header("Host")
  is.character(host) && length(host) == 1L &&
    grepl(
      "^(localhost|127\\.0\\.0\\.1|\\[::1\\])(:[0-9]{1,5})?$",
      tolower(trimws(host))
    )
}

require_supabase_auth <- function(request) {
  if (is_local_reference_auth_bypass_request(request)) {
    return(invisible(TRUE))
  }

  headers <- request$headers
  header_names <- tolower(names(headers))
  header_index <- match("authorization", header_names)
  authorization <- if (is.na(header_index)) NULL else headers[[header_index]]

  bearer_match <- if (is.character(authorization) &&
                       length(authorization) == 1L) {
    regmatches(
      authorization,
      regexec(
        "^Bearer[[:space:]]+([^[:space:]]+)$",
        authorization,
        ignore.case = TRUE
      )
    )[[1]]
  } else {
    character()
  }
  if (length(bearer_match) != 2L) {
    raise(error_forbidden(
      "Sign-in required",
      "A valid sign-in is required to process the request."
    ))
  }

  validation <- tryCatch(
    validate_supabase_access_token(bearer_match[[2]]),
    error = function(e) NA
  )
  if (is.na(validation)) {
    reason <- supabase_auth_config_problem()
    if (is.null(reason)) {
      reason <- paste(
        "Supabase auth request failed or returned an unexpected response"
      )
    }
    message(sprintf("Unable to verify Supabase access token: %s", reason))
    raise(error_service_unavailable(
      "Authentication service unavailable",
      "The API could not verify the sign-in token at the time."
    ))
  }
  if (!isTRUE(validation)) {
    raise(error_forbidden(
      "Sign-in required",
      "A valid sign-in is required to process the request."
    ))
  }
  invisible(TRUE)
}
