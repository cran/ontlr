.base_url <- "https://ontl-apim.infrasa.gov.br"

.ontlr_abort <- function(message, class = "ontlr_response_error", url = NULL,
                         status_code = NULL) {
  stop(structure(list(message = message, call = NULL, url = url,
                      status_code = status_code),
                 class = c(class, "ontlr_error", "error", "condition")))
}

.is_string <- function(x) {
  is.character(x) && length(x) == 1L && !is.na(x)
}

.validate_slug <- function(x) {
  if (!.is_string(x) || !grepl("^[A-Za-z0-9_-]+$", x)) {
    stop("Informe um identificador de dataset v\u00e1lido do cat\u00e1logo.", call. = FALSE)
  }
  x
}

.is_array <- function(x) {
  is.list(x) && (length(x) == 0L || is.null(names(x)))
}

.http_retry <- function(...) httr::RETRY(...)

.character_array <- function(x, label, url = NULL) {
  if (!(is.character(x) || .is_array(x)) ||
      any(!vapply(as.list(x), .is_string, logical(1)))) {
    .ontlr_abort(paste("Lista inv\u00e1lida:", label), url = url)
  }
  unname(as.character(unlist(x, use.names = FALSE)))
}

#' Execute a request to the ONTL API
#'
#' @param url Request URL.
#' @param params Named query parameters.
#' @param timeout Timeout in seconds per attempt.
#' @return Parsed JSON, with arrays preserved as lists.
#' @keywords internal
.make_request <- function(url, params = NULL, timeout = 60) {
  response <- tryCatch(
    .http_retry(
      "GET", url, query = params, httr::timeout(timeout),
      httr::user_agent(paste0("ontlr/", utils::packageVersion("ontlr"))),
      httr::accept_json(), times = 4, pause_base = 0.5, pause_cap = 4,
      pause_min = 0.5, quiet = TRUE,
      terminate_on = setdiff(400:599, c(429, 500, 502, 503, 504))
    ),
    error = function(e) .ontlr_abort(
      paste("Falha de conex\u00e3o com o ONTL:", conditionMessage(e)),
      "ontlr_api_error", url = url)
  )
  text <- httr::content(response, "text", encoding = "UTF-8")
  parsed <- tryCatch(jsonlite::fromJSON(text, simplifyVector = FALSE),
                     error = function(e) NULL)
  if (httr::http_error(response)) {
    detail <- if (is.list(parsed)) {
      if (.is_string(parsed$message)) parsed$message else parsed$error
    } else NULL
    suffix <- if (.is_string(detail)) paste0(": ", substr(detail, 1, 300)) else "."
    .ontlr_abort(paste0("ONTL retornou HTTP ", httr::status_code(response), suffix),
                 "ontlr_api_error", url, httr::status_code(response))
  }
  if (is.null(parsed)) {
    .ontlr_abort("O ONTL retornou JSON ausente ou inv\u00e1lido.", url = url)
  }
  parsed
}
