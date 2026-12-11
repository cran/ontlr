#' Get structural metadata from the ONTL API
#'
#' @param dataset Dataset identifier. Defaults to toll plazas.
#' @return A list with columns, types, allowed filters and other API metadata.
#' @details Failures raise an `ontlr_error`; no empty fallback is returned.
#' @export
#' @examples
#' \dontrun{
#' meta <- get_metadados("antt_pracaspedagio")
#' names(meta)
#' }
get_metadados <- function(dataset = "antt_pracaspedagio") {
  url <- paste0(.base_url, "/api/public/datasets/", .validate_slug(dataset), "/meta")
  meta <- .make_request(url)
  if (!is.list(meta) || is.null(meta$columns)) {
    .ontlr_abort("Metadados inv\u00e1lidos: lista de colunas ausente.", url = url)
  }
  meta$columns <- .character_array(meta$columns, "columns", url)
  if (anyDuplicated(meta$columns) || any(!nzchar(meta$columns))) {
    .ontlr_abort("Metadados inv\u00e1lidos: nomes de colunas duplicados ou vazios.", url = url)
  }
  for (key in c("filterable_columns", "filterableColumns")) {
    if (key %in% names(meta)) {
      meta[[key]] <- .character_array(meta[[key]], key, url)
    }
  }
  if (!is.null(meta$types) && !is.list(meta$types)) {
    .ontlr_abort("Metadados inv\u00e1lidos: tipos de colunas inv\u00e1lidos.", url = url)
  }
  meta
}

.filterable_columns <- function(meta) {
  if ("filterable_columns" %in% names(meta)) {
    meta$filterable_columns
  } else if ("filterableColumns" %in% names(meta)) {
    meta$filterableColumns
  } else character()
}

#' List filterable columns for a dataset
#'
#' @param dataset Dataset identifier.
#' @return A tibble with `dataset` and `column_name` columns.
#' @export
#' @examples
#' \dontrun{
#' get_metadados_filterable_columns("antt_pracaspedagio")
#' }
get_metadados_filterable_columns <- function(dataset = "antt_pracaspedagio") {
  meta <- get_metadados(dataset)
  cols <- .filterable_columns(meta)
  table <- if (.is_string(meta$table)) meta$table else dataset
  tibble::tibble(dataset = rep(table, length(cols)), column_name = cols)
}
