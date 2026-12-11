#' Fetch an ONTL dataset by year (legacy interface)
#'
#' @param year Year value for filtering. Defaults to 2000.
#' @param dataset Dataset identifier.
#' @param column_order_by Ordering column.
#' @param column_filter_year Year column; varies between datasets.
#' @return A tibble with all matching records and provenance in `attr(x, "ontlr")`.
#' @details Keeps the original signature and descending ordering. Errors now
#'   raise conditions instead of returning empty or partial data. Prefer
#'   [consultar()] for general filters and datasets without a year column.
#' @export
#' @examples
#' \dontrun{
#' get_dataset(year = 2023)
#' }
get_dataset <- function(year = 2000, dataset = "antt_pracaspedagio",
                        column_order_by = "int_idapracaspedagio",
                        column_filter_year = "int_ano") {
  if (!.is_string(column_filter_year) || !nzchar(column_filter_year)) {
    stop("column_filter_year deve ser o nome de uma coluna.", call. = FALSE)
  }
  consultar(dataset, filtros = stats::setNames(list(year), column_filter_year),
             order_by = column_order_by, order_dir = "desc")
}
