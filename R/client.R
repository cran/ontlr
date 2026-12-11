#' Create a lazily loaded ONTL dataset
#'
#' @param identificador Dataset identifier from [catalogo()].
#' @return An `ontlr_dataset` object. Access `$descricao`, `$colunas`,
#'   `$metadados` and `$consultar(...)`. Creating the object makes no request.
#' @details Metadata is loaded once per object. Create another object to refresh
#'   the metadata. Only the description needs the catalog. No spreadsheet is used.
#' @export
#' @examples
#' \dontrun{
#' fonte <- dataset("antt_pracaspedagio")
#' fonte$descricao
#' fonte$colunas
#' fonte$consultar(filtros = list(int_ano = 2023))
#' }
dataset <- function(identificador) {
  identificador <- .validate_slug(identificador)
  structure(list(identificador = identificador,
                  url = paste0(.base_url, "/api/public/datasets/", identificador),
                  .cache = new.env(parent = emptyenv())),
             class = "ontlr_dataset")
}

.dataset_meta <- function(x) {
  cache <- unclass(x)[[".cache"]]
  if (!exists("meta", cache, inherits = FALSE)) {
    cache$meta <- get_metadados(unclass(x)[["identificador"]])
  }
  cache$meta
}

#' @rdname dataset
#' @param x An `ontlr_dataset` object.
#' @param name Property name.
#' @export
`$.ontlr_dataset` <- function(x, name) {
  switch(name,
    metadados = .dataset_meta(x),
    colunas = {
      meta <- .dataset_meta(x)
      tibble::tibble(
        nome = meta$columns,
        tipo = vapply(meta$columns, function(col) {
          value <- meta$types[[col]]
          if (.is_string(value)) value else NA_character_
        }, character(1)),
        filtravel = meta$columns %in% .filterable_columns(meta)
      )
    },
    descricao = {
      frame <- catalogo()
      matches <- which(frame$dataset == unclass(x)[["identificador"]])
      if (length(matches)) frame$descricao[matches[1]] else ""
    },
    consultar = function(...) consultar(x, ...),
    unclass(x)[[name]]
  )
}

#' @rdname dataset
#' @param ... Additional arguments, unused by print.
#' @export
print.ontlr_dataset <- function(x, ...) {
  cat("<ontlr_dataset> ", x$identificador, "\n", sep = "")
  cat("Use $descricao, $colunas, $metadados ou $consultar().\n")
  invisible(x)
}

.validate_filters <- function(filtros, meta) {
  if (is.null(filtros)) filtros <- list()
  if (!is.list(filtros) || (length(filtros) &&
      (is.null(names(filtros)) || anyNA(names(filtros)) ||
       any(!nzchar(names(filtros))) || anyDuplicated(names(filtros))))) {
    stop("filtros deve ser uma lista com nomes \u00fanicos de colunas.", call. = FALSE)
  }
  reserved <- c("page", "per_page", "order_by", "order_dir")
  allowed <- setdiff(.filterable_columns(meta), reserved)
  invalid <- setdiff(names(filtros), allowed)
  if (length(invalid)) {
    stop(paste0("Filtros inv\u00e1lidos: ", paste(invalid, collapse = ", "),
                 ". Consulte fonte$colunas."), call. = FALSE)
  }
  lapply(filtros, function(value) {
    if (length(value) != 1L || is.list(value) || anyNA(value)) {
      stop("Cada filtro deve ter um valor escalar n\u00e3o nulo.", call. = FALSE)
    }
    if (inherits(value, "Date")) value <- format(value, "%Y-%m-%d")
    if (inherits(value, "POSIXt")) {
      value <- format(value, "%Y-%m-%dT%H:%M:%S%z", tz = "UTC")
    }
    if (!(is.character(value) || is.numeric(value) || is.logical(value)) ||
        is.object(value) || (is.numeric(value) && !is.finite(value))) {
      stop("Filtros devem ser strings, n\u00fameros finitos, l\u00f3gicos ou datas.", call. = FALSE)
    }
    value
  })
}

.valid_total <- function(total) {
  is.numeric(total) && length(total) == 1L && !is.na(total) &&
    is.finite(total) && total >= 0 && total == floor(total)
}

#' Download all matching records from an ONTL dataset
#'
#' @param identificador Dataset identifier or an `ontlr_dataset` object.
#' @param filtros Named list of equality filters using real, filterable column
#'   names. Values may be scalar strings, finite numbers, logicals, Date or POSIXt.
#' @param order_by Ordering column. Defaults to the first column starting with
#'   int_ida, or the first column in metadata. Prefer a unique column.
#' @param order_dir Ordering direction: asc or desc.
#' @param per_page Records requested per page, an integer from 1 to 1000.
#' @return A tibble with provenance stored in `attr(result, "ontlr")`: dataset,
#'   URL, filters, UTC query time, ordering and total number of records.
#' @details Downloads every page or raises an error, never returning a partial
#'   result on failure. Detects repeated pages, changing totals and premature
#'   termination. Without a total, reads until an empty page. Empty results keep
#'   the column names. No year filter is assumed; the server may require a filter.
#'
#'   Records are kept in memory and their types are not coerced to metadata types.
#'   The API provides no transactional snapshot; changes during pagination or
#'   ordering ties may affect consistency even when the total is unchanged.
#'
#'   HTTP and connection failures raise ontlr_api_error; malformed responses
#'   raise ontlr_response_error; inconsistent pagination raises
#'   ontlr_incomplete_download_error. All inherit from ontlr_error.
#' @export
#' @examples
#' \dontrun{
#' dados <- consultar("antt_pracaspedagio", filtros = list(int_ano = 2023))
#' attr(dados, "ontlr")
#' }
consultar <- function(identificador, filtros = NULL, order_by = NULL,
                       order_dir = "asc", per_page = 100) {
  if (!is.numeric(per_page) || length(per_page) != 1L || is.na(per_page) ||
      !is.finite(per_page) || per_page != floor(per_page) ||
      per_page < 1 || per_page > 1000) {
    stop("per_page deve ser um inteiro entre 1 e 1000.", call. = FALSE)
  }
  if (!.is_string(order_dir) || !order_dir %in% c("asc", "desc")) {
    stop("order_dir deve ser 'asc' ou 'desc'.", call. = FALSE)
  }
  source <- if (inherits(identificador, "ontlr_dataset")) identificador else dataset(identificador)
  meta <- source$metadados
  filters <- .validate_filters(filtros, meta)
  if (!length(meta$columns)) .ontlr_abort("O dataset n\u00e3o informa colunas para consulta.")
  if (is.null(order_by)) {
    candidates <- meta$columns[startsWith(meta$columns, "int_ida")]
    order_by <- if (length(candidates)) candidates[1] else meta$columns[1]
  }
  if (!.is_string(order_by) || !order_by %in% meta$columns) {
    stop("Coluna de ordena\u00e7\u00e3o inv\u00e1lida.", call. = FALSE)
  }
  records <- list()
  seen <- new.env(hash = TRUE, parent = emptyenv())
  expected <- NULL
  page <- 1L
  repeat {
    params <- c(filters, list(page = page, per_page = per_page,
                              order_by = order_by, order_dir = order_dir))
    response <- .make_request(source$url, params = params)
    if (!is.list(response) || is.null(response$data) || !.is_array(response$data) ||
        any(!vapply(response$data, function(row) {
          is.list(row) && length(row) > 0L && !is.null(names(row)) &&
            all(nzchar(names(row)))
        }, logical(1)))) {
      .ontlr_abort(paste("P\u00e1gina inv\u00e1lida:", page), url = source$url)
    }
    page_meta <- if (is.null(response$meta)) list() else response$meta
    if (!is.list(page_meta)) .ontlr_abort("Metadados de pagina\u00e7\u00e3o inv\u00e1lidos.", url = source$url)
    total <- page_meta$total
    if (!is.null(total)) {
      if (!.valid_total(total)) .ontlr_abort("Total de registros inv\u00e1lido.", url = source$url)
      if (!is.null(expected) && total != expected) {
        .ontlr_abort("O total mudou durante a consulta; execute novamente.",
                     "ontlr_incomplete_download_error", source$url)
      }
      expected <- total
    }
    rows <- response$data
    if (!length(rows)) {
      if (!is.null(expected) && length(records) != expected) {
        .ontlr_abort(paste("Pagina\u00e7\u00e3o encerrada com", length(records), "de", expected, "registros."),
                     "ontlr_incomplete_download_error", source$url)
      }
      break
    }
    fingerprint <- digest::digest(rows, algo = "sha256")
    if (exists(fingerprint, seen, inherits = FALSE)) {
      .ontlr_abort("A API repetiu uma p\u00e1gina; a consulta foi interrompida.",
                   "ontlr_incomplete_download_error", source$url)
    }
    assign(fingerprint, TRUE, seen)
    records <- c(records, rows)
    if (!is.null(expected)) {
      if (length(records) > expected) {
        .ontlr_abort("A API retornou mais registros que o total declarado.",
                     "ontlr_incomplete_download_error", source$url)
      }
      if (length(records) == expected) break
    }
    page <- page + 1L
  }
  result <- if (length(records)) {
    tryCatch(dplyr::bind_rows(records), error = function(e) {
      .ontlr_abort(paste("N\u00e3o foi poss\u00edvel combinar os registros:", conditionMessage(e)),
                   url = source$url)
    })
  } else {
    tibble::as_tibble(stats::setNames(rep(list(logical()), length(meta$columns)), meta$columns))
  }
  if (nrow(result) != length(records)) {
    .ontlr_abort("Quantidade de linhas incompat\u00edvel com os registros recebidos.",
                 "ontlr_incomplete_download_error", source$url)
  }
  attr(result, "ontlr") <- list(
    dataset = source$identificador, url = source$url, filtros = filters,
    consultado_em = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    order_by = order_by, order_dir = order_dir, total = nrow(result)
  )
  result
}
