.catalog_cache <- new.env(parent = emptyenv())

.clock <- function() unname(proc.time()[["elapsed"]])

.normalize <- function(x) {
  # Explicit Portuguese transliteration also works on Windows locales.
  from <- intToUtf8(utf8ToInt("\u00e1\u00e0\u00e2\u00e3\u00e4\u00e9\u00e8\u00ea\u00eb\u00ed\u00ec\u00ee\u00ef\u00f3\u00f2\u00f4\u00f5\u00f6\u00fa\u00f9\u00fb\u00fc\u00e7\u00c1\u00c0\u00c2\u00c3\u00c4\u00c9\u00c8\u00ca\u00cb\u00cd\u00cc\u00ce\u00cf\u00d3\u00d2\u00d4\u00d5\u00d6\u00da\u00d9\u00db\u00dc\u00c7"), multiple = TRUE)
  to <- strsplit("aaaaaeeeeiiiiooooouuuucAAAAAEEEEIIIIOOOOOUUUUC", "", fixed = TRUE)[[1]]
  for (i in seq_along(from)) x <- gsub(from[i], to[i], x, fixed = TRUE, useBytes = TRUE)
  tolower(x)
}

.empty_catalog <- function() {
  tibble::tibble(id = integer(), dataset = character(), nome = character(),
                 descricao = character(), tema = character(), caminho = character(),
                 url = character(), consultavel = logical())
}

.flatten_catalog <- function(tree) {
  if (!.is_array(tree)) .ontlr_abort("Cat\u00e1logo inv\u00e1lido: a \u00e1rvore deve ser uma lista.")
  records <- list()
  walk <- function(nodes, path = character()) {
    for (node in nodes) {
      if (!is.list(node) || !.is_string(node$name)) {
        .ontlr_abort("Cat\u00e1logo inv\u00e1lido: n\u00f3 sem nome v\u00e1lido.")
      }
      if (identical(node$type, "dataset")) {
        detail <- if (is.null(node$dataset)) list() else node$dataset
        if (!is.list(detail)) .ontlr_abort("Cat\u00e1logo inv\u00e1lido: descri\u00e7\u00e3o inv\u00e1lida.")
        if (!is.null(detail$visibility) && !identical(detail$visibility, "public")) next
        slug <- if (.is_string(node$slug) && nzchar(node$slug)) {
          node$slug
        } else if (.is_string(detail$api_link)) detail$api_link else ""
        slug <- sub(".*/", "", sub("/+$", "", slug))
        valid <- nzchar(slug) && grepl("^[A-Za-z0-9_-]+$", slug)
        records[[length(records) + 1L]] <<- tibble::tibble(
          id = if (is.null(node$id)) NA_integer_ else node$id,
          dataset = if (valid) slug else NA_character_, nome = node$name,
          descricao = if (.is_string(detail$description)) detail$description else "",
          tema = if (length(path)) path[1] else "",
          caminho = paste(c(path, node$name), collapse = " > "),
          url = if (valid) paste0(.base_url, "/api/public/datasets/", slug) else NA_character_,
          consultavel = valid
        )
      }
      children <- if (is.null(node$children)) list() else node$children
      if (!.is_array(children)) .ontlr_abort("Cat\u00e1logo inv\u00e1lido: filhos inv\u00e1lidos.")
      walk(children, c(path, node$name))
    }
  }
  walk(tree)
  if (length(records)) dplyr::bind_rows(records) else .empty_catalog()
}

#' List the online ONTL catalog
#'
#' @param atualizar Force a new request instead of using the in-memory cache.
#' @return A tibble with id, dataset, nome, descricao, tema, caminho, url and
#'   consultavel. Entries without an API identifier are retained with NA.
#' @details The portal tree is cached in memory for up to one hour. No local
#'   spreadsheet is read. consultavel indicates an identifier, not endpoint health.
#'   When the cache expires, a network failure raises an error without a fallback.
#' @export
#' @examples
#' \dontrun{
#' catalogo()
#' catalogo(atualizar = TRUE)
#' }
catalogo <- function(atualizar = FALSE) {
  if (!is.logical(atualizar) || length(atualizar) != 1L || is.na(atualizar)) {
    stop("atualizar deve ser TRUE ou FALSE.", call. = FALSE)
  }
  now <- .clock()
  if (!atualizar && exists("data", .catalog_cache, inherits = FALSE) &&
      now - .catalog_cache$fetched_at < 3600) return(.catalog_cache$data)
  result <- .flatten_catalog(.make_request(paste0(.base_url, "/api/gerencial/tree")))
  .catalog_cache$data <- result
  .catalog_cache$fetched_at <- now
  result
}

#' Search the ONTL catalog by text and theme
#'
#' @param texto Search words, matched against names, descriptions, identifiers
#'   and category paths. All words must match. Ignores case and Portuguese accents.
#' @param tema Optional partial match on the root theme.
#' @param atualizar Force catalog refresh.
#' @return A catalog tibble with matching entries.
#' @export
#' @examples
#' \dontrun{
#' buscar("pedagio")
#' buscar("rodovias", tema = "infraestruturas")
#' }
buscar <- function(texto = "", tema = NULL, atualizar = FALSE) {
  if (!.is_string(texto) || (!is.null(tema) && !.is_string(tema))) {
    stop("texto e tema devem ser strings.", call. = FALSE)
  }
  frame <- catalogo(atualizar)
  if (!nrow(frame)) return(frame)
  fields <- frame[c("nome", "descricao", "dataset", "caminho")]
  fields[] <- lapply(fields, function(x) { x[is.na(x)] <- ""; x })
  haystack <- .normalize(do.call(paste, c(fields, sep = " ")))
  terms <- strsplit(trimws(.normalize(texto)), "[[:space:]]+")[[1]]
  terms <- terms[nzchar(terms)]
  keep <- rep(TRUE, nrow(frame))
  for (term in terms) keep <- keep & grepl(term, haystack, fixed = TRUE)
  if (!is.null(tema)) keep <- keep & grepl(.normalize(tema), .normalize(frame$tema), fixed = TRUE)
  frame[keep, , drop = FALSE]
}
