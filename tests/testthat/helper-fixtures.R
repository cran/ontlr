sample_meta <- function() list(
  table = "exemplo", columns = c("int_idaexemplo", "ano", "uf", "valor"),
  types = list(int_idaexemplo = "integer", ano = "integer", valor = "double precision"),
  filterableColumns = c("ano", "uf")
)

sample_tree <- function() list(list(
  type = "folder", name = "Infraestrutura", children = list(list(
    type = "folder", name = "Rodovi\u00e1rio", children = list(
      list(id = 1L, type = "dataset", name = "Pra\u00e7as de ped\u00e1gio", slug = "pedagio",
           dataset = list(description = "Rodovias federais", visibility = "public")),
      list(id = 2L, type = "dataset", name = "Sem API", slug = NULL),
      list(id = 3L, type = "dataset", name = "Restrito", slug = "privado",
           dataset = list(visibility = "private")),
      list(id = 4L, type = "dataset", name = "Ferrovias", slug = NULL,
           dataset = list(api_link = "https://ontl-apim.infrasa.gov.br/api/public/datasets/trilhos/"))
    )
  ))
))

sample_page <- function(ids, total = 3L) list(
  meta = list(total = total),
  data = lapply(ids, function(id) list(int_idaexemplo = as.integer(id)))
)

page_sequence <- function(pages) {
  i <- 0L
  function(...) {
    i <<- i + 1L
    if (i > length(pages)) stop("Unexpected extra request")
    value <- pages[[i]]
    if (inherits(value, "condition")) stop(value)
    value
  }
}

clear_catalog <- function() {
  cache <- getFromNamespace(".catalog_cache", "ontlr")
  rm(list = ls(cache), envir = cache)
}

api_condition <- function() structure(
  list(message = "Timeout", call = NULL),
  class = c("ontlr_api_error", "ontlr_error", "error", "condition")
)
