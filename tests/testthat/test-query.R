test_that("all pages are downloaded with query provenance", {
  calls <- list()
  pages <- page_sequence(list(sample_page(1:2), sample_page(3)))
  local_mocked_bindings(get_metadados = function(...) sample_meta(),
    .make_request = function(url, params) {
      calls[[length(calls) + 1L]] <<- params
      pages()
    })
  result <- consultar("exemplo", filtros = list(ano = 2023, uf = "SP"), per_page = 2)
  expect_equal(result$int_idaexemplo, 1:3)
  expect_equal(length(calls), 2L)
  expect_equal(calls[[2]]$page, 2L)
  expect_equal(calls[[2]]$order_by, "int_idaexemplo")
  info <- attr(result, "ontlr")
  expect_equal(info$filtros, list(ano = 2023, uf = "SP"))
  expect_equal(info$total, 3L)
  expect_match(info$consultado_em, "Z$")
})

test_that("failure on a later page never returns partial data", {
  local_mocked_bindings(get_metadados = function(...) sample_meta(),
    .make_request = page_sequence(list(sample_page(1), api_condition())))
  expect_error(consultar("exemplo"), class = "ontlr_api_error")
})

test_that("incomplete, repeated and changing pages raise typed errors", {
  local_mocked_bindings(get_metadados = function(...) sample_meta())
  cases <- list(list(sample_page(1), sample_page(integer())),
                 list(sample_page(1), sample_page(1)),
                 list(sample_page(1), sample_page(2, 4L)),
                 list(sample_page(1:2, 1L)))
  for (pages in cases) {
    local_mocked_bindings(.make_request = page_sequence(pages))
    expect_error(consultar("exemplo"), class = "ontlr_incomplete_download_error")
  }
})

test_that("pagination without total continues to the empty page", {
  calls <- 0L
  pages <- page_sequence(list(list(data = list(list(id = 1))),
                              list(data = list(list(id = 2))), list(data = list())))
  local_mocked_bindings(get_metadados = function(...) sample_meta(),
    .make_request = function(url, params) {
      expect_false("ano" %in% names(params))
      calls <<- calls + 1L
      pages()
    })
  expect_equal(nrow(consultar("exemplo")), 2L)
  expect_equal(calls, 3L)
})

test_that("empty results preserve column names", {
  local_mocked_bindings(get_metadados = function(...) sample_meta(),
    .make_request = function(...) sample_page(integer(), 0L))
  result <- consultar("exemplo")
  expect_equal(nrow(result), 0L)
  expect_equal(names(result), sample_meta()$columns)
})

test_that("filters and options are checked before requesting records", {
  local_mocked_bindings(get_metadados = function(...) sample_meta(),
    .make_request = function(...) stop("Unexpected data request"))
  cases <- list(
    list(filtros = list(int_ano = 2023)), list(filtros = 2023),
    list(filtros = list(2023)), list(filtros = list(ano = NA)),
    list(filtros = list(ano = NULL)), list(filtros = list(ano = c(2022, 2023))),
    list(filtros = list(ano = Inf)), list(filtros = list(page = 1)),
    list(filtros = list(ano = 1, ano = 2)), list(order_by = "missing"),
    list(order_dir = "invalid"), list(per_page = TRUE), list(per_page = 0),
    list(per_page = 1001), list(per_page = 1.5)
  )
  for (options in cases) {
    expect_error(do.call(consultar, c(list(identificador = "exemplo"), options)),
                  "Coluna|filtro|Filtros|order_dir|per_page")
  }
})

test_that("malformed pages cannot be treated as empty results", {
  local_mocked_bindings(get_metadados = function(...) sample_meta())
  for (body in list(list(), list(data = list(NULL)), list(data = list(), meta = 1),
                     list(data = list(), meta = list(total = "3")))) {
    local_mocked_bindings(.make_request = function(...) body)
    expect_error(consultar("exemplo"), class = "ontlr_response_error")
  }
})

test_that("datasets without year support other filters and dates", {
  meta <- sample_meta()
  meta$columns <- c("id", "uf", "data")
  meta$filterableColumns <- c("uf", "data")
  sent <- NULL
  local_mocked_bindings(get_metadados = function(...) meta,
    .make_request = function(url, params) {
      sent <<- params
      sample_page(integer(), 0L)
    })
  consultar("exemplo", filtros = list(uf = "SP", data = as.Date("2023-01-01")))
  expect_equal(sent$data, "2023-01-01")
  expect_false("ano" %in% names(sent))
  expect_equal(sent$order_by, "id")
})

test_that("dataset objects are lazy and cache metadata", {
  count <- 0L
  local_mocked_bindings(get_metadados = function(...) {
    count <<- count + 1L
    sample_meta()
  }, .make_request = function(...) sample_page(integer(), 0L),
  catalogo = function(...) tibble::tibble(dataset = "exemplo", descricao = "Descri\u00e7\u00e3o"))
  fonte <- dataset("exemplo")
  expect_equal(count, 0L)
  expect_equal(fonte$descricao, "Descri\u00e7\u00e3o")
  expect_true(fonte$colunas$filtravel[2])
  expect_false(fonte$colunas$filtravel[4])
  expect_equal(fonte$metadados$table, "exemplo")
  expect_equal(count, 1L)
  expect_equal(nrow(fonte$consultar()), 0L)
  expect_equal(count, 1L)
})

test_that("legacy arguments and descending order are retained", {
  sent <- NULL
  local_mocked_bindings(consultar = function(...) { sent <<- list(...); tibble::tibble() })
  get_dataset(2023, "exemplo", "id", "ano")
  expect_equal(sent[[1]], "exemplo")
  expect_equal(sent$filtros, list(ano = 2023))
  expect_equal(sent$order_by, "id")
  expect_equal(sent$order_dir, "desc")
})

test_that("invalid dataset identifiers are rejected", {
  for (slug in list(NULL, "", "../private", "https://example.com", "a?x=1", NA)) {
    expect_error(dataset(slug), "identificador")
  }
})
