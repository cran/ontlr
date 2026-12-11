test_that("both filter key spellings are supported and empty lists respected", {
  local_mocked_bindings(.make_request = function(...) sample_meta())
  result <- get_metadados_filterable_columns("exemplo")
  expect_equal(result$column_name, c("ano", "uf"))
  expect_equal(result$dataset, rep("exemplo", 2))
  meta <- sample_meta()
  meta$filterable_columns <- list()
  local_mocked_bindings(.make_request = function(...) meta)
  expect_equal(nrow(get_metadados_filterable_columns("exemplo")), 0L)
})

test_that("invalid metadata and failures propagate", {
  for (meta in list(list(), list(columns = list(NULL)),
                     list(columns = c("id", "id")),
                     list(columns = "id", types = 1),
                     list(columns = "id", filterableColumns = list(NULL)))) {
    local_mocked_bindings(.make_request = function(...) meta)
    expect_error(get_metadados("exemplo"), class = "ontlr_response_error")
  }
  local_mocked_bindings(.make_request = function(...) stop(api_condition()))
  expect_error(get_metadados_filterable_columns(), class = "ontlr_error")
})

test_that("JSON arrays keep their shape including a single row", {
  # Mock only the network boundary; run the real request/parser implementation.
  fake <- structure(list(
    status_code = 200L, headers = list(`content-type` = "application/json"),
    content = charToRaw('{"meta":{"total":1},"data":[{"id":1,"uf":"SP"}]}'),
    url = "https://example.com"
  ), class = "response")
  local_mocked_bindings(.http_retry = function(...) fake)
  response <- .make_request("https://example.com")
  expect_length(response$data, 1L)
  expect_equal(response$data[[1]]$uf, "SP")
})

test_that("HTTP errors expose API messages and status; HTML is rejected", {
  fake <- structure(list(
    status_code = 400L, headers = list(`content-type` = "application/json"),
    content = charToRaw('{"message":"Informe um filtro"}'), url = "https://example.com"
  ), class = "response")
  local_mocked_bindings(.http_retry = function(...) fake)
  error <- tryCatch(.make_request("https://example.com"), ontlr_api_error = identity)
  expect_equal(error$status_code, 400L)
  expect_equal(error$url, "https://example.com")
  expect_match(conditionMessage(error), "Informe um filtro")
  fake$status_code <- 200L
  fake$content <- charToRaw("<html>Not JSON</html>")
  expect_error(.make_request("https://example.com"), class = "ontlr_response_error")
})

test_that("network failures are typed conditions", {
  local_mocked_bindings(.http_retry = function(...) stop("Timeout"))
  expect_error(.make_request("https://example.com"), class = "ontlr_api_error")
})
