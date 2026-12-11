test_that("the catalog preserves hierarchy, public entries and missing identifiers", {
  clear_catalog()
  on.exit(clear_catalog())
  local_mocked_bindings(.make_request = function(...) sample_tree())
  frame <- catalogo()
  expect_s3_class(frame, "tbl_df")
  expect_equal(nrow(frame), 3L)
  expect_equal(frame$caminho[1], "Infraestrutura > Rodovi\u00e1rio > Pra\u00e7as de ped\u00e1gio")
  expect_false(frame$consultavel[2])
  expect_true(is.na(frame$dataset[2]))
  expect_equal(frame$dataset[3], "trilhos")
})

test_that("search ignores accents and case, and supports multiple words and themes", {
  clear_catalog()
  on.exit(clear_catalog())
  local_mocked_bindings(.make_request = function(...) sample_tree())
  expect_equal(buscar("PEDAGIO rodovias", tema = "infra")$dataset, "pedagio")
  expect_equal(nrow(buscar("pedagio ferrovia")), 0L)
  expect_equal(nrow(buscar("pedagio", tema = "economia")), 0L)
})

test_that("the cache expires, supports refresh and cannot be modified by callers", {
  clear_catalog()
  on.exit(clear_catalog())
  count <- 0L
  now <- 100
  local_mocked_bindings(.clock = function() now, .make_request = function(...) {
    count <<- count + 1L
    sample_tree()
  })
  result <- catalogo()
  result$nome[1] <- "Changed"
  expect_equal(catalogo()$nome[1], "Pra\u00e7as de ped\u00e1gio")
  expect_equal(count, 1L)
  catalogo(atualizar = TRUE)
  expect_equal(count, 2L)
  now <- 3701
  catalogo()
  expect_equal(count, 3L)
})

test_that("empty catalog and malformed trees are distinguished", {
  clear_catalog()
  on.exit(clear_catalog())
  local_mocked_bindings(.make_request = function(...) list())
  expect_equal(nrow(buscar()), 0L)
  expect_equal(ncol(buscar()), 8L)
  local_mocked_bindings(.make_request = function(...) list(data = list()))
  expect_error(catalogo(TRUE), class = "ontlr_response_error")
  local_mocked_bindings(.make_request = function(...) list(NULL))
  expect_error(catalogo(TRUE), class = "ontlr_response_error")
})

test_that("catalog failures propagate and are not cached", {
  clear_catalog()
  on.exit(clear_catalog())
  count <- 0L
  local_mocked_bindings(.make_request = function(...) {
    count <<- count + 1L
    stop(api_condition())
  })
  expect_error(catalogo(), class = "ontlr_api_error")
  expect_error(catalogo(), class = "ontlr_api_error")
  expect_equal(count, 2L)
})
