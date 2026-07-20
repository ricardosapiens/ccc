

# api-tests-NOT-for-rcmdcheck ---------------------------------------------
#
# These hit the live Constitutional Court search endpoint, so they are skipped
# on CRAN. Since 2025 the endpoint returns JSON (Elasticsearch-style hits)
# rather than the old HTML export, and ccc_search() targets that new endpoint.

test_that("ccc_search returns the documented column schema", {

  skip_on_cran()

  results <- ccc_search(
    text = '"acoso laboral"',
    date_start = "2020-01-01",
    date_end = "2020-12-31"
  )

  expect_true(tibble::is_tibble(results))
  expect_setequal(
    names(results),
    c("sentencia", "tipo", "tema", "fecha_sentencia", "fecha_publicacion",
      "expediente", "magistrado_ponente", "magistrados_otros", "proceso",
      "sala", "sintesis", "score", "url")
  )
  expect_s3_class(results$fecha_sentencia, "Date")
  expect_type(results$score, "double")
  # results are sorted by relevance score, descending
  expect_false(is.unsorted(rev(results$score), na.rm = TRUE))
})


test_that("ccc_search retrieves every hit the endpoint reports (no silent cap)", {

  skip_on_cran()

  fini <- "2020-01-01"
  ffin <- "2020-12-31"
  text <- '"acoso laboral"'

  # Total reported directly by the endpoint for this query.
  url <- httr::modify_url(
    "https://www.corteconstitucional.gov.co/relatoria/buscador_new/",
    query = list(
      searchOption = "texto", fini = fini, ffin = ffin, buscar_por = text,
      maxprov = 1000, slop = 1, accion = "search", tipo = "json"
    )
  )
  total_reported <- httr::GET(url) |>
    httr::content(as = "text", encoding = "UTF-8") |>
    jsonlite::fromJSON(simplifyVector = FALSE) |>
    purrr::pluck("data", "hits", "total", "value")

  results <- ccc_search(text = text, date_start = fini, date_end = ffin)

  expect_equal(nrow(results), total_reported)
})


test_that("ccc_search returns an empty, schema-stable result for no matches", {

  skip_on_cran()

  suppressWarnings(
    results <- ccc_search(
      text = '"frase absurda inexistente qwerty zzz"',
      date_start = "2020-01-01",
      date_end = "2020-12-31"
    )
  )

  expect_true(tibble::is_tibble(results))
  expect_equal(nrow(results), 0)
  # schema is preserved so downstream binding/cleaning stays type-stable
  expect_true(all(
    c("sentencia", "fecha_sentencia", "score", "url") %in% names(results)
  ))
})


test_that("tipo filter narrows results to a single providencia type", {

  skip_on_cran()

  tutelas <- ccc_search(
    text = '"acoso laboral"',
    date_start = "1992-01-01",
    date_end = "2020-12-31",
    tipo = "tutela"
  )

  expect_true(all(tutelas$tipo == "Tutela"))
})
