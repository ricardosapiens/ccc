# Internal: an empty result with the exact column schema of a successful
# ccc_search() call, so that no-result queries stay type-stable for downstream
# code (ccc_clean_dataset(), rbind/bind_rows in batch loops, etc.).
empty_search_result <- function() {
  tibble::tibble(
    sentencia = character(),
    tipo = character(),
    tema = character(),
    fecha_sentencia = as.Date(character()),
    fecha_publicacion = as.Date(character()),
    expediente = character(),
    magistrado_ponente = character(),
    magistrados_otros = character(),
    proceso = character(),
    sala = character(),
    sintesis = character(),
    score = numeric(),
    url = character()
  )
}

#' Buscador de Sentencias
#'
#' Queries the Constitutional Court's jurisprudence search tool
#' (buscador de jurisprudencia). Note: the Court relaunched this tool in
#' 2025 on a new Elasticsearch-backed JSON endpoint; this function targets
#' that new endpoint (the old `result_export_excel.php` endpoint used in
#' earlier versions of this package no longer exists).
#'
#' @param text a text query. Use double quotes for exact phrases, e.g.
#'   '"acoso laboral"'
#' @param date_start yyyy/mm/dd
#' @param date_end yyyy/mm/dd
#' @param maxprov maximum number of providencias to retrieve (default 1000)
#' @param tipo optional, one of "tutela", "auto", "constitucionalidad" or
#'   "union" to filter by type of providencia. Defaults to NULL (no filter).
#'
#' @return a data frame, sorted by relevance score (descending)
#' @export
#'
ccc_search <- function(text, date_start, date_end, maxprov = 1000, tipo = NULL) {
  date_start <- as.Date(date_start)
  date_end <- as.Date(date_end)

  if (date_start < as.Date("1992-01-01")) {
    stop("date_start must be larger than 1991-12-31", call. = FALSE)
  }
  if (date_end > Sys.Date()) {
    stop("date_end must be lower than ", Sys.Date(), call. = FALSE)
  }

  user_agent <- "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/130.0.0.0 Safari/537.36"

  query <- list(
    searchOption = "texto",
    fini = as.character(date_start),
    ffin = as.character(date_end),
    buscar_por = text,
    maxprov = maxprov,
    slop = 1,
    accion = "search",
    tipo = "json"
  )

  if (!is.null(tipo)) {
    tipo <- match.arg(tipo, c("tutela", "auto", "constitucionalidad", "union"))
    query[["aggs_prov_tipo[]"]] <- paste0("prov_tipo|", tipo)
  }

  output <- httr::RETRY(
    verb = "GET",
    url = "https://www.corteconstitucional.gov.co/relatoria/buscador_new/",
    query = query,
    httr::user_agent(user_agent)
  )

  stopifnot(httr::status_code(output) == 200)

  raw_text <- httr::content(output, as = "text", encoding = "UTF-8")

  ## The endpoint returns JSON only when the flexible search succeeds. When a
  ## query yields no results, or is malformed (e.g. two quoted phrases in
  ## `buscar_por`), the server responds instead with an HTML alert
  ## ("No fue posible ejecutar búsquedas flexibles"). Treat any non-JSON
  ## response as "no results" so batch/automated loops don't crash, but warn so
  ## the caller can tell an empty result from a mistyped query.
  if (!jsonlite::validate(raw_text)) {
    warning(
      "Sin resultados o consulta no válida para: '", text, "'. ",
      "Use una sola frase entre comillas en `text`; para combinar frases use ",
      "el buscador web con los conectores \"Y que contenga\"/\"O que contenga\".",
      call. = FALSE
    )
    return(empty_search_result())
  }

  parsed <- jsonlite::fromJSON(raw_text, simplifyVector = FALSE)

  hits <- parsed$data$hits$hits

  if (purrr::is_empty(hits)) {
    return(empty_search_result())
  }

  ## Collapse any field (NULL, scalar, vector or list) into a single string.
  ## The API returns some fields (e.g. prov_proceso_terminos, prov_magistrados)
  ## sometimes as a scalar and sometimes as an array, so we normalise them all.
  as_chr <- function(x) {
    if (is.null(x) || length(x) == 0) return(NA_character_)
    paste(unlist(x), collapse = "; ")
  }

  df <- purrr::map_dfr(hits, function(h) {
    src <- h[["_source"]]
    tibble::tibble(
      sentencia = as_chr(src$prov_sentencia),
      tipo = as_chr(src$prov_tipo),
      tema = as_chr(src$prov_tema),
      fecha_sentencia = as_chr(src$prov_f_sentencia),
      fecha_publicacion = as_chr(src$prov_f_public),
      expediente = as_chr(src$prov_expediente),
      magistrado_ponente = as_chr(src$prov_magistrados),
      magistrados_otros = as_chr(src$prov_magistrado_otros),
      proceso = as_chr(src$prov_proceso_terminos),
      sala = as_chr(src$sala_seguimiento),
      sintesis = as_chr(src$prov_sintesis),
      score = if (is.null(h[["_score"]])) NA_real_ else as.numeric(h[["_score"]]),
      url = paste0(
        "https://www.corteconstitucional.gov.co/relatoria/",
        as_chr(src$rutahtml)
      )
    )
  })

  df$fecha_sentencia <- as.Date(df$fecha_sentencia)
  df$fecha_publicacion <- as.Date(df$fecha_publicacion)
  df <- df[order(-df$score), ]
  rownames(df) <- NULL

  return(df)
}


#' Clean Search Data
#'
#' @param df a data frame, as created by ccc_search()
#'
#' @return a data frame
#' @export
#'
ccc_clean_dataset <- function(df) {
  df |>
    ## keep subset of variables, renamed for consistency with the rest
    ## of the package
    dplyr::select(
      "id" = "sentencia",
      "date" = "fecha_sentencia",
      "file" = "expediente",
      "mp" = "magistrado_ponente",
      "descriptors" = "tema",
      "date_public" = "fecha_publicacion",
      "url"
    ) |>
    ## Remove white spaces
    dplyr::mutate(id = stringr::str_replace_all(.data$id, "[:space:]", "")) |>
    ## Replaces, e.g., C-776/03 with C-776-03
    dplyr::mutate(id = stringr::str_replace_all(.data$id, "\\.|\\/", "-")) |>
    ## Add year
    dplyr::mutate(year = as.integer(format(.data$date, "%Y"))) |>
    ## Extract prefix
    dplyr::mutate(type = stringr::str_extract(.data$id, "^(C|SU|T|A)")) |>
    dplyr::mutate(type = factor(.data$type)) |>
    ## remove all spanish accents
    dplyr::mutate(dplyr::across(
      dplyr::where(is.character),
      \(x) stringi::stri_trans_general(x, "Latin-ASCII")
    )) |>
    ## In case of duplicates, the following two lines keep the case with the
    ## earliest date. A handful of cases were uploaded to the database twice
    ## on different dates.
    dplyr::arrange(.data$date) |>
    dplyr::distinct(.data$id, .keep_all = TRUE) |>
    ## get mp into list-column
    dplyr::mutate(mp = tolower(.data$mp)) |>
    dplyr::mutate(mp = stringr::str_remove_all(.data$mp, "\\(conjuez\\)")) |>
    dplyr::mutate(mp = stringr::str_split(.data$mp, "; ")) |>
    dplyr::mutate(mp = purrr::map(.data$mp, stringr::str_squish)) |>
    dplyr::relocate(
      "id",
      "type",
      "year",
      "date",
      "descriptors",
      "mp",
      "date_public",
      "file",
      "url"
    )
}

## To do: query builder
# make_text_query <- function(text, AND = NULL, OR = NULL, NOT = NULL) {
#
#   if (!purrr::is_empty(AND)) {
#     AND <- paste0("text_word_And", "...x", "=", AND)
#   }
#   if (!purrr::is_empty(OR)) {
#     OR <- paste0("text_word_Or", "...x", "=", OR)
#   }
#   if (!purrr::is_empty(NOT)) {
#     NOT <- paste0("text_word_Not", "...x", "=", NOT)
#   }
#
#   i <- purrr::map_dbl(list(AND, OR, NOT), length)
#   text_plus <- stringr::str_replace_all(c(AND, OR, NOT), pattern = "...x", as.character(1:sum(i)))
#
#   reserved_chrs <- c(
#     "!" = "%21", "\\$" = "%24", "&" = "%26", "'" = "\"", "\\(" = "%28", "\\)" = "%29",
#     "\\*" = "%2A", "," = "%2C", ";" = "%3B", "=" = "%3D", ":" = "%3A",
#     "/" = "%2F", "\\?" = "%3F", "@" = "%40", "#" = "%23", "\\[" = "%5B", "\\]" = "%5D"
#   )
#
#   text <- stringr::str_replace_all(text, pattern = c(" +" = "+", reserved_chrs))
#
#   return(paste(c(text, text_plus), collapse = "&"))
#
# }
