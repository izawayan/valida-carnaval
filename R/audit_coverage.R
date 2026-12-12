# Auditoria de cobertura anual: uma linha para cada ano solicitado, inclusive
# anos sem registros. `query_error` distingue falha de consulta de ano vazio.
audit_coverage <- function(scores, years = 1968:2018, query_error = NULL) {
  years <- unique(as.integer(years))

  if (!is.null(query_error)) {
    return(data.frame(
      year = years,
      n_rows = NA_integer_,
      n_valid_scores = NA_integer_,
      n_null_scores = NA_integer_,
      n_invalid_numeric = NA_integer_,
      n_unparseable_scores = NA_integer_,
      n_schools = NA_integer_,
      n_criteria = NA_integer_,
      n_judges = NA_integer_,
      coverage_status = "ERRO_CONSULTA",
      status_detail = as.character(query_error),
      stringsAsFactors = FALSE
    ))
  }

  if (!is.data.frame(scores)) {
    stop("`scores` deve ser um data frame quando não há erro de consulta.", call. = FALSE)
  }

  missing_columns <- setdiff(c("year", "score"), names(scores))
  if (length(missing_columns) > 0) {
    stop(
      paste("A tabela de notas não tem as colunas obrigatórias:", paste(missing_columns, collapse = ", ")),
      call. = FALSE
    )
  }

  score_year <- suppressWarnings(as.integer(as.character(scores$year)))
  numeric_score <- to_numeric_score(scores$score)
  missing_score <- is.na(scores$score)
  unparseable_score <- !missing_score & is.na(numeric_score)
  invalid_numeric <- !is.na(numeric_score) & !is.finite(numeric_score)
  valid_score <- !is.na(numeric_score) & is.finite(numeric_score)

  distinct_in <- function(column, indices) {
    if (column %in% names(scores)) n_distinct_present(scores[[column]][indices]) else NA_integer_
  }

  rows <- lapply(years, function(year_value) {
    indices <- which(!is.na(score_year) & score_year == year_value)

    n_valid <- sum(valid_score[indices])
    n_missing <- sum(missing_score[indices])
    n_unparseable <- sum(unparseable_score[indices])
    n_invalid <- sum(invalid_numeric[indices])

    status <- if (length(indices) == 0) {
      "SEM_REGISTROS"
    } else if (n_valid == 0) {
      "SEM_NOTAS_VALIDAS"
    } else if (n_missing + n_unparseable + n_invalid > 0) {
      "DADOS_COM_NULOS"
    } else {
      "COM_DADOS"
    }

    data.frame(
      year = year_value,
      n_rows = length(indices),
      n_valid_scores = as.integer(n_valid),
      n_null_scores = as.integer(n_missing),
      n_invalid_numeric = as.integer(n_invalid),
      n_unparseable_scores = as.integer(n_unparseable),
      n_schools = as.integer(distinct_in("school", indices)),
      n_criteria = as.integer(distinct_in("criteria", indices)),
      n_judges = as.integer(distinct_in("judge_number", indices)),
      coverage_status = status,
      status_detail = NA_character_,
      stringsAsFactors = FALSE
    )
  })

  result <- do.call(rbind, rows)
  rownames(result) <- NULL
  result
}
