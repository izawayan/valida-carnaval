# Resumo por ano e por um campo-chave (escola ou quesito). `other_column` é
# o campo cujos valores distintos são contados em `other_name`.
summarise_scores_by_year <- function(scores, key_column, other_column, other_name) {
  output_columns <- c(
    "year", key_column, "n_rows", "n_valid_scores", "n_null_scores", other_name, "n_judges"
  )

  if (!is.data.frame(scores) || !all(c(key_column, "year", "score") %in% names(scores))) {
    return(empty_summary(output_columns))
  }

  n <- nrow(scores)
  optional_column <- function(name) {
    if (name %in% names(scores)) as.character(scores[[name]]) else rep(NA_character_, n)
  }

  years <- suppressWarnings(as.integer(as.character(scores$year)))
  keys <- as.character(scores[[key_column]])
  others <- optional_column(other_column)
  judges <- optional_column("judge_number")
  is_valid <- is.finite(to_numeric_score(scores$score))
  is_missing <- is.na(scores$score)

  rows <- which(!is.na(years) & !is.na(keys))
  if (length(rows) == 0) {
    return(empty_summary(output_columns))
  }

  groups <- unname(split(rows, list(years[rows], keys[rows]), drop = TRUE))
  first <- vapply(groups, function(group) group[1], integer(1))
  count_in_groups <- function(values) vapply(groups, function(group) sum(values[group]), integer(1))
  distinct_in_groups <- function(values) vapply(groups, function(group) n_distinct_present(values[group]), integer(1))

  result <- data.frame(
    year = years[first],
    key = keys[first],
    n_rows = lengths(groups),
    n_valid_scores = count_in_groups(is_valid),
    n_null_scores = count_in_groups(is_missing),
    other = distinct_in_groups(others),
    n_judges = distinct_in_groups(judges),
    stringsAsFactors = FALSE
  )
  names(result) <- output_columns

  result <- result[order(result$year, result[[key_column]]), , drop = FALSE]
  rownames(result) <- NULL
  result
}

# Resumo por ano e escola.
build_school_summary <- function(scores) {
  summarise_scores_by_year(scores, "school", "criteria", "n_criteria")
}

# Resumo por ano e quesito.
build_criteria_summary <- function(scores) {
  summarise_scores_by_year(scores, "criteria", "school", "n_schools")
}

# Matriz ano x escola x quesito. Dentro de cada ano ela é expandida com as
# escolas e quesitos observados nesse ano; combinações ausentes têm zero linhas.
build_audit_matrix <- function(scores) {
  output_columns <- c("year", "school", "criteria", "n_rows", "n_valid_scores", "n_null_scores")

  if (!is.data.frame(scores) || !all(c("school", "year", "criteria", "score") %in% names(scores))) {
    return(empty_summary(output_columns))
  }

  years <- suppressWarnings(as.integer(as.character(scores$year)))
  schools <- as.character(scores$school)
  criteria <- as.character(scores$criteria)
  is_valid <- is.finite(to_numeric_score(scores$score))
  is_missing <- is.na(scores$score)

  year_tables <- lapply(sort(unique(years[!is.na(years)])), function(year_value) {
    in_year <- which(years == year_value)
    year_schools <- sort(unique(schools[in_year][!is.na(schools[in_year])]))
    year_criteria <- sort(unique(criteria[in_year][!is.na(criteria[in_year])]))

    if (length(year_schools) == 0 || length(year_criteria) == 0) {
      return(NULL)
    }

    count_cells <- function(selected) {
      as.vector(table(
        factor(schools[in_year][selected], levels = year_schools),
        factor(criteria[in_year][selected], levels = year_criteria)
      ))
    }

    everything <- rep(TRUE, length(in_year))
    data.frame(
      year = year_value,
      school = rep(year_schools, times = length(year_criteria)),
      criteria = rep(year_criteria, each = length(year_schools)),
      n_rows = count_cells(everything),
      n_valid_scores = count_cells(is_valid[in_year]),
      n_null_scores = count_cells(is_missing[in_year]),
      stringsAsFactors = FALSE
    )
  })

  year_tables <- Filter(Negate(is.null), year_tables)
  if (length(year_tables) == 0) {
    return(empty_summary(output_columns))
  }

  result <- do.call(rbind, year_tables)
  result <- result[order(result$year, result$school, result$criteria), , drop = FALSE]
  rownames(result) <- NULL
  result
}
