testthat::test_that("coverage always returns one row for every requested year", {
  fixture <- utils::read.csv(
    testthat::test_path("fixtures", "audit", "scores_fixture.csv"),
    na.strings = c("", "NA"),
    stringsAsFactors = FALSE
  )

  result <- audit_coverage(fixture, years = c(1968, 1969, 2010))

  testthat::expect_equal(nrow(result), 3L)
  testthat::expect_equal(result$coverage_status[result$year == 1968], "COM_DADOS")
  testthat::expect_equal(result$coverage_status[result$year == 1969], "SEM_REGISTROS")
  testthat::expect_equal(result$coverage_status[result$year == 2010], "DADOS_COM_NULOS")
  testthat::expect_equal(result$n_null_scores[result$year == 2010], 1L)
})

testthat::test_that("failed getters are not mislabeled as years without records", {
  result <- audit_coverage(NULL, years = 1968:1969, query_error = "network unavailable")

  testthat::expect_true(all(result$coverage_status == "ERRO_CONSULTA"))
  testthat::expect_true(all(is.na(result$n_rows)))
  testthat::expect_true(all(result$status_detail == "network unavailable"))
})

testthat::test_that("integrity audit identifies an explicitly missing score", {
  fixture <- utils::read.csv(
    testthat::test_path("fixtures", "audit", "scores_fixture.csv"),
    na.strings = c("", "NA"),
    stringsAsFactors = FALSE
  )

  result <- audit_integrity(fixture, years = 1968:2010)
  missing_score <- result[result$rule == "V01_SCORE_NA", , drop = FALSE]

  testthat::expect_equal(nrow(missing_score), 1L)
  testthat::expect_equal(missing_score$school, "Imperatriz Leopoldinense")
  testthat::expect_equal(missing_score$criteria, "HARMONIA")
  testthat::expect_equal(missing_score$judge_number, "judge4")
})

testthat::test_that("integrity audit identifies missing school-criterion combinations", {
  fixture <- utils::read.csv(
    testthat::test_path("fixtures", "audit", "scores_fixture.csv"),
    na.strings = c("", "NA"),
    stringsAsFactors = FALSE
  )

  result <- audit_integrity(fixture, years = 2010)
  missing_combination <- result[
    result$rule == "V03_COMBINACAO_ESCOLA_QUESITO_AUSENTE" &
      result$school == "Imperatriz Leopoldinense" & result$criteria == "BATERIA",
    , drop = FALSE
  ]

  testthat::expect_equal(nrow(missing_combination), 1L)
})

testthat::test_that("integrity audit identifies an entirely missing judge-position row", {
  fixture <- utils::read.csv(
    testthat::test_path("fixtures", "audit", "scores_fixture.csv"),
    na.strings = c("", "NA"),
    stringsAsFactors = FALSE
  )
  fixture <- fixture[!(fixture$school == "Imperatriz Leopoldinense" &
                         fixture$year == 2010 & fixture$criteria == "HARMONIA" &
                         fixture$judge_number == "judge3"), , drop = FALSE]

  result <- audit_integrity(fixture, years = 2010)
  missing_judge <- result[
    result$rule == "V04_POSICAO_JURADO_AUSENTE" &
      result$school == "Imperatriz Leopoldinense" &
      result$criteria == "HARMONIA" &
      result$judge_number == "judge3",
    , drop = FALSE
  ]

  testthat::expect_equal(nrow(missing_judge), 1L)
})

testthat::test_that("duplicate logical keys are reported and not removed", {
  fixture <- utils::read.csv(
    testthat::test_path("fixtures", "audit", "scores_fixture.csv"),
    na.strings = c("", "NA"),
    stringsAsFactors = FALSE
  )
  duplicated_fixture <- rbind(fixture, fixture[1, , drop = FALSE])

  result <- audit_integrity(duplicated_fixture, years = 1968)

  testthat::expect_equal(sum(result$rule == "V02_CHAVE_DUPLICADA"), 2L)
  testthat::expect_equal(nrow(duplicated_fixture), nrow(fixture) + 1L)
})

testthat::test_that("judge name can be missing without being a critical score error", {
  fixture <- utils::read.csv(
    testthat::test_path("fixtures", "audit", "scores_fixture.csv"),
    na.strings = c("", "NA"),
    stringsAsFactors = FALSE
  )
  fixture$judge_name[1] <- NA_character_

  result <- audit_integrity(fixture, years = 1968)

  testthat::expect_true(any(result$rule == "V05_JUDGE_NAME_NA"))
  testthat::expect_false(any(result$rule == "V05_IDENTIFICADOR_NULO" & result$found == "judge_name"))
})

testthat::test_that("school, criterion and matrix summaries are generated", {
  fixture <- utils::read.csv(
    testthat::test_path("fixtures", "audit", "scores_fixture.csv"),
    na.strings = c("", "NA"),
    stringsAsFactors = FALSE
  )

  schools <- build_school_summary(fixture)
  criteria <- build_criteria_summary(fixture)
  matrix <- build_audit_matrix(fixture)

  testthat::expect_true(all(c("year", "school", "n_rows") %in% names(schools)))
  testthat::expect_true(all(c("year", "criteria", "n_rows") %in% names(criteria)))
  testthat::expect_true(all(c("year", "school", "criteria") %in% names(matrix)))
  testthat::expect_true(any(matrix$school == "Imperatriz Leopoldinense" & matrix$criteria == "HARMONIA"))
  missing_matrix_cell <- matrix[
    matrix$year == 2010 & matrix$school == "Imperatriz Leopoldinense" & matrix$criteria == "BATERIA",
    , drop = FALSE
  ]
  testthat::expect_equal(missing_matrix_cell$n_rows, 0L)
})

testthat::test_that("audit results are stable when input rows are reordered", {
  fixture <- utils::read.csv(
    testthat::test_path("fixtures", "audit", "scores_fixture.csv"),
    na.strings = c("", "NA"),
    stringsAsFactors = FALSE
  )

  first <- audit_integrity(fixture, years = c(1968, 2010))
  second <- audit_integrity(fixture[rev(seq_len(nrow(fixture))), ], years = c(1968, 2010))

  sort_findings <- function(x) {
    x[order(x$severity, x$rule, x$year, x$school, x$criteria, x$judge_number), , drop = FALSE]
  }

  testthat::expect_equal(sort_findings(first), sort_findings(second))
})


testthat::test_that("coverage identifies a year that has rows but no valid scores", {
  scores <- data.frame(
    school = c("Escola A", "Escola B"),
    year = c(2000, 2000),
    score = c(NA_real_, NA_real_),
    criteria = c("BATERIA", "BATERIA"),
    judge_name = c(NA_character_, NA_character_),
    judge_number = c("judge1", "judge1"),
    stringsAsFactors = FALSE
  )

  result <- audit_coverage(scores, years = 2000)

  testthat::expect_equal(result$coverage_status, "SEM_NOTAS_VALIDAS")
  testthat::expect_equal(result$n_valid_scores, 0L)
})

testthat::test_that("non-numeric score values are flagged instead of silently accepted", {
  scores <- data.frame(
    school = "Escola A", year = 2000, score = "ILEGIVEL",
    criteria = "BATERIA", judge_name = NA_character_, judge_number = "judge1",
    stringsAsFactors = FALSE
  )

  result <- audit_integrity(scores, years = 2000)

  testthat::expect_true(any(result$rule == "V01_SCORE_NAO_NUMERICO"))
})
