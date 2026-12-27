testthat::test_that("V00 reporta colunas ausentes e tabelas vazias não geram erro", {
  incomplete <- data.frame(year = integer(), score = numeric())
  result <- audit_integrity(incomplete, years = 2000)
  testthat::expect_equal(nrow(result), 1L)
  testthat::expect_equal(result$rule, "V00_SCHEMA")

  no_year <- data.frame(school = "A", score = 10)
  result <- audit_integrity(no_year, years = 2000)
  testthat::expect_equal(result$rule, "V00_SCHEMA")
})

testthat::test_that("V01 sinaliza nota não finita", {
  scores <- new_scores("Escola A", 2000, "BATERIA", "judge1", Inf)

  result <- audit_integrity(scores, years = 2000)

  testthat::expect_true(any(result$rule == "V01_SCORE_NAO_FINITO"))
})

testthat::test_that("V05 sinaliza ano preenchido que não é numérico", {
  scores <- new_scores("Escola A", "dois mil", "BATERIA", "judge1", 10)

  result <- audit_integrity(scores, years = 2000)

  flagged <- result[result$rule == "V05_ANO_INVALIDO", , drop = FALSE]
  testthat::expect_equal(nrow(flagged), 1L)
  testthat::expect_equal(flagged$found, "dois mil")
  testthat::expect_true(is.na(flagged$year))
})

testthat::test_that("V06 detecta lacuna na numeração dos jurados do painel", {
  scores <- new_scores(
    school = rep(c("A", "B"), each = 2),
    year = 2000,
    criteria = "BATERIA",
    judge_number = rep(c("judge1", "judge3"), 2),
    score = 10
  )

  result <- audit_integrity(scores, years = 2000)

  flagged <- result[result$rule == "V06_POSICAO_JURADO_AUSENTE_NO_PAINEL", , drop = FALSE]
  testthat::expect_equal(flagged$judge_number, "judge2")
  testthat::expect_true(is.na(flagged$school))
})

testthat::test_that("V07 sinaliza escola com volume muito abaixo da mediana", {
  full <- expand.grid(
    school = c("A", "B", "C"),
    criteria = c("BATERIA", "HARMONIA"),
    judge_number = paste0("judge", 1:4),
    stringsAsFactors = FALSE
  )
  small <- data.frame(
    school = "D", criteria = "BATERIA", judge_number = c("judge1", "judge2"),
    stringsAsFactors = FALSE
  )
  scores <- new_scores(
    c(full$school, small$school), 2000,
    c(full$criteria, small$criteria),
    c(full$judge_number, small$judge_number),
    10
  )

  result <- audit_integrity(scores, years = 2000)

  flagged <- result[result$rule == "V07_VOLUME_ESCOLA_BAIXO", , drop = FALSE]
  testthat::expect_equal(flagged$school, "D")
  testthat::expect_equal(flagged$found, "2")
})

testthat::test_that("a razão de volume inválida é rejeitada", {
  scores <- new_scores("A", 2000, "BATERIA", "judge1", 10)

  testthat::expect_error(audit_integrity(scores, years = 2000, low_volume_ratio = 1.5))
  testthat::expect_error(audit_integrity(scores, years = 2000, low_volume_ratio = NA))
})

testthat::test_that("V09 sinaliza nota atípica e ignora grupos sem variação", {
  atypical <- new_scores(
    school = rep(c("A", "B", "C"), each = 3),
    year = 2000,
    criteria = "BATERIA",
    judge_number = rep(paste0("judge", 1:3), 3),
    score = c(9.8, 9.9, 9.9, 10, 10, 10, 9.9, 9.8, 5)
  )
  constant <- atypical
  constant$score <- 10

  flagged <- audit_integrity(atypical, years = 2000)
  flagged <- flagged[flagged$rule == "V09_NOTA_ATIPICA_IQR", , drop = FALSE]
  testthat::expect_equal(nrow(flagged), 1L)
  testthat::expect_equal(flagged$school, "C")
  testthat::expect_equal(flagged$found, "5")

  testthat::expect_false(any(audit_integrity(constant, years = 2000)$rule == "V09_NOTA_ATIPICA_IQR"))
})

testthat::test_that("linhas sem ano ou sem quesito não geram achados com campos vazios no V09", {
  scores <- new_scores(
    school = rep(c("A", "B", "C"), each = 3),
    year = c(rep(2000, 8), NA),
    criteria = c(rep("BATERIA", 8), NA),
    judge_number = rep(paste0("judge", 1:3), 3),
    score = c(9.8, 9.9, 9.9, 10, 10, 10, 9.9, 9.8, 5)
  )

  result <- audit_integrity(scores, years = 2000)
  outliers <- result[result$rule == "V09_NOTA_ATIPICA_IQR", , drop = FALSE]

  testthat::expect_false(anyNA(result$rule))
  testthat::expect_false(anyNA(outliers$year))
  testthat::expect_false(anyNA(outliers$criteria))
})

testthat::test_that("V10 compara escolas entre scores e parades sem diferenciar caixa", {
  scores <- new_scores(c("Escola A", "Escola B"), 2000, "BATERIA", "judge1", 10)
  parades <- data.frame(
    school = c("escola a", "Escola C"), year = 2000L, stringsAsFactors = FALSE
  )

  result <- audit_integrity(scores, parades = parades, years = 2000)

  testthat::expect_equal(
    result$school[result$rule == "V10_ESCOLA_AUSENTE_EM_PARADES"], "Escola B"
  )
  testthat::expect_equal(
    result$school[result$rule == "V10_ESCOLA_AUSENTE_EM_SCORES"], "Escola C"
  )
  v10 <- result[startsWith(result$rule, "V10"), , drop = FALSE]
  testthat::expect_equal(nrow(v10), 2L)
  testthat::expect_false(any(v10$school %in% "Escola A"))
})

testthat::test_that("V10 gera um único achado para ano com parades e sem notas", {
  scores <- new_scores("Escola A", 2000, "BATERIA", "judge1", 10)
  parades <- data.frame(
    school = c("Escola A", "Escola X", "Escola Y", "Escola Z"),
    year = c(2000L, 2001L, 2001L, 2001L),
    stringsAsFactors = FALSE
  )

  result <- audit_integrity(scores, parades = parades, years = c(2000, 2001))

  year_gap <- result[result$rule == "V10_ANO_SEM_NOTAS_COM_PARADES", , drop = FALSE]
  testthat::expect_equal(nrow(year_gap), 1L)
  testthat::expect_equal(year_gap$year, 2001L)
  testthat::expect_false(any(result$rule == "V10_ESCOLA_AUSENTE_EM_SCORES"))
})

testthat::test_that("filter_findings não devolve linhas vazias para valores ausentes", {
  findings <- bind_audit_findings(
    new_audit_finding(severity = "ATENCAO", rule = "V06", year = 2000, school = NA),
    new_audit_finding(severity = "ATENCAO", rule = "V04", year = 2000, school = "Escola A"),
    new_audit_finding(severity = "CRITICO", rule = "V00", year = NA, school = NA)
  )

  by_school <- filter_findings(findings, school = "Escola A")
  testthat::expect_equal(nrow(by_school), 1L)
  testthat::expect_false(anyNA(by_school$rule))

  by_year <- filter_findings(findings, year = "2000")
  testthat::expect_equal(nrow(by_year), 2L)
  testthat::expect_false(anyNA(by_year$rule))

  testthat::expect_equal(nrow(filter_findings(findings, "Todos", "Todas", "Todas", "Todas")), 3L)
  testthat::expect_equal(nrow(filter_findings(findings)), 3L)
  testthat::expect_equal(nrow(filter_findings(findings, severity = "CRITICO")), 1L)
})

testthat::test_that("V02 ignora escola vazia ou só com espaços, mas mantém a duplicidade real", {
  empty_school <- new_scores(c("", "", "A"), 2000, "BATERIA", c("judge1", "judge1", "judge2"), 10)
  result <- audit_integrity(empty_school, years = 2000)
  testthat::expect_false(any(result$rule == "V02_CHAVE_DUPLICADA"))
  testthat::expect_true(any(result$rule == "V05_IDENTIFICADOR_NULO"))

  blank_school <- new_scores(c("   ", "   "), 2000, "BATERIA", "judge1", 10)
  testthat::expect_false(any(audit_integrity(blank_school, years = 2000)$rule == "V02_CHAVE_DUPLICADA"))

  real_duplicate <- new_scores(c("A", "A"), 2000, "BATERIA", "judge1", 10)
  testthat::expect_equal(
    sum(audit_integrity(real_duplicate, years = 2000)$rule == "V02_CHAVE_DUPLICADA"), 2L
  )
})
