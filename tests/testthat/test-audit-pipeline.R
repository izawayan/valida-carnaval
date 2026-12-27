fixture_scores <- function() {
  utils::read.csv(
    testthat::test_path("fixtures", "audit", "scores_fixture.csv"),
    na.strings = c("", "NA"),
    stringsAsFactors = FALSE
  )
}

testthat::test_that("capture_getter preserva avisos, erro e valor", {
  with_warning <- capture_getter(function() {
    warning("aviso 1")
    42
  })
  testthat::expect_equal(with_warning$data, 42)
  testthat::expect_equal(with_warning$warnings, "aviso 1")
  testthat::expect_null(with_warning$error)

  with_error <- capture_getter(function() stop("falhou"))
  testthat::expect_null(with_error$data)
  testthat::expect_equal(with_error$error, "falhou")
})

testthat::test_that("extract_url_from_code lê a URL escrita no código", {
  code <- 'url <- glue::glue("https://exemplo.org/releases/download/tag/{filename}.RDS")'

  testthat::expect_equal(
    extract_url_from_code(code),
    "https://exemplo.org/releases/download/tag/{filename}.RDS"
  )
  testthat::expect_true(is.na(extract_url_from_code("url <- getOption('origem')")))
})

testthat::test_that("os resumos e a matriz não dependem da ordem das linhas", {
  scores <- fixture_scores()
  shuffled <- scores[rev(seq_len(nrow(scores))), ]

  testthat::expect_equal(
    build_school_summary(scores),
    build_school_summary(shuffled)
  )
  testthat::expect_equal(build_audit_matrix(scores), build_audit_matrix(shuffled))
})

testthat::test_that("resumos por escola e quesito têm contagens corretas", {
  scores <- fixture_scores()

  schools <- build_school_summary(scores)
  portela_2010 <- schools[schools$school == "Portela" & schools$year == 2010, ]
  testthat::expect_equal(portela_2010$n_rows, 6L)
  testthat::expect_equal(portela_2010$n_criteria, 2L)
  testthat::expect_equal(portela_2010$n_judges, 4L)

  imperatriz_2010 <- schools[schools$school == "Imperatriz Leopoldinense" & schools$year == 2010, ]
  testthat::expect_equal(imperatriz_2010$n_rows, 4L)
  testthat::expect_equal(imperatriz_2010$n_null_scores, 1L)
  testthat::expect_equal(imperatriz_2010$n_valid_scores, 3L)

  criteria <- build_criteria_summary(scores)
  harmonia_2010 <- criteria[criteria$criteria == "HARMONIA" & criteria$year == 2010, ]
  testthat::expect_equal(harmonia_2010$n_rows, 8L)
  testthat::expect_equal(harmonia_2010$n_schools, 2L)

  testthat::expect_named(schools, c(
    "year", "school", "n_rows", "n_valid_scores", "n_null_scores", "n_criteria", "n_judges"
  ))
  testthat::expect_named(criteria, c(
    "year", "criteria", "n_rows", "n_valid_scores", "n_null_scores", "n_schools", "n_judges"
  ))
})

testthat::test_that("resumos ignoram linhas sem escola ou sem ano", {
  scores <- new_scores(
    school = c("A", NA, "A"), year = c(2000, 2000, NA),
    criteria = "BATERIA", judge_number = "judge1", score = 10
  )

  schools <- build_school_summary(scores)

  testthat::expect_equal(nrow(schools), 1L)
  testthat::expect_equal(schools$n_rows, 1L)
  testthat::expect_equal(nrow(build_school_summary(NULL)), 0L)
})

testthat::test_that("a matriz tem zero linhas nas combinações ausentes", {
  matrix <- build_audit_matrix(fixture_scores())

  testthat::expect_equal(
    nrow(matrix[matrix$year == 2010, ]), 2L * 2L
  )
  testthat::expect_equal(
    matrix$n_rows[matrix$year == 2010 & matrix$school == "Imperatriz Leopoldinense" &
                    matrix$criteria == "HARMONIA"],
    4L
  )
})

testthat::test_that("run_dataset_audit produz todas as saídas para dados válidos", {
  audit <- run_dataset_audit(new_bundle(fixture_scores()), years = c(1968, 1969, 2010))

  testthat::expect_equal(nrow(audit$coverage), 3L)
  testthat::expect_true(nrow(audit$findings) > 0)
  testthat::expect_true(nrow(audit$school_summary) > 0)
  testthat::expect_true(nrow(audit$criteria_summary) > 0)
  testthat::expect_true(nrow(audit$audit_matrix) > 0)
})

testthat::test_that("falha na consulta não é confundida com anos sem registros", {
  audit <- run_dataset_audit(
    new_bundle(NULL, scores_error = "sem rede"),
    years = 1968:1969
  )

  testthat::expect_true(all(audit$coverage$coverage_status == "ERRO_CONSULTA"))
  testthat::expect_equal(audit$findings$rule, "V00_CONSULTA")
  testthat::expect_equal(nrow(audit$audit_matrix), 0L)
})

testthat::test_that("o relatório trata metadados ausentes sem escrever NA", {
  audit <- run_dataset_audit(new_bundle(fixture_scores()), years = c(1968, 2010))

  report <- paste(build_audit_report(audit), collapse = "\n")

  testthat::expect_match(report, "Pacote carnaval: não identificado", fixed = TRUE)
  testthat::expect_match(report, "Commit do código: não identificado", fixed = TRUE)
  testthat::expect_match(report, "não foi possível extrair do código instalado", fixed = TRUE)
  testthat::expect_false(grepl(": NA\n", report, fixed = TRUE))
  testthat::expect_match(report, "### Resumo por regra", fixed = TRUE)
})

testthat::test_that("o relatório limita a lista de achados e aponta para o CSV", {
  scores <- new_scores(
    school = rep(c("A", "B", "C"), each = 3), year = 2000, criteria = "BATERIA",
    judge_number = rep(paste0("judge", 1:3), 3),
    score = c(NA, NA, NA, 10, 10, 10, 10, 10, 10)
  )
  audit <- run_dataset_audit(new_bundle(scores), years = 2000)
  total <- nrow(audit$findings)
  testthat::expect_gt(total, 2L)

  report <- paste(build_audit_report(audit, max_findings = 2), collapse = "\n")

  testthat::expect_match(report, paste0("Exibindo os 2 primeiros de ", total), fixed = TRUE)
  testthat::expect_match(report, "achados_integridade.csv", fixed = TRUE)
})

testthat::test_that("save_audit_run grava os arquivos e não sobrescreve execuções", {
  project_root <- tempfile("auditoria-")
  dir.create(project_root)
  on.exit(unlink(project_root, recursive = TRUE), add = TRUE)
  audit <- run_dataset_audit(new_bundle(fixture_scores()), years = c(1968, 2010))

  first <- save_audit_run(audit, project_root = project_root)
  second <- save_audit_run(audit, project_root = project_root)

  testthat::expect_false(identical(first$run_dir, second$run_dir))
  for (name in c("coverage", "findings", "school_summary", "criteria_summary",
                 "audit_matrix", "report", "metadata", "scores_snapshot")) {
    testthat::expect_true(file.exists(first[[name]]), info = name)
  }
  testthat::expect_null(first$parades_snapshot)

  saved_findings <- utils::read.csv(first$findings, stringsAsFactors = FALSE)
  testthat::expect_equal(nrow(saved_findings), nrow(audit$findings))
})

testthat::test_that("audit_coverage devolve uma linha por ano mesmo com anos repetidos", {
  result <- audit_coverage(fixture_scores(), years = c(1968, 1968, 2010))

  testthat::expect_equal(result$year, c(1968L, 2010L))
})

testthat::test_that("prepare_raw_table converte glue para texto e trata tabelas vazias", {
  scores <- fixture_scores()
  scores$judge_number <- structure(scores$judge_number, class = c("glue", "character"))

  prepared <- prepare_raw_table(scores)

  testthat::expect_false(inherits(prepared$judge_number, "glue"))
  testthat::expect_equal(prepared$judge_number, as.character(scores$judge_number))
  testthat::expect_equal(nrow(prepared), nrow(scores))
  testthat::expect_null(prepare_raw_table(NULL))
  testthat::expect_null(prepare_raw_table(scores[0, ]))
})

testthat::test_that("scores NULL sem mensagem de erro é registrado como falha", {
  audit <- run_dataset_audit(new_bundle(NULL), years = 2000)

  testthat::expect_false(is.null(audit$getter_status$scores_error))
  testthat::expect_true(all(audit$coverage$coverage_status == "ERRO_CONSULTA"))
  testthat::expect_true("V00_CONSULTA" %in% audit$findings$rule)
})

testthat::test_that("tabela sem linhas continua como SEM_REGISTROS, não como erro", {
  audit <- run_dataset_audit(new_bundle(fixture_scores()[0, ]), years = 2000)

  testthat::expect_null(audit$getter_status$scores_error)
  testthat::expect_true(all(audit$coverage$coverage_status == "SEM_REGISTROS"))
})

testthat::test_that("o relatório indica quando a V10 não foi executada e o motivo", {
  falhou <- new_bundle(fixture_scores())
  falhou$parades_error <- "sem rede"
  report <- paste(build_audit_report(run_dataset_audit(falhou, years = 2010)), collapse = "\n")
  testthat::expect_match(report, "Verificações não executadas", fixed = TRUE)
  testthat::expect_match(report, "erro em get_parades(): sem rede", fixed = TRUE)

  nao_pedida <- new_bundle(fixture_scores())
  nao_pedida$related_requested <- FALSE
  report <- paste(build_audit_report(run_dataset_audit(nao_pedida, years = 2010)), collapse = "\n")
  testthat::expect_match(report, "consulta auxiliar não solicitada", fixed = TRUE)

  invalida <- new_bundle(fixture_scores(), parades = data.frame(x = 1))
  report <- paste(build_audit_report(run_dataset_audit(invalida, years = 2010)), collapse = "\n")
  testthat::expect_match(report, "não retornou tabela com as colunas school e year", fixed = TRUE)

  scores_falhou <- new_bundle(NULL, scores_error = "x")
  report <- paste(build_audit_report(run_dataset_audit(scores_falhou, years = 2010)), collapse = "\n")
  testthat::expect_match(report, "a consulta de scores falhou", fixed = TRUE)
})

testthat::test_that("o relatório não mostra o aviso quando a V10 foi executada", {
  valido <- new_bundle(fixture_scores(), parades = data.frame(school = "Portela", year = 2010L))
  valido$related_requested <- TRUE
  report <- paste(build_audit_report(run_dataset_audit(valido, years = 2010)), collapse = "\n")
  testthat::expect_false(grepl("Verificações não executadas", report, fixed = TRUE))
})

