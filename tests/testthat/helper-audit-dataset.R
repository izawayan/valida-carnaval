# Carrega os módulos de auditoria no ambiente dos testes.

repository_root <- normalizePath(
  file.path(testthat::test_path(), "..", ".."),
  winslash = "/",
  mustWork = TRUE
)

audit_modules <- c(
  "audit_utils.R",
  "fetch_data.R",
  "audit_coverage.R",
  "audit_integrity.R",
  "audit_comparison.R",
  "audit_report.R"
)

for (module_file in audit_modules) {
  source(
    file.path(repository_root, "R", module_file),
    local = environment(),
    encoding = "UTF-8"
  )
}

# Monta uma tabela de notas artificial; argumentos de tamanho 1 são repetidos.
new_scores <- function(school, year, criteria, judge_number, score, judge_name = NA_character_) {
  data.frame(
    school = school,
    year = year,
    score = score,
    criteria = criteria,
    judge_name = judge_name,
    judge_number = judge_number,
    stringsAsFactors = FALSE
  )
}

# Pacote de dados no formato devolvido por fetch_carnaval_data().
new_bundle <- function(scores, parades = NULL, scores_error = NULL) {
  list(
    scores = scores,
    scores_warnings = character(),
    scores_error = scores_error,
    parades = parades,
    parades_warnings = character(),
    parades_error = NULL,
    remarks = NULL,
    remarks_warnings = character(),
    remarks_error = NULL,
    metadata = list(
      queried_at_utc = "2026-01-01T00:00:00Z",
      carnaval_version = NA_character_,
      release_url_template = NA_character_,
      source_url_verified = FALSE,
      code_commit = NA_character_,
      r_version = "4.4.0"
    )
  )
}
