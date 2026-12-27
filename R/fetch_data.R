# Executa um getter preservando avisos e erro, para que o app possa exibi-los.
capture_getter <- function(fun) {
  captured_warnings <- character()
  captured_error <- NULL

  value <- tryCatch(
    withCallingHandlers(
      fun(),
      warning = function(warning_condition) {
        captured_warnings <<- c(captured_warnings, conditionMessage(warning_condition))
        invokeRestart("muffleWarning")
      }
    ),
    error = function(error_condition) {
      captured_error <<- conditionMessage(error_condition)
      NULL
    }
  )

  list(
    data = value,
    warnings = unique(captured_warnings),
    error = captured_error
  )
}

# Resultado de getter não executado ou que falhou antes de rodar.
empty_getter_result <- function(error = NULL) {
  list(data = NULL, warnings = character(), error = error)
}

# Monta o pacote de dados no formato usado pelo restante da auditoria.
assemble_data_bundle <- function(scores_result, parades_result, remarks_result, years) {
  list(
    scores = scores_result$data,
    scores_warnings = scores_result$warnings,
    scores_error = scores_result$error,
    parades = parades_result$data,
    parades_warnings = parades_result$warnings,
    parades_error = parades_result$error,
    remarks = remarks_result$data,
    remarks_warnings = remarks_result$warnings,
    remarks_error = remarks_result$error,
    metadata = audit_source_metadata(years)
  )
}

# Consulta os dados pelos getters públicos do pacote carnaval. `get_scores()`
# é chamado uma vez para todo o vetor de anos. parades e remarks são opcionais
# e suas falhas não invalidam scores.
fetch_carnaval_data <- function(years = 1968:2018, include_related = TRUE) {
  if (!requireNamespace("carnaval", quietly = TRUE)) {
    install_message <- paste(
      "O pacote 'carnaval' não está instalado.",
      "Instale com remotes::install_github('IcaroBernardes/carnaval')."
    )
    related_error <- if (include_related) install_message else NULL

    bundle <- assemble_data_bundle(
      empty_getter_result(install_message),
      empty_getter_result(related_error),
      empty_getter_result(related_error),
      years
    )
    bundle$related_requested <- isTRUE(include_related)
    return(bundle)
  }

  scores_result <- capture_getter(function() {
    carnaval::get_scores(years = years, schools = "all", criterions = "all")
  })

  parades_result <- empty_getter_result()
  remarks_result <- empty_getter_result()

  if (isTRUE(include_related)) {
    parades_result <- capture_getter(function() carnaval::get_parades(years = years, schools = "all"))
    remarks_result <- capture_getter(function() carnaval::get_remarks(years = years))
  }

  bundle <- assemble_data_bundle(scores_result, parades_result, remarks_result, years)
  bundle$related_requested <- isTRUE(include_related)
  bundle
}

# Extrai a primeira URL escrita literalmente em um trecho de código.
extract_url_from_code <- function(code_text) {
  match <- regmatches(code_text, regexpr("https?://[^\"' ]+", code_text))
  if (length(match) == 0) NA_character_ else match
}

# Lê o código instalado de release_download() e extrai a URL do arquivo de
# dados. Devolve NA se a função não existir ou se a URL não estiver escrita
# literalmente nela (por exemplo, se vier de uma opção ou variável).
detect_release_url_template <- function() {
  release_download <- tryCatch(
    utils::getFromNamespace("release_download", "carnaval"),
    error = function(error_condition) NULL
  )

  if (!is.function(release_download)) {
    return(NA_character_)
  }

  extract_url_from_code(paste(deparse(body(release_download)), collapse = " "))
}

# Metadados da execução: versões, URL de origem dos dados e commit do código.
audit_source_metadata <- function(years) {
  package_version <- tryCatch(
    as.character(utils::packageVersion("carnaval")),
    error = function(error_condition) NA_character_
  )
  git_commit <- tryCatch({
    git_output <- suppressWarnings(system2("git", c("rev-parse", "HEAD"), stdout = TRUE, stderr = FALSE))
    if (length(git_output) == 0) NA_character_ else git_output[1]
  }, error = function(error_condition) NA_character_)
  release_url <- detect_release_url_template()

  list(
    queried_at_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    carnaval_version = package_version,
    r_version = paste(R.version$major, R.version$minor, sep = "."),
    release_url_template = release_url,
    source_url_verified = !is.na(release_url),
    code_commit = git_commit,
    years_requested = as.integer(years),
    getter = "carnaval::get_scores(years, schools = 'all', criterions = 'all')"
  )
}
