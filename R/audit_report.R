# Executa todas as camadas da auditoria sobre dados já consultados.
run_dataset_audit <- function(data_bundle, years = 1968:2018, low_volume_ratio = 0.5) {
  if (!is.list(data_bundle)) {
    stop("`data_bundle` deve ser a lista devolvida por fetch_carnaval_data().", call. = FALSE)
  }

  scores <- data_bundle$scores
  query_error <- data_bundle$scores_error
  if (is.null(scores) && is.null(query_error)) {
    query_error <- "O getter de scores devolveu NULL sem mensagem de erro."
  }

  coverage <- audit_coverage(scores, years = years, query_error = query_error)

  if (is.null(scores)) {
    findings <- new_audit_finding(
      severity = "CRITICO",
      rule = "V00_CONSULTA",
      found = query_error,
      description = "A consulta principal falhou. Nenhum ano foi classificado como sem registros."
    )
    school_summary <- build_school_summary(NULL)
    criteria_summary <- build_criteria_summary(NULL)
    audit_matrix <- build_audit_matrix(NULL)
  } else {
    findings <- audit_integrity(
      scores = scores,
      parades = data_bundle$parades,
      years = years,
      low_volume_ratio = low_volume_ratio
    )
    school_summary <- build_school_summary(scores)
    criteria_summary <- build_criteria_summary(scores)
    audit_matrix <- build_audit_matrix(scores)
  }

  list(
    years = as.integer(years),
    coverage = coverage,
    findings = findings,
    school_summary = school_summary,
    criteria_summary = criteria_summary,
    audit_matrix = audit_matrix,
    scores = scores,
    parades = data_bundle$parades,
    remarks = data_bundle$remarks,
    related_requested = data_bundle$related_requested,
    metadata = data_bundle$metadata,
    getter_status = list(
      scores_error = query_error,
      scores_warnings = data_bundle$scores_warnings,
      parades_error = data_bundle$parades_error,
      parades_warnings = data_bundle$parades_warnings,
      remarks_error = data_bundle$remarks_error,
      remarks_warnings = data_bundle$remarks_warnings
    )
  )
}

# Valor de metadado legível: NULL, NA e texto vazio viram `fallback`.
display_value <- function(x, fallback = "não identificado") {
  if (is.null(x) || length(x) == 0 || is.na(x[[1]]) || !nzchar(as.character(x[[1]]))) {
    return(fallback)
  }

  as.character(x[[1]])
}

# Imprime um data frame como texto, sem quebrar colunas em vários blocos.
table_as_text <- function(data) {
  old_options <- options(width = 250)
  on.exit(options(old_options))
  paste(utils::capture.output(print(data, row.names = FALSE)), collapse = "\n")
}

# Tabela Markdown com a quantidade de achados por regra e severidade.
findings_count_table <- function(findings) {
  counts <- as.data.frame(
    table(rule = findings$rule, severity = findings$severity),
    stringsAsFactors = FALSE
  )
  counts <- counts[counts$Freq > 0, , drop = FALSE]
  counts <- counts[order(match(counts$severity, c("CRITICO", "ATENCAO", "INFORMATIVO")), counts$rule), , drop = FALSE]

  c(
    "| Regra | Severidade | Quantidade |",
    "|---|---|---|",
    paste0("| ", counts$rule, " | ", counts$severity, " | ", counts$Freq, " |")
  )
}

# Motivo pelo qual a V10 (comparação com parades) não foi executada, ou NULL
# se ela foi executada. Usa os campos guardados pela consulta.
v10_not_run_reason <- function(audit) {
  if (!is.null(audit$getter_status$scores_error)) {
    return("a consulta de scores falhou")
  }
  if (!is.null(audit$getter_status$parades_error)) {
    return(paste("erro em get_parades():", audit$getter_status$parades_error))
  }
  if (isFALSE(audit$related_requested)) {
    return("consulta auxiliar não solicitada")
  }
  if (!is.data.frame(audit$parades) || !all(c("school", "year") %in% names(audit$parades))) {
    return("get_parades() não retornou tabela com as colunas school e year")
  }
  NULL
}

# Relatório em Markdown. A lista de achados é limitada a `max_findings` linhas
# (a lista completa fica no CSV); o resumo por regra sempre considera todos.
build_audit_report <- function(audit, max_findings = 200) {
  if (!is.list(audit) || is.null(audit$coverage) || is.null(audit$findings)) {
    stop("`audit` não é um resultado de auditoria válido.", call. = FALSE)
  }

  coverage <- audit$coverage
  findings <- audit$findings
  metadata <- audit$metadata

  count_status <- function(status) sum(coverage$coverage_status == status, na.rm = TRUE)
  count_severity <- function(severity) sum(findings$severity == severity, na.rm = TRUE)
  years_with_records <- sum(coverage$coverage_status %in% c("COM_DADOS", "DADOS_COM_NULOS", "SEM_NOTAS_VALIDAS"))

  url_line <- if (isTRUE(metadata$source_url_verified)) {
    paste0(
      "- URL do arquivo de dados (extraída do código instalado de `release_download()`): ",
      metadata$release_url_template
    )
  } else {
    "- URL do arquivo de dados: não foi possível extrair do código instalado; conferir `release_download()`."
  }

  lines <- c(
    "# Relatório de auditoria do dataset Carnaval",
    "",
    paste0("- Execução (UTC): ", display_value(metadata$queried_at_utc, "não registrada")),
    paste0("- Pacote carnaval: ", display_value(metadata$carnaval_version)),
    url_line,
    paste0("- Commit do código: ", display_value(metadata$code_commit)),
    paste0("- Intervalo: ", min(audit$years), "–", max(audit$years)),
    "",
    "## Resumo de cobertura",
    "",
    paste0("- Anos solicitados: ", nrow(coverage)),
    paste0("- Anos com registros: ", years_with_records),
    paste0("- Anos sem registros: ", count_status("SEM_REGISTROS")),
    paste0("- Anos com notas nulas/inválidas: ", count_status("DADOS_COM_NULOS")),
    paste0("- Anos sem notas válidas: ", count_status("SEM_NOTAS_VALIDAS")),
    paste0("- Anos com erro de consulta: ", count_status("ERRO_CONSULTA")),
    "",
    "## Achados por severidade",
    "",
    paste0("- Críticos: ", count_severity("CRITICO")),
    paste0("- Atenção: ", count_severity("ATENCAO")),
    paste0("- Informativos: ", count_severity("INFORMATIVO")),
    "",
    "## Cobertura anual",
    "",
    "```text",
    table_as_text(coverage),
    "```",
    ""
  )

  v10_reason <- v10_not_run_reason(audit)
  if (!is.null(v10_reason)) {
    lines <- c(
      lines,
      "## Verificações não executadas",
      "",
      paste0(
        "- V10 (comparação de escolas com parades): não executada. Motivo: ",
        v10_reason, ". A ausência de achados V10 não indica ausência de divergências."
      ),
      ""
    )
  }

  lines <- c(lines, "## Achados de integridade", "")

  if (nrow(findings) == 0) {
    lines <- c(lines, "Nenhum achado foi produzido pelas regras executadas.")
  } else {
    shown <- findings[seq_len(min(nrow(findings), max_findings)), , drop = FALSE]
    truncation_note <- if (nrow(findings) > max_findings) {
      paste0(
        "Exibindo os ", max_findings, " primeiros de ", nrow(findings),
        " achados, em ordem de severidade. A lista completa está em `achados_integridade.csv`."
      )
    } else {
      paste0("Todos os ", nrow(findings), " achados estão listados abaixo.")
    }

    lines <- c(
      lines,
      "### Resumo por regra",
      "",
      findings_count_table(findings),
      "",
      "### Lista de achados",
      "",
      truncation_note,
      "",
      "```text",
      table_as_text(shown),
      "```"
    )
  }

  c(
    lines,
    "",
    "## Limitações e interpretação",
    "",
    "- Ausência de registros não comprova que não houve desfile.",
    paste(
      "- Ausência de uma posição de jurado ou de um quesito é uma suspeita",
      "inferida a partir dos demais registros do mesmo ano."
    ),
    "- As regras, escolas, quesitos e posições de jurados mudaram ao longo do histórico.",
    "- Valores atípicos estatísticos não são automaticamente erros.",
    "- Nenhuma nota ou linha foi corrigida ou imputada pela aplicação.",
    "- Achados precisam ser conferidos em fontes históricas antes de qualquer alteração na base."
  )
}

# Grava uma execução em pasta nova (data/hora UTC), sem sobrescrever execuções
# anteriores. Devolve a lista de caminhos gerados.
save_audit_run <- function(
  audit,
  project_root = getwd(),
  output_dir = file.path("dev", "auditoria", "runs")
) {
  base_dir <- file.path(project_root, output_dir)
  dir.create(base_dir, recursive = TRUE, showWarnings = FALSE)

  run_id <- format(Sys.time(), "%Y-%m-%d_%H%M%S", tz = "UTC")
  run_dir <- file.path(base_dir, run_id)
  suffix <- 1L
  while (dir.exists(run_dir)) {
    run_dir <- file.path(base_dir, paste0(run_id, "_", suffix))
    suffix <- suffix + 1L
  }
  dir.create(run_dir, recursive = TRUE, showWarnings = FALSE)

  write_csv <- function(data, filename) {
    path <- file.path(run_dir, filename)
    utils::write.csv(data, path, row.names = FALSE, na = "", fileEncoding = "UTF-8")
    path
  }

  paths <- list(
    run_dir = run_dir,
    coverage = write_csv(audit$coverage, "cobertura_anual.csv"),
    findings = write_csv(audit$findings, "achados_integridade.csv"),
    school_summary = write_csv(audit$school_summary, "resumo_escolas.csv"),
    criteria_summary = write_csv(audit$criteria_summary, "resumo_quesitos.csv"),
    audit_matrix = write_csv(audit$audit_matrix, "matriz_ano_escola_quesito.csv")
  )

  paths$report <- file.path(run_dir, "relatorio_auditoria.md")
  writeLines(enc2utf8(build_audit_report(audit)), paths$report, useBytes = TRUE)

  for (name in c("scores", "parades", "remarks")) {
    if (!is.null(audit[[name]])) {
      snapshot_path <- file.path(run_dir, paste0(name, "_snapshot.rds"))
      saveRDS(audit[[name]], snapshot_path)
      paths[[paste0(name, "_snapshot")]] <- snapshot_path
    }
  }

  status <- audit$getter_status
  metadata <- audit$metadata
  metadata_lines <- c(
    paste0("run_directory=", normalizePath(run_dir, winslash = "/", mustWork = FALSE)),
    paste0("queried_at_utc=", display_value(metadata$queried_at_utc, "")),
    paste0("carnaval_version=", display_value(metadata$carnaval_version, "")),
    paste0("release_url_template=", display_value(metadata$release_url_template, "")),
    paste0("source_url_verified=", isTRUE(metadata$source_url_verified)),
    paste0("code_commit=", display_value(metadata$code_commit, "")),
    paste0("r_version=", display_value(metadata$r_version, "")),
    paste0("years=", paste(audit$years, collapse = ",")),
    paste0("scores_error=", display_value(status$scores_error, "")),
    paste0("parades_error=", display_value(status$parades_error, "")),
    paste0("remarks_error=", display_value(status$remarks_error, ""))
  )
  paths$metadata <- file.path(run_dir, "metadata.txt")
  writeLines(enc2utf8(metadata_lines), paths$metadata, useBytes = TRUE)

  paths
}
