# Auditoria de integridade: notas ausentes, lacunas estruturais, chaves
# duplicadas e valores atípicos. As comparações estruturais são inferidas
# dentro de cada ano e quesito: são suspeitas, não regras históricas.
audit_integrity <- function(
  scores,
  parades = NULL,
  years = 1968:2018,
  low_volume_ratio = 0.5
) {
  if (!is.data.frame(scores)) {
    stop("`scores` deve ser um data frame.", call. = FALSE)
  }

  if (length(low_volume_ratio) != 1 || is.na(low_volume_ratio) ||
      low_volume_ratio <= 0 || low_volume_ratio >= 1) {
    stop("`low_volume_ratio` deve ser um número maior que 0 e menor que 1.", call. = FALSE)
  }

  required_columns <- c("school", "year", "score", "criteria", "judge_name", "judge_number")
  missing_columns <- setdiff(required_columns, names(scores))

  schema_findings <- empty_audit_findings()
  if (length(missing_columns) > 0) {
    schema_findings <- new_audit_finding(
      severity = "CRITICO",
      rule = "V00_SCHEMA",
      found = paste(missing_columns, collapse = ", "),
      description = paste("Colunas esperadas ausentes:", paste(missing_columns, collapse = ", "))
    )
  }

  if (!all(c("year", "score") %in% names(scores))) {
    return(schema_findings)
  }

  data <- prepare_audit_data(scores)

  findings <- bind_audit_findings(
    schema_findings,
    find_invalid_scores(data),
    find_invalid_years(data),
    find_missing_identifiers(data),
    find_missing_judge_names(data),
    find_duplicate_keys(data),
    find_structural_gaps(data, years),
    find_judge_panel_gaps(data, years),
    find_low_volume(data, years, low_volume_ratio),
    find_score_outliers(data),
    find_school_mismatches(data, parades, years)
  )

  sort_audit_findings(findings)
}

# Acrescenta colunas auxiliares .audit_* com tipos seguros. Colunas ausentes
# viram NA, inclusive em tabelas sem linhas.
prepare_audit_data <- function(scores) {
  data <- as.data.frame(scores, stringsAsFactors = FALSE)
  n <- nrow(data)

  text_column <- function(name) {
    if (name %in% names(data)) as.character(data[[name]]) else rep(NA_character_, n)
  }

  data$.audit_row <- seq_len(n)
  data$.audit_year <- suppressWarnings(as.integer(as.character(data$year)))
  data$.audit_score <- to_numeric_score(data$score)
  data$.audit_school <- text_column("school")
  data$.audit_criteria <- text_column("criteria")
  data$.audit_judge_number <- text_column("judge_number")
  data$.audit_judge_name <- text_column("judge_name")
  data
}

# Linhas do ano indicado.
year_rows <- function(data, year_value) {
  data[!is.na(data$.audit_year) & data$.audit_year == year_value, , drop = FALSE]
}

# Ordena por severidade, ano, escola, quesito, jurado e regra.
sort_audit_findings <- function(findings) {
  if (nrow(findings) == 0) {
    return(findings)
  }

  ordering <- match(findings$severity, c("CRITICO", "ATENCAO", "INFORMATIVO"))
  findings <- findings[
    order(
      ordering,
      findings$year,
      findings$school,
      findings$criteria,
      findings$judge_number,
      findings$rule,
      na.last = TRUE
    ),
    , drop = FALSE
  ]
  rownames(findings) <- NULL
  findings
}

# V01: notas ausentes, não numéricas ou não finitas.
find_invalid_scores <- function(data) {
  missing_rows <- which(is.na(data$.audit_score) & is.na(data$score))
  unparseable_rows <- which(!is.na(data$score) & is.na(data$.audit_score))
  non_finite_rows <- which(!is.na(data$.audit_score) & !is.finite(data$.audit_score))

  bind_audit_findings(
    build_row_findings(
      data, missing_rows, "CRITICO", "V01_SCORE_NA", "NA",
      "Nota ausente na linha da tabela de origem."
    ),
    build_row_findings(
      data, unparseable_rows, "CRITICO", "V01_SCORE_NAO_NUMERICO",
      as.character(data$score[unparseable_rows]),
      "Valor de nota não conversível para número."
    ),
    build_row_findings(
      data, non_finite_rows, "CRITICO", "V01_SCORE_NAO_FINITO",
      as.character(data$score[non_finite_rows]),
      "Valor de nota não finito."
    )
  )
}

# V05: ano preenchido, mas que não é um ano numérico.
find_invalid_years <- function(data) {
  rows <- which(!is.na(data$year) & is.na(data$.audit_year))

  build_row_findings(
    data, rows, "CRITICO", "V05_ANO_INVALIDO",
    as.character(data$year[rows]),
    "O campo year está preenchido, mas não representa um ano numérico válido.",
    context = character()
  )
}

# V05: identificadores obrigatórios ausentes. judge_name é opcional.
find_missing_identifiers <- function(data) {
  columns <- intersect(c("school", "year", "criteria", "judge_number"), names(data))

  pieces <- lapply(columns, function(column) {
    values <- data[[column]]
    rows <- which(is.na(values) | !nzchar(trimws(as.character(values))))

    build_row_findings(
      data, rows, "CRITICO", "V05_IDENTIFICADOR_NULO", column,
      paste("Campo essencial", column, "ausente.")
    )
  })

  do.call(bind_audit_findings, pieces)
}

# V05: nome do jurado ausente, apenas informativo.
find_missing_judge_names <- function(data) {
  if (!"judge_name" %in% names(data)) {
    return(empty_audit_findings())
  }

  rows <- which(is.na(data$.audit_judge_name) | !nzchar(trimws(data$.audit_judge_name)))

  build_row_findings(
    data, rows, "INFORMATIVO", "V05_JUDGE_NAME_NA", "judge_name ausente",
    "Nome do jurado não informado; o campo é opcional no contrato atual.",
    context = c("year", "school", "criteria", "judge_number")
  )
}

# V02: chave lógica (escola, ano, quesito, jurado) repetida.
find_duplicate_keys <- function(data) {
  key_columns <- c("school", "year", "criteria", "judge_number")
  if (!all(key_columns %in% names(data))) {
    return(empty_audit_findings())
  }

  key_data <- data[key_columns]
  # Valores vazios ou só com espaços contam como ausentes: complete.cases()
  # trataria "" como completo e geraria duplicidades falsas.
  present <- !is.na(key_data) & nzchar(trimws(as.matrix(key_data)))
  complete <- rowSums(present) == length(key_columns)
  complete_keys <- key_data[complete, , drop = FALSE]

  flags <- rep(FALSE, nrow(data))
  flags[complete] <- duplicated(complete_keys) | duplicated(complete_keys, fromLast = TRUE)

  build_row_findings(
    data, which(flags), "CRITICO", "V02_CHAVE_DUPLICADA", "chave repetida",
    "A combinação escola/ano/quesito/posição de jurado aparece mais de uma vez."
  )
}

# V03 e V04: escola sem um quesito, ou sem uma posição de jurado, que existe
# para outras escolas do mesmo ano.
find_structural_gaps <- function(data, years) {
  if (!all(c("school", "criteria", "judge_number") %in% names(data))) {
    return(empty_audit_findings())
  }

  records <- list()
  add <- function(...) records[[length(records) + 1L]] <<- list(...)

  for (year_value in years) {
    year_data <- year_rows(data, year_value)
    schools <- sort(unique(present_values(year_data$.audit_school)))
    criteria <- sort(unique(present_values(year_data$.audit_criteria)))

    for (criterion_value in criteria) {
      in_criterion <- !is.na(year_data$.audit_criteria) & year_data$.audit_criteria == criterion_value
      expected_judges <- sort(unique(present_values(year_data$.audit_judge_number[in_criterion])))

      for (school_value in schools) {
        in_cell <- in_criterion & !is.na(year_data$.audit_school) & year_data$.audit_school == school_value

        if (!any(in_cell)) {
          add(
            severity = "ATENCAO", rule = "V03_COMBINACAO_ESCOLA_QUESITO_AUSENTE",
            year = year_value, school = school_value, criteria = criterion_value,
            found = "sem registros",
            description = paste(
              "Escola sem registros neste quesito, embora o quesito apareça",
              "no mesmo ano para outras escolas. Conferir o contexto histórico."
            )
          )
          next
        }

        observed_judges <- unique(present_values(year_data$.audit_judge_number[in_cell]))

        for (judge_value in setdiff(expected_judges, observed_judges)) {
          add(
            severity = "ATENCAO", rule = "V04_POSICAO_JURADO_AUSENTE",
            year = year_value, school = school_value, criteria = criterion_value,
            judge_number = judge_value, found = "sem linha correspondente",
            description = paste(
              "Posição de jurado observada em outras escolas do mesmo ano/quesito,",
              "mas sem linha para esta escola. É uma suspeita, não uma regra universal."
            )
          )
        }
      }
    }
  }

  records_to_findings(records)
}

# V06: lacuna na numeração das posições de jurado de um ano/quesito inteiro.
find_judge_panel_gaps <- function(data, years) {
  if (!all(c("year", "criteria", "judge_number") %in% names(data))) {
    return(empty_audit_findings())
  }

  records <- list()
  add <- function(...) records[[length(records) + 1L]] <<- list(...)

  for (year_value in years) {
    year_data <- year_rows(data, year_value)
    criteria <- sort(unique(present_values(year_data$.audit_criteria)))

    for (criterion_value in criteria) {
      in_criterion <- !is.na(year_data$.audit_criteria) & year_data$.audit_criteria == criterion_value
      observed <- unique(present_values(year_data$.audit_judge_number[in_criterion]))

      positions <- suppressWarnings(as.integer(sub("^judge", "", observed)))
      positions <- positions[grepl("^judge[0-9]+$", observed) & !is.na(positions)]

      if (length(positions) < 2 || min(positions) != 1L) {
        next
      }

      for (position in setdiff(seq_len(max(positions)), positions)) {
        add(
          severity = "ATENCAO", rule = "V06_POSICAO_JURADO_AUSENTE_NO_PAINEL",
          year = year_value, criteria = criterion_value,
          judge_number = paste0("judge", position),
          found = "posição não observada em nenhuma escola",
          description = paste(
            "A numeração das posições de jurado apresenta uma lacuna no conjunto",
            "do ano/quesito. Conferir se a posição foi omitida ou se a numeração",
            "histórica tinha outra convenção."
          )
        )
      }
    }
  }

  records_to_findings(records)
}

# V07: escola com volume de linhas muito abaixo da mediana do ano.
find_low_volume <- function(data, years, low_volume_ratio) {
  if (!all(c("school", "year") %in% names(data))) {
    return(empty_audit_findings())
  }

  records <- list()
  add <- function(...) records[[length(records) + 1L]] <<- list(...)

  for (year_value in years) {
    school_values <- year_rows(data, year_value)$.audit_school
    school_values <- school_values[!is.na(school_values)]

    if (length(unique(school_values)) < 3) {
      next
    }

    counts <- table(school_values)
    median_count <- stats::median(as.integer(counts))

    if (!is.finite(median_count) || median_count <= 0) {
      next
    }

    for (school_value in names(counts)[counts < median_count * low_volume_ratio]) {
      add(
        severity = "ATENCAO", rule = "V07_VOLUME_ESCOLA_BAIXO",
        year = year_value, school = school_value,
        found = as.integer(counts[[school_value]]),
        description = paste0(
          "Quantidade de linhas abaixo de ", low_volume_ratio * 100,
          "% da mediana anual (", median_count, "). Conferir participação, formato e cobertura."
        )
      )
    }
  }

  records_to_findings(records)
}

# V09: notas fora dos limites IQR de cada ano/quesito. Não há faixa universal
# de notas, então o outlier é só um alerta para conferência.
find_score_outliers <- function(data) {
  if (!all(c("year", "criteria", "score") %in% names(data))) {
    return(empty_audit_findings())
  }

  groups <- unique(data[c(".audit_year", ".audit_criteria")])
  groups <- groups[!is.na(groups$.audit_year) & !is.na(groups$.audit_criteria), , drop = FALSE]

  pieces <- lapply(seq_len(nrow(groups)), function(group_index) {
    in_group <- !is.na(data$.audit_year) & data$.audit_year == groups$.audit_year[group_index] &
      !is.na(data$.audit_criteria) & data$.audit_criteria == groups$.audit_criteria[group_index] &
      is.finite(data$.audit_score)
    rows <- which(in_group)

    if (length(rows) < 4) {
      return(NULL)
    }

    quartiles <- stats::quantile(data$.audit_score[rows], probs = c(0.25, 0.75), names = FALSE)
    spread <- quartiles[2] - quartiles[1]

    if (!is.finite(spread) || spread <= 0) {
      return(NULL)
    }

    lower_bound <- quartiles[1] - 1.5 * spread
    upper_bound <- quartiles[2] + 1.5 * spread
    outliers <- rows[data$.audit_score[rows] < lower_bound | data$.audit_score[rows] > upper_bound]

    build_row_findings(
      data, outliers, "INFORMATIVO", "V09_NOTA_ATIPICA_IQR",
      data$.audit_score[outliers],
      paste0(
        "Nota fora dos limites IQR do grupo (", lower_bound, " a ", upper_bound,
        "). Um outlier não é necessariamente um erro."
      )
    )
  })

  do.call(bind_audit_findings, pieces)
}

# V10: escolas de scores e de parades comparadas por ano, sem correspondência
# aproximada. Ano sem notas (ou sem parades) gera um único achado, porque a
# lacuna já é apontada pela cobertura anual.
find_school_mismatches <- function(data, parades, years) {
  if (!is.data.frame(parades) || !all(c("school", "year") %in% names(parades)) ||
      !"school" %in% names(data)) {
    return(empty_audit_findings())
  }

  parade_years <- suppressWarnings(as.integer(as.character(parades$year)))
  records <- list()
  add <- function(...) records[[length(records) + 1L]] <<- list(...)

  for (year_value in years) {
    score_schools <- unique(year_rows(data, year_value)$.audit_school)
    score_schools <- score_schools[!is.na(score_schools)]

    in_year <- !is.na(parade_years) & parade_years == year_value & !is.na(parades$school)
    parade_schools <- unique(as.character(parades$school[in_year]))

    if (length(score_schools) == 0 && length(parade_schools) > 0) {
      add(
        severity = "ATENCAO", rule = "V10_ANO_SEM_NOTAS_COM_PARADES",
        year = year_value, found = paste(length(parade_schools), "escolas em parades"),
        description = "O ano consta em parades, mas não há linhas em scores. Ver a cobertura anual."
      )
      next
    }

    if (length(parade_schools) == 0 && length(score_schools) > 0) {
      add(
        severity = "ATENCAO", rule = "V10_ANO_SEM_PARADES_COM_NOTAS",
        year = year_value, found = paste(length(score_schools), "escolas em scores"),
        description = "O ano consta em scores, mas não há linhas em parades."
      )
      next
    }

    score_keys <- normalise_audit_key(score_schools)
    parade_keys <- normalise_audit_key(parade_schools)

    for (index in which(!score_keys %in% parade_keys)) {
      add(
        severity = "ATENCAO", rule = "V10_ESCOLA_AUSENTE_EM_PARADES",
        year = year_value, school = score_schools[index],
        found = "scores sem correspondência em parades",
        description = paste(
          "Escola presente em scores e não localizada em parades após",
          "normalização simples do nome. Conferir cobertura e grafia."
        )
      )
    }

    for (index in which(!parade_keys %in% score_keys)) {
      add(
        severity = "ATENCAO", rule = "V10_ESCOLA_AUSENTE_EM_SCORES",
        year = year_value, school = parade_schools[index],
        found = "parades sem correspondência em scores",
        description = paste(
          "Escola presente em parades e sem registros em scores. Isso pode ser",
          "esperado se não houver notas individuais disponíveis."
        )
      )
    }
  }

  records_to_findings(records)
}
