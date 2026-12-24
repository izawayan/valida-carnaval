# Tabela de achados vazia, com o esquema padrão.
empty_audit_findings <- function() {
  data.frame(
    severity = character(),
    rule = character(),
    year = integer(),
    school = character(),
    criteria = character(),
    judge_number = character(),
    judge_name = character(),
    found = character(),
    description = character(),
    stringsAsFactors = FALSE
  )
}

# Cria um achado (uma linha) no esquema padrão.
new_audit_finding <- function(
  severity = "INFORMATIVO",
  rule = "INFO",
  year = NA_integer_,
  school = NA_character_,
  criteria = NA_character_,
  judge_number = NA_character_,
  judge_name = NA_character_,
  found = NA_character_,
  description = ""
) {
  data.frame(
    severity = as.character(severity),
    rule = as.character(rule),
    year = suppressWarnings(as.integer(year))[1],
    school = as.character(school)[1],
    criteria = as.character(criteria)[1],
    judge_number = as.character(judge_number)[1],
    judge_name = as.character(judge_name)[1],
    found = as.character(found)[1],
    description = as.character(description)[1],
    stringsAsFactors = FALSE
  )
}

# Cria vários achados de uma vez a partir de linhas da tabela preparada
# (colunas .audit_*). `context` define quais campos de contexto são
# preenchidos; os demais ficam NA.
build_row_findings <- function(
  data,
  rows,
  severity,
  rule,
  found,
  description,
  context = c("year", "school", "criteria", "judge_number", "judge_name")
) {
  if (length(rows) == 0) {
    return(empty_audit_findings())
  }

  n <- length(rows)
  context_value <- function(field, column, missing_value) {
    if (field %in% context) column[rows] else rep(missing_value, n)
  }

  data.frame(
    severity = rep(as.character(severity), n),
    rule = rep(as.character(rule), n),
    year = context_value("year", data$.audit_year, NA_integer_),
    school = context_value("school", data$.audit_school, NA_character_),
    criteria = context_value("criteria", data$.audit_criteria, NA_character_),
    judge_number = context_value("judge_number", data$.audit_judge_number, NA_character_),
    judge_name = context_value("judge_name", data$.audit_judge_name, NA_character_),
    found = rep_len(as.character(found), n),
    description = rep(as.character(description), n),
    stringsAsFactors = FALSE
  )
}

# Converte uma lista de registros (listas nomeadas com os campos do achado)
# em tabela de achados. Evita acumular data frames de uma linha em laços.
records_to_findings <- function(records) {
  if (length(records) == 0) {
    return(empty_audit_findings())
  }

  field <- function(name) {
    vapply(records, function(record) {
      value <- record[[name]]
      if (is.null(value) || length(value) == 0) NA_character_ else as.character(value[[1]])
    }, character(1))
  }

  data.frame(
    severity = field("severity"),
    rule = field("rule"),
    year = suppressWarnings(as.integer(field("year"))),
    school = field("school"),
    criteria = field("criteria"),
    judge_number = field("judge_number"),
    judge_name = field("judge_name"),
    found = field("found"),
    description = field("description"),
    stringsAsFactors = FALSE
  )
}

# Junta tabelas de achados preservando o esquema padrão.
bind_audit_findings <- function(...) {
  pieces <- Filter(function(x) is.data.frame(x) && nrow(x) > 0, list(...))

  if (length(pieces) == 0) {
    return(empty_audit_findings())
  }

  columns <- names(empty_audit_findings())
  pieces <- lapply(pieces, function(x) {
    for (column in setdiff(columns, names(x))) {
      x[[column]] <- NA
    }
    x[columns]
  })

  result <- do.call(rbind, pieces)
  rownames(result) <- NULL
  result
}

# Filtra achados por ano, severidade, regra e escola. NULL, "Todos" e "Todas"
# não filtram. Valores ausentes nunca casam com um filtro ativo.
filter_findings <- function(
  findings,
  year = NULL,
  severity = NULL,
  rule = NULL,
  school = NULL
) {
  keep <- rep(TRUE, nrow(findings))

  apply_filter <- function(column, value, convert = identity) {
    if (is.null(value) || length(value) != 1 || value %in% c("Todos", "Todas")) {
      return(invisible(NULL))
    }
    keep <<- keep & findings[[column]] %in% suppressWarnings(convert(value))
  }

  apply_filter("year", year, as.integer)
  apply_filter("severity", severity)
  apply_filter("rule", rule)
  apply_filter("school", school)

  findings[keep, , drop = FALSE]
}

# Converte notas para número sem alterar a tabela de origem; o que não
# converte vira NA.
to_numeric_score <- function(x) {
  if (is.numeric(x)) {
    return(as.numeric(x))
  }

  suppressWarnings(as.numeric(as.character(x)))
}

# Minúsculas, sem espaços nas pontas e sem espaços repetidos.
normalise_audit_key <- function(x) {
  x <- trimws(tolower(as.character(x)))
  gsub("[[:space:]]+", " ", x)
}

# Mantém apenas valores não ausentes e não vazios.
present_values <- function(x) {
  x[!is.na(x) & nzchar(as.character(x))]
}

n_distinct_present <- function(x) {
  length(unique(present_values(x)))
}

# Data frame vazio com as colunas indicadas.
empty_summary <- function(columns) {
  result <- as.data.frame(stats::setNames(replicate(length(columns), logical(0), simplify = FALSE), columns))
  result[0, , drop = FALSE]
}

# Prepara uma tabela bruta para exibição: converte colunas de classe especial
# (como `glue`, usada em judge_number) para texto. Devolve NULL se vazia.
prepare_raw_table <- function(data) {
  if (!is.data.frame(data) || nrow(data) == 0) {
    return(NULL)
  }

  data <- as.data.frame(data, stringsAsFactors = FALSE)
  special <- vapply(data, function(column) inherits(column, "glue"), logical(1))
  data[special] <- lapply(data[special], as.character)
  data
}
