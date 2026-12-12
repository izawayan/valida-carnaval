# Carregamento dos módulos de auditoria ------------------------------------

app_directory <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
project_root <- app_directory

if (!file.exists(file.path(app_directory, "app.R")) ||
    !dir.exists(file.path(app_directory, "R"))) {
  stop(
    "Execute o aplicativo a partir da raiz do repositório carnaval-auditoria.",
    call. = FALSE
  )
}

module_files <- c(
  "audit_utils.R",
  "fetch_data.R",
  "audit_coverage.R",
  "audit_integrity.R",
  "audit_comparison.R",
  "audit_report.R"
)

for (module_file in module_files) {
  source(file.path(app_directory, "R", module_file), local = TRUE, encoding = "UTF-8")
}

# Interface -----------------------------------------------------------------

ui <- shiny::fluidPage(
  shiny::titlePanel("Auditoria do dataset histórico — Carnaval do Rio"),
  shiny::sidebarLayout(
    shiny::sidebarPanel(
      shiny::h4("Configuração da auditoria"),
      shiny::sliderInput(
        inputId = "year_range",
        label = "Intervalo de anos",
        min = 1968,
        max = 2018,
        value = c(1968, 2018),
        sep = ""
      ),
      shiny::checkboxInput(
        inputId = "include_related",
        label = "Consultar também parades e remarks",
        value = TRUE
      ),
      shiny::numericInput(
        inputId = "low_volume_ratio",
        label = "Alerta de volume abaixo da mediana (proporção)",
        value = 0.5,
        min = 0.1,
        max = 0.9,
        step = 0.05
      ),
      shiny::actionButton(
        inputId = "run_audit",
        label = "Executar auditoria",
        icon = shiny::icon("play"),
        class = "btn-primary"
      ),
      shiny::hr(),
      shiny::helpText(
        "A consulta principal é feita uma vez para o intervalo selecionado. ",
        "Os testes estruturais são inferidos dentro de cada ano e não presumem ",
        "que as regras históricas tenham sido constantes."
      ),
      shiny::uiOutput("run_status")
    ),
    shiny::mainPanel(
      shiny::tabsetPanel(
        id = "main_tabs",
        shiny::tabPanel(
          title = "Visão geral",
          shiny::br(),
          shiny::fluidRow(
            shiny::column(
              4,
              shiny::wellPanel(
                shiny::h4("Anos solicitados"),
                shiny::h2(shiny::textOutput("kpi_years", inline = TRUE))
              )
            ),
            shiny::column(
              4,
              shiny::wellPanel(
                shiny::h4("Anos com registros"),
                shiny::h2(shiny::textOutput("kpi_years_present", inline = TRUE))
              )
            ),
            shiny::column(
              4,
              shiny::wellPanel(
                shiny::h4("Anos sem registros"),
                shiny::h2(shiny::textOutput("kpi_years_missing", inline = TRUE))
              )
            )
          ),
          shiny::fluidRow(
            shiny::column(
              4,
              shiny::wellPanel(
                shiny::h4("Notas válidas"),
                shiny::h2(shiny::textOutput("kpi_valid_scores", inline = TRUE))
              )
            ),
            shiny::column(
              4,
              shiny::wellPanel(
                shiny::h4("Notas nulas"),
                shiny::h2(shiny::textOutput("kpi_null_scores", inline = TRUE))
              )
            ),
            shiny::column(
              4,
              shiny::wellPanel(
                shiny::h4("Achados"),
                shiny::h2(shiny::textOutput("kpi_findings", inline = TRUE))
              )
            )
          ),
          shiny::h4("Cobertura por ano"),
          shiny::plotOutput("coverage_plot", height = "320px"),
          shiny::h4("Origem e execução"),
          shiny::verbatimTextOutput("metadata_text")
        ),
        shiny::tabPanel(
          title = "Cobertura histórica",
          shiny::br(),
          DT::DTOutput("coverage_table")
        ),
        shiny::tabPanel(
          title = "Integridade das notas",
          shiny::br(),
          shiny::fluidRow(
            shiny::column(3, shiny::selectInput("filter_year", "Ano", choices = "Todos")),
            shiny::column(3, shiny::selectInput("filter_severity", "Severidade", choices = "Todas")),
            shiny::column(3, shiny::selectInput("filter_rule", "Regra", choices = "Todas")),
            shiny::column(3, shiny::selectInput("filter_school", "Escola", choices = "Todas"))
          ),
          DT::DTOutput("findings_table")
        ),
        shiny::tabPanel(
          title = "Por escola",
          shiny::br(),
          shiny::selectInput("selected_school", "Escola", choices = character()),
          shiny::plotOutput("school_plot", height = "320px"),
          DT::DTOutput("school_table")
        ),
        shiny::tabPanel(
          title = "Por quesito",
          shiny::br(),
          shiny::selectInput("selected_criterion", "Quesito", choices = character()),
          shiny::plotOutput("criterion_plot", height = "320px"),
          DT::DTOutput("criterion_table")
        ),
        shiny::tabPanel(
          title = "Matriz de cobertura",
          shiny::br(),
          shiny::p(
            "A matriz contém todas as combinações de escolas e quesitos observados dentro de cada ano. ",
            "Combinações ausentes aparecem com zero registros e também são listadas como achados V03."
          ),
          DT::DTOutput("matrix_table")
        ),
        shiny::tabPanel(
          title = "Observações históricas",
          shiny::br(),
          DT::DTOutput("remarks_table"),
          shiny::h4("Anotações da conferência humana"),
          shiny::textAreaInput(
            inputId = "conference_notes",
            label = "Registre dúvidas, decisões e fontes consultadas",
            value = "",
            rows = 5,
            width = "100%"
          ),
          shiny::actionButton("save_conference_notes", "Salvar anotações desta execução"),
          shiny::textOutput("conference_notes_status"),
          shiny::h4("Avisos da consulta"),
          shiny::verbatimTextOutput("getter_warnings")
        ),
        shiny::tabPanel(
          title = "Consulta de dados brutos",
          shiny::br(),
          shiny::p(
            "Explore as tabelas exatamente como o pacote as devolveu. ",
            "Use os filtros no topo de cada coluna (por exemplo, o nome de uma escola ou um ano)."
          ),
          shiny::radioButtons(
            "raw_source", "Tabela",
            choices = c("Notas (scores)" = "scores", "Desfiles (parades)" = "parades", "Observações (remarks)" = "remarks"),
            inline = TRUE
          ),
          shiny::downloadButton("download_raw", "Baixar linhas filtradas (CSV)"),
          shiny::br(),
          shiny::br(),
          DT::DTOutput("raw_table")
        ),
        shiny::tabPanel(
          title = "Exportação",
          shiny::br(),
          shiny::p("Os arquivos CSV e o relatório também são salvos localmente em dev/auditoria/runs/."),
          shiny::downloadButton("download_coverage", "Baixar cobertura anual"),
          shiny::downloadButton("download_findings", "Baixar achados"),
          shiny::downloadButton("download_schools", "Baixar resumo por escola"),
          shiny::downloadButton("download_criteria", "Baixar resumo por quesito"),
          shiny::downloadButton("download_matrix", "Baixar matriz"),
          shiny::downloadButton("download_report", "Baixar relatório Markdown"),
          shiny::br(),
          shiny::br(),
          shiny::verbatimTextOutput("saved_paths")
        )
      )
    )
  )
)

# Servidor ------------------------------------------------------------------

server <- function(input, output, session) {
  audit_result <- shiny::reactiveVal(NULL)
  saved_paths <- shiny::reactiveVal(NULL)
  conference_notes_status <- shiny::reactiveVal("")
  no_result_notice <- "Execute a auditoria antes de exportar."

  # Devolve o resultado atual ou interrompe a saída com uma mensagem amigável.
  current_result <- function(message = "Execute a auditoria primeiro.") {
    result <- audit_result()
    shiny::validate(shiny::need(!is.null(result), message))
    result
  }

  notify_error <- function(text) {
    shiny::showNotification(text, type = "error", duration = NULL)
  }

  # Verdadeiro quando a consulta de scores funcionou; sem isso, os totais
  # seriam zeros enganosos, e não "sem dados".
  has_scores <- function(result) {
    !is.null(result) && is.null(result$getter_status$scores_error)
  }

  kpi_value <- function(compute) {
    result <- audit_result()
    if (!has_scores(result)) "—" else compute(result)
  }

  shiny::observeEvent(input$run_audit, {
    audit_result(NULL)
    saved_paths(NULL)

    ratio <- input$low_volume_ratio
    if (is.na(ratio) || ratio <= 0 || ratio >= 1) {
      notify_error("A proporção de alerta deve estar entre 0 e 1.")
      return()
    }

    selected_years <- seq.int(input$year_range[1], input$year_range[2])
    error_message <- NULL

    shiny::withProgress(message = "Consultando o pacote carnaval...", value = 0, {
      shiny::incProgress(0.2, detail = "Carregando scores e tabelas auxiliares")
      bundle <- fetch_carnaval_data(
        years = selected_years,
        include_related = isTRUE(input$include_related)
      )

      shiny::incProgress(0.5, detail = "Verificando cobertura e integridade")
      result <- tryCatch(
        run_dataset_audit(
          data_bundle = bundle,
          years = selected_years,
          low_volume_ratio = ratio
        ),
        error = function(error_condition) {
          error_message <<- conditionMessage(error_condition)
          NULL
        }
      )

      if (!is.null(result)) {
        audit_result(result)
        shiny::incProgress(0.3, detail = "Salvando resultados desta execução")
        saved_paths(tryCatch(
          save_audit_run(result, project_root = project_root),
          error = function(error_condition) {
            error_message <<- paste(
              "A auditoria foi concluída, mas os resultados não puderam ser salvos:",
              conditionMessage(error_condition)
            )
            NULL
          }
        ))
      }
    })

    result <- audit_result()
    if (is.null(result)) {
      notify_error(if (is.null(error_message)) "A auditoria não produziu resultado." else error_message)
    } else if (!has_scores(result)) {
      notify_error(paste("A consulta de scores falhou:", result$getter_status$scores_error))
    } else if (!is.null(error_message)) {
      shiny::showNotification(error_message, type = "warning", duration = NULL)
    } else {
      shiny::showNotification(
        "Auditoria concluída. Confira os achados antes de interpretar o dataset.",
        type = "message"
      )
    }
  })

  output$run_status <- shiny::renderUI({
    result <- audit_result()
    if (is.null(result)) {
      return(shiny::tags$em("Aguardando execução."))
    }
    if (!has_scores(result)) {
      return(shiny::tags$div(class = "text-danger", "Falha na consulta principal."))
    }
    shiny::tags$div(class = "text-success", "Última auditoria executada.")
  })

  output$kpi_years <- shiny::renderText({
    result <- audit_result()
    if (is.null(result)) "—" else nrow(result$coverage)
  })
  output$kpi_years_present <- shiny::renderText(kpi_value(function(result) {
    sum(result$coverage$coverage_status %in% c("COM_DADOS", "DADOS_COM_NULOS", "SEM_NOTAS_VALIDAS"))
  }))
  output$kpi_years_missing <- shiny::renderText(kpi_value(function(result) {
    sum(result$coverage$coverage_status == "SEM_REGISTROS")
  }))
  output$kpi_valid_scores <- shiny::renderText(kpi_value(function(result) {
    sum(result$coverage$n_valid_scores, na.rm = TRUE)
  }))
  output$kpi_null_scores <- shiny::renderText(kpi_value(function(result) {
    sum(
      result$coverage$n_null_scores,
      result$coverage$n_invalid_numeric,
      result$coverage$n_unparseable_scores,
      na.rm = TRUE
    )
  }))
  output$kpi_findings <- shiny::renderText({
    result <- audit_result()
    if (is.null(result)) "—" else nrow(result$findings)
  })

  output$coverage_plot <- shiny::renderPlot({
    result <- current_result("Execute a auditoria para visualizar a cobertura.")
    plot_data <- result$coverage[!is.na(result$coverage$n_rows), , drop = FALSE]
    shiny::validate(shiny::need(nrow(plot_data) > 0, "Não há contagens disponíveis para o gráfico."))

    ggplot2::ggplot(
      plot_data,
      ggplot2::aes(x = factor(year), y = n_rows, fill = coverage_status)
    ) +
      ggplot2::geom_col() +
      ggplot2::labs(x = "Ano", y = "Registros", fill = "Situação") +
      ggplot2::theme_minimal() +
      ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 90, hjust = 1))
  })

  output$metadata_text <- shiny::renderText({
    result <- current_result("Execute a auditoria para consultar os metadados.")
    paste(utils::capture.output(utils::str(result$metadata)), collapse = "\n")
  })

  output$coverage_table <- DT::renderDT({
    DT::datatable(
      current_result()$coverage,
      rownames = FALSE, filter = "top", options = list(pageLength = 25, scrollX = TRUE)
    )
  })

  # Atualiza as opções dos filtros e seletores a cada nova auditoria.
  shiny::observe({
    result <- audit_result()
    if (is.null(result)) return()
    findings <- result$findings

    shiny::updateSelectInput(
      session, "filter_year",
      choices = c("Todos", sort(unique(stats::na.omit(findings$year))))
    )
    shiny::updateSelectInput(session, "filter_severity", choices = c("Todas", sort(unique(findings$severity))))
    shiny::updateSelectInput(session, "filter_rule", choices = c("Todas", sort(unique(findings$rule))))
    shiny::updateSelectInput(
      session, "filter_school",
      choices = c("Todas", sort(unique(stats::na.omit(findings$school))))
    )
    shiny::updateSelectInput(
      session, "selected_school",
      choices = sort(unique(stats::na.omit(result$school_summary$school)))
    )
    shiny::updateSelectInput(
      session, "selected_criterion",
      choices = sort(unique(stats::na.omit(result$criteria_summary$criteria)))
    )
  })

  output$findings_table <- DT::renderDT({
    findings <- filter_findings(
      current_result()$findings,
      year = input$filter_year,
      severity = input$filter_severity,
      rule = input$filter_rule,
      school = input$filter_school
    )
    DT::datatable(findings, rownames = FALSE, options = list(pageLength = 25, scrollX = TRUE))
  })

  # Linhas de um resumo restritas ao item selecionado (escola ou quesito).
  selected_rows <- function(summary_data, column, selected) {
    if (is.null(selected) || !nzchar(selected)) {
      return(summary_data)
    }
    summary_data[summary_data[[column]] %in% selected, , drop = FALSE]
  }

  output$school_plot <- shiny::renderPlot({
    result <- current_result()
    shiny::validate(shiny::need(
      !is.null(input$selected_school) && nzchar(input$selected_school),
      "Nenhuma escola disponível."
    ))
    plot_data <- selected_rows(result$school_summary, "school", input$selected_school)
    shiny::validate(shiny::need(nrow(plot_data) > 0, "Sem registros para esta escola."))

    ggplot2::ggplot(plot_data, ggplot2::aes(x = factor(year), y = n_rows)) +
      ggplot2::geom_col() +
      ggplot2::labs(x = "Ano", y = "Quantidade de notas", title = input$selected_school) +
      ggplot2::theme_minimal()
  })

  output$school_table <- DT::renderDT({
    selected <- selected_rows(current_result()$school_summary, "school", input$selected_school)
    DT::datatable(selected, rownames = FALSE, options = list(pageLength = 15, scrollX = TRUE))
  })

  output$criterion_plot <- shiny::renderPlot({
    result <- current_result()
    shiny::validate(shiny::need(
      !is.null(input$selected_criterion) && nzchar(input$selected_criterion),
      "Nenhum quesito disponível."
    ))
    plot_data <- selected_rows(result$criteria_summary, "criteria", input$selected_criterion)
    shiny::validate(shiny::need(nrow(plot_data) > 0, "Sem registros para este quesito."))

    ggplot2::ggplot(plot_data, ggplot2::aes(x = factor(year), y = n_rows)) +
      ggplot2::geom_col() +
      ggplot2::labs(x = "Ano", y = "Quantidade de notas", title = input$selected_criterion) +
      ggplot2::theme_minimal()
  })

  output$criterion_table <- DT::renderDT({
    selected <- selected_rows(current_result()$criteria_summary, "criteria", input$selected_criterion)
    DT::datatable(selected, rownames = FALSE, options = list(pageLength = 15, scrollX = TRUE))
  })

  output$matrix_table <- DT::renderDT({
    DT::datatable(
      current_result()$audit_matrix,
      rownames = FALSE, filter = "top", options = list(pageLength = 25, scrollX = TRUE)
    )
  })

  output$remarks_table <- DT::renderDT({
    result <- current_result()
    if (is.null(result$remarks)) {
      return(DT::datatable(data.frame(message = "get_remarks() não retornou dados."), rownames = FALSE))
    }
    DT::datatable(result$remarks, rownames = FALSE, filter = "top", options = list(pageLength = 20, scrollX = TRUE))
  })

  # Tabela bruta escolhida, pronta para exibição; NULL se não houver dados.
  raw_data <- function() {
    result <- current_result("Execute a auditoria primeiro para carregar os dados.")
    prepare_raw_table(result[[input$raw_source]])
  }

  output$raw_table <- DT::renderDT({
    data <- raw_data()
    if (is.null(data)) {
      return(DT::datatable(data.frame(Aviso = "Esta tabela não retornou dados."), rownames = FALSE))
    }
    DT::datatable(data, rownames = FALSE, filter = "top", options = list(pageLength = 25, scrollX = TRUE))
  })

  output$download_raw <- shiny::downloadHandler(
    filename = function() paste0("dados_brutos_", input$raw_source, ".csv"),
    content = function(file) {
      data <- if (is.null(audit_result())) NULL else raw_data()
      if (is.null(data)) {
        writeLines(no_result_notice, file)
        return(invisible(NULL))
      }
      rows <- input$raw_table_rows_all
      if (!is.null(rows)) data <- data[rows, , drop = FALSE]
      utils::write.csv(data, file, row.names = FALSE, na = "", fileEncoding = "UTF-8")
    }
  )

  output$getter_warnings <- shiny::renderText({
    status <- current_result()$getter_status
    messages <- c(
      unlist(status[c("scores_warnings", "parades_warnings", "remarks_warnings")], use.names = FALSE),
      unlist(status[c("parades_error", "remarks_error")], use.names = FALSE)
    )
    paste(messages, collapse = "\n")
  })

  output$saved_paths <- shiny::renderText({
    paths <- saved_paths()
    shiny::validate(shiny::need(!is.null(paths), "Nenhuma execução foi salva ainda."))
    paste(unlist(paths), collapse = "\n")
  })

  shiny::observeEvent(input$save_conference_notes, {
    paths <- saved_paths()
    if (is.null(paths) || is.null(paths$run_dir)) {
      conference_notes_status("Execute uma auditoria antes de salvar anotações.")
      return()
    }

    now <- Sys.time()
    note_path <- file.path(
      paths$run_dir,
      paste0("conference_notes_", format(now, "%Y%m%d_%H%M%S", tz = "UTC"), ".md")
    )
    note_lines <- c(
      "# Anotações da conferência humana",
      "",
      paste0("Data (UTC): ", format(now, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")),
      "",
      if (is.null(input$conference_notes) || !nzchar(input$conference_notes)) {
        "Nenhuma anotação registrada."
      } else {
        input$conference_notes
      }
    )
    writeLines(enc2utf8(note_lines), note_path, useBytes = TRUE)
    conference_notes_status(paste("Anotações salvas em:", note_path))
  })

  output$conference_notes_status <- shiny::renderText(conference_notes_status())

  # Downloads: sem resultado, o arquivo traz um aviso em vez de falhar.
  register_download <- function(output_id, data_name, field) {
    output[[output_id]] <- shiny::downloadHandler(
      filename = function() paste0(data_name, ".csv"),
      content = function(file) {
        result <- audit_result()
        if (is.null(result)) {
          writeLines(no_result_notice, file)
          return(invisible(NULL))
        }
        utils::write.csv(result[[field]], file, row.names = FALSE, na = "", fileEncoding = "UTF-8")
      }
    )
  }

  register_download("download_coverage", "cobertura_anual", "coverage")
  register_download("download_findings", "achados_integridade", "findings")
  register_download("download_schools", "resumo_escolas", "school_summary")
  register_download("download_criteria", "resumo_quesitos", "criteria_summary")
  register_download("download_matrix", "matriz_ano_escola_quesito", "audit_matrix")

  output$download_report <- shiny::downloadHandler(
    filename = function() "relatorio_auditoria.md",
    content = function(file) {
      result <- audit_result()
      lines <- if (is.null(result)) no_result_notice else build_audit_report(result)
      writeLines(enc2utf8(lines), file, useBytes = TRUE)
    }
  )
}

shiny::shinyApp(ui = ui, server = server)