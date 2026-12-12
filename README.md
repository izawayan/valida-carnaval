# Carnaval — auditoria do dataset histórico

Aplicação independente em R/Shiny para examinar a cobertura e a integridade do dataset histórico de notas do Grupo Especial do Rio de Janeiro disponibilizado pelo pacote `carnaval`.

Este repositório contém **somente a ferramenta de auditoria**. Ele não é o fork do pacote `carnaval` e não implementa o pipeline futuro de extração, validação e publicação de novos anos.

## Objetivo desta etapa

Auditar inicialmente os anos de 1968 a 2018 para responder:

1. Quais anos possuem registros de notas?
2. Quais anos não possuem nenhuma linha no dataset?
3. Em quais anos existem notas nulas ou não numéricas?
4. Há lacunas pontuais de escola, quesito ou posição de jurado?
5. Há chaves duplicadas ou diferenças entre `scores` e as tabelas auxiliares?

A consulta de `scores` é realizada uma única vez para o vetor de anos selecionado. As verificações seguintes são locais.

## O que a aplicação verifica

- Cobertura anual, com uma linha por ano solicitado.
- Situações `COM_DADOS`, `DADOS_COM_NULOS`, `SEM_NOTAS_VALIDAS`, `SEM_REGISTROS` e `ERRO_CONSULTA`.
- Notas nulas, não numéricas ou não finitas.
- Campos identificadores ausentes e nomes de jurados não informados.
- Duplicidade da chave `(school, year, criteria, judge_number)`.
- Combinações ausentes de escola/quesito e posições de jurados, inferidas somente dentro do mesmo ano/quesito.
- Resumos por escola e quesito, matriz de cobertura, comparação auxiliar com `get_parades()` e contexto de `get_remarks()`.
- Exportação de CSV e relatório Markdown, com resumo de achados por regra.

## Limitações e cuidados

- `SEM_REGISTROS` significa somente que o getter não retornou linhas para aquele ano. Não comprova que não houve desfile.
- Ausência de quesito ou posição de jurado é uma suspeita inferida. Não é uma regra histórica definitiva.
- O número de escolas, quesitos, jurados e regras de julgamento variou ao longo do período.
- `judge_number` identifica a posição da nota na tabela, não uma pessoa permanente ao longo dos anos.
- `judge_name` ausente é informativo e não recebe a mesma gravidade de uma nota ausente.
- Valores estatisticamente atípicos são alertas para conferência, não erros automáticos.
- Os IDs de regra desta ferramenta (V00 a V10) são próprios da auditoria e **não** coincidem com as regras V01–V13 do plano de validação do pipeline de extração.
- Anos que constam em `get_parades()` mas não têm linhas em `scores` geram um único achado por ano (`V10_ANO_SEM_NOTAS_COM_PARADES`), pois a lacuna já aparece na cobertura anual.
- O relatório Markdown lista no máximo 200 achados; a lista completa está em `achados_integridade.csv`.
- A aplicação não corrige, exclui ou imputa registros; não faz scraping nem utiliza IA.

## Requisitos

- R >= 4.1.
- Pacote `carnaval` instalado.
- Pacotes `shiny`, `DT`, `ggplot2` e `testthat`.

Instale as dependências da aplicação:

```r
install.packages(c("shiny", "DT", "ggplot2", "testthat"))
```

Instale o pacote de dados original, caso ainda não esteja disponível:

```r
install.packages("remotes")
remotes::install_github("IcaroBernardes/carnaval")
```

> A versão do pacote e a URL do arquivo de dados são registradas a cada execução. A URL é extraída do código de `release_download()` instalado: no pacote `carnaval` 0.1.0 ela está escrita diretamente na função (`.../releases/download/data_releases/{arquivo}.RDS`). Se a URL não puder ser extraída (por exemplo, em um fork que a leia de uma opção), o relatório marca a origem como não verificada e é preciso conferir `release_download()` manualmente.

## Executar a aplicação

Abra um terminal R na raiz deste repositório e execute:

```r
shiny::runApp(".")
```

Na interface, mantenha 1968–2018 selecionado e clique em **Executar auditoria**. A consulta remota acontece somente após esse clique.

## Executar os testes

Na raiz do repositório:

```r
testthat::test_dir("tests/testthat")
```

Os testes usam fixtures artificiais e não chamam a rede nem os getters reais do pacote.

## Resultados locais

Cada execução é salva em uma pasta nova em:

```text
dev/auditoria/runs/AAAA-MM-DD_HHMMSS/
```

A pasta contém cobertura anual, achados, resumos, matriz, relatório Markdown, metadados e snapshots dos dados consultados quando disponíveis. O diretório está ignorado pelo Git para evitar que grandes arquivos de execução sejam publicados por acidente.

## Estrutura

```text
carnaval-auditoria/
├── app.R
├── R/
├── tests/testthat/
├── docs/
└── dev/auditoria/
```

## Fluxo de contribuição

Este repositório segue trunk-based development, sem branch `develop`: `main` protegida, branches curtas, Conventional Commits, um Pull Request por issue e merge por **Squash and merge**. Consulte [`docs/GITHUB_PRIMEIROS_PASSOS.md`](docs/GITHUB_PRIMEIROS_PASSOS.md) antes da primeira publicação. O modelo de handoff fica em `dev/handoff/MODELO.md`.
