# Issue inicial — implementar auditoria histórica do dataset

**Título:** Implementar auditoria histórica do dataset do Carnaval

## Contexto

A documentação do pacote `carnaval` indica que a base contém dados de quase todos os anos desde 1968, mas não enumera explicitamente todas as lacunas. Além da cobertura por ano, é necessário investigar possíveis perdas pontuais de notas, jurados e quesitos dentro dos anos que possuem registros.

## Objetivo

Desenvolver uma aplicação independente em R/Shiny para auditar a cobertura e a integridade dos dados do Grupo Especial, utilizando os getters públicos do pacote `carnaval`, inicialmente no intervalo de 1968 a 2018.

## Escopo

- Implementar aplicação Shiny independente na raiz do repositório.
- Consultar os dados utilizando `carnaval::get_scores()` uma vez para o vetor de anos selecionado.
- Produzir uma linha de cobertura para cada ano solicitado, inclusive anos sem registros.
- Distinguir ausência de registros de falha na consulta.
- Identificar notas nulas, não numéricas e não finitas.
- Detectar chaves duplicadas.
- Sinalizar possíveis lacunas de escola/quesito/jurado, sem presumir regras históricas universais.
- Consultar opcionalmente `get_parades()` e `get_remarks()` como fontes auxiliares.
- Gerar CSVs e relatório Markdown.
- Criar testes automatizados com fixtures artificiais, sem rede.

## Fora do escopo

- Corrigir, excluir ou imputar notas.
- Alterar o pacote original `carnaval` ou qualquer `.RDS` publicado.
- Implementar scraping ou extração por IA.
- Desenvolver o pipeline futuro de incorporação de novos anos.
- Desenvolver análises preditivas ou a aplicação Python.

## Arquivos previstos

- `app.R`
- `R/`
- `tests/testthat/`
- `docs/`
- `dev/auditoria/`

## Critérios de aceite

- [ ] O intervalo padrão 1968–2018 é avaliado.
- [ ] A cobertura possui exatamente uma linha por ano solicitado.
- [ ] Anos sem registros são identificados sem serem confundidos com falha de consulta.
- [ ] Notas nulas e valores não numéricos são localizados individualmente.
- [ ] Duplicidades são detectadas sem remoção.
- [ ] Lacunas estruturais são apresentadas como suspeitas para conferência.
- [ ] A variação histórica no número de escolas, quesitos e jurados é respeitada.
- [ ] A aplicação permite exportar os achados.
- [ ] Os testes automatizados passam.
- [ ] A aplicação é executada e conferida com o pacote/release real.
- [ ] Nenhum dado original é alterado.

## Testes

```r
testthat::test_dir("tests/testthat")
shiny::runApp(".")
```

## Label sugerida

`enhancement`

## Riscos e limitações

- Ausência de registros não comprova ausência de desfile.
- Lacunas inferidas podem refletir mudanças nas regras ou no layout histórico.
- A origem efetiva do release deve ser conferida no getter instalado antes de interpretar a proveniência.
