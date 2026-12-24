# Handoff: define prepare_raw_table para a aba de dados brutos

## 1. Branch

`fix/prepare-raw-table`

## 2. Issue

| Issue | Título | Critério de aceite atendido |
|---|---|---|
| #2 | Corrigir erro na aba "Consulta de dados brutos" (função prepare_raw_table ausente) | Aba abre sem erro: confirmado no app. Teste unitário de `prepare_raw_table()` adicionado. `testthat::test_dir` passando: 118 PASS. |

Relacionada a #1 (auditoria histórica e consulta de dados).

## 3. Commit

```text
fix(audit): define prepare_raw_table para a aba de dados brutos

A aba "Consulta de dados brutos" chamava prepare_raw_table(), mas a
função não estava definida em nenhum arquivo, então o app falhava ao
abrir a aba. Os testes não cobriam a aba.

A função converte colunas de classe glue (usada em judge_number pelo
pacote) para texto e retorna NULL para tabelas vazias ou NULL, caso que
a aba já trata com aviso. Inclui teste unitário.

Closes #2
```

## 4. Pull Request

**Título:** fix(audit): define prepare_raw_table para a aba de dados brutos

**Contexto:** a aba "Consulta de dados brutos" dependia de `prepare_raw_table()`, que não existia no projeto. O erro não aparecia nos testes porque nenhum teste cobria a aba.

**O que mudou:**
- `R/audit_utils.R`: nova função `prepare_raw_table(data)`. Converte colunas `glue` para caractere e devolve `NULL` para `NULL` ou tabela sem linhas.
- `tests/testthat/test-audit-pipeline.R`: novo teste "prepare_raw_table converte glue para texto e trata tabelas vazias".

**Como validar:**
1. `testthat::test_dir("tests/testthat")`
2. `shiny::runApp(".")` e abrir a aba "Consulta de dados brutos".

**Riscos e pendências:** a aba só é coberta pelo teste unitário da função, não por teste de interface. Conferência da aba feita manualmente.

## 5. Passos no GitHub

```bash
git switch main
git pull origin main
git switch -c fix/prepare-raw-table
git add R/audit_utils.R tests/testthat/test-audit-pipeline.R
git diff --cached
git commit
git push -u origin fix/prepare-raw-table
```

1. Abrir Pull Request para `main`.
2. Aguardar e conferir o CI.
3. Fazer **Squash and merge** somente após aprovação.
4. Excluir a branch.
5. Atualizar a `main` local.

## 6. Testes executados

| Comando | Resultado |
|---|---|
| `testthat::test_dir("tests/testthat")` | `[ FAIL 0 \| WARN 0 \| SKIP 0 \| PASS 118 ]` (audit-dataset 27, audit-pipeline 57, audit-rules 34). Executado em Windows com R 4.6.2. |
| `shiny::runApp(".")` + aba "Consulta de dados brutos" | Aba abre sem erro. Conferido manualmente no app em Windows. |

Não declarar aprovação sem execução real.