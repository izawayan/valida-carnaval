# Modelo de handoff — carnaval-auditoria

# Handoff: <título da alteração>

## 1. Branch

`<feature/... | fix/... | docs/... | test/...>`

## 2. Issue

| Issue | Título | Critério de aceite atendido |
|---|---|---|
| #N | ... | ... |

## 3. Commit

```text
<tipo>(<escopo>): <resumo no imperativo, até 72 caracteres>

<corpo explicando o que mudou e por quê>

Closes #N
```

## 4. Pull Request

**Título:** igual ao título do commit.

**Contexto:** ...

**O que mudou:** ...

**Como validar:** comandos efetivamente executados.

**Riscos e pendências:** ...

## 5. Passos no GitHub

```bash
git switch main
git pull origin main
git switch -c <branch>
git add <arquivos>
git diff --cached
git commit
git push -u origin <branch>
```

1. Abrir Pull Request para `main`.
2. Aguardar e conferir o CI.
3. Fazer **Squash and merge** somente após aprovação.
4. Excluir a branch.
5. Atualizar a `main` local.

## 6. Testes executados

| Comando | Resultado |
|---|---|
| ... | ... |

Registrar também testes não executados e a justificativa. Nunca declarar aprovação sem execução real.
