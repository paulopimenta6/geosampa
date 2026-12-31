# Fluxo de desenvolvimento do GeoSampa

A `main` é a referência estável e a única branch permanente deste repositório.
Faça cada implementação em uma branch temporária própria. Nunca faça commits
diretamente na `main`.

## Antes de implementar

1. Confira a branch atual, o estado do Git e os worktrees. Preserve as alterações
   locais e os arquivos não rastreados. Use um worktree separado se necessário.
2. Atualize as referências com `git fetch origin` e compare `main` com
   `origin/main`. Se a `main` local estiver apenas atrasada, atualize-a por
   fast-forward. Se houver commits locais exclusivos, preserve-os e informe a
   divergência antes de prosseguir.
3. Para uma nova tarefa, crie e ative uma branch a partir da `main` sincronizada
   antes de editar arquivos. Ao retomar a mesma tarefa, confira e reutilize a
   branch existente.

Use um nome curto e descritivo, em minúsculas, com palavras separadas por hífens.

| Prefixo | Finalidade |
| --- | --- |
| `feat/` | Nova funcionalidade |
| `fix/` | Correção de erro |
| `docs/` | Documentação |
| `refactor/` | Reestruturação de código |
| `test/` | Testes |
| `chore/` | Manutenção ou configuração |

## Validação e publicação

1. Revise o diff e execute os testes pertinentes à mudança. Para alterações
   exclusivas de documentação ou instruções, revise o texto e registre por que
   a suíte R local foi dispensada.
2. Prepare apenas os arquivos e trechos da tarefa. Confira `git diff --check`,
   `git diff --cached --check` e o conteúdo de `git diff --cached` antes do commit.
3. Após validar, faça o commit e publique a branch em `origin`. Abra um PR em
   rascunho para `main` ou atualize o PR existente da tarefa. Descreva o problema,
   a solução, as verificações e as limitações.
4. Informe ao usuário o hash do commit, o link do PR, os resultados das
   verificações e o estado do CI. Aguarde autorização explícita para o merge.

## Após o merge autorizado

Confirme no GitHub que o PR foi incorporado à `main`. Volte à `main` e
sincronize-a por fast-forward. Remova a branch temporária local e remota se
ainda existir e não tiver recebido trabalho adicional. Se houver alterações
pendentes ou commits posteriores ao PR, preserve-os e informe o usuário.
Confira ao final que `main` e `origin/main` estão sincronizadas.
