# Subfase 05D. Encerramento da fase de letras fatoriais

Versão candidata 0.5.0.9004, baseada no ZIP 0.5.0.9003.

## Entregas

- Novos argumentos nomeados `factorial_args` e `anova_args` após `...`, preservando posições dos argumentos existentes. Nenhum P da Anodev aciona ou impede o desdobramento solicitado.
- `factorial_args` requer `factors` e aceita apenas as opções do adaptador existente. `posthoc = FALSE` não cancela uma solicitação explícita. Sem solicitação, `factorial` permanece NULL.
- Resultado integrado com status, solicitação, tabela, famílias, registro de pares, testes, matrizes de pertencimento, alfabetos, metadados e auditoria. Uma falha não remove o modelo ajustado. Sem modelo selecionado, o status é not_run.
- Relatório Markdown com Anodev, médias, letras, famílias e todos os pares planejados. Os valores exploratórios permanecem identificados. O delimitador de símbolos compostos é preservado como entidade Markdown/HTML.
- Quatro blocos de teste escritos, exemplo reprodutível para contagem e binomial agrupada, documentação em português e inglês, cinco gates adicionais (CLD23 a CLD27).

## Restrições

O método de comparação e os alfabetos não foram alterados nesta subfase. A sequência herdada do agriExpFlow foi conferida na fase 05A (commit 1585a1f15d466700966b656fc856719b51073bdb, R/utils.R). A equivalência numérica e a identidade das letras para símbolos compostos permanecem pendentes. Permanecem os bloqueios inferenciais anteriores e as limitações de poucos blocos. Os relatórios não são ainda uma interface de exportação editorial de tabelas, prevista na fase 08.

Nenhuma execução em R, simulação, compilação de vinheta ou figura foi realizada. Os gates da fase 05 continuam pendentes no PC local; esta fase está encerrada apenas para desenvolvimento estático.
