# Subfase 06C Integração inferencial

Versão 0.6.0.9003, a partir de 0.6.0.9002. Desenvolvimento estático, sem execução em R.

## Alterações

- `contrast_args` no workflow, optativo e independente da Anodev e de outras famílias; objeto `explicit_contrasts`, com resultado, tabela, metadados e auditoria. Uma solicitação por execução; hipóteses de outras solicitações não compartilham ajuste.
- Registro da solicitação sem modelo, falhas e família incompleta; preservação do ajuste e de outras saídas. Relatório Markdown com tabela completa.
- Bloqueio temporário do bootstrap padronizado legado do GLMMadaptive, que reamostrava o último agrupamento e mudava a população de referência. Predições pontuais exigem alinhamento e finitude. A retomada depende da Fase 09. Não se alterou a função geral agri_bootstrap nesta fase.
- VGAM categórico registra ajuste aplicado e ajuste do intervalo; valores de P não são liberados com sorteios não finitos. O ajuste padrão omitido para Dunnett categórico encaminha explicitamente à aproximação max-t, não a Tukey.
- Contrastes planejados usam hipótese nula zero, teste bilateral e rejeição estrita p < alpha, como as letras e a interface simultânea.
- Cinco blocos de testes novos; exemplo local de fatorial triplo com Poisson e binomial agrupada; oito critérios adicionais em inst/metadata/contrast_workflow_gates_06C.csv, dos quais dois ainda são protocolos de calibração, sem novo executor Monte Carlo nesta subfase.

## Referências operacionais consultadas

- emmeans, Confidence intervals and tests: https://rvlenth.github.io/emmeans/articles/confidence-intervals.html
- emmeans, Summaries, predictions, intervals, and tests: https://rvlenth.github.io/emmeans/reference/summary.emmGrid.html
- GLMMadaptive, Various Methods for Standard Generics: https://drizopoulos.github.io/GLMMadaptive/reference/methods.html

## Limitações

Não há R ou Rscript no ambiente. Testes, cobertura, FWER, FDR e R CMD check não executados. A interface explícita integrada está restrita aos motores escalares elegíveis em agri_simultaneous_contrasts; a inferência VGAM categórica permanece na interface direta. Não se habilitam letras por categoria. O bloqueio do bootstrap padronizado é uma restrição deliberada de comportamento; não há remoção de funções públicas. Nenhuma figura gerada. A Fase 06 está encerrada quanto a esta implementação estática, não quanto à certificação. Gates anteriores continuam pendentes.
