# Subfase 10B. Multiplicidade entre respostas

Versão 0.10.0.9002, derivada do ZIP 0.10.0.9001. Desenvolvimento estático.

## Implementação

A função `agri_adjust_responses()` recebe o lote e uma lista nomeada de hipóteses que deve ser definida antes de examinar os resultados. Cada hipótese identifica uma resposta, uma origem (`anova` ou `contrast`) e chaves exatas. Anodev requer `source` e `component`; contrastes requerem `contrast` e todas as variáveis `by`. Não há seleção por P nem reaproveitamento de P ajustado. Seletores duplicados são bloqueados e seletores ambíguos ou indisponíveis permanecem no registro. A função não modifica os objetos anteriores, as letras ou os intervalos.

O ajuste padrão é Holm. Bonferroni e Holm controlam FWER sob dependência arbitrária quando os testes marginais são válidos. BY controla FDR sob dependência arbitrária; BH exige independência ou dependência positiva apropriada entre testes. A simples correlação positiva das respostas não estabelece essa condição. A escolha de família/modelo e a validade assintótica dos testes continuam relevantes. Consulte a documentação oficial de `stats::p.adjust()` (https://stat.ethz.ch/R-manual/R-devel/library/stats/html/p.adjust.html).

A política padrão bloqueia a família completa se algum teste planejado não estiver disponível. A política `conservative` mantém o número planejado e usa P=1 apenas internamente para a correção, omitindo P e decisão nas linhas indisponíveis. Essa alternativa é permitida com Holm, Bonferroni e BY, não com BH. O ledger distingue P bruto, P interno e P entre respostas. As decisões utilizam P ajustado estritamente menor que alfa, em conformidade com as funções anteriores. Chamadas distintas não constituem uma única família protegida.

## Validação

Quatro blocos testthat foram escritos para comparação com `stats::p.adjust()`, falhas, seletores e valores de P brutos dos contrastes. O executor `inst/simulation/multiresponse_fdr_10b.R` prevê 30 configurações (5 números de blocos, 3 correlações latentes, 2 configurações de hipóteses), avaliadas por 4 ajustes, totalizando 120 combinações de configuração e método. Simula contagem Poisson e proporção binomial agrupada com cópula gaussiana e blocos fixos. Registra FDP, FWER, falhas, limites incluindo réplicas sem resultado, erro padrão Monte Carlo condicional do FDP e limites binomiais para FWER. A correlação latente não equivale à correlação observada. Os cenários originais permanecem intactos. A calibração completa exige 2000 réplicas por configuração, com a mesma amostra para comparar os quatro ajustes; não foi executada. Não há certificação automática por esse protocolo.

O checker Python original foi executado com PASS (153 arquivos R-like, 91 exports, 337 funções definidas). R e Rscript não disponíveis, portanto nenhum teste R, R CMD check, benchmark numérico ou simulação foi executado. Nenhuma figura foi gerada. Sete gates novos estão pendentes. Os adaptadores atuais são reutilizados sem validação adicional dos motores. Não se ajustam nesta função os P das letras fatoriais, bootstrap, contrastes legados, ou testes de variância; não há correção hierárquica em dois estágios. A consolidação/exportação conjunta será a subfase 10C.
