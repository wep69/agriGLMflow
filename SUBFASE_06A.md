# Subfase 06A. Contrastes planejados e multiplicidade

Versão candidata 0.6.0.9001, baseada no ZIP 0.5.0.9004. Desenvolvimento sem execução em R, conforme orientação de validação final no PC local.

## Alterações

- Nova função `agri_planned_contrasts()` para uma família não agrupada de um fator de tratamento, usando a matriz de covariância do modelo original. Adaptadores iniciais: stats, brglm2, lme4, glmmTMB (componente condicional) e betareg.
- Coeficientes finitos, não nulos e de soma zero, alinhados pelos nomes dos níveis. Vetores posicionais permanecem permitidos com ordem registrada. Verificação de níveis observados no model frame.
- Ajustes Holm (padrão), Bonferroni, BH, BY, Sidak e nenhum ajuste. Tukey e Dunnett são inadequados para contrastes genéricos e rejeitados. BH exige dependência apropriada; BY permite dependência arbitrária; Sidak exige justificativa de dependência. Nenhum ajuste é escolhido pela ortogonalidade ou pela Anodev.
- Matriz de cossenos dos coeficientes, posto dos contrastes e correlação das estimativas. Ortogonalidade algébrica não implica independência dos testes. Intervalos pontuais e decisões ajustadas são distintos. Resultados incompletos não geram P ajustados nem decisões.
- `agri_contrasts()` encaminha listas nomeadas à nova interface. Ajuste Tukey explícito com métodos não pareados passa a ser rejeitado; Dunnett sem ajuste explícito preserva a aproximação dunnettx anterior. Métodos não pareados genéricos sem ajuste explícito passam a usar Holm com aviso. Listas agrupadas anteriormente encaminhadas ao backend ficam temporariamente bloqueadas. Outros caminhos antigos de inferência ainda exigem revisão na próxima subfase.
- Rd, roxygen, NEWS, vinheta com notas em português e inglês, exemplos de contagem e binomial agrupada, quatro blocos de testes e oito gates locais.

## Verificação e limitações

Checker Python original executado com aprovação, 115 arquivos R-like, 271 funções, 71 exports, 88 aliases Rd, 18 datasets, 23 vinhetas. O checker verifica estrutura lexical e registros, não interpreta a semântica de R. Nenhum teste R, simulação, compilação ou R CMD check executado. Os testes de referência escritos contemplam validação dos coeficientes, ajustes, Poisson e binomial agrupada. Testes numéricos mistos, famílias incompletas reais, inferência simultânea, contrastes agrupados e revisão dos caminhos VGAM e GLMMadaptive ficam pendentes. Nenhuma figura produzida. Não houve alteração no GitHub.

Fontes oficiais consultadas: https://rvlenth.github.io/emmeans/reference/contrast.html ; https://rvlenth.github.io/emmeans/reference/summary.emmGrid.html ; https://rvlenth.github.io/emmeans/reference/emmc-functions.html ; https://stat.ethz.ch/R-manual/R-devel/RHOME/library/stats/html/p.adjust.html .

## Próxima subfase

06B. Consolidação dos testes de Tukey, Dunnett, comparações pareadas e ajustes simultâneos. Revisão do escopo das famílias agrupadas, métodos FWER/FDR e coerência entre intervalos, estimandos e testes.
