# Subfase 09B. Intervalos bootstrap e incerteza dos estimandos

Versão de origem 0.9.0.9001. Candidata 0.9.0.9002. A implementação foi realizada sobre o ZIP anterior e não representa validação em R.

## Implementação

- Nova função `agri_bootstrap_intervals()` para intervalos pontuais percentil e BCa a partir de réplicas existentes de coeficientes ou predições.
- Médias de predições em referência fixa, por pesos não negativos de soma unitária, e contrastes de soma zero, razões de médias positivas e odds ratios de probabilidades médias interiores. Identificadores explícitos evitam associações por ordem de entrada. Estes estimandos não são necessariamente equivalentes aos contrastes na escala do link do emmeans.
- Jackknife por bloco aleatório independente completo ou por linha independente em um único estrato. Pelo menos dez unidades de exclusão e todos os reajustes admissíveis. BCa paramétrico e multiestrato não implementados. Não há troca silenciosa para percentil.
- Correção de viés via proporção estrita de réplicas inferiores à estimativa original e aceleração via jackknife. Quantis tipo 6, distintos da interpolação normal do boot.ci. Distribuições degeneradas, aceleração indefinida, transformação singular ou caudas insuficientes bloqueiam limites. Pelo menos dez réplicas esperadas em cada cauda, com resultados abaixo de mil réplicas solicitadas classificados como preliminares.
- Percentil exige no mínimo 95% de réplicas conjuntas válidas; BCa exige todas. Falha de qualquer funcional invalida a réplica para o conjunto especificado. Registro de falhas e limites indisponíveis. Os critérios são conservadores e ainda não calibrados.
- Integração às tabelas de publicação por atributos registrados, incluindo os ledgers. Nenhum teste de hipótese, letra ou correção simultânea é inferido dos intervalos.

## Referências de implementação

- Manual oficial do pacote boot, seção boot.ci: https://cran.rstudio.org/web/packages/boot/refman/boot.html
- ClusterBootstrap, artigo metodológico sobre GLM hierárquicos e jackknife por conglomerado: https://doi.org/10.3758/s13428-019-01252-y

## Validação e pendências

Cinco blocos testthat escritos, incluindo comparação com boot.ci, cálculo direto das transformações e bloqueios. Exemplo de contagem e proporção binomial agrupada em DBC fixo em `inst/examples/bootstrap_intervals_09B.R`. Executor prospectivo de dez configurações de cobertura (duas famílias por cinco números de blocos) em `inst/simulation/bootstrap_coverage_09b.R`, sem alterar os cenários congelados. Registra cobertura entre réplicas válidas, limites considerando falhas, intervalo Monte Carlo e status preliminar ou inconclusivo. Essa grade contempla apenas o percentil em DBC fixo. O custo do estudo aninhado pode ser elevado.

A integração direta de bootstrap em `agri_means()` e `agri_contrasts()`, o BCa multiestrato e paramétrico, os motores distribucionais, VGAM e GLMMadaptive e a calibração dos modelos mistos permanecem pendentes. Os efeitos aleatórios nas predições dos motores mistos são iguais a zero, não marginalização populacional. Nenhum R ou Rscript disponível; nenhum teste R, exemplo ou simulação executado. Não foram geradas figuras. Os skills científicos personalizados não estavam disponíveis no catálogo consultado anteriormente; procedimentos realizados manualmente.

## Evidência estática

```text
R-like files checked: 138
Exports checked: 85
Functions defined in R/: 319
Rd aliases: 102
Datasets: 18
Vignettes: 23

STATIC CHECK: PASS
```

Arquivos alterados ou adicionados: 17. Removidos: 0.

- `.Rbuildignore`
- `DESCRIPTION`
- `NAMESPACE`
- `NEWS.md`
- `R/bootstrap-intervals.R`
- `R/publication-tables.R`
- `SUBFASE_09B.md`
- `VALIDATION.md`
- `agriGLMflow_static_validation.txt`
- `inst/examples/bootstrap_intervals_09B.R`
- `inst/metadata/bootstrap_gates_09B.csv`
- `inst/simulation/bootstrap_coverage_09b.R`
- `man/agri_bootstrap_intervals.Rd`
- `man/resampling.Rd`
- `tests/testthat/test-bootstrap-intervals-09b.R`
- `vignettes/pt-01-introducao.Rmd`
- `vignettes/v15-simulation-power.Rmd`
