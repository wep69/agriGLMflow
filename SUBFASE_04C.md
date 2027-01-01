# Subfase 04C

Versão de origem 0.4.0.9002. Versão candidata 0.4.0.9003.

## Escopo implementado

- GAMLSS e gamlss2 com seis famílias regulares fixas (NO, GA, LOGNO, NBI, NBII, BE), LR tipos I e II por mu ou sigma e Wald tipo III por covariância conjunta, condicionados à conferência de esquema e identificabilidade.
- VGAM fixo para categorias individuais (multinomial, cumulative, acat, cratio, sratio), LR I/II e Wald III de hipóteses conjuntas. Reconstrução e verificação do espaço das restrições; não são testes de probabilidades individuais.
- ordinal CLM simples e betareg beta ordinário ML de precisão constante: LR I/II e Wald III do preditor condicional.
- Comparação de log-verossimilhanças no mesmo motor, com checagem de densidades/probabilidades observadas, número inteiro de parâmetros, espaços aninhados, estruturas de nuisance e blocos fixos declarados. Reajuste do modelo original deve reproduzir a verossimilhança para LR. Não se selecionam modelos por P ou GAIC.
- Saídas padronizadas, notas em português e inglês e registro das hipóteses bloqueadas. Sem percentuais de deviance para estes motores. API de 68 funções exportadas preservada.

## Limitações e decisões

A cobertura dos oito parâmetros/famílias distribucionais da Fase 03 não implica validade de LR ou Wald. BEINF, BCPE, nu e tau nessas famílias, CLMM, modelos de escala/nominal de ordinal, beta de suporte estendido, precisão variável em betareg, composições, contagens agrupadas e suavizadores VGAM, fórmulas de restrição personalizadas, pesos, offsets e estruturas aleatórias distribucionais continuam fora do adaptador explícito. Não há substituição silenciosa de testes nem de motores. A correspondência de nomes das covariâncias e a reconstrução das matrizes podem bloquear até configurações pretendidas se a versão instalada não expuser os metadados exigidos. Os critérios de posto e tolerâncias são verificações de engenharia e não provam calibração inferencial. Não foram executados R, Rscript, R CMD check, testthat, exemplos ou simulações. Nenhuma figura foi produzida.

## Referências técnicas consultadas

- https://gamlss-dev.github.io/gamlss2/man/logLik.gamlss2.html
- https://gamlss-dev.github.io/gamlss2/man/vcov.gamlss2.html
- https://cran.r-project.org/web/packages/gamlss/refman/gamlss.html
- https://rdrr.io/cran/gamlss/src/R/vcov-gamlss.R
- https://search.r-project.org/CRAN/refmans/VGAM/html/constraints.html
- https://search.r-project.org/CRAN/refmans/VGAM/html/model.matrixvlm.html
- https://search.r-project.org/CRAN/refmans/ordinal/html/clm.html
- https://search.r-project.org/CRAN/refmans/betareg/html/betareg.html

## Evidências estáticas

R-like files checked: 100
Exports checked: 68
Functions defined in R/: 247
Rd aliases: 85
Datasets: 18
Vignettes: 23

STATIC CHECK: PASS

Sete blocos de teste escritos em tests/testthat/test-anodev-04c.R, não executados. Exemplo em inst/examples/anodev_04c.R.
Arquivos alterados ou adicionados: 18, incluindo este relatório. Removidos: 0.

- .Rbuildignore
- DESCRIPTION
- NEWS.md
- R/anodev-distribution.R
- R/anodev.R
- R/engine-capabilities.R
- R/fit-admissibility.R
- R/fit-model.R
- R/inference.R
- agriGLMflow_static_validation.txt
- inst/examples/anodev_04c.R
- inst/metadata/anodev_protocol_04C.csv
- man/inference.Rd
- tests/testthat/test-anodev-04c.R
- vignettes/pt-04-vgam.Rmd
- vignettes/v07-gamlss.Rmd
- vignettes/v18-vgam.Rmd
- SUBFASE_04C.md

Próxima subfase 04D: componentes de variância, inferência de fronteira e consolidação dos testes por delineamento.
