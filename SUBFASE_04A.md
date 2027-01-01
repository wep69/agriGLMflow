# Subfase 04A Arquitetura da análise de deviance

Versão 0.4.0.9001. Origem 0.3.0.9005. Validação dinâmica adiada ao PC local.

## Implementação

A interface `agri_anova(object, ..., type = NULL, test = NULL, component = NULL, language = "en")` conserva o despacho nativo quando `type` é NULL. Com tipo explícito I, II ou III, retorna uma tabela comum com fonte, escopo, componente, graus de liberdade, deviance, deviance média, estatística, gl denominador, P, percentual, teste, estado, motivo e descrição dos termos comparados. Metadados e auditoria ficam nos atributos `agri_anodev` e `audit`.

O adaptador inicial é para GLM stats de posto completo, com intercepto, preditores simples e interações hierárquicas. As hipóteses são formuladas na matriz original. O reajuste conserva a resposta original (inclusive sucessos e falhas), pesos positivos e offsets, verifica a reprodução do ajuste completo e registra falhas de reajuste. Os blocos fixos declarados são mantidos como base em todas as hipóteses de tratamento, não testados. Assim, o tipo I com blocos pode diferir da ordem nativa da fórmula. Tipo II ignora termos superiores que contêm o efeito testado. Tipo III testa restrições de colunas na codificação declarada; com interações exige codificação centrada de fatores suportada e bloqueia interações quantitativas. Percentuais apenas para tipo I, relativos à deviance inicial após ajuste dos blocos, sem interpretação de R².

LR é restrito a Poisson e binomial com dispersão unitária e pesos/trials inteiros. F usa a dispersão estimada de Pearson e gl residual do modelo completo, inclusive nas quase-famílias; em GLM não gaussiano é aproximação. Wald qui-quadrado está inicialmente restrito ao tipo III com dispersão unitária. Não há ajuste de multiplicidade para testes omnibus. Testes não comandam seleção de modelo ou desdobramento.

Motores não implementados retornam estado `not_implemented` ou `blocked` e P ausente no novo caminho. Componentes aleatórios são separados sem teste ordinário na fronteira. A chamada nativa antiga e o workflow padrão permanecem inalterados. Não se afirma que os testes dos demais motores estão implementados.

## Evidência consultada

- R Core, `anova.glm`: https://www.stat.ethz.ch/R-manual/R-patched/RHOME/library/stats/html/anova.glm.html
- R Core, `add1` e `drop1`: https://search.r-project.org/R/refmans/stats/html/add1.html
- Documentação oficial car, `Anova`: https://cran.r-project.org/web/packages/car/refman/car.html

A documentação orienta a interpretação da dispersão, marginalidade e codificação, sem adicionar dependência de car.

## Testes escritos

Seis blocos em `tests/testthat/test-anodev-04a.R`: equivalência sequencial Poisson, tipo II com pesos e offset, tipo III e Wald, quasi-F e binomial agrupada, ANOVA gaussiana com blocos e contrato sem P em motor não implementado. O último usa fixture de despacho e não é uma validação do glmmTMB. Exemplo com três fatores e contagem/proporção em `inst/examples/anodev_04a.R`.

## Limitações

Não executados R, R CMD check, testthat, exemplos e simulações. A verificação estática examina delimitadores, exports, aliases e metadados, não a semântica R. Nenhuma figura produzida. Inferência assintótica, posto de matrizes, tipos II/III, equivalência com motores e calibração em poucos blocos ainda exigem validação local. As notas são bilíngues; nomes das colunas e mensagens técnicas são estáveis em inglês. O gate de separação e admissibilidade do ajuste original é preservado, e os reajustes são triados por convergência, fronteira, avisos e posto. Não há validação formal de separação para cada reajuste. Testes de variância aleatória, LR de modelos mistos, Wald de outros motores, GAMLSS/GAMLSS2 e VGAM ficam nas próximas subfases.
