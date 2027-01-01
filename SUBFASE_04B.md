# Subfase 04B Anodev para modelos mistos

Versão 0.4.0.9002. Origem 0.4.0.9001. Desenvolvimento estático, sem certificação em R.

## Implementação

Novo módulo `R/anodev-mixed.R`, conectado à interface explícita de `agri_anova()`. O contrato para stats GLM e a chamada nativa sem `type` foram preservados. Para glmmTMB, lme4 e GLMMadaptive, os tipos I e II usam LR de efeitos fixos no componente condicional, sob ML, e o tipo III usa Wald assintótico da restrição de coeficientes. O tipo III para glmmTMB também abrange os componentes zero e dispersion, desde que estimados e de posto completo. Não há troca automática de motor, família ou teste diante de uma falha.

LR reconstitui fórmulas com blocos fixos declarados, termos aleatórios originais e offsets da fórmula, usa `agri_refit()` com as opções compatíveis e verifica a reprodução da log-verossimilhança inicial. A comparação exige as mesmas linhas, resposta, pesos, offsets, espaço de colunas da hipótese, desenho aleatório e contagem de parâmetros de nuisance. O glmmTMB compara as matrizes Z, Zzi, Xzi e Xdisp; lme4 compara Z, flist e cnms; GLMMadaptive compara agrupamentos e frame aleatório. As falhas de reajuste de hipóteses são registradas sem P. A implementação não modifica a estrutura para resolver singularidade. Os testes não escolhem o modelo nem desdobram tratamentos automaticamente.

Wald usa a submatriz de covariância identificada por nomes dos coeficientes, com fatoração de Cholesky. A análise não inclui percentual de deviance para modelos mistos. Efeitos aleatórios aparecem como retidos, sem P. O valor de LR é duas vezes a diferença de log-verossimilhanças marginais, não uma soma de quadrados. Metadados informam o componente, escala, motor, aproximação assintótica e agrupamentos identificáveis. A advertência de menos de dez níveis é descritiva e não representa garantia de calibração acima desse valor.

## Testes escritos e exemplos

Seis blocos em `tests/testthat/test-anodev-04b.R`, com referência aos coeficientes, covariâncias e log-verossimilhanças nativas dos três motores, casos de proporção agrupada, interação fatorial, REML e componentes de dispersão e zeros. `inst/examples/anodev_04b.R` contém fatoriais de três fatores para contagem e proporção binomial, com bloco aleatório. A matriz `inst/metadata/anodev_protocol_04B.csv` documenta os contratos.

## Documentação técnica consultada

- glmmTMB, downstream methods: https://glmmtmb.github.io/glmmTMB/reference/downstream_methods.html
- glmmTMB, model fitting: https://glmmtmb.github.io/glmmTMB/reference/glmmTMB.html
- glmmTMB, getME: https://glmmtmb.github.io/glmmTMB/reference/getME.glmmTMB.html
- lme4, glmer: https://lme4.github.io/lme4/reference/glmer.html
- GLMMadaptive, mixed_model: https://drizopoulos.github.io/GLMMadaptive/reference/mixed_model.html

## Restrições e validação

LR tipo III, Wald tipos I/II, F misto e LR para componentes não condicionais permanecem indisponíveis. Não há teste de variâncias aleatórias na fronteira; exigirá procedimento específico. REML não é convertido silenciosamente para ML. Reajustes LR com mapeamento, penalização, valores iniciais dependentes da dimensão, subset ou opções não listadas são bloqueados; GLMMadaptive LR não admite modelo extra-zero ou offset neste adaptador. São exigidos preditores simples e interações hierárquicas; tipo III exige codificação centrada nas interações categóricas. A detecção de poucos agrupamentos por nome não cobre todos os agrupamentos compostos. Os testes Wald de componentes não são comparações de médias marginais na escala da resposta. Não se afirma calibração com poucos blocos. Não foram executados R, build, check, testthat, simulações, exemplos nem compilação de vinhetas. O checker estático não substitui o parser do R, nem comprova a compatibilidade numérica dos métodos com as versões instaladas. Nenhuma figura foi produzida.

Próxima subfase 04C: Anodev para motores distribucionais e categóricos, com hipóteses por parâmetro e critérios de comparabilidade de verossimilhanças.
