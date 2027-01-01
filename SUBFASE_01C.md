# Subfase 01C. Convergência, estimabilidade e admissibilidade

Versão 0.1.0.9003, baseada no ZIP 0.1.0.9002. Data 2026-12-12.

## Implementações

- Novo módulo interno R/fit-admissibility.R. Separação dos estados do otimizador, Hessiana, covariância aleatória, estimabilidade e separação binomial. O campo legado convergence$ok representa a admissibilidade numérica, não apenas a convergência do otimizador. Estados não avaliados são explícitos. Nenhum motor ou efeito aleatório é substituído automaticamente.
- glmmTMB: código de saída e pdHess. lme4: código do otimizador, mensagens, Hessiana quando disponível, isSingular e coeficientes descartados. GLMMadaptive: flag converged, Hessiana quando disponível, covariância aleatória. ordinal: código do ajuste ou otimizador, Hessiana. GAMLSS e betareg: flag converged e coeficientes disponíveis. VGAM: critério finito e limite de iterações, uma triagem, não prova de convergência. A inspeção de covariâncias evita confundir covariância zero com variância zero.
- GLM binomial: detectseparation em Suggests, para logit, probit e cloglog, com linhas e pesos do ajuste, inclusive proporções agrupadas. Se indisponível, verifica sinais do motor e registra a limitação. Não substitui a máxima verossimilhança por redução de viés. Não estende a certificação a GLMM ou famílias distribucionais.
- Bloqueio conservador de inferência, letras e bootstrap para ajustes inadmissíveis; mantém modelo para diagnóstico e previsão exploratória. CLD não elimina silenciosamente valores P ausentes nem combina contrastes duplicados. Réplicas numericamente inadmissíveis são descartadas em caminhos já existentes de bootstrap, potência e CV; tratamento completo de falhas e incerteza permanece na fase 09.
- Condição agri_fit_error com causa original, avisos e auditoria do ajuste. A triagem retém condições de erro por família. Erros anteriores ao início do motor ainda não possuem trilha completa. Relatórios e workflow sinalizam bloqueio inferencial.
- Assinaturas exportadas e NAMESPACE preservados. Nove blocos test_that novos, incluindo dados binomiais com separação completa e quase completa, proporções agrupadas, colinearidade, Hessianas e falhas. Nenhum executado.

## Decisões e limites

A política bloqueia temporariamente toda inferência em ajustes com coeficientes não estimáveis, ainda que alguns contrastes possam ser estimáveis. A avaliação contraste a contraste será feita nas fases 04 a 06. Singularidade não significa necessariamente falha de otimização; o bloqueio é uma opção conservadora até validar o procedimento inferencial. A razão de autovalores da Hessiana é um indicador numérico dependente da parametrização. A verificação de covariância usa a matriz de correlação para investigar posto, enquanto o limiar absoluto de variância 1e-8 é apenas descritivo e depende da escala. A ausência de sinais não comprova identificabilidade nem adequação científica. Verificações específicas de gamlss2, separação em GLMM, testes de fronteira, covariância de todos os parâmetros distribucionais, condições numéricas de links especiais e diagnóstico de gradiente detalhado ainda não estão certificadas. Sem detectseparation, a ausência de aviso de separação não equivale a ausência de separação. Nenhuma figura nova.

## Referências técnicas consultadas

- glmmTMB, troubleshooting: https://glmmtmb.github.io/glmmTMB/articles/troubleshooting.html
- lme4, convergence: https://lme4.github.io/lme4/reference/convergence.html
- lme4, isSingular: https://lme4.github.io/lme4/reference/isSingular.html
- lme4, lmer e coeficientes descartados: https://lme4.github.io/lme4/reference/lmer.html
- GLMMadaptive, mixed_model: https://drizopoulos.github.io/GLMMadaptive/reference/mixed_model.html
- ordinal, documentação: https://cran.r-project.org/web/packages/ordinal/refman/ordinal.html
- detectseparation, vinheta: https://cran.r-project.org/web/packages/detectseparation/vignettes/separation.html
- detectseparation, API: https://rdrr.io/cran/detectseparation/man/detect_separation.html

Consultas documentais, não testes das APIs instaladas.

## Validação real

O resultado do checker estático consta em agriGLMflow_static_validation.txt. R e Rscript ausentes; R CMD check, testthat, simulação, checagem funcional e numérica não foram executados, conforme a decisão de validar cumulativamente no PC local. O checker não interpreta nem executa R. A versão não está liberada para publicação.

## Próxima subfase sugerida

01D. Contratos de inferência e rastreabilidade dos estimandos, com metadados de escala, condicionamento e família de testes; preparação das interfaces dos motores distribucionais. A validação numérica ficará para a etapa final local.
