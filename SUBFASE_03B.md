# Subfase 03B. Predições distribucionais e GAIC

Versão 0.3.0.9002. Base 0.3.0.9001. Desenvolvimento estático, sem R disponível.

## Implementações

- `agri_distribution_predict()` retorna tabela longa de parâmetros ativos, centis e probabilidades acumuladas condicionais, com identificação da linha da grade, família, motor e metadados. Utiliza q/p de gamlss.dist para manter a parametrização registrada. CDF trata os limites conhecidos do suporte, incluindo a massa em zero de BEINF.
- `agri_predict(type = "parameter", what = "sigma")` passa a aceitar GAMLSS dentro do novo escopo fixo. O comportamento anterior da opção response é preservado.
- O escopo comum requer preditores ordinários completos e de posto completo, oito famílias registradas e ajuste numericamente admissível. Não admite pesos personalizados, offsets, parâmetros fixados, suavizadores ou estruturas aleatórias. Não há alteração de delineamento ou família.
- Para gamlss2, intervalos experimentais pontuais de centis e CDF usam a API nativa `predict(type = "distribution", FUN = identity, R = ..., seed = ...)` e a dependência opcional distributions3. Compara o estimando pontual nativo com a distribuição registrada antes de propagar incerteza. A concordância usa tolerância de engenharia 1e-7 absoluta e 1e-6 relativa. Uma réplica inválida bloqueia o intervalo. Não assume independência entre parâmetros. A incerteza dos parâmetros individuais e a propagação conjunta pelo gamlss clássico ainda não foram implementadas.
- `agri_gaic()` calcula -2 logLik + k df e delta GAIC, sem seleção. Exige mesmo motor, família, ligações, dados, delineamento e fórmula de mu. Não compara verossimilhanças penalizadas ou motores diferentes. A escolha do escopo conservador evita confundir referência de verossimilhança, graus de liberdade e estrutura.
- `.distribution_simulations()` prepara uma matriz de simulações condicionais independentes, com semente restaurada ao final. Não é integração DHARMa completa; não é aplicável a unidades correlacionadas.

## Efeitos aleatórios

O gamlss oferece random() e re(), com aproximações de verossimilhança penalizada/PQL. O gamlss2 oferece s(..., bs = "re") e re() em preditores distribucionais. A existência de um construtor não demonstra equivalência com GLMM marginal, preservação de parcelas subdivididas ou cobertura inferencial com poucos blocos. Mantenha a rejeição de efeitos aleatórios declarados. Blocos fixos só quando a especificação científica for explicitamente fixa. Nenhuma conversão automática de bloco aleatório em fixo.

## Fontes oficiais consultadas em 12/12/2026

- https://gamlss-dev.github.io/gamlss2/man/predict.gamlss2.html (API de sorteios conjuntos, retorno de distribuições e distinção de intervalos)
- https://gamlss-dev.github.io/gamlss2/man/vcov.gamlss2.html (covariância conjunta)
- https://gamlss-dev.github.io/gamlss2/man/random.html (efeitos aleatórios)
- https://gamlss-dev.r-universe.dev/gamlss/doc/manual.html (random, re e aproximações)
- https://rdrr.io/cran/gamlss/man/predict.gamlss.html (what, data e newdata)
- https://gamlss-dev.r-universe.dev/gamlss.dist/doc/manual.html (funções q/p/r)
- https://gamlss-dev.github.io/gamlss2/man/logLik.gamlss2.html e https://rdrr.io/cran/gamlss/src/R/logLik.R (atributos df e nobs)
- https://zeileis.github.io/distributions3/ (avaliação de objetos de distribuição)

A documentação online pode corresponder a versões diferentes das instaladas. A API de sorteios conjuntos exige confirmação de compatibilidade no PC local; não há fallback para sorteios independentes. A disponibilidade de gamlss2 no CRAN continua pendente.

## Validação e continuidade

Quatro blocos de testes novos incluem comparações de q/p, limites de suporte, GAIC, grade de predição, reprodutibilidade do RNG, simulações e intervalos conjuntos Gamma. A comparação de q para oito famílias verifica despacho, não valida ajustes de todas as famílias. O exemplo reproduzível está em inst/examples/distribution_03b.R. Todos os testes R, cobertura Monte Carlo, R CMD check e compilação das vinhetas permanecem para o PC local. Não foram produzidas figuras. Próxima subfase 03C: contrastes de probabilidades e saídas por categoria em VGAM, preservando o bloqueio de letras sem validação e preparando diagnósticos DHARMa externos.
