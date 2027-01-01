# Subfase 02B. Benchmark e harmonização estatística

Versão 0.2.0.9002 | 12/12/2026

## Entregas

- Executor dos seis cenários L congelados, anteriormente apenas protocolos. O orquestrador agora despacha L, preserva sementes e registra dependências ausentes. A grade e o arquivo de sementes permanecem inalterados.
- Três comparações pareadas entre glmmTMB e VGAM: NB2, beta-binomial e ZINB2, com delineamento inteiramente casualizado e mesmos dados em ambos os ajustes.
- Oito blocos de testes escritos: três verificações algébricas e de tolerância, referência nativa binomial com bloco fixo e emmeans, contagem Poisson, GLMM Poisson com bloco aleatório, GAMLSS GA e contabilidade do executor L.
- Quinze protocolos/linhas de benchmark em `inst/metadata/benchmark_protocol_02B.csv`, dos quais quatro testes de referência e três rotinas de comparação estão escritos. Os demais são protocolos prospectivos, incluindo integração GAMLSS2, métodos de quadratura, poucos blocos, estratos e multiplicidade.

## Decisões e critérios

A dispersão congelada nos cenários L representa tamanho NB2 ou precisão beta-binomial. A correlação intraclasse é 1/(1+precisão). A variância beta-binomial está na escala da contagem, com 20 tentativas por unidade. A probabilidade estrutural de zero é utilizada somente nos cenários ZINB. Para estes, a média marginal da mistura é (1-p)*mu; sua variância inclui o termo p*(1-p)*mu^2. O VGAM zinegbinomialff usa a probabilidade complementar 1-p; os links são explicitados. O executor verifica as médias mapeadas contra as predições nativas.

O limite de discrepância é 1e-5 + 1e-3*max(abs(a),abs(b)) por estimando e tratamento. É uma tolerância de engenharia proposta, não um teste de equivalência científica; não foi calibrada com resultados. A repetição Monte Carlo registra todas as falhas, discrepâncias, inadmissibilidade, avisos e sementes. A proporção de cada estado e MCSE binomial usam todas as repetições solicitadas quando ambos os motores estão presentes. Uma execução concluída do runner não significa aprovação do benchmark. Não há escolha automática de motor, família ou modelo. O protocolo dos poucos blocos não autoriza generalização automática de correções de pequenas amostras.

Fontes oficiais consultadas: https://glmmtmb.github.io/glmmTMB/reference/nbinom2.html ; https://glmmtmb.github.io/glmmTMB/reference/predict.glmmTMB.html ; https://search.r-project.org/CRAN/refmans/VGAM/html/negbinomial.html ; https://search.r-project.org/CRAN/refmans/VGAM/html/betabinomial.html ; https://search.r-project.org/CRAN/refmans/VGAM/html/zinegbinomial.html ; https://gamlss-dev.github.io/gamlss2/man/predict.gamlss2.html . Não se tratam de verificações de versões instaladas.

## Validação real

Checker original: PASS, 83 arquivos R-like, 193 funções definidas em R/, 66 exportações, 83 aliases Rd, 18 conjuntos de dados, 23 vinhetas. Nenhum teste R ou benchmark executado. A API pública, R/, man/ e NAMESPACE foram preservados. A parametrização de predições e a convergência dos adaptadores ainda precisam ser confirmadas localmente; inclusive os testes que apenas verificam contabilidade de falhas não comprovam concordância numérica. GAMLSS2 permanece sem adaptador. Nenhuma figura criada.

## Execução local

Instalar o pacote fonte e as dependências opcionais. Executar testthat/R CMD check e, após smoke test, `source(system.file("simulation", "13_run_battery.R", package="agriGLMflow"))`; `agri_run_battery(experiments="L_backends", reps=500L, output_dir="benchmark_final")`. Inspecionar manifest.csv e as listas de réplicas, taxas, MCSE e discrepâncias nos RDS. Ausência de réplicas admissíveis é falha de validação, não evidência de equivalência. Para taxas raras usar IC binomial além do MCSE.

## Continuidade

02C. Consolidar protocolos de inferência com poucos blocos, multiplicidade, critérios de Monte Carlo e matriz de validação, encerrando a Fase 02 no nível de desenvolvimento.
