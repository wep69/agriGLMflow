# Subfase 02C. Protocolos de validação científica

Versão 0.2.0.9003 | 12/12/2026

## Entregas

- Grade complementar de 46 cenários: 40 de inferência em DBC com 3, 4, 6, 10 e 20 blocos, contagem Poisson e binomial agrupada, blocos fixos ou aleatórios, hipótese nula global ou parcial; seis de diagnóstico DHARMa em GLMM Poisson.
- Executor independente `inst/simulation/14_scientific_validation.R`. Preserva a grade original e suas sementes; usa 46 sementes ainda não atribuídas aos cenários A-L. Registra sementes de réplica, avisos, erros, métricas e sessão.
- Controle de FWER, FDR, cobertura pontual Wald e coerência de letras existentes. BH, BY e Holm são pipelines de referência com `p.adjust` aplicado aos P brutos da função pública. Tukey e Dunnett usam a função pública; Dunnett usa a aproximação dunnettx. Letras apenas para quatro tratamentos, não para fatoriais de três fatores.
- Limites de Monte Carlo exatos para proporções e de Hoeffding para FDP. Réplicas sem resultado recebem limites inferior e superior pessimistas/otimistas; não são classificadas como não rejeições. Correção dessa falha também no executor G anterior. A cobertura usa intervalo pontual de 95% no contraste T1 menos T2 na escala da ligação, não bootstrap.
- Matriz de 14 gates científicos (oito com runner escrito, seis somente protocolo); seis blocos de testes escritos. Referência ADEMP verificada pelo periódico e PubMed, DOI 10.1002/sim.8086. A documentação oficial de DHARMa e emmeans foi consultada.

## Critérios propostos

Amostra Monte Carlo mínima de 2.000 réplicas por cenário, 500 simulações internas DHARMa. Tetos de 0,075 para FWER/FDR e rejeições diagnósticas condicionais sob o modelo correto, 0,05 para falha de ajuste e 0,005 para discordância das letras; piso de 0,925 para cobertura. Esses limites são tolerâncias de calibração propostas, não garantias teóricas nem resultados observados. Cada gate tem intervalo individual, sem certificação conjunta. Poder e sensibilidade diagnóstica sob falhas são descritivos. O modo incondicional é complementar e descritivo. Um resultado inconclusivo exige revisão da precisão e nova execução registrada, não alteração oportunista dos limites.

## Validação e limites

Checker estático original executado: PASS (85 arquivos R-like, 193 funções, 66 exports, 83 aliases Rd, 18 conjuntos de dados, 23 vinhetas). R/Rscript não disponíveis; nenhum resultado numérico, teste R ou compilação de vinheta foi obtido. Não há novo motor habilitado nem alterações na API. O teste de DHARMa verifica comprimento e finitude dos resíduos, não correspondência linha a linha. Os testes de smoke contabilizam falhas, não demonstram calibração. Bootstrap, três alfabetos, Anodev e multiplicidade entre respostas continuam como protocolos futuros. O pacote não está liberado para CRAN. Nenhuma figura nova foi criada.

## Execução local

Após instalação do pacote e dependências opcionais, em sessão R limpa:

```r
library(agriGLMflow)
source(system.file("simulation", "14_scientific_validation.R", package="agriGLMflow"))
agri_run_scientific_validation(reps=2L, nsim=50L,
  ids=c("M02C_001", "M02C_041"), output_dir="validation_smoke")
agri_run_scientific_validation(reps=2000L, nsim=500L,
  output_dir="validation_final_02c")
```

Preservar os RDS, os CSV e o manifesto. Inspecionar os gates de todos os cenários; nenhum status de execução isolado representa aprovação científica. A Fase 02 está encerrada no nível de desenvolvimento; a próxima subfase é 03A, adaptador gamlss2 para estrutura de efeitos fixos e contratos dos parâmetros distribucionais.
