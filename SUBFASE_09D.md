# Subfase 09D. Bootstrap de médias, contrastes e estabilidade das letras

Origem 0.9.0.9003. Candidata 0.9.0.9004. Desenvolvimento estático.

## Implementações

- `agri_means()` e `agri_contrasts()` repetem o estimando original do emmeans nos motores stats, lme4 e glmmTMB elegíveis para o bootstrap paramétrico, com matriz experimental fixa. Não substituem retrotransformação por média aritmética de predições. A coluna `estimate_column` identifica a escala retornada pelo motor. O ajuste anterior é preservado para solicitações analíticas (`bootstrap = 0`). Para reamostragem, contrastes exigem `adjust = "none"`; o resultado tem apenas intervalos percentis pontuais e erro padrão bootstrap. O código restringe a interface a um fator declarado e observado, comparações pareadas ou com controle explícito, e bloqueia opções adicionais de grade. Novos argumentos nomeados `bootstrap_seed` e `bootstrap_workers` estão restritos a esse caminho. A opção `at` para médias aceita valores escalares e não restringe níveis dos tratamentos ou estratos declarados. Coeficientes planejados e médias agrupadas permanecem fora dessa integração direta.
- `agri_bootstrap_cld()` refaz a análise fatorial de até três fatores em cada resposta paramétrica simulada. Preserva a ordem dos alfabetos do agriExpFlow e verifica a identidade estruturada de todos os pares e a correspondência entre a matriz de pertencimento e as decisões ajustadas. Nenhuma letra do ajuste original é alterada. Fornece frequências de rejeição e compartilhamento, erro padrão de Monte Carlo condicional aos sucessos, matrizes de compartilhamento por família, limites de frequência incluindo as falhas, e ledger completo. Se o sucesso for inferior a 95%, as frequências condicionais e matrizes são suprimidas. Menos de 1000 réplicas é preliminar. Frequências não são P, poder de um cenário pré-especificado, equivalência ou controle de erro tipo I. Os limites não são IC.
- Integração com `agri_publication_tables()` e auditoria. Não há renderização gráfica. A opção paralela PSOCK replica sementes e opções R de contrastes e emmeans; equivalência numérica ainda depende de execução local.
- Cinco blocos novos de teste e um bloco legado atualizado. Executor complementar com dez cenários de cobertura dos IC percentis para razões de médias Poisson e odds ratios binomiais em DBC com 3, 4, 6, 10 e 20 blocos fixos. O executor 05C permanece responsável pela calibração de FWER e FDR sob hipóteses conhecidas. O executor novo não confunde estabilidade sob o ajuste observado com avaliação frequentista sob uma hipótese nula conhecida.

## Fundamentação consultada

- emmeans, Comparisons and contrasts: https://rvlenth.github.io/emmeans/articles/comparisons.html
- emmeans, Reference grid: https://rvlenth.github.io/emmeans/reference/ref_grid.html
- clusterSEs, Wild Cluster Bootstrapped p-Values For Linear Family GLM: https://search.r-project.org/CRAN/refmans/clusterSEs/html/cluster.wild.glm.html

O wild cluster bootstrap não foi habilitado. O procedimento de perturbar resíduos de um GLM de ligação identidade não pode ser estendido automaticamente às respostas discretas ou à estrutura aleatória de um GLMM. Uma implementação futura exige esquema de escores e hipótese nula próprios, além de calibração.

## Limitações e decisão técnica

As interfaces novas são experimentais e usam apenas o bootstrap paramétrico. O BCa para esses estimandos, contrastes simultâneos bootstrap, integração direta de múltiplos fatores em agri_means/agri_contrasts, gráficos de estabilidade e validação de todos os motores permanecem pendentes. Os modelos distribucionais/categóricos mantêm suas restrições das etapas anteriores. O controle de multiplicidade dos testes repetidos é o do procedimento original, não um ajuste adicional dos intervalos bootstrap. A aplicação do gate e o número mínimo de réplicas não garantem cobertura. A identidade das grades em diferentes versões dos motores e as configurações PSOCK personalizadas requerem conferência local.

## Validação local

Executar `testthat::test_local()` e `R CMD check --as-cran`, examinar os gates em `inst/metadata/bootstrap_gates_09D.csv`, rodar `inst/examples/bootstrap_stability_09d.R` e carregar `inst/simulation/bootstrap_emmeans_09d.R` para chamar `run_bootstrap_emmeans_09d(nsim = 2000L, B = 2000L)`. A bateria 05C é complementar, não substituída. Não aprovar o pacote somente pela checagem estática. R e Rscript não estão disponíveis neste ambiente; nenhum teste ou simulação em R executado.
