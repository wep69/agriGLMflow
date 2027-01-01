# Subfase 04D. Componentes de variância e inferência na fronteira

Versão de origem 0.4.0.9003. Candidata 0.4.0.9004.

## Implementação

A nova função pública `agri_variance_test()` oferece uma tabela no formato Anodev para uma hipótese de variância nula, separada da inferência de efeitos fixos. O caso inicial é o GLMM Poisson com ligação log, um intercepto aleatório simples, pesos unitários e aproximação de Laplace no lme4. A função exige pelo menos três grupos replicados, linhas completas e matrizes de posto completo. Estratos hierárquicos, cruzados, medidas repetidas, outras famílias, outros motores e argumentos personalizados não suportados são bloqueados. Os blocos fixos declarados devem permanecer no modelo. A hipótese nula é auxiliar, não um novo modelo escolhido para a análise experimental.

A estatística é duas vezes a diferença entre log-verossimilhanças. O modelo nulo usa a matriz fixa e os offsets originais; o ajuste alternativo reutiliza a estrutura do lme4 por `refit()`. São verificadas as matrizes, agrupamentos, resposta, offsets, aproximação, contagem de parâmetros e reprodução da verossimilhança observada. Ajustes singulares não são automaticamente rejeitados neste teste específico, se os demais controles passarem. Isso não libera inferência geral em modelos singulares.

O bootstrap simula da distribuição Poisson sob a hipótese nula ajustada. Cada tentativa recebe registro individual. O limite inferior do P é (1 + k)/(B + 1), e o superior é (1 + k + f)/(B + 1), onde k é o número de excedências válidas e f é o número de falhas. O valor publicado é o superior, exceto quando mais de 5% das tentativas falham, situação na qual P é omitido. O intervalo de Monte Carlo utiliza os extremos de intervalos binomiais exatos, sem tratar falhas como ausência de rejeição. A mistura assintótica opcional de qui-quadrado com 0 e 1 grau de liberdade atribui P = 1 quando a estatística é numericamente zero. Por decisão de engenharia, a mistura fica bloqueada com menos de dez grupos, sem alegação de garantia acima desse limiar. O teste exige escolha explícita e não modifica o objeto original.

## Evidências e documentação

- lme4 glmer: https://lme4.github.io/lme4/reference/glmer.html
- lme4 refit: https://lme4.github.io/lme4/reference/refit.html
- lme4 getME: https://lme4.github.io/lme4/reference/getME.html
- Discussão da distribuição de fronteira e das condições de regularidade: https://pmc.ncbi.nlm.nih.gov/articles/PMC3195889/
- Limitações de aproximações assintóticas para componentes de variância: https://doi.org/10.1111/j.1467-9868.2004.00438.x (estudo de modelos lineares mistos; não constitui validação direta para GLMM).

## Validação

Checker estático executado: PASS. 103 arquivos R-like, 251 funções definidas, 69 exportações, 86 aliases Rd, 18 conjuntos de dados e 23 vinhetas. Quatro blocos de teste escritos. Nenhum R ou Rscript disponível; nenhum teste numérico executado, nenhuma figura gerada. Os testes incluem cálculo direto da razão de verossimilhanças, contabilidade de falhas, RNG, bloqueios e bootstrap com 99 réplicas. O runner local separado contempla 3, 4, 6, 10 e 20 blocos, variância nula e alternativa não nula; não altera a grade congelada existente. A configuração completa é onerosa e requer planejamento local. O limite de 5% de falhas, os limiares de grupos e as tolerâncias numéricas são decisões conservadoras propostas, não resultados empíricos.

## Próxima subfase

04E. Consolidação da Anodev, tabelas didáticas, revisão da consistência das hipóteses, testes de regressão e matriz de gates. Versão prevista 0.4.0.9005.
