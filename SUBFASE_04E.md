# Subfase 04E. Consolidação da Anodev didática

Versão 0.4.0.9005, derivada do ZIP 0.4.0.9004. Desenvolvimento estático; validação em R reservada ao PC local.

## Alterações

- Contrato comum para linhas das tabelas explícitas, inclusive teste separado de variância. Linhas não calculadas não recebem P; linhas calculadas com estatística, graus de liberdade ou P inválidos passam a falhas. O contrato não verifica a calibração inferencial.
- Mantidas as colunas existentes e a API pública. Metadados de versão do esquema, contagem por status e definição da coluna deviance. A chamada nativa sem tipo permanece inalterada.
- Notas específicas para LR, Wald, F e testes indisponíveis, em português e inglês. Em GLM, F usa a dispersão estimada no modelo completo; a interpretação exata requer os pressupostos usuais do modelo linear gaussiano. Em motores mistos e distribucionais, a coluna deviance de LR representa duas vezes a diferença de log-verossimilhanças. A deviance média é omitida nesses motores por decisão conservadora, evitando interpretação como quadrado médio residual.
- Percentuais apenas para hipóteses sequenciais de tratamento nos GLM de stats, condicionados aos blocos fixos. Blocos retidos e resíduos descritivos são registrados como informação.
- Restringido o adaptador GLM explícito a famílias com contrato de dispersão identificado. Não se altera a família nem o motor.
- Quatro blocos de testes escritos, com casos de segurança de linhas, notas, ANOVA gaussiana balanceada e hipóteses II/III desbalanceadas. Exemplo executável em inst/examples/anodev_04e.R. Nove critérios em inst/metadata/anodev_gates_04E.csv.

## Evidências

O checker estático Python original foi executado e retornou PASS: 104 arquivos R-like, 252 funções definidas, 69 exportações, 86 aliases Rd, 18 datasets e 23 vinhetas. Essa verificação não é um parser R completo. Nenhum R CMD check, teste testthat, simulação, benchmark numérico ou compilação de vinheta foi executado. Não foram produzidas figuras.

## Referências metodológicas consultadas

- R, documentação de stats::anova.glm: https://stat.ethz.ch/R-manual/R-devel/library/stats/html/anova.glm.html
- car, documentação de Anova: https://cran.r-project.org/web/packages/car/refman/car.html

## Restrições mantidas

Não se adicionaram novos testes estatísticos aos adaptadores. A abrangência restrita dos modelos mistos, distribucionais e categóricos e dos testes de fronteira das subfases anteriores continua vigente. Não há certificação de equivalência numérica nem de prontidão para CRAN. Os testes 04A a 04E e a simulação de fronteira 04D devem ser executados no PC local. O protocolo MC09 continua parcial, pois ainda depende das letras fatoriais.

## Próxima subfase

05A. Contrato de famílias de comparações e alfabetos para fatoriais de até três fatores. Comparações simples explícitas, células vazias e não estimáveis, convenções minúsculas, maiúsculas e gregas; sem seleção por P.
