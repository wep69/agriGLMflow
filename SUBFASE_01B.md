# Subfase 01B - Contratos estatísticos e estruturais

Versão 0.1.0.9002. Base 0.1.0.9001. Data 2026-12-12.

## Alterações

- Verificação do processo declarado e do suporte observado. Bloqueio de beta nas fronteiras, BEZI com valores iguais a um, BEOI com zeros e truncadas com zeros. Triagem explícita e ajuste usam o mesmo contrato.
- Reconhecimento de cbind(sucessos, total - sucessos) em fórmulas e exigência de coerência entre resposta e fórmula. Revalidação dos dados atuais no ajuste, inclusive denominadores e identificadores experimentais.
- Preservação dos blocos fixos e estratos aleatórios declarados. Regressão polinomial preserva os blocos fixos. Identificadores de bloqueio fixo devem ser categóricos. Os modelos reduzidos podem modificar tratamentos, desde que mantenham estratos e bloqueios.
- Validação conservadora dos adaptadores existentes. Rejeição de componentes, links, opções e combinações que não estão representadas pelo adaptador. GAMLSS e VGAM permanecem sem efeitos aleatórios nesta interface. Estrutura de covariância explícita reservada ao glmmTMB.
- Auditoria de motor solicitado, registrado, resolvido, suporte e opções de ajuste. Nenhuma seleção por AIC ou P foi adicionada.
- Proteção de reajuste quando os dados mudam e há pesos, offset ou subset nas opções do motor. Esta restrição é conservadora; o usuário pode ajustar um modelo novo com argumentos alinhados. Não certifica bootstrap ponderado. A fórmula com offset é preservada no reajuste.
- Rejeição de configurações automáticas em que o ajuste final poderia diferir da triagem. Especificação explícita da família requerida nesses casos.

## Verificações reais

`python tools/static_check.py`: PASS. 76 arquivos R-like examinados, 171 funções definidas, 66 exportações, 83 aliases Rd, 18 datasets e 23 vinhetas. O checker analisa delimitadores, documentação, metadados e exportações; não é um parser R nem executa o código. Oito novos blocos test_that foram escritos, não executados. R e Rscript ausentes por premissa e verificação local do ambiente. Nenhum R CMD check, testthat, ajuste numérico ou simulação executado. API exportada inalterada. Não há certificação CRAN.

## Decisões e limitações

- A restrição de suporte inclui o processo científico: medidas inteiras podem ser contínuas e contagens amostradas apenas em 0/1 podem ser declaradas explicitamente com agri_response(process=...). Respostas transformadas arbitrárias devem ser materializadas em uma coluna. Famílias expert devem declarar um tipo de resposta concreto. Trata-se de mudanças de segurança em comportamentos antes permissivos, registradas no NEWS e Rd.
- Uma matriz de duas colunas de contagens pode representar sucessos e falhas se a família binomial for indicada explicitamente; a harmonização de inferência e reamostragem para essa forma ainda depende de validação. Uma composição de soma unitária não será automaticamente tratada como contagem.
- O contrato do motor é uma lista conservadora dos adaptadores existentes, não uma certificação das famílias nas versões instaladas. Censura, parâmetros distribucionais, casos de submodelos de dispersão/zeros, contrastes, pesos, alinhamento em bootstrap, convergência e estruturas hierárquicas exigem testes numéricos adicionais. Não houve alteração de figuras.
- A auditoria registra ajustes retornados e opções solicitadas; erros anteriores ao ajuste não geram ainda um objeto persistente de auditoria. Essa é uma pendência.
- A validação final será cumulativa no PC local. Não promover versão antes de R CMD check, testes e simulações aprovados.

## Próxima subfase 01C

Contratos de convergência, estimabilidade e amostra efetiva por motor; padronização de falhas auditáveis; revisão de pesos e offsets; preparar a interface para gamlss2 e testes por motor.
