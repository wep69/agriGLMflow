# Subfase 01E

Versão 0.1.0.9005. Base: ZIP 0.1.0.9004. Consolidação da Fase 01 em nível de desenvolvimento estático, sem certificação de execução em R.

## Implementações

- `R/engine-capabilities.R` distingue nove adaptadores existentes, ainda não validados nesta versão, de gamlss2, mgcv e brms, sem adaptador habilitado. `agri_engines()` e `agri_dependencies()` preservam as cinco colunas originais e acrescentam seis colunas de capacidade. Uma capacidade geral não implica suporte para todas as famílias, fórmulas ou estimandos.
- O roteador rejeita motores sem adaptador, e o contrato impede o uso de motores fixos com termos aleatórios. Não há substituição automática de família. As verificações de elegibilidade precedem a chamada ao ajuste. GLMMadaptive exige uma estrutura de agrupamento compatível; a fórmula do componente de zeros não pode conter efeitos aleatórios nesta interface.
- Reconhecimento sintático de construtores aleatórios conhecidos (`random`, `ra`, `re`, suaves `bs="re"` ou `bs="fs"`). Não é uma análise de código arbitrário nem uma garantia de identificação de toda dependência. GAMLSS e VGAM permanecem restritos às representações fixas admitidas pelo adaptador; a formulação de blocos fixos deve ser declarada e justificada. Efeitos aleatórios no componente de dispersão do glmmTMB ficam bloqueados conservadoramente nesta interface até validação dedicada, mesmo em versões do motor que os suportem.
- GAMLSS verifica fórmulas unilaterais, rejeita abreviações de fórmulas e duplicação de especificações. Antes do ajuste, valida os parâmetros solicitados contra `family$parameters` do construtor efetivamente obtido, sem presumir que todas as famílias tenham quatro parâmetros. Registra os parâmetros ativos na auditoria do ajuste bem-sucedido. Não certifica a interpretação de cada parâmetro nem habilita centis ou inferência adicional.
- Seis novos blocos de testes, inclusive verificação das famílias GA e BCPE quando gamlss.dist estiver instalado. As assinaturas exportadas permanecem iguais. Há mudanças intencionais de comportamento: novas colunas e rejeições de fórmulas antes permissivas.

## Fontes consultadas em 2026-12-12

- GAMLSS, documentação oficial: https://cran.r-project.org/web/packages/gamlss/refman/gamlss.html
- gamlss.dist, construtor GA: https://rdrr.io/cran/gamlss.dist/src/R/GA.R
- gamlss2, interface: https://gamlss-dev.github.io/gamlss2/man/gamlss2.html
- gamlss2, famílias: https://gamlss-dev.github.io/gamlss2/man/gamlss2.family.html
- gamlss2, efeitos aleatórios: https://gamlss-dev.github.io/gamlss2/vignettes/random.html
- VGAM, restrições: https://search.r-project.org/CRAN/refmans/VGAM/html/constraints.html
- glmmTMB, manual: https://cran.r-project.org/web/packages/glmmTMB/refman/glmmTMB.html

A existência de recursos nos motores externos não demonstra sua integração correta ao delineamento no agriGLMflow. A implementação de gamlss2 está reservada à fase específica. Não foi adicionado como dependência de ajuste.

## Evidência atual

R-like files checked: 82
Exports checked: 66
Functions defined in R/: 193
Rd aliases: 83
Datasets: 18
Vignettes: 23

STATIC CHECK: PASS

R e Rscript indisponíveis. Nenhum teste testthat, simulação, ajuste numérico ou R CMD check executado. O checker Python examina delimitadores, exportações, aliases e metadados; não equivale ao parser R. A validação final cumulativa ocorrerá no PC local. Não foram produzidas figuras.

## Pendências e próxima subfase

Fase 02A: pesquisa científica e atualização comparativa do estado da arte. Permanecem pendentes adaptador gamlss2, validação de efeitos aleatórios distribucionais, inferência por categoria, verificação numérica da compatibilidade das famílias e revisão de argumentos de backend ainda permissivos. A Fase 01 está encerrada apenas como ciclo de implementação inicial; os gates de execução ficam abertos.
