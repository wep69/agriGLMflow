# Subfase 02A. Estado da arte e evidências metodológicas

Versão 0.2.0.9001 | 12/12/2026

Base: ZIP 0.1.0.9005. Atualização documental e especificações de aceitação, sem mudanças em R/, NAMESPACE ou man/.

## Entregas

- Duas cópias da revisão de estado da arte atualizadas, com quatro referências novas de dupla fonte, 24 entradas BibTeX no total.
- 18 registros de versões de software, com endereço da fonte e qualificação. VGAM 1.1-15 consta no manual CRAN atualizado; o índice em cache ainda mostrava 1.1-14. gamlss2 0.1-0 consta no R-universe; situação no CRAN não confirmada.
- Oito especificações de aceitação local em `inst/metadata/implementation_gates_02A.csv`.
- Evidência de 2026 para inferência de interações com poucos agrupamentos e regressão beta de suporte estendido. As correções desenvolvidas para ensaios por conglomerados não serão transferidas automaticamente aos delineamentos agrícolas.
- Referência sobre bootstrap em dose-resposta de 2026 (DOI 10.1080/00949655.2026.2677023) localizada, mas não incluída na bibliografia por verificação incompleta dos metadados.

## Decisões técnicas

1. GAMLSS2: iniciar pelo adaptador de efeitos fixos; efeitos aleatórios apenas após demonstração de preservação dos estratos e da inferência.
2. Anodev: separar Wald, LRT, F e deviance; explicitar hipóteses, componentes e graus de liberdade.
3. Letras: famílias completas de pares estimáveis e desdobramento explicitamente solicitado. Manter bloqueio por categoria.
4. Bootstrap: separar simulação sob a hipótese nula e intervalos; BCa depende de jackknife válido. Wild cluster bootstrap não é procedimento genérico de GLMM.
5. DHARMa: comparar simulação condicional e incondicional, preservar alinhamento dos resíduos e hierarquia.
6. Beta de suporte estendido: já consta no registro como extended_beta; verificar a parametrização xbetax, a expectativa observada e probabilidades nos limites.

## Validação real

Checker estático original: PASS (82 arquivos R-like, 193 funções definidas, 66 exportações, 83 aliases, 18 conjuntos de dados, 23 vinhetas). Bibliografias idênticas e chaves únicas. Nenhuma execução em R, compilação de vinheta, simulação ou benchmark numérico foi realizada. Os registros antigos não foram integralmente revalidados. A pesquisa foi direcionada e não sistemática. Não houve produção de figuras.

## Continuidade

02B. Elaborar a matriz de equivalência de estimandos e os protocolos de benchmark por motor e delineamento, incluindo os casos de poucos blocos e famílias de multiplicidade. A implementação de gamlss2 ficará na fase 03. A validação final será no PC local.
