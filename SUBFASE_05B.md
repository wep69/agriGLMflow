# Subfase 05B. Desdobramentos em delineamentos hierárquicos

Versão 0.5.0.9002, derivada do ZIP 0.5.0.9001. Desenvolvimento estático, com validação em R reservada ao PC local.

## Alterações

- `agri_factorial_cld()` conserva sua interface e recebe o argumento nomeado `scope`, após `...`. O padrão `family` preserva ajustes por família. `global` reúne os P brutos de todos os pares explicitamente planejados nesta resposta, aplicando uma única vez Holm, Bonferroni, BH ou BY. Não permite Tukey global. Os P brutos ficam em `p.value.raw` e os ajustados em `p.value`.
- Se qualquer família planejada estiver bloqueada ou falhar, o escopo global suprime todos os P ajustados e todas as letras, preservando os P brutos disponíveis somente para auditoria. Em escopo separado, uma falha não altera as demais famílias.
- Nos delineamentos split-plot e split-split declarados, exige todos os fatores de tratamento e permite escolher os desdobramentos com `focal`. Confere fórmula do motor, identificadores dos blocos e parcelas e correspondência das linhas do ajuste. Os modelos não são reajustados para cada estrato. A covariância e os graus de liberdade dos contrastes provêm do ajuste original via emmeans. Para DBC, fatoriais com blocos e quadrado latino, registra também a verificação de bloqueamento. Outros delineamentos não receberam nova certificação de hierarquia.
- As colunas `.cell_blocks`, `.cell_whole_plots`, `.cell_subplots`, quando aplicáveis, contam tuplas distintas de identificadores observados, excluindo pesos nulos quando o motor expõe pesos. Não são graus de liberdade nem contagens garantidas de unidades independentes. Menos de cinco identificadores gera aviso descritivo, não seleção de métodos. A ausência de identificadores verificáveis impede a inferência nessas configurações. Não se comprova aqui a estrutura interna da matriz de covariância, apenas se confere a fórmula e os identificadores.
- Os metadados registram o número de pares planejados, escopo, graus de liberdade dos testes, hierarquia e falhas. A Anodev permanece uma etapa separada, não determina automaticamente desdobramentos.
- Seis blocos de testes escritos, incluindo contagem de tuplas hierárquicas, p.adjust, ausência de inferência global incompleta, DBC, split-plot e split-split com Poisson e binomial agrupada. Exemplo em `inst/examples/factorial_cld_05b.R`. Sete gates adicionais em `inst/metadata/factorial_cld_gates_05B.csv`.

## Evidência e limites

O checker Python original foi executado com PASS: 108 arquivos R-like, 259 funções, 70 exportações, 87 aliases Rd, 18 conjuntos de dados e 23 vinhetas. Essa checagem não equivale a um parser R ou execução de testes. R/Rscript não estão disponíveis; nenhum R CMD check, teste testthat, ajuste numérico, benchmark ou simulação foi executado. Nenhuma figura foi produzida. O checker não valida os extratores nem a calibração inferencial. Nenhum arquivo original foi removido.

O ajuste global pressupõe valores de P marginais válidos. Holm e Bonferroni controlam FWER; BH exige condições de dependência adequadas; BY admite dependência arbitrária. Não se garante o nível nominal com poucos blocos ou ajustes limítrofes. A regra de cinco identificadores é apenas um alerta. O controle entre respostas permanece para a Fase 10. Os exemplos de modelos mistos e testes nativos devem ser executados localmente, inclusive para avaliar o comportamento da API de emmeans por versão. Não foi implementado um método de graus de liberdade por estrato nem uma integração automática com a Anodev.

## Documentação consultada

- emmeans, Quick start guide: https://rvlenth.github.io/emmeans/articles/AQuickStart.html
- emmeans, Summaries, predictions, intervals, and tests: https://rvlenth.github.io/emmeans/reference/summary.emmGrid.html
- glmmTMB, Downstream methods: https://glmmtmb.github.io/glmmTMB/reference/downstream_methods.html

## Próxima subfase

05C. Consolidação da estimabilidade e das letras em fatoriais. Revisar contraste e escala de inferência, células vazias, estabilidade dos alfabetos e regras de ordenação; preparar critérios de simulação de FWER e FDR para os desdobramentos.
