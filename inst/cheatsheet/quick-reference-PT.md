# Guia rápido agriGLMflow 0.99.0.9003

**Candidato não validado em R.**

## Fatoriais de contagem e proporção

O denominador é mantido; as letras comparam um fator dentro dos demais. Holm global controla a família planejada, não a soma de todas as análises.

`inst/examples/factorial_workflow_05d.R`

## Contrastes planejados

Ortogonalidade dos coeficientes não implica independência. Tukey é reservado a todos os pares; Holm ou Bonferroni são opções para contrastes arbitrários.

`inst/examples/planned_contrasts_06a.R`

## Distribuições e centis

GAMLSS2 é experimental e restrito a efeitos fixos. Centis condicionais não são intervalos de confiança. GAIC é descritivo.

`inst/examples/distribution_03b.R`

## Diagnósticos DHARMa

Examine simulações, resíduos e alinhamento temporal/espacial; P não determina seleção de família.

`inst/examples/distribution_diagnostics_03d.R`

## Bootstrap e estabilidade

Intervalos percentis são pontuais. Frequências de compartilhamento de letras não são P. BCa e wild cluster têm restrições explícitas.

`inst/examples/bootstrap_workflow_09e.R`

## Múltiplas respostas

Cada resposta tem seu modelo. Ajustes entre respostas usam hipóteses pré-especificadas e P brutos; não alteram letras ou IC.

`inst/examples/multiresponse_10d.R`

## Exportação científica

Quatro formatos reutilizam a mesma tabela, com notas e manifesto. Execute localmente para conferir caracteres e paginação.

`inst/examples/publication_batch_08d.R`

## Consultas

`agri_dependencies()` / `agri_families()` / `agri_engines()` / `agri_audit()`

`agri_anova()` / `agri_factorial_cld()` / `agri_planned_contrasts()` / `agri_simultaneous_contrasts()`

`agri_bootstrap_intervals()` / `agri_distribution_bootstrap()` / `agri_bootstrap_cld()`

`agri_publication_tables()` / `agri_export_table_batch()` / `agri_save_plots()`

`agri_multiresponse()` / `agri_adjust_responses()` / `agri_multiresponse_tables()`
