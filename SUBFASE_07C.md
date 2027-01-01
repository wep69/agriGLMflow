# Subfase 07C

Versão 0.7.0.9003. Desenvolvimento estático, sem certificação de execução.

## Alterações

- Gráficos no workflow após inferência, usando tabelas de desdobramento e contrastes já calculadas. Nenhuma seleção por P ou simulação nova na etapa gráfica.
- `figure_args`, `figure_ledger` e `figure_audit` registram a solicitação e o resultado da construção. Relatório do workflow usa diagnósticos armazenados.
- Gráficos de desdobramentos preservam ajustes efetivamente registrados. A apresentação na escala da resposta é exigida; nenhuma transformação silenciosa.
- `agri_save_plots()` exporta objetos existentes, com verificação de nomes portáveis, colisões e manifesto por arquivo. Erros de dispositivo não interrompem as demais tentativas. PDF exige Cairo; SVG exige svglite; raster exige dispositivo disponível.
- Cinco blocos novos de testes, além de atualização de um teste legado para o contrato de auditoria. Exemplo de contagem e proporção agrupada incluído.

## Limites e validação local

O gráfico de médias escalares do workflow omite a sobreposição observada para evitar mistura de escalas. A opção `show_data` controla a figura fatorial. A figura de distribuição observada legada não foi integralmente redesenhada e seus rótulos podem permanecer em inglês. As figuras distribucionais por grade permanecem na interface direta. Os gráficos de diagnóstico escalar exigem vetores finitos de igual comprimento; a correspondência de linhas precisa ser conferida localmente. A exportação não é uma transação: arquivos bem-sucedidos permanecem se outro formato falhar. O manifesto registra dimensões e DPI solicitados, não mede o arquivo renderizado. Não existe aprovação automática de snapshots nem certificação de fontes ou colisões de letras.

Executar no PC local `devtools::test(filter = "graphics|report-items")`, `testthat::snapshot_review()` e o script `inst/examples/07C-workflow-graphics.R`. Avaliar todos os dispositivos, legendas bilíngues, glifos gregos, sobreposição, dimensões reais e os 26 gates das subfases 07A, 07B e 07C. Executar R CMD check e simulações na etapa final. O checker Python verifica estrutura, aliases e referências, não a semântica R.

## Documentação técnica consultada

- ggplot2, ggsave: https://ggplot2.tidyverse.org/reference/ggsave.html
- vdiffr, expect_doppelganger: https://vdiffr.r-lib.org/reference/expect_doppelganger.html
