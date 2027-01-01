# Subfase 07A. Arquitetura gráfica

Versão 0.7.0.9001, derivada de 0.6.0.9003. A implementação adiciona quatro funções públicas sem remover as anteriores. O novo caminho gráfico usa `agri_factorial_cld()` de forma explícita, conserva a tabela inferencial e não consulta valores de P da Anodev. O tema adota a base `theme_bw()` conferida em `wep69/agriExpFlow`, commit 1585a1f15d466700966b656fc856719b51073bdb, arquivo `R/plots.R`. A identidade visual integral ainda não foi demonstrada. A paleta de oito cores é uma escolha de implementação, não uma reprodução confirmada da paleta do pacote irmão.

A sobreposição utiliza as linhas do model.frame e converte sucessos e falhas em proporção quando o objeto declara binomial agrupada. Offsets e inflação de zeros no componente condicional impedem a sobreposição. Os símbolos são posicionados acima do máximo local de IC e observações; não se afirma garantia de ausência de colisões de textos longos sem inspeção de renderização. A estimabilidade continua regida pelo contrato da Fase 05. As barras representam estimativas, enquanto boxplots e violinos descrevem observações; o padrão é pontos com IC. A nota informa ajuste, alfa, escopo e que IC são pontuais. As dimensões padrão são 18 x 16 cm e 600 DPI para imagens raster; PDF usa Cairo e SVG requer svglite. Não se altera a escala da inferência.

Referências técnicas consultadas:
- https://github.com/wep69/agriExpFlow/blob/1585a1f15d466700966b656fc856719b51073bdb/R/plots.R
- https://ggplot2.tidyverse.org/reference/ggsave.html
- https://ggplot2.tidyverse.org/reference/position_jitter.html
- https://ggplot2.tidyverse.org/reference/facet_grid.html
- https://vdiffr.r-lib.org/reference/expect_doppelganger.html

A validação local deve executar `devtools::test()` e revisar as novas imagens com `testthat::snapshot_review()`. Aprovar snapshots somente após conferir a representação dos símbolos, os IC, as escalas, os painéis e a legibilidade. Os testes de exportação de todos os dispositivos e os casos mistos permanecem pendentes. Os oito gates estão em `inst/metadata/graphics_gates_07A.csv`. Nenhuma figura ou baseline foi criada neste ambiente. R não está instalado. As funções gráficas anteriores foram mantidas; harmonização dos demais gráficos, contrastes e probabilidades será abordada na subfase seguinte.
