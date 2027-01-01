# Subfase 07B. Gráficos inferenciais e distribucionais

Versão 0.7.0.9002, derivada de 0.7.0.9001. Quatro funções novas consomem resultados já calculados, sem modificar estimandos, selecionar modelos, calcular novos valores de P ou simular novamente. O despachante agri_plot aceita forest, probabilities, distributional e dharma; os caminhos anteriores de médias e contrastes permanecem disponíveis. Os painéis dharma_qq, dharma_fitted, worm e distribution_parameter foram harmonizados com o tema da fase anterior. As etiquetas principais são bilíngues; metadados técnicos mantêm o texto original do motor.

- Forest: diferenças na escala registrada, razões e odds ratios em eixo logarítmico, linhas nulas em zero ou um. As facetas preservam os estratos registrados, inclusive quando o ajuste foi global. Famílias planejadas incompletas são bloqueadas. Ajuste dos testes e ajuste dos intervalos são separados; em saídas legadas sem metadados suficientes, o ajuste dos IC é marcado como não registrado. Nenhum resultado é recalculado.
- VGAM: facetas por categoria e empilhamento de estimativas pontuais, com soma unitária verificada e até oito cores no empilhamento. Não são atribuídas letras e não se representam IC marginais nas pilhas. Para composições, o eixo representa participação esperada, não necessariamente probabilidade individual.
- GAMLSS e gamlss2: parâmetros em escala natural e painéis independentes; centis e CDF com grade registrada. Curvas requerem preditor numérico e grade controlada. Os centis descrevem a distribuição condicional, não intervalos para a média. Somente os IC já calculados são representados; não há novos IC por parâmetro nem bandas simultâneas. A interface não extrapola nem ajusta a grade, mas as predições a montante podem ser extrapoladas se solicitadas pelo usuário.
- DHARMa: reuso do diagnóstico armazenado, QQ uniforme e resíduos versus valores ajustados, incluindo painéis VGAM nominais e ordinais quando disponíveis. Os painéis nominais são dependentes por construção. Não se afirma calibração dos testes. Falhas ou resíduos inválidos não são silenciosamente descartados. A documentação explicita que diagnósticos não selecionam famílias.

Referências técnicas consultadas:
- https://ggplot2.tidyverse.org/reference/geom_errorbar.html
- https://ggplot2.tidyverse.org/reference/facet_wrap.html
- https://ggplot2.tidyverse.org/reference/geom_hline.html
- https://ggplot2.tidyverse.org/reference/position_stack.html
- https://ggplot2.tidyverse.org/reference/scale_continuous.html

A validação local deve executar devtools::test(), verificar os nove gates de inst/metadata/graphics_gates_07B.csv, executar inst/examples/07B-inferential-graphics.R, e inspecionar snapshots antes de aprová-los. Há oito blocos de testes escritos, incluindo testes com modelos nativos e fixtures sintéticas exclusivamente para o contrato gráfico. O teste estático verifica delimitadores, exports e aliases, mas não é um parser R nem valida os resultados dos motores. A validação visual e a identidade integral com agriExpFlow permanecem pendentes. A compatibilidade das colunas de contraste, a renderização dos símbolos e a disponibilidade de IC em gamlss2 e VGAM dependem da execução local. R não instalado, nenhum teste R ou simulação executado, nenhuma figura ou snapshot gerado nesta subfase.
