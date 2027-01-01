# Subfase 03D. Diagnósticos distribucionais

Versão 0.3.0.9004, candidata de desenvolvimento. Base: ZIP 0.3.0.9003.

## Implementação

- DHARMa externo via createDHARMa, método PIT, matriz observações por simulações, sem reajuste, para oito famílias GAMLSS e gamlss2 harmonizadas. Média simulada utilizada no eixo de predições, não mu de forma indiscriminada.
- PIT analítico com aleatorização dos saltos em NBI, NBII e BEINF. Na BEINF, os limites nos pontos de massa respeitam a parametrização nu e tau. Quantis infinitos são sinalizados, sem truncamento. Resíduos versus parâmetros e QQ destendenciado disponíveis como dados; código dos painéis worm e distribution_parameter incluído, sem renderização de figuras.
- Testes DHARMa de uniformidade, dispersão, outliers, quantis, zeros quando aplicável e quantidade de uns para BEINF. Avisos e falhas por teste preservados. A taxa de zeros descritiva usa a mesma matriz DHARMa quando disponível; para VGAM não categórico permanece a via nativa anterior.
- Argumento adicional espacial `spatial` com nomes de duas coordenadas planas em unidades comuns; teste temporal de série única igualmente espaçada. Sem agregação automática de observações repetidas. Testes DHARMa de dependência bloqueados para clusters explícitos e efeitos aleatórios. Para motores nativos exige correspondência de nomes de linhas do model.frame. Para gamlss2 usa o contrato de ordem e completude do adaptador; a correspondência numérica precisa de validação local.
- Limiares Pearson não aplicados aos modelos distribucionais; convergência usa admissibilidade armazenada. Os diagnósticos não selecionam famílias por P.

## Evidências e limites

O ambiente não possui R nem Rscript. O checker Python verifica delimitadores, exports, aliases, metadados e outros requisitos estáticos, mas não analisa toda a gramática R nem executa os modelos. Quatro blocos testthat escritos, incluindo Gamma nos dois motores, PIT de contagens e BEINF. Não foram executados. A implementação para oito famílias é um escopo de elegibilidade, não certificação de cada família. A calibração de testes, dispersão, zeros/uns, quantis e dependência requer simulações locais; as sete famílias não Gamma ainda requerem testes completos de ajuste e diagnóstico por motor. Efeitos aleatórios distribucionais, dependência agrupada, coordenadas geográficas e autocorrelação VGAM categórica escalar não são habilitados. O worm plot é global, descritivo e sem bandas de confiança. Não é teste independente de cada parâmetro. Nenhum gate numérico fechado.

## Fontes consultadas

- DHARMa, vignette oficial: https://cran.r-project.org/web/packages/DHARMa/vignettes/DHARMa.html
- DHARMa, manual HTML (createDHARMa, PIT e testes): https://mirrors.ibiblio.org/CRAN/web/packages/DHARMa/refman/DHARMa.html
- GAMLSS, worm plot: https://search.r-project.org/CRAN/refmans/gamlss/html/wp.html
- gamlss.dist, famílias e BEINF: https://cran.r-project.org/web/packages/gamlss.dist/refman/gamlss.dist.html

## Validação futura no PC local

Executar R CMD build, R CMD check e testthat de modo cumulativo. Após instalação dos motores opcionais, executar inst/examples/distribution_diagnostics_03d.R. Conferir o alinhamento das linhas em gamlss2, a correspondência dos parâmetros e a matriz de simulações; revisar avisos, calibrar testes sob a hipótese nula e alternativas; usar sementes e erros Monte Carlo definidos na Fase 02. A ausência de pacotes opcionais ou testes pulados não comprova aprovação. Não há promoção automática para 1.0.0.

Próxima subfase 03E: fechamento dos contratos distribucionais, testes comparativos e preparação da análise de deviance, mantendo pendências numéricas explícitas.
