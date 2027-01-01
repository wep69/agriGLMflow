# Subfase 03C. Inferência por categoria no VGAM

Versão 0.3.0.9003, derivada do ZIP 0.3.0.9002. Desenvolvimento estático, sem execução em R.

## Entregas

- `R/vgam-category.R`: validação de simplex, identificação por nome, grade de referência, estimativas, bootstrap paramétrico, contrastes, calibração e DHARMa por categoria.
- `agri_means`, `agri_contrasts` e `agri_simple_effects`: integração para as sete famílias registradas de categoria/composição. API preservada.
- `agri_diagnose`: calibração descritiva, PIT ordinal e DHARMa com simulações categóricas conjuntas. Indicadores binários para categorias nominais. Holm para testes de uniformidade quando todos forem calculáveis. Resultados em `VGAM$DHARMa`, não no campo de resíduo escalar. Probabilidade observada de zero em zipoisson e zapoisson, quando o backend disponibilizar `pobs0` válido.
- `agri_plot_means` e `agri_plot_contrasts`: facetas e intervalos disponíveis, sem geração de figuras neste ambiente.
- Sete blocos de testes escritos e exemplo em `inst/examples/vgam_category_03c.R`.

## Decisões e limites

A população de referência usa pesos iguais por linha original, não pesos iguais por tratamento/bloco ou por indivíduo dentro de contagens agrupadas. Bootstrap apenas para uma resposta fator, condicionado aos efeitos fixos e à independência das linhas. Não altera a estrutura dos blocos nem seleciona modelos. Reajustes com categorias ausentes ou inadmissíveis são falhas; resultados incompletos não entram nos intervalos. Menos de 95% de réplicas completas bloqueia inferência. A semente interna padrão é 123. Menos de 199 réplicas recebe aviso exploratório; a escolha do número definitivo, a calibração dos testes centrados e a cobertura precisam de simulação local.

As composições Dirichlet e Dirichlet-multinomial e respostas multinomiais agrupadas recebem apenas estimativas pontuais; não se impõe distribuição multinomial simples sobre uma composição. São bloqueados efeitos aleatórios, suavizadores na inferência por categoria, argumentos de backend dependentes de linha e combinações de interação ausentes. A verificação conservadora de rótulos poderá bloquear versões do VGAM com nomes diferentes. Não se adivinha a posição das categorias. Nenhuma letra por categoria é fornecida.

A família de testes inclui categorias e contrastes dentro de cada estrato solicitado. Ajustes Holm, Bonferroni, BH, BY e sem ajuste; BH requer hipóteses de dependência. O max-t centrado com erros padrão estimados por bootstrap é aproximação, não um Tukey ou Dunnett exato. Intervalos percentis pontuais não acompanham automaticamente o ajuste dos valores de P. Validação local deve aferir erro tipo I, FWER/FDR e cobertura. DHARMa nominal não implica independência dos indicadores nem é diagnóstico multivariado global. As distribuições de contagem com excesso de zeros além das duas famílias Poisson, e a simulação conjunta para composições, continuam pendentes. Nenhum resultado inferencial ou figura foi produzido. 

## Documentação oficial consultada

- https://search.r-project.org/CRAN/refmans/VGAM/html/multinomial.html
- https://search.r-project.org/CRAN/refmans/VGAM/help/cumulative.html
- https://search.r-project.org/CRAN/refmans/VGAM/html/dirichlet.html
- https://search.r-project.org/CRAN/refmans/VGAM/html/dirmultinomial.html
- https://search.r-project.org/CRAN/refmans/VGAM/html/zipoisson.html
- https://search.r-project.org/CRAN/refmans/VGAM/html/zapoisson.html
- https://cran.r-project.org/web/packages/DHARMa/vignettes/DHARMa.html
- https://rdrr.io/cran/DHARMa/man/createDHARMa.html

## Validação realizada

O checker estático original foi executado e passou: 91 arquivos R-like examinados, 217 definições de função, 68 exportações, 85 aliases Rd, 18 datasets e 23 vinhetas. É um verificador lexical e documental, não um parser R ou uma certificação estatística. R não está disponível; nenhuma execução testthat, build, check, benchmark ou simulação ocorreu. Os testes escritos são candidatos à validação local.
