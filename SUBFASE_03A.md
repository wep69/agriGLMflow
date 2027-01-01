# Subfase 03A. Adaptador experimental gamlss2

Versão 0.3.0.9001. Base 0.2.0.9003.

## Escopo

- Seleção explícita por `agri_gamlss(engine = "gamlss2")` ou `agri_model(engine = "gamlss2")`. O registro mantém os IDs e o motor padrão gamlss, sem alterar a triagem automática. `agri_families(engine = "gamlss2")` lista oito IDs elegíveis: NO, GA, LOGNO, NBI, NBII, BE, BEINF e BCPE.
- Fórmulas na ordem mu, sigma, nu, tau, conforme os parâmetros ativos. Ausência de fórmula secundária significa intercepto apenas. Modelos com efeitos fixos ordinários, CRD, RCBD de blocos fixos e fatoriais fixos. Não há troca de motor ou família. As fórmulas, versão do motor e avisos ficam na auditoria.
- Rejeita estratos aleatórios, funções especiais, suavizadores, offsets, pesos, subconjuntos, linhas incompletas, preditores deficientes em posto e fórmulas de parâmetros inexistentes. A estrutura de independência das unidades precisa ser justificada pelo usuário; modelos sem delineamento declarado dependem da fórmula explícita.
- Predições pontuais naturais e na ligação por parâmetro. Para NO, GA, NBI, NBII e BE, a média coincide com mu; para LOGNO, BEINF e BCPE, a média permanece bloqueada para evitar confusão com localização. Sem IC, contrastes, letras, Anodev ou bootstrap deste adaptador. Diagnóstico quantílico nativo com semente e sem substituir resíduos por outro tipo. DHARMa externo ainda não habilitado.

## Evidências e fontes oficiais consultadas

- https://gamlss-dev.github.io/gamlss2/man/gamlss2.html (fórmula, objeto de família gamlss.family e controle)
- https://gamlss-dev.github.io/gamlss2/man/predict.gamlss2.html (predição de parâmetro; a documentação evoluiu de model para parameter, usado aqui por compatibilidade com alias documentado)
- https://gamlss-dev.github.io/gamlss2/man/residuals.gamlss2.html (resíduos quantílicos e possível fallback nativo; avisos impedem rotular fallback como resíduo quantílico)
- https://gamlss-dev.r-universe.dev/gamlss2/doc/manual.html (convergência, coeficientes e log-verossimilhança)
- https://gamlss-dev.github.io/gamlss2/vignettes/random.html (recursos aleatórios nativos não equivalem a validação das unidades experimentais no adaptador)

A documentação consultada não certifica a versão instalada pelo usuário. A dependência gamlss2 foi adicionada a Suggests; a disponibilidade no CRAN não foi confirmada. Se necessário instalar a partir do repositório oficial gamlss-dev R-universe, usando as instruções do projeto gamlss2. A ausência da dependência deve produzir mensagem explícita. A presença de um Suggests externo é pendência de revisão para submissão ao CRAN.

## Validação local cumulativa

`test-gamlss2-03a.R` inclui cinco blocos de testes, com comparação direta de parâmetros e log-verossimilhança no cenário Gamma e verificação de bloqueios. As tolerâncias de comparação com gamlss são preliminares (1% relativo + 1e-5 absoluto para parâmetros, 0.1 absoluto para logLik) e requerem avaliação científica. Os outros sete IDs são elegíveis experimentalmente, mas ainda não possuem testes completos de equivalência. Executar o exemplo `inst/examples/gamlss2_fixed_03a.R` e os testes, incluindo `testthat::test_local()`, `R CMD check` e a bateria de simulação na etapa final. Registrar versões efetivas, convergência, predições, discrepâncias, avisos e resultados dos testes, sem converter falhas ou skips em aprovação. Nenhum teste em R foi executado neste ambiente.

## Próxima subfase

03B. Predições distribucionais, centis e efeitos por parâmetro, com avaliação de estruturas aleatórias em gamlss e gamlss2. Não liberar uma representação aleatória sem testes de preservação de estratos.
