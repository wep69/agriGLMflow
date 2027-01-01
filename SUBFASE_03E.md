# Subfase 03E. Consolidação dos motores distribucionais

Versão 0.3.0.9005. Base: ZIP 0.3.0.9004. Data: 2026-12-12.

## Alterações

- `agri_engines()` e `agri_dependencies()` recebem seis colunas adicionais de escopo. Disponibilidade de backend, escopo de adaptador e evidência de validação são conceitos distintos.
- A verificação anterior ao ajuste de GAMLSS, gamlss2 e VGAM impede `subset`, `na.action` explícito, variáveis ausentes, valores ausentes nas colunas usadas e pesos não positivos, não finitos ou desalinhados. Não há alteração automática de dados ou delineamento. A checagem não prova a identidade das linhas em todas as transformações possíveis.
- As oito famílias harmonizadas têm esquema explícito de parâmetros na escala natural. Validação de domínio antes de centis, CDF, simulação e PIT. Não há clipping de parâmetros inválidos. A checagem é necessária, mas não suficiente para identificação ou ajuste correto.
- Bloqueio temporário da antiga rotina de bootstrap VGAM não categórico. Ela reamostrava as linhas, alterava o conjunto de referência e calculava quantis omitindo falhas. As estimativas pontuais permanecem. O bootstrap categórico individual da 03C permanece experimental; agrupadas e composições continuam sem intervalos.
- Testes de referência para cada família harmonizada em gamlss e gamlss2, com amostras sintéticas fixadas por semente, efeitos fixos de tratamento e bloco, comparação com predições nativas, centis e correspondência de linhas. Para seis famílias de dois parâmetros, diferença de log-verossimilhança por observação inferior a 0,005 é critério de engenharia preliminar, não teste de equivalência. BEINF e BCPE não recebem esse limite por enquanto. Teste independente adicional para VGAM multinomial e ordinal.
- Matriz `inst/metadata/distribution_readiness_03E.csv` e protocolo `inst/metadata/anodev_protocol_04A.csv` (10 linhas de motores), exclusivamente preparatório para a Fase 04. Nenhuma nova Anodev foi implementada.

## Decisões e pendências

Os efeitos aleatórios distribucionais seguem bloqueados. Não se confunde a capacidade nativa do backend com a capacidade de preservar parcelas e subparcelas no adaptador. Não se altera bloco aleatório para fixo automaticamente. Permanecem pendentes: intervalos conjuntos do GAMLSS clássico, intervalos de parâmetros individuais, inferência por categoria agrupada e composição, bootstrap não categórico, validação dos novos diagnósticos, suporte distribucional de estratos aleatórios e compatibilidade de publicação do gamlss2 no CRAN. A Anodev deverá testar hipóteses explícitas, conservar linhas, pesos, offsets, ligações, restrições, efeitos aleatórios e componentes distribucionais. Testes de variância na fronteira não podem usar automaticamente a aproximação qui-quadrado ordinária. Quase-famílias exigem tratamento separado.

As referências de API foram consultadas em https://cran.r-project.org/web/packages/gamlss.dist/refman/gamlss.dist.html e https://gamlss-dev.github.io/gamlss2/man/predict.gamlss2.html, em 2026-12-12. A documentação sustenta os domínios e a API, não a correção de nossa implementação.

## Validação local

Executar no PC após a conclusão cumulativa, com dependências instaladas. Os testes adicionais são definidos em `tests/testthat/test-distribution-consolidation-03e.R`. Executar `testthat::test_local(filter = "distribution-consolidation-03e")` na raiz do código-fonte e depois a suíte integral e os demais gates. Os oito casos de famílias são gerados separadamente por um laço em R. A ausência de qualquer motor opcional pode causar skip, que não constitui aprovação. Investigar toda falha, inclusive de convergência nas famílias de quatro parâmetros, antes de liberar o adaptador. Não ajustar tolerâncias depois de observar os resultados sem justificativa registrada.

Não foram executados R CMD check, testes R ou simulações. Não foram geradas figuras. A Fase 03 pode ser encerrada apenas no nível de implementação estática com restrições explícitas, não de certificação funcional.
