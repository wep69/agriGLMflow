# Propostas de artigos científicos

Versão 0.99.0.9003. Projetos prospectivos, sem resultados, autores definidos ou submissão. Os desenhos e critérios deverão ser ratificados antes da execução completa. Referências metodológicas constam na vinheta `v19-state-of-the-art.Rmd`, em `vignettes/references.bib` e no registro `inst/metadata/reference_verification.csv`. Não se trata de nova verificação bibliográfica independente.

## Artigo 1

**Título provisório**: A design-aware framework for generalized and distributional modelling of agricultural experiments

**Questão**: Como integrar modelos não gaussianos, mistos, categóricos e distribucionais sem perder as unidades experimentais nem ocultar decisões?

**Métodos**: Descrever registro de famílias, delineamento, roteamento, estimandos e auditoria. Comparar predições e inferências com os motores nativos nas mesmas observações e parametrizações. Usar dados simulados e os conjuntos de exemplo documentados; distinguir simulação de aplicação a dados reais. Reportar erros, motores indisponíveis, limites e versões.

**Resultados planejados**: matriz de capacidades, tabela de concordância numérica com tolerâncias pré-definidas, exemplos de contagem e proporção em fatorial de três fatores, diagnóstico DHARMa e rastreabilidade. Não há resultados disponíveis.

**Critérios de submissão**: R CMD check, testes de referência, documentação reproduzível, revisão dos gates e depósito da fonte versionada. Periódicos de software científico e estatística aplicada são opções a avaliar; não foi verificada adequação editorial específica.

## Artigo 2

**Título provisório**: Multiple comparisons and factorial compact-letter displays in generalized agricultural models

**Questão**: Qual a calibração das comparações e dos agrupamentos por letras sob hipóteses nulas globais e parciais, com diferentes números de blocos?

**Métodos**: Estrutura ADEMP; cenários Poisson e binomial agrupado, blocos fixos e aleatórios quando suportados, 3, 4, 6, 10 e 20 blocos, ajustes por família e globais. Comparar Holm, Bonferroni, BH e BY, além de Tukey, Dunnett e mvt em famílias compatíveis. Definir verdade de cada contraste na escala testada. Medir FWER, FDR, cobertura, não estimabilidade, coerência de letras e falhas, com incerteza Monte Carlo e análise de sensibilidade ao tratamento das falhas. Não concluir equivalência a partir de letras comuns.

**Resultados planejados**: tabelas de calibração por cenário e exemplos fatoriais. Não há estimativas numéricas nesta versão. Protocolos acumulados das fases 05, 06 e 11B devem ser conferidos quanto à cobertura de todos os cruzamentos.

## Artigo 3

**Título provisório**: Fixed-reference bootstrap and uncertainty in agricultural generalized models with few blocks

**Questão**: Como a unidade de reamostragem e o número de blocos afetam a cobertura dos estimandos e a estabilidade das letras?

**Métodos**: Comparar bootstrap paramétrico e de conglomerados, percentil e BCa somente onde o jackknife por unidade independente é defensável. Fixar a população de referência. Avaliar cobertura, largura, viés, falhas, sensibilidade a singularidade e número de réplicas. Reportar separadamente frequência de compartilhamento de letras e inferência confirmatória. Incluir centis Gamma em motores distribucionais elegíveis. Wild cluster e BCa paramétrico não serão avaliados como implementações existentes.

**Resultados planejados**: cobertura por cenário com limites de Monte Carlo, taxa de falhas e estudo de estabilidade. Nenhum resultado de simulação está disponível.

## Reprodutibilidade comum

Congelar cenários, estimandos, versões, sementes e critérios antes de examinar os resultados. Registrar alterações como novos protocolos. Publicar scripts, manifestos, evidências e resultados negativos; não excluir réplicas silenciosamente. As propostas não pressupõem aprovação do pacote, superioridade de um motor ou aceitação editorial.
