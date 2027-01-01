# Subfase 10C. Resultados consolidados de múltiplas respostas

Base: 0.10.0.9002. Candidata de desenvolvimento: 0.10.0.9003.

## Implementação

- `agri_multiresponse_tables()` prepara uma única coleção de tabelas de publicação, com índice de respostas, estado do lote, auditoria, triagem, resultados individuais, Anodev consolidada, médias e letras alinhadas pelas chaves dos fatores e testes entre respostas explicitamente fornecidos.
- A consolidação preserva escalas originais, nomes de colunas e metadados individuais. As letras não comparam variáveis resposta. Células ausentes e respostas inadmissíveis ficam identificadas. A Anodev consolidada inclui somente tabelas padronizadas disponíveis; as demais permanecem nas saídas individuais quando admissíveis.
- `agri_publication_tables()` aceita diretamente objetos de múltiplas respostas e de ajustes entre respostas. Os valores de P entre e dentro das respostas recebem formatação própria, sem alteração dos dados originais.
- `agri_export_responses()` exporta um arquivo Excel por resposta, incluindo as notas, estados e identificação. A exportação conjunta reutiliza `agri_export_table_batch()` em DOCX, HTML, XLSX e TEX. Os códigos r001, r002 etc. evitam conflitos decorrentes de nomes originais de respostas.
- `agri_plot_multiresponse()` prepara um mapa de decisões de uma família planejada ou uma lista de forest plots separados por resposta. As cores distinguem rejeição, não rejeição e indisponibilidade. Espaços vazios representam hipóteses não planejadas. Não há escala comum de efeitos. Nenhuma figura foi renderizada.
- A associação do ajuste ao lote é conferida reconstruindo somente a correção determinística dos valores de P armazenados. Nenhum modelo ou teste é reajustado; os intervalos e letras originais permanecem inalterados.

## Evidência e pendências

Checker Python original executado com sucesso: 156 arquivos, 94 exportações, 343 definições e 111 aliases Rd. As 23 vinhetas e os 18 conjuntos de dados foram preservados. O checker verifica delimitadores, exportações, aliases e metadados, não interpreta o código R nem certifica a inferência.

Cinco blocos testthat foram escritos, incluindo correspondência por chaves, respostas indisponíveis, associação do ajuste, exportação Excel com isolamento e gráficos em escalas distintas. O exemplo `inst/examples/multiresponse_10c.R` contempla contagem e proporção binomial em fatorial de três fatores. Oito gates foram registrados em `inst/metadata/multiresponse_gates_10C.csv`.

R não está disponível neste ambiente; nenhum teste R, compilação de vinheta, exportação Word/Excel/LaTeX ou renderização foi executado. As rotinas novas e a compatibilidade entre motores dependem do PC local. O quadro lado a lado aceita somente estimandos escalares identificáveis e chaves compatíveis; probabilidades por categoria e parâmetros distribucionais múltiplos permanecem em tabelas individuais, não são convertidos em médias genéricas. A exportação individual usa um arquivo por resposta, enquanto a consolidada usa abas por tabela. A conferência visual e a precisão do Excel estão pendentes. Nenhuma alteração remota no GitHub foi realizada.

Próxima subfase proposta: 10D, integração final das múltiplas respostas, revisão dos protocolos e preparação da validação cumulativa no Windows 11.
