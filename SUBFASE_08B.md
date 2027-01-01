# Subfase 08B Exportação de tabelas em Word e HTML

Versão 0.8.0.9002, derivada do arquivo agriGLMflow_0.8.0.9001_source.zip.

## Implementação

- `agri_export_tables()` recebe uma saída registrada ou uma visualização preparada na fase 08A. Não reajusta modelos nem recalcula testes.
- DOCX editável via flextable e officer, ambos em Suggests; A4 paisagem por padrão, tema booktabs, cabeçalhos repetidos e notas em parágrafos editáveis abaixo das tabelas. A orientação pode ser alterada.
- HTML autocontido, UTF-8, sem JavaScript, com escape de conteúdo, cabeçalhos semânticos, alinhamento numérico e rolagem horizontal.
- Identificadores de linhas não sequenciais, letras e valores de P formatados preservados. As notas registradas distinguem ajustes de P e IC quando disponíveis.
- Documento combinado ou arquivos separados; registro de disponibilidade incluído mesmo para resultados ausentes. O manifesto distingue arquivos gravados, bloqueados e com falha.
- Destinos existentes são bloqueados por padrão. A escrita é preparada em arquivo temporário antes da cópia; a substituição explicitamente autorizada não é transacional. Não executar gravações concorrentes no mesmo destino.
- `agri_export(what = "publication")` encaminha para a nova interface, retornando o manifesto; modos anteriores mantidos.

## Fontes técnicas consultadas

- https://davidgohel.github.io/flextable/reference/flextable.html
- https://davidgohel.github.io/flextable/reference/set_header_labels.html
- https://davidgohel.github.io/flextable/reference/set_table_properties.html
- https://davidgohel.github.io/flextable/reference/body_add_flextable.html
- https://davidgohel.github.io/officer/reference/read_docx.html
- https://davidgohel.github.io/officer/reference/body_set_default_section.html

## Validação

Cinco blocos de testes escritos em `tests/testthat/test-publication-export-08b.R`. O exemplo `inst/examples/publication_export_08b.R` contempla contagem e proporção binomial agrupada. Oito gates em `inst/metadata/publication_gates_08B.csv`, todos pendentes de execução local.

A verificação estática foi executada; não constitui análise sintática completa ou validação funcional em R. R e Rscript não estão presentes. Nenhum DOCX, HTML de exemplo ou figura foi renderizado. Conferir localmente a compatibilidade das APIs instaladas, a abertura dos documentos, a editabilidade, os símbolos gregos, a largura de tabelas extensas, a paginação, os cabeçalhos repetidos e a identidade visual com agriExpFlow. A apresentação Word pode exigir ajuste manual para tabelas muito largas. A precisão integral permanece no objeto original; os documentos usam a apresentação formatada. Excel e LaTeX permanecem para a próxima subfase.

## Próxima subfase

08C Exportação Excel e LaTeX, com valores numéricos originais em planilhas, notas, escape de caracteres especiais e testes de integridade.
