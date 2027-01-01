# Subfase 08C

Versão 0.8.0.9003, candidata de desenvolvimento. Base: ZIP 0.8.0.9002.

## Implementação

- `agri_export_tables()` aceita `format = "xlsx"` e `format = "tex"`, inclusive por `agri_export(what = "publication")`. Mantém os formatos anteriores e seus argumentos.
- Excel usa `openxlsx` em Suggests, exigido somente nesse formato. Abas `raw_` contêm dados originais sem arredondamento deliberado, com posição de linha; abas `view_` contêm texto formatado; `notes` mapeia nomes de abas, títulos e notas estatísticas. A disponibilidade é registrada. Nomes de abas são limitados a 31 caracteres e desambiguados. Texto com aparência de fórmula é tratado como texto. Valores ausentes numéricos ficam em branco; Inf, -Inf e NaN são texto; classes especiais são texto. Limites do Excel são verificados. O Excel oferece cerca de 15 algarismos significativos, portanto o objeto R continua sendo a referência integral.
- LaTeX produz fonte UTF-8 independente com booktabs, longtable, cabeçalhos repetidos e notas. Escapa caracteres reservados em células, rótulos e notas. Requer LuaLaTeX ou XeLaTeX e fontes Unicode. Tabelas largas exigem inspeção local; quebras de linha em células são convertidas em espaços.
- Exportação em lote, proteção contra sobrescrita, registro de indisponibilidade, manifesto e avisos reaproveitam a infraestrutura anterior. Arquivos são preparados temporariamente, mas a substituição autorizada não é transacional.

## Evidência desta execução

Cinco blocos de testes escritos, nove gates locais registrados, exemplo reproduzível, documentação Rd, duas vinhetas e NEWS atualizados. Checker Python executado: consultar `agriGLMflow_static_validation.txt`. Nenhuma execução em R, compilação LaTeX, abertura de planilha ou renderização foi realizada. A validação estática não garante compatibilidade da API do openxlsx nem qualidade visual ou precisão de leitura. Nenhum resultado inferencial foi recalculado e nenhuma figura foi produzida.

## Documentação oficial consultada

- https://ycphs.github.io/openxlsx/reference/writeData.html
- https://ycphs.github.io/openxlsx/reference/addStyle.html
- https://ycphs.github.io/openxlsx/reference/writeFormula.html
- https://ycphs.github.io/openxlsx/reference/freezePane.html
- https://ycphs.github.io/openxlsx/reference/read.xlsx.html

## Próxima subfase 08D

Consolidação da Fase 08, revisão de metadados, integração de todos os formatos, testes locais de round trip e preparação das tabelas de múltiplas respostas, sem executar a validação numérica neste ambiente.
