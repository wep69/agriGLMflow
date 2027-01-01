# Subfase 08A Tabelas científicas para publicação

Versão 0.8.0.9001. Base 0.7.0.9003.

## Implementação

- `agri_publication_tables()` organiza resultados existentes de Anodev, médias, letras, contrastes, parâmetros distribucionais, probabilidades, GAIC, comparação de modelos e diagnósticos, sem reajustar modelos ou recalcular testes. As saídas distribucionais e categóricas podem ser fornecidas diretamente; não são geradas automaticamente.
- Cada tabela possui `data` original, `display` formatado, `headers`, `notes`, `metadata` e `kind`. As notas usam os metadados registrados e distinguem escalas, estimandos, ajuste dos testes e ajuste dos intervalos. As mensagens originais do motor não são traduzidas automaticamente. A versão formatada não deve ser usada em cálculos.
- Valores ausentes são apresentados como ND em português e NA em inglês. Valores de P abaixo da resolução são indicados pelo limite de exibição, sem alterar o valor numérico. A formatação só se aplica a nomes de colunas estatísticas reconhecidos. Nomes e ordem originais são preservados, inclusive linhas de ANOVA nativa e letras. Colunas aninhadas não são suportadas na apresentação.
- O registro de disponibilidade distingue tabelas presentes e ausentes. Não certifica a validade inferencial das linhas existentes. Diagnósticos continuam exploratórios; critérios de informação continuam descritivos. Nenhuma hipótese é selecionada pela função.
- Mantidos os exportadores legados. Word, Excel, LaTeX e HTML serão tratados nas subfases seguintes.

## Harmonização

Conferido o código de `expflow_tidy()` e `expflow_report()` no repositório irmão, commit `1585a1f15d466700966b656fc856719b51073bdb`, arquivo `R/report-audit.R`. Fonte: https://github.com/wep69/agriExpFlow/blob/1585a1f15d466700966b656fc856719b51073bdb/R/report-audit.R . Preservação de tabelas e contexto inferencial é compatível com a abordagem do pacote irmão. Não se afirma identidade integral de cabeçalhos, nomes de colunas ou estilo dos documentos exportados.

## Evidência e validação

O checker estático foi executado e aprovou 127 arquivos R-like, 82 exportações, 296 funções definidas, 99 aliases Rd, 18 datasets e 23 vinhetas. Foram escritos cinco blocos de testes e sete gates locais. O exemplo `inst/examples/publication_tables_08a.R` usa um fatorial com três fatores, contagem Poisson e proporção binomial agrupada. Nenhum teste R, simulação, compilação de vinheta ou figura foi executado. A validação estática não é um parser R nem demonstra correção funcional. Não há certificação CRAN.

## Próxima subfase 08B

Implementar exportação de tabelas Word e HTML, com notas, cabeçalhos, preservação de letras e controle de colisões. Excel e LaTeX serão tratados na sequência. Validar localmente a editabilidade, a formatação, os caracteres gregos e as dependências opcionais.
