# Validação documental da versão candidata

1. Instale a versão candidata e as dependências indicadas em DESCRIPTION. Instale separadamente pkgdown, roxygen2 e Quarto CLI caso sejam necessários. Não regenere NAMESPACE ou man/ sem revisar o diff: parte das páginas Rd é mantida manualmente e as anotações roxygen ainda são incompletas.
2. Execute `tools/local_validate.R` em modo `full all` conforme `VALIDACAO_WINDOWS_11.md`. A tarefa `documentation` compara os nomes dos argumentos documentados com as funções instaladas via R, extrai e analisa sintaticamente os exemplos das vinhetas e os tutoriais atuais. O build completo e o check fazem a verificação de documentação e dos exemplos; execução de scripts em `inst/examples` constitui evidência separada.
3. Confira os HTML da instalação e do pkgdown. Inspecione as equações, tabelas, letras gregas, links, títulos, referências e navegação. A compilação não demonstra a correção estatística dos exemplos.
4. Para renderizar os tutoriais sem executar exemplos, na raiz do pacote use `quarto render inst/cheatsheet/candidate-tutorial-PT.qmd --to html` e o equivalente em EN. Para PDF, use `--to pdf` com LuaLaTeX instalado. Execute em uma cópia fora da fonte congelada. Não altere eval para true até verificar dependências e os scripts correspondentes. A renderização sem execução não gera evidência numérica.
5. Os antigos arquivos HTML, PDF e PNG são históricos e não devem ser publicados como documentação atual. O índice de API e os guias rápidos atuais não dependem de R para leitura.

Referências de implementação: https://pkgdown.r-lib.org/reference/build_articles.html e https://pkgdown.r-lib.org/reference/build_reference.html (consultadas em 12 de dezembro de 2026). Não foi executado pkgdown neste ambiente.
