# Subfase 08D Consolidação das tabelas e exportações

Versão 0.8.0.9004, candidata de desenvolvimento. Base: 0.8.0.9003.

## Implementação

- Novo argumento opcional `publication_args` de `agri_workflow()`: prepara as tabelas armazenadas depois da inferência, sem escrever arquivos ou refazer análises. O campo `publication` contém status, razão e snapshot em `tables`. A preparação é auditada.
- Nova função `agri_export_table_batch()`: usa o mesmo snapshot nos formatos DOCX, HTML, XLSX e TEX, com manifesto e registro comum de disponibilidade. Cada formato é tentado separadamente, inclusive quando uma dependência opcional está ausente. Os destinos existentes são bloqueados por padrão.
- Isolamento de falhas de formatação por tabela; os dados de origem continuam no objeto original. Valores de P infinitos são sinalizados como INVALID na apresentação, sem alteração do valor original.
- Inclusão dos registros de falhas inferenciais e disponibilidade gráfica nas tabelas quando existentes, além do registro de preparação no relatório Markdown.
- Documentação Rd, NEWS, vinhetas em português e inglês, exemplo fatorial de contagem e proporção agrupada e quatro blocos de testes escritos.

## Uso local

```r
# w deve ser um workflow executado com publication_args = list(language = "pt")
dir.create("resultados", showWarnings = FALSE)
m <- agri_export_table_batch(w$publication$tables, "resultados")
print(m)
attr(m, "availability")
```

## Limitações e decisões

A criação do snapshot é opcional. A interface de exportação individual não foi removida. Não há ajuste inferencial novo. O processamento de cada formato é independente, mas a substituição de arquivos autorizada não é transacional. O manifesto não é gravado automaticamente. A correspondência visual com agriExpFlow, os símbolos gregos, a paginação e a leitura dos arquivos devem ser conferidos no PC local. A etapa de múltiplas respostas ainda não está implementada; cada resposta deverá possuir identidade própria para evitar colisões. Nenhum documento ou figura foi renderizado nesta sessão. Não foi executado R CMD check, teste testthat ou simulação porque o R não está instalado e a validação será local conforme a orientação do usuário.

## Próxima subfase

09A Contratos de bootstrap e preservação das unidades experimentais. Revisar reamostragem paramétrica e por cluster, população de referência, identificação dos estratos, sementes e registro de falhas. Versão prevista 0.9.0.9001.

## Evidência estática

```text
R-like files checked: 133
Exports checked: 84
Functions defined in R/: 310
Rd aliases: 101
Datasets: 18
Vignettes: 23

STATIC CHECK: PASS
```
