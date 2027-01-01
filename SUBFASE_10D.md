# Subfase 10D. Consolidação das múltiplas respostas

Versão de desenvolvimento 0.10.0.9004, baseada no ZIP 0.10.0.9003. A API pública mantém 94 exportações.

## Alterações

- `adjustment_args` opcional em `agri_multiresponse()` valida uma família de hipóteses antes dos ajustes e registra o plano e seu resultado. O comportamento padrão permanece sem correção entre respostas. Não altera as letras, os IC ou os valores de P internos.
- As tabelas, mapas e relatórios reutilizam o ajuste registrado. O relatório Markdown inclui disponibilidade, Anodev, médias e hipóteses entre respostas sem reajustes.
- Contagem de observações não comprova identidade de linhas. A consolidação e os ajustes entre respostas exigem `verified_model_frame`; outros motores ou ajustes sem identificação verificável permanecem disponíveis no objeto para inspeção, com estado `row_mapping_unverified` ou `row_count_unverified`. A regra é deliberadamente conservadora. A verificação de identidade para motores opcionais ainda é pendente; não se afirma que todos os motores tenham inferência em lote liberada.
- A validação de opções de bootstrap precede a avaliação de paralelismo aninhado. Não há execução silenciosa de trabalhos paralelos adicionais.
- Quatro blocos de testes escritos. Roteiro complementar de validação serial/PSOCK e multiplicidade com 30 cenários e 120 combinações cenário/método, preservados da 10B. O modo completo usa 2.000 réplicas por cenário. Limites de falha e de erro tipo I são critérios de engenharia de 5% e 7,5%, não garantias de controle teórico. FDR usa limites de Hoeffding para FDP em [0,1]; FWER e falhas usam intervalos binomiais exatos. Resultados ausentes são incluídos nos limites de pior/melhor caso. Os limites são por cenário, não simultâneos. A aprovação pontual de um cenário não certifica a versão.

## Validação disponível

`python tools/static_check.py` executado com PASS: 158 arquivos R-like, 344 funções definidas, 94 exportações, 111 aliases Rd, 18 datasets e 23 vinhetas. R e Rscript não estão disponíveis. Nenhum teste testthat, instalação, simulação, renderização ou check R foi executado. Nenhuma figura foi produzida.

## Validação local

Instalar a versão candidata no PC, com dependências e ambiente R configurados. Executar primeiro os testes unitários e a validação serial/PSOCK, depois a calibração completa. Usar diretórios inéditos para preservar as evidências:

```r
library(agriGLMflow)
source(system.file("simulation", "multiresponse_validation_10d.R", package = "agriGLMflow"))
run_multiresponse_validation_10d("evidence_10d_smoke", mode = "smoke")
# Após corrigir eventuais problemas e revisar as evidências:
run_multiresponse_validation_10d("evidence_10d_full", mode = "full")
```

Inspecionar `execution_manifest.csv`, `serial_psock.rds`, `multiplicity.rds`, `multiplicity_summary.csv` e `multiplicity_gates.csv`. Um status de execução não significa aprovação científica. Os estados `preliminary`, `inconclusive`, `fail` e `execution_failed` não autorizam a liberação. Os sete gates desta subfase permanecem pendentes; a verificação dos motores opcionais ainda requer extensão de protocolo. As quatro regras do pacote permanecem vigentes.

## Próxima fase

11A. Preparação da candidata de lançamento, inventário cumulativo dos gates, validação local em Windows 11 e prevenção de promoção a 1.0.0 antes de evidência suficiente. A publicação não faz parte desta subfase.
