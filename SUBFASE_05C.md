# Subfase 05C. Estimabilidade e consistência das letras

Versão de origem 0.5.0.9002. Versão candidata 0.5.0.9003.

## Alterações

- Registro completo dos pares planejados em `agri_cld_pair_ledger`, inclusive famílias bloqueadas. Pares com células vazias não recebem P. Para outros pares, valores brutos finitos do motor podem constar em `p.value.exploratory`, exclusivamente para auditoria. Não há redução da família, ajuste confirmatório parcial nem letras parciais.
- `agri_cld_membership` preserva as matrizes lógicas de pertencimento por família. Símbolos compostos são separados por `|`, sem inferir compartilhamento por caracteres isolados. Empates nas estimativas seguem a ordem declarada dos níveis. O alfabeto grego inclui os símbolos alfa seguidos por números após os 24 símbolos iniciais, em conformidade com a sequência consultada do agriExpFlow. O prefixo de contingência do multcompView permanece para esgotamento extremo dos símbolos.
- O novo módulo `R/factorial-estimability.R` distingue a disponibilidade do contraste da estimabilidade de suas médias. O bloqueio global de modelos inadmissíveis não foi relaxado, inclusive para modelos de posto deficiente. Nenhuma inferência para esses modelos foi certificada.
- Quatro blocos de testes escritos, incluindo 27 níveis, empates, pares indisponíveis e três fatores com contagem e proporção agrupada.
- Executor complementar de 60 cenários (duas famílias, cinco números de blocos, duas configurações de hipótese, três ajustes globais) com 24 pares planejados por réplica. Usa blocos fixos e hipótese na escala da ligação; FWER para Holm e nula global, FDP médio para BH e BY sob nula parcial. Mantém falhas no denominador e registra sementes e incerteza de Monte Carlo. Não altera a grade original de simulação.

## Validação real

`python tools/static_check.py` retornou PASS: 111 arquivos R-like, 262 funções definidas, 70 exportações, 87 aliases, 18 datasets, 23 vinhetas. A verificação é lexical e estrutural, não execução de R. R e Rscript indisponíveis; testes, simulação, R CMD check e compilação das vinhetas não executados. Nenhuma figura produzida. API pública preservada; novos atributos e delimitador em casos de símbolos compostos podem afetar consumidores que comparam objetos estritamente ou separam caracteres individualmente.

## Referências técnicas

- emmeans: https://cran.r-project.org/web/packages/emmeans/refman/emmeans.html (estimabilidade, escalas, ajuste de P).
- multcompView: https://cran.r-project.org/web/packages/multcompView/refman/multcompView.html (LetterMatrix e símbolos compostos).
- agriExpFlow: https://github.com/wep69/agriExpFlow/blob/1585a1f15d466700966b656fc856719b51073bdb/R/utils.R (sequência dos alfabetos, consultada na subfase 05A).

## Próxima subfase

05D. Encerramento da Fase 05, integração de tabelas de letras e auditoria com o workflow, revisão das interfaces de desdobramento e preparação dos contrastes planejados da Fase 06. A validação numérica cumulativa será realizada no PC local.
