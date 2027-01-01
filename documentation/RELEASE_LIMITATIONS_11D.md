# Limitações e requisitos de liberação

Versão 0.99.0.9004. Esta auditoria verifica a fonte, não o desempenho dos algoritmos. Os 212 registros originais continuam pendentes de revisão local. Os 13 vínculos da subfase 11B não constituem aprovação de seus gates. A tabela release_gate_review_11D.csv conserva inclusive os campos específicos de cada registro original, em JSON, para evitar perda de escopo ou métrica na consolidação.

## Quatro regras fundamentais

| Regra | Evidência estática na fonte | Limitação a verificar localmente |
|---|---|---|
| Delineamento antes do modelo | R/workflow.R prepara delineamento, resposta e fórmula; R/fit-model.R chama .check_fixed_blocks | Cobertura dos estratos, incluindo parcelas subdivididas, subsubdivididas, repetidas e ambientes |
| Suporte da resposta limita famílias | R/model-contracts.R, .check_family_support; R/family-scan.R | Casos-limite, pesos, denominadores e ligações em cada motor |
| Motor não perde unidades | R/engine-router.R e R/model-contracts.R bloqueiam estruturas não implementadas; R/multiresponse.R verifica identidade de linhas | Identidade em todos os motores opcionais, refits e bootstrap; estruturas aleatórias distribucionais bloqueadas |
| Decisões registradas e auditáveis | R/fit-model.R e R/workflow.R registram suporte, motor, família, seleção e falhas; R/family-scan.R mantém AIC descritivo | Revisar logs de falhas, opções e reprodutibilidade em execuções completas |

As quatro regras têm mecanismos implementados, sem certificação geral de que toda rota os respeita. Não se deve liberar uma função em escopo não testado apenas por existir um adaptador.

## Escopos e pendências

| Prioridade | Escopo | Restrição ou evidência exigida |
|---|---|---|
| Alta | R CMD check | Zero ERROR e WARNING, revisão individual das NOTE; nenhum resultado R disponível |
| Alta | Anodev | Calibração em estratos hierárquicos e poucos blocos; testes por componente dependem do motor e hipótese |
| Alta | GAMLSS e gamlss2 | Efeitos aleatórios bloqueados; oito famílias experimentais exigem benchmarks e calibração; contrastes e letras não generalizados |
| Alta | VGAM | Letras por categoria bloqueadas; inferência de composições e respostas agrupadas não generalizada |
| Alta | DHARMa | Calibração de simulações externas, identidade das linhas e quantis por família; autocorrelação requer alinhamento |
| Alta | Bootstrap | BCa paramétrico e multiestrato, wild cluster bootstrap e IC simultâneos não habilitados; cobertura em modelos mistos e com poucos blocos depende de simulação |
| Alta | Multiplicidade | FWER e FDR de hipóteses planejadas, letras e intervalos dependem da calibração; ajustes entre respostas não são ajustes de letras |
| Alta | Simulação | Nem todos os 188 cenários possuem estatística inferencial final (por exemplo, 03_positive_family.R gera dados); execução do runner não basta. Conferir métricas, estimabilidade, perdas e MC por cenário |
| Alta | PSOCK | Testar equivalência serial e paralela, dependências e identidade das linhas por motor; mesma versão do pacote não garante igualdade de bibliotecas |
| Média | API | 66 nomes originais preservados; 53 assinaturas textualmente iguais e 13 alterações por adição ou default; conferir semântica, depreciações e retornos, inclusive mudança de escala padrão de letras e bloqueios de segurança |
| Média | Documentação | 25 vinhetas e tutoriais ainda não compilados; roxygen2 e Rd não totalmente sincronizados; referências não reverificadas nesta etapa |
| Média | Exportações | Testes de renderização, revisão de snapshots, editabilidade, precisão do Excel e equivalência visual com agriExpFlow pendentes |
| Média | Dependências | Versões efetivas, origens e ferramentas externas devem ser registradas; não existe lockfile reproduzido; gamlss2 no R-universe requer verificação para eventual CRAN |
| Baixa | Portabilidade | A checagem SHA-256 foi exercitada em Python, mas PowerShell e Windows não foram executados aqui |

A aprovação local exige evidência positiva para os recursos ativos, demonstração dos bloqueios intencionais, correções versionadas e reexecução dos testes afetados. Um protocolo incompleto não pode ser marcado como aprovado. Um recurso que não atingir os critérios deve ter seu escopo revisto de forma explícita, com justificativa, teste e documentação; não se altera a tolerância após observar o resultado para obter aprovação. Publicação no CRAN é independente da liberação 1.0.0.
