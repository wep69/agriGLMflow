# Subfase 10A Análise independente de múltiplas respostas

Versão de origem: 0.9.0.9005. Versão candidata: 0.10.0.9001.

## Implementação

A função pública `agri_multiresponse()` executa `agri_workflow()` separadamente por coluna resposta, com delineamento comum validado antes dos ajustes. A lista `response_args` recebe família, denominador binomial e opções específicas; `workflow_args` fornece opções comuns. A substituição é por argumento inteiro, sem mesclar listas de parâmetros de modelos diferentes. A seleção automática mantém os critérios anteriores: somente candidato admissível único, nunca mínimo AIC ou significância isolada. Quando a seleção é desabilitada, a triagem pode ser executada sem ajuste. A recuperação de metadados após erro de ajuste tenta somente a triagem de suporte, sem reajuste de outro modelo.

O lote preserva a ordem das respostas, resultados individuais, tabela de triagem por resposta, sementes e auditoria consolidada. Falhas por resposta são registradas. Dados ausentes da resposta ou denominador bloqueiam essa resposta. Dados ausentes do delineamento comum impedem o lote. Não há exclusão ou imputação automática. A estrutura original e os termos fixos e aleatórios são comparados. Quando disponíveis, o número de observações e as identidades das linhas do model.frame são conferidos. Esta última conferência foi limitada aos motores stats, brglm2, lme4 e glmmTMB; os demais exigem revisão local.

O modo PSOCK preatribui sementes e exige a mesma versão instalada do pacote. Não permite paralelismo aninhado de bootstrap. Erros de infraestrutura PSOCK ou de configuração global interrompem o lote; não há fallback silencioso. A ordem de respostas determina a atribuição das sementes. A carga de memória dos objetos completos ainda não foi mensurada.

## Validação

O comando `python tools/static_check.py` foi executado e retornou PASS: 150 arquivos R-like, 90 exportações, 335 funções, 107 aliases Rd, 18 datasets, 23 vinhetas. Seis blocos de testes foram escritos, incluindo comparações com glm nativo, falhas individuais, triagem sem ajuste, estado RNG, PSOCK e estrutura aleatória glmmTMB. O exemplo `inst/examples/multiresponse_10a.R` contempla contagem, proporção binomial e resposta contínua em fatorial de três fatores com blocos fixos. A grade `inst/metadata/multiresponse_gates_10A.csv` contém oito critérios, todos pendentes de validação ou extensão.

R e Rscript não estão disponíveis. Nenhum teste em R, check CRAN, simulação ou renderização foi executado. Não há certificação de desempenho ou de compatibilidade numérica. Verificar especialmente a equivalência serial/PSOCK, os identificadores de linhas por motor e as estruturas hierárquicas no Windows 11. Os skills personalizados científicos citados na solicitação inicial não foram executados nesta subfase; foi aplicada revisão direta do código, dos testes e dos contratos existentes.

## Limites e próximas ações

Esta interface trabalha com colunas escalares analisadas separadamente, não modelos multivariados conjuntos. Não realiza FDR ou Holm entre respostas; não consolida letras lado a lado nem exporta planilhas separadas por resposta. Não autoriza alterações de delineamento por variável, seleção automática por AIC ou redução de modelos que falham. A interface herda as restrições de inferência e de identificação do processo da resposta do workflow existente. A subfase 10B deve definir a família de hipóteses entre respostas, manter o denominador de testes planejados e distinguir valores de P brutos, internos e externos. A subfase seguinte deve consolidar tabelas, gráficos e exportações.
