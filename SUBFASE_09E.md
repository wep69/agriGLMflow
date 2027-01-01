# Subfase 09E Consolidação do bootstrap

Versão 0.9.0.9005, candidata de desenvolvimento. Base: ZIP 0.9.0.9004.

## Alterações

- `bootstrap_args` é uma lista explícita de tarefas nomeadas no workflow. Cada tarefa registra operação, opções, resultado, status e falhas. Não depende da Anodev, não substitui letras ou contrastes analíticos e não altera o modelo selecionado. Operações: resample, distribution, means, contrasts, cld. As duas últimas operações escalares de médias e contrastes usam os adaptadores emmeans compatíveis, com ajuste de P não aplicado aos intervalos bootstrap.
- O executor comum processa os resultados intermediários em lotes de no mínimo 64 réplicas ou o número de workers, se maior. Mantém as sementes e identidades na ordem original e libera os invólucros intermediários. A matriz e a lista de valores bem-sucedidos são preservadas por compatibilidade; a memória não é limitada de forma absoluta. Resultados não numéricos ou não finitos passam a ser falhas de estatística.
- Novas funções `agri_plot_bootstrap()` e `agri_plot_cld_stability()` para distribuições empíricas e matrizes de compartilhamento. Não recalculam inferência. Frequências indisponíveis não são transformadas em zero. O workflow registra a indisponibilidade de uma figura automática com mais de doze alvos ou famílias. A seleção explícita permite gerar painéis menores.
- Integração aos relatórios, auditoria e tabelas de publicação, incluindo registros das réplicas e do jackknife quando disponíveis. As tabelas anteriores são preservadas.
- Roteiro local `inst/simulation/bootstrap_validation_09e.R` reúne quatro protocolos existentes, não altera a bateria congelada e registra evidência por tarefa. O manifesto de execução não certifica resultados científicos.
- Foram escritos quatro blocos de testes. A conferência visual, os testes unitários, a comparação serial e PSOCK, o consumo de memória, a cobertura e a calibração continuam pendentes. O BCa paramétrico, o BCa multiestrato, o wild cluster bootstrap e intervalos simultâneos bootstrap permanecem desabilitados. Os testes de cobertura BCa e em modelos mistos precisam de protocolos complementares.

## Validação e próxima fase

O checker Python verifica delimitadores, exports, aliases, metadados e outras convenções estáticas. Não é um parser ou executor R. Nenhum teste em R, simulação ou renderização foi realizado. Os nove critérios específicos da subfase constam em `inst/metadata/bootstrap_gates_09E.csv`. Os protocolos de cobertura anteriores permanecem separados dos protocolos de FWER e FDR sob hipóteses conhecidas. A execução e a aprovação científica são gates distintos.

Fase 10A: contratos do fluxo de múltiplas respostas, seleção explícita ou triagem auditada por resposta, isolamento de falhas e preservação do delineamento, dos denominadores e da família de hipóteses.
