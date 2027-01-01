# Subfase 06B. Comparações múltiplas e inferência simultânea

Versão 0.6.0.9002, baseada na versão 0.6.0.9001. Desenvolvimento estático, conforme a orientação de validação final no PC local.

## Implementação

- Nova função `agri_simultaneous_contrasts()` para comparações pareadas, com controle explícito e contrastes planejados, em uma família simples ou em desdobramentos de até três fatores. Mantém a matriz de covariância do modelo original, sem reajustes nem decisões automáticas por P.
- Ajuste Tukey por família completa de pares, aproximação `dunnettx` por família de comparações com controle, `mvt` para integração multivariada, e ajustes gerais Holm, Bonferroni, Sidak, BH, BY e none. Escopo global reúne todos os contrastes solicitados, não aplica Tukey ou dunnettx a múltiplos estratos. O novo padrão para controle é mvt; a interface antiga permanece disponível e recebe proteção contra índices de controle fracionários.
- Intervalos pontuais ou simultâneos, com ajuste e nível registrados separadamente dos testes. Os intervalos automáticos para Holm, BH e BY são pontuais. Nenhuma garantia de cobertura simultânea é atribuída ao FDR. Rejeição na nova interface usa P ajustado estritamente menor que alfa, em consonância com as letras fatoriais existentes.
- Semente privada para integração multivariada, verificação dos graus de liberdade, bloqueio de heterogeneidade de graus de liberdade no mvt, verificação da ordem das linhas, confirmação dos ajustes efetivamente reportados pelo backend. Células vazias bloqueiam a solicitação; testes incompletos omitem todos os P ajustados e os intervalos. O contraste nativo permanece disponível para auditoria. Sem letras automáticas para contrastes arbitrários.
- Metadados do delineamento, contagem de unidades por estrato, coeficientes planejados, escala, alfa, tamanho das famílias, ajuste solicitado e efetivo e semente. Alertas para poucos blocos e pressupostos de dependência.
- Sete blocos de testes escritos, incluindo referências emmeans, multcomp e p.adjust, exemplos de contagem e binomial agrupada com três fatores, documentação Rd, roxygen e notas em português e inglês. Dez gates locais.

## Verificações e limitações

Checker Python original executado com PASS: 117 arquivos R-like, 274 funções, 72 exports, 89 aliases Rd, 18 datasets e 23 vinhetas. O checker não executa nem interpreta R. R e Rscript indisponíveis; nenhum teste numérico, simulação, R CMD check ou compilação de vinhetas foi executado. A comparação com emmeans e multcomp está escrita, mas não demonstrada. A calibração de mvt, inclusive covariância singular de contrastes redundantes, a cobertura dos IC e a validação em modelos mistos dependem do PC local. Os testes de referência escritos abrangem modelos fixos. A compatibilidade dos motores escalares listados não foi demonstrada por execução. VGAM, GLMMadaptive e motores distribucionais não entram na nova interface. As rotinas antigas de letras permanecem sem mvt. As notas sobre controle de multiplicidade pressupõem testes marginais válidos. Não foram alterados os arquivos no GitHub. Nenhuma figura produzida.

Documentação oficial consultada: https://rvlenth.github.io/emmeans/articles/confidence-intervals.html ; https://rvlenth.github.io/emmeans/reference/emmc-functions.html ; https://rvlenth.github.io/emmeans/reference/contrast.html ; https://rvlenth.github.io/emmeans/reference/summary.emmGrid.html .

## Próxima subfase

06C. Integração de comparações ao workflow e auditoria das famílias. Revisar os caminhos legados de contrastes, procedimentos padronizados VGAM e GLMMadaptive, intervalos e calibração científica, preservando as restrições de cada motor.
