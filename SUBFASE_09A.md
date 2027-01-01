# Subfase 09A Arquitetura do bootstrap

Versão 0.9.0.9001, baseada na versão 0.8.0.9004.

## Auditoria e mudanças

A rotina anterior selecionava o último identificador declarado, permitia reamostragem observacional sem delineamento, utilizava predições possivelmente avaliadas em populações diferentes e aceitava matrizes de coeficientes sem confirmar identidade e finitude. No binomial agrupado, a saída de simulação nativa podia ser atribuída diretamente à coluna de sucessos. As falhas eram omitidas da lista sem motivo individual.

A nova implementação em R/bootstrap-contracts.R e R/resampling.R restringe o bootstrap aos motores stats, lme4 e glmmTMB, com resposta numérica escalar. Para DIC/fatorial sem blocos, as linhas são reamostradas dentro de cada célula de tratamento, sob independência declarada. Para DBC, fatorial em blocos, parcelas subdivididas, subsubdivididas e faixas com blocos aleatórios, o bloco inteiro é a unidade de reamostragem. Os identificadores dos blocos sorteados são distintos e os identificadores internos são mantidos, pois as fórmulas declaradas usam interações com o bloco. O plano exige a fórmula original do delineamento; não se presume independência de unidades inferiores. Delineamentos com blocos fixos, cruzados, repetidos e multiambientes não têm adaptador de cluster nesta versão. Não se altera a estrutura para viabilizar um ajuste.

O bootstrap paramétrico usa simulação nativa, com as linhas originais fixas e conferência da matriz de sucessos e fracassos. Para lme4, re.form = NA simula novos efeitos aleatórios; glmmTMB usa a simulação nativa do ajuste. Quase-famílias não têm distribuição paramétrica especificada. Pesos e offsets externos, opções de subset, na.action, start e map ainda são bloqueados. Offsets expressos na fórmula com variáveis armazenadas são mantidos; a compatibilidade numérica será testada localmente.

As predições são avaliadas na mesma referência em todos os reajustes. Em modelos mistos, o alvo é a predição com efeitos aleatórios iguais a zero, não a integração populacional. Esta mudança em relação à predição condicional anterior é deliberada e registrada. Coeficientes e predições precisam ser finitos e manter identidade e dimensão. Os demais estimandos e motores permanecem indisponíveis nesta fase, incluindo GLMMadaptive, VGAM e GAMLSS2. Não se altera o bootstrap específico de probabilidades categóricas existente no VGAM.

O ledger contém uma linha por réplica, semente, estágio, motivo e avisos. Os campos públicos anteriores são mantidos. A matriz contém somente réplicas válidas, identificadas pelo número original. A taxa de sucesso usa todas as réplicas solicitadas. A ausência total de sucessos produz matriz vazia com colunas identificadas. Falhas acima de 5% bloqueiam uso confirmatório e R inferior a 1000 indica execução preliminar. Os limiares são critérios propostos, não garantias de validade. Não são calculados IC nesta versão. Poucos blocos geram aviso (menos de dez), sem seleção automática do método.

A execução serial é padrão; workers > 1 usa PSOCK com sementes previamente alocadas e o mesmo tipo de RNG. É necessário instalar a versão candidata no ambiente dos workers; igualdade numérica serial/paralela e funcionamento em Windows ainda não foram verificados. Não se promete igualdade bit a bit em bibliotecas ou plataformas diferentes.

## Referências técnicas consultadas

- R stats simulate: https://stat.ethz.ch/R-manual/R-devel/library/stats/html/simulate.html
- R stats family: https://stat.ethz.ch/R-manual/R-devel/library/stats/html/family.html
- lme4 simulate.merMod: https://lme4.github.io/lme4/reference/simulate.merMod.html
- glmmTMB manual: https://cran.r-project.org/web/packages/glmmTMB/refman/glmmTMB.html

## Validação e pendências

Seis blocos de testes foram escritos. O exemplo inst/examples/bootstrap_09A.R e o protocolo inst/metadata/bootstrap_gates_09A.csv orientam a validação local. O checker estático não executa R e não confirma a correção matemática. A disponibilidade dos motores, simulação agrupada, alinhamento das linhas, equivalência PSOCK e cobertura ainda exigem validação no PC local. Não foram produzidas figuras. Não há alegação de prontidão para CRAN.

Próxima subfase 09B: intervalos percentil e BCa com jackknife da unidade independente, médias e contrastes em referência fixa, registro de falhas e cobertura.
