# Subfase 09C. Bootstrap distribucional e ampliação dos motores

Origem 0.9.0.9002; candidata 0.9.0.9003. Desenvolvimento experimental, sem validação computacional em R.

## Implementação

- Nova interface `agri_distribution_bootstrap()`, reutilizando executor comum, sementes por réplica, paralelização PSOCK e ledger. A referência permanece fixa; cada réplica mantém a fórmula, família, motor e estrutura do delineamento. O mapa dos estimandos identifica as linhas, os parâmetros, as probabilidades e as categorias.
- GAMLSS e gamlss2: sorteios das distribuições registradas, reajuste e predições naturais de mu, sigma, nu e tau quando ativos, centis e CDF. Somente efeitos fixos, delineamentos explícitos e modelos lineares com verificação de verossimilhança e espaço dos preditores. O gate pode impedir configurações mesmo dentro das oito famílias registradas. Nenhum parâmetro é tratado automaticamente como média da resposta.
- VGAM: adaptação para respostas categóricas fatoriais individuais, além de contagens escalares Poisson positivas, alteradas e inflacionadas de zeros, com opções padrão, verificação da matriz e resposta nativa e simulação da família. O antigo bootstrap de linhas não foi reabilitado. Modelos com contagens agrupadas, composições, censura ou outros simuladores continuam bloqueados nessa interface.
- GLMMadaptive: apenas Poisson com ligação log, um intercepto aleatório de bloco declarado, sem componente extra de zeros. Simulação nativa com novos efeitos aleatórios (`new_RE = TRUE`) e sem sorteios de MLE (`acount_MLEs_var = FALSE`). Predição marginal nativa, sujeita à precisão do backend. Modelos com estrutura complexa ou identidade de grupos não verificável são bloqueados.
- `agri_means()` e `agri_contrasts()` passam a oferecer o novo caminho escalar experimental para VGAM e GLMMadaptive elegíveis. Padronização com pesos iguais nas linhas originais e diferenças de médias. Contrastes requerem `adjust = "none"` explicitamente; não há valores de P ou ajuste simultâneo. O caminho categórico anterior não foi substituído. Os demais motores de emmeans ainda retornam intervalos analíticos quando recebem `bootstrap`.
- Intervalos percentil pontuais pela função da etapa 09B. O BCa permanece bloqueado para bootstrap paramétrico. Os gates de 95% de sucesso, caudas efetivas e classificação preliminar foram preservados. Ledgers e mapa de estimandos integrados às tabelas quando disponíveis. Não se estimou cobertura nem se atribuiu significância a partir dos intervalos.

## Referências de implementação verificadas

- GAMLSS2, predict: https://gamlss-dev.github.io/gamlss2/man/predict.gamlss2.html
- GLMMadaptive, MixMod methods: https://drizopoulos.github.io/GLMMadaptive/reference/methods.html
- VGAM, simulate.vlm: https://search.r-project.org/CRAN/refmans/VGAM/html/simulate.vlm.html

## Validação e pendências

Seis casos de teste previstos (cinco blocos escritos, um deles parametrizado para dois motores). Exemplo de centis Gamma em `inst/examples/bootstrap_distribution_09C.R`. Executor prospectivo de quatro configurações (dois motores e dois tamanhos amostrais) em `inst/simulation/bootstrap_coverage_09c.R`. O executor mantém falhas no denominador, registra limites de cobertura e incerteza Monte Carlo. O gerador exige gamlss.dist. A bateria congelada original não foi modificada. Oito gates em `inst/metadata/bootstrap_gates_09C.csv`, todos pendentes localmente.

A compatibilidade das estruturas internas de GAMLSS, gamlss2, VGAM e GLMMadaptive, incluindo a forma de retorno das simulações, a ordem das linhas e a calibração, não foi testada em R. Se o gate falhar, não há mudança automática de motor. A integração geral de bootstrap às médias e contrastes de emmeans, estabilidade das letras, calibração de todas as famílias e paralelização real continuam pendentes. Nenhum teste R, exemplo, simulação ou figura executado. Os skills personalizados solicitados não estavam disponíveis no catálogo consultado nas etapas anteriores; procedimentos equivalentes foram aplicados manualmente.

## Evidência estática


```text
R-like files checked: 141
Exports checked: 86
Functions defined in R/: 325
Rd aliases: 103
Datasets: 18
Vignettes: 23

STATIC CHECK: PASS
```
