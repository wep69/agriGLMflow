# Subfase 01D

Versão 0.1.0.9004, baseada no ZIP 0.1.0.9003.

## Alterações

- Novo módulo `R/inference-contracts.R`. Resultados post-hoc contêm `inference` e `audit`; tabelas contêm `agri_inference`. A CLD mantém o formato de data.frame e ganha atributos de auditoria. O workflow inclui os registros de inferência e mensagens de falha anteriormente descartadas.
- Registro do componente, escala solicitada, escala de apresentação (razão ou odds ratio quando identificada), alvo dos efeitos aleatórios, forma de padronização, argumentos do backend, grupos de comparações, contagem de linhas por grupo, graus de liberdade e anotações originais do emmeans. A contagem de linhas não certifica estimabilidade de todos os testes. Ajuste efetivo não informado pelo backend fica marcado como não reportado.
- `agri_predict()` mantém os valores e formas de retorno e acrescenta `agri_prediction`. O tipo legado `marginal` de glmmTMB/lme4 corresponde a efeitos aleatórios iguais a zero, não à integração populacional. GLMMadaptive distingue mean_subject, subject_specific e marginal. GAMLSS mu não é necessariamente a média da distribuição.
- A via padronizada VGAM/GLMMadaptive aceita fórmula simples ou nome, mas rejeita escala link, pesos customizados, contrastes não implementados e argumentos adicionais antes ignorados. Dunnett exige método explícito; o controle omitido gera aviso. Ajustes Holm/BH/BY solicitados para contrastes contra controle não são mais automaticamente substituídos por max-|t|. O método bootstrap existente continua experimental.
- O ajuste explícito de `agri_means()` é encaminhado ao resumo emmeans; quando omitido, preserva-se o comportamento anterior do backend. Ajustes e intervalos podem ter correções diferentes, conforme anotações do backend.
- Cinco blocos de testes novos; nenhum executado. API exportada preservada. Atributos novos podem afetar comparações estritas de objetos. Nenhuma figura criada.

## Referências oficiais consultadas em 2026-12-12

- emmeans, Transformations and link functions: https://rvlenth.github.io/emmeans/articles/transformations.html
- emmeans, Contrasts: https://rvlenth.github.io/emmeans/reference/contrast.html
- emmeans, Summaries: https://rvlenth.github.io/emmeans/reference/summary.emmGrid.html
- emmeans, Models supported: https://rvlenth.github.io/emmeans/articles/models.html (GAMLSS what = mu, sigma, nu, tau, sem suporte a suavizadores no parâmetro selecionado).
- glmmTMB, Prediction: https://glmmtmb.github.io/glmmTMB/reference/predict.glmmTMB.html
- GLMMadaptive, MixMod Methods: https://drizopoulos.github.io/GLMMadaptive/reference/methods.html

## Exemplo para validação local

```r
library(agriGLMflow)
d <- expand.grid(a = factor(letters[1:3]), b = factor(letters[1:2]), rep = 1:5)
d$y <- as.integer(d$a) + as.integer(d$b) + d$rep
m <- agri_model(d, formula = y ~ a*b, family = "poisson", engine = "stats")
ct <- agri_simple_effects(m, "a", "b", adjust = "holm")
ct$inference
agri_audit(ct)
attr(agri_predict(m), "agri_prediction")
```

## Limitações e validação

Não foi executado R, R CMD check, testthat nem simulação. O checker Python verifica delimitadores, exportações, aliases e metadados, não semântica R. A efetividade dos ajustes, cobertura do bootstrap, inferência em poucos blocos, estimabilidade fina, contratos de gamlss2, suporte integral a escalas não lineares e letras fatoriais permanecem pendentes. O contrato registra as anotações do motor, sem certificar a validade do estimando. Não houve execução de skills personalizados indisponíveis nas fases anteriores. Não houve publicação nem alteração remota.

## Próxima subfase 01E

Consolidar o registro de capacidades por motor e componente, incluir testes de incompatibilidade e estabelecer critérios de elegibilidade para gamlss2 e VGAM, antes de habilitar novos motores. Revisar o bootstrap em um estágio específico.
