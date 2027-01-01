# Run on the local R installation. Explicit requests do not use omnibus P.
library(agriGLMflow)
if (all(vapply(c("emmeans", "multcompView"), requireNamespace, logical(1), quietly = TRUE))) {
  set.seed(50504)
  d <- expand.grid(adubo = factor(1:3), agua = factor(1:2),
                   cultivar = factor(1:2), bloco = factor(1:12))
  eta <- .2 * as.integer(d$adubo) + .15 * as.integer(d$agua) *
    as.integer(d$cultivar) + .03 * as.integer(d$bloco)
  d$contagem <- rpois(nrow(d), exp(2 + eta))
  d$total <- 50L
  d$sucesso <- rbinom(nrow(d), d$total, plogis(-2 + eta))
  for (fam in c("poisson", "binomial")) {
    w <- agri_workflow(d, response = if (fam == "poisson") "contagem" else "sucesso",
      denominator = if (fam == "binomial") "total" else NULL,
      treatment = c("adubo", "agua", "cultivar"), design = "factorial", family = fam,
      design_args = list(block = "bloco", block_effect = "fixed"),
      model_args = list(engine = "stats"), posthoc = FALSE, make_figures = FALSE,
      anova_args = list(type = "II", test = "LR", language = "pt"),
      publication_args = list(language = "pt"),
      factorial_args = list(factors = c("adubo", "agua", "cultivar"),
        adjust = "holm", scope = "global", language = "pt"))
    # The same snapshot feeds every format. This is an opt-in publication step.
    print(w$publication$status)
    print(w$publication$tables$ledger)
    out <- tempfile(paste0("publication-", fam, "-")); dir.create(out)
    print(agri_export_table_batch(w$publication$tables, out))
    print(w$anova)
    print(w$factorial$status)
    print(w$factorial$table)
    print(w$factorial$families)
    print(w$factorial$pair_ledger)
    print(agri_audit(w))
    print(agri_report(w, file = tempfile(fileext = ".md")))
  }
}
