library(agriGLMflow)
set.seed(123)
d <- expand.grid(adubo = factor(letters[1:3]), agua = factor(1:2), cultivar = factor(1:2), bloco = factor(1:12))
d$n <- 35L
d$count <- rpois(nrow(d), lambda = exp(2 + .2 * as.integer(d$adubo)))
d$success <- rbinom(nrow(d), d$n, plogis(-1 + .2 * as.integer(d$adubo)))
for (fam in c("poisson", "binomial")) {
  w <- agri_workflow(d, if (fam == "poisson") "count" else "success",
    denominator = if (fam == "binomial") "n" else NULL,
    treatment = c("adubo", "agua", "cultivar"), design = "factorial", family = fam,
    design_args = list(block = "bloco", block_effect = "fixed"), model_args = list(engine = "stats"),
    posthoc = FALSE, make_figures = FALSE,
    anova_args = list(type = "II", test = "LR", language = "pt"),
    factorial_args = list(factors = c("adubo", "agua", "cultivar"), adjust = "holm", scope = "global", language = "pt"))
  tabs <- agri_publication_tables(w, language = "pt")
  out <- file.path(tempdir(), paste0("agri-export-", fam))
  dir.create(out, showWarnings = FALSE)
  print(agri_export_tables(tabs, file.path(out, "combined.html"), "html"))
  if (requireNamespace("flextable", quietly = TRUE) && requireNamespace("officer", quietly = TRUE)) {
    print(agri_export_tables(tabs, out, "docx", separate = TRUE))
  }
}
