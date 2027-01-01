# Example 9 -- Basic workflow: grain yield of four cultivars in a
# randomized complete block design (RCBD), Gaussian mixed model with
# random blocks, adjusted means with Tukey compact letters, tidy/glance
# summaries, a journal-style Estimate [95% CI] table, and a single-colour
# figure whose alternative text is recorded by the package.
# Simulated data with a declared generating mechanism; run from the
# README directory so that figs/ is created beside it.
library(agriGLMflow)
set.seed(20270111)

# 1. Declared simulation: 4 cultivars x 8 blocks. True cultivar means are
#    5200, 5650, 6100 and 5800 kg/ha; block effects have SD 180 kg/ha and
#    plot residuals SD 260 kg/ha. No empirical result is claimed.
cultivar <- factor(rep(c("Alpha", "Beta", "Gamma", "Delta"), times = 8),
                   levels = c("Alpha", "Beta", "Gamma", "Delta"))
block <- factor(rep(1:8, each = 4))
true_mean <- c(Alpha = 5200, Beta = 5650, Gamma = 6100, Delta = 5800)
block_effect <- rnorm(8, mean = 0, sd = 180)
dat <- data.frame(
  block = block,
  cultivar = cultivar,
  yield = round(true_mean[as.character(cultivar)] +
                  block_effect[as.integer(block)] +
                  rnorm(32, mean = 0, sd = 260), 1)
)
print(aggregate(yield ~ cultivar, data = dat, mean), row.names = FALSE)

# 2. One auditable workflow call: design declaration, response check,
#    explicit Gaussian family (identity link, so means and contrasts are
#    differences in kg/ha), glmmTMB fit with random blocks, diagnostics
#    and post-hoc inference. Nothing is selected automatically.
wf <- agri_workflow(dat, response = "yield", treatment = "cultivar",
                    design = "rcbd", design_args = list(block = "block"),
                    family = "gaussian")
fit <- wf$selected_model
print(fit)
print(glance(fit)[, c("engine", "family", "nobs", "logLik", "AIC", "BIC",
                      "admissible")], row.names = FALSE)

# 3. Simulation-based diagnostics (seeded). Diagnostic P values are
#    exploratory; they do not select a family. The Pearson dispersion
#    ratio of a Gaussian mixed model is on the variance scale and is
#    descriptive only, so the simulated-residual tests are reported.
dg <- agri_diagnose(fit, simulate = TRUE, nsim = 250, seed = 123)
cat("Diagnostics overall:", dg$overall,
    "| convergence:", dg$convergence$status, "\n")
print(dg$DHARMa_details$tests[, c("test", "statistic", "p.value", "status")],
      row.names = FALSE)

# 4. Cultivar test: type-II likelihood-ratio test with the random block
#    term retained (it is not tested by this table). With eight blocks
#    the asymptotic (z / chi-square) inference deserves caution, as the
#    package warns.
print(agri_anova(fit, type = "II", test = "LR")[,
      c("source", "df", "statistic", "p.value", "status")],
      row.names = FALSE)

# 5. Adjusted means in tidy form (recorded table, renamed only) and
#    Tukey compact letters. Letters come from adjusted pairwise tests,
#    never from overlap of the pointwise mean intervals, and shared
#    letters mean "no difference detected", not equivalence.
print(tidy(wf$means)[, c("cultivar", "estimate", "std.error",
                         "conf.low", "conf.high")], row.names = FALSE)
cld <- agri_cld(fit, specs = "cultivar", adjust = "tukey")
tab <- as.data.frame(cld)
print(tab[, c("cultivar", "emmean", "asymp.LCL", "asymp.UCL", ".cld")],
      row.names = FALSE)

# 6. Journal-style tables from the recorded workflow results: each
#    estimate is shown as Estimate [95% CI], with the standard error and
#    the separate limits omitted from the display only (the recorded
#    data keep full precision). Formatting performs no new calculation.
tabs <- agri_publication_tables(wf, language = "en", style = "journal",
                                digits = 1L)
journal_means <- tabs$tables$means$display[, c("cultivar", "emmean")]
names(journal_means) <- c("Cultivar", "Estimate [95% CI] (kg/ha)")
print(journal_means, row.names = FALSE)
journal_contrasts <- tabs$tables$contrasts$display[,
  c("contrast", "estimate", "p.value")]
names(journal_contrasts) <- c("Contrast", "Estimate [95% CI] (kg/ha)", "P")
print(journal_contrasts, row.names = FALSE)
cat(tail(tabs$tables$means$notes, 1), "\n")

# 7. Figure in a single declared colour (colour = "blue", resolved to
#    #0072B2): adjusted means, pointwise 95% intervals, observed plot
#    yields, and letters placed from the computed table. The package
#    records provenance and alternative text on the plot; retrieve them
#    with agri_plot_info() for the figure's alt text in a manuscript or
#    README (the letters added here come from the table in step 5).
p <- agri_plot_means(wf$means, colour = "blue") +
  ggplot2::geom_text(data = tab,
                     ggplot2::aes(x = cultivar, y = asymp.UCL * 1.05,
                                  label = .cld),
                     inherit.aes = FALSE, size = 4.5) +
  ggplot2::labs(title = "Adjusted grain yield by cultivar (Gaussian LMM, RCBD)",
                subtitle = paste("Letters: Tukey, alpha = 0.05; shared letter =\n",
                                 "no difference detected, not equivalence."),
                x = "Cultivar", y = "Adjusted mean yield (kg/ha)")
info <- agri_plot_info(p)
cat("Colour choice:", info$colour_choice, "\n")
cat("Alt text:", info$alt_text, "\n")
dir.create("figs", showWarnings = FALSE)
ggplot2::ggsave("figs/ex09-yield-journal.png", p, width = 7, height = 4.5,
                dpi = 300)

stopifnot(identical(tab$.cld[match(c("Gamma", "Delta", "Beta", "Alpha"),
                                  tab$cultivar)],
                    c("a", "a", "b", "c")),
          file.exists("figs/ex09-yield-journal.png"))
cat("PASS example 9\n")
