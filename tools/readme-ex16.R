# Example 16 -- Bayesian NB2 GLMM through the opt-in brms engine
# ---------------------------------------------------------------------------
# Question: what does the Bayesian route add for an overdispersed count RCBD,
# and what does it cost? brms is never auto-routed: it runs only when
# engine = "brms" is requested explicitly, with priors supplied by the user
# (or the package's declared weakly-informative defaults) and recorded in
# object$prior_governance. Summaries are posterior estimates with credible
# intervals, Rhat/ESS/divergence diagnostics and PSIS-LOO -- there are no
# P values and no compact letters for a Bayesian fit, and frequentist
# operations (agri_means(), agri_cld(), ...) refuse brms fits rather than
# relabelling posterior summaries.
# Dependencies/time: brms (+ rstan, loo) are Suggests, not Imports; install
# them explicitly. The first fit also compiles the Stan model, so expect
# minutes, not seconds (elapsed time is printed below); later fits with the
# same model structure reuse the compiled model within the session.
# Self-contained, simulated with known truth, English. Run from the README directory:
#   Rscript tools/readme-ex16.R
library(agriGLMflow)
if (!requireNamespace("brms", quietly = TRUE) ||
    !requireNamespace("loo", quietly = TRUE))
  stop("Example 16 needs the optional brms and loo packages (Suggests).")
cat(sprintf("agriGLMflow %s | brms %s | loo %s\n",
            as.character(packageVersion("agriGLMflow")),
            as.character(packageVersion("brms")),
            as.character(packageVersion("loo"))))

## ---- Simulated RCBD: 24 blocks x 4 treatments, NB2 truth -----------------
set.seed(20270108)
n_block <- 24L
trt_levels <- c("Control", "BioA", "BioB", "Standard")
dat <- expand.grid(treatment = factor(trt_levels, levels = trt_levels),
                   block = factor(seq_len(n_block)))
dat <- dat[order(dat$block, dat$treatment), ]
block_sd <- 0.40
block_eff <- rnorm(n_block, mean = 0, sd = block_sd)
true_log_eff <- c(Control = 0, BioA = -0.55, BioB = -0.95, Standard = -0.35)
mu <- exp(1.9 + true_log_eff[dat$treatment] + block_eff[dat$block])
dat$insects <- rnbinom(nrow(dat), size = 3, mu = mu)
cat(sprintf("n = %d plots in %d blocks; mean = %.2f, variance = %.2f, zeros = %.1f%%\n",
            nrow(dat), n_block, mean(dat$insects), var(dat$insects),
            100 * mean(dat$insects == 0)))
cat("Generating truth: NB2(size = 3), block SD = 0.40 (log scale),\n",
    "log rate ratios vs Control: BioA -0.55, BioB -0.95, Standard -0.35.\n",
    sep = "")

design <- agri_design(dat, design = "rcbd",
                      treatment = "treatment", block = "block")

## ---- User priors, declared and governed -----------------------------------
# Weakly informative on the log scale: normal(0, 2) on treatment contrasts
# allows rate ratios roughly between exp(-4) and exp(4) while regularising
# separation; exponential(1) on the block SD favours small-to-moderate
# block variation; gamma(2, 1) on the NB2 shape (mean 2) keeps the
# dispersion away from both the Poisson limit and extreme overdispersion.
# User priors replace the declared defaults wholesale and are recorded
# verbatim; prior sensitivity remains the analyst's responsibility.
user_prior <- c(
  brms::set_prior("normal(0, 2)", class = "b"),
  brms::set_prior("normal(0, 5)", class = "Intercept"),
  brms::set_prior("exponential(1)", class = "sd"),
  brms::set_prior("gamma(2, 1)", class = "shape"))

t0 <- proc.time()[["elapsed"]]
fit <- agri_model(data = dat, design = design,
                  formula = insects ~ treatment + (1 | block),
                  family = "nbinom2", engine = "brms",
                  engine_args = list(prior = user_prior, chains = 2L,
                                     iter = 2000L, warmup = 1000L,
                                     cores = 2L, seed = 808L))
elapsed <- proc.time()[["elapsed"]] - t0
cat(sprintf("\nFit elapsed: %.1f s (2 chains x 2000 iter, 1000 warmup; includes Stan compilation on first use)\n",
            elapsed))

gov <- fit$prior_governance
cat(sprintf("Prior governance: source = %s, family = %s\n", gov$source, gov$family))
priors_df <- as.data.frame(gov$priors)
print(priors_df[, intersect(c("prior", "class", "coef"), names(priors_df))],
      row.names = FALSE)
cat(gov$note, "\n")

## ---- Posterior summaries and MCMC diagnostics (from engine_fit) -----------
sm <- summary(fit$engine_fit)
mk_row <- function(parameter, x)
  data.frame(parameter = parameter, as.data.frame(x),
             row.names = NULL, check.names = FALSE)
post_tab <- rbind(
  mk_row(rownames(sm$fixed), sm$fixed),
  mk_row("sd(block Intercept)", sm$random$block["sd(Intercept)", ]),
  mk_row("shape (NB2 size)", sm$spec_pars["shape", ]))
keep <- c("parameter", "Estimate", "Est.Error", "l-95% CI", "u-95% CI",
          "Rhat", "Bulk_ESS", "Tail_ESS")
post_print <- post_tab[, keep]
for (cl in setdiff(keep, "parameter"))
  post_print[[cl]] <- round(post_print[[cl]],
                             if (grepl("ESS", cl)) 0 else 3)
cat("\nTable 1. Posterior summaries (log scale) and MCMC diagnostics\n")
print(post_print, row.names = FALSE)
np <- brms::nuts_params(fit$engine_fit)
divergences <- sum(np$Value[np$Parameter == "divergent__"] > 0)
cat(sprintf("Max Rhat = %.3f | min Bulk_ESS = %.0f | divergences = %d | convergence screen: %s\n",
            max(post_tab$Rhat), min(post_tab$Bulk_ESS), divergences,
            if (isTRUE(fit$convergence$admissible)) "passed (Rhat <= 1.01, Bulk_ESS >= 400, no divergences)"
            else paste("NOT passed:", paste(fit$convergence$messages, collapse = " "))))

# Rate ratios vs Control from the posterior draws (no P value, no letters).
draws <- brms::as_draws_matrix(fit$engine_fit)
ratio_tab <- do.call(rbind, lapply(trt_levels[-1], function(tr) {
  r <- exp(draws[, paste0("b_treatment", tr)])
  data.frame(treatment = tr, true_ratio = exp(true_log_eff[[tr]]),
             posterior_median = median(r),
             l95 = unname(quantile(r, 0.025)), u95 = unname(quantile(r, 0.975)),
             row.names = NULL)
}))
cat("\nTable 2. Posterior rate ratios vs Control (typical block)\n")
print(transform(ratio_tab, true_ratio = round(true_ratio, 3),
                posterior_median = round(posterior_median, 3),
                l95 = round(l95, 3), u95 = round(u95, 3)), row.names = FALSE)

## ---- Typical vs population-marginal predictions ---------------------------
# typical: random effect = 0 (a typical block). population_marginal: block
# effects drawn from their fitted population distribution (new block),
# averaged over posterior draws -- on the log link this exceeds the typical
# mean by about exp(sd_block^2 / 2). The two estimands are not
# interchangeable; declare which one a reported mean refers to.
grid <- data.frame(treatment = factor(trt_levels, levels = trt_levels),
                   block = factor("new_block",
                                  levels = c(levels(dat$block), "new_block")))
typical <- agri_predict(fit, newdata = grid, type = "typical")
set.seed(808L)  # population-marginal prediction samples new block effects
population <- agri_predict(fit, newdata = grid, type = "population_marginal")
epred_typ <- brms::posterior_epred(fit$engine_fit, newdata = grid,
                                   re_formula = NA)
pred_tab <- data.frame(
  treatment = trt_levels,
  true_typical = exp(1.9 + true_log_eff),
  typical = as.numeric(typical),
  typical_l95 = apply(epred_typ, 2, quantile, probs = 0.025),
  typical_u95 = apply(epred_typ, 2, quantile, probs = 0.975),
  population_marginal = as.numeric(population),
  ratio_pop_typ = as.numeric(population) / as.numeric(typical),
  row.names = NULL)
cat("\nTable 3. Expected insects per plot: typical block vs population-marginal (new block)\n")
print(transform(pred_tab, true_typical = round(true_typical, 2),
                typical = round(typical, 2),
                typical_l95 = round(typical_l95, 2),
                typical_u95 = round(typical_u95, 2),
                population_marginal = round(population_marginal, 2),
                ratio_pop_typ = round(ratio_pop_typ, 3)), row.names = FALSE)
cat("Intervals are 95% credible intervals for the typical-block expected\n",
    "value (posterior_epred on engine_fit); agri_predict() itself returns\n",
    "posterior means. Population-marginal values additionally average over\n",
    "new-block variation, so they are not directly comparable as treatment\n",
    "means for the observed blocks.\n", sep = "")

## ---- PSIS-LOO (never mixed with AIC/BIC) ----------------------------------
loo_fit <- loo::loo(fit$engine_fit)
k <- loo_fit$diagnostics$pareto_k
cat(sprintf(paste0("\nPSIS-LOO: elpd_loo = %.2f (SE %.2f), p_loo = %.2f, ",
                   "looic = %.2f; Pareto k: max = %.3f, %d of %d observations ",
                   "with k > 0.7.\n"),
            loo_fit$estimates["elpd_loo", "Estimate"],
            loo_fit$estimates["elpd_loo", "SE"],
            loo_fit$estimates["p_loo", "Estimate"],
            loo_fit$estimates["looic", "Estimate"],
            max(k), sum(k > 0.7), length(k)))
cat(sprintf("Recorded at fit time in model_metrics: elpd_loo = %.2f (SE %.2f); AIC/BIC = NA by design.\n",
            fit$model_metrics$loo$elpd_loo, fit$model_metrics$loo$se))
cat(fit$model_metrics$note, "\n")
if (any(k > 0.7))
  cat("Caution: Pareto k > 0.7 for the observation(s) above means the\n",
      "PSIS approximation is unreliable there; loo suggests moment\n",
      "matching (moment_match = TRUE) or exact refits before comparing.\n",
      sep = "")
cat("Use elpd_loo (with its SE, and Pareto-k diagnostics) to compare\n",
    "Bayesian candidates fitted to the same data; do not rank a brms fit\n",
    "against frequentist fits by mixing LOO with AIC/BIC.\n", sep = "")

## ---- Interpretation and limits ---------------------------------------------
cat(sprintf(paste0("\nInterpretation: posterior rate ratios recover the generating ",
                   "effects (Table 2) with credible intervals that need no ",
                   "P-value or letter translation; population-marginal means ",
                   "sit about %.0f%% above typical-block means, the price of ",
                   "averaging over block heterogeneity on the log link. ",
                   "Diagnostics above, not the point estimates, decide ",
                   "whether these numbers may be reported.\n"),
            100 * (mean(pred_tab$ratio_pop_typ) - 1)))
cat("Limits: 2 chains x 1000 post-warmup draws is a moderate, example-grade\n",
    "run -- use more chains/iterations and a prior-sensitivity check for\n",
    "publication; results are conditional on the declared priors; brms,\n",
    "rstan and loo are optional dependencies and compilation time is real.\n",
    sep = "")

## ---- Figure: typical (with CrI) vs population-marginal means --------------
dir.create("figs", showWarnings = FALSE)
png("figs/ex16-brms-prior-governance.png", width = 1600, height = 950, res = 200)
par(mar = c(4.2, 4.2, 3, 1))
x <- seq_len(nrow(pred_tab)); w <- 0.18
plot(x, pred_tab$true_typical, xlim = c(0.6, nrow(pred_tab) + 0.4),
     ylim = range(c(pred_tab$typical_l95, pred_tab$typical_u95,
                    pred_tab$population_marginal, pred_tab$true_typical)) *
            c(0.9, 1.08),
     xaxt = "n", xlab = "", ylab = "Expected insects per plot",
     main = "Bayesian NB2 GLMM: typical vs population-marginal means",
     pch = 4, cex = 1.4, lwd = 2, col = "grey30")
axis(1, at = x, labels = pred_tab$treatment)
segments(x - w, pred_tab$typical_l95, x - w, pred_tab$typical_u95,
         col = "#1A6B54", lwd = 2)
points(x - w, pred_tab$typical, pch = 16, col = "#1A6B54", cex = 1.2)
points(x + w, pred_tab$population_marginal, pch = 17, col = "#2E5A88",
       cex = 1.2)
legend("topright",
       c("Known truth (typical block)",
         "Typical block, posterior mean + 95% CrI",
         "Population-marginal (new block)"),
       pch = c(4, 16, 17), col = c("grey30", "#1A6B54", "#2E5A88"),
       bty = "n", cex = 0.85)
dev.off()
cat("\nFigure written to figs/ex16-brms-prior-governance.png\n")
cat("PASS example 16\n")
