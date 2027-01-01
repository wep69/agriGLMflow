# Example 14 -- Few independent units: wild cluster bootstrap, cluster-robust
# covariance and denominator df
# ---------------------------------------------------------------------------
# Question: a treatment is applied to whole benches -- only 6 benches
# (3 per treatment), 10 plants each. The 60 plants are NOT 60 independent
# replicates of the treatment. A model-based GLM interval pretends they are;
# cluster-robust CR1, the wild cluster bootstrap (Webb weights) and a mixed
# model with a random bench intercept all price the bench-level replication
# instead. CR2 needs the optional clubSandwich package: when it is absent
# the request errors explicitly (no silent downgrade) -- captured below as
# NOT RUN. Satterthwaite / Kenward-Roger df are likewise captured where
# they are not viable (Poisson GLMM) and shown where they are (Gaussian
# LMM companion).
# Self-contained, simulated with known truth, English. Run from the README directory:
#   Rscript tools/readme-ex14.R
library(agriGLMflow)

## ---- Cluster-randomized benches, Poisson counts ---------------------------
set.seed(606)
G <- 6L; plants <- 10L                       # 6 benches, 10 plants each
bench <- factor(rep(seq_len(G), each = plants))
trt <- factor(rep(rep(c("Control", "Treated"), each = G / 2), each = plants),
              levels = c("Control", "Treated"))
bench_effect <- rnorm(G, mean = 0, sd = 0.45)  # bench variation, log scale
true_log_rr <- log(1.6)
dat <- data.frame(
  bench = bench, trt = trt,
  count = rpois(G * plants,
                exp(log(8) + true_log_rr * (trt == "Treated") +
                    rep(bench_effect, each = plants))))
cat("Benches per treatment:\n"); print(table(unique(dat[c("bench", "trt")])$trt))
cat("Bench mean counts:\n")
print(round(tapply(dat$count, dat$bench, mean), 2))

## ---- Same contrast (log rate ratio), four uncertainty statements ---------
# Contrast tables report Control/Treated ratios; convert to log(Treated/
# Control) so every row shares the wild-bootstrap coefficient scale.
log_rr_row <- function(tab) {
  r <- tab[1, ]
  lo <- if ("asymp.LCL" %in% names(r)) r$asymp.LCL else r$lower.CL
  hi <- if ("asymp.UCL" %in% names(r)) r$asymp.UCL else r$upper.CL
  c(estimate = -log(r$ratio), SE = r$SE / r$ratio, df = r$df,
    lower = -log(hi), upper = -log(lo), p = r$p.value)
}

# (a) Model-based stats GLM: ignores bench clustering (the naive interval).
m_glm <- agri_model(dat, formula = count ~ trt,
                    family = "poisson", engine = "stats")
asymp <- log_rr_row(agri_contrasts(m_glm, "trt", adjust = "none")$table)

# (b) Cluster-robust CR1 at the bench (stats GLM only), df = G - 1.
cr1 <- log_rr_row(agri_contrasts(m_glm, "trt", adjust = "none",
                                 cluster = "bench",
                                 cluster_type = "CR1")$table)

# (c) CR2: delegated to optional clubSandwich; absent here -> explicit error.
cr2_msg <- tryCatch({
  agri_contrasts(m_glm, "trt", adjust = "none",
                 cluster = "bench", cluster_type = "CR2")
  "CR2 ran (clubSandwich installed)"
}, error = function(e) paste("NOT RUN --", conditionMessage(e)))
cat("\nCR2:", cr2_msg, "\n")

# (d) Wild cluster bootstrap: stats GLMs only, >= 4 clusters, Webb weights
#     (six-point, preferred with few clusters). R = 1999 so the interval is
#     not flagged preliminary (< 1000 replicates would be).
boot <- agri_bootstrap(m_glm, R = 1999, type = "wild_cluster",
                       unit = "bench", weights = "webb", seed = 606)
wild_tab <- agri_bootstrap_intervals(boot, method = "percentile")
wild <- wild_tab[wild_tab$estimand == "trtTreated", ]
cat(sprintf("Wild cluster: %d/%d replicates ok, %d clusters, status = %s\n",
            boot$successful, boot$R, boot$n_units, boot$interval_status))
inf <- attr(wild_tab, "agri_inference")
cat(sprintf("few_blocks flag = %s (flag threshold: < 5 units; the < 10-cluster\n",
            inf$few_blocks),
    "warning still applies -- report the cluster count with the interval)\n",
    sep = "")

# (e) Mixed model with random bench intercept (lme4, Poisson GLMM).
design <- agri_design(dat, "rcbd", treatment = "trt", block = "bench",
                      block_effect = "random")
m_lme <- agri_model(dat, response = "count", design = design,
                    family = "poisson", engine = "lme4")
lme_asymp <- log_rr_row(agri_contrasts(m_lme, "trt", adjust = "none")$table)
# Satterthwaite / Kenward-Roger are lme4-LMM df methods; on this GLMM the
# approximation returns infinite df and the package blocks it explicitly.
for (dfm in c("satterthwaite", "kenward-roger")) {
  msg <- tryCatch({
    agri_contrasts(m_lme, "trt", adjust = "none", df_method = dfm)
    "ran"
  }, error = function(e) paste("NOT RUN --", conditionMessage(e)))
  cat(sprintf("%s df (Poisson GLMM): %s\n", dfm, msg))
}

tab <- data.frame(
  method = c("GLM model-based (ignores benches)",
             "Cluster-robust CR1 (bench, df = G-1)",
             "Wild cluster bootstrap, Webb (percentile)",
             "lme4 random bench, asymptotic df"),
  estimate = c(asymp["estimate"], cr1["estimate"], wild$estimate,
               lme_asymp["estimate"]),
  SE = c(asymp["SE"], cr1["SE"], wild$SE, lme_asymp["SE"]),
  df = c(asymp["df"], cr1["df"], NA, lme_asymp["df"]),
  lower = c(asymp["lower"], cr1["lower"], wild$lower.CL, lme_asymp["lower"]),
  upper = c(asymp["upper"], cr1["upper"], wild$upper.CL, lme_asymp["upper"]),
  p_value = c(asymp["p"], cr1["p"], NA, lme_asymp["p"]),
  row.names = NULL)
tab$width <- tab$upper - tab$lower
cat("\nTable 1. log rate ratio, Treated vs Control (true log RR =",
    round(true_log_rr, 3), "; 6 benches, 60 plants)\n")
print(transform(tab, estimate = round(estimate, 3), SE = round(SE, 3),
                df = round(df, 1), lower = round(lower, 3),
                upper = round(upper, 3), width = round(width, 3),
                p_value = signif(p_value, 3)), row.names = FALSE)
cat("CR2 row: NOT RUN in this environment (clubSandwich absent; see message\n",
    "above). No interval is faked for it.\n", sep = "")

## ---- Companion: denominator df where they are viable (Gaussian LMM) ------
set.seed(606)
yield_dat <- data.frame(
  bench = bench, trt = trt,
  yield = 20 + 3 * (trt == "Treated") +
          rep(rnorm(G, 0, 2.5), each = plants) + rnorm(G * plants, 0, 2))
m_gauss <- agri_model(yield_dat, response = "yield",
                      design = agri_design(yield_dat, "rcbd",
                                           treatment = "trt", block = "bench",
                                           block_effect = "random"),
                      family = "gaussian", engine = "lme4")
diff_row <- function(tab) {
  r <- tab[1, ]; s <- if (grepl("^Control", r$contrast)) -1 else 1
  c(estimate = s * r$estimate, SE = r$SE, df = r$df,
    lower = if (s < 0) -r$upper.CL else r$lower.CL,
    upper = if (s < 0) -r$lower.CL else r$upper.CL, p = r$p.value)
}
df_tab <- do.call(rbind, lapply(
  c("asymptotic", "satterthwaite", "kenward-roger"),
  function(dfm) data.frame(
    df_method = dfm,
    t(diff_row(agri_contrasts(m_gauss, "trt", adjust = "none",
                              df_method = dfm)$table)),
    row.names = NULL)))
cat("\nTable 2. Gaussian LMM companion, Treated - Control yield (true +3):\n")
cat("Note: emmeans applies Kenward-Roger df by default for lme4 LMMs, so the\n",
    "\"asymptotic\" row already carries df = 4 here, not z; all three agree\n",
    "in this balanced design.\n", sep = "")
print(transform(df_tab, estimate = round(estimate, 2), SE = round(SE, 2),
                df = round(df, 1), lower = round(lower, 2),
                upper = round(upper, 2), p = signif(p, 3)),
      row.names = FALSE)

## ---- Figure --------------------------------------------------------------
dir.create("figs", showWarnings = FALSE)
png("figs/ex14-few-units-wild-cluster.png", width = 1800, height = 900, res = 200)
par(mar = c(4.2, 16, 3, 1))
y <- rev(seq_len(nrow(tab)))
plot(tab$estimate, y, xlim = range(c(tab$lower, tab$upper, 0, true_log_rr)),
     yaxt = "n", ylab = "",
     xlab = "log rate ratio, Treated vs Control (95% interval)",
     main = "Few benches: the interval must price 6 units, not 60 plants",
     pch = 16, cex = 1.1)
axis(2, at = y, labels = tab$method, las = 1, cex.axis = 0.8)
segments(tab$lower, y, tab$upper, y, lwd = 2,
         col = ifelse(grepl("model-based", tab$method), "#C0392B", "#1A6B54"))
points(tab$estimate, y, pch = 16, cex = 1.1)
abline(v = 0, lty = 3, col = "grey50")
abline(v = true_log_rr, lty = 2, col = "grey30")
legend("topright", c("No effect", "Known true log RR = log(1.6)"),
       lty = c(3, 2), col = c("grey50", "grey30"), bty = "n", cex = 0.8)
dev.off()
cat("\nFigure written to figs/ex14-few-units-wild-cluster.png\n")
cat("PASS example 14\n")
