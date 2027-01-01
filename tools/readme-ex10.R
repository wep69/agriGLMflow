# Example 10 -- Equivalence (TOST): is a bioinput equivalent to a
# standard fungicide for disease severity, within a pre-declared margin
# of +/-5 percentage points? A non-significant difference test cannot
# answer that question; two one-sided tests (TOST) with a declared
# agronomic margin can. Simulated data with a declared generating
# mechanism; run from the README directory so that figs/ is created
# beside it.
library(agriGLMflow)
set.seed(20270112)

# 1. Declared simulation: 3 treatments x 10 blocks (RCBD). True mean
#    severity is 38% untreated, 18% under the fungicide and 19% under
#    the bioinput (a true difference of +1 percentage point); block
#    effects have SD 2.5 and plot residuals SD 3.5 percentage points.
#    No empirical result is claimed.
treatment <- factor(rep(c("Untreated", "Fungicide", "Bioinput"), times = 10),
                    levels = c("Untreated", "Fungicide", "Bioinput"))
block <- factor(rep(1:10, each = 3))
true_mean <- c(Untreated = 38, Fungicide = 18, Bioinput = 19)
block_effect <- rnorm(10, mean = 0, sd = 2.5)
dat <- data.frame(
  block = block,
  treatment = treatment,
  severity = round(true_mean[as.character(treatment)] +
                     block_effect[as.integer(block)] +
                     rnorm(30, mean = 0, sd = 3.5), 1)
)
print(aggregate(severity ~ treatment, data = dat, mean), row.names = FALSE)

# 2. Model and scale. Severity is modelled here as a Gaussian response
#    in percent (values stay well inside 0-100), so the identity link
#    makes the Bioinput - Fungicide contrast a difference in percentage
#    points and a symmetric margin of +/-5 percentage points applies to
#    it directly. This choice of scale is the point: with a binomial or
#    beta model the response-scale contrast would be an odds ratio or a
#    ratio, a symmetric percentage-point margin would be ambiguous, and
#    agri_contrasts() would refuse equivalence_margin and require
#    explicit ratio bounds instead, e.g. equivalence_bounds =
#    c(1 / 1.10, 1.10) for +/-10% on the ratio scale.
des <- agri_design(dat, design = "rcbd", treatment = "treatment",
                   block = "block")
fit <- agri_model(data = dat, response = "severity", design = des,
                  family = "gaussian")
print(fit)
means <- agri_means(fit, specs = "treatment")
print(means$table[, c("treatment", "emmean", "SE", "asymp.LCL",
                      "asymp.UCL")], row.names = FALSE)

# 3. The single pre-planned contrast with TOST. The margin (+/-5
#    percentage points) is an agronomic decision that must be declared
#    before seeing the data in a real trial; 5 points is illustrative
#    here. Equivalence at one-sided alpha = 0.05 is declared only when
#    both one-sided tests reject, equivalently when the 90% interval
#    (level 1 - 2 * alpha) lies entirely inside [-5, +5]. One planned
#    contrast needs no multiplicity adjustment (adjust = "none"), so
#    p_tost_adj equals p_tost; Tukey/Dunnett adjust equality tests, not
#    TOST, and would leave p_tost_adj as NA rather than fake it.
ct <- agri_contrasts(fit, specs = "treatment",
                     method = list("Bioinput - Fungicide" = c(0, -1, 1)),
                     adjust = "none",
                     equivalence_margin = 5, equivalence_alpha = 0.05)
tab <- ct$table
print(tab[, c("contrast", "estimate", "SE", "p.value", "equiv_lower",
              "equiv_upper", "equiv_ci_lower", "equiv_ci_upper",
              "equiv_ci_level", "p_tost", "equivalent")],
      row.names = FALSE)
cat(ct$inference$tost$note, "\n")
cat(sprintf(paste0("Decision: difference test P = %.3f (no difference ",
                   "detected); TOST P = %.4f, 90%% CI [%.2f, %.2f] ",
                   "percentage points inside [-5, +5], so equivalence ",
                   "within +/-5 percentage points is declared.\n"),
            tab$p.value, tab$p_tost, tab$equiv_ci_lower,
            tab$equiv_ci_upper))

# 4. Figure built from the computed contrast table: the shaded band is
#    the declared equivalence region, the thick interval is the 90%
#    TOST interval that must lie inside it, and the thin interval is
#    the usual 95% interval for the difference test. Single declared
#    colour, resolved through agri_palette().
blue <- agri_palette(1, colour = "blue")
p <- ggplot2::ggplot(tab, ggplot2::aes(x = estimate, y = contrast)) +
  ggplot2::annotate("rect", xmin = -5, xmax = 5, ymin = -Inf, ymax = Inf,
                    fill = blue, alpha = 0.10) +
  ggplot2::geom_vline(xintercept = c(-5, 5), linetype = 2, colour = blue) +
  ggplot2::geom_vline(xintercept = 0, linetype = 3, colour = "grey45") +
  ggplot2::geom_errorbar(ggplot2::aes(xmin = asymp.LCL, xmax = asymp.UCL),
                         orientation = "y", width = 0.08, colour = "grey45",
                         linewidth = 0.5) +
  ggplot2::geom_errorbar(ggplot2::aes(xmin = equiv_ci_lower,
                                      xmax = equiv_ci_upper),
                         orientation = "y", width = 0.16, colour = blue,
                         linewidth = 1.1) +
  ggplot2::geom_point(colour = blue, size = 3) +
  ggplot2::annotate("text", x = 0, y = 1.32,
                    label = "declared equivalence region [-5, +5]",
                    colour = blue, size = 3.5) +
  ggplot2::coord_cartesian(xlim = c(-7, 7), ylim = c(0.6, 1.45)) +
  ggplot2::labs(
    title = "Bioinput vs fungicide: TOST equivalence for disease severity",
    x = "Difference in severity (percentage points)",
    y = NULL,
    caption = paste(strwrap(paste(
      "Point: adjusted Bioinput - Fungicide difference. Thick blue",
      "interval: 90% TOST interval; thin grey interval: 95% interval.",
      "Equivalence within the pre-declared +/-5 percentage-point margin",
      "is declared because the 90% interval lies entirely inside the",
      "shaded region (TOST, alpha = 0.05). A non-significant difference",
      "test alone would not prove equivalence."), width = 92),
      collapse = "\n"),
    alt = sprintf(paste0("One contrast, Bioinput minus Fungicide severity, ",
                         "estimated at %+.1f percentage points with a 90%% ",
                         "TOST interval from %+.1f to %+.1f, entirely inside ",
                         "the shaded declared equivalence region from -5 to ",
                         "+5 percentage points; equivalence is declared."),
                  tab$estimate, tab$equiv_ci_lower, tab$equiv_ci_upper))
dir.create("figs", showWarnings = FALSE)
ggplot2::ggsave("figs/ex10-tost-equivalence.png", p, width = 7, height = 3.8,
                dpi = 300)

stopifnot(isTRUE(tab$equivalent),
          tab$equiv_ci_lower > -5, tab$equiv_ci_upper < 5,
          file.exists("figs/ex10-tost-equivalence.png"))
cat("PASS example 10\n")
