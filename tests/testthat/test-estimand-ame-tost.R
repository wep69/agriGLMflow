# Fase D: estimand/unit contract, population-marginal integration,
# TOST equivalence, average marginal effects, Piepho legend, ZI naming.

.make_rcbd <- function(seed = 11L, nblock = 8L) {
  set.seed(seed)
  d <- expand.grid(block = factor(seq_len(nblock)),
                   trt = factor(c("A", "B", "C")), rep = 1:3)
  d$x <- stats::rnorm(nrow(d))
  block_eff <- stats::rnorm(nblock, sd = 0.45)
  d$y <- stats::rpois(nrow(d), exp(1 + (d$trt == "B") * 0.45 +
                                   (d$trt == "C") * 0.05 + 0.25 * d$x +
                                   block_eff[d$block]))
  d
}

test_that("estimand and experimental unit travel with posthoc results", {
  skip_if_not_installed("glmmTMB"); skip_if_not_installed("emmeans")
  d <- .make_rcbd()
  des <- agri_design(d, design = "rcbd", treatment = "trt", block = "block")
  m <- agri_model(data = d, design = des, formula = y ~ trt + x + (1 | block),
                  family = "poisson", engine = "glmmTMB")
  skip_if_not(.model_admissible(m), "fit blocked by admissibility screen")
  mn <- agri_means(m, specs = "trt")
  e <- mn$inference$estimand
  expect_s3_class(e, "agri_estimand")
  expect_identical(e$target, "reference_grid")
  expect_identical(e$experimental_unit$n_blocks, 8L)
  expect_identical(e$experimental_unit$n_units, 24L)  # block x trt cells
  expect_false(e$experimental_unit$few_blocks)
  expect_match(e$footnote, "Experimental unit")
  expect_true(any(grepl("estimand/target", mn$audit$step)))
  expect_identical(attr(mn$table, "agri_inference")$estimand$target, "reference_grid")
})

test_that("few blocks are flagged descriptively", {
  d <- .make_rcbd(nblock = 3L)
  des <- agri_design(d, design = "rcbd", treatment = "trt", block = "block")
  m <- agri_model(design = des, response = "y", family = "poisson", engine = "glmmTMB")
  e <- .estimand_contract(m, "means")
  expect_true(e$experimental_unit$few_blocks)
  expect_match(e$experimental_unit$note, "Fewer than five")
})

test_that("typical and population-marginal predictions differ by integration", {
  skip_if_not_installed("glmmTMB")
  d <- .make_rcbd()
  des <- agri_design(d, design = "rcbd", treatment = "trt", block = "block")
  m <- agri_model(data = d, design = des, formula = y ~ trt + x + (1 | block),
                  family = "poisson", engine = "glmmTMB")
  typical <- as.numeric(agri_predict(m, type = "typical"))
  legacy <- as.numeric(agri_predict(m, type = "marginal"))
  expect_equal(typical, legacy)  # legacy label keeps numeric meaning
  pop <- as.numeric(agri_predict(m, type = "population_marginal"))
  sd_re <- .random_intercept_sd(m)$sd
  skip_if(sd_re < 0.05, "random-intercept sd too small to separate estimands")
  # Poisson log link: E[exp(eta + u)] = exp(eta + sd^2/2).
  expect_equal(pop / typical, rep(exp(sd_re^2 / 2), length(pop)), tolerance = 1e-6)
  expect_match(attr(agri_predict(m, type = "population_marginal"),
                    "agri_prediction")$target, "population_marginal")
  expect_match(attr(agri_predict(m, type = "typical"),
                    "agri_prediction")$target, "typical_block")
})

test_that("population marginal refuses richer random structures", {
  skip_if_not_installed("glmmTMB")
  d <- .make_rcbd()
  d$plot <- factor(rep(seq_len(24), each = 3))
  m <- agri_model(data = d, formula = y ~ trt + (1 | block) + (1 | plot),
                  response = "y", family = "poisson", engine = "glmmTMB")
  expect_error(agri_predict(m, type = "population_marginal"),
               "exactly one random intercept")
})

test_that("zero-inflated unconditional mean includes the zero process", {
  skip_if_not_installed("glmmTMB"); skip_if_not_installed("emmeans")
  set.seed(12)
  d <- .make_rcbd()
  d$yz <- ifelse(stats::runif(nrow(d)) < 0.3, 0L, d$y)
  des <- agri_design(d, design = "rcbd", treatment = "trt", block = "block")
  m <- agri_model(design = des, response = "yz", family = "zip",
                  engine = "glmmTMB", ziformula = ~trt)
  skip_if_not(.model_admissible(m), "fit blocked by admissibility screen")
  expect_identical(.zero_process_info(m)$mechanism, "zero_inflated")
  expect_warning(agri_means(m, specs = "trt"), "conditional component only")
  uncond <- as.numeric(agri_predict(m, type = "typical"))
  cond <- as.numeric(stats::predict(m$engine_fit, type = "conditional", re.form = NA))
  zprob <- as.numeric(stats::predict(m$engine_fit, type = "zprob", re.form = NA))
  expect_equal(uncond, (1 - zprob) * cond, tolerance = 1e-8)
  pop <- as.numeric(agri_predict(m, type = "population_marginal"))
  expect_true(all(is.finite(pop)) && all(pop > 0))
  eff <- agri_effects(m, variables = "trt", target = "population")
  expect_true(all(is.finite(eff$table$estimate)))
  expect_identical(eff$inference$estimand$target, "population_marginal")
  expect_identical(eff$inference$estimand$zero_process$mechanism, "zero_inflated")
})

test_that("TOST declares equivalence only inside declared bounds", {
  skip_if_not_installed("emmeans")
  set.seed(13)
  d <- data.frame(trt = factor(rep(c("A", "B", "C"), each = 40)))
  d$y <- stats::rnorm(nrow(d), mean = ifelse(d$trt == "C", 3, 0), sd = 1)
  des <- agri_design(d, design = "crd", treatment = "trt")
  m <- agri_model(design = des, response = "y", family = "gaussian", engine = "stats")
  ct <- agri_contrasts(m, specs = "trt", scale = "link",
                       equivalence_margin = 0.8, equivalence_alpha = 0.05)
  tab <- ct$table
  expect_true(all(c("p_tost", "equivalent", "equiv_ci_lower", "equiv_ci_upper") %in% names(tab)))
  ab <- tab[grepl("A - B", tab$contrast), ]
  ac <- tab[grepl("A - C", tab$contrast), ]
  expect_true(ab$equivalent)
  expect_false(ac$equivalent)
  expect_equal(ab$equiv_ci_level, 0.90)
  expect_true(ab$equiv_ci_lower > -0.8 && ab$equiv_ci_upper < 0.8)
  expect_match(ct$inference$tost$note, "never prove equivalence")
  # Tukey does not adjust TOST: declared NA, not faked.
  expect_true(all(is.na(tab$p_tost_adj)))
  ct2 <- agri_contrasts(m, specs = "trt", scale = "link", adjust = "holm",
                        equivalence_margin = 0.8)
  expect_true(all(is.finite(ct2$table$p_tost_adj)))
  expect_error(agri_contrasts(m, specs = "trt", equivalence_margin = -1),
               "positive")
  expect_error(agri_contrasts(m, specs = "trt", equivalence_margin = 1,
                              equivalence_bounds = c(-1, 1)),
               "only one")
})

test_that("TOST on ratio scale requires ratio bounds and tests on log scale", {
  skip_if_not_installed("emmeans")
  set.seed(14)
  d <- data.frame(trt = factor(rep(c("A", "B"), each = 60)))
  d$y <- stats::rpois(nrow(d), lambda = 10)
  des <- agri_design(d, design = "crd", treatment = "trt")
  m <- agri_model(design = des, response = "y", family = "poisson", engine = "stats")
  expect_error(agri_contrasts(m, specs = "trt", scale = "response",
                              equivalence_margin = 0.1),
               "ratio scale")
  ct <- agri_contrasts(m, specs = "trt", scale = "response",
                       equivalence_bounds = c(1 / 1.5, 1.5))
  expect_true(is.finite(ct$table$p_tost))
  expect_match(ct$inference$tost$scale, "log scale")
})

test_that("average marginal effects standardize over observed rows", {
  skip_if_not_installed("glmmTMB")
  d <- .make_rcbd()
  des <- agri_design(d, design = "rcbd", treatment = "trt", block = "block")
  m <- agri_model(data = d, design = des, formula = y ~ trt + x + (1 | block),
                  family = "poisson", engine = "glmmTMB")
  skip_if_not(.model_admissible(m), "fit blocked by admissibility screen")
  eff <- agri_effects(m, variables = c("trt", "x"), target = "typical")
  expect_s3_class(eff, "agri_posthoc")
  expect_true(all(is.finite(eff$table$estimate)))
  expect_true(all(is.finite(eff$table$SE)) && all(eff$table$SE > 0))
  ba <- eff$table[eff$table$contrast == "B - A", ]
  # Manual standardization check.
  nd_b <- d; nd_b$trt <- factor("B", levels = levels(d$trt))
  nd_a <- d; nd_a$trt <- factor("A", levels = levels(d$trt))
  manual <- mean(as.numeric(agri_predict(m, newdata = nd_b, type = "typical"))) -
    mean(as.numeric(agri_predict(m, newdata = nd_a, type = "typical")))
  expect_equal(ba$estimate, manual, tolerance = 1e-8)
  expect_true(ba$estimate > 0)
  slope <- eff$table[eff$table$term == "x", ]
  expect_true(slope$estimate > 0)
  pop <- agri_effects(m, variables = "trt", target = "population")
  sd_re <- .random_intercept_sd(m)$sd
  if (is.finite(sd_re) && sd_re > 0.05) {
    # Poisson: population difference scales by exp(sd^2/2).
    expect_equal(pop$table$estimate[pop$table$contrast == "B - A"] / ba$estimate,
                 exp(sd_re^2 / 2), tolerance = 1e-4)
  }
  ratio <- agri_effects(m, variables = "trt", type = "ratio")
  expect_true(all(ratio$table$estimate > 0))
  expect_error(agri_effects(m, variables = "x", type = "ratio"), "categorical")
  expect_error(agri_effects(m, variables = "trt", re.form = NA), "Extra arguments")
})

test_that("Piepho legend travels with compact letters", {
  skip_if_not_installed("emmeans"); skip_if_not_installed("multcompView")
  set.seed(15)
  d <- data.frame(trt = factor(rep(c("A", "B", "C"), each = 30)))
  d$y <- stats::rnorm(nrow(d), mean = rep(c(0, 0.1, 2), each = 30))
  des <- agri_design(d, design = "crd", treatment = "trt")
  m <- agri_model(design = des, response = "y", family = "gaussian", engine = "stats")
  cld <- agri_cld(m, specs = "trt")
  meta <- attr(cld, "agri_inference")
  expect_match(meta$letter_legend, "do not share a letter differ significantly")
  expect_match(meta$letter_legend, "does not prove equivalence")
  expect_identical(meta$estimand$experimental_unit$unit, "row (plot)")
  pt <- agri_factorial_cld(m, factors = "trt", language = "pt")
  expect_match(attr(pt, "agri_inference")$letter_legend, "não compartilham letra")
})
