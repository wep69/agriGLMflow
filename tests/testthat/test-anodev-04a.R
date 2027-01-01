test_that("type I Poisson deviance agrees with native sequential tests", {
  d <- expand.grid(a = factor(letters[1:3]), b = factor(1:2), rep = 1:5)
  d$y <- as.integer(2 + as.integer(d$a) + as.integer(d$b) + d$rep %% 3)
  m <- agri_model(d, formula = y ~ a*b, family = "poisson")
  t <- agri_anova(m, type = "I", test = "LR")
  ref <- stats::anova(m$engine_fit, test = "Chisq")
  expect_equal(t$deviance[t$status == "computed"], unname(ref$Deviance[-1]), tolerance = 1e-7)
  expect_equal(t$p.value[t$status == "computed"], unname(ref$`Pr(>Chi)`[-1]), tolerance = 1e-7)
  expect_equal(agri_anova(m, test = "Chisq"), ref)
  expect_identical(attr(t, "agri_anodev")$type, "I")
  expect_true(is.data.frame(attr(t, "audit")))
})

test_that("type II preserves higher-order marginality and weights and offsets", {
  d <- expand.grid(a = factor(letters[1:3]), b = factor(1:2), rep = 1:5)
  d$y <- as.integer(2 + as.integer(d$a) + as.integer(d$b) + d$rep %% 3)
  d$exposure <- 1 + d$rep / 10
  d$w <- 1L + d$rep %% 2L
  m <- agri_model(d, formula = y ~ a*b + offset(log(exposure)), family = "poisson", engine_args = list(weights = d$w))
  t <- agri_anova(m, type = "II", test = "LR")
  r0 <- glm(y ~ b + offset(log(exposure)), data = d, family = poisson(), weights = w)
  r1 <- glm(y ~ a+b + offset(log(exposure)), data = d, family = poisson(), weights = w)
  expect_equal(t$deviance[t$source == "a"], deviance(r0) - deviance(r1), tolerance = 1e-7)
  expect_true(all(is.na(t$percent_deviance)))
})

test_that("type III requires centered coding and Wald uses the intended coefficient block", {
  d <- expand.grid(a = factor(letters[1:3]), b = factor(1:2), rep = 1:5)
  d$y <- as.integer(2 + as.integer(d$a) + as.integer(d$b) + d$rep %% 3)
  m <- agri_model(d, formula = y ~ a*b, family = "poisson", engine_args = list(contrasts = list(a = "contr.treatment", b = "contr.treatment")))
  expect_error(agri_anova(m, type = "III"), "sum-to-zero")
  m <- agri_model(d, formula = y ~ a*b, family = "poisson", engine_args = list(contrasts = list(a = "contr.sum", b = "contr.sum")))
  t <- agri_anova(m, type = "III", test = "Wald")
  i <- which(attr(model.matrix(m$engine_fit), "assign") == 1L)
  b <- coef(m$engine_fit)[i]; V <- vcov(m$engine_fit)[i, i, drop = FALSE]
  expect_equal(t$statistic[t$source == "a"], as.numeric(crossprod(b, solve(V, b))))
  expect_true(all(is.na(t$deviance[t$status == "computed"])))
})

test_that("quasi F and grouped binomial preserve their statistical definitions", {
  d <- data.frame(a = factor(rep(letters[1:3], each = 5)), y = c(1,3,4,2,7,2,4,5,3,6,3,4,7,5,8), n = 12L)
  m <- agri_model(d, formula = y ~ a, family = "quasipoisson")
  expect_error(agri_anova(m, type = "I", test = "LR"), "known unit dispersion")
  t <- agri_anova(m, type = "I")
  ref <- stats::anova(m$engine_fit, test = "F")
  expect_equal(t$statistic[t$source == "a"], unname(ref$F[2]), tolerance = 1e-7)
  m <- agri_model(d, formula = cbind(y, n-y) ~ a, family = "binomial")
  t <- agri_anova(m, type = "I")
  expect_equal(t$deviance[t$source == "a"], m$engine_fit$null.deviance - m$engine_fit$deviance, tolerance = 1e-7)
})

test_that("fixed blocks are retained and Gaussian F agrees with classical ANOVA", {
  d <- expand.grid(a = factor(letters[1:3]), block = factor(1:5))
  d$y <- 2 + as.integer(d$a) + as.integer(d$block)/3 + sin(seq_len(nrow(d)))
  des <- agri_design(d, "rcbd", treatment = "a", block = "block", block_effect = "fixed")
  m <- agri_model(d, response = "y", design = des, family = "gaussian")
  t <- agri_anova(m, type = "I", language = "pt")
  ref <- anova(lm(y ~ block + a, data = d))
  expect_equal(t$statistic[t$source == "a"], unname(ref$`F value`[2]), tolerance = 1e-7)
  expect_equal(t$status[t$source == "block"], "retained")
  expect_true(is.na(t$p.value[t$source == "block"]))
  expect_equal(attr(t, "agri_anodev")$language, "pt")
})

test_that("unsupported engine schema does not fabricate tests", {
  d <- data.frame(y = c(1,2,3,4,5,6), x = rep(0:1, each = 3))
  m <- agri_model(d, formula = y ~ x, family = "poisson")
  # A metadata-only fixture tests the dispatch contract, not a mixed-model fit.
  m$engine <- "glmmTMB"
  t <- agri_anova(m, type = "II")
  expect_true(all(is.na(t$p.value)))
  expect_true(all(t$status == "not_implemented"))
})
