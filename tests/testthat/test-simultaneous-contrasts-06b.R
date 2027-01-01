test_that("Tukey simultaneous tests and intervals agree with emmeans", {
  skip_if_not_installed("emmeans")
  d <- data.frame(trt = factor(rep(LETTERS[1:3], each = 6)), y = c(2,3,4,3,2,4,4,5,6,4,5,6,6,7,8,7,8,6))
  m <- agri_model(d, formula = y ~ trt, family = "poisson", engine = "stats")
  x <- agri_simultaneous_contrasts(m, "trt", scale = "link")
  e <- emmeans::emmeans(m$engine_fit, "trt")
  r <- as.data.frame(summary(emmeans::contrast(e, "pairwise"), adjust = "tukey", infer = c(TRUE, TRUE)))
  expect_equal(x$table$p.value, r$p.value)
  expect_equal(x$table$asymp.LCL, r$asymp.LCL)
  expect_equal(x$table$asymp.UCL, r$asymp.UCL)
  expect_equal(x$table$family_size, rep(3L, 3))
  expect_true(all(x$table$interval_adjustment == "tukey"))
})

test_that("Dunnett mvt has an explicit control and restores RNG state", {
  skip_if_not_installed("emmeans")
  d <- data.frame(trt = factor(rep(LETTERS[1:3], each = 8)), y = rep(c(1.2,3.1,2.4,5.2,4.1,6.7,7.1,3.3), 3) + rep(c(0,1,4), each = 8))
  m <- agri_model(d, formula = y ~ trt, family = "gaussian", engine = "stats")
  set.seed(81); before <- .Random.seed
  x <- agri_simultaneous_contrasts(m, "trt", method = "dunnett", control = "B", scale = "link", seed = 9)
  expect_identical(.Random.seed, before)
  expect_equal(x$table$p.value, agri_simultaneous_contrasts(m, "trt", method = "dunnett", control = "B", scale = "link", seed = 9)$table$p.value)
  e <- emmeans::emmeans(m$engine_fit, "trt")
  r <- agriGLMflow:::.with_seed(9, summary(emmeans::contrast(e, "trt.vs.ctrl", ref = 2), adjust = "mvt", infer = c(FALSE, TRUE)))
  expect_equal(x$table$p.value, as.data.frame(r)$p.value, tolerance = 1e-4)
  expect_equal(x$control, "B")
  expect_error(agri_simultaneous_contrasts(m, "trt", method = "dunnett"), "control")
  expect_error(agri_contrasts(m, "trt", method = "dunnett", control = 1.5), "Invalid control")
})

test_that("Grouped planned tests use one explicit global family", {
  skip_if_not_installed("emmeans")
  d <- expand.grid(A = factor(letters[1:3]), B = factor(c("x", "y")), C = factor(c("p", "q")), rep = 1:8)
  d$y <- 3 + as.integer(d$A) + as.integer(d$B) + d$rep %% 3
  m <- agri_model(d, formula = y ~ A * B * C, family = "poisson", engine = "stats")
  C <- list(b_a = c(a = -1, b = 1, c = 0), c_a = c(a = -1, b = 0, c = 1))
  x <- agri_simultaneous_contrasts(m, "A", by = c("B", "C"), method = "planned", coefficients = C, scope = "global", adjust = "BY", intervals = "bonferroni")
  expect_equal(nrow(x$table), 8L)
  expect_equal(x$table$p.value, stats::p.adjust(x$table$p.value.raw, "BY"))
  expect_true(all(x$table$family_size == 8L))
  expect_true(all(x$table$interval_adjustment == "bonferroni"))
  expect_true(nrow(agri_audit(x)) > 0)
  z <- agri_simultaneous_contrasts(m, "A", by = c("B", "C"), method = "planned", coefficients = C, adjust = "holm")
  for (i in agriGLMflow:::.simultaneous_groups(z$table, c("B", "C")))
    expect_equal(z$table$p.value[i], stats::p.adjust(z$table$p.value.raw[i], "holm"))
  expect_error(agri_simultaneous_contrasts(m, "A", by = "B", scope = "global", adjust = "tukey"), "Tukey")
  expect_error(agri_simultaneous_contrasts(m, "A", method = "planned", coefficients = C, adjust = "tukey"), "Tukey")
})

test_that("Grouped binomial control contrasts preserve denominator and scope", {
  skip_if_not_installed("emmeans")
  d <- expand.grid(A = factor(letters[1:3]), B = factor(letters[1:2]), block = factor(1:8))
  d$n <- 25L
  d$s <- 4L + as.integer(d$A) + as.integer(d$B) + as.integer(d$block)
  des <- agri_design(d, "factorial", treatment = c("A", "B"), block = "block", block_effect = "fixed")
  m <- agri_model(d, response = "s", denominator = "n", design = des, family = "binomial", engine = "stats")
  x <- agri_simultaneous_contrasts(m, "A", by = "B", method = "dunnett", control = "a", adjust = "bonferroni", scope = "global")
  expect_equal(nrow(x$table), 4L)
  expect_equal(x$table$p.value, stats::p.adjust(x$table$p.value.raw, "bonferroni"))
  expect_true("odds.ratio" %in% names(x$table))
  expect_true(all(x$table$family_size == 4L))
})

test_that("group keys are unambiguous and backend adjustment changes are rejected", {
  tab <- data.frame(a = c("a.b", "a"), b = c("c", "b.c"), contrast = c("x", "x"))
  expect_length(agriGLMflow:::.simultaneous_groups(tab, c("a", "b")), 2)
  attr(tab, "adjust") <- "sidak"
  expect_error(agriGLMflow:::.simultaneous_check_summary(tab, tab, names(tab), "tukey", list(1:2)), "did not confirm")
})


test_that("Multivariate normal contrasts agree with multcomp single-step inference", {
  skip_if_not_installed("emmeans")
  skip_if_not_installed("multcomp")
  d <- data.frame(trt = factor(rep(LETTERS[1:3], each = 6)), y = c(2,3,4,3,2,4,4,5,6,4,5,6,6,7,8,7,8,6))
  m <- agri_model(d, formula = y ~ trt, family = "poisson", engine = "stats")
  x <- agri_simultaneous_contrasts(m, "trt", adjust = "mvt", scale = "link", seed = 9)
  g <- multcomp::glht(m$engine_fit, linfct = methods::slot(x$contrasts, "linfct"))
  r <- agriGLMflow:::.with_seed(9, summary(g, test = multcomp::adjusted("single-step")))
  expect_equal(unname(x$table$p.value), as.numeric(r$test$pvalues), tolerance = 0.005)
})

test_that("Empty cells do not silently shrink a planned family", {
  skip_if_not_installed("emmeans")
  d <- expand.grid(A = factor(letters[1:3]), B = factor(letters[1:2]), rep = 1:6)
  d <- d[!(d$A == "c" & d$B == "b"), ]
  d$y <- 3 + as.integer(d$A) + d$rep %% 3
  m <- agri_model(d, formula = y ~ A + B, family = "poisson", engine = "stats")
  expect_error(agri_simultaneous_contrasts(m, "A", by = "B"), "empty")
})
