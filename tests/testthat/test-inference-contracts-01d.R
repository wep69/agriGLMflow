test_that("standardized requests do not silently change the estimand", {
  expect_error(agriGLMflow:::.standardized_guard("link"), "response scale")
  expect_error(agriGLMflow:::.standardized_guard("response", weights = c(1, -1)), "weights")
  expect_error(agriGLMflow:::.standardized_guard("response", method = "eff"), "pairwise")
  expect_equal(agriGLMflow:::.standardized_spec(~ treatment), "treatment")
  expect_error(agriGLMflow:::.standardized_spec(~ treatment | block), "single predictor")
})

test_that("standardized point contrasts are explicitly descriptive", {
  tab <- data.frame(trt = c("C", "A", "B"), estimate = c(1, 2, 3))
  ct <- agriGLMflow:::.standardized_pairwise(tab, "trt", method = "dunnett", control = 1)
  expect_equal(attr(ct, "control"), "C")
  expect_false("p.value" %in% names(ct))
  expect_error(agriGLMflow:::.standardized_pairwise(tab, "trt", adjust = "dunnett"), "explicitly")
})

test_that("prediction targets distinguish zero random effects from integration", {
  x <- agriGLMflow:::.prediction_contract(1:2, list(engine = "glmmTMB", family = "poisson"), "marginal", list())
  expect_equal(as.integer(x), 1:2)
  expect_match(attr(x, "agri_prediction")$target, "not population integrated")
})

test_that("log-linked contrasts record ratios and backend annotations", {
  skip_if_not_installed("emmeans")
  d <- data.frame(trt = factor(rep(c("A", "B", "C"), each = 6)), y = c(2, 3, 4, 3, 2, 4, 4, 5, 6, 4, 5, 6, 6, 7, 8, 7, 8, 6))
  m <- agri_model(d, formula = y ~ trt, family = "poisson", engine = "stats")
  ct <- agri_contrasts(m, ~ trt, scale = "response", adjust = "holm")
  expect_equal(ct$inference$display_scale, "ratio")
  expect_equal(ct$inference$adjustment_requested, "holm")
  expect_true(nrow(agri_audit(ct)) > 0)
  expect_equal(ct$inference$family_sizes$Freq, 3L)
  expect_equal(attr(ct$table, "agri_inference"), ct$inference)
})

test_that("grouped inference records each comparison family", {
  skip_if_not_installed("emmeans")
  d <- expand.grid(a = factor(c("A", "B", "C")), b = factor(c("x", "y")), rep = 1:5)
  d$y <- as.integer(d$a) + as.integer(d$b) + d$rep
  m <- agri_model(d, formula = y ~ a * b, family = "poisson", engine = "stats")
  ct <- agri_simple_effects(m, "a", "b", adjust = "holm")
  expect_equal(ct$inference$family_by, "b")
  expect_equal(as.integer(ct$inference$family_sizes$Freq), c(3L, 3L))
})
