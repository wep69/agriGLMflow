test_that("explicit contrasts validate requests before fitting and retain not_run audit", {
  d <- data.frame(a = factor(rep(letters[1:3], each = 6)), y = rep(3:8, 3))
  args <- list(data = d, response = "y", treatment = "a", family = "poisson", select = FALSE)
  expect_null(do.call(agri_workflow, args)$explicit_contrasts)
  expect_error(do.call(agri_workflow, c(args, list(contrast_args = list(method = "planned")))), "explicit focal")
  expect_error(do.call(agri_workflow, c(args, list(contrast_args = list(focal = "a", object = NULL)))), "named list")
  w <- do.call(agri_workflow, c(args, list(contrast_args = list(focal = "a"))))
  expect_identical(w$explicit_contrasts$status, "not_run")
  expect_true(any(agri_audit(w)$step == "workflow/contrast_request"))
})

test_that("explicit planned contrasts survive an unavailable omnibus test", {
  skip_if_not_installed("emmeans")
  d <- expand.grid(a = factor(letters[1:3]), b = factor(letters[1:2]), c = factor(letters[1:2]), block = factor(1:12))
  d$y <- 5L + as.integer(d$a) + as.integer(d$b) + as.integer(d$block) %% 5L
  d$n <- 35L
  req <- list(focal = "a", by = c("b", "c"), method = "planned", coefficients = list(C1 = c(-1,1,0), C2 = c(-1,0,1)), adjust = "holm", scope = "global")
  for (fam in c("poisson", "binomial")) {
    w <- agri_workflow(d, "y", denominator = if (fam == "binomial") "n" else NULL,
      treatment = c("a", "b", "c"), design = "factorial", family = fam,
      design_args = list(block = "block", block_effect = "fixed"), model_args = list(engine = "stats"),
      posthoc = FALSE, anova_args = list(type = "invalid"), contrast_args = req)
    expect_null(w$anova); expect_null(w$contrasts); expect_null(w$factorial)
    expect_identical(w$explicit_contrasts$status, "computed")
    tab <- w$explicit_contrasts$table
    expect_equal(tab$p.value, stats::p.adjust(tab$p.value.raw, "holm"))
    expect_equal(tab, do.call(agri_simultaneous_contrasts, c(list(object = w$selected_model), req))$table)
    expect_true(any(agri_audit(w)$step == "workflow/explicit_contrasts"))
    f <- tempfile(fileext = ".md"); agri_report(w, file = f)
    expect_true(any(grepl("Explicit contrast family", readLines(f), fixed = TRUE))); unlink(f)
  }
})

test_that("invalid explicit family does not remove the fitted model", {
  skip_if_not_installed("emmeans")
  d <- data.frame(a = factor(rep(letters[1:3], each = 6)), y = rep(3:8, 3))
  w <- agri_workflow(d, "y", treatment = "a", family = "poisson", model_args = list(engine = "stats"),
    posthoc = FALSE, contrast_args = list(focal = "a", method = "dunnett"))
  expect_false(is.null(w$selected_model))
  expect_identical(w$explicit_contrasts$status, "failed")
  expect_true(any(w$inference_failures$step == "workflow/explicit_contrasts"))
})

test_that("legacy mixed standardized bootstrap is blocked before refitting", {
  expect_error(agriGLMflow:::.mixed_standardized_predictions(list(), "a", bootstrap = 999), "temporarily disabled")
})

test_that("VGAM metadata distinguishes requested and applied adjustment and incomplete draws", {
  tab <- data.frame(trt = rep(c("A","B"), each = 2), outcome = rep(c("x","y"),2), estimate = c(.6,.4,.4,.6))
  B <- array(0, c(200,2,2)); d <- seq(-.1,.1,length.out=200)
  B[,1,1] <- .6+d; B[,1,2] <- .4-d; B[,2,1] <- .4; B[,2,2] <- .6
  attr(tab,"bootstrap_draws") <- B; attr(tab,"levels") <- c("A","B"); attr(tab,"outcomes") <- c("x","y")
  z <- agriGLMflow:::.vgam_category_contrasts(tab,"trt","tukey")
  expect_identical(attr(z,"adjustment_applied"),"bootstrap_max_abs_t")
  expect_identical(attr(z,"interval_adjustment"),"bootstrap_max_abs_t")
  z <- agriGLMflow:::.vgam_category_contrasts(tab,"trt","fdr")
  expect_identical(attr(z,"adjustment_applied"),"BH")
  expect_identical(attr(z,"interval_adjustment"),"none")
  B[1,1,1] <- NA_real_; attr(tab,"bootstrap_draws") <- B
  z <- agriGLMflow:::.vgam_category_contrasts(tab,"trt","holm")
  expect_identical(attr(z,"adjustment_applied"),"not_applied")
  expect_false("p.value.adj" %in% names(z))
})
