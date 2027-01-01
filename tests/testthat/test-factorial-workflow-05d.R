.workflow_05d_data <- function() {
  d <- expand.grid(a = factor(1:3), b = factor(1:2), c = factor(1:2), block = factor(1:12))
  d$y <- 5L + 2L * as.integer(d$a) + as.integer(d$b) * as.integer(d$c) + as.integer(d$block) %% 5L
  d$n <- 40L
  d$s <- d$y + as.integer(d$block) %% 2L
  d
}

test_that("factorial workflow is opt-in and validates named requests", {
  d <- .workflow_05d_data()
  args <- list(data = d, response = "y", treatment = c("a", "b", "c"),
               design = "factorial", family = "poisson", select = FALSE)
  w <- do.call(agri_workflow, args)
  expect_null(w$factorial)
  expect_error(do.call(agri_workflow, c(args, list(factorial_args = list(adjust = "holm")))), "explicit factors")
  expect_error(do.call(agri_workflow, c(args, list(factorial_args = list(factors = "a", object = NULL)))), "named list")
  expect_error(do.call(agri_workflow, c(args, list(anova_args = list(type = "II", object = NULL)))), "named list")
  w <- do.call(agri_workflow, c(args, list(factorial_args = list(factors = c("a", "b", "c")),
                                          anova_args = list(type = "II"))))
  expect_identical(w$factorial$status, "not_run")
  expect_null(w$factorial$table)
  expect_true(any(agri_audit(w)$step == "workflow/factorial_request"))
  expect_true(any(w$anodev_audit$decision == "not_run"))
})

test_that("explicit workflow letters retain native results for count and grouped binomial", {
  skip_if_not_installed("emmeans"); skip_if_not_installed("multcompView")
  d <- .workflow_05d_data()
  f <- list(factors = c("a", "b", "c"), focal = c("a", "c"), scope = "global", adjust = "holm", language = "pt")
  for (fam in c("poisson", "binomial")) {
    w <- agri_workflow(d, if (fam == "poisson") "y" else "s",
      denominator = if (fam == "binomial") "n" else NULL,
      treatment = c("a", "b", "c"), design = "factorial", family = fam,
      design_args = list(block = "block", block_effect = "fixed"),
      model_args = list(engine = "stats"), posthoc = FALSE,
      factorial_args = f, anova_args = list(type = "II", test = "LR", language = "pt"))
    expect_identical(w$factorial$status, "computed")
    expect_null(w$means); expect_null(w$contrasts); expect_null(w$figures)
    direct <- do.call(agri_factorial_cld, c(list(object = w$selected_model), f))
    expect_equal(w$factorial$table$.cld, direct$.cld)
    expect_equal(w$factorial$pair_ledger, attr(direct, "agri_cld_pair_ledger"))
    expect_equal(w$factorial$families, attr(direct, "agri_cld_families"))
    expect_equal(w$factorial$membership, attr(direct, "agri_cld_membership"))
    expect_true(all(is.na(w$factorial$table$.cld_upper)))
    expect_equal(nrow(w$factorial$pair_ledger), sum(w$factorial$families$n_pairs))
    expect_identical(attr(w$anova, "agri_anodev")$type, "II")
    expect_true(any(agri_audit(w)$step == "anodev"))
    expect_true(any(agri_audit(w)$step == "workflow/factorial"))
    file <- tempfile(fileext = ".md")
    agri_report(w, file = file)
    md <- readLines(file, encoding = "UTF-8")
    expect_true(any(grepl("Explicit factorial comparisons", md, fixed = TRUE)))
    expect_true(any(grepl("Pairwise audit ledger", md, fixed = TRUE)))
    expect_true(any(grepl("Exploratory unadjusted P values are for audit only", md, fixed = TRUE)))
    expect_true(any(grepl("Analysis of deviance", md, fixed = TRUE)))
    unlink(file)
  }
})

test_that("Anodev and explicit comparisons fail independently", {
  skip_if_not_installed("emmeans"); skip_if_not_installed("multcompView")
  d <- .workflow_05d_data()
  args <- list(data = d, response = "y", treatment = c("a", "b", "c"),
    design = "factorial", family = "poisson", model_args = list(engine = "stats"))
  w <- do.call(agri_workflow, c(args, list(anova_args = list(type = "invalid"),
    factorial_args = list(factors = c("a", "b", "c")))))
  expect_null(w$anova)
  expect_identical(w$factorial$status, "computed")
  expect_true(any(w$inference_failures$step == "workflow/anova"))
  w <- do.call(agri_workflow, c(args, list(anova_args = list(type = "II"),
    factorial_args = list(factors = c("a", "b", "c"), adjust = "tukey", scope = "global"))))
  expect_false(is.null(w$selected_model))
  expect_false(is.null(w$anova))
  expect_identical(w$factorial$status, "failed")
  expect_null(w$factorial$table)
  expect_true(any(w$inference_failures$step == "workflow/factorial"))
})

test_that("report tables retain compound letter delimiters", {
  md <- agriGLMflow:::.report_table_md(data.frame(.cld = "a|aa"))
  expect_true(any(grepl("a&#124;aa", md, fixed = TRUE)))
})
