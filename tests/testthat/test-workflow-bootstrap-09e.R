.bootstrap_09e_data <- function() {
  data.frame(trt = factor(rep(c("A", "B"), each = 12)), y = c(2:13, 5:16))
}

test_that("bootstrap jobs require explicit valid requests and do not run without a model", {
  d <- .bootstrap_09e_data()
  w <- agri_workflow(d, "y", treatment = "trt", family = "poisson", select = FALSE)
  expect_null(w$bootstrap)
  job <- list(coef = list(operation = "resample", args = list(R = 10L, type = "parametric", statistic = "coef")))
  w <- agri_workflow(d, "y", treatment = "trt", family = "poisson", select = FALSE, bootstrap_args = job)
  expect_identical(w$bootstrap$ledger$status, "not_run")
  expect_true(any(agri_audit(w)$step == "workflow/bootstrap/coef"))
  expect_error(agri_workflow(d, "y", treatment = "trt", family = "poisson", bootstrap_args = list(job)), "named list")
  expect_error(agriGLMflow:::.workflow_bootstrap_options(list(bad = list(operation = "means", args = list(specs = "trt", bootstrap = 0L)))), "positive integer")
  expect_error(agriGLMflow:::.workflow_bootstrap_options(c(job, setNames(job, "COEF"))), "unique safe")
})

test_that("workflow isolates bootstrap failures and retains independent inference", {
  d <- .bootstrap_09e_data()
  jobs <- list(bad = list(operation = "resample", args = list(R = 3L, type = "parametric", statistic = "coef", unit = "trt")),
    good = list(operation = "resample", args = list(R = 6L, type = "parametric", statistic = "coef", seed = 37L)))
  w <- suppressWarnings(agri_workflow(d, "y", treatment = "trt", family = "poisson", model_args = list(engine = "stats"),
    posthoc = FALSE, bootstrap_args = jobs, publication_args = list(language = "pt")))
  expect_identical(w$bootstrap$ledger$status, c("failed", "blocked"))
  expect_equal(nrow(w$bootstrap$jobs$good$bootstrap$ledger), 6L)
  expect_true(is.null(w$means))
  expect_true("bootstrap_jobs" %in% names(w$publication$tables$tables))
  expect_true("bootstrap_good_replicates" %in% names(w$publication$tables$tables))
  expect_true(any(agri_audit(w)$step == "workflow/bootstrap/bad"))
})

test_that("batch boundary retains seeds, order and legacy values", {
  d <- .bootstrap_09e_data()
  m <- agri_model(d, response = "y", design = agri_design(d, "crd", treatment = "trt"), family = "poisson", engine = "stats")
  b <- suppressWarnings(agri_bootstrap(m, R = 65L, type = "parametric", statistic = "coef", seed = 14L))
  expect_identical(b$ledger$replicate, seq_len(65L))
  expect_equal(b$batch_size, 64L)
  expect_equal(length(b$values), b$successful)
  expect_identical(rownames(b$matrix), as.character(b$ledger$replicate[b$ledger$status == "ok"]))
  plan <- agriGLMflow:::.bootstrap_plan(m, "parametric")
  for (i in c(1L, 64L, 65L)) {
    z <- agriGLMflow:::.bootstrap_one(i, m, plan, "coef", NULL, "response", b$target, b$ledger$seed)
    expect_identical(z$status, b$ledger$status[i])
    if (z$status == "ok") expect_equal(as.numeric(z$value), as.numeric(b$matrix[as.character(i), ]))
  }
})

test_that("stored bootstrap graphics do not refit and preserve missing stability", {
  skip_if_not_installed("ggplot2")
  b <- structure(list(matrix = matrix(c(1,2,3), ncol=1L, dimnames=list(as.character(1:3), "a")),
    target=c(a=2), successful=3L, R=4L, interval_status="blocked_failures",
    ledger=data.frame(replicate=1:4,status=c(rep("ok",3),"refit"))), class="agri_bootstrap")
  p <- agri_plot_bootstrap(b)
  expect_s3_class(p,"ggplot")
  expect_equal(p$data$value, c(1,2,3))
  expect_error(agri_plot_bootstrap(b,"unknown"),"one to twelve")
  m <- matrix(NA_real_,2,2,dimnames=list(c("A","B"),c("A","B")))
  z <- structure(list(shared_matrices=list(F1=m),bootstrap=b),class="agri_cld_stability")
  p2 <- agri_plot(z,type="cld_stability")
  expect_s3_class(p2,"ggplot")
  expect_true(all(is.na(p2$data$frequency)))
})
