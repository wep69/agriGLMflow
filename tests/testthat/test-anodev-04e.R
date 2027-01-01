test_that("the shared Anodev row contract suppresses invalid inference", {
  row <- agriGLMflow:::.anodev_row
  t <- rbind(row("a", status = "computed", method = "LR", df = 1,
                 deviance = 2, statistic = 2, p = .16, percent = 20),
             row("b", status = "computed", method = "F", df = 1,
                 deviance = 3, statistic = 3, p = .1),
             row("c", status = "blocked", p = .01),
             row("d", status = "computed", method = "Wald", df = 1,
                 statistic = 2, p = 1.1))
  z <- agriGLMflow:::.anodev_validate_rows(t, "I", "stats")
  expect_identical(z$status, c("computed", "failed", "blocked", "failed"))
  expect_true(all(is.na(z$p.value[-1])))
  expect_equal(z$percent_deviance[1], 20)
  z <- agriGLMflow:::.anodev_validate_rows(t, "II", "glmmTMB")
  expect_true(all(is.na(z$percent_deviance)))
  expect_true(all(is.na(z$mean_deviance)))
})

test_that("notes describe only the selected inferential method", {
  notes <- agriGLMflow:::.anodev_notes
  expect_true(any(grepl("nested log likelihoods", notes("II", "LR", "en", "glmmTMB"))))
  expect_false(any(grepl("unit dispersion", notes("II", "LR", "en", "glmmTMB"))))
  expect_true(any(grepl("não é redução", notes("III", "Wald", "pt", "gamlss2"))))
  expect_true(any(grepl("do not apply", notes("III", "Wald", "en", "stats"))))
})

.anodev04e_data <- function(unbalanced = FALSE) {
  d <- expand.grid(a = factor(letters[1:3]), b = factor(1:2), rep = 1:5)
  d$y <- 10 + as.integer(d$a) + 2 * as.integer(d$b) +
    as.integer(d$a) * as.integer(d$b)/3 + sin(seq_len(nrow(d)))
  if (unbalanced) d <- d[-c(1, 2, 7, 15), , drop = FALSE]
  d
}

test_that("Gaussian sequential Anodev equals classical ANOVA in a balanced factorial", {
  d <- .anodev04e_data()
  m <- agri_model(d, formula = y ~ a*b, family = "gaussian", engine = "stats")
  t <- agri_anova(m, type = "I", test = "F")
  ref <- stats::anova(stats::lm(y ~ a*b, data = d))
  i <- t$status == "computed"
  expect_equal(t$deviance[i], unname(ref$`Sum Sq`[1:3]), tolerance = 1e-7)
  expect_equal(t$statistic[i], unname(ref$`F value`[1:3]), tolerance = 1e-7)
  expect_equal(t$p.value[i], unname(ref$`Pr(>F)`[1:3]), tolerance = 1e-7)
  expect_equal(sum(t$percent_deviance[i]), 100 * (m$engine_fit$null.deviance - m$engine_fit$deviance)/m$engine_fit$null.deviance)
  expect_identical(attr(t, "agri_anodev")$schema_version, "1.0")
})

test_that("unbalanced Gaussian II and III use their declared distinct null spaces", {
  d <- .anodev04e_data(TRUE)
  cc <- list(a = "contr.sum", b = "contr.sum")
  m <- agri_model(d, formula = y ~ a*b, family = "gaussian", engine = "stats", engine_args = list(contrasts = cc))
  t2 <- suppressWarnings(agri_anova(m, type = "II", test = "F"))
  t3 <- suppressWarnings(agri_anova(m, type = "III", test = "F"))
  full <- stats::lm(y ~ a*b, data = d, contrasts = cc)
  mse <- sum(residuals(full)^2)/df.residual(full)
  r0 <- stats::lm(y ~ b, data = d)
  r1 <- stats::lm(y ~ a+b, data = d)
  f2 <- (sum(residuals(r0)^2) - sum(residuals(r1)^2))/2/mse
  X <- model.matrix(full)
  reduced <- stats::lm.fit(X[, attr(X, "assign") != 1L, drop = FALSE], d$y)
  f3 <- (sum(reduced$residuals^2) - sum(residuals(full)^2))/2/mse
  expect_equal(t2$statistic[t2$source == "a"], f2, tolerance = 1e-7)
  expect_equal(t3$statistic[t3$source == "a"], f3, tolerance = 1e-7)
  expect_true(all(is.na(c(t2$percent_deviance, t3$percent_deviance))))
  expect_true(length(attr(t3, "agri_anodev")$warnings) > 0)
})
