.release_env_11b <- function() {
  e <- new.env(parent=globalenv())
  sys.source(system.file("simulation","release_calibration_11b.R",package="agriGLMflow"),envir=e)
  e
}
test_that("release calibration bounds failed replicates and separates smoke decisions", {
  e <- .release_env_11b()
  z <- e$.release_mc_11b(c(0,1,NA),"upper",.075,FALSE)
  expect_equal(z$metric_min,1/3); expect_equal(z$metric_max,2/3)
  expect_identical(z$decision,"preliminary")
  expect_identical(e$.release_mc_11b(rep(0,2000),"upper",.075,TRUE)$decision,"pass")
  expect_identical(e$.release_mc_11b(rep(1,2000),"lower",.925,TRUE)$decision,"pass")
  expect_identical(e$.release_mc_11b(rep(NA_real_,2000),"lower",.925,TRUE)$decision,"fail")
  expect_error(e$.release_mc_11b(c(.5,1),"upper",.075,FALSE))
  expect_equal(e$.release_mc_11b(c(.5,0,NA),"upper",.075,FALSE,binary=FALSE)$metric_max,.5)
})
test_that("contrast calibration retains all planned method configurations", {
  skip_if_not_installed("emmeans")
  e <- .release_env_11b()
  z <- e$run_contrast_calibration_11b(nsim=1L,blocks=10L,families="poisson",block_effects="fixed",partial=TRUE)
  expect_equal(nrow(z$ledger),13L)
  expect_true(all(z$summary$decision=="preliminary"))
  expect_true(all(z$ledger$adjust %in% c("tukey","bonferroni","mvt","holm","BH","BY")))
  expect_true(all(z$ledger$error[z$ledger$method=="planned" & z$ledger$adjust=="holm"]==""))
})
