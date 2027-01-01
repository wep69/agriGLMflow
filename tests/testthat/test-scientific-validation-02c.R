validation_env_02c <- function() {
  e <- new.env(parent=globalenv())
  sys.source(system.file("simulation","14_scientific_validation.R",package="agriGLMflow"),envir=e)
  e
}

test_that("Monte Carlo gates bound missing outcomes and do not certify smoke runs", {
  e <- validation_env_02c()
  z <- e$validation_mc(c(0,1,NA),.075)
  expect_equal(z$conditional_rate,.5)
  expect_equal(z$empirical_lower,1/3)
  expect_equal(z$empirical_upper,2/3)
  expect_identical(z$gate,"smoke_only")
  expect_equal(e$validation_mc(rep(0,2000),.075)$gate,"pass")
  expect_equal(e$validation_mc(rep(1,2000),.075)$gate,"fail")
  expect_equal(e$validation_mc(rep(NA_real_,2000),.075)$gate,"blocked")
  expect_equal(e$validation_mc(rep(1,2000),.925,"lower")$gate,"pass")
  expect_error(e$validation_mc(c(.5,0),.075))
})

test_that("FDP distinguishes true and false discoveries and no discoveries", {
  e <- validation_env_02c()
  expect_equal(unname(e$validation_fdp(c(.01,.02,.9),c(0,1,0))),c(.5,1,1))
  expect_equal(unname(e$validation_fdp(rep(1,3),c(0,1,0))),c(0,0,0))
  expect_equal(e$validation_mc(rep(0,2000),.075,bounded_mean=TRUE)$gate,"pass")
})

test_that("pairwise hypotheses are complete and label aligned", {
  e <- validation_env_02c(); truth <- c(T1=0,T2=.5,T3=0)
  t <- data.frame(contrast=c("T2 - T3","T1 - T3","T1 - T2"),p.value=c(.01,.9,.02))
  expect_equal(e$validation_pairs(t,truth)$truth,c(-.5,0,.5))
  expect_error(e$validation_pairs(t[-1,],truth),"Incomplete")
  t$p.value[1] <- NA_real_; expect_error(e$validation_pairs(t,truth),"Invalid")
})

test_that("supplementary scenarios do not reuse frozen A-L seeds", {
  d <- system.file("simulation",package="agriGLMflow")
  sc <- utils::read.csv(file.path(d,"scientific_grid_02C.csv"))
  orig <- utils::read.csv(file.path(d,"scenario_grid.csv")); seeds <- utils::read.csv(file.path(d,"seeds.csv"))
  expect_equal(nrow(sc),46L)
  expect_false(anyDuplicated(sc$id)>0L)
  expect_false(anyDuplicated(sc$seed)>0L)
  expect_length(intersect(sc$seed,seeds$seed[seq_len(nrow(orig))]),0L)
  expect_setequal(sc$blocks,c(3,4,6,10,20))
})

test_that("inference runner preserves RNG and accounts for all replicates", {
  skip_if_not_installed("emmeans"); skip_if_not_installed("multcompView")
  e <- validation_env_02c()
  sc <- data.frame(id="smoke",module="inference",blocks=10L,family="poisson",block_effect="fixed",effect=.5,fault="none",seed=707L)
  set.seed(11); old <- .Random.seed; z <- e$run_scientific_scenario(sc,reps=2L)
  expect_identical(.Random.seed,old)
  expect_equal(z$attempted,2L)
  expect_true(all(z$summary$attempted==2L))
  expect_true(all(z$summary$available+z$summary$missing==2L))
  expect_true(all(z$summary$gate %in% c("smoke_only","descriptive")))
})

test_that("DHARMa supplement records both simulation modes or explicit failures", {
  skip_if_not_installed("glmmTMB"); skip_if_not_installed("DHARMa",minimum_version="0.5.0")
  e <- validation_env_02c()
  sc <- data.frame(id="smoke_dh",module="diagnostics",blocks=20L,family="poisson",block_effect="random",effect=0,fault="none",seed=711L)
  z <- e$run_scientific_scenario(sc,reps=1L,nsim=50L)
  expect_equal(z$attempted,1L)
  expect_true(all(c("conditional_dispersion","unconditional_dispersion") %in% z$summary$metric))
  expect_true(all(z$summary$available+z$summary$missing==1L))
})
