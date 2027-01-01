test_that("probability schema checks simplex and matches by category name", {
  p <- matrix(c(.2,.7,.8,.3), 2, dimnames = list(NULL, c("B", "A")))
  q <- .vgam_probability_matrix(p, c("A", "B"), 2L)
  expect_equal(colnames(q), c("A", "B"))
  expect_equal(unname(rowSums(q)), c(1,1))
  expect_error(.vgam_probability_matrix(p * 2, c("A", "B"), 2L), "simplex")
  expect_error(.vgam_probability_matrix(p, c("A", "C"), 2L), "labels")
  p[1,1] <- NA_real_
  expect_error(.vgam_probability_matrix(p, c("A", "B"), 2L), "simplex")
})

test_that("centered bootstrap category contrasts pool all categories and keep pointwise intervals", {
  tab <- data.frame(trt = rep(c("A","B"), each = 2), outcome = rep(c("x","y"), 2), estimate = c(.6,.4,.4,.6))
  B <- array(0, c(200,2,2)); d <- seq(-.1,.1,length.out=200)
  B[,1,1] <- .6+d; B[,1,2] <- .4-d; B[,2,1] <- .4; B[,2,2] <- .6
  attr(tab,"bootstrap_draws") <- B
  attr(tab,"levels") <- c("A","B"); attr(tab,"outcomes") <- c("x","y")
  z <- .vgam_category_contrasts(tab,"trt","BY")
  expect_equal(z$p.value.adj, stats::p.adjust(z$p.value,"BY"))
  expect_true(all(z$p.value > 0))
  expect_match(attr(z,"adjustment_note"),"pointwise")
  expect_error(.vgam_category_contrasts(tab,"trt","dunnett"),"family")
  expect_error(.vgam_category_contrasts(tab,"trt","holm",method="dunnett"),"explicit control")
  z2 <- .vgam_category_contrasts(tab,"trt","max-t")
  expect_match(attr(z2,"adjustment_note"),"not exact")
  expect_true(all(z2$lower.CL >= -1 & z2$upper.CL <= 1))
})

test_that("category grids reject missing interaction cells and unknown reference levels", {
  d <- data.frame(y = factor(rep(c("x","y","z"),4)), a = factor(rep(c("A","B"),each=6)), b = factor(rep(c("L","H"),6)))
  o <- list(data=d, formula=y~a*b, response=list(name="y"), engine_args=list())
  expect_length(.vgam_category_grid(o,"a",list())$grids,2)
  expect_error(.vgam_category_grid(o,"a",list(b="missing")),"Unknown")
  o$data <- d[!(d$a == "B" & d$b == "H"),]
  expect_error(.vgam_category_grid(o,"a",list()),"Rank-deficient|Empty interaction")
})

test_that("multinomial predictions match native fixed-reference probabilities", {
  skip_if_not_installed("VGAM")
  d <- data.frame(trt=factor(rep(c("A","B"),each=90)), y=factor(c(rep(c("x","y","z"),c(40,30,20)),rep(c("x","y","z"),c(20,35,35)))))
  m <- agri_multinomial(d,y~trt)
  a <- agri_means(m,"trt")
  expect_equal(as.numeric(tapply(a$table$estimate,a$table$trt,sum)), c(1,1))
  nd <- d; nd$trt <- factor(rep("A",nrow(d)),levels=levels(d$trt))
  pr <- stats::predict(m$engine_fit,newdata=nd,type="response")
  expect_equal(a$table$estimate[a$table$trt=="A"], unname(colMeans(pr)[a$table$outcome[a$table$trt=="A"]]), tolerance=1e-7)
  expect_error(agri_cld(m,"trt"),"Compact letters are not enabled")
  diag <- agri_diagnose(m)
  expect_identical(diag$VGAM$category$status,"available")
  expect_equal(sum(diag$VGAM$category$calibration$fitted),1)
})

test_that("fixed-design parametric bootstrap is reproducible and accounts for failures", {
  skip_if_not_installed("VGAM")
  d <- data.frame(trt=factor(rep(c("A","B"),each=90)), y=factor(c(rep(c("x","y","z"),c(40,30,20)),rep(c("x","y","z"),c(20,35,35)))))
  m <- agri_multinomial(d,y~trt)
  set.seed(456); old <- .Random.seed
  a <- suppressWarnings(agri_means(m,"trt",bootstrap=8))
  b <- suppressWarnings(agri_means(m,"trt",bootstrap=8))
  expect_identical(.Random.seed, old)
  expect_equal(a$table,b$table)
  z <- a$inference$category_bootstrap
  expect_equal(z$successful+z$failed,8)
})

test_that("nominal DHARMa uses separate indicator diagnostics", {
  skip_if_not_installed("VGAM"); skip_if_not_installed("DHARMa")
  d <- data.frame(trt=factor(rep(c("A","B"),each=90)), y=factor(c(rep(c("x","y","z"),c(40,30,20)),rep(c("x","y","z"),c(20,35,35)))))
  m <- agri_multinomial(d,y~trt)
  z <- agri_diagnose(m,simulate=TRUE,nsim=100)$VGAM$DHARMa
  expect_equal(names(z$residuals),levels(d$y))
  expect_equal(z$tests$p.value.holm,stats::p.adjust(z$tests$p.value,"holm"))
})

test_that("ordinal and composition outputs preserve their different estimands", {
  skip_if_not_installed("VGAM")
  d <- data.frame(trt=factor(rep(c("A","B"),each=90)), y=ordered(c(rep(c("x","y","z"),c(40,30,20)),rep(c("x","y","z"),c(20,35,35)))))
  m <- agri_ordinal(d,y~trt,model="cumulative",parallel=TRUE)
  a <- agri_means(m,"trt")
  expect_equal(as.numeric(tapply(a$table$estimate,a$table$trt,sum)),c(1,1))
  pit <- agri_diagnose(m)$VGAM$category$ordinal_pit
  expect_length(pit,nrow(d)); expect_true(all(pit >= 0 & pit <= 1))
  # Function x dataset name collision (Phase C decision): load into a
  # separate environment so the dataset does not mask the function.
  .de <- new.env(); data(agri_composition_data, envir = .de)
  dm <- agri_composition(.de$agri_composition_data,cbind(root,stem,leaf)~treatment)
  cm <- agri_means(dm,"treatment")
  expect_identical(cm$inference$estimand_component,"expected_component_share")
  expect_error(agri_means(dm,"treatment",bootstrap=200),"point estimates only")
})
