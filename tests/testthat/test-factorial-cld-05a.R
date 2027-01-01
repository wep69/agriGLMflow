test_that("logical pair matrix is label-safe and respects alpha", {
  skip_if_not_installed("multcompView")
  lev <- c("a-b", "a / b", "with spaces")
  fn <- agriGLMflow:::.cld_from_pairs
  x <- fn(lev, c(1L,1L,2L), c(2L,3L,3L), c(.01,.8,.8), .05, letters)
  expect_length(x, 3L)
  expect_false(anyNA(x))
  expect_error(fn(lev,c(1,1,1),c(2,2,3),c(.01,.8,.8),.05,letters), "Duplicate")
  expect_error(fn(lev,c(1,1,2),c(2,3,3),c(.01,NA,.8),.05,letters), "complete")
})

.cld_fixture_05a <- function() {
  d <- expand.grid(a=factor(c("A-1","A / 2")), b=factor(c("B 1","B 2")),
                   c=factor(c("C.1","C.2")), rep=1:8)
  d$y <- 5L + 3L*as.integer(d$a) + as.integer(d$b)*as.integer(d$c) + d$rep %% 4L
  d$n <- 40L
  d$s <- d$y + d$rep %% 2L
  d
}

test_that("three-factor letters use separate complete families", {
  skip_if_not_installed("emmeans")
  skip_if_not_installed("multcompView")
  d <- .cld_fixture_05a()
  m <- agri_model(d, formula=y~a*b*c, family="poisson", engine="stats")
  tab <- agri_factorial_cld(m,c("a","b","c"),alpha=.10,adjust="holm")
  f <- attr(tab,"agri_cld_families")
  expect_equal(nrow(tab),8L)
  expect_equal(nrow(f),12L)
  expect_true(all(f$status == "computed"))
  expect_true(all(f$n_pairs == 1))
  expect_false(anyNA(tab$.cld))
  expect_true(all(grepl("^[a-z]+$",tab$.cld_lower)))
  expect_true(all(grepl("^[A-Z]+$",tab$.cld_upper)))
  expect_true(all(grepl("^[\u03B1-\u03C9]+$",tab$.cld_greek)))
  expect_equal(attr(tab,"agri_inference")$alpha,.10)
  expect_equal(attr(tab,"agri_inference")$confidence_level,.95)
  expect_true(nrow(agri_audit(tab)) > 0)
  direct <- emmeans::emmeans(m$engine_fit, ~a|b*c)
  ref <- as.data.frame(summary(emmeans::contrast(direct,"pairwise"),adjust="holm"))
  actual <- do.call(rbind,attr(tab,"agri_cld_tests")[f$focal == "a"])
  expect_equal(sort(actual$p.value),sort(ref$p.value),tolerance=1e-10)
})

test_that("grouped binomial letters preserve response and test scales", {
  skip_if_not_installed("emmeans")
  skip_if_not_installed("multcompView")
  d <- .cld_fixture_05a()
  m <- agri_model(d,formula=cbind(s,n-s)~a*b*c,family="binomial",engine="stats")
  tab <- agri_factorial_cld(m,c("a","b","c"),focal="b")
  expect_true(all(is.na(tab$.cld_lower)))
  expect_true(all(is.na(tab$.cld_greek)))
  expect_false(anyNA(tab$.cld_upper))
  expect_equal(nrow(attr(tab,"agri_cld_families")),4L)
  expect_true(all(tab$prob > 0 & tab$prob < 1))
  expect_match(attr(tab,"agri_inference")$test_scale,"no response regridding")
  expect_error(agri_factorial_cld(m,c("a","b","c"),at=list(a="A-1")),"restrict")
  expect_error(agri_factorial_cld(m,c("a","b","c"),adjust="dunnett"),"Choose")
})

test_that("empty cells with an additive model withhold only affected families", {
  skip_if_not_installed("emmeans")
  skip_if_not_installed("multcompView")
  d <- .cld_fixture_05a()
  d <- d[!(d$a == levels(d$a)[1] & d$b == levels(d$b)[1] & d$c == levels(d$c)[1]),]
  m <- agri_model(d,formula=y~a+b+c,family="poisson",engine="stats")
  tab <- suppressWarnings(agri_factorial_cld(m,c("a","b","c")))
  f <- attr(tab,"agri_cld_families")
  expect_equal(sum(f$status == "blocked"),3L)
  expect_equal(sum(f$status == "computed"),9L)
  expect_true(all(is.na(tab$.cld[tab$.cell_n == 0])))
})

test_that("Tukey uses all three pairs and legacy formula remains available", {
  skip_if_not_installed("emmeans")
  skip_if_not_installed("multcompView")
  d <- expand.grid(trt=factor(c("A-1","A / 2","A 3")), rep=1:12)
  d$y <- 4L+3L*as.integer(d$trt)+d$rep%%5L
  m <- agri_model(d,formula=y~trt,family="poisson",engine="stats")
  tab <- agri_cld(m,~trt,adjust="tukey")
  expect_false(anyNA(tab$.cld))
  expect_equal(tab$.cld,tab$.cld_lower)
  tt <- attr(tab,"agri_cld_tests")[[1L]]
  ref <- as.data.frame(summary(emmeans::contrast(emmeans::emmeans(m$engine_fit,~trt),"pairwise"),adjust="tukey"))
  expect_equal(nrow(tt),3L)
  expect_equal(sort(tt$p.value),sort(ref$p.value),tolerance=1e-10)
  expect_equal(attr(tab,"agri_cld_families")$adjustment,"tukey")
})
