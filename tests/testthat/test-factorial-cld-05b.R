.cld_hierarchy_fixture <- function() {
  set.seed(50502)
  d <- expand.grid(a = factor(1:2), b = factor(1:2), c = factor(1:2),
                   block = factor(1:24))
  # Reused local identifiers: the full parent tuple identifies each plot.
  d$wp <- d$a; d$sp <- d$b
  u <- rnorm(24, sd = .45)
  v <- rnorm(48, sd = .55)
  w <- rnorm(96, sd = .45)
  eta <- .2 * as.integer(d$a) + .15 * as.integer(d$b) +
    .25 * as.integer(d$c) + u[d$block] +
    v[as.integer(interaction(d$block,d$wp))] +
    w[as.integer(interaction(d$block,d$wp,d$sp))]
  d$y <- rpois(nrow(d), exp(2.6 + eta))
  d$n <- 80L; d$s <- rbinom(nrow(d), d$n, plogis(-1 + eta))
  d
}

test_that("global adjustment uses each planned raw P exactly once", {
  skip_if_not_installed("emmeans"); skip_if_not_installed("multcompView")
  d <- .cld_hierarchy_fixture()
  m <- agri_model(d, formula=y~a*b*c, family="poisson", engine="stats")
  for (method in c("holm", "bonferroni", "BH", "BY")) {
    z <- agri_factorial_cld(m,c("a","b","c"),adjust=method,scope="global")
    ff <- attr(z,"agri_cld_families"); tt <- do.call(rbind,attr(z,"agri_cld_tests"))
    expect_true(all(ff$status == "computed"))
    expect_equal(nrow(tt),12L)
    expect_equal(tt$p.value,stats::p.adjust(tt$p.value.raw,method=method))
    expect_equal(attr(z,"agri_inference")$planned_pairs,12)
    expect_false(anyNA(z$.cld))
  }
  expect_error(agri_factorial_cld(m,c("a","b","c"),scope="global"),"Global scope")
})

test_that("global inference is withheld for an incomplete planned family", {
  skip_if_not_installed("emmeans"); skip_if_not_installed("multcompView")
  d <- .cld_hierarchy_fixture(); d <- d[!(d$a == 1 & d$b == 1 & d$c == 1),]
  m <- agri_model(d,formula=y~a+b+c,family="poisson",engine="stats")
  z <- suppressWarnings(agri_factorial_cld(m,c("a","b","c"),adjust="holm",scope="global"))
  expect_true(all(is.na(z$.cld)))
  expect_true(all(attr(z,"agri_cld_families")$status != "computed"))
  tt <- do.call(rbind,attr(z,"agri_cld_tests"))
  expect_true(all(is.na(tt$p.value)))
  expect_true(all(is.finite(tt$p.value.raw)))
})

test_that("parent tuples count distinct nested experimental units", {
  d <- .cld_hierarchy_fixture()
  h <- list(identifiers=list(.cell_blocks="block", .cell_whole_plots=c("block","wp"),
                              .cell_subplots=c("block","wp","sp")))
  z <- agriGLMflow:::.cld_replication(d,list(seq_len(nrow(d)),which(d$a==1 & d$b==1 & d$c==1)),h)
  expect_equal(z$.cell_blocks,c(24L,24L))
  expect_equal(z$.cell_whole_plots,c(48L,24L))
  expect_equal(z$.cell_subplots,c(96L,24L))
})

test_that("split-split Poisson and grouped binomial preserve fitted strata", {
  skip_if_not_installed("emmeans"); skip_if_not_installed("multcompView")
  skip_if_not_installed("glmmTMB")
  d <- .cld_hierarchy_fixture()
  des <- agri_design(d,"split_split",block="block",whole_plot_factor="a",
    subplot_factor="b",subsubplot_factor="c",whole_plot_id="wp",subplot_id="sp")
  for (response in c("y","s")) {
    m <- if (response == "y") agri_model(design=des,response="y",family="poisson",engine="glmmTMB") else
      agri_model(design=des,response="s",denominator="n",family="binomial",engine="glmmTMB")
    z <- agri_factorial_cld(m,c("a","b","c"),adjust="holm",scope="global")
    expect_equal(z$.cell_whole_plots,rep(24L,8))
    expect_equal(z$.cell_subplots,rep(24L,8))
    expect_equal(z$.cell_blocks,rep(24L,8))
    expect_equal(attr(z,"agri_inference")$design$random_terms,des$random_terms)
    expect_false(anyNA(z$.cld))
    tt <- do.call(rbind,attr(z,"agri_cld_tests"))
    ref <- emmeans::emmeans(m$engine_fit,~a|b*c,component="cond")
    ref <- as.data.frame(summary(emmeans::contrast(ref,"pairwise"),adjust="none"))
    expect_equal(sort(tt$p.value.raw[tt$focal=="a"]),sort(ref$p.value),tolerance=1e-8)
    expect_error(agri_factorial_cld(m,c("a","b")),"all declared")
  }
})

test_that("randomized complete blocks use original lme4 covariance", {
  skip_if_not_installed("emmeans"); skip_if_not_installed("multcompView")
  skip_if_not_installed("lme4")
  d <- .cld_hierarchy_fixture()
  des <- agri_design(d,"rcbd",treatment=c("a","b","c"),block="block")
  m <- agri_model(design=des,response="y",family="poisson",engine="lme4")
  z <- agri_factorial_cld(m,c("a","b","c"),focal="a",adjust="holm")
  expect_equal(z$.cell_blocks,rep(24L,8))
  expect_false(anyNA(z$.cld_lower))
  tt <- do.call(rbind,attr(z,"agri_cld_tests"))
  ref <- as.data.frame(summary(emmeans::contrast(emmeans::emmeans(m$engine_fit,~a|b*c),"pairwise"),adjust="holm"))
  expect_equal(sort(tt$p.value),sort(ref$p.value),tolerance=1e-8)
})

test_that("split-plot counts whole plots without pooling repeated local IDs", {
  skip_if_not_installed("emmeans"); skip_if_not_installed("multcompView")
  skip_if_not_installed("lme4")
  d <- .cld_hierarchy_fixture(); d <- d[d$c==1,]
  d <- droplevels(d)
  des <- agri_design(d,"split_plot",block="block",whole_plot_factor="a",
    subplot_factor="b",whole_plot_id="wp")
  m <- agri_model(design=des,response="y",family="poisson",engine="lme4")
  z <- agri_factorial_cld(m,c("a","b"),adjust="holm")
  expect_equal(z$.cell_whole_plots,rep(24L,4))
  expect_equal(z$.cell_blocks,rep(24L,4))
  expect_false(anyNA(z$.cld))
})
