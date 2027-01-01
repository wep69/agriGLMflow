# Frozen data with substantial block heterogeneity, avoiding an intentional boundary.
.anodev04b_data <- function() {
  set.seed(4204)
  d <- expand.grid(a = factor(letters[1:3]), b = factor(1:2), block = factor(1:20), rep = 1:2)
  u <- rnorm(20, 0, 0.7)
  d$y <- rpois(nrow(d), exp(2 + 0.25 * as.integer(d$a) + 0.2 * as.integer(d$b) + u[d$block]))
  d$n <- 30L
  d$s <- rbinom(nrow(d), d$n, plogis(-1 + 0.3 * as.integer(d$a) + u[d$block]))
  d
}

test_that("mixed Wald and conditional LR agree with lme4 reference", {
  skip_if_not_installed("lme4")
  d <- .anodev04b_data()
  m <- agri_model(d, formula = y ~ a+b+(1|block), family = "poisson", engine = "lme4")
  t <- agri_anova(m, type = "III", test = "Wald")
  i <- which(attr(model.matrix(m$engine_fit), "assign") == 1L)
  b <- lme4::fixef(m$engine_fit)[i]; V <- as.matrix(vcov(m$engine_fit))[i,i,drop=FALSE]
  expect_equal(t$statistic[t$source == "a"], as.numeric(crossprod(b, solve(V,b))))
  lr <- agri_anova(m, type = "II", test = "LR")
  reduced <- lme4::glmer(y ~ b+(1|block), d, family = poisson())
  expect_equal(lr$statistic[lr$source == "a"], 2*as.numeric(logLik(m$engine_fit)-logLik(reduced)), tolerance=1e-5)
  expect_true(all(is.na(lr$p.value[lr$scope == "random"])))
  expect_true(all(is.na(lr$percent_deviance)))
})

test_that("glmmTMB grouped binomial LR preserves denominator and random structure", {
  skip_if_not_installed("glmmTMB")
  d <- .anodev04b_data()
  m <- agri_model(d, formula = cbind(s,n-s) ~ a+b+(1|block), family = "binomial", engine = "glmmTMB")
  t <- agri_anova(m, type="I", test="LR")
  r <- glmmTMB::glmmTMB(cbind(s,n-s) ~ a+(1|block), d, family=binomial())
  expect_equal(t$statistic[t$source == "b"], 2*as.numeric(logLik(m$engine_fit)-logLik(r)), tolerance=1e-5)
  expect_true(any(t$scope == "random" & t$status == "retained"))
})

test_that("GLMMadaptive conditional Wald matches its coefficient covariance", {
  skip_if_not_installed("GLMMadaptive")
  d <- .anodev04b_data()
  m <- agri_model(d, formula = y ~ a+b+(1|block), family = "poisson", engine = "GLMMadaptive")
  t <- agri_anova(m, type="III", test="Wald")
  beta <- GLMMadaptive::fixef(m$engine_fit)
  nms <- grep("^a", names(beta), value=TRUE)
  V <- vcov(m$engine_fit)[nms,nms,drop=FALSE]
  expect_equal(t$statistic[t$source == "a"], as.numeric(crossprod(beta[nms], solve(V,beta[nms]))))
  lr <- agri_anova(m, type="II", test="LR")
  reduced <- GLMMadaptive::mixed_model(y ~ b, ~1|block, data=d, family=poisson())
  expect_equal(lr$statistic[lr$source == "a"], 2*as.numeric(logLik(m$engine_fit)-logLik(reduced)), tolerance=1e-5)
})

test_that("REML and unsupported mixed hypotheses are rejected explicitly", {
  skip_if_not_installed("lme4")
  d <- .anodev04b_data()
  set.seed(444)
  d$g <- 10 + as.integer(d$a) + rnorm(20, sd=3)[d$block] + rnorm(nrow(d))
  m <- agri_model(d, formula = g ~ a+(1|block), family="gaussian", engine="lme4")
  expect_error(agri_anova(m,type="I",test="LR"), "ML, not REML")
  expect_error(agri_anova(m,type="III",test="LR"), "Type III LR")
  expect_error(agri_anova(m,type="III",test="F"), "denominator-df")
})

test_that("mixed type III factorial hypotheses require centered coding", {
  skip_if_not_installed("lme4")
  d <- .anodev04b_data()
  m <- agri_model(d, formula=y~a*b+(1|block), family="poisson", engine="lme4", engine_args=list(contrasts=list(a="contr.treatment", b="contr.treatment")))
  expect_error(agri_anova(m,type="III"), "sum-to-zero")
  m <- agri_model(d, formula=y~a*b+(1|block), family="poisson", engine="lme4", engine_args=list(contrasts=list(a="contr.sum", b="contr.sum")))
  t <- agri_anova(m,type="III")
  expect_true(all(c("a","b","a:b") %in% t$source[t$status=="computed"]))
})

test_that("glmmTMB Wald uses the requested dispersion or zero coefficient block", {
  skip_if_not_installed("glmmTMB")
  d <- .anodev04b_data()
  set.seed(4205)
  d$y <- rnbinom(nrow(d), mu=exp(2 + .3*as.integer(d$a) + rnorm(20,sd=.6)[d$block]), size=ifelse(d$b==1,3,12))
  m <- agri_model(d, formula=y~a+(1|block), family="nbinom2", engine="glmmTMB", dispformula=~b)
  t <- agri_anova(m,type="III",component="dispersion")
  b <- glmmTMB::fixef(m$engine_fit)$disp[-1]; V <- vcov(m$engine_fit)$disp[-1,-1,drop=FALSE]
  expect_equal(t$statistic[t$source=="b"], as.numeric(crossprod(b,solve(V,b))))
  d$y[rbinom(nrow(d),1,ifelse(d$b==1,.15,.4))==1] <- 0L
  m <- agri_model(d, formula=y~a+(1|block), family="zinb2", engine="glmmTMB", ziformula=~b, dispformula=~b)
  t <- agri_anova(m,type="III",component="zero")
  b <- glmmTMB::fixef(m$engine_fit)$zi[-1]; V <- vcov(m$engine_fit)$zi[-1,-1,drop=FALSE]
  expect_equal(t$statistic[t$source=="b"], as.numeric(crossprod(b,solve(V,b))))
  expect_error(agri_anova(m,type="I",component="zero"), "nonconditional")
})
