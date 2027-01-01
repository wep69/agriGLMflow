.multi_adjust_fixture <- function(missing = FALSE) {
  d <- data.frame(trt = factor(rep(c("A", "B", "C"), each = 8)),
    y = c(2,3,5,4,3,6,7,5,5,8,7,4,6,9,6,8,9,10,8,11,12,9,10,8),
    z = c(3,5,4,6,5,4,3,6,7,8,6,7,8,9,5,7,7,8,9,8,7,9,6,8), n = 12L)
  if (missing) d$z[1] <- NA
  agri_multiresponse(d, c("y", "z"), treatment = "trt",
    response_args = list(y = list(family = "poisson"), z = list(family = "binomial", denominator = "n")),
    workflow_args = list(posthoc = FALSE, anova_args = list(type = "I", test = "LR")))
}
.multi_adjust_plan <- function() setNames(lapply(c("y", "z"), function(nm)
  list(response = nm, source = "anova", keys = c(source = "trt", component = "conditional"))), c("H1", "H2"))

test_that("across-response adjustment uses original native omnibus probabilities", {
  w <- .multi_adjust_fixture(); h <- .multi_adjust_plan(); old <- w
  raw <- vapply(w$results, function(x) x$anova$p.value[x$anova$source == "trt"], numeric(1))
  for (m in c("holm", "bonferroni", "BH", "BY")) {
    a <- suppressWarnings(agri_adjust_responses(w, h, adjust = m))
    expect_identical(a$status, "computed")
    expect_equal(a$table$p.value.raw, unname(raw))
    expect_equal(a$table$p.value.across, unname(stats::p.adjust(raw, m)))
    expect_equal(a$table$family_size, rep(2L, 2))
  }
  expect_identical(w, old)
})

test_that("unavailable responses retain planned denominator and never receive decisions", {
  w <- .multi_adjust_fixture(TRUE); h <- .multi_adjust_plan()
  a <- agri_adjust_responses(w, h)
  expect_identical(a$status, "blocked_incomplete")
  expect_true(all(is.na(a$table$p.value.across)))
  b <- agri_adjust_responses(w, h, missing = "conservative", adjust = "BY")
  expect_identical(b$status, "partial_conservative")
  expect_equal(b$table$p.value.across[1], stats::p.adjust(c(b$table$p.value.raw[1], 1), "BY")[1])
  expect_true(is.na(b$table$reject_across[2]))
  expect_error(agri_adjust_responses(w, h, adjust = "BH", missing = "conservative"), "not enabled")
})

test_that("selectors reject duplicates and preserve missing hypotheses", {
  w <- .multi_adjust_fixture(); h <- .multi_adjust_plan()
  dup <- c(h, list(H3 = h[[1]])); dup$H3$keys <- rev(dup$H3$keys)
  expect_error(agri_adjust_responses(w, dup), "Duplicate")
  h$H2$keys["source"] <- "not_a_term"
  a <- agri_adjust_responses(w, h)
  expect_equal(a$table$status, c("computed", "unavailable"))
  expect_equal(nrow(agri_audit(a)), 3L)
})

test_that("explicit contrasts use raw rather than within-response adjusted P", {
  skip_if_not_installed("emmeans")
  d <- data.frame(trt = factor(rep(c("A", "B", "C"), each = 8)),
    y = c(2,3,5,4,3,6,7,5,5,8,7,4,6,9,6,8,9,10,8,11,12,9,10,8))
  d$z <- d$y + rep(c(0,2,1), length.out = nrow(d))
  w <- agri_multiresponse(d, c("y", "z"), treatment = "trt",
    workflow_args = list(family = "poisson", posthoc = FALSE,
      contrast_args = list(focal = "trt", method = "pairwise", adjust = "holm")))
  h <- setNames(lapply(c("y", "z"), function(nm) list(response = nm, source = "contrast",
    keys = c(contrast = "A - B"))), c("H1", "H2"))
  a <- agri_adjust_responses(w, h, adjust = "bonferroni")
  raw <- vapply(w$results, function(x) {t <- x$explicit_contrasts$table; t$p.value.raw[t$contrast == "A - B"]}, numeric(1))
  expect_identical(a$status, "computed")
  expect_equal(a$table$p.value.raw, unname(raw))
  expect_equal(a$table$p.value.across, unname(stats::p.adjust(raw, "bonferroni")))
  expect_equal(a$table$within_adjustment, rep("holm", 2))
})
