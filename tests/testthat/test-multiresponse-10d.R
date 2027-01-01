.multi_10d_fixture <- function() {
  data.frame(trt=factor(rep(c("A","B"),each=8)),
    y=c(2,3,5,4,3,6,7,5,5,8,7,4,6,9,6,8),
    z=c(3,5,4,6,5,4,3,6,7,8,6,7,8,9,5,7), n=12L)
}
.multi_10d_plan <- function() list(H1=list(response="y",source="anova",keys=c(source="trt",component="conditional")),
    H2=list(response="z",source="anova",keys=c(source="trt",component="conditional")))
.multi_10d_run <- function(d=.multi_10d_fixture()) agri_multiresponse(d,c("y","z"),treatment="trt",
    response_args=list(y=list(family="poisson"),z=list(family="binomial",denominator="n")),
    workflow_args=list(posthoc=FALSE,anova_args=list(type="I",test="LR")),
    adjustment_args=list(hypotheses=.multi_10d_plan(),adjust="BY"))

test_that("prespecified family is stored and reused without changing original inference", {
  w <- .multi_10d_run()
  expect_identical(w$adjustment$status,"computed")
  expect_identical(w$adjustment$table,agri_adjust_responses(w,.multi_10d_plan(),adjust="BY")$table)
  expect_identical(agri_publication_tables(w)$tables$across_response_tests$data,w$adjustment$table)
  expect_true("multiresponse/plan" %in% agri_audit(w)$step)
  expect_true(all(agri_multiresponse_tables(w)$tables$r001_audit$data$response == "y"))
  f <- tempfile(fileext=".md"); on.exit(unlink(f),add=TRUE)
  agri_report(w,file=f)
  expect_true(any(grepl("across_response_tests",readLines(f))))
})

test_that("invalid prespecified family is rejected before any design fitting", {
  h <- .multi_10d_plan(); h$H2$response <- "absent"
  expect_error(agri_multiresponse(.multi_10d_fixture(),c("y","z"),treatment="missing",
    adjustment_args=list(hypotheses=h)),"existing response")
})

test_that("unverified row mapping prevents consolidated inference and adjustment", {
  w <- .multi_10d_run(); w$adjustment <- NULL
  w$ledger$row_mapping[2L] <- "not_assessed"
  a <- agri_adjust_responses(w,.multi_10d_plan())
  expect_identical(a$status,"blocked_incomplete")
  expect_true(all(is.na(a$table$p.value.across)))
  p <- agri_multiresponse_tables(w)
  expect_false("r002_anova" %in% names(p$tables))
  expect_true("r002_status" %in% names(p$tables))
})

test_that("prespecified missing response stays in the planned family", {
  d <- .multi_10d_fixture(); d$z[1L] <- NA
  w <- .multi_10d_run(d)
  expect_identical(w$ledger$status[2L],"blocked")
  expect_identical(w$adjustment$status,"blocked_incomplete")
  expect_equal(w$adjustment$table$family_size,c(2L,2L))
  expect_true(all(is.na(w$adjustment$table$reject_across)))
})
