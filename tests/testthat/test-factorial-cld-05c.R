test_that("multi-character symbols have explicit membership, not character overlap", {
  skip_if_not_installed("multcompView")
  fn <- agriGLMflow:::.cld_from_pairs
  k <- 27L; lv <- paste0("L",seq_len(k)); ab <- utils::combn(k,2L)
  for (i in 1:3) {
    z <- fn(lv,ab[1,],ab[2,],rep(.001,ncol(ab)),.05,
            agriGLMflow:::.cld_alphabet(i),details=TRUE)
    expect_equal(sum(rowSums(z$membership)),k)
    expect_equal(unname(tcrossprod(z$membership*1L)>0),diag(TRUE,k))
    expect_equal(length(unique(z$letters)),k)
    expect_identical(z$separator,"|")
  }
  expect_identical(agriGLMflow:::.cld_order(c(2,2,1),c("b","a","c"),c("a","b","c")),c(2L,1L,3L))
  expect_error(fn(c("a","b"),1,2,.01,.05,letters,order=c(1,1)),"order")
})

test_that("empty cells preserve the complete pair ledger without adjusted partial inference", {
  skip_if_not_installed("emmeans"); skip_if_not_installed("multcompView")
  d <- expand.grid(a=factor(1:3),b=factor(1:2),c=factor(1:2),rep=1:8)
  d$y <- 5L+as.integer(d$a)+as.integer(d$b)+as.integer(d$c)+d$rep%%4L
  d <- d[!(d$a==1 & d$b==1 & d$c==1),]
  m <- agri_model(d,formula=y~a+b+c,family="poisson",engine="stats")
  for (scope in c("family","global")) {
    z <- suppressWarnings(agri_factorial_cld(m,c("a","b","c"),focal="a",adjust="holm",scope=scope))
    f <- attr(z,"agri_cld_families"); p <- attr(z,"agri_cld_pair_ledger")
    expect_equal(nrow(p),sum(f$n_pairs))
    expect_equal(sum(p$pair_status=="empty_cell"),2L)
    expect_true(all(is.na(p$p.value[p$pair_status!="computed"])))
    expect_true(all(is.na(p$p.value.exploratory[p$pair_status=="empty_cell"])))
    expect_true(any(p$pair_status=="exploratory_only"))
    expect_true(all(is.finite(p$p.value.exploratory[p$pair_status=="exploratory_only"])))
    if(scope=="global") {
      expect_true(all(is.na(z$.cld))); expect_length(attr(z,"agri_cld_membership"),0L)
    } else expect_true(all(is.na(z$.cld[z$b==1 & z$c==1])))
  }
})

test_that("membership matrix certifies all pair decisions in three-factor fits", {
  skip_if_not_installed("emmeans"); skip_if_not_installed("multcompView")
  d <- expand.grid(a=factor(1:3),b=factor(1:2),c=factor(1:2),rep=1:12)
  d$y <- 5L+2L*as.integer(d$a)+as.integer(d$b)*as.integer(d$c)+d$rep%%5L
  d$n <- 40L; d$s <- d$y+d$rep%%2L
  for (fam in c("poisson","binomial")) {
    m <- if(fam=="poisson") agri_model(d,formula=y~a*b*c,family=fam,engine="stats") else
      agri_model(d,formula=cbind(s,n-s)~a*b*c,family=fam,engine="stats")
    z <- agri_factorial_cld(m,c("a","b","c"),adjust="holm",scope="global")
    p <- attr(z,"agri_cld_pair_ledger"); L <- attr(z,"agri_cld_membership")
    expect_true(all(p$pair_status=="computed"))
    for(i in seq_len(nrow(p))) {
      M <- L[[as.character(p$family_id[i])]]$matrix
      expect_identical(any(M[p$level_1[i],] & M[p$level_2[i],]),p$p.value[i]>=.05)
    }
  }
})

test_that("individual contrast availability is distinct from mean estimability", {
  lv <- c("a","b","c")
  probe <- data.frame(level_1=c("a","a","b"),level_2=c("b","c","c"),p.value=c(.2,NA,NA))
  z <- agriGLMflow:::.cld_pair_ledger(lv,c(2L,2L,2L),c(FALSE,FALSE,TRUE),1L,"trt","blocked",NULL,probe)
  expect_identical(z$pair_status,c("exploratory_only","not_estimable_or_invalid","not_estimable_or_invalid"))
  expect_equal(z$p.value.exploratory,c(.2,NA,NA))
  expect_true(all(is.na(z$p.value)))
})
