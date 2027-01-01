# Run locally after installing the development candidate.
library(agriGLMflow)
set.seed(904)
for (family in c("poisson", "binomial")) {
  d <- expand.grid(adubo=factor(1:2), agua=factor(1:2), cultivar=factor(1:2), bloco=factor(1:12))
  d$n <- 40L
  eta <- .5*(d$adubo == "2") + .3*(d$agua == "2")*(d$cultivar == "2")
  d$y <- if (family == "poisson") rpois(nrow(d), exp(2+eta)) else rbinom(nrow(d), d$n, plogis(-.8+eta))
  des <- agri_design(d, "factorial", treatment=c("adubo","agua","cultivar"), block="bloco", block_effect="fixed")
  m <- agri_model(d, response="y", denominator=if(family=="binomial") "n" else NULL, design=des, family=family, engine="stats")
  means <- agri_means(m, "adubo", adjust="none", bootstrap=2000L, bootstrap_seed=904L)
  contrasts <- agri_contrasts(m, "adubo", adjust="none", bootstrap=2000L, bootstrap_seed=904L)
  stability <- agri_bootstrap_cld(m, c("adubo","agua","cultivar"), adjust="holm", scope="global", R=2000L, seed=905L)
  print(means$table); print(contrasts$table); print(stability$table)
  print(stability$shared_matrices)
  print(agri_publication_tables(stability, language="pt")$ledger)
}
