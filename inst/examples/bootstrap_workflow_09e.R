# Run after installing the development candidate. No file or figure generation by default.
library(agriGLMflow)
set.seed(905)
for (family in c("poisson", "binomial")) {
  d <- expand.grid(adubo=factor(1:2), agua=factor(1:2), cultivar=factor(1:2), bloco=factor(1:12))
  d$n <- 40L
  eta <- .5*(d$adubo == "2") + .3*(d$agua == "2")*(d$cultivar == "2")
  d$y <- if (family == "poisson") rpois(nrow(d),exp(2+eta)) else rbinom(nrow(d),d$n,plogis(-.8+eta))
  w <- agri_workflow(d, "y", denominator=if(family=="binomial") "n" else NULL,
    treatment=c("adubo","agua","cultivar"), design="factorial", family=family,
    design_args=list(block="bloco",block_effect="fixed"), model_args=list(engine="stats"), posthoc=FALSE,
    bootstrap_args=list(means=list(operation="means",args=list(specs="adubo",bootstrap=1000L,bootstrap_seed=905L)),
      cld=list(operation="cld",args=list(factors=c("adubo","agua","cultivar"),adjust="holm",scope="global",R=1000L,seed=906L))),
    publication_args=list(language="pt"))
  print(w$bootstrap$ledger)
  print(w$bootstrap$jobs$means$table)
  print(w$bootstrap$jobs$cld$table)
  # Optional local graphics: agri_plot_cld_stability(w$bootstrap$jobs$cld$result)
}
