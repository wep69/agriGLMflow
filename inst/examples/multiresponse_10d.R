# Complete the earlier example with the explicit plan before fitting.
# Source this script only after installing the candidate and dependencies.
library(agriGLMflow)
d <- data.frame(trt=factor(rep(c("A","B"),each=8)),
  y=c(2,3,5,4,3,6,7,5,5,8,7,4,6,9,6,8),
  z=c(3,5,4,6,5,4,3,6,7,8,6,7,8,9,5,7),n=12L)
h <- list(H1=list(response="y",source="anova",keys=c(source="trt",component="conditional")),
  H2=list(response="z",source="anova",keys=c(source="trt",component="conditional")))
w <- agri_multiresponse(d,c("y","z"),treatment="trt",
  response_args=list(y=list(family="poisson"),z=list(family="binomial",denominator="n")),
  workflow_args=list(posthoc=FALSE,anova_args=list(type="I",test="LR")),
  adjustment_args=list(hypotheses=h,adjust="BY"))
w$adjustment$table
agri_publication_tables(w,language="pt")$tables$across_response_tests
# agri_report(w,file="batch.md")
# source(system.file("simulation","multiresponse_validation_10d.R",package="agriGLMflow"))
# run_multiresponse_validation_10d("evidence_10d_smoke",mode="smoke")
