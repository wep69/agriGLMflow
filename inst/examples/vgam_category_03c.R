library(agriGLMflow)
if (requireNamespace("VGAM", quietly=TRUE)) {
  d <- data.frame(trt=factor(rep(c("A","B"),each=90)),
    y=factor(c(rep(c("x","y","z"),c(40,30,20)),rep(c("x","y","z"),c(20,35,35)))))
  m <- agri_multinomial(d,y~trt)
  print(agri_means(m,"trt"))
  c <- agri_contrasts(m,"trt",adjust="holm",bootstrap=999L)
  print(c); print(c$inference$category_bootstrap)
  print(agri_diagnose(m,simulate=TRUE,nsim=1000L)$VGAM$DHARMa$tests)
}
