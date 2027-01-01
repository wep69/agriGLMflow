# Gaussian teaching example with explicit type and coding. Run locally.
library(agriGLMflow)
d <- expand.grid(a = factor(letters[1:3]), b = factor(1:2), rep = 1:5)
d$y <- 10 + as.integer(d$a) + 2 * as.integer(d$b) +
  as.integer(d$a) * as.integer(d$b)/3 + sin(seq_len(nrow(d)))
cc <- list(a = "contr.sum", b = "contr.sum")
for (dat in list(d, d[-c(1, 2, 7, 15), ])) {
  m <- agri_model(dat, formula = y ~ a*b, family = "gaussian", engine = "stats", engine_args = list(contrasts = cc))
  print(stats::anova(stats::lm(y ~ a*b, data = dat, contrasts = cc)))
  for (type in c("I", "II", "III")) {
    tab <- agri_anova(m, type = type, test = "F", language = "pt")
    print(tab)
    print(attr(tab, "agri_anodev")$notes)
  }
}
