# Execute on the local PC after installing the suggested packages.
library(agriGLMflow)
if (all(vapply(c("ggplot2", "emmeans", "multcompView"), requireNamespace, logical(1), quietly = TRUE))) {
  set.seed(70701)
  d <- expand.grid(adubo = factor(1:3), agua = factor(1:2), cultivar = factor(1:2), bloco = factor(1:12))
  eta <- .15 * as.integer(d$adubo) + .2 * as.integer(d$agua) * as.integer(d$cultivar)
  d$contagem <- rpois(nrow(d), exp(2 + eta))
  d$total <- 40L + as.integer(d$bloco)
  d$sucesso <- rbinom(nrow(d), d$total, plogis(-2 + eta))
  count <- agri_model(d, formula = contagem ~ bloco + adubo * agua * cultivar, family = "poisson", engine = "stats")
  prop <- agri_model(d, formula = cbind(sucesso, total-sucesso) ~ bloco + adubo * agua * cultivar, family = "binomial", engine = "stats")
  for (m in list(count, prop)) {
    for (style in c("points", "bars", "boxplot", "violin")) {
      p <- agri_plot_factorial(m, c("adubo", "agua", "cultivar"), style = style,
        adjust = "holm", scope = "global", language = "pt", seed = 70701L)
      print(p)
    }
  }
  # Export explicitly, without replacing existing files.
  p <- agri_plot_factorial(prop, c("adubo", "agua", "cultivar"), language = "pt")
  out <- tempdir()
  if (capabilities("cairo")) agri_save_plot(p, file.path(out, "proporcao-07a.pdf"))
  if (requireNamespace("svglite", quietly = TRUE)) agri_save_plot(p, file.path(out, "proporcao-07a.svg"))
  if (capabilities("png")) agri_save_plot(p, file.path(out, "proporcao-07a.png"))
  if (capabilities("tiff")) agri_save_plot(p, file.path(out, "proporcao-07a.tiff"))
}
