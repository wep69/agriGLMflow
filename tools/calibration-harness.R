# Coverage-calibration harness (Phase E).
# Run from the package root with the package installed:
#   Rscript tools/calibration-harness.R [nsim] [R]
# Writes tools/calibration-results.csv with coverage by number of blocks
# for percentile / transformed / t bootstrap intervals. Declared RCBD
# scenarios only; coverage is scenario evidence, not a universal
# calibration guarantee. The few_blocks flag (< 5 blocks) is evaluated
# against these numbers.
args <- commandArgs(trailingOnly = TRUE)
nsim <- if (length(args) >= 1L) as.integer(args[1L]) else 500L
R <- if (length(args) >= 2L) as.integer(args[2L]) else 999L
suppressPackageStartupMessages(library(agriGLMflow))
harness <- getFromNamespace(".calibration_harness", "agriGLMflow")
out <- do.call(rbind, lapply(c("poisson", "gaussian"), function(fam) {
  harness(blocks = c(4L, 8L, 20L), nsim = nsim, R = R, family = fam)
}))
print(out, row.names = FALSE)
cat(attr(out, "note"), "\n")
utils::write.csv(out, file.path("tools", "calibration-results.csv"),
                 row.names = FALSE)
