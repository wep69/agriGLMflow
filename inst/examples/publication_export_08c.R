# Execute locally after installing agriGLMflow and, for Excel, openxlsx.
library(agriGLMflow)
x <- data.frame(treatment = c("A", "B"), estimate = c(2.34567891, 3.12345678),
  p.value = c(0.000001, 0.12), .group = c("\u03b1", "\u03b2"))
# Illustrative recorded values, not results of a fitted experiment.
tables <- agri_publication_tables(x, language = "pt")
out <- tempfile("agri-tables-"); dir.create(out)
if (requireNamespace("openxlsx", quietly = TRUE)) {
  print(agri_export_tables(tables, file.path(out, "tables.xlsx"), format = "xlsx"))
}
print(agri_export_tables(tables, file.path(out, "tables.tex"), format = "tex"))
# Compile tables.tex with LuaLaTeX or XeLaTeX; inspect glyphs and table widths.
# A workflow object from the count or grouped-binomial examples can replace x.
