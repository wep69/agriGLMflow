library(agriGLMflow)
# Define hypotheses before fitting or inspecting results.
h <- list(insects = list(response = "insetos", source = "anova",
  keys = c(source = "adubo", component = "conditional")),
  germination = list(response = "germinadas", source = "anova",
  keys = c(source = "adubo", component = "conditional")))
# Run the example from 10A, which creates the fitted batch w.
source(system.file("examples", "multiresponse_10a.R", package = "agriGLMflow"))
a <- agri_adjust_responses(w, h, adjust = "BY", family_id = "adubo_primary")
a$table
agri_audit(a)
