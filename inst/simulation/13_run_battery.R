# Orchestrator for the frozen A-L simulation scenarios.

agri_run_battery <- function(experiments = NULL, reps = NULL,
                             scenario_file = system.file("simulation", "scenario_grid.csv", package = "agriGLMflow"),
                             seed_file = system.file("simulation", "seeds.csv", package = "agriGLMflow"),
                             output_dir = NULL) {
  simdir <- dirname(scenario_file)
  source(file.path(simdir, "helpers.R"), local = environment())
  scripts <- sprintf("%02d_%s.R", 1:12, c(
    "count_family", "proportion_family", "positive_family",
    "gamlss_location_scale", "design_misspecification", "regression_recovery",
    "multiple_comparisons", "diagnostic_sensitivity", "ordinal_vgam",
    "multinomial_vgam", "compositional_vgam", "backend_parameterization"
  ))
  for (s in scripts) source(file.path(simdir, s), local = environment())

  scenarios <- utils::read.csv(scenario_file, stringsAsFactors = FALSE)
  seeds <- utils::read.csv(seed_file, stringsAsFactors = FALSE)
  if (!all(c("scenario_id", "experiment") %in% names(scenarios)) ||
      !all(c("simulation_id", "seed") %in% names(seeds)) ||
      anyNA(scenarios$scenario_id) || any(!nzchar(scenarios$scenario_id)) ||
      anyDuplicated(scenarios$scenario_id) || nrow(seeds) < nrow(scenarios) ||
      anyNA(seeds$simulation_id) || !identical(as.numeric(seeds$simulation_id), as.numeric(seq_len(nrow(seeds)))) ||
      !is.numeric(seeds$seed) || any(!is.finite(seeds$seed)) || anyDuplicated(seeds$seed) ||
      any(seeds$seed != floor(seeds$seed) | seeds$seed < 1 | seeds$seed > .Machine$integer.max))
    stop("Invalid frozen scenario or seed registry.")
  scenarios$frozen_seed <- seeds$seed[seq_len(nrow(scenarios))]
  if (!is.null(experiments)) scenarios <- scenarios[scenarios$experiment %in% experiments, , drop = FALSE]
  if (!nrow(scenarios)) stop("No scenarios selected.")

  runners <- list(
    A_count = run_count_scenario,
    B_prop = run_proportion_scenario,
    C_positive = run_positive_scenario,
    D_gamlss = run_location_scale_scenario,
    E_design = run_design_scenario,
    F_regression = run_regression_scenario,
    G_multiplicity = run_multiplicity_scenario,
    H_diagnostics = run_diagnostic_scenario,
    I_ordinal = run_ordinal_scenario,
    J_multinomial = run_multinomial_scenario,
    K_composition = run_composition_scenario,
    L_backends = run_backend_scenario
  )

  if (is.null(output_dir)) output_dir <- file.path(tempdir(), "agriGLMflow-simulation")
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  manifest <- vector("list", nrow(scenarios))

  for (i in seq_len(nrow(scenarios))) {
    sc <- scenarios[i, , drop = FALSE]
    runner <- runners[[sc$experiment]]
    seed <- sc$frozen_seed
    outfile <- NA_character_
    note <- ""
    status <- "completed_runner"
    if (is.null(runner)) {
      status <- "missing_runner"
      note <- "No runner registered for experiment."
    } else {
      args <- list(scenario = sc, seed = seed)
      if (!is.null(reps)) args$reps <- as.integer(reps)
      result <- tryCatch(do.call(runner, args), error = function(e) e)
      if (inherits(result, "error")) {
        status <- "failed"
        note <- conditionMessage(result)
      } else {
        outfile <- file.path(output_dir, paste0(sc$scenario_id, ".rds"))
        saveRDS(result, outfile)
        if (identical(sc$experiment, "L_backends") && identical(result$status, "missing_dependency")) {
          status <- "missing_dependency"
          note <- paste(result$missing, collapse = ", ")
        }
      }
    }
    manifest[[i]] <- data.frame(
      scenario_id = sc$scenario_id,
      experiment = sc$experiment,
      seed = seed,
      file = outfile,
      status = status,
      note = note,
      stringsAsFactors = FALSE
    )
  }

  manifest <- do.call(rbind, manifest)
  utils::write.csv(manifest, file.path(output_dir, "manifest.csv"), row.names = FALSE)
  invisible(manifest)
}
