# Experiment L: paired fits on the same independent experimental units.
# Compare common natural-scale estimands, not coefficient names or AIC.
backend_harmonization_targets <- data.frame(
  comparison = c("NB_VGAM_vs_glmmTMB", "betabinomial_VGAM_vs_glmmTMB", "ZINB_VGAM_vs_glmmTMB"),
  common_estimand = c("parent mean, size, variance", "probability, rho, count variance", "parent mean, size, structural zero, overall mean and variance, observed zero"),
  stringsAsFactors = FALSE)

backend_nb_moments <- function(mu, size, zero = 0) {
  stopifnot(all(is.finite(mu)), all(mu > 0), all(is.finite(size)), all(size > 0),
            all(is.finite(zero)), all(zero >= 0 & zero < 1))
  data.frame(parent_mean = mu, size = size, structural_zero = zero,
    mean = (1-zero)*mu,
    variance = (1-zero)*(mu + mu^2/size) + zero*(1-zero)*mu^2,
    observed_zero = zero + (1-zero)*stats::dnbinom(0, mu = mu, size = size))
}

backend_bb_moments <- function(p, rho, trials) {
  stopifnot(all(is.finite(p)), all(p > 0 & p < 1), all(is.finite(rho)),
            all(rho > 0 & rho < 1), all(trials > 0 & trials == floor(trials)))
  data.frame(probability = p, rho = rho, mean_count = trials*p,
             variance_count = trials*p*(1-p)*(1+(trials-1)*rho))
}

backend_compare <- function(a, b, atol = 1e-5, rtol = 1e-3) {
  stopifnot(identical(names(a), names(b)), identical(dim(a), dim(b)), nrow(a) > 0,
            all(is.finite(as.matrix(a))), all(is.finite(as.matrix(b))),
            is.finite(atol), atol > 0, is.finite(rtol), rtol > 0)
  delta <- abs(as.matrix(a)-as.matrix(b))
  limit <- atol + rtol*pmax(abs(as.matrix(a)), abs(as.matrix(b)))
  data.frame(estimand = names(a), max_abs_error = apply(delta, 2, max),
    max_scaled_error = apply(delta/limit, 2, max), within_tolerance = apply(delta <= limit, 2, all),
    row.names = NULL)
}

backend_l_one <- function(scenario) {
  kind <- scenario$dgp[[1L]]
  n <- scenario$n[[1L]]
  theta <- scenario$dispersion[[1L]]
  effect <- scenario$effect[[1L]]
  stopifnot(kind %in% backend_harmonization_targets$comparison, n >= 4,
            is.finite(theta), theta > 0, is.finite(effect))
  d <- data.frame(treatment = factor(rep(c("A", "B"), length.out = n)), trials = rep(20L, n))
  if (kind == "betabinomial_VGAM_vs_glmmTMB") {
    p <- stats::plogis(-0.4 + effect*(d$treatment == "B"))
    d$y <- stats::rbinom(n, d$trials, stats::rbeta(n, p*theta, (1-p)*theta))
    f <- cbind(y, trials-y) ~ treatment
    af <- "betabinomial"; bf <- "vgam_betabinomial"
    va <- list(lmu = "logitlink", lrho = "logitlink", zero = "rho")
  } else {
    mu <- exp(1.5 + effect*(d$treatment == "B"))
    d$y <- stats::rnbinom(n, mu = mu, size = theta)
    f <- y ~ treatment
    af <- "nbinom2"; bf <- "vgam_negbinomial"
    va <- list(lmu = "loglink", lsize = "loglink", zero = "size")
    if (kind == "ZINB_VGAM_vs_glmmTMB") {
      z <- scenario$zero_probability[[1L]]
      stopifnot(is.finite(z), z > 0, z < 1)
      d$y[stats::runif(n) < z] <- 0L
      af <- "zinb2"; bf <- "vgam_zinegbinomial"
      va <- list(lmunb = "loglink", lsize = "loglink", lonempstr0 = "logitlink",
                 zero = c("size", "onempstr0"))
    }
  }
  grid <- d[c(1L,2L), , drop = FALSE]
  # Both wrappers get the same complete rows and design; no automatic fallback.
  des <- agriGLMflow::agri_design(d, design = "crd", treatment = "treatment")
  a <- agriGLMflow::agri_model(d, design = des, formula = f, family = af, engine = "glmmTMB")
  b <- agriGLMflow::agri_model(d, design = des, formula = f, family = bf, engine = "VGAM", family_args = va)
  audits <- list(glmmTMB = a$audit, VGAM = b$audit)
  if (!isTRUE(a$convergence$admissible) || !isTRUE(b$convergence$admissible))
    return(list(status = "inadmissible", note = paste(c(a$convergence$messages, b$convergence$messages), collapse = " | "), audits = audits))
  # The link order is specified by the selected VGAM family constructor.
  # Check it against the backend response mean to detect incompatible mappings.
  lp <- as.matrix(stats::predict(b$engine_fit, newdata = grid, type = "link"))
  if (nrow(lp) != nrow(grid) || ncol(lp) != (if (af == "zinb2") 3L else 2L))
    stop("Unexpected VGAM predictor dimensions.")
  ap <- function(type) as.numeric(stats::predict(a$engine_fit, newdata = grid, type = type))
  br <- as.numeric(stats::predict(b$engine_fit, newdata = grid, type = "response"))
  if (af == "betabinomial") {
    x <- backend_bb_moments(ap("conditional"), 1/(1+ap("disp")), grid$trials)
    y <- backend_bb_moments(stats::plogis(lp[,1L]), stats::plogis(lp[,2L]), grid$trials)
    ar <- x$probability; yr <- y$probability
  } else {
    x <- backend_nb_moments(ap("conditional"), ap("disp"), if (af == "zinb2") ap("zprob") else 0)
    y <- backend_nb_moments(exp(lp[,1L]), exp(lp[,2L]), if (af == "zinb2") stats::plogis(-lp[,3L]) else 0)
    ar <- x$mean; yr <- y$mean
  }
  if (length(br) != nrow(grid) || !isTRUE(all.equal(br, yr, tolerance = 1e-7, check.attributes = FALSE)) ||
      !isTRUE(all.equal(ap("response"), ar, tolerance = 1e-7, check.attributes = FALSE)))
    stop("Backend prediction disagrees with natural-scale mapping.")
  comparison <- backend_compare(x, y)
  list(status = if (all(comparison$within_tolerance)) "within_tolerance" else "disagreement",
       note = "", comparison = comparison, glmmTMB = x, VGAM = y,
       treatment = as.character(grid$treatment), audits = audits)
}

run_backend_scenario <- function(scenario, seed, reps = 100L) {
  stopifnot(nrow(scenario) == 1L, length(reps) == 1L, is.finite(reps), reps >= 1, reps == floor(reps))
  packages <- c("agriGLMflow", "glmmTMB", "VGAM")
  available <- vapply(packages, requireNamespace, logical(1), quietly = TRUE)
  if (!all(available)) return(list(status = "missing_dependency", missing = packages[!available],
                                  requested = reps, attempted = 0L))
  old_kind <- RNGkind()
  had_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  if (had_seed) old_seed <- get(".Random.seed", envir = .GlobalEnv)
  on.exit({do.call(RNGkind, as.list(old_kind)); if (had_seed) assign(".Random.seed", old_seed, envir = .GlobalEnv) else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) rm(".Random.seed", envir = .GlobalEnv)}, add = TRUE)
  RNGkind("Mersenne-Twister", "Inversion", "Rejection")
  set.seed(seed)
  seeds <- sample.int(.Machine$integer.max, reps, replace = FALSE)
  results <- lapply(seq_len(reps), function(i) {
    set.seed(seeds[i]); warnings <- character()
    ans <- tryCatch(withCallingHandlers(backend_l_one(scenario), warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w)); invokeRestart("muffleWarning")
    }), error = function(e) list(status = "failed", note = conditionMessage(e), audit = e$audit))
    ans$seed <- seeds[i]; ans$warnings <- warnings; ans
  })
  states <- vapply(results, `[[`, character(1), "status")
  levels <- c("within_tolerance", "disagreement", "inadmissible", "failed")
  counts <- as.integer(table(factor(states, levels = levels)))
  rates <- counts/reps
  summary <- data.frame(status = levels, n = counts, rate = rates,
                        mcse = sqrt(rates*(1-rates)/reps))
  list(status = "completed_runner", requested = reps, attempted = reps, summary = summary,
       versions = vapply(packages, function(p) as.character(utils::packageVersion(p)), character(1)),
       R_version = R.version.string, scenario = scenario, seed = seed, tolerance = c(atol=1e-5, rtol=1e-3),
       replicates = results)
}
