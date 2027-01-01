# Fixed-design distribution diagnostics. Never simulate independent rows for
# an adapter that requires random experimental units or unsupported weights.
.distribution_diagnostic_data <- function(object) {
  scope <- .distribution_scope(object)
  y <- .response_vector(object)
  if (!is.numeric(y) || !is.null(dim(y)) || length(y) != nrow(object$data) || any(!is.finite(y)))
    .agri_abort("Distribution diagnostics require complete scalar observed responses in fitted row order.")
  # A GAMLSS fit stores the actual response. Check it before using the data.
  if (object$engine == "gamlss" && (!is.numeric(object$engine_fit$y) ||
      !identical(as.numeric(object$engine_fit$y), as.numeric(y))))
    .agri_abort("GAMLSS fitted response and stored experimental rows do not agree.")
  list(y = y, parameters = .distribution_parameters(object, scope))
}

.distribution_pit <- function(family, p, y, seed) {
  .validate_distribution_parameters(family, p)
  .require_pkg("gamlss.dist", "distributional quantile residuals")
  fn <- getExportedValue("gamlss.dist", paste0("p", sub("^gamlss_", "", family)))
  cdf <- function(x) as.numeric(do.call(fn, c(list(q = x), as.list(p))))
  discrete <- family %in% c("gamlss_NBI", "gamlss_NBII")
  mixed <- identical(family, "gamlss_BEINF")
  upper <- cdf(y); lower <- upper
  if (discrete) lower <- cdf(pmax(y - 1, 0))
  if (discrete) lower[y == 0] <- 0
  if (mixed) {
    lower[y == 0] <- 0
    lower[y == 1] <- ((1 + p$nu)/(1 + p$nu + p$tau))[y == 1]
    upper[y == 1] <- 1
  }
  if (length(lower) != length(y) || length(upper) != length(y) ||
      any(!is.finite(lower) | !is.finite(upper) | lower < 0 | upper > 1 | lower > upper))
    .agri_abort("Invalid CDF bounds for quantile residuals.")
  u <- if (discrete || mixed) .with_seed(seed, stats::runif(length(y), lower, upper)) else upper
  list(lower = lower, upper = upper, pit = u, residual = stats::qnorm(u))
}

.distribution_residual_summary <- function(object, seed) {
  ws <- character()
  ans <- tryCatch(withCallingHandlers({
    a <- .distribution_diagnostic_data(object)
    z <- .distribution_pit(object$family, a$parameters, a$y, seed)
    r <- z$residual
    good <- all(is.finite(r))
    worm <- if (good) {
      q <- stats::qnorm(stats::ppoints(length(r)))
      data.frame(expected = q, observed = sort(r), residual = sort(r) - q)
    } else NULL
    by <- do.call(rbind, lapply(names(a$parameters), function(p)
      data.frame(row = seq_along(r), parameter = p, fitted = a$parameters[[p]], residual = r)))
    list(status = if (good) "available" else "review", seed = seed,
         randomized_quantile_residuals = r, pit = z$pit, cdf_lower = z$lower,
         cdf_upper = z$upper, nonfinite_rows = which(!is.finite(r)),
         worm = worm, by_parameter = by,
         note = "Conditional quantile residuals; no clipping at infinite normal quantiles. Worm deviations and parameter-specific patterns are descriptive, not independent tests of parameters.")
  }, warning = function(w) { ws <<- c(ws, conditionMessage(w)); invokeRestart("muffleWarning") }),
  error = function(e) list(status = "failed", note = conditionMessage(e)))
  ans$warnings <- ws
  if (length(ws) && identical(ans$status, "available")) ans$status <- "review"
  ans
}

.distribution_external_dharma <- function(object, nsim, seed) {
  a <- .distribution_diagnostic_data(object)
  sm <- .distribution_simulations(object, nsim, seed)
  if (!identical(dim(sm), c(length(a$y), as.integer(nsim))) || any(!is.finite(sm)))
    .agri_abort("External simulations failed the dimension or finite-value contract.")
  integer <- object$family %in% c("gamlss_NBI", "gamlss_NBII")
  if (integer && any(sm < 0 | sm != floor(sm))) .agri_abort("Invalid simulated count support.")
  if (object$family %in% c("gamlss_BE", "gamlss_BEINF") && any(sm < 0 | sm > 1))
    .agri_abort("Invalid simulated proportion support.")
  # PIT randomizes ties, including BEINF point masses. Do not jitter a mixed
  # continuous response as if it were integer. Simulation mean is not mu.
  DHARMa::createDHARMa(simulatedResponse = sm, observedResponse = a$y,
    fittedPredictedResponse = rowMeans(sm), integerResponse = integer,
    method = "PIT", seed = seed)
}

.dharma_dependence <- function(object, sim, variables, kind, cluster, seed) {
  if (is.null(variables)) return(list(status = "not_requested"))
  fail <- function(note) list(status = "unavailable", variables = variables, note = note)
  if (is.null(sim)) return(fail("A scalar DHARMa simulation is required."))
  n <- nrow(object$data)
  if (!is.character(variables) || length(variables) != (if (kind == "temporal") 1L else 2L))
    return(fail("Supply one time column or two coordinate column names."))
  if (anyNA(variables) || any(!variables %in% names(object$data))) return(fail("Diagnostic columns not found."))
  # For native engines require positive evidence of fitted row identity.
  if (!object$engine %in% c("gamlss", "gamlss2")) {
    mf <- tryCatch(stats::model.frame(object$engine_fit), error = function(e) NULL)
    if (is.null(mf) || !identical(rownames(mf), rownames(object$data))) return(fail("Fitted row alignment could not be established."))
  }
  if (length(sim$scaledResiduals) != n || n < 4L || any(!is.finite(sim$scaledResiduals)))
    return(fail("Residuals must be finite and aligned with at least four rows."))
  if (!is.null(cluster) || .design_has_random(object$design) || .check_random_syntax(object$formula))
    return(fail("Pooled dependence tests are blocked for declared clusters or random units; use a justified within-series or grouped diagnostic."))
  xy <- object$data[variables]
  if (!all(vapply(xy, function(x) is.numeric(x) && all(is.finite(x)), logical(1))) || anyDuplicated(xy))
    return(fail("Time values or coordinate pairs must be finite, numeric and unique. No automatic aggregation."))
  if (kind == "temporal") {
    gaps <- diff(sort(xy[[1L]]))
    if (max(abs(gaps - gaps[1L])) > 1e-7 * max(1, abs(gaps[1L])))
      return(fail("Temporal test requires an equally spaced single series in this adapter."))
  }
  ws <- character()
  z <- tryCatch(.with_seed(seed, withCallingHandlers(
    if (kind == "temporal") DHARMa::testTemporalAutocorrelation(sim, time = xy[[1L]], plot = FALSE)
    else DHARMa::testSpatialAutocorrelation(sim, x = xy[[1L]], y = xy[[2L]], plot = FALSE),
    warning = function(w) { ws <<- c(ws, conditionMessage(w)); invokeRestart("muffleWarning") })), error = function(e) e)
  if (inherits(z, "error")) return(list(status = "failed", variables = variables, note = conditionMessage(z), warnings = ws))
  list(status = if (length(z$p.value) != 1L || !is.finite(z$p.value)) "unavailable" else if (length(ws)) "review" else "available",
       variables = variables, statistic = z$statistic, p.value = z$p.value, method = z$method,
       warnings = ws, note = "Exploratory dependence test; spatial coordinates must be planar in common distance units. No automatic model changes.")
}
