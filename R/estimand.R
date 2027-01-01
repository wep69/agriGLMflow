# Estimand, experimental-unit and zero-process contracts (Fase D).
#
# Every post-model number must travel with: what quantity it estimates
# (conditional / typical-unit / population-marginal / standardized /
# category probability), on which scale, averaged over what, for which
# experimental unit, and -- for zero-inflated/hurdle families -- whether
# the zero process is included. No estimand is changed silently: legacy
# labels keep their numeric meaning and gain an explicit name.

# ---- experimental unit -----------------------------------------------------

# Distinct combinations of `cols` present in `data` (NA rows excluded).
.n_distinct_combo <- function(data, cols) {
  cols <- intersect(cols, names(data))
  if (!length(cols) || !nrow(data)) return(NA_integer_)
  sub <- data[cols]
  sub <- sub[stats::complete.cases(sub), , drop = FALSE]
  if (!nrow(sub)) return(NA_integer_)
  nrow(unique(sub))
}

# Replication structure declared by the design. The experimental unit is
# the smallest unit independently assigned to a treatment combination:
# declared plot/subject identifiers when present, otherwise the
# block x treatment cell in blocked designs, otherwise the row (CRD plot).
.experimental_unit_info <- function(object) {
  design <- object$design
  data <- object$data
  if (is.null(design)) {
    return(list(
      design = "formula_only", unit = "row (no design declared)",
      unit_columns = character(), blocking = character(),
      treatment = character(), n_units = if (is.null(data)) NA_integer_ else nrow(data),
      n_blocks = NA_integer_, few_blocks = NA,
      note = "No agri_design was declared; the row is treated as the unit and pseudoreplication cannot be screened."
    ))
  }
  blocking <- design$blocking %||% character()
  units <- design$experimental_units %||% character()
  treatment <- design$treatment %||% character()
  n_blocks <- if (length(blocking)) .n_distinct_combo(data, blocking) else NA_integer_
  if (length(units)) {
    unit_cols <- unique(c(blocking, units))
    unit_label <- paste(unit_cols, collapse = " x ")
    n_units <- .n_distinct_combo(data, unit_cols)
  } else if (length(blocking) && length(treatment)) {
    unit_cols <- unique(c(blocking, treatment))
    unit_label <- paste0(paste(unit_cols, collapse = " x "), " cell")
    n_units <- .n_distinct_combo(data, unit_cols)
  } else {
    unit_cols <- character()
    unit_label <- "row (plot)"
    n_units <- if (is.null(data)) NA_integer_ else nrow(data)
  }
  few <- if (is.finite(n_blocks)) n_blocks < 5L else NA
  list(
    design = design$design, unit = unit_label, unit_columns = unit_cols,
    blocking = blocking, treatment = treatment,
    n_units = n_units, n_blocks = n_blocks, few_blocks = few,
    random_terms = design$random_terms %||% character(),
    note = if (isTRUE(few)) {
      "Fewer than five blocks/clusters: asymptotic mixed-model inference may be poorly calibrated; the flag is descriptive, not a calibration guarantee (see Fase E harness)."
    } else {
      "Inference is calibrated (if at all) at the declared experimental-unit level, not at the row level."
    }
  )
}

# ---- zero process ----------------------------------------------------------

.zero_process_info <- function(object) {
  info <- object$family_info
  zi <- isTRUE(info$zero_inflation[1L])
  hurdle <- isTRUE(info$hurdle[1L])
  if (!zi && !hurdle) {
    return(list(mechanism = "none", zero_inflation = FALSE, hurdle = FALSE,
                unconditional_mean = "response prediction is the unconditional mean (no extra zero process)",
                component_note = NA_character_))
  }
  mech <- if (hurdle) "hurdle" else "zero_inflated"
  list(
    mechanism = mech, zero_inflation = zi, hurdle = hurdle,
    question = if (hurdle) {
      "Hurdle: zeros arise only from not crossing the hurdle; positives follow a zero-truncated distribution. Choose this when zero means 'did not establish / not detected'."
    } else {
      "Zero-inflated: zeros arise from a structural-zero process plus the count distribution. Choose this when some units cannot produce the event (dead plant, not exposed)."
    },
    unconditional_mean = paste0(
      "Unconditional (global) mean = P(not structural zero / crossing hurdle) x conditional mean; ",
      "agri_predict(type = 'typical'/'population_marginal') and agri_effects() report this unconditional quantity."),
    component_note = paste0(
      "Reference-grid means/contrasts/letters for glmmTMB ", mech,
      " fits use the conditional component only and exclude the zero process; ",
      "they are not unconditional expected yield/attack. Use agri_effects() for unconditional average effects.")
  )
}

# ---- estimand contract -----------------------------------------------------

# target: one of conditional, typical_unit, population_marginal,
# reference_grid, standardized_observed, category_probability,
# distribution_parameter, backend_default.
.estimand_contract <- function(object, operation, target = "reference_grid",
                               scale = NULL, averaging = NULL,
                               comparison_family = NULL, language = "en") {
  unit <- .experimental_unit_info(object)
  zero <- .zero_process_info(object)
  has_random <- .check_random_syntax(object$formula) || .design_has_random(object$design)
  population <- switch(target,
    population_marginal = "new blocks/units from the fitted random-effects distribution (integrated)",
    typical_unit = "a typical block/unit with random effects equal to zero (not integrated)",
    conditional = "the fitted blocks/units, conditional on their random effects",
    standardized_observed = "the observed rows, with the focal variable set counterfactually (standardization)",
    category_probability = "the reference grid / observed rows, as category probabilities",
    "the backend reference grid (random effects not integrated unless the backend declares otherwise)")
  footnote_en <- sprintf(
    "Estimand: %s; scale: %s; averaging: %s; population: %s. Experimental unit: %s (n_units = %s%s).%s",
    target, scale %||% "as reported", averaging %||% "as reported", population,
    unit$unit, ifelse(is.na(unit$n_units), "unknown", unit$n_units),
    if (is.finite(unit$n_blocks)) sprintf(", blocks = %d", unit$n_blocks) else "",
    if (!is.na(zero$component_note)) paste0(" ", zero$component_note) else "")
  footnote_pt <- sprintf(
    "Estimando: %s; escala: %s; m\u00e9dia sobre: %s; popula\u00e7\u00e3o: %s. Unidade experimental: %s (n_unidades = %s%s).%s",
    target, scale %||% "como reportado", averaging %||% "como reportado", population,
    unit$unit, ifelse(is.na(unit$n_units), "desconhecido", unit$n_units),
    if (is.finite(unit$n_blocks)) sprintf(", blocos = %d", unit$n_blocks) else "",
    if (!is.na(zero$component_note)) paste0(" ", zero$component_note) else "")
  structure(list(
    schema_version = 1L, operation = operation, target = target,
    scale = scale, averaging = averaging, population = population,
    comparison_family = comparison_family,
    response = paste(object$response$name %||% character(), collapse = ", "),
    response_type = object$response$type %||% NA_character_,
    family = object$family, engine = object$engine,
    has_random_effects = has_random,
    experimental_unit = unit, zero_process = zero,
    footnote = if (identical(language, "pt")) footnote_pt else footnote_en,
    footnote_en = footnote_en, footnote_pt = footnote_pt,
    references = c("Madden & Ojiambo (2024) doi:10.3389/fhort.2024.1423462",
                   "Searle, Speed & Milliken (1980) doi:10.1080/00031305.1980.10483031")
  ), class = "agri_estimand")
}

# Infer the estimand target of an existing inference operation without
# changing its numbers.
.estimand_target_for <- function(object, operation, standardized = FALSE, dots = list()) {
  if (standardized) {
    if (object$engine == "GLMMadaptive" && !.glmmadaptive_extra_zero(object)) return("population_marginal")
    if (object$engine == "VGAM" && .vgam_category_family(object)) return("category_probability")
    return("standardized_observed")
  }
  if (object$engine == "gamlss" || object$engine == "gamlss2") return("distribution_parameter")
  if (object$engine == "ordinal") return("category_probability")
  "reference_grid"
}

# ---- Gauss-Hermite integration over a scalar random intercept -------------

# Golub-Welsch nodes/weights for E[f(Z)], Z ~ N(0, 1).
.gauss_hermite <- function(n = 61L) {
  if (n == 1L) return(list(x = 0, w = 1))
  i <- seq_len(n - 1L)
  beta <- sqrt(i / 2)
  J <- matrix(0, n, n)
  J[cbind(i, i + 1L)] <- beta
  J[cbind(i + 1L, i)] <- beta
  ev <- eigen(J, symmetric = TRUE)
  o <- order(ev$values)
  # Physicists' Hermite: integral exp(-x^2) f(x) dx ~ sum w_i f(x_i),
  # w_i = sqrt(pi) * v_{1i}^2. For Z ~ N(0,1): E[f(Z)] with
  # z = sqrt(2) x gives weights v_{1i}^2.
  list(x = sqrt(2) * ev$values[o], w = ev$vectors[1L, o]^2)
}

# Standard deviation of a single random intercept, or NULL when the
# random structure is not exactly one intercept (slopes, crossed or
# nested multiple intercepts, zero-inflation/dispersion random effects).
.random_intercept_sd <- function(object) {
  fit <- object$engine_fit
  if (object$engine == "glmmTMB") {
    vc <- try(glmmTMB::VarCorr(fit), silent = TRUE)
    if (inherits(vc, "try-error")) return(NULL)
    if (!is.null(vc$zi) || !is.null(vc$disp)) return(NULL)
    cond <- vc$cond
    if (is.null(cond) || length(cond) != 1L) return(NULL)
    mat <- cond[[1L]]
    if (!is.matrix(mat) || nrow(mat) != 1L || ncol(mat) != 1L) return(NULL)
    if (!identical(rownames(mat), "(Intercept)")) return(NULL)
    sd <- attr(mat, "stddev")
    if (is.null(sd) || length(sd) != 1L || !is.finite(sd) || sd < 0) return(NULL)
    return(list(sd = as.numeric(sd), group = names(cond)[1L]))
  }
  if (object$engine == "lme4") {
    vc <- try(lme4::VarCorr(fit), silent = TRUE)
    if (inherits(vc, "try-error") || length(vc) != 1L) return(NULL)
    mat <- vc[[1L]]
    if (!is.matrix(mat) || nrow(mat) != 1L || ncol(mat) != 1L) return(NULL)
    if (!identical(rownames(mat), "(Intercept)")) return(NULL)
    sd <- attr(mat, "stddev")
    if (is.null(sd) || length(sd) != 1L || !is.finite(sd) || sd < 0) return(NULL)
    return(list(sd = as.numeric(sd), group = names(vc)[1L]))
  }
  NULL
}

# Families whose conditional mean is linkinv(eta) (plus the declared
# zero/hurdle adjustment below). Anything else is refused, not faked.
.population_marginal_families <- c(
  "poisson", "nbinom1", "nbinom2", "binomial", "gaussian", "Gamma",
  "beta", "betabinomial", "zip", "zinb1", "zinb2", "hurdle_poisson",
  "truncated_poisson"
)

# Conditional mean as a function of the conditional linear predictor,
# including the zero process at its typical (RE = 0) probability.
.conditional_mean_from_eta <- function(object, eta, zprob = NULL) {
  fam <- if (object$engine == "glmmTMB") object$engine_fit$modelInfo$family else stats::family(object$engine_fit)
  linkinv <- fam$linkinv
  if (is.null(linkinv)) .agri_abort("Backend family does not expose a link inverse.")
  mu <- linkinv(eta)
  zero <- .zero_process_info(object)
  if (zero$mechanism == "none") return(mu)
  if (is.null(zprob)) .agri_abort("Zero-process probability is required for the unconditional mean.")
  if (identical(object$family, "hurdle_poisson")) {
    lambda <- exp(eta)
    cond <- lambda / (-expm1(-lambda))  # zero-truncated Poisson mean
    return((1 - zprob) * cond)
  }
  if (identical(object$family, "truncated_poisson")) {
    lambda <- exp(eta)
    return(lambda / (-expm1(-lambda)))
  }
  # Zero-inflated: unconditional mean = (1 - pi) * conditional mean.
  (1 - zprob) * mu
}

# Population-marginal prediction: integrate the conditional mean over
# N(0, sd^2) for a single random intercept (Gauss-Hermite, 61 nodes).
# Fixed-effects engines: population = typical. GLMMadaptive: backend.
.population_marginal_predict <- function(object, newdata = NULL, dots = list()) {
  if (length(dots)) {
    .agri_abort("Extra backend arguments are not supported for type = 'population_marginal'; the integrated estimand must stay explicit.")
  }
  if (object$engine == "GLMMadaptive") {
    return(.predict_backend(object, newdata, "marginal"))
  }
  if (object$engine == "brms") {
    .require_pkg("brms", "Bayesian prediction through brms")
    # New-unit population marginal: random effects drawn from their fitted
    # population distribution, averaged over posterior draws.
    ep <- brms::posterior_epred(object$engine_fit, newdata = newdata,
                                allow_new_levels = TRUE,
                                sample_new_levels = "gaussian")
    return(colMeans(ep))
  }
  if (!object$engine %in% c("glmmTMB", "lme4")) {
    if (.check_random_syntax(object$formula)) {
      .agri_abort(sprintf(
        "Population-marginal integration is not implemented for engine '%s' with random effects; use type = 'typical' (random effects zero) or a supported engine. No silent approximation was made.",
        object$engine))
    }
    # No random effects: population, typical and response coincide.
    return(.predict_backend(object, newdata, "response"))
  }
  if (!object$family %in% .population_marginal_families) {
    .agri_abort(sprintf(
      "Population-marginal integration is not implemented for family '%s' (conditional mean is not a declared function of the linear predictor here); use type = 'typical'. No silent approximation was made.",
      object$family))
  }
  ri <- .random_intercept_sd(object)
  if (is.null(ri)) {
    .agri_abort(paste0(
      "Population-marginal integration requires exactly one random intercept and no zero/dispersion random effects; ",
      "this fit has a richer random structure. Use type = 'typical' (random effects zero) or a separately validated integration. ",
      "No silent approximation was made."))
  }
  fit <- object$engine_fit
  eta <- as.numeric(stats::predict(fit, newdata = newdata, type = "link", re.form = NA))
  zprob <- NULL
  zero <- .zero_process_info(object)
  if (zero$mechanism != "none") {
    if (object$engine != "glmmTMB") .agri_abort("Zero-process population marginal is implemented for glmmTMB only.")
    zprob <- as.numeric(stats::predict(fit, newdata = newdata, type = "zprob", re.form = NA))
  }
  if (!length(eta) || any(!is.finite(eta))) .agri_abort("Typical-unit linear predictor is not finite for every row.")
  if (ri$sd == 0) return(.conditional_mean_from_eta(object, eta, zprob))
  gh <- .gauss_hermite(61L)
  # eta_i + sd * z_k for every row i and node k.
  M <- outer(eta, ri$sd * gh$x, "+")
  vals <- .conditional_mean_from_eta(object, M, if (is.null(zprob)) NULL else zprob)
  if (any(!is.finite(vals))) .agri_abort("Population-marginal integration produced non-finite values.")
  as.numeric(vals %*% gh$w)
}

# ---- TOST equivalence ------------------------------------------------------

# Two one-sided tests on a contrast table. Bounds are on the displayed
# estimate scale; ratio/odds-ratio displays are tested on the log scale
# (SE by the delta identity SE_log = SE_ratio / ratio, as emmeans
# back-transforms). The (1 - 2 alpha) interval is the TOST interval.
.add_tost <- function(tab, margin = NULL, bounds = NULL, alpha = 0.05,
                      adjust = "none") {
  if (!is.null(margin) && !is.null(bounds))
    .agri_abort("Supply only one of 'equivalence_margin' and 'equivalence_bounds'.")
  if (is.null(margin) && is.null(bounds)) return(tab)
  if (!is.numeric(alpha) || length(alpha) != 1L || !is.finite(alpha) || alpha <= 0 || alpha >= 0.5)
    .agri_abort("Equivalence alpha must be strictly between zero and 0.5.")
  ratio_col <- intersect(c("ratio", "odds.ratio"), names(tab))
  is_ratio <- length(ratio_col) == 1L && !"estimate" %in% names(tab)
  est_col <- if (is_ratio) ratio_col else "estimate"
  if (!est_col %in% names(tab) || !"SE" %in% names(tab))
    .agri_abort("TOST equivalence requires contrast estimates with standard errors; this table has none (point estimates only).")
  est <- as.numeric(tab[[est_col]])
  se <- as.numeric(tab$SE)
  df <- if ("df" %in% names(tab)) as.numeric(tab$df) else rep(Inf, nrow(tab))
  df[!is.finite(df)] <- Inf
  if (any(!is.finite(est)) || any(!is.finite(se)) || any(se <= 0))
    .agri_abort("TOST equivalence requires finite estimates and positive standard errors for every contrast.")
  if (!is.null(margin)) {
    if (!is.numeric(margin) || length(margin) != 1L || !is.finite(margin) || margin <= 0)
      .agri_abort("'equivalence_margin' must be one positive number on the displayed difference scale.")
    if (is_ratio)
      .agri_abort("For ratio/odds-ratio contrasts supply 'equivalence_bounds' on the ratio scale, e.g. c(1/1.10, 1.10) for +/-10%; a symmetric difference margin is ambiguous on a ratio scale.")
    bounds <- c(-margin, margin)
  }
  if (!is.numeric(bounds) || length(bounds) != 2L || any(!is.finite(bounds)) || bounds[1L] >= bounds[2L])
    .agri_abort("'equivalence_bounds' must be two finite numbers with lower < upper, on the displayed estimate scale.")
  if (is_ratio && any(bounds <= 0))
    .agri_abort("Ratio equivalence bounds must be positive.")
  # Test scale.
  if (is_ratio) {
    if (any(est <= 0)) .agri_abort("Ratio estimates must be positive for TOST.")
    theta <- log(est); se_t <- se / est; lo <- log(bounds[1L]); hi <- log(bounds[2L])
  } else {
    theta <- est; se_t <- se; lo <- bounds[1L]; hi <- bounds[2L]
  }
  cdf <- function(q) ifelse(is.finite(df), stats::pt(q, df), stats::pnorm(q))
  crit <- ifelse(is.finite(df), stats::qt(1 - alpha, df), stats::qnorm(1 - alpha))
  # H01: theta <= lo (reject for large theta); H02: theta >= hi.
  p_lower <- 1 - cdf((theta - lo) / se_t)
  p_upper <- cdf((theta - hi) / se_t)
  p_tost <- pmax(p_lower, p_upper)
  ci_lo_t <- theta - crit * se_t
  ci_hi_t <- theta + crit * se_t
  back <- function(z) if (is_ratio) exp(z) else z
  tab$equiv_lower <- bounds[1L]
  tab$equiv_upper <- bounds[2L]
  tab$equiv_ci_lower <- back(ci_lo_t)
  tab$equiv_ci_upper <- back(ci_hi_t)
  tab$equiv_ci_level <- 1 - 2 * alpha
  tab$p_tost <- p_tost
  adj_key <- tolower(as.character(adjust)[1L])
  tab$p_tost_adj <- if (adj_key %in% c("holm", "hochberg", "hommel", "bonferroni", "bh", "by", "fdr")) {
    stats::p.adjust(p_tost, method = if (adj_key == "fdr") "BH" else if (adj_key %in% c("bh", "by")) toupper(adj_key) else adj_key)
  } else if (adj_key %in% c("none", "identity")) {
    p_tost
  } else {
    # Tukey/Dunnett adjust equality tests, not TOST; do not fake it.
    rep(NA_real_, length(p_tost))
  }
  tab$equivalent <- p_tost < alpha
  tab$equivalence_alpha <- alpha
  attr(tab, "tost") <- list(
    bounds = bounds, alpha = alpha, scale = if (is_ratio) "ratio (tested on log scale)" else "difference",
    adjust = adjust,
    note = paste0(
      "TOST: equivalence is declared only when both one-sided tests reject at alpha, ",
      "equivalently when the ", format(1 - 2 * alpha), " interval lies inside the bounds. ",
      "A non-significant difference test or shared letters never prove equivalence.",
      if (anyNA(tab$p_tost_adj)) " Tukey/Dunnett do not adjust TOST P values; p_tost is unadjusted per contrast." else "")
  )
  tab
}

# ---- Piepho letter legend --------------------------------------------------

.piepho_legend <- function(alpha = 0.05, adjust = "tukey", language = "en") {
  if (identical(language, "pt")) {
    sprintf(paste0(
      "Legenda (Piepho, 2018): m\u00e9dias que n\u00e3o compartilham letra diferem significativamente ",
      "(testes pareados ajustados por %s, alfa = %s); m\u00e9dias que compartilham letra n\u00e3o foram ",
      "detectadas como diferentes -- isso n\u00e3o prova equival\u00eancia. Equival\u00eancia exige TOST com margem agron\u00f4mica declarada."),
      adjust, format(alpha))
  } else {
    sprintf(paste0(
      "Legend (Piepho, 2018): means that do not share a letter differ significantly ",
      "(pairwise tests adjusted by %s, alpha = %s); means sharing a letter were not detected ",
      "as different -- this does not prove equivalence. Equivalence requires TOST with a declared agronomic margin."),
      adjust, format(alpha))
  }
}
