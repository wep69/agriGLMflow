.fit_stats <- function(formula, data, family, link = NULL, engine_args = list()) {
  fam <- .make_stats_family(family, link)
  do.call(stats::glm, c(list(formula = formula, data = data, family = fam), engine_args))
}

.fit_brglm2 <- function(formula, data, family, link = NULL, engine_args = list()) {
  .require_pkg("brglm2", "bias-reduced generalized linear modelling")
  fam <- .make_stats_family(family, link)
  do.call(stats::glm, c(list(formula = formula, data = data, family = fam,
                             method = brglm2::brglmFit), engine_args))
}

.fit_glmmtmb <- function(formula, data, family, link = NULL, ziformula = NULL,
                         dispformula = NULL, family_args = list(), engine_args = list()) {
  .require_pkg("glmmTMB", "advanced generalized linear mixed modelling")
  fam <- .make_glmmtmb_family(family, link)
  zif <- ziformula %||% .family_default_zi(family)
  dispf <- dispformula %||% stats::as.formula("~1")
  if (!is.null(engine_args$separation_prior)) {
    sp <- engine_args$separation_prior; engine_args$separation_prior <- NULL
    engine_args$priors <- .glmmtmb_separation_priors(if (is.numeric(sp)) sp else 2.5)
  }
  args <- c(list(formula = formula, data = data, family = fam,
                 ziformula = zif, dispformula = dispf), engine_args)
  do.call(glmmTMB::glmmTMB, args)
}

.fit_lme4 <- function(formula, data, family, link = NULL, engine_args = list()) {
  .require_pkg("lme4", "reference generalized linear mixed modelling")
  if (!.check_random_syntax(formula)) .agri_abort("lme4 is reserved for models containing random effects in agriGLMflow.")
  if (family == "gaussian") {
    return(do.call(lme4::lmer, c(list(formula = formula, data = data), engine_args)))
  }
  if (family == "nbinom2") {
    return(do.call(lme4::glmer.nb, c(list(formula = formula, data = data), engine_args)))
  }
  allowed <- c("poisson", "binomial", "Gamma", "inverse.gaussian")
  if (!family %in% allowed) {
    .agri_abort(sprintf("Family '%s' is not supported by the agriGLMflow lme4 adapter without changing its statistical definition.", family))
  }
  fam <- .make_stats_family(family, link)
  do.call(lme4::glmer, c(list(formula = formula, data = data, family = fam), engine_args))
}

.fit_GLMMadaptive <- function(formula, data, family, link = NULL, ziformula = NULL,
                                  engine_args = list()) {
  .require_pkg("GLMMadaptive", "adaptive-quadrature generalized linear mixed modelling")
  parts <- .split_single_random_formula(formula)
  fam <- .make_glmmadaptive_family(family, link)
  args <- list(fixed = parts$fixed, random = parts$random, data = data, family = fam)
  if (family %in% c("zip", "zinb2", "hurdle_poisson", "hurdle_nbinom2")) {
    # GLMMadaptive calls the extra-zero/hurdle linear predictor 'zi_fixed'.
    # Keep the default intercept-only mechanism unless the user declared an
    # explicit ziformula, and never drop this component silently.
    args$zi_fixed <- ziformula %||% stats::as.formula("~1")
  }
  do.call(GLMMadaptive::mixed_model, c(args, engine_args))
}

.fit_gamlss <- function(formula, data, family, family_args = list(), engine_args = list()) {
  .require_pkg("gamlss", "GAMLSS distributional regression")
  fam <- .make_gamlss_family(family, family_args)
  parameters <- .check_gamlss_parameters(fam, engine_args)
  args <- c(list(formula = formula, family = fam, data = data), engine_args)
  # gamlss prints its deviance trace with cat(), not through a message
  # condition, so message = FALSE cannot intercept it. Capturing stdout gives
  # the user the control the argument promises.
  utils::capture.output(fit <- do.call(gamlss::gamlss, args))
  # do.call embeds the data.frame in fit$call$data; gamlss::gen.likelihood
  # (behind vcov) then get()s that literal and fails. The fit already carries
  # y/X/fitted values, and gen.likelihood skips the data lookup when the call
  # has no data argument, so drop it (declared data stays in agri_model$data).
  fit$call$data <- NULL
  attr(fit, "agri_distribution_parameters") <- parameters
  fit
}

.censored_family_kind <- function(id) {
  if (identical(id, "vgam_cens_normal")) "normal"
  else if (identical(id, "vgam_cens_poisson")) "poisson"
  else NULL
}

# A censoring declaration argument is either the name of a column of `data`
# or a scalar/vector aligned with its rows. Returns NULL when undeclared.
.resolve_censoring_arg <- function(value, data, arg) {
  if (is.null(value)) return(NULL)
  if (is.character(value) && length(value) == 1L && !is.na(value)) {
    if (!value %in% names(data)) {
      .agri_abort(sprintf("Censoring argument '%s' names column '%s', which is not in 'data'. Supply a column name or a vector aligned with the rows of 'data'.", arg, value))
    }
    return(list(values = data[[value]], source = sprintf("%s = \"%s\" (column)", arg, value)))
  }
  if (is.atomic(value) && length(value) %in% c(1L, nrow(data))) {
    return(list(values = value,
                source = sprintf("%s = <%s of length %d>", arg, class(value)[1L], length(value))))
  }
  .agri_abort(sprintf("Censoring argument '%s' must be a column name, a scalar, or a vector of length nrow(data) = %d.", arg, nrow(data)))
}

.as_censoring_logical <- function(resolved, arg, n) {
  if (is.null(resolved)) return(NULL)
  v <- resolved$values
  if (is.factor(v)) v <- as.character(v)
  if (is.character(v)) {
    lv <- tolower(trimws(v))
    if (!all(lv %in% c("true", "false", "t", "f", "1", "0"))) {
      .agri_abort(sprintf("Censoring indicator '%s' must be logical (or 0/1); found other values.", arg))
    }
    v <- lv %in% c("true", "t", "1")
  }
  if (is.numeric(v)) {
    if (anyNA(v) || !all(v %in% c(0, 1))) .agri_abort(sprintf("Censoring indicator '%s' must be logical (or 0/1) without missing values.", arg))
    v <- as.logical(v)
  }
  if (!is.logical(v) || anyNA(v)) .agri_abort(sprintf("Censoring indicator '%s' must be logical without missing values.", arg))
  rep(v, length.out = n)
}

.as_censoring_status <- function(resolved, n) {
  if (is.null(resolved)) return(NULL)
  v <- resolved$values
  if (is.factor(v)) v <- as.character(v)
  if (is.character(v)) {
    map <- c(exact = 1L, observed = 1L, uncensored = 1L, right = 0L,
             left = 2L, interval = 3L)
    lv <- tolower(trimws(v))
    if (!all(lv %in% names(map))) {
      .agri_abort("Censoring 'status' character values must be \"exact\", \"right\", \"left\" or \"interval\" (or numeric codes 1, 0, 2, 3).")
    }
    v <- unname(map[lv])
  }
  if (!is.numeric(v) || anyNA(v) || !all(v %in% c(0, 1, 2, 3))) {
    .agri_abort("Censoring 'status' must use codes 1 = observed/exact, 0 = right-censored, 2 = left-censored, 3 = interval-censored, without missing values.")
  }
  rep(as.integer(v), length.out = n)
}

.as_censoring_bound <- function(resolved, arg, n, kind) {
  if (is.null(resolved)) return(NULL)
  v <- resolved$values
  if (!is.numeric(v) || anyNA(v) || any(!is.finite(v))) {
    .agri_abort(sprintf("Censoring bound '%s' must be finite numeric without missing values.", arg))
  }
  if (kind == "poisson" && any(abs(v - round(v)) > sqrt(.Machine$double.eps))) {
    .agri_abort(sprintf("Censoring bound '%s' must be integer-valued for censored Poisson counts.", arg))
  }
  rep(as.numeric(v), length.out = n)
}

# Resolve an explicit censoring declaration into a row-aligned spec.
# Declarations may arrive as agri_censored() arguments, migrated from
# family_args (status/left/right/lower/upper/leftcensored/rightcensored) or
# from engine_args$extra$leftcensored/rightcensored (the VGAM spelling).
# Migrated keys are removed from the returned family_args/engine_args so the
# backend family constructor never receives them. spec is NULL when nothing
# was declared; the caller must then refuse the fit rather than silently
# fitting an uncensored model.
#
# Semantics (declared, and recorded in the spec):
# - status codes: 1 exact, 0 right, 2 left, 3 interval [lower, upper].
#   For Poisson, a status-2 row at y contributes P(Y < y) and a status-0
#   row at y contributes P(Y >= y), matching VGAM::cens.poisson/SurvS4.
# - left/right indicators mark censored rows whose recorded response is the
#   censoring point (validated against lower/upper when those are supplied).
# - a lower/upper threshold supplied without an indicator derives the
#   indicator from the capped response: rows at the threshold are censored.
#   For Poisson that coarsening is P(Y <= lower) below and P(Y >= upper)
#   above, because capped data cannot separate an exact boundary count.
.resolve_censoring <- function(data, y_name, kind, status = NULL, left = NULL,
                               right = NULL, lower = NULL, upper = NULL,
                               family_args = list(), engine_args = list()) {
  declared <- list(status = status, left = left, right = right,
                   lower = lower, upper = upper)
  sources <- character()
  migrate <- function(arg, value, source) {
    if (is.null(value)) return(invisible(NULL))
    if (!is.null(declared[[arg]])) {
      .agri_abort(sprintf("Censoring '%s' was declared twice (%s and an explicit argument); supply it once.", arg, source))
    }
    declared[[arg]] <<- value
    sources <<- c(sources, source)
    invisible(NULL)
  }
  for (key in intersect(names(family_args),
                        c("status", "left", "right", "lower", "upper",
                          "leftcensored", "rightcensored"))) {
    arg <- switch(key, leftcensored = "left", rightcensored = "right", key)
    migrate(arg, family_args[[key]], sprintf("family_args$%s", key))
    family_args[[key]] <- NULL
  }
  extra <- engine_args$extra
  if (is.list(extra)) {
    for (key in intersect(names(extra), c("leftcensored", "rightcensored"))) {
      arg <- if (key == "leftcensored") "left" else "right"
      migrate(arg, extra[[key]], sprintf("engine_args$extra$%s", key))
      extra[[key]] <- NULL
    }
    engine_args$extra <- if (length(extra)) extra else NULL
  }
  if (all(vapply(declared, is.null, logical(1)))) {
    return(list(spec = NULL, family_args = family_args, engine_args = engine_args))
  }
  y <- data[[y_name]]
  n <- nrow(data)
  if (!is.numeric(y) || length(y) != n || anyNA(y) || any(!is.finite(y))) {
    .agri_abort("Censored fitting requires a complete finite numeric response column.")
  }
  tol <- 1e-8 * pmax(1, abs(y))
  res <- lapply(names(declared), function(arg) {
    z <- .resolve_censoring_arg(declared[[arg]], data, arg)
    if (!is.null(z)) sources <<- c(sources, z$source)
    z
  })
  names(res) <- names(declared)
  lower_b <- .as_censoring_bound(res$lower, "lower", n, kind)
  upper_b <- .as_censoring_bound(res$upper, "upper", n, kind)
  if (!is.null(lower_b) && !is.null(upper_b) && any(lower_b > upper_b + tol)) {
    .agri_abort("Censoring 'lower' exceeds 'upper' for at least one row.")
  }
  interval_lower <- interval_upper <- NULL
  if (!is.null(res$status)) {
    if (!is.null(res$left) || !is.null(res$right)) {
      .agri_abort("Declare censoring either with 'status' or with 'left'/'right' indicators, not both.")
    }
    status_v <- .as_censoring_status(res$status, n)
    if (kind == "normal" && any(status_v == 3L)) {
      .agri_abort("Interval censoring (status = 3) is not supported for family = \"normal\" (VGAM::cens.normal handles left/right censoring only); declare 'left'/'right' indicators instead.")
    }
    if (any(status_v == 3L)) {
      if (is.null(lower_b) || is.null(upper_b)) {
        .agri_abort("Interval-censored rows (status = 3) require both 'lower' and 'upper' bounds (inclusive).")
      }
      interval_lower <- lower_b; interval_upper <- upper_b
    }
    if (!is.null(lower_b) && any(status_v == 2L) &&
        any(abs(y[status_v == 2L] - lower_b[status_v == 2L]) > tol[status_v == 2L])) {
      .agri_abort("Left-censored rows (status = 2) must record the censoring point: response differs from 'lower'.")
    }
    if (!is.null(upper_b) && any(status_v == 0L) &&
        any(abs(y[status_v == 0L] - upper_b[status_v == 0L]) > tol[status_v == 0L])) {
      .agri_abort("Right-censored rows (status = 0) must record the censoring point: response differs from 'upper'.")
    }
    left_v <- status_v == 2L
    right_v <- status_v == 0L
    # Poisson SurvS4 interval encoding: (t1, t2] with status 1/0/2/3.
    t1 <- y; t2 <- y
    if (any(status_v == 3L)) {
      t1[status_v == 3L] <- interval_lower[status_v == 3L] - 1
      t2[status_v == 3L] <- interval_upper[status_v == 3L]
    }
    semantics <- paste0(
      "status codes 1=exact, 0=right, 2=left, 3=interval [lower, upper]; ",
      if (kind == "poisson") "Poisson left rows contribute P(Y < y), right rows P(Y >= y), interval rows P(lower <= Y <= upper)."
      else "normal left/right rows are censored beyond the recorded response.")
  } else {
    left_ind <- .as_censoring_logical(res$left, "left", n)
    right_ind <- .as_censoring_logical(res$right, "right", n)
    derived_left <- derived_right <- FALSE
    if (!is.null(left_ind)) {
      left_v <- left_ind
      if (!is.null(lower_b) && any(left_v) &&
          any(abs(y[left_v] - lower_b[left_v]) > tol[left_v])) {
        .agri_abort("Left-censored rows must record the censoring point: response differs from 'lower' on rows with left = TRUE.")
      }
    } else if (!is.null(lower_b)) {
      if (any(y < lower_b - tol)) {
        .agri_abort("Response values below the declared 'lower' censoring threshold were found. Cap them at the threshold, or declare censoring with 'left'/'status' indicators instead of a threshold alone.")
      }
      left_v <- y <= lower_b + tol
      derived_left <- TRUE
    } else left_v <- rep(FALSE, n)
    if (!is.null(right_ind)) {
      right_v <- right_ind
      if (!is.null(upper_b) && any(right_v) &&
          any(abs(y[right_v] - upper_b[right_v]) > tol[right_v])) {
        .agri_abort("Right-censored rows must record the censoring point: response differs from 'upper' on rows with right = TRUE.")
      }
    } else if (!is.null(upper_b)) {
      if (any(y > upper_b + tol)) {
        .agri_abort("Response values above the declared 'upper' censoring threshold were found. Cap them at the threshold, or declare censoring with 'right'/'status' indicators instead of a threshold alone.")
      }
      right_v <- y >= upper_b - tol
      derived_right <- TRUE
    } else right_v <- rep(FALSE, n)
    if (any(left_v & right_v)) .agri_abort("Rows cannot be both left- and right-censored; use status = 3 with 'lower'/'upper' for interval censoring (Poisson).")
    status_v <- rep(1L, n); status_v[left_v] <- 2L; status_v[right_v] <- 0L
    t1 <- y; t2 <- y
    if (kind == "poisson" && derived_left) {
      # Capped-at-lower counts mean Y <= lower (exact boundary counts are
      # inseparable), encoded as P(Y < lower + 1).
      t1[left_v] <- lower_b[left_v] + 1; t2[left_v] <- lower_b[left_v] + 1
    }
    side_note <- function(side, derived, present) {
      if (!present) return(NULL)
      paste0(side, if (derived) sprintf(" indicator derived from capped response at '%s' (rows at the threshold are %s-censored",
                                         if (side == "left") "lower" else "upper", side)
             else sprintf(" indicator declared explicitly (rows record the censoring point"),
             if (kind == "poisson" && side == "left" && derived) ", contributing P(Y <= lower))"
             else if (kind == "poisson" && side == "left") ", contributing P(Y < y))"
             else if (kind == "poisson") ", contributing P(Y >= y))"
             else ")")
    }
    semantics <- paste0(paste(c(
      side_note("left", derived_left, !is.null(left_ind) || !is.null(lower_b)),
      side_note("right", derived_right, !is.null(right_ind) || !is.null(upper_b))),
      collapse = "; "), ".")
  }
  if (kind == "poisson") {
    if (any(status_v == 2L & t1 <= 0)) {
      .agri_abort("Left-censored Poisson rows at a censoring point of 0 would contribute P(Y < 0) = 0; declare them with a 'lower' threshold instead (P(Y <= lower)) or correct the status codes.")
    }
    if (any(t1 < -1) || any(t2 < t1)) .agri_abort("Invalid Poisson censoring bounds.")
  } else {
    t1 <- t2 <- NULL
  }
  counts <- c(exact = sum(status_v == 1L), left = sum(status_v == 2L),
              right = sum(status_v == 0L), interval = sum(status_v == 3L))
  spec <- list(family = kind, response = y_name, n = n, status = status_v,
               left = status_v == 2L, right = status_v == 0L,
               lower = lower_b, upper = upper_b,
               interval_lower = interval_lower, interval_upper = interval_upper,
               t1 = t1, t2 = t2, counts = counts,
               declaration = unique(sources), semantics = semantics)
  list(spec = spec, family_args = family_args, engine_args = engine_args)
}

.validate_censoring_spec <- function(spec, data, y_name, kind) {
  ok <- is.list(spec) && identical(spec$family, kind) &&
    identical(spec$response, y_name) && identical(spec$n, nrow(data)) &&
    is.integer(spec$status) && length(spec$status) == nrow(data) &&
    all(spec$status %in% c(0L, 1L, 2L, 3L)) &&
    is.logical(spec$left) && is.logical(spec$right) &&
    length(spec$left) == nrow(data) && length(spec$right) == nrow(data) &&
    (kind == "normal" || (is.numeric(spec$t1) && is.numeric(spec$t2) &&
                          length(spec$t1) == nrow(data) && length(spec$t2) == nrow(data)))
  if (!isTRUE(ok)) {
    .agri_abort("The censoring declaration does not match this response, family and data (row-aligned declarations cannot be reused on changed data). Declare censoring through agri_censored() on the analysis data.")
  }
  invisible(spec)
}

.censoring_abort <- function(kind, data = NULL) {
  hint <- ""
  if (!is.null(data) && "left_censored" %in% names(data)) {
    hint <- " This data has a 'left_censored' column; for example use left = \"left_censored\"."
  }
  .agri_abort(sprintf(
    "Censored %s fitting requires an explicit censoring declaration; refusing to fit an uncensored model silently. Declare it with agri_censored(..., left = , right = , lower = , upper = ) or status = (1 exact, 0 right, 2 left, 3 interval), or migrate it through family_args, e.g. family_args = list(upper = 12).%s",
    kind, hint))
}

.fit_vgam <- function(formula, data, family, family_args = list(), engine_args = list(), additive = FALSE, censoring = NULL) {
  .require_pkg("VGAM", "vector generalized modelling")
  kind <- .censored_family_kind(tryCatch(agri_family_info(family)$id[1L], error = function(e) NA_character_))
  if (!is.null(kind) && is.null(censoring)) .censoring_abort(kind, data)
  if (is.null(kind) && !is.null(censoring)) {
    .agri_abort("A censoring declaration was supplied for a non-censored VGAM family; remove it or choose a censored family.")
  }
  if (!is.null(kind) && !is.null(censoring) && !identical(censoring$family, kind)) {
    .agri_abort("The censoring declaration was made for a different censored family than the one being fitted.")
  }
  fam <- .make_vgam_family(family, family_args)
  fn <- if (isTRUE(additive)) VGAM::vgam else VGAM::vglm
  if (!is.null(censoring) && kind == "normal") {
    extra <- engine_args$extra %||% list()
    if (any(c("leftcensored", "rightcensored") %in% names(extra))) {
      .agri_abort("Censoring was declared both explicitly and in engine_args$extra; supply it once.")
    }
    extra$leftcensored <- censoring$left
    extra$rightcensored <- censoring$right
    engine_args$extra <- extra
  }
  if (!is.null(censoring) && kind == "poisson") {
    if ("." %in% all.names(formula[[3L]])) {
      .agri_abort("Censored Poisson fitting requires an explicit right-hand side; '.' would absorb the internal censoring columns as predictors.")
    }
    tmp <- c(t1 = ".agri_cens_t1", t2 = ".agri_cens_t2", status = ".agri_cens_status")
    while (any(tmp %in% names(data))) tmp <- paste0(tmp, "_")
    data[[tmp[["t1"]]]] <- censoring$t1
    data[[tmp[["t2"]]]] <- censoring$t2
    data[[tmp[["status"]]]] <- censoring$status
    formula <- stats::update(formula, stats::as.formula(sprintf(
      "VGAM::SurvS4(%s, %s, %s, type = \"interval\") ~ .",
      tmp[["t1"]], tmp[["t2"]], tmp[["status"]])))
  }
  args <- c(list(formula = formula, family = fam, data = data), engine_args)
  # VGAM uses substitute(data) internally; do.call wraps values in promises
  # which break that mechanism. Evaluate directly when no engine_args.
  fit <- if (length(engine_args) == 0L) {
    if (isTRUE(additive)) VGAM::vgam(formula = formula, family = fam, data = data)
    else VGAM::vglm(formula = formula, family = fam, data = data)
  } else {
    do.call(fn, args)
  }
  if (!is.null(censoring)) {
    attr(fit, "agri_censoring") <- censoring[c("family", "response", "counts",
                                               "declaration", "semantics")]
  }
  fit
}

.fit_ordinal <- function(formula, data, family, engine_args = list(), link = "logit") {
  .require_pkg("ordinal", "ordinal regression")
  mixed <- family == "ordinal_clmm" || .check_random_syntax(formula)
  fn <- if (mixed) ordinal::clmm else ordinal::clm
  do.call(fn, c(list(formula = formula, data = data, link = link), engine_args))
}

.fit_betareg <- function(formula, data, family, engine_args = list(), link = "logit") {
  .require_pkg("betareg", "beta regression")
  args <- c(list(formula = formula, data = data, link = link), engine_args)
  if (family == "extended_beta") {
    # Modern betareg automatically uses extended-support beta when requested through
    # dist = "xbetax". Keeping this argument isolated makes version failures explicit.
    args$dist <- args$dist %||% "xbetax"
  }
  do.call(betareg::betareg, args)
}

.check_convergence_internal <- function(fit, engine, warnings = character(0)) {
  code <- NA_integer_
  optimizer <- "unknown"
  hessian <- "not_assessed"
  singularity <- "not_assessed"
  messages <- character()
  if (engine %in% c("stats", "brglm2", "gamlss", "gamlss2", "betareg", "GLMMadaptive")) {
    flag <- fit$converged
    optimizer <- if (isTRUE(flag)) "converged" else if (identical(flag, FALSE)) "failed" else "unknown"
    code <- if (optimizer == "converged") 0L else if (optimizer == "failed") 1L else NA_integer_
    if (engine == "GLMMadaptive") hessian <- .hessian_status(fit$Hessian)
  } else if (engine == "glmmTMB") {
    code <- fit$fit$convergence %||% NA_integer_
    optimizer <- if (isTRUE(code == 0)) "converged" else if (anyNA(code)) "unknown" else "failed"
    pd <- fit$sdr$pdHess
    hessian <- if (isTRUE(pd)) "positive_definite" else if (identical(pd, FALSE)) "non_positive_definite" else "not_assessed"
  } else if (engine == "lme4") {
    opt <- .fit_probe(fit@optinfo)
    code <- opt$conv$opt %||% NA_integer_
    msgs <- as.character(opt$conv$lme4$messages %||% character())
    optimizer <- if (isTRUE(code == 0)) "converged" else if (anyNA(code)) "unknown" else "failed"
    non_boundary <- msgs[!grepl("boundary (singular) fit", msgs, fixed = TRUE)]
    if (length(non_boundary)) optimizer <- "failed"
    messages <- c(messages, msgs)
    hessian <- .hessian_status(opt$derivs$Hessian)
    sg <- .fit_probe(lme4::isSingular(fit, tol = 1e-4))
    singularity <- if (isTRUE(sg)) "singular" else if (identical(sg, FALSE)) "not_detected" else "not_assessed"
  } else if (engine == "ordinal") {
    raw <- fit$convergence
    if (is.list(raw)) raw <- raw$code
    code <- raw %||% fit$optRes$convergence %||% NA_integer_
    optimizer <- if (isTRUE(code == 0)) "converged" else if (anyNA(code)) "unknown" else "failed_or_nonunique"
    hessian <- .hessian_status(fit$Hessian)
  } else if (engine == "brms") {
    mcmc <- .brms_mcmc_screen(fit)
    optimizer <- mcmc$status
    code <- if (optimizer == "screen_passed") 0L else 1L
    messages <- c(messages, sprintf(
      "MCMC screen: max Rhat=%s, min bulk ESS=%s, divergences=%s (gates Rhat<=1.01, ESS>=400, 0 divergences).",
      format(mcmc$rhat_max, digits = 4), format(mcmc$ess_bulk_min, digits = 4),
      format(mcmc$divergences)))
  } else if (engine == "VGAM") {
    crit <- .fit_probe(unlist(fit@criterion))
    # A finite criterion and a non-ceiling stop are screening evidence only.
    optimizer <- if (.vgam_hit_iteration_limit(fit) || is.null(crit) || !length(crit) ||
                     !is.numeric(crit) || any(!is.finite(crit))) "failed" else "screen_passed"
    code <- if (optimizer == "screen_passed") 0L else 1L
  }
  random_screen <- .random_covariance_screen(fit, engine)
  if (engine %in% c("glmmTMB", "GLMMadaptive") && random_screen$status != "not_assessed") singularity <- random_screen$status
  cf <- .fit_coefficients(fit, engine)
  estimability <- if (!is.numeric(cf) || !length(cf)) "not_assessed" else
    if (any(!is.finite(cf))) "nonfinite_or_aliased" else "no_nonfinite_coefficients_detected"
  if (inherits(fit, "glm") && !is.null(fit$rank) && is.numeric(cf) && fit$rank < length(cf)) estimability <- "nonfinite_or_aliased"
  if (any(grepl("rank.deficien|dropping columns|dropping.*coefficients|aliased", warnings, ignore.case = TRUE))) estimability <- "nonfinite_or_aliased"
  sep <- .fit_separation(fit, engine, warnings)
  sus <- .suspicious_warnings(warnings)
  # VGAM half-stepping is step-halving inside IRLS, not optimizer failure:
  # when the criterion is finite, the iteration ceiling was not hit and
  # coefficients are finite, half-step warnings are recorded, not blocking.
  # (Dirichlet composition fits routinely half-step while converging.)
  half_step_only <- engine == "VGAM" && length(sus) &&
    all(grepl("half-step", sus, ignore.case = TRUE)) &&
    identical(optimizer, "screen_passed")
  if (half_step_only) {
    messages <- c(messages, sprintf(
      "VGAM half-stepping recorded (%d warning(s)); finite criterion and non-ceiling stop, treated as step-halving during IRLS, not non-convergence.",
      length(sus)))
    sus <- character()
  }
  # Boundary/singularity is not synonymous with optimizer failure.
  serious <- sus[!grepl("boundary|singular", sus, ignore.case = TRUE) | grepl("Hessian|converg", sus, ignore.case = TRUE)]
  if (length(serious)) optimizer <- "failed_or_warning"
  messages <- unique(c(messages, sus,
    if (!optimizer %in% c("converged", "screen_passed")) paste("Optimizer status:", optimizer),
    if (hessian %in% c("invalid", "non_positive_definite", "ill_conditioned")) paste("Hessian status:", hessian),
    if (singularity %in% c("singular", "invalid", "boundary_or_rank_warning")) "Random-effects covariance screen requires review; random effects are not removed automatically.",
    if (estimability == "nonfinite_or_aliased") "Nonfinite or aliased coefficients; estimability must be reviewed.",
    if (sep$status %in% c("suspected", "detected")) paste("Binomial separation:", sep$status),
    sep$note))
  boundary_warning <- any(grepl("boundary|singular", sus, ignore.case = TRUE))
  admissible <- optimizer %in% c("converged", "screen_passed") &&
    !hessian %in% c("invalid", "non_positive_definite", "ill_conditioned") &&
    !singularity %in% c("singular", "invalid", "boundary_or_rank_warning") && estimability != "nonfinite_or_aliased" && !boundary_warning &&
    !(engine == "stats" && sep$status %in% c("suspected", "detected"))
  if (engine == "gamlss2" && estimability == "not_assessed") {
    admissible <- FALSE
    messages <- c(messages, "gamlss2 coefficients could not be checked; numerical admissibility not established.")
  }
  list(ok = admissible, admissible = admissible, code = code, messages = messages,
       optimizer = optimizer, hessian = hessian, singularity = singularity,
       estimability = estimability, separation = sep, random_covariance = random_screen,
       warning_screen = sus, policy = "Conservative screening; no automatic refit or model simplification.")
}

#' Fit an agriGLMflow model
#' @export
agri_model <- function(data = NULL, response = NULL, denominator = NULL, design = NULL, formula = NULL,
                       family = "auto", engine = "auto", link = NULL,
                       ziformula = NULL, dispformula = NULL,
                       family_args = list(), engine_args = list(),
                       additive = FALSE, ...) {
  if (!is.null(design)) {
    if (!inherits(design, "agri_design")) .agri_abort("'design' must be an agri_design object.")
    data <- data %||% design$data
    design$data <- data
    agri_validate_design(design)
  }
  if (is.null(data)) .agri_abort("Provide 'data' directly or through an agri_design object.")
  if (!is.null(formula) && (!inherits(formula, "formula") || length(formula) != 3L)) .agri_abort("Provide a two-sided formula.")
  if (is.null(response) && !is.null(denominator)) .agri_abort("Supply response together with denominator or encode both in the grouped binomial formula.")

  if (inherits(response, "agri_response")) {
    if (!is.null(denominator)) .agri_abort("Supply the denominator in the response object, not twice.")
    resp <- agri_response(data, response = response$name, denominator = response$denominator,
                          process = response$type, lower = unname(response$bounds["lower"]),
                          upper = unname(response$bounds["upper"]))
  } else if (!is.null(response)) {
    resp_name <- if (is.character(response)) response else paste(deparse(substitute(response)), collapse = "")
    if (!is.null(denominator)) {
      denom_name <- if (is.character(denominator)) denominator else paste(deparse(substitute(denominator)), collapse = "")
      resp <- agri_response(data, response = resp_name, denominator = denom_name)
    } else {
      resp <- agri_response(data, response = resp_name)
    }
  } else if (!is.null(formula)) {
    grouped <- .grouped_lhs(formula)
    resp_names <- .simple_cbind_response_names(formula)
    if (!is.null(grouped)) {
      resp <- agri_response(data, response = grouped[1L], denominator = grouped[2L])
    } else if (!is.null(resp_names) && all(resp_names %in% names(data))) {
      resp <- agri_response(data, response = resp_names)
    } else {
      resp_name <- if (is.symbol(formula[[2L]])) as.character(formula[[2L]]) else .response_name_from_formula(formula)
      if (length(resp_name) == 1L && resp_name %in% names(data)) resp <- agri_response(data, response = resp_name)
      else .agri_abort("Unsupported response expression. Supply an explicit response column or a supported cbind formula.")
    }
  } else {
    .agri_abort("Provide 'response' or 'formula'.")
  }

  if (is.null(formula)) {
    if (is.null(design)) {
      .agri_abort("Without an agri_design object, 'formula' must be supplied.")
    }
    formula <- agri_design_formula(design, paste(deparse(.response_lhs(resp)), collapse = ""))
  }
  if (!inherits(formula, "formula") || length(formula) != 3L || !identical(formula[[2L]], .response_lhs(resp))) {
    .agri_abort("Formula response does not match the declared response or grouped binomial denominator.")
  }
  .check_fixed_blocks(design, formula, data)
  if (length(list(...))) .agri_abort("Unused arguments in agri_model(); pass backend options via engine_args or family_args.")

  .check_random_terms(design, formula)
  family_input <- family
  if (identical(family, "auto")) {
    if (engine != "auto" || !is.null(link) || !is.null(ziformula) || !is.null(dispformula) || length(family_args) || length(engine_args) || isTRUE(additive)) .agri_abort("Specify a family explicitly when using custom engine or model settings.")
    fs <- agri_family_scan(data, resp, design = design, fit = TRUE, deep = FALSE, formula = formula)
    if (length(fs$recommended) != 1L) .agri_abort("Automatic screening did not identify a unique admissible family. Use agri_family_scan() and specify a scientifically justified family.")
    family <- fs$recommended[1L]
    family_input <- family
  }
  info <- agri_family_info(family_input)
  family_id <- info$id[1L]
  # Censored families: the recorded values are censoring points, so the
  # observed-support check (which expects a declared censored process)
  # is replaced by the explicit declaration resolved below.
  if (is.null(.censored_family_kind(family_id))) .check_family_support(resp, info)
  # Censored families require an explicit, row-aligned censoring declaration.
  # It may be transported in engine_args$censoring (agri_censored/agri_refit),
  # migrated from family_args or engine_args$extra, but never assumed: an
  # undeclared censored fit is refused instead of silently fitting the
  # recorded values as exact observations.
  censoring <- NULL
  cens_kind <- .censored_family_kind(family_id)
  if (!is.null(cens_kind)) {
    if (length(resp$name) != 1L) .agri_abort("Censored fitting requires a single response column.")
    transport <- engine_args$censoring
    engine_args$censoring <- NULL
    resolved <- .resolve_censoring(data, resp$name, cens_kind,
                                   family_args = family_args, engine_args = engine_args)
    family_args <- resolved$family_args
    engine_args <- resolved$engine_args
    if (!is.null(transport) && !is.null(resolved$spec)) {
      .agri_abort("Censoring was declared twice (a transported declaration plus family_args/engine_args$extra); supply it once.")
    }
    censoring <- transport %||% resolved$spec
    if (is.null(censoring)) .censoring_abort(cens_kind, data)
    .validate_censoring_spec(censoring, data, resp$name, cens_kind)
  } else if (!is.null(engine_args$censoring)) {
    .agri_abort("A censoring declaration (engine_args$censoring) was supplied for a non-censored family; remove it or choose a censored family through agri_censored().")
  }
  requested_engine <- engine
  engine <- .route_engine(family_input, design, requested = engine, formula = formula)

  if (engine == "VGAM" && (.check_random_syntax(formula) || .design_has_random(design))) {
    .agri_abort("VGAM cannot be used because this model contains random effects. The current VGAM implementation is fixed-effects only.")
  }

  .check_engine_contract(info, engine, formula, link, ziformula, dispformula, family_args, engine_args, additive)
  .check_distribution_rows(engine, data, formula, engine_args)
  if (engine == "gamlss2" && !is.null(design) && !design$design %in% c("crd", "rcbd", "factorial"))
    .agri_abort("gamlss2 adapter is restricted to CRD, fixed-block RCBD and fixed factorial designs.")
  audit <- if (exists("fs", inherits = FALSE)) fs$audit else resp$audit
  audit <- .audit_add(audit, "support contract", resp$type, "Observed support and registered family checked before fitting.")
  audit <- .audit_add(audit, "design preservation", design$design %||% "formula_only",
                      if (.design_has_random(design)) "Required random experimental-unit terms retained." else "No required random structure declared.")
  audit <- .audit_add(audit, "model settings", "explicit",
                      sprintf("Link=%s; zero formula=%s; dispersion formula=%s; family arguments=%s; engine arguments=%s.",
                              link %||% "backend default", paste(deparse(ziformula), collapse = " "),
                              paste(deparse(dispformula), collapse = " "), paste(names(family_args), collapse = ", "),
                              paste(names(engine_args), collapse = ", ")))
  audit <- .audit_add(audit, "family", family_id,
                      sprintf("Family capability specification; validation tier %s.", info$tier[1L]))
  audit <- .audit_add(audit, "engine", engine,
                      sprintf("Requested=%s; registered=%s; resolved=%s; family=%s.", requested_engine, info$engine[1L], engine, family_id))
  if (!is.null(censoring)) {
    audit <- .audit_add(audit, "censoring",
      sprintf("%s: %d exact, %d left, %d right, %d interval of %d rows",
              censoring$family, censoring$counts[["exact"]], censoring$counts[["left"]],
              censoring$counts[["right"]], censoring$counts[["interval"]], censoring$n),
      sprintf("Declared via %s. %s", paste(censoring$declaration, collapse = "; "),
              censoring$semantics),
      status = if (sum(censoring$counts[c("left", "right", "interval")]) == 0L) "warning" else "info")
  }
  if (engine == "brms") {
    gov <- .brms_prior_governance(family_id, engine_args)
    audit <- .audit_add(audit, "prior governance", gov$source,
      sprintf("%s Priors: %s. Explicit opt-in only; brms is never auto-routed and LOO is never mixed with AIC/BIC.",
              gov$note, paste(sprintf("%s [%s%s]", gov$priors$prior, gov$priors$class %||% "",
                                      ifelse(nzchar(gov$priors$coef %||% ""), paste0(":", gov$priors$coef), "")),
                              collapse = "; ")))
  }
  if (!is.null(engine_args$separation_prior) || !is.null(engine_args$priors)) {
    audit <- .audit_add(audit, "separation prior", "declared",
      "Weakly-informative fixed-effect priors penalise the binomial GLMM (MAP-type estimand, not the unpenalised MLE); declared because separation makes the MLE non-finite or unstable.")
  }

  # Backend fits run inside a warning collector: several engines signal a
  # premature stop through a warning instead of a non-zero return code, and the
  # convergence gate must see those messages.
  fw <- .fit_with_audit(switch(engine,
    stats = .fit_stats(formula, data, family_id, link, engine_args),
    brglm2 = .fit_brglm2(formula, data, family_id, link, engine_args),
    glmmTMB = .fit_glmmtmb(formula, data, family_id, link, ziformula, dispformula, family_args, engine_args),
    lme4 = .fit_lme4(formula, data, family_id, link, engine_args),
    GLMMadaptive = .fit_GLMMadaptive(formula, data, family_id, link, ziformula, engine_args),
    gamlss = .fit_gamlss(formula, data, family_input, family_args, engine_args),
    gamlss2 = .fit_gamlss2(formula, data, family_input, family_args, engine_args),
    VGAM = .fit_vgam(formula, data, family_input, family_args, engine_args, additive, censoring = censoring),
    ordinal = .fit_ordinal(formula, data, family_id, engine_args, link %||% "logit"),
    betareg = .fit_betareg(formula, data, family_id, engine_args, link %||% "logit"),
    brms = .fit_brms(formula, data, family_id, link, engine_args),
    .agri_abort(sprintf("Engine '%s' has no implemented fitter.", engine))
  ), audit = audit, engine = engine, family = family_id)
  fit <- fw$fit
  fit_warnings <- fw$warnings
  conv <- .check_convergence_internal(fit, engine, warnings = fit_warnings)
  if (!isTRUE(conv$ok)) {
    audit <- .audit_add(audit, "convergence", "warning",
                        paste(conv$messages, collapse = " "), status = "warning")
  } else {
    audit <- .audit_add(audit, "convergence", "accepted", "Backend convergence gate passed.")
  }

  if (engine %in% c("gamlss", "gamlss2", "VGAM")) {
    audit <- .audit_add(audit, "distribution row contract", "checked", "No subset or na.action override; formula variables complete and explicit; positive aligned weights if supplied. Numerical validation pending.")
  }
  if (engine %in% c("gamlss", "gamlss2")) {
    audit <- .audit_add(audit, "distribution parameters", paste(attr(fit, "agri_distribution_parameters"), collapse = ", "),
                        "Parameters identified by the family constructor; mu is not necessarily the response mean.")
  }
  if (engine == "gamlss2") {
    fs <- attr(fit, "agri_distribution_formulas")
    for (p in names(fs)) audit <- .audit_add(audit, paste("distribution formula", p), paste(deparse(fs[[p]]), collapse = " "), "Explicit fixed-effects adapter; numerical validation pending.")
    audit <- .audit_add(audit, "gamlss2 scope", "experimental", "Experimental fixed distributional predictions and explicit Anodev; Posthoc and random effects remain blocked; restricted parametric distribution bootstrap is experimental.")
  }
  for (key in c("optimizer", "hessian", "singularity", "estimability")) {
    audit <- .audit_add(audit, key, conv[[key]], "Numerical screening; not proof of model adequacy.")
  }
  audit <- .audit_add(audit, "separation", conv$separation$status,
                      paste(c(conv$separation$method, conv$separation$version, conv$separation$note), collapse = " "))
  for (w in fit_warnings) audit <- .audit_add(audit, "backend warning", "recorded", w, status = "warning")
  audit <- .audit_add(audit, "inferential admissibility", if (conv$admissible) "screen_passed" else "blocked", conv$policy)
  out <- list(
    call = match.call(), data = data, design = design, response = resp,
    formula = formula, family = family_id, family_spec = if (inherits(family_input, "agri_family_spec")) family_input else NULL, family_info = info,
    link = link, engine = engine, engine_fit = fit,
    convergence = conv, ziformula = ziformula, dispformula = dispformula,
    family_args = family_args, engine_args = engine_args, additive = additive,
    censoring = censoring,
    diagnostics = NULL, inference = NULL, predictions = NULL,
    model_metrics = if (engine == "brms")
      list(AIC = NA_real_, BIC = NA_real_, logLik = NA_real_,
           loo = .brms_loo(fit),
           note = "Bayesian fit: AIC/BIC not defined here and never mixed with LOO.")
      else list(AIC = .safe_AIC(fit), BIC = .safe_BIC(fit), logLik = .safe_logLik(fit)),
    prior_governance = attr(fit, "agri_prior_governance"),
    warnings = unique(c(fit_warnings, conv$messages)), audit = audit,
    session = list(R = R.version.string, engine_version = .package_version_safe(if (engine == "stats") "stats" else engine))
  )
  class(out) <- "agri_model"
  out
}

#' Fit a generalized linear model
#' @export
agri_glm <- function(..., family = "gaussian", engine = "stats") {
  agri_model(..., family = family, engine = engine)
}

#' Fit a generalized linear mixed model
#' @export
agri_glmm <- function(..., family = "nbinom2", engine = "glmmTMB") {
  agri_model(..., family = family, engine = engine)
}

#' Fit a GAMLSS model
#' @export
agri_gamlss <- function(..., family = "gamlss_GA", sigma = NULL, nu = NULL, tau = NULL,
                         engine_args = list(), engine = "gamlss") {
  if (!is.character(engine) || length(engine) != 1L || is.na(engine) || !engine %in% c("gamlss", "gamlss2")) .agri_abort("Choose gamlss or gamlss2 explicitly.")
  formulas <- list(sigma = sigma, nu = nu, tau = tau)
  for (nm in names(formulas)) {
    f <- formulas[[nm]]
    key <- paste0(nm, ".formula")
    if (!is.null(f)) {
      if (key %in% names(engine_args)) .agri_abort(sprintf("Supply %s only once.", key))
      engine_args[[key]] <- f
    }
  }
  agri_model(..., family = family, engine = engine, engine_args = engine_args)
}

#' Fit a vector generalized model with VGAM
#' @export
agri_vglm <- function(..., family, additive = FALSE) {
  agri_model(..., family = family, engine = "VGAM", additive = additive)
}

#' Fit a multinomial response with VGAM
#' @export
agri_multinomial <- function(data, formula, ref_level = NULL, parallel = FALSE,
                             additive = FALSE, engine_args = list()) {
  fam_args <- list(parallel = parallel)
  if (!is.null(ref_level)) fam_args$refLevel <- ref_level
  agri_model(data = data, formula = formula, family = "vgam_multinomial",
             engine = "VGAM", family_args = fam_args,
             engine_args = engine_args, additive = additive)
}

#' Fit compositional or Dirichlet-multinomial responses with VGAM
#' @export
agri_composition <- function(data, formula, family = c("dirichlet", "dirmultinomial"),
                             additive = FALSE, family_args = list(), engine_args = list()) {
  family <- match.arg(family)
  id <- if (family == "dirichlet") "vgam_dirichlet" else "vgam_dirmultinomial"
  agri_model(data = data, formula = formula, family = id, engine = "VGAM",
             family_args = family_args, engine_args = engine_args, additive = additive)
}

#' Fit a censored response using a registered VGAM family
#'
#' Censoring must be declared explicitly; without a declaration the fit is
#' refused rather than silently treating recorded values as exact. Each of
#' \code{status}, \code{left}, \code{right}, \code{lower} and \code{upper}
#' accepts a column name of \code{data}, a scalar, or a vector aligned with
#' its rows. The same declaration may be migrated through \code{family_args}
#' (for example \code{family_args = list(upper = 12)}) or, for the normal
#' family, through \code{engine_args$extra$leftcensored}/\code{rightcensored}
#' (the VGAM spelling). The resolved declaration, counts and semantics are
#' recorded in the \code{censoring} component and in the audit trail.
#' @param data A data frame containing the response and predictor variables.
#' @param formula A two-sided formula with a single response column.
#' @param family \code{"normal"} (VGAM::cens.normal, left/right censoring) or
#'   \code{"poisson"} (VGAM::cens.poisson via VGAM::SurvS4).
#' @param family_args Family-constructor arguments; censoring keys
#'   (\code{status}, \code{left}, \code{right}, \code{lower}, \code{upper},
#'   \code{leftcensored}, \code{rightcensored}) are migrated to the censoring
#'   declaration and never passed to the constructor.
#' @param engine_args Additional arguments passed to VGAM::vglm.
#' @param status Censoring codes: 1 = observed/exact, 0 = right-censored,
#'   2 = left-censored, 3 = interval-censored within inclusive
#'   \code{lower}/\code{upper} bounds (Poisson only). Character values
#'   \code{"exact"}, \code{"right"}, \code{"left"}, \code{"interval"} are
#'   also accepted. For Poisson, a left row recorded at \code{y} contributes
#'   P(Y < y) and a right row P(Y >= y).
#' @param left Logical indicator of left-censored rows, which must record
#'   the censoring point as the response (validated against \code{lower}
#'   when supplied). For example \code{left = "left_censored"}.
#' @param right Logical indicator of right-censored rows, which must record
#'   the censoring point as the response (validated against \code{upper}
#'   when supplied).
#' @param lower Lower censoring threshold. Without \code{left}/\code{status}
#'   it derives the left indicator from the capped response: rows at the
#'   threshold are left-censored (for Poisson contributing P(Y <= lower),
#'   since capped data cannot separate an exact boundary count), and values
#'   below the threshold are refused.
#' @param upper Upper censoring threshold. Without \code{right}/\code{status}
#'   it derives the right indicator from the capped response: rows at the
#'   threshold are right-censored (for Poisson contributing P(Y >= upper)),
#'   and values above the threshold are refused.
#' @return An \code{agri_model} object with a \code{censoring} component
#'   recording the resolved declaration.
#' @export
agri_censored <- function(data, formula, family = c("normal", "poisson"),
                          family_args = list(), engine_args = list(),
                          status = NULL, left = NULL, right = NULL,
                          lower = NULL, upper = NULL) {
  family <- match.arg(family)
  id <- if (family == "normal") "vgam_cens_normal" else "vgam_cens_poisson"
  if (!inherits(formula, "formula") || length(formula) != 3L || !is.symbol(formula[[2L]])) {
    .agri_abort("Censoring wrapper requires a two-sided formula with a single response column and an explicit censoring declaration.")
  }
  resp <- agri_response(data, response = as.character(formula[[2L]]),
                        process = if (family == "normal") "censored_continuous" else "censored_count")
  resolved <- .resolve_censoring(data, resp$name, family, status = status,
                                 left = left, right = right, lower = lower,
                                 upper = upper, family_args = family_args,
                                 engine_args = engine_args)
  if (is.null(resolved$spec)) .censoring_abort(family, data)
  engine_args <- resolved$engine_args
  engine_args$censoring <- resolved$spec
  agri_model(data = data, response = resp, formula = formula, family = id, engine = "VGAM",
             family_args = resolved$family_args, engine_args = engine_args)
}

#' Fit ordinal models
#' @export
agri_ordinal <- function(data, formula, design = NULL,
                         model = c("auto", "cumulative", "partial_proportional",
                                   "adjacent", "continuation", "stopping"),
                         link = "logit", parallel = NULL, family_args = list(), ...) {
  model <- match.arg(model)
  random <- .design_has_random(design) || .check_random_syntax(formula)
  if (model == "auto") model <- if (random) "cumulative" else "cumulative"
  if (random) {
    if (model != "cumulative") {
      .agri_abort("Random-effects ordinal models currently use ordinal::clmm; VGAM adjacent/continuation/stopping models are fixed-effects only.")
    }
    if (length(family_args) || !is.null(parallel)) .agri_abort("VGAM family_args and parallel constraints are not implemented for ordinal::clmm.")
    return(agri_model(data = data, formula = formula, design = design,
                      family = "ordinal_clmm", engine = "ordinal", link = link, ...))
  }
  if (!identical(link, "logit")) .agri_abort("For VGAM ordinal models specify nondefault links in family_args, not link.")
  if (model == "cumulative") {
    par_arg <- parallel %||% TRUE
    return(agri_model(data = data, formula = formula, design = design,
                      family = "vgam_cumulative", engine = "VGAM",
                      family_args = c(list(parallel = par_arg), family_args), ...))
  }
  if (model == "partial_proportional") {
    if (!inherits(parallel, "formula")) {
      .agri_abort("Partial proportional-odds models require 'parallel' to be a VGAM constraint formula, e.g. parallel = TRUE ~ -1 + treatment.")
    }
    return(agri_model(data = data, formula = formula, design = design,
                      family = "vgam_cumulative", engine = "VGAM",
                      family_args = c(list(parallel = parallel), family_args), ...))
  }
  id <- switch(model, adjacent = "vgam_acat", continuation = "vgam_cratio", stopping = "vgam_sratio")
  agri_model(data = data, formula = formula, design = design,
             family = id, engine = "VGAM", family_args = family_args, ...)
}


#' Check the proportional-odds parallelism assumption for a VGAM cumulative model
#' @export
agri_check_parallel <- function(object, refit_nonparallel = TRUE) {
  if (!inherits(object, "agri_model")) .agri_abort("'object' must be an agri_model.")
  .require_admissible(object, "agri_check_parallel")
  if (object$engine != "VGAM" || object$family != "vgam_cumulative") {
    .agri_abort("agri_check_parallel() currently requires a VGAM cumulative ordinal model.")
  }
  par_spec <- object$family_args$parallel %||% FALSE
  is_prop <- isTRUE(par_spec)
  if (!is_prop && !inherits(par_spec, "formula")) {
    return(structure(list(status = "nonparallel_model", test = NULL,
                          note = "The fitted cumulative model is already non-proportional; no nested proportional-odds LRT was requested."),
                     class = "agri_parallel_check"))
  }
  if (inherits(par_spec, "formula")) {
    return(structure(list(status = "partial_proportional_model", test = NULL,
                          note = "A partial proportional-odds constraint formula is already in use. Compare scientifically nested constraint structures explicitly."),
                     class = "agri_parallel_check"))
  }
  if (!isTRUE(refit_nonparallel)) {
    return(structure(list(status = "proportional_model", test = NULL,
                          note = "Set refit_nonparallel = TRUE to compare against the nested non-parallel cumulative model."),
                     class = "agri_parallel_check"))
  }
  alt <- try(agri_model(data = object$data, formula = object$formula,
                        family = "vgam_cumulative", engine = "VGAM",
                        family_args = modifyList(object$family_args, list(parallel = FALSE)),
                        engine_args = object$engine_args), silent = TRUE)
  if (inherits(alt, "try-error")) .agri_abort("The non-parallel VGAM comparison model could not be fitted.")
  .require_admissible(alt, "agri_check_parallel alternative")
  ll0 <- stats::logLik(object$engine_fit); ll1 <- stats::logLik(alt$engine_fit)
  stat <- 2 * (as.numeric(ll1) - as.numeric(ll0))
  df0 <- attr(ll0, "df") %||% length(stats::coef(object$engine_fit))
  df1 <- attr(ll1, "df") %||% length(stats::coef(alt$engine_fit))
  ddf <- as.numeric(df1 - df0)
  p <- if (is.finite(stat) && is.finite(ddf) && ddf > 0) stats::pchisq(stat, df = ddf, lower.tail = FALSE) else NA_real_
  tab <- data.frame(statistic = stat, df = ddf, p.value = p)
  structure(list(status = "tested", test = tab, proportional = object,
                 nonparallel = alt,
                 note = "Likelihood-ratio comparison of proportional versus non-parallel cumulative models; inspect convergence and sparse categories before interpretation."),
            class = "agri_parallel_check")
}

#' Refit an agriGLMflow model with modified settings
#' @export
agri_refit <- function(object, family = object$family_spec %||% object$family, engine = object$engine, formula = object$formula,
                       data = object$data, ...) {
  if (!inherits(object, "agri_model")) .agri_abort("'object' must be an agri_model.")
  if (!identical(data, object$data) && (!is.null(object$censoring) ||
      any(c("weights", "offset", "subset") %in% names(object$engine_args)))) {
    .agri_abort("Refitting changed data with row-dependent censoring declaration, weights, offset or subset requires an explicit new model fit (declare censoring again on the new data).")
  }
  des <- object$design
  if (!is.null(des)) des$data <- data
  resp <- object$response
  if (length(resp$name) && all(resp$name %in% names(data))) {
    resp <- agri_response(data, response = resp$name, denominator = resp$denominator,
                          process = resp$type, lower = unname(resp$bounds["lower"]), upper = unname(resp$bounds["upper"]))
  }
  engine_args <- object$engine_args
  # The row-aligned censoring declaration travels with the refit (same data
  # only, guarded above) unless the caller explicitly replaces or drops it
  # through engine_args, e.g. engine_args = list(censoring = NULL) when
  # refitting as an uncensored family.
  if (!is.null(object$censoring)) engine_args$censoring <- object$censoring
  args <- list(data = data, response = resp, design = des, formula = formula,
               family = family, engine = engine, link = object$link,
               ziformula = object$ziformula, dispformula = object$dispformula,
               family_args = object$family_args, engine_args = engine_args,
               additive = isTRUE(object$additive))
  dots <- list(...)
  if (!is.null(object$censoring) && "engine_args" %in% names(dots) &&
      !"censoring" %in% names(dots$engine_args)) {
    dots$engine_args$censoring <- object$censoring
  }
  for (nm in names(dots)) args[nm] <- dots[nm]
  do.call(agri_model, args)
}

#' Fit sensitivity alternatives to a model
#' @export
agri_sensitivity <- function(object, families = NULL, deep = FALSE, ...) {
  if (!inherits(object, "agri_model")) .agri_abort("'object' must be an agri_model.")
  if (is.null(families)) {
    families <- agri_family_candidates(object$response, object$design, tier = 2L)
    families <- setdiff(families, object$family)
  }
  scan <- agri_family_scan(object$data, object$response, object$design,
                           candidates = families, fit = TRUE, deep = deep,
                           formula = object$formula, ...)
  scan
}
