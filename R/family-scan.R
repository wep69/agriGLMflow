#' Screen scientifically admissible response families
#'
#' Candidate generation is based first on response support and design compatibility.
#' If fitting is requested, models are ranked only after convergence and compatibility
#' gates. Information criteria are not used to override structural incompatibility.
#' @export
agri_family_scan <- function(data, response, design = NULL, candidates = "auto",
                             tier = 1L, fit = TRUE, deep = FALSE,
                             formula = NULL, engine_args = list(), ...) {
  if (!inherits(response, "agri_response")) {
    response <- agri_response(data, response = response)
  } else {
    response <- agri_response(data, response = response$name, denominator = response$denominator,
                              process = response$type, lower = unname(response$bounds["lower"]), upper = unname(response$bounds["upper"]))
  }
  if (!is.null(design)) {
    design$data <- data
    agri_validate_design(design)
    if (is.null(formula)) formula <- agri_design_formula(design, paste(deparse(.response_lhs(response)), collapse = ""))
  }
  if (!is.null(formula)) {
    if (!inherits(formula, "formula") || length(formula) != 3L || !identical(formula[[2L]], .response_lhs(response))) .agri_abort("Formula response does not match the declared response or grouped binomial denominator.")
    .check_fixed_blocks(design, formula, data)
    .check_random_terms(design, formula)
  }
  if (identical(candidates, "auto")) {
    candidates <- agri_family_candidates(response, design = design, tier = tier)
  }
  candidates <- unique(as.character(candidates))
  if (!length(candidates)) .agri_abort("No admissible registered families were found for this response/design combination.")

  audit <- .audit_add(NULL, "family screening", paste(candidates, collapse = ", "),
                      "Candidates restricted by response support and design compatibility.")
  results <- vector("list", length(candidates))
  models <- list()
  failures <- list()

  for (i in seq_along(candidates)) {
    fam <- candidates[i]
    info <- try(agri_family_info(fam), silent = TRUE)
    if (inherits(info, "try-error")) {
      results[[i]] <- data.frame(family = fam, engine = NA_character_, status = "unregistered",
                                 converged = FALSE, AIC = NA_real_, BIC = NA_real_, logLik = NA_real_, note = "Family not registered.")
      next
    }
    support <- try(.check_family_support(response, info), silent = TRUE)
    if (inherits(support, "try-error")) {
      results[[i]] <- data.frame(family = fam, engine = info$engine[1L], status = "incompatible",
                                 converged = FALSE, AIC = NA_real_, BIC = NA_real_, logLik = NA_real_, note = as.character(support))
      next
    }
    eng <- try(.route_engine(fam, design, formula = formula), silent = TRUE)
    if (inherits(eng, "try-error")) {
      results[[i]] <- data.frame(family = fam, engine = info$engine[1L], status = "incompatible",
                                 converged = FALSE, AIC = NA_real_, BIC = NA_real_, logLik = NA_real_, note = as.character(eng))
      next
    }
    if (!is.null(formula)) {
      contract <- try(.check_engine_contract(info, eng, formula, engine_args = engine_args), silent = TRUE)
      if (inherits(contract, "try-error")) {
        results[[i]] <- data.frame(family = fam, engine = eng, status = "incompatible",
                                   converged = FALSE, AIC = NA_real_, BIC = NA_real_, logLik = NA_real_, note = as.character(contract))
        next
      }
    }
    if (!fit) {
      results[[i]] <- data.frame(family = fam, engine = eng, status = "candidate",
                                 converged = NA, AIC = NA_real_, BIC = NA_real_, logLik = NA_real_, note = info$notes[1L])
      next
    }
    pkg <- if (eng == "stats") "stats" else eng
    if (!requireNamespace(pkg, quietly = TRUE)) {
      results[[i]] <- data.frame(family = fam, engine = eng, status = "engine_unavailable",
                                 converged = FALSE, AIC = NA_real_, BIC = NA_real_, logLik = NA_real_,
                                 note = sprintf("Optional package '%s' is not installed.", pkg))
      next
    }
    m <- try(agri_model(data = data, response = response, design = design,
                        formula = formula, family = fam, engine = eng,
                        engine_args = engine_args, ...), silent = TRUE)
    if (inherits(m, "try-error")) {
      failures[[fam]] <- attr(m, "condition")
      results[[i]] <- data.frame(family = fam, engine = eng, status = "fit_failed",
                                 converged = FALSE, AIC = NA_real_, BIC = NA_real_, logLik = NA_real_, note = as.character(m))
      next
    }
    dg <- try(agri_diagnose(m, simulate = isTRUE(deep)), silent = TRUE)
    ok <- .model_admissible(m)
    status <- if (ok) "admissible" else "convergence_warning"
    if (inherits(dg, "try-error")) status <- "diagnostic_unavailable"
    else if (identical(dg$overall, "problem")) status <- "diagnostic_problem"
    results[[i]] <- data.frame(
      family = fam, engine = eng, status = status, converged = ok,
      AIC = .safe_AIC(m$engine_fit), BIC = .safe_BIC(m$engine_fit),
      logLik = .safe_logLik(m$engine_fit), note = paste(c(info$notes[1L], m$convergence$messages), collapse = " "), stringsAsFactors = FALSE
    )
    models[[fam]] <- m
  }

  tab <- do.call(rbind, results)
  rownames(tab) <- NULL
  eligible <- tab$status == "admissible"
  tab$delta_AIC <- NA_real_
  tab$role <- "rejected_or_unavailable"
  # AIC is displayed as a raw model metric only. Cross-engine likelihood
  # comparability has not been established here.
  tab$role[eligible] <- "recommended"
  tab$role[tab$status == "candidate"] <- "candidate"
  recommended <- tab$family[eligible | tab$status == "candidate"]
  out <- list(
    response = response, design = design, candidates = candidates,
    table = tab, models = models, failures = failures, recommended = recommended,
    audit = .audit_add(audit, "family recommendation", paste(recommended, collapse = ", "),
                       "All candidates passing the available gates are retained. Information criteria do not choose a family.")
  )
  class(out) <- "agri_family_scan"
  out
}
