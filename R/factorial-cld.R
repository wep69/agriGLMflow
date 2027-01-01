# Compact displays from complete families of pairwise hypotheses.
# Use contrast coefficients, not labels that may contain punctuation.
.cld_alphabet <- function(i) {
  switch(as.character(i),
    `1` = c(letters, paste0(letters, letters), "."),
    `2` = c(LETTERS, paste0(LETTERS, LETTERS), "."),
    `3` = c(intToUtf8(c(945:961, 963:969), multiple = TRUE),
            paste0("\u03B1", seq_len(28L)), "."))
}

.cld_from_pairs <- function(lev, left, right, p, alpha, alphabet, order = seq_along(lev), details = FALSE) {
  k <- length(lev)
  if (k < 2L || anyDuplicated(lev) || length(p) != choose(k, 2) ||
      length(left) != length(p) || length(right) != length(p) ||
      anyNA(c(left, right)) || any(!c(left, right) %in% seq_len(k)) ||
      any(left == right) || any(!is.finite(p) | p < 0 | p > 1))
    .agri_abort("A complete estimable family of pairwise tests is required.")
  if (!is.numeric(order) || length(order) != k || anyNA(order) || !setequal(order, seq_len(k)) || anyDuplicated(order))
    .agri_abort("Invalid compact-letter presentation order.")
  seen <- matrix(FALSE, k, k)
  reject <- matrix(FALSE, k, k, dimnames = list(lev, lev))
  for (j in seq_along(p)) {
    a <- left[j]; b <- right[j]
    if (seen[a, b]) .agri_abort("Duplicate pair in compact-letter family.")
    seen[a, b] <- seen[b, a] <- TRUE
    reject[a, b] <- reject[b, a] <- p[j] < alpha
  }
  if (!all(seen[upper.tri(seen)])) .agri_abort("Incomplete pairwise family.")
  # Reorder for presentation only. The highest displayed estimate receives
  # the first available symbol; the pairwise decisions do not change.
  ans <- multcompView::multcompLetters(reject[order, order, drop = FALSE], Letters = alphabet)
  L <- ans$LetterMatrix[lev, , drop = FALSE]
  shared <- tcrossprod(L * 1L) > 0
  if (!all(shared == !reject)) .agri_abort("Compact-letter consistency check failed.")
  # A token may contain multiple characters. Never interpret its individual
  # characters as groups; retain the logical membership matrix as evidence.
  tokens <- colnames(L)
  sep <- if (any(nchar(tokens, type = "chars") > 1L)) "|" else ""
  labels <- vapply(seq_len(nrow(L)), function(i) paste(tokens[L[i, ]], collapse = sep), character(1))
  if (details) return(list(letters = labels, membership = L, separator = sep))
  labels
}

.cld_pair_table <- function(em, focal, lev, adjust) {
  ct <- emmeans::contrast(em, method = "pairwise", by = NULL, adjust = adjust)
  raw <- summary(ct, type = "link", infer = c(FALSE, TRUE), adjust = adjust,
                 null = 0, side = "two-sided", delta = 0, cross.adjust = "none")
  tt <- as.data.frame(raw)
  actual <- attr(raw, "adjust")
  if (length(actual) != 1L || is.na(actual) || !(identical(tolower(actual), tolower(adjust)) ||
        (adjust == "BH" && tolower(actual) == "fdr") ||
        (nrow(tt) == 1L && tolower(actual) == "none")))
    .agri_abort("The backend did not confirm the requested multiplicity adjustment.")
  cf <- stats::coef(ct)
  cols <- grep("^c\\.[0-9]+$", names(cf), value = TRUE)
  cols <- cols[order(as.integer(sub("^c\\.", "", cols)))]
  if (!focal %in% names(cf) || !"p.value" %in% names(tt) ||
      length(cols) != nrow(tt) || nrow(cf) != length(lev) ||
      anyDuplicated(as.character(cf[[focal]])) ||
      !setequal(as.character(cf[[focal]]), lev) ||
      !identical(as.character(tt$contrast), as.character(methods::slot(ct, "grid")$contrast)))
    .agri_abort("Cannot certify the correspondence between pairwise coefficients and tests.")
  M <- as.matrix(cf[match(lev, as.character(cf[[focal]])), cols, drop = FALSE])
  if (any(!is.finite(M)) || any(colSums(abs(M - round(M)) > 1e-8) > 0L) ||
      any(colSums(M == 1) != 1L | colSums(M == -1) != 1L | colSums(M != 0) != 2L))
    .agri_abort("Contrast coefficients are not ordinary pairwise differences.")
  left <- max.col(t(M), ties.method = "first")
  right <- max.col(t(-M), ties.method = "first")
  tt$level_1 <- lev[left]; tt$level_2 <- lev[right]
  list(tests = tt, adjust = if (nrow(tt) == 1L && tolower(actual) == "none") adjust else actual)  # singleton family: emmeans reports "none"; requested adjustment is the declared one
}

.cld_order <- function(estimates, lv, declared) {
  order(-estimates, match(lv, declared), method = "radix")
}

.cld_pairs <- function(em, focal, lev, adjust, alpha, alphabet, estimates, declared = lev) {
  ans <- .cld_pair_table(em, focal, lev, adjust)
  tt <- ans$tests
  display <- .cld_from_pairs(lev, match(tt$level_1, lev), match(tt$level_2, lev),
    tt$p.value, alpha, alphabet, .cld_order(estimates, lev, declared), details = TRUE)
  c(ans, display)
}

#' Compact-letter displays for explicit factorial simple effects
#'
#' @param object Fitted agri_model.
#' @param factors Ordered character vector of one to three treatment factors.
#' @param focal Factors to compare; by default all specified factors.
#' @param adjust Pairwise adjustment within each focal-factor stratum.
#' @param alpha Significance threshold for letters.
#' @param scale Display scale; tests remain on the backend reference-grid scale.
#' @param level Pointwise confidence level for means.
#' @param language Language for interpretation notes.
#' @param ... Named reference-grid options: at, weights, cov.reduce, offset,
#'   lmer.df, pbkrtest.limit and lmerTest.limit.
#' @param scope Adjustment within each family (default) or jointly across all
#'   explicitly requested pairs. Global scope accepts Holm, Bonferroni, BH or BY.
#' @return Data frame of means, separate letter columns, and attributes
#'   containing pairwise tests, family statuses, a complete planned-pair ledger,
#'   logical letter-membership matrices and inference provenance.
#' @export
agri_factorial_cld <- function(object, factors, focal = factors, adjust = "tukey",
                               alpha = 0.05, scale = c("response", "link"),
                               level = 0.95, language = c("en", "pt"), ..., scope = c("family", "global")) {
  .require_admissible(object, "agri_factorial_cld")
  scale <- match.arg(scale); language <- match.arg(language); scope <- match.arg(scope)
  if (!object$engine %in% c("stats", "brglm2", "glmmTMB", "lme4", "betareg"))
    .agri_abort("Compact letters are not enabled for this engine or categorical/distributional estimand. Use explicit contrasts instead.")
  .require_pkg("emmeans", "factorial compact-letter display")
  .require_pkg("multcompView", "factorial compact-letter display")
  if (!is.character(factors) || !length(factors) || length(factors) > 3L ||
      anyNA(factors) || anyDuplicated(factors) || any(!nzchar(factors)) ||
      !is.character(focal) || !length(focal) || anyNA(focal) || anyDuplicated(focal) ||
      !all(focal %in% factors)) .agri_abort("Specify one to three distinct factors and a nonempty subset of focal factors.")
  if (!is.numeric(alpha) || length(alpha) != 1L || !is.finite(alpha) || alpha <= 0 || alpha >= 1 ||
      !is.numeric(level) || length(level) != 1L || !is.finite(level) || level <= 0 || level >= 1)
    .agri_abort("Alpha and confidence level must be strictly between zero and one.")
  allowed <- c("tukey", "holm", "bonferroni", "sidak", "none", "BH", "BY")
  if (!is.character(adjust) || length(adjust) != 1L || is.na(adjust) || !adjust %in% allowed)
    .agri_abort("Choose tukey, holm, bonferroni, sidak, none, BH or BY for complete pairwise families.")
  if (scope == "global" && !adjust %in% c("holm", "bonferroni", "BH", "BY"))
    .agri_abort("Global scope requires holm, bonferroni, BH or BY; Tukey is not valid for pooled simple-effect sets.")
  dots <- list(...)
  if (length(dots) && (is.null(names(dots)) || anyDuplicated(names(dots)) ||
      !all(names(dots) %in% c("at", "weights", "cov.reduce", "offset", "lmer.df", "pbkrtest.limit", "lmerTest.limit"))))
    .agri_abort("Unsupported reference-grid option; regridding, custom transformations and test overrides are not permitted for compact letters.")
  if (any(unique(c(factors, object$design$treatment, object$design$blocking, object$design$experimental_units)) %in% names(dots$at))) .agri_abort("Do not restrict treatment levels, blocks or plots with at; compare complete factorial families.")
  if (any(factors %in% c("family_id", "focal", "n_means", "n_pairs", "status", "reason", "adjustment", "contrast", "level_1", "level_2", "p.value.raw", "adjustment_scope", "min_blocks", "min_whole_plots", "min_subplots")))
    .agri_abort("Treatment names collide with reserved family metadata columns.")
  .assert_columns(object$data, factors, "factorial letters")
  if (any(!vapply(object$data[factors], is.factor, logical(1))))
    .agri_abort("Compact letters require categorical treatment columns stored as factors.")
  declared <- object$design$treatment
  if (length(declared) && !all(factors %in% declared))
    .agri_abort("All requested factors must be declared treatment factors.")
  mf <- tryCatch(stats::model.frame(object$engine_fit), error = function(e) NULL)
  if (is.null(mf) || !all(factors %in% names(mf)))
    .agri_abort("Cannot verify observed factorial cells from the fitted model frame.")
  if (!all(factors %in% all.vars(object$formula[[3L]])))
    .agri_abort("All requested factors must occur in the fitted predictor.")
  if (is.null(dots$weights)) dots$weights <- "equal"
  args <- c(list(object = object$engine_fit, specs = factors), dots)
  if (object$engine == "glmmTMB") args$component <- "cond"
  em <- do.call(emmeans::emmeans, args)
  if (!inherits(em, "emmGrid")) .agri_abort("The backend did not return a single reference grid.")
  raw <- summary(em, type = scale, infer = c(TRUE, FALSE), level = level, adjust = "none")
  out <- as.data.frame(raw)
  grid <- methods::slot(em, "grid")
  if (!all(factors %in% names(out)) || !all(factors %in% names(grid)) ||
      nrow(grid) != nrow(out) ||
      !all(vapply(factors, function(f) identical(as.character(out[[f]]), as.character(grid[[f]])), logical(1))) ||
      anyDuplicated(out[factors]))
    .agri_abort("Expected exactly one scalar estimate per factorial cell.")
  reserved <- c(".cld", ".cld_lower", ".cld_upper", ".cld_greek", ".cell_n", ".cell_status")
  if (any(reserved %in% names(out))) .agri_abort("A reference-grid column collides with reserved output names.")
  lev <- lapply(object$data[factors], levels)
  if (any(vapply(lev, length, integer(1)) < 2L) ||
      !all(vapply(factors, function(f) setequal(as.character(out[[f]]), lev[[f]]), logical(1))) ||
      nrow(out) != prod(lengths(lev)))
    .agri_abort("The backend grid does not retain all declared factorial levels and cells.")
  hierarchy <- .cld_design_frame(object, mf, factors)
  # Count only model-frame rows with positive prior weights where available.
  w <- stats::model.weights(mf)
  if (!is.null(w)) mf <- mf[is.finite(w) & w > 0, , drop = FALSE]
  cell_rows <- lapply(seq_len(nrow(out)), function(i) {
    same <- rep(TRUE, nrow(mf))
    for (f in factors) same <- same & as.character(mf[[f]]) == as.character(out[[f]][i])
    which(same %in% TRUE)
  })
  n <- lengths(cell_rows)
  replication <- .cld_replication(mf, cell_rows, hierarchy)
  for (nm in names(replication)) {
    if (nm %in% names(out)) .agri_abort("Reserved replication metadata name in reference grid.")
    out[[nm]] <- replication[[nm]]
  }
  # The emmeans summary declares the estimate column, including back-transformed names.
  est <- attr(raw, "estName")
  if (length(est) != 1L || !est %in% names(out) || !"SE" %in% names(out))
    .agri_abort("Cannot identify scalar estimates and standard errors.")
  usable <- n > 0L & is.finite(out[[est]]) & is.finite(out$SE) & out$SE >= 0
  out$.cell_n <- n
  out$.cell_status <- ifelse(n == 0L, "empty", ifelse(usable, "estimable", "not_estimable"))
  if (length(unique(n)) > 1L) .agri_warn("Unequal observed cell counts; inspect reference-grid weights and estimability.")
  clcols <- c(".cld_lower", ".cld_upper", ".cld_greek")[seq_along(factors)]
  for (col in clcols) out[[col]] <- NA_character_
  family_rows <- list(); tests <- list(); family_indices <- list(); membership <- list(); id <- 0L
  for (f in focal) {
    others <- setdiff(factors, f)
    groups <- if (length(others)) split(seq_len(nrow(out)), do.call(interaction, c(unname(lapply(out[others], function(x) match(x, unique(x)))), list(drop = TRUE, lex.order = TRUE)))) else list(all = seq_len(nrow(out)))
    for (idx in groups) {
      id <- id + 1L
      ii <- match(f, factors)
      fr <- data.frame(family_id = id, focal = f, n_means = length(idx), n_pairs = choose(length(idx), 2),
                       status = "computed", reason = "", adjustment = NA_character_, stringsAsFactors = FALSE)
      family_indices[[id]] <- idx
      fr$adjustment_scope <- scope
      for (nm in names(replication)) fr[[sub("^\\.cell_", "min_", nm)]] <- min(out[[nm]][idx])
      for (v in factors) fr[[v]] <- if (v == f) NA_character_ else as.character(out[[v]][idx[1L]])
      if (!all(usable[idx])) {
        fr$status <- "blocked"; fr$reason <- "Empty or nonestimable cell; complete family withheld."
      } else {
        ans <- tryCatch(.cld_pairs(em[idx], f, as.character(out[[f]][idx]), if (scope == "global") "none" else adjust, alpha,
                                   .cld_alphabet(ii), out[[est]][idx], lev[[f]]), error = function(e) e)
        if (inherits(ans, "error")) {
          fr$status <- "failed"; fr$reason <- conditionMessage(ans)
        } else {
          if (scope == "family") {
            out[[clcols[ii]]][idx] <- ans$letters
            membership[[as.character(id)]] <- list(matrix = ans$membership, separator = ans$separator)
          }
          fr$adjustment <- ans$adjust
          tt <- ans$tests
          tt$family_id <- id; tt$focal <- f
          tests[[length(tests) + 1L]] <- tt
        }
      }
      family_rows[[id]] <- fr
    }
  }
  families <- do.call(rbind, family_rows)
  if (scope == "global") {
    pooled <- .cld_global_adjust(tests, families, adjust)
    families <- pooled$families; tests <- pooled$tests
    if (all(families$status == "computed")) {
      for (j in seq_len(nrow(families))) {
        idx <- family_indices[[j]]; f <- families$focal[j]; ii <- match(f, factors)
        lv <- as.character(out[[f]][idx]); tt <- tests[[j]]
        display <- .cld_from_pairs(lv, match(tt$level_1, lv), match(tt$level_2, lv),
          tt$p.value, alpha, .cld_alphabet(ii), .cld_order(out[[est]][idx], lv, lev[[f]]), details = TRUE)
        out[[clcols[ii]]][idx] <- display$letters
        membership[[as.character(families$family_id[j])]] <- list(matrix = display$membership, separator = display$separator)
      }
    }
  }
  # Keep all planned pairs in an independent ledger. Raw exploratory tests
  # never enter the adjusted family or produce partial compact letters.
  ledger <- lapply(seq_len(nrow(families)), function(j) {
    idx <- family_indices[[j]]; f <- families$focal[j]; fid <- families$family_id[j]
    lv <- as.character(out[[f]][idx])
    hits <- Filter(function(tt) nrow(tt) > 0L && all(tt$family_id == fid), tests)
    final <- if (length(hits) == 1L) hits[[1L]] else NULL
    probe <- if (families$status[j] != "computed") tryCatch(
      .cld_pair_table(em[idx], f, lv, "none")$tests, error = function(e) e) else NULL
    .cld_pair_ledger(lv, n[idx], usable[idx], fid, f, families$status[j], final, probe)
  })
  ledger <- do.call(rbind, ledger)
  if (nrow(ledger) != sum(families$n_pairs) ||
      any(ledger$pair_status[ledger$family_id %in% families$family_id[families$status == "computed"]] != "computed"))
    .agri_abort("Pair ledger is inconsistent with the planned families.")
  if (any(families$status != "computed")) .agri_warn("Some comparison families have no letters; inspect agri_cld_families.")
  active <- clcols[match(focal, factors)]
  out$.cld <- apply(out[active], 1L, function(z) if (anyNA(z)) NA_character_ else paste(z, collapse = " "))
  contract <- .inference_contract(object, "factorial_cld", factors, scale, adjust, raw, em, dots = dots, confidence_level = level)
  contract$test_scale <- "backend reference-grid scale; no response regridding"
  contract$adjustment_reported <- unique(stats::na.omit(families$adjustment))
  contract$alpha <- alpha
  contract$method <- "pairwise two-sided equality tests"
  contract$confidence_level <- level
  contract$test_columns <- "p.value"
  contract$averaging <- .inference_text(dots$weights)
  contract$estimand_component <- if (object$engine == "glmmTMB") "conditional component (not unconditional zero-inflated mean)" else contract$estimand_component
  contract$backend_annotations <- unique(c(contract$backend_annotations, "Mean intervals are pointwise.",
    if (scope == "family") "No across-family multiplicity control." else "Joint adjustment across all planned pairwise tests; not across responses."))
  contract$family_sizes <- families
  contract$family_scope <- if (scope == "family") "separate pairwise families, one focal factor within each combination of remaining specified factors; no across-family control" else "global adjustment across all explicitly requested pairwise families"
  contract$design <- hierarchy
  contract$planned_pairs <- sum(families$n_pairs)
  contract$pair_ledger_note <- "Unadjusted exploratory P values in blocked families are audit only; empty-cell pairs are suppressed."
  contract$letter_encoding <- "Use logical membership matrices; multi-character tokens are separated by |. Ties follow declared factor levels."
  contract$pair_status_counts <- table(ledger$pair_status)
  contract$adjustment_scope <- scope
  contract$test_df <- unique(unlist(lapply(tests, function(z) z$df)))
  contract$interval_note <- "Pointwise mean intervals; letters use adjusted pairwise tests, not overlap of mean intervals."
  contract$letter_legend <- .piepho_legend(alpha, adjust, language)
  contract$notes <- c(contract$letter_legend,
    if (language == "pt") c(
      "Cada alfabeto compara um fator dentro da combinacao dos outros; nao comparar letras entre familias.",
      "A escala de apresentacao pode diferir da escala dos testes. IC das medias sao pontuais.") else c(
      "Each alphabet compares one factor within the remaining factor combination; do not compare letters across families.",
      "Display and test scales may differ. Mean confidence intervals are pointwise."))
  contract$notes <- c(contract$notes, if (language == "pt") {
    if (scope == "global") "Ajuste conjunto dos pares planejados nesta resposta; nao inclui outras respostas." else "Ajuste separado por familia de comparacoes."
  } else if (scope == "global") "Joint adjustment of planned pairs for this response only." else "Separate adjustment within each family.")
  if (length(replication) && any(vapply(replication, function(z) any(z < 5L), logical(1)))) {
    .agri_warn("Some cells have fewer than five recorded blocks or plot identifiers; asymptotic inference may be unreliable.")
    contract$backend_annotations <- c(contract$backend_annotations, "Few recorded blocks or plots; threshold is descriptive, not a calibration guarantee.")
  }
  contract$estimand <- .estimand_contract(
    object, "factorial_cld", target = "reference_grid", scale = scale,
    averaging = .inference_text(dots$weights),
    comparison_family = contract$family_scope, language = language)
  attr(out, "agri_inference") <- contract
  attr(out, "agri_cld_families") <- families
  attr(out, "agri_cld_tests") <- tests
  attr(out, "agri_cld_pair_ledger") <- ledger
  attr(out, "agri_cld_membership") <- membership
  attr(out, "agri_cld_alphabets") <- stats::setNames(clcols, factors)
  audit <- .inference_audit(contract)
  audit <- .audit_add(audit, "cld design", hierarchy$design, .inference_text(hierarchy$random_terms))
  audit <- .audit_add(audit, "cld planned pairs", as.character(contract$planned_pairs), scope)
  for (i in seq_len(nrow(families))) audit <- .audit_add(audit, paste("cld family", i), families$status[i], families$reason[i])
  attr(out, "agri_audit") <- audit
  out
}
