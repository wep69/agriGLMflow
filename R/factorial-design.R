# Validate fitted hierarchy without changing its covariance or refitting.
.cld_design_frame <- function(object, mf, factors) {
  d <- object$design
  ans <- list(design = d$design %||% "formula_only", random_terms = d$random_terms,
              fixed_blocks = .fixed_block_terms(d), identifiers = list(),
              row_count = nrow(mf), covariance = "original fitted model",
              hierarchy_check = "not applicable or not implemented")
  if (is.null(d)) return(ans)
  hierarchical <- d$design %in% c("split_plot", "split_split")
  if (hierarchical && !setequal(factors, d$treatment))
    .agri_abort("For hierarchical plots specify all declared treatment factors; use focal to select comparisons.")
  if (hierarchical || (d$design %in% c("rcbd", "factorial", "latin_square") && length(d$blocking))) {
    ids <- unique(c(d$blocking, if (hierarchical) d$experimental_units))
    if (!all(ids %in% names(mf)) || anyNA(mf[ids]) ||
        !identical(rownames(mf), rownames(object$data)))
      .agri_abort("Cannot certify the fitted rows and declared plot or block identifiers.")
    if (!all(vapply(ids, function(v) identical(as.character(mf[[v]]),
        as.character(object$data[[v]])), logical(1))))
      .agri_abort("Fitted plot or block identifiers differ from the declared analysis data.")
    f <- if (object$engine == "glmmTMB") stats::formula(object$engine_fit, component = "cond") else stats::formula(object$engine_fit)
    .check_random_terms(d, f)
    .check_fixed_blocks(d, f, object$data)
    ans$hierarchy_check <- "fitted formula and row identifiers checked"
    if (length(d$blocking)) ans$identifiers$.cell_blocks <- d$blocking
    if (hierarchical) {
      r <- d$roles
      ans$identifiers$.cell_whole_plots <- c(r$block, r$whole_plot_id)
      if (d$design == "split_split") ans$identifiers$.cell_subplots <- c(r$block, r$whole_plot_id, r$subplot_id)
    }
  }
  ans
}

.cld_replication <- function(mf, cell_rows, hierarchy) {
  # Distinct tuples, not concatenated labels: IDs may repeat across parents.
  lapply(hierarchy$identifiers, function(ids) vapply(cell_rows, function(i) {
    nrow(unique(mf[i, ids, drop = FALSE]))
  }, integer(1)))
}

.cld_global_adjust <- function(tests, families, adjust) {
  if (any(families$status != "computed") || length(tests) != nrow(families)) {
    families$reason[families$status == "computed"] <- "Global family incomplete; adjusted inference withheld."
    families$status[families$status == "computed"] <- "blocked"
    families$adjustment <- NA_character_
    tests <- lapply(tests, function(tt) {
      tt$p.value.raw <- tt$p.value; tt$p.value <- NA_real_; tt
    })
    return(list(tests = tests, families = families))
  }
  raw <- unlist(lapply(tests, function(tt) tt$p.value), use.names = FALSE)
  if (length(raw) != sum(families$n_pairs) || any(!is.finite(raw) | raw < 0 | raw > 1))
    .agri_abort("Cannot certify complete global pairwise family.")
  adj <- stats::p.adjust(raw, method = adjust)
  at <- 0L
  for (i in seq_along(tests)) {
    tt <- tests[[i]]; tt$p.value.raw <- tt$p.value
    tt$p.value <- adj[at + seq_len(nrow(tt))]
    at <- at + nrow(tt); tests[[i]] <- tt
  }
  families$adjustment <- adjust
  list(tests = tests, families = families)
}
