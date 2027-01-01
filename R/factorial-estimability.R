# Map pairwise rows through level identities. Never split contrast text.
.cld_pair_ledger <- function(lv, n, usable, fid, focal, status, final, probe) {
  pairs <- utils::combn(seq_along(lv), 2L)
  a <- pairs[1L, ]; b <- pairs[2L, ]
  ans <- data.frame(family_id = fid, focal = focal, level_1 = lv[a], level_2 = lv[b],
    observed_1 = n[a], observed_2 = n[b], mean_usable_1 = usable[a], mean_usable_2 = usable[b],
    pair_status = "unavailable", p.value = NA_real_, p.value.exploratory = NA_real_,
    reason = "No certified contrast result.", stringsAsFactors = FALSE)
  lookup <- function(tt, i) {
    if (is.null(tt) || inherits(tt, "error")) return(NA_integer_)
    k <- which((tt$level_1 == lv[a[i]] & tt$level_2 == lv[b[i]]) |
               (tt$level_2 == lv[a[i]] & tt$level_1 == lv[b[i]]))
    if (length(k) == 1L) k else NA_integer_
  }
  valid_p <- function(p) length(p) == 1L && is.finite(p) && p >= 0 && p <= 1
  for (i in seq_len(nrow(ans))) {
    if (n[a[i]] == 0L || n[b[i]] == 0L) {
      ans$pair_status[i] <- "empty_cell"
      ans$reason[i] <- "At least one cell has no observed positive-weight rows."
      next
    }
    if (status == "computed") {
      k <- lookup(final, i)
      if (!is.na(k) && valid_p(final$p.value[k])) {
        ans$p.value[i] <- final$p.value[k]
        ans$pair_status[i] <- "computed"
        ans$reason[i] <- "Complete planned family; requested adjustment applied."
      }
    } else {
      k <- lookup(probe, i)
      if (!is.na(k) && valid_p(probe$p.value[k])) {
        ans$p.value.exploratory[i] <- probe$p.value[k]
        ans$pair_status[i] <- "exploratory_only"
        ans$reason[i] <- "Backend returned an unadjusted contrast; complete family withheld."
      } else if (!is.na(k)) {
        ans$pair_status[i] <- "not_estimable_or_invalid"
        ans$reason[i] <- "Backend did not return a finite valid P value."
      } else if (inherits(probe, "error")) ans$reason[i] <- conditionMessage(probe)
    }
  }
  ans
}
