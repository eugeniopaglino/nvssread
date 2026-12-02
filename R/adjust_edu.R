#' Build format-specific lookup mapping (.edu_rev, sex, edu5) to Rostron ratios
#' @keywords internal
build_edu_ratio_map <- function() {
  ratios <- nvss_edu_ratios()
  
  # 1989 year-based format: full 5-level classification ratios (Rostron 2010, p. 5 & Table 4)
  r89 <- ratios[scheme == "5level", .(
    .edu_rev = "1989",
    sex      = sex,
    edu      = edu_level,
    ratio    = ratio
  )]
  
  # 2003 degree-based format: 3-level classification ratios (<HS, HS, >HS applied
  # uniformly to Some college, Bachelor's degree, and Graduate degree)
  r03_base <- ratios[scheme == "3level"]
  r03_lt_hs <- r03_base[edu_level %chin% c("Less than high school", "High school graduate"), .(
    .edu_rev = "2003",
    sex      = sex,
    edu      = edu_level,
    ratio    = ratio
  )]
  r03_gt_hs <- r03_base[edu_level == "More than high school", .(
    .edu_rev = "2003",
    sex      = rep(sex, each = 3L),
    edu      = rep(c("Some college", "Bachelor's degree", "Graduate degree"), times = .N),
    ratio    = rep(ratio, each = 3L)
  )]
  
  data.table::rbindlist(list(r89, r03_lt_hs, r03_gt_hs), use.names = TRUE)
}

#' Adjust 5-level education death counts for misclassification (Rostron 2010)
#'
#' Multiplies death counts by sex- and certificate-format-specific
#' classification ratios from Rostron et al. (2010), Table 4, then proportionally
#' rescales adjustable rows within each non-education stratum so stratum death
#' totals are strictly conserved.
#'
#' @param tbl Aggregated \code{data.table} containing \code{tab_vars} (including
#'   5-level \code{"edu"}, \code{"sex"}, and \code{".edu_rev"}) and \code{nDx}.
#' @param tab_vars Character vector of all grouping columns in \code{tbl}.
#' @return Adjusted \code{data.table} with identical columns and conserved
#'   stratum totals.
#' @keywords internal
adjust_edu_counts <- function(tbl, tab_vars) {
  if (nrow(tbl) == 0L) return(tbl)
  
  ratio_map    <- build_edu_ratio_map()
  stratum_vars <- setdiff(tab_vars, "edu")
  
  out <- data.table::copy(tbl)
  total_before <- sum(out$nDx)
  
  out[, .edu_ratio := NA_real_]
  out[ratio_map, on = c(".edu_rev", "sex", "edu"), .edu_ratio := i.ratio]
  
  out[, .is_adj := !is.na(.edu_ratio)]
  out[, .nDx_adj := data.table::fifelse(.is_adj, nDx * .edu_ratio, nDx)]
  
  # Conserve total deaths within each non-education stratum (among adjustable rows;
  # any NA-education or NA-sex rows when redistribute = FALSE remain untouched)
  if (length(stratum_vars) > 0L) {
    out[.is_adj == TRUE, `:=`(
      .raw_sum = sum(nDx),
      .adj_sum = sum(.nDx_adj)
    ), by = stratum_vars]
  } else {
    out[.is_adj == TRUE, `:=`(
      .raw_sum = sum(nDx),
      .adj_sum = sum(.nDx_adj)
    )]
  }
  
  out[.is_adj == TRUE, nDx := data.table::fifelse(
    .adj_sum > 0,
    .nDx_adj * (.raw_sum / .adj_sum),
    nDx
  )]
  
  out[, c(".edu_ratio", ".is_adj", ".nDx_adj", ".raw_sum", ".adj_sum") := NULL]
  total_after <- sum(out$nDx)
  
  if (abs(total_before - total_after) > 1e-6) {
    warning(
      sprintf(
        "Death total changed during education adjustment (before: %.2f, after: %.2f).",
        total_before, total_after
      ),
      call. = FALSE
    )
  }
  
  out
}
