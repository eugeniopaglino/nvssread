#' @importFrom data.table %between% %chin% := CJ copy data.table fcase fifelse
#'   fwrite is.data.table rbindlist set setDT setcolorder setnames setorderv
#' @importFrom utils globalVariables
NULL

utils::globalVariables(c(
  ".", ".D", ".I", ".N", ".adj_sum", ".age_ord", ".dummy", ".edu_ord",
  ".edu_ratio", ".edu_rev", ".has_ref", ".is_adj", ".miss_id", ".nDx_adj",
  ".nDx_miss", ".nDx_ref", ".raw_sum", ".w", "FIPS_code", "age",
  "birth_place", "cod", "county_FIPS", "county_residence", "edu",
  "edu_level", "harmonized_FIPS", "harmonized_county_FIPS",
  "harmonized_state_FIPS", "i.ratio", "month", "nDx", "n_known",
  "n_occ_25plus", "nativity", "pct_complete", "race_eth", "ratio",
  "scheme", "sex", "state_FIPS", "state_abb", "state_occ_FIPS",
  "state_occurrence", "state_res_FIPS", "state_residence", "ucod", "year"
))
