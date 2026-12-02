#' Read required columns from a single annual NVSS fixed-width file
#'
#' @param file Path to fixed-width mortality text file.
#' @param year Integer data year.
#' @param vars Character vector of requested tabulation variables.
#' @param geo_filter Geographic restriction ("residence", "occurrence", "both").
#' @param race_groups Type of race group ("detailed", "wbh", "bw").
#' @param has_icd_filter Logical. Whether an ICD inclusion filter is active.
#' @param icd_source Character scalar ("underlying" or "any").
#' @param edu_adjust Logical. Whether education misclassification adjustment is active.
#' @param edu_min_completeness Numeric scalar in \code{[0, 1]} controlling
#'   occurrence-state completeness screening when \code{"edu"} is requested.
#' @return A data.table of raw extracted fields.
#' @keywords internal
read_nvss_year <- function(file, year, vars, geo_filter = "residence",
                           race_groups = "detailed",
                           has_icd_filter = FALSE,
                           icd_source = "underlying",
                           edu_adjust = TRUE,
                           edu_min_completeness = 0.80) {
  if (!file.exists(file)) {
    stop(sprintf("NVSS file not found for year %d: %s", year, file), call. = FALSE)
  }
  
  layout <- get_nvss_layout(year)
  fields <- required_raw_fields(
    vars                 = vars,
    year                 = year,
    geo_filter           = geo_filter,
    race_groups          = race_groups,
    has_icd_filter       = has_icd_filter,
    icd_source           = icd_source,
    edu_adjust           = edu_adjust,
    edu_min_completeness = edu_min_completeness
  )
  spec <- layout[fields]
  
  starts <- vapply(spec, `[[`, integer(1L), "start")
  ends   <- vapply(spec, `[[`, integer(1L), "end")
  types  <- vapply(spec, `[[`, character(1L), "type")
  
  col_spec <- lapply(types, function(tp) {
    if (tp == "i") readr::col_integer() else readr::col_character()
  })
  names(col_spec) <- fields
  
  # Use na = character() so valid 2-letter codes are never accidentally parsed as NA
  dt <- readr::read_fwf(
    file          = file,
    col_positions = readr::fwf_positions(start = starts, end = ends, col_names = fields),
    col_types     = do.call(readr::cols, col_spec),
    na            = character(),
    trim_ws       = TRUE,
    progress      = FALSE,
    show_col_types = FALSE
  )
  
  data.table::setDT(dt)
  
  # Convert empty character strings to NA_character_
  char_cols <- fields[types == "c"]
  for (cc in char_cols) {
    data.table::set(dt, i = which(dt[[cc]] == ""), j = cc, value = NA_character_)
  }
  
  dt
}
