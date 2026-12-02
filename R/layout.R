#' Retrieve fixed-width tape positions for a given NVSS data year (1989 onwards)
#'
#' @param year Integer data year (>= 1989).
#' @return A named list of field specifications (start, end, type).
#' @keywords internal
get_nvss_layout <- function(year) {
  year <- as.integer(year)
  if (is.na(year) || year < 1989L) {
    stop("Years prior to 1989 are not supported in nvssread.", call. = FALSE)
  }
  
  # Pre-2003 layout (1989-2002):
  # - Official FIPS state/county codes live at 119-128 (occurrence 119-120,
  #   residence state 124-125, residence county 126-128).
  # - Data year is 2-digit at 1-2 in 1989-1995, and 4-digit at 115-118 in 1996-2002.
  # - Education (1989 detail, years completed 00-17, 99=NS) lives at 52-53.
  # - Record-Axis conditions live at 341-440 (20 slots x 5 bytes: pos 1-4 = code,
  #   pos 5 = Nature-of-Injury flag in 1989-1998 ICD-9, blank in 1999-2002 ICD-10).
  if (year <= 2002L) {
    yr_pos <- if (year <= 1995L) {
      list(start = 1L, end = 2L, type = "i")
    } else {
      list(start = 115L, end = 118L, type = "i")
    }
    
    layout <- list(
      year             = yr_pos,
      month            = list(start =  55L, end =  56L, type = "i"),
      state_occurrence = list(start = 119L, end = 120L, type = "c"),
      state_residence  = list(start = 124L, end = 125L, type = "c"),
      county_residence = list(start = 126L, end = 128L, type = "c"),
      birth_place      = list(start =  78L, end =  79L, type = "c"),
      resident_status  = list(start =  20L, end =  20L, type = "c"),
      edu_1989         = list(start =  52L, end =  53L, type = "c"),
      sex              = list(start =  59L, end =  59L, type = "c"),
      age_type         = list(start =  64L, end =  64L, type = "i"),
      age_val          = list(start =  65L, end =  66L, type = "i"),
      ucod             = list(start = 142L, end = 145L, type = "c"),
      race_detail      = list(start =  60L, end =  61L, type = "c"),
      hispanic_origin  = list(start =  80L, end =  81L, type = "i")
    )
    
    ra_starts <- seq.int(341L, by = 5L, length.out = 20L)
    for (k in seq_len(20L)) {
      layout[[sprintf("ra_%02d", k)]] <- list(
        start = ra_starts[[k]],
        end   = ra_starts[[k]] + 3L,
        type  = "c"
      )
      if (year <= 1998L) {
        layout[[sprintf("ra_noi_%02d", k)]] <- list(
          start = ra_starts[[k]] + 4L,
          end   = ra_starts[[k]] + 4L,
          type  = "c"
        )
      }
    }
    
    return(layout)
  }
  
  # 2003 onwards All-County Mortality Layout
  # - Education: 1989 revision at 61-62 (populated through 2017), 2003 revision
  #   at 63 (1-8, 9=unknown), reporting flag at 64 (0=1989, 1=2003, 2=no item).
  # - Record-Axis conditions live at 344-443 (20 slots x 5 bytes; pos 1-4 = ICD-10
  #   code, pos 5 = blank or maternal pregnancy-checkbox flag).
  layout <- list(
    year             = list(start = 102L, end = 105L, type = "i"),
    month            = list(start =  65L, end =  66L, type = "i"),
    state_occurrence = list(start =  21L, end =  22L, type = "c"),
    state_residence  = list(start =  29L, end =  30L, type = "c"),
    county_residence = list(start =  35L, end =  37L, type = "c"),
    birth_place      = list(start =  59L, end =  60L, type = "c"),
    resident_status  = list(start =  20L, end =  20L, type = "c"),
    edu_1989         = list(start =  61L, end =  62L, type = "c"),
    edu_2003         = list(start =  63L, end =  63L, type = "c"),
    edu_flag         = list(start =  64L, end =  64L, type = "c"),
    sex              = list(start =  69L, end =  69L, type = "c"),
    age_type         = list(start =  70L, end =  70L, type = "i"),
    age_val          = list(start =  71L, end =  73L, type = "i"),
    ucod             = list(start = 146L, end = 149L, type = "c"),
    race_detail      = list(start = 445L, end = 446L, type = "c"),
    race_rec5        = list(start = 450L, end = 450L, type = "c"),
    hispanic_origin  = list(start = 484L, end = 486L, type = "i")
  )
  
  ra_starts <- seq.int(344L, by = 5L, length.out = 20L)
  for (k in seq_len(20L)) {
    layout[[sprintf("ra_%02d", k)]] <- list(
      start = ra_starts[[k]],
      end   = ra_starts[[k]] + 3L,
      type  = "c"
    )
  }
  
  # Race Recode 40 (positions 489-490) only exists starting in 2012
  if (year >= 2012L) {
    layout$race_rec40 <- list(start = 489L, end = 490L, type = "c")
  }
  
  layout
}

#' Determine minimal raw fields needed for requested tabulation variables
#' @keywords internal
required_raw_fields <- function(vars, year, geo_filter = "residence",
                                race_groups = "detailed",
                                has_icd_filter = FALSE,
                                icd_source = "underlying",
                                edu_adjust = TRUE,
                                edu_min_completeness = 0.80) {
  fields <- c("year")
  
  if (geo_filter %in% c("residence", "both")) {
    fields <- c(fields, "state_residence", "resident_status")
  }
  if (any(c("state", "county") %in% vars)) {
    fields <- c(fields, "state_residence")
  }
  if (geo_filter %in% c("occurrence", "both")) {
    fields <- c(fields, "state_occurrence")
  }
  if ("month" %in% vars) {
    fields <- c(fields, "month")
  }
  if ("county" %in% vars) {
    fields <- c(fields, "county_residence")
  }
  if ("sex" %in% vars) {
    fields <- c(fields, "sex")
  }
  if ("age" %in% vars) {
    fields <- c(fields, "age_type", "age_val")
  }
  if ("edu" %in% vars) {
    # Education is restricted to ages 25+, so age fields are always needed
    fields <- c(fields, "age_type", "age_val", "edu_1989")
    if (year >= 2003L) {
      fields <- c(fields, "edu_2003", "edu_flag")
    }
    if (isTRUE(edu_adjust)) {
      fields <- c(fields, "sex")
    }
    if (edu_min_completeness > 0) {
      fields <- c(fields, "state_occurrence")
    }
  }
  if ("nativity" %in% vars) {
    fields <- c(fields, "birth_place")
  }
  if ("cod" %in% vars || isTRUE(has_icd_filter)) {
    fields <- c(fields, "ucod")
  }
  if (isTRUE(has_icd_filter) && identical(icd_source, "any")) {
    fields <- c(fields, sprintf("ra_%02d", 1:20))
    if (year <= 1998L) {
      fields <- c(fields, sprintf("ra_noi_%02d", 1:20))
    }
  }
  if ("race_eth" %in% vars) {
    fields <- c(fields, "race_detail")
    if (year >= 2003L) {
      fields <- c(fields, "race_rec5")
    }
    if (race_groups != "bw") {
      fields <- c(fields, "hispanic_origin")
    }
    if (year >= 2012L) {
      fields <- c(fields, "race_rec40")
    }
  }
  
  unique(fields)
}
