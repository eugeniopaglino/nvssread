test_that("clean_cod respects priority rules, ADRD, COVID-19, and external residual", {
  codes <- c(
    "X65",   # Alcohol-related suicide -> Alcohol-induced (not Suicide)
    "K703",  # Alcoholic cirrhosis -> Alcohol-induced (not Digestive)
    "G312",  # Alcohol nervous system -> Alcohol-induced (not Nervous/ADRD)
    "U071",  # COVID-19
    "G309",  # Alzheimer's -> ADRD
    "F019",  # Vascular dementia -> ADRD (not Mental)
    "G318",  # Lewy body / other specified deg -> ADRD (not Nervous)
    "G20",   # Parkinson's -> Nervous system, excl. ADRD
    "X42",   # Accidental drug poisoning -> Drug overdose
    "X60",   # Drug suicide -> Drug overdose (not Suicide)
    "X85",   # Drug homicide -> Drug overdose (not Homicide)
    "X95",   # Firearm homicide -> Homicide
    "X72",   # Firearm suicide -> Suicide
    "V435",  # Transport accident
    "W19",   # Fall -> Other external causes
    "I119",  # Hypertensive heart disease
    "I219",  # Circulatory excl. HHD
    "J189",  # Influenza and pneumonia
    "J449",  # Respiratory excl. flu/pneumonia
    "C349",  # Lung cancer
    "C509",  # Breast cancer
    "U014",  # Terrorism -> All other causes
    "   "    # Missing
  )
  
  res <- nvssread:::clean_cod(codes)
  expected <- c(
    "Alcohol-induced",
    "Alcohol-induced",
    "Alcohol-induced",
    "COVID-19",
    "ADRD",
    "ADRD",
    "ADRD",
    "Nervous system, excl. ADRD",
    "Drug overdose",
    "Drug overdose",
    "Drug overdose",
    "Homicide",
    "Suicide",
    "Transport accidents",
    "Other external causes",
    "Hypertensive heart disease",
    "Circulatory diseases, excl. Hypertensive heart disease",
    "Influenza and pneumonia",
    "Respiratory diseases excl. Influenza and pneumonia",
    "Lung cancer",
    "Breast, prostate, colorectal, and cervical cancer",
    "All other causes",
    NA_character_
  )
  
  expect_equal(res, expected)
})

test_that("clean_age handles infant units, abridged top-coding, and single-year top-coding", {
  # 2/999 = infant not stated months -> 0; 1/999 and 9/999 -> NA
  at <- c(2L, 4L, 1L, 1L, 1L, 1L, 9L)
  av <- c(999L, 5L, 3L, 84L, 92L, 999L, 999L)
  
  expect_equal(
    as.character(nvssread:::clean_age(at, av, mode = "abridged", age_top = 85L)),
    c("00-00", "00-00", "01-04", "80-84", "85+", NA, NA)
  )
  expect_equal(
    as.character(nvssread:::clean_age(at, av, mode = "abridged", age_top = 95L)),
    c("00-00", "00-00", "01-04", "80-84", "90-94", NA, NA)
  )
  expect_equal(
    as.character(nvssread:::clean_age(c(1L, 1L, 1L), c(0L, 99L, 104L), mode = "single", age_top = 100L)),
    c("0", "99", "100+")
  )
})

test_that("clean_race_eth gives Hispanic precedence, maps code 23 to NH API, and flags unknown Hispanic as NA", {
  hisp <- c(210L, 100L, 100L, 100L, 999L)
  rdet <- c("02", "01", "07", "03", "01")
  r5   <- c("2",  "1",  "4",  "3",  "1")
  r40  <- c("02", "23", "15", "03", "01")
  
  res <- nvssread:::clean_race_eth(hisp, rdet, r5, r40, year = 2022L, race_type = "single_multi")
  expect_equal(res, c("Hispanic", "NH API", "NH Multiple/Other", "NH AIAN", NA_character_))
})

test_that("redistribute_deaths strictly conserves deaths even when exact stratum has D == 0", {
  # County 001 has ONLY a missing-age death (D == 0 in county 001);
  # fallback must borrow age weights from state 01 (county 003) while keeping
  # those 10 deaths inside county 001.
  dt <- data.table::data.table(
    year        = 2020L,
    state_FIPS  = c("01", "01", "01"),
    county_FIPS = c("001", "003", "003"),
    sex         = c("Female", "Female", "Female"),
    age         = c(NA_character_, "00-00", "85+"),
    nDx         = c(10, 20, 80)
  )
  
  out <- nvssread:::redistribute_deaths(dt, tab_vars = c("year", "state_FIPS", "county_FIPS", "sex", "age"))
  
  expect_equal(sum(out$nDx), 110)
  expect_equal(sum(out[county_FIPS == "001"]$nDx), 10)
  expect_equal(out[county_FIPS == "001" & age == "00-00"]$nDx, 2)
  expect_equal(out[county_FIPS == "001" & age == "85+"]$nDx, 8)
  expect_false(anyNA(out$age))
})

test_that("clean_race_eth supports 'wbh' and 'bw' historical groupings", {
  # Rows: Hispanic Black, NH White, NH Black, NH Asian+NHOPI (23), NH AIAN, NH Black+White (15), Unknown Hisp White
  hisp <- c(210L, 100L, 100L, 100L, 100L, 100L, 999L)
  rdet <- c("02", "01", "02", "78", "03", "02", "01")
  r5   <- c("2",  "1",  "2",  "4",  "3",  "2",  "1")
  r40  <- c("02", "01", "02", "23", "03", "15", "01")
  
  # wbh: NH White, NH Black, Hispanic, NH Other; unknown Hispanic -> NA
  res_wbh <- nvssread:::clean_race_eth(
    hisp, rdet, r5, r40, year = 2022L,
    race_type = "single_multi", race_groups = "wbh"
  )
  expect_equal(
    res_wbh,
    c("Hispanic", "NH White", "NH Black", "NH Other", "NH Other", "NH Other", NA_character_)
  )
  
  # bw: White, Black, Other (including Hispanics; unknown Hispanic ignored)
  res_bw <- nvssread:::clean_race_eth(
    hispanic_origin = NULL, rdet, r5, r40, year = 2022L,
    race_type = "single_multi", race_groups = "bw"
  )
  expect_equal(
    res_bw,
    c("Black", "White", "Black", "Other", "Other", "Other", "White")
  )
  
  # bw with bridged race (pre-2021): Black+White (15) uses bridged Black ("02")
  res_bw_bridged <- nvssread:::clean_race_eth(
    hispanic_origin = NULL, rdet, r5, r40, year = 2019L,
    race_type = "bridged", race_groups = "bw"
  )
  expect_equal(
    res_bw_bridged,
    c("Black", "White", "Black", "Other", "Other", "Black", "White")
  )
})

test_that("pre-2003 age, sex, nativity, and race/Hispanic cleaning work accurately", {
  # Sex: 1=Male, 2=Female
  expect_equal(nvssread:::clean_sex(c("1", "2", "9")), c("Male", "Female", NA_character_))
  
  # 1989-2002 3-digit Detail Age: 0/84 -> 84, 1/03 -> 103, 3/02 (weeks) -> 0, 9/99 -> NA
  expect_equal(
    as.character(nvssread:::clean_age(c(3L, 0L, 0L, 1L, 9L), c(2L, 4L, 84L, 3L, 99L), year = 1995L, mode = "abridged", age_top = 85L)),
    c("00-00", "01-04", "80-84", "85+", NA)
  )
  expect_equal(
    as.character(nvssread:::clean_age(c(0L, 1L, 1L), c(99L, 0L, 4L), year = 1995L, mode = "single", age_top = 100L)),
    c("99", "100+", "100+")
  )
  
  # Numeric State of Birth (78-79): 01-51 US, 52/61 Territory, 57/59 Foreign, 99 NA
  expect_equal(
    nvssread:::clean_nativity(c("06", "51", "52", "61", "57", "59", "99"), year = 1998L),
    c("US-born", "US-born", "US Territory", "US Territory", "Foreign-born", "Foreign-born", NA_character_)
  )
  
  # Pre-2003 Hispanic (00 NH, 01-05 Hisp, 99 NA) & 1989-1991 Race code 09
  expect_equal(
    nvssread:::clean_race_eth(c(0L, 1L, 0L, 99L), c("01", "02", "09", "01"), year = 1990L, race_groups = "detailed"),
    c("NH White", "Hispanic", "NH Multiple/Other", NA_character_)
  )
})

test_that("clean_cod_icd9 handles omitted-'E' external codes, ADRD, alcohol, and residuals", {
  codes <- c(
    "8600", # Alcohol poisoning (E860.0) -> Alcohol-induced
    "5712", # Alcoholic cirrhosis -> Alcohol-induced (not Digestive)
    "5715", # Non-alcoholic cirrhosis -> Digestive
    "3310", # Alzheimer's -> ADRD
    "2900", # Senile dementia -> ADRD (not Mental)
    "2941", # Dementia in other diseases -> ADRD
    "3320", # Parkinson's -> Nervous system, excl. ADRD
    "8500", # Accidental drug poisoning -> Drug overdose
    "9500", # Drug suicide -> Drug overdose (not Suicide)
    "9506", # Non-drug poisoning suicide -> Suicide
    "9620", # Drug homicide -> Drug overdose (not Homicide)
    "9650", # Firearm homicide -> Homicide
    "8161", # Motor vehicle -> Transport accidents
    "9290", # Late effect MV -> Transport accidents
    "916",  # Struck by falling object (3-digit) -> Other external causes
    "0420", # HIV/AIDS
    "1629", # Lung cancer
    "1550", # Liver cancer
    "1749", # Breast cancer
    "1509", # Esophageal cancer -> All other cancers
    "4029", # Hypertensive heart disease
    "410",  # Acute MI -> Circulatory excl. HHD
    "486"   # Pneumonia -> Influenza and pneumonia
  )
  
  res <- nvssread:::clean_cod(codes, year = 1996L)
  expected <- c(
    "Alcohol-induced",
    "Alcohol-induced",
    "Diseases of the digestive system",
    "ADRD",
    "ADRD",
    "ADRD",
    "Nervous system, excl. ADRD",
    "Drug overdose",
    "Drug overdose",
    "Suicide",
    "Drug overdose",
    "Homicide",
    "Transport accidents",
    "Transport accidents",
    "Other external causes",
    "HIV/AIDS",
    "Lung cancer",
    "Liver cancer",
    "Breast, prostate, colorectal, and cervical cancer",
    "All other cancers",
    "Hypertensive heart disease",
    "Circulatory diseases, excl. Hypertensive heart disease",
    "Influenza and pneumonia"
  )
  
  expect_equal(res, expected)
})

test_that("harmonize_county_fips collapses CT counties/planning regions and historical changes", {
  st  <- c("09",  "09",  "12",  "51",  "08",  "02",  "06")
  cty <- c("001", "110", "025", "515", "014", "063", "037")
  res <- nvssread:::harmonize_county_fips(st, cty)
  
  expect_equal(res, c("900", "900", "086", "019", "901", "261", "037"))
})

test_that("public-use files with blank state filter US residents via resident_status", {
  # Build a 4-row synthetic 2022 fixed-width file with blank state_residence (29-30),
  # resident_status (pos 20) = c("1", "2", "3", "4"), and sex (pos 69) = c("M","F","M","F")
  make_row <- function(res_stat, sex_ch) {
    chars <- rep(" ", 500L)
    chars[20L]      <- res_stat
    chars[69L]      <- sex_ch
    chars[102:105]  <- strsplit("2022", "")[[1L]]
    paste0(chars, collapse = "")
  }
  
  tmp <- tempfile("pub_nvss_")
  dir.create(tmp, recursive = TRUE)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  writeLines(
    c(make_row("1", "M"), make_row("2", "F"), make_row("3", "M"), make_row("4", "F")),
    file.path(tmp, "mort2022.txt")
  )
  
  res <- nvss_tabulate(
    data_dir     = tmp,
    years        = 2022L,
    vars         = c("sex"),
    redistribute = FALSE,
    geo_filter   = "residence",
    file_pattern = "mort{year}.txt",
    return_data  = TRUE
  )
  
  # Foreign resident ("4", F) must be excluded -> 2 Male, 1 Female
  expect_equal(sum(res$nDx), 3)
  expect_equal(res[sex == "Male", nDx], 2)
  expect_equal(res[sex == "Female", nDx], 1)
})

test_that("clean_edu maps 1989 and 2003 formats and collapses cleanly to detailed/ba", {
  # Pre-2003 (year-based)
  res99 <- nvssread:::clean_edu(c("00", "11", "12", "13", "15", "16", "17", "99", NA), year = 1999L)
  expect_equal(
    res99$edu5,
    c(
      "Less than high school", "Less than high school",
      "High school graduate",
      "Some college", "Some college",
      "Bachelor's degree", "Graduate degree",
      NA_character_, NA_character_
    )
  )
  expect_true(all(res99$rev == "1989"))
  
  # 2003+ mixed revision file
  res05 <- nvssread:::clean_edu(
    edu_1989 = c("10", "16", "17", NA,   NA,   NA,   NA),
    edu_2003 = c(NA,   NA,   NA,   "2",  "5",  "8",  "9"),
    edu_flag = c("0",  "0",  "0",  "1",  "1",  "1",  "2"),
    year     = 2005L
  )
  expect_equal(
    res05$edu5,
    c(
      "Less than high school", "Bachelor's degree", "Graduate degree",
      "Less than high school", "Some college", "Graduate degree", NA_character_
    )
  )
  expect_equal(res05$rev, c("1989", "1989", "1989", "2003", "2003", "2003", NA_character_))
  
  expect_equal(
    nvssread:::collapse_edu(res05$edu5, "detailed"),
    c(
      "Less than high school", "College graduate", "College graduate",
      "Less than high school", "Some college", "College graduate", NA_character_
    )
  )
  expect_equal(
    nvssread:::collapse_edu(res05$edu5, "ba"),
    c("No BA", "BA+", "BA+", "No BA", "No BA", "BA+", NA_character_)
  )
})

test_that("adjust_edu_counts applies format-aware Rostron ratios and strictly conserves stratum totals", {
  ratios <- nvss_edu_ratios()
  expect_equal(nrow(ratios), 16L)
  expect_equal(ratios[scheme == "5level" & sex == "Female" & edu_level == "Less than high school", ratio], 1.23)
  expect_equal(ratios[scheme == "3level" & sex == "Male" & edu_level == "More than high school", ratio], 1.03)
  
  edu5_vals <- c(
    "Less than high school", "High school graduate", "Some college",
    "Bachelor's degree", "Graduate degree"
  )
  tbl <- data.table::CJ(
    year     = 2005L,
    sex      = c("Female", "Male"),
    .edu_rev = c("1989", "2003"),
    edu      = edu5_vals,
    sorted   = FALSE
  )
  tbl[, nDx := 100]
  
  adj <- nvssread:::adjust_edu_counts(tbl, tab_vars = c("year", "sex", ".edu_rev", "edu"))
  
  # Stratum totals strictly conserved (500 in each sex x .edu_rev stratum)
  sums <- adj[, .(tot = sum(nDx)), by = .(year, sex, .edu_rev)]
  expect_true(all(abs(sums$tot - 500) < 1e-10))
  
  # 1989 Female: BA (0.91) > Grad (0.80); 2003 Female: Some college == BA == Grad (all 1.00)
  f89 <- adj[sex == "Female" & .edu_rev == "1989"]
  expect_true(f89[edu == "Bachelor's degree", nDx] > f89[edu == "Graduate degree", nDx])
  f03 <- adj[sex == "Female" & .edu_rev == "2003"]
  expect_equal(f03[edu == "Some college", nDx], f03[edu == "Bachelor's degree", nDx])
  expect_equal(f03[edu == "Bachelor's degree", nDx], f03[edu == "Graduate degree", nDx])
})

test_that("nvss_tabulate handles edu end-to-end (25+, state exclusion, adjustment, detailed/ba consistency)", {
  tmp_dir <- tempfile("nvss_edu_")
  dir.create(file.path(tmp_dir, "mort2005"), recursive = TRUE)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)
  
  make_rec <- function(occ_st, res_st, sex, age_t, age_v, e89, e03, eflag) {
    chars <- rep(" ", 500L)
    put <- function(pos, txt) {
      sp <- strsplit(txt, "")[[1L]]
      chars[seq.int(pos, pos + length(sp) - 1L)] <<- sp
    }
    put(20L,  "1")
    put(21L,  occ_st)
    put(29L,  res_st)
    put(61L,  e89)
    put(63L,  e03)
    put(64L,  eflag)
    put(69L,  sex)
    put(70L,  sprintf("%1d", age_t))
    put(71L,  sprintf("%03d", age_v))
    put(102L, "2005")
    paste0(chars, collapse = "")
  }
  
  # FL (12): 2003 format, 100% occurrence complete (except 1 FL resident who died in GA)
  # TX (48): 1989 format, 100% occurrence complete
  # GA (13): no education item (edu_flag == "2", 0% complete -> must be excluded)
  recs <- c(
    # FL residents aged 25+ dying in FL (2003 format)
    make_rec("FL", "FL", "F", 1L, 30L, "  ", "1", "1"),
    make_rec("FL", "FL", "F", 1L, 30L, "  ", "3", "1"),
    make_rec("FL", "FL", "F", 1L, 30L, "  ", "4", "1"),
    make_rec("FL", "FL", "F", 1L, 30L, "  ", "6", "1"),
    make_rec("FL", "FL", "F", 1L, 30L, "  ", "8", "1"),
    # FL resident aged 25+ dying in GA (edu_flag == "2" -> stays in FL & redistributed!)
    make_rec("GA", "FL", "F", 1L, 30L, "  ", " ", "2"),
    # FL resident aged 20 (under 25 -> must be dropped)
    make_rec("FL", "FL", "F", 1L, 20L, "  ", "3", "1"),
    # TX residents aged 25+ dying in TX (1989 format)
    make_rec("TX", "TX", "M", 1L, 50L, "10", " ", "0"),
    make_rec("TX", "TX", "M", 1L, 50L, "12", " ", "0"),
    make_rec("TX", "TX", "M", 1L, 50L, "14", " ", "0"),
    make_rec("TX", "TX", "M", 1L, 50L, "16", " ", "0"),
    make_rec("TX", "TX", "M", 1L, 50L, "17", " ", "0"),
    # GA residents aged 25+ dying in GA (excluded) + 1 dying in FL (also excluded!)
    make_rec("GA", "GA", "M", 1L, 60L, "  ", " ", "2"),
    make_rec("GA", "GA", "F", 1L, 60L, "  ", " ", "2"),
    make_rec("FL", "GA", "F", 1L, 60L, "  ", "6", "1")
  )
  writeLines(recs, file.path(tmp_dir, "mort2005", "MULT2005USAllCnty.txt"))
  
  # Run detailed (without sex in vars, to also test internal sex handling)
  expect_warning(
    res_det <- nvss_tabulate(
      data_dir   = tmp_dir,
      years      = 2005L,
      vars       = c("state", "age", "edu"),
      edu_groups = "detailed",
      edu_adjust = TRUE,
      complete_grid = TRUE
    ),
    "Excluded 1 state\\(s\\)"
  )
  
  # GA (13) excluded; FL has 6 deaths (5 in FL + 1 in GA, 20yo dropped); TX has 5 deaths
  excl <- attr(res_det, "edu_excluded_states")
  expect_equal(excl$state_FIPS, "13")
  expect_equal(excl$state_abb, "GA")
  expect_false("13" %in% res_det$state_FIPS)
  expect_equal(sum(res_det[state_FIPS == "12", nDx]), 6, tolerance = 1e-10)
  expect_equal(sum(res_det[state_FIPS == "48", nDx]), 5, tolerance = 1e-10)
  # Complete grid for age starts at 25-29 (no <25 groups)
  expect_false(any(c("00-00", "01-04", "20-24") %in% res_det$age))
  expect_true("25-29" %in% res_det$age)
  
  # Run BA grouping and verify exact internal consistency with detailed
  res_ba <- suppressWarnings(nvss_tabulate(
    data_dir   = tmp_dir,
    years      = 2005L,
    vars       = c("state", "age", "edu"),
    edu_groups = "ba",
    edu_adjust = TRUE
  ))
  expect_equal(
    res_ba[state_FIPS == "48" & edu == "BA+", sum(nDx)],
    res_det[state_FIPS == "48" & edu == "College graduate", sum(nDx)],
    tolerance = 1e-10
  )
  expect_equal(
    res_ba[state_FIPS == "12" & edu == "No BA", sum(nDx)],
    res_det[state_FIPS == "12" & edu != "College graduate", sum(nDx)],
    tolerance = 1e-10
  )
})
