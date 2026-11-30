# Helper: write fixed-width character vector into a fixed-length blank line
place_field <- function(line, start, end, value) {
  width <- end - start + 1L
  val <- as.character(value)
  if (is.na(val)) val <- ""
  val <- substr(sprintf(paste0("%-", width, "s"), val), 1L, width)
  paste0(
    substr(line, 1L, start - 1L),
    val,
    substr(line, end + 1L, nchar(line))
  )
}

# Build a synthetic pre-2003 NVSS fixed-width record (1996-2002, length 440)
make_pre2003_record <- function(year = 1998L, month = "07", sex = "1",
                                age_type = "0", age_val = "65",
                                state_res = "06", county_res = "037",
                                state_occ = "06", res_status = "1",
                                ucod = "4109", ra = list()) {
  line <- strrep(" ", 440L)
  line <- place_field(line,  20L,  20L, res_status)
  line <- place_field(line,  55L,  56L, month)
  line <- place_field(line,  59L,  59L, sex)
  line <- place_field(line,  64L,  64L, age_type)
  line <- place_field(line,  65L,  66L, age_val)
  line <- place_field(line, 115L, 118L, sprintf("%04d", year))
  line <- place_field(line, 119L, 120L, state_occ)
  line <- place_field(line, 124L, 125L, state_res)
  line <- place_field(line, 126L, 128L, county_res)
  line <- place_field(line, 142L, 145L, ucod)
  
  # ra is a list of 5-char strings (pos 1-4 = code, pos 5 = NOI flag or blank)
  for (k in seq_along(ra)) {
    st <- 341L + (k - 1L) * 5L
    line <- place_field(line, st, st + 4L, ra[[k]])
  }
  line
}

# Build a synthetic 2003+ NVSS fixed-width record (length 490)
make_post2003_record <- function(year = 2020L, month = "07", sex = "M",
                                 age_type = "1", age_val = "065",
                                 state_res = "CA", county_res = "037",
                                 state_occ = "CA", res_status = "1",
                                 ucod = "I219", ra = list()) {
  line <- strrep(" ", 490L)
  line <- place_field(line,  20L,  20L, res_status)
  line <- place_field(line,  21L,  22L, state_occ)
  line <- place_field(line,  29L,  30L, state_res)
  line <- place_field(line,  35L,  37L, county_res)
  line <- place_field(line,  65L,  66L, month)
  line <- place_field(line,  69L,  69L, sex)
  line <- place_field(line,  70L,  70L, age_type)
  line <- place_field(line,  71L,  73L, age_val)
  line <- place_field(line, 102L, 105L, sprintf("%04d", year))
  line <- place_field(line, 146L, 149L, ucod)
  
  # ra is a list of 4- or 5-char strings (pos 1-4 = ICD-10 code, pos 5 = optional flag)
  for (k in seq_along(ra)) {
    st <- 344L + (k - 1L) * 5L
    line <- place_field(line, st, st + 4L, ra[[k]])
  }
  line
}

test_that("normalize_icd_filter validates and normalizes ICD-9 and ICD-10 inputs", {
  s9 <- normalize_icd_filter(c("E900", "e900.0", "992", "N991.6", "*042"), revision = "icd9")
  expect_setequal(s9$cat3, c("E900", "992", "042"))
  expect_setequal(s9$exact, c("E9000", "9916"))
  
  s10 <- normalize_icd_filter(c("x30", "T67", "T67.0", "U07.1"), revision = "icd10")
  expect_setequal(s10$cat3, c("X30", "T67"))
  expect_setequal(s10$exact, c("T670", "U071"))
  
  expect_error(normalize_icd_filter(character(0), "icd10"), "non-empty")
  expect_error(normalize_icd_filter(c("X30", NA_character_), "icd10"), "NA or empty")
  expect_error(normalize_icd_filter("BAD99", "icd10"), "Invalid ICD-10")
  expect_error(normalize_icd_filter("X30", "icd9"), "Invalid ICD-9")
})

test_that("ICD-10 filtering (2003+ layout) handles underlying vs any-mention, prefixes, overlap, and flags", {
  tmp <- tempfile("nvss_icd10_")
  dir.create(file.path(tmp, "mort2020"), recursive = TRUE)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  
  recs <- c(
    # 1. Underlying heat (X30) + Record-Axis T670
    make_post2003_record(sex = "M", ucod = "X30 ", ra = list("X30  ", "T670 ")),
    # 2. Circulatory underlying + contributing heat (T675) in slot 3
    make_post2003_record(sex = "F", ucod = "I219", ra = list("I219 ", "J189 ", "T675 ")),
    # 3. Underlying cold (X31) + contributing T68
    make_post2003_record(sex = "M", ucod = "X31 ", ra = list("X31  ", "T68  ")),
    # 4. Both heat (T670) AND cold (T68) as contributing causes (tests non-exclusive counting)
    make_post2003_record(sex = "F", ucod = "I509", ra = list("I509 ", "T670 ", "T68  ")),
    # 5. COVID-19 contributing in slot 2 WITH maternal checkbox '1' in position 5
    make_post2003_record(sex = "F", ucod = "O985", ra = list("O985 ", "U0711")),
    # 6. Unrelated death (should never match heat, cold, or COVID)
    make_post2003_record(sex = "M", ucod = "C349", ra = list("C349 "))
  )
  writeLines(recs, file.path(tmp, "mort2020", "MULT2020USAllCnty.txt"))
  
  # Heat underlying: only record 1
  heat_u <- nvss_tabulate(
    tmp, years = 2020L, vars = "sex", redistribute = FALSE,
    icd10_codes = c("X30", "T67"), icd_source = "underlying"
  )
  expect_equal(sum(heat_u$nDx), 1)
  expect_equal(heat_u$sex, "Male")
  
  # Heat any-mention: records 1, 2, 4
  heat_a <- nvss_tabulate(
    tmp, years = 2020L, vars = c("sex", "cod"), redistribute = FALSE,
    icd10_codes = c("X30", "T67"), icd_source = "any"
  )
  expect_equal(sum(heat_a$nDx), 3)
  expect_setequal(
    heat_a$cod,
    c("Other external causes", "Circulatory diseases, excl. Hypertensive heart disease")
  )
  
  # Exact 4-character filter (T67.0 only): records 1 and 4 (NOT record 2 which has T675)
  heat_t670 <- nvss_tabulate(
    tmp, years = 2020L, vars = "sex", redistribute = FALSE,
    icd10_codes = "T67.0", icd_source = "any"
  )
  expect_equal(sum(heat_t670$nDx), 2)
  
  # Cold any-mention: records 3 and 4 (record 4 counted in both heat and cold separately)
  cold_a <- nvss_tabulate(
    tmp, years = 2020L, vars = "sex", redistribute = FALSE,
    icd10_codes = c("X31", "T68", "T69"), icd_source = "any"
  )
  expect_equal(sum(cold_a$nDx), 2)
  
  # COVID-19 any-mention: record 5 (verifies position 5 maternal flag '1' is ignored)
  covid_a <- nvss_tabulate(
    tmp, years = 2020L, vars = "sex", redistribute = FALSE,
    icd10_codes = "U07.1", icd_source = "any"
  )
  expect_equal(sum(covid_a$nDx), 1)
  expect_equal(covid_a$sex, "Female")
  
  # Zero-match edge case with complete_grid = TRUE and redistribute = TRUE
  zero_dt <- nvss_tabulate(
    tmp, years = 2020L, vars = c("sex", "age"),
    redistribute = TRUE, complete_grid = TRUE,
    icd10_codes = "A00", icd_source = "any"
  )
  expect_equal(nrow(zero_dt), 0L)
})

test_that("ICD-9 filtering (1989-1998) disambiguates External vs Nature-of-Injury via position 5", {
  tmp <- tempfile("nvss_icd9_")
  dir.create(file.path(tmp, "mort1998"), recursive = TRUE)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  
  recs <- c(
    # 1. Underlying E900.0 (stored as '9000' without E) + Record-Axis 9000 (flag 0 = E900.0) & 9920 (flag 1 = NOI heatstroke)
    make_pre2003_record(year = 1998L, sex = "1", ucod = "9000", ra = list("90000", "99201")),
    # 2. Heart disease underlying + Record-Axis 9000 with flag 1 = Nature-of-Injury 900.0 (neck blood vessel injury, NOT E900!)
    make_pre2003_record(year = 1998L, sex = "2", ucod = "4109", ra = list("41090", "90001")),
    # 3. War injury E992 (stored as '992 ' with flag 0 = E992, NOT NOI 992 heat effects!)
    make_pre2003_record(year = 1998L, sex = "1", ucod = "992 ", ra = list("992 0")),
    # 4. Circulatory underlying + contributing NOI 991.6 (hypothermia, flag 1)
    make_pre2003_record(year = 1998L, sex = "2", ucod = "4140", ra = list("41400", "99161")),
    # 5. Underlying E901.0 (excessive cold, stored as '9010')
    make_pre2003_record(year = 1998L, sex = "1", ucod = "9010", ra = list("90100"))
  )
  writeLines(recs, file.path(tmp, "mort1998", "MULT1998USAllCnty.txt"))
  
  # Heat underlying (E900, 992): only record 1 (NOT record 3 E992!)
  heat_u <- nvss_tabulate(
    tmp, years = 1998L, vars = "sex", redistribute = FALSE,
    icd9_codes = c("E900", "992"), icd_source = "underlying"
  )
  expect_equal(sum(heat_u$nDx), 1)
  
  # Heat any-mention (E900, 992): only record 1 (NOT record 2 NOI 900.0 and NOT record 3 E992!)
  heat_a <- nvss_tabulate(
    tmp, years = 1998L, vars = "sex", redistribute = FALSE,
    icd9_codes = c("E900", "992"), icd_source = "any"
  )
  expect_equal(sum(heat_a$nDx), 1)
  
  # Cold underlying (E901, 991): only record 5
  cold_u <- nvss_tabulate(
    tmp, years = 1998L, vars = "sex", redistribute = FALSE,
    icd9_codes = c("E901", "991"), icd_source = "underlying"
  )
  expect_equal(sum(cold_u$nDx), 1)
  
  # Cold any-mention using optional 'N' prefix (E901, N991.6): records 4 and 5
  cold_a <- nvss_tabulate(
    tmp, years = 1998L, vars = "sex", redistribute = FALSE,
    icd9_codes = c("E901", "N991.6"), icd_source = "any"
  )
  expect_equal(sum(cold_a$nDx), 2)
  
  # Warning if only NOI codes (800-999 without 'E') are passed with icd_source = "underlying"
  expect_warning(
    nvss_tabulate(
      tmp, years = 1998L, vars = "sex", redistribute = FALSE,
      icd9_codes = "992", icd_source = "underlying"
    ),
    "Nature-of-Injury"
  )
})

test_that("1999-2002 pre-2003 ICD-10 Record-Axis offsets (341-440) and 1998/1999 transition validation work", {
  tmp <- tempfile("nvss_trans_")
  dir.create(file.path(tmp, "mort1998"), recursive = TRUE)
  dir.create(file.path(tmp, "mort2000"), recursive = TRUE)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  
  writeLines(
    make_pre2003_record(year = 1998L, sex = "1", ucod = "4109", ra = list("41090", "99201")),
    file.path(tmp, "mort1998", "MULT1998USAllCnty.txt")
  )
  writeLines(
    c(
      make_pre2003_record(year = 2000L, sex = "2", ucod = "I219", ra = list("I219 ", "T670 ")),
      make_pre2003_record(year = 2000L, sex = "1", ucod = "C349", ra = list("C349 "))
    ),
    file.path(tmp, "mort2000", "MULT2000USAllCnty.txt")
  )
  
  # Missing icd9_codes or icd10_codes across transition errors upfront
  expect_error(
    nvss_tabulate(tmp, years = c(1998L, 2000L), vars = "sex", icd10_codes = c("X30", "T67")),
    "icd9_codes"
  )
  expect_error(
    nvss_tabulate(tmp, years = c(1998L, 2000L), vars = "sex", icd9_codes = c("E900", "992")),
    "icd10_codes"
  )
  
  # Providing both works across 1998 (ICD-9) and 2000 (ICD-10 at 341-440)
  out <- nvss_tabulate(
    tmp, years = c(1998L, 2000L), vars = "sex", redistribute = FALSE,
    icd9_codes = c("E900", "992"), icd10_codes = c("X30", "T67"),
    icd_source = "any"
  )
  expect_equal(nrow(out), 2L)
  expect_equal(out[year == 1998L, nDx], 1)
  expect_equal(out[year == 2000L, nDx], 1)
})

test_that("Missing-age redistribution uses only the ICD-filtered subset", {
  tmp <- tempfile("nvss_redist_")
  dir.create(file.path(tmp, "mort2020"), recursive = TRUE)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  
  recs <- c(
    # Two known-age heat deaths (age 70-74), one missing-age heat death
    make_post2003_record(sex = "M", age_type = "1", age_val = "072", ucod = "X30 ", ra = list("X30  ")),
    make_post2003_record(sex = "M", age_type = "1", age_val = "074", ucod = "X30 ", ra = list("X30  ")),
    make_post2003_record(sex = "M", age_type = "9", age_val = "999", ucod = "X30 ", ra = list("X30  ")),
    # Unrelated young deaths (age 20-24) that must NOT affect heat redistribution
    make_post2003_record(sex = "M", age_type = "1", age_val = "022", ucod = "I219", ra = list("I219 ")),
    make_post2003_record(sex = "M", age_type = "1", age_val = "023", ucod = "I219", ra = list("I219 "))
  )
  writeLines(recs, file.path(tmp, "mort2020", "MULT2020USAllCnty.txt"))
  
  out <- nvss_tabulate(
    tmp, years = 2020L, vars = c("sex", "age"), redistribute = TRUE,
    icd10_codes = "X30", icd_source = "underlying"
  )
  expect_equal(nrow(out), 1L)
  expect_equal(out$age, "70-74")
  expect_equal(out$nDx, 3)
})
