# nvssread 0.3.0

* **Educational attainment stratification (`vars = "edu"`):** Added support for tabulating deaths by educational attainment across 1989–2024+ NVSS files, with `"detailed"` (4 categories: *Less than high school*, *High school graduate*, *Some college*, *College graduate*) and `"ba"` (2 categories: *No BA*, *BA+*) groupings via `edu_groups`.
* **Automatic age 25+ restriction:** Tabulations requesting `"edu"` automatically restrict to decedents aged 25 years and older (and adjust `age` grids to start at `25-29` or `25`), matching Rostron et al. (2010) and GBD (2025).
* **1989/2003 certificate format harmonization:** Maps both 1989 year-based (`00`–`17`) and 2003 degree-based (`1`–`8`) education items, dispatching per record on `edu_flag` (`0`/`1`/`2`) during the 2003–2017 state transition.
* **Misclassification adjustment (`edu_adjust = TRUE`):** Adjusts death counts by default using sex- and format-specific classification ratios from Rostron et al. (2010), Table 4 (`nvss_edu_ratios()`). Adjustments are computed at the granular 5-level education × sex × revision level (5-level ratios for 1989 records; 3-level ratios for 2003 records) with strict stratum-level death conservation before collapsing to `edu_groups`.
* **Non-reporting state screening (`edu_min_completeness = 0.80`):** Automatically excludes state-years with `< 80%` occurrence-basis education completeness (removing residents of those states under `geo_filter = "residence"`), emits a warning listing excluded FIPS/abbreviations, and attaches them as `attr(result, "edu_excluded_states")` so population denominators can be aligned cleanly.
* **Redistribution, grid completion, and tests:** Extended sequential missing-value redistribution and `complete_grid` to handle certificate revisions and `edu` in canonical order, and added unit tests covering 1989/2003 cleaning, Rostron adjustment conservation, age 25+ filtering, and state exclusion.

# nvssread 0.2.0

Initial public release of `nvssread`.

* **Unified NVSS reader (1989 onwards):** Reads fixed-width NVSS All-County and public-use mortality files across 1989–1995, 1996–1998, 1999–2002, and 2003+ layouts via `nvss_tabulate()`, with automatic `resident_status` fallback for 2005+ public-use files[cite: 42].
* **Demographic & geographic harmonization:** Supports abridged and single-year age with configurable top-coding, sex, nativity, race/ethnicity (`single_multi` and `bridged`; `detailed`, `wbh`, and `bw` groupings), and optional longitudinal US county FIPS harmonization (`harmonize_counties`, `nvss_county_crosswalk()`)[cite: 42].
* **Cause-of-death classification:** Maps underlying ICD-9 (1989–1998) and ICD-10 (1999+) codes into 27 harmonized, mutually exclusive cause-of-death groups (`nvss_cod_groups()`)[cite: 42].
* **Custom ICD inclusion filtering:** Filters records by user-specified `icd9_codes` and/or `icd10_codes` as either underlying cause (`icd_source = "underlying"`) or any Record-Axis multiple-cause mention (`icd_source = "any"`), including Position 5 Nature-of-Injury flag disambiguation for 1989–1998 ICD-9 codes and 1999+ maternal checkbox handling[cite: 42].
* **Missing-value redistribution:** Reports missingness per variable and optionally performs sequential proportional redistribution with hierarchical fallback while conserving total deaths[cite: 42].
* **Testing & validation:** Includes synthetic unit tests (`testthat`) and an end-to-end validation suite (`validation/validate_public_nvss.R`) checking public-use NCHS files against CDC WONDER benchmarks across age × sex × race/ethnicity, sex × cause of death, state/county totals, and heat/cold/COVID-19 ICD filters[cite: 42].
