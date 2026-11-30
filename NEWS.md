# nvssread 0.2.0

Initial public release of `nvssread`.

* **Unified NVSS reader (1989 onwards):** Reads fixed-width NVSS All-County and public-use mortality files across 1989–1995, 1996–1998, 1999–2002, and 2003+ layouts via `nvss_tabulate()`, with automatic `resident_status` fallback for 2005+ public-use files.
* **Demographic & geographic harmonization:** Supports abridged and single-year age with configurable top-coding, sex, nativity, race/ethnicity (`single_multi` and `bridged`; `detailed`, `wbh`, and `bw` groupings), and optional longitudinal US county FIPS harmonization (`harmonize_counties`, `nvss_county_crosswalk()`).
* **Cause-of-death classification:** Maps underlying ICD-9 (1989–1998) and ICD-10 (1999+) codes into 27 harmonized, mutually exclusive cause-of-death groups (`nvss_cod_groups()`).
* **Custom ICD inclusion filtering:** Filters records by user-specified `icd9_codes` and/or `icd10_codes` as either underlying cause (`icd_source = "underlying"`) or any Record-Axis multiple-cause mention (`icd_source = "any"`), including Position 5 Nature-of-Injury flag disambiguation for 1989–1998 ICD-9 codes and 1999+ maternal checkbox handling.
* **Missing-value redistribution:** Reports missingness per variable and optionally performs sequential proportional redistribution with hierarchical fallback while conserving total deaths.
* **Testing & validation:** Includes synthetic unit tests (`testthat`) and an end-to-end validation suite (`validation/validate_public_nvss.R`) checking public-use NCHS files against CDC WONDER benchmarks across age × sex × race/ethnicity, sex × cause of death, state/county totals, and heat/cold/COVID-19 ICD filters.
