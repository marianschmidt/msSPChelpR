data("us_second_cancer")

test_that("error thrown for missing variable names if dattype is NULL", {
  expect_error(
    wide_zdata_lung %>%
      sir_byfutime(
        dattype = NULL,
        xbreak_var = "none",
        ybreak_vars = c("t_sublung.1", "t_grading.1"),
        futime_breaks = c(0, 1/12, 2/12, 1, 5, 10, Inf),
        count_var = "count_spc",
        refrates_df = rates,
        calc_total_row = TRUE,
        calc_total_fu = TRUE,
        region_var = NULL,
        age_var = NULL,
        sex_var = NULL,
        year_var = NULL,
        site_var = "t_icdcat.2", #using grouping by second cancer incidence
        futime_var = "p_futimeyrs",
        alpha = 0.05),
    "If dattype is NULL, all variable names for `region_var`, `age_var`, `sex_var`, `year_var`, `site_var` and `futime_var` need to be provided.")
  
})

test_that("missing site_var in counted cases warns, preserves NA site across strata with expected = 0", {
  df_base <- data.frame(
    region = c("Reg1", "Reg1", "Reg1"),
    age = c("60 - 64", "60 - 64", "65 - 69"),
    sex = c("Male", "Male", "Male"),
    year = c("2000", "2000", "2000"),
    t_site = c("C34", NA_character_, NA_character_),
    count_spc = c(1, 0, 0),
    futime = c(2.0, 2.0, 2.0),
    stringsAsFactors = FALSE
  )

  refrates <- data.frame(
    region = c("Reg1", "Reg1"),
    age = c("60 - 64", "65 - 69"),
    sex = c("Male", "Male"),
    year = c("2000", "2000"),
    t_site = c("C34", "C34"),
    incidence_cases = c(10, 12),
    incidence_crude_rate = c(100, 120),
    population_pyar = c(10000, 10000),
    stringsAsFactors = FALSE
  )

  # Non-counted cases with NA site should neither warn nor appear as NA t_site
  expect_no_warning(
    res_clean <- sir_byfutime(
      df_base,
      futime_breaks = c(0, 1, Inf),
      count_var = "count_spc",
      refrates_df = refrates,
      region_var = "region",
      age_var = "age",
      sex_var = "sex",
      year_var = "year",
      site_var = "t_site",
      futime_var = "futime",
      quiet = FALSE
    )
  )
  expect_null(attr(res_clean, "problems_missing_site"))
  expect_false(any(is.na(res_clean$t_site)))

  # Counted case with NA site should warn, attach attribute, fill strata, and set expected = 0
  df_missing <- df_base
  df_missing$count_spc[2] <- 1

  expect_warning(
    res_missing <- sir_byfutime(
      df_missing,
      futime_breaks = c(0, 1, Inf),
      count_var = "count_spc",
      refrates_df = refrates,
      region_var = "region",
      age_var = "age",
      sex_var = "sex",
      year_var = "year",
      site_var = "t_site",
      futime_var = "futime",
      quiet = FALSE
    ),
    "WARN Site Missing"
  )

  expect_equal(nrow(attr(res_missing, "problems_missing_site")), 1)
  expect_null(attr(res_missing, "problems_missing_ref_strata"))
  expect_false(any(res_missing$t_site == "zzz_NA_explicit", na.rm = TRUE))

  na_rows <- res_missing[is.na(res_missing$t_site), ]
  c34_rows <- res_missing[!is.na(res_missing$t_site) & res_missing$t_site == "C34", ]
  expect_equal(nrow(na_rows), nrow(c34_rows))
  expect_true(all(na_rows$expected == 0))
  expect_equal(sum(na_rows$observed), 2)

  # Downstream summarization across sites (default output_information = "full") and wide reshaping should succeed cleanly
  expect_no_warning(
    sum_site <- summarize_sir_results(
      res_missing,
      summarize_groups = c("region", "age", "year", "sex"),
      summarize_site = TRUE,
      output = "long",
      output_information = "full",
      add_total_row = "only",
      add_total_fu = "no"
    )
  )
  total_fu_row <- sum_site[sum_site$fu_time == "Total 0 to Inf years", ]
  expect_equal(total_fu_row$observed, 2)
  expect_equal(total_fu_row$ref_population_pyar, 20000)
  expect_equal(total_fu_row$ref_inc_crude_rate, 110)

  sum_wide <- summarize_sir_results(
    res_missing,
    summarize_groups = c("region", "age", "year", "sex"),
    summarize_site = FALSE,
    output = "wide",
    output_information = "minimal",
    add_total_row = "no",
    add_total_fu = "no"
  )
  na_wide <- sum_wide[is.na(sum_wide$t_site), ]
  expect_equal(nrow(na_wide), 1)
  expect_equal(na_wide[["to 1 years__observed"]], 0)
  expect_equal(na_wide[["1+ years__observed"]], 1)

  # Omitted counted case (futime = NA) with missing site should not emit empty NA site rows
  df_omitted <- df_base
  df_omitted$count_spc[2] <- 1
  df_omitted$futime[2] <- NA_real_

  expect_warning(
    expect_warning(
      res_omitted <- sir_byfutime(
        df_omitted,
        futime_breaks = c(0, 1, Inf),
        count_var = "count_spc",
        refrates_df = refrates,
        region_var = "region",
        age_var = "age",
        sex_var = "sex",
        year_var = "year",
        site_var = "t_site",
        futime_var = "futime",
        quiet = FALSE
      ),
      "WARN Site Missing"
    ),
    "WARN FU missing"
  )
  expect_false(any(is.na(res_omitted$t_site)))

  # quiet = TRUE suppresses warning while keeping problems_missing_site attribute
  expect_no_warning(
    res_quiet <- sir_byfutime(
      df_missing,
      futime_breaks = c(0, 1, Inf),
      count_var = "count_spc",
      refrates_df = refrates,
      region_var = "region",
      age_var = "age",
      sex_var = "sex",
      year_var = "year",
      site_var = "t_site",
      futime_var = "futime",
      quiet = TRUE
    )
  )
  expect_equal(nrow(attr(res_quiet, "problems_missing_site")), 1)
})
