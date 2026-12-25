
data(mixed_nuts_example)

dat <- mixed_nuts_example
geo_var <- "geo"
values_var <- "values"
method_var <- "method"
nuts_year <- 2016

tested_imputation1 <- impute_down_nuts(
  dat = dat,
  geo_var = "geo",
  values_var = "values",
  method_var = "method",
  nuts_year = 2016
)

luxembourg <-
  tested_imputation1[substr (tested_imputation1$geo, 1, 2) == "LU", ]

tested_imputation_mt <- impute_down_nuts(dat = data.frame (geo = "MT",
                                                           values = 12))

test_that("all units present", {
  expect_equal(luxembourg$geo,
               c("LU", "LU0", "LU00", "LU000",
                 "LUZ", "LUZZ", "LUZZZ"))
  expect_equal(
    tested_imputation_mt$geo,
    c("MT", "MT0", "MT00", "MT001",
      "MT002", "MTZ", "MTZZ", "MTZZZ")
  )
})

luxembourg_values <- mixed_nuts_example[dat$geo == "LU", "values"]

test_that("correct values are imputed", {
  expect_equal(all (luxembourg$values == as.numeric(luxembourg_values)),
               TRUE)
  expect_equal(all (tested_imputation_mt$values == 12), TRUE)
})

test_that("method var is correctly filled", {
  expect_equal(tested_imputation_mt$method,
               c("", rep("imputed from country MT", 7)))
})

test_that("country values coded EL and UK are imputed", {
  imputed <- impute_down_nuts(
    data.frame(geo = c("EL", "UK", "HU"), values = c(1, 2, 3)),
    nuts_year = 2016
  )
  greece <- imputed[substr(imputed$geo, 1, 2) == "EL", ]
  uk <- imputed[substr(imputed$geo, 1, 2) == "UK", ]
  # NUTS 2016 has 73 codes for Greece and 236 for the UK, including the
  # country and the extra-regio codes.
  expect_equal(nrow(greece), 73)
  expect_equal(nrow(uk), 236)
  expect_true(all(c("EL3", "EL30", "EL301") %in% greece$geo))
  expect_true(all(greece$values == 1))
  expect_true(all(uk$values == 2))
  expect_true(all(imputed$valid_2016))
})

test_that("country values coded GR and GB are still imputed", {
  imputed <- impute_down_nuts(
    data.frame(geo = c("GR", "GB"), values = c(1, 2)),
    nuts_year = 2016
  )
  expect_true(all(imputed$values[substr(imputed$geo, 1, 2) == "EL"] == 1))
  expect_true(all(imputed$values[substr(imputed$geo, 1, 2) == "UK"] == 2))
})

test_that("observed regions are not duplicated by country imputation", {
  imputed <- impute_down_nuts(
    data.frame(geo = c("HU", "HU1", "HU11", "HU110"), values = c(1, 2, 3, 4)),
    nuts_year = 2016
  )
  expect_false(any(duplicated(imputed$geo)))
  expect_equal(imputed$values[imputed$geo == "HU1"], 2)
  expect_equal(imputed$values[imputed$geo == "HU11"], 3)
  expect_equal(imputed$values[imputed$geo == "HU110"], 4)
})

test_that("all Northern Ireland NUTS3 regions are imputed from UKN0", {
  imputed <- impute_down_nuts(
    data.frame(geo = "UKN0", values = 5),
    nuts_year = 2016
  )
  expect_equal(
    imputed$geo,
    c("UKN0", "UKN06", "UKN07", "UKN08", "UKN09", "UKN10",
      "UKN11", "UKN12", "UKN13", "UKN14", "UKN15", "UKN16")
  )
  expect_true(all(imputed$values == 5))
  expect_false("UKN1" %in% impute_down_nuts(
    data.frame(geo = "UK", values = 5), nuts_year = 2016)$geo)
})

test_that("impute_down_nuts accepts non-default column names", {
  imputed <- impute_down_nuts(
    data.frame(region = "MT", obs = 12, note = "survey"),
    geo_var = "region", values_var = "obs", method_var = "note"
  )
  expect_equal(
    imputed$region,
    c("MT", "MT0", "MT00", "MT001", "MT002", "MTZ", "MTZZ", "MTZZZ")
  )
  expect_true(all(imputed$obs == 12))
  expect_equal(imputed$note[1:2],
               c("survey", "imputed from country MT [survey]"))
  expect_false(any(c("geo", "values", "method") %in% names(imputed)))
})
