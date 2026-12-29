source("r/00_config.R", encoding = "UTF-8")

test_that("las categorías forman tres grupos sin solapamiento", {
  groups <- c(ifa_category, medicines_other_health_categories, medical_device_categories)
  expect_setequal(groups, hc_cat2_levels)
  expect_equal(anyDuplicated(groups), 0L)
  expect_false(medical_devices_all_category %in% hc_cat2_levels)
  expect_true(all(c("Europa", "Asia central", "ALC", unclassified_region) %in% region_levels))
  expect_equal(anyDuplicated(region_levels), 0L)
})

test_that("el corte y los años de comparación están cubiertos", {
  expect_equal(max(comtrade_years), target_year_partner)
  expect_true(all(c(sankey_years, target_year_partner - emerging_pairs_lookback_years,
                    complexity_indicator_year) %in% comtrade_years))
})
