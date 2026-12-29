source("r/00_ingest_comtrade.R", encoding = "UTF-8")
source("r/03_trade_indicators.R", encoding = "UTF-8")

test_that("la conversión manual agrega sin duplicar y distingue revisiones", {
  rows <- tibble(period = 2024L, reporterCode = 484L, reporterISO = "MEX",
                 reporterDesc = "Mexico", partnerCode = 0L, partnerISO = "W00",
                 partnerDesc = "World", flowCode = "X", classificationCode = "H5",
                 cmdCode = c("300211", "382200"), primaryValue = c(10, 20))
  converted <- convert_health(rows, health_crosswalk())
  expect_equal(converted$cmdCode, "382200")
  expect_equal(converted$primaryValue, 30)
  expect_false(anyDuplicated(unlist(plan_comtrade()$lotes)) > 0)
})

test_that("TOTAL incorpora exportadores sin productos sanitarios", {
  rows <- tibble(year = 2024L, exporter = 32L, product = "300490", value_1000usd = 20)
  totals <- tibble(year = 2024L, exporter = c(32L, 76L), country_total_exports_1000usd = c(100, 200))
  result <- calculate_product_country_rca(rows, 2024L, export_totals = totals)
  expect_equal(result$rca_balassa, 3)
})

test_that("los dos reportes del mismo flujo se mantienen separados", {
  sample_data <- tibble(period = 2024L, cmdCode = "012345",
                        reporterCode = c(32L, 76L, 32L), partnerCode = c(76L, 32L, 0L),
                        flowCode = c("X", "M", "X"), primaryValue = c(1000, 1200, 5000))
  rows <- orient_comtrade(sample_data)
  expect_equal(rows$exporter, c(32L, 32L, 32L))
  expect_equal(rows$importer, c(76L, 76L, 0L))
  expect_equal(rows$value_1000usd, c(1, 1.2, 5))
  expect_equal(rows$bilateral, c(TRUE, TRUE, FALSE))
  expect_true(all(rows$product == "012345"))
})

test_that("Balassa incluye el resto de la canasta de exportación", {
  rows <- tibble(year = 2024L, exporter = c(32, 32, 76, 76),
                 product = rep(c("300490", "010110"), 2), value_1000usd = c(60, 40, 20, 80))
  result <- calculate_product_country_rca(rows, 2024L)
  expect_equal(result$rca_balassa[result$product == "300490"], c(1.5, 0.5))
})
