run_data <- function() {
  counts <- data.frame(image = paste0("t", 1:8), a = c(2, 0, 1, 4, 0, 3, 1, 2),
                       b = c(0, 3, 1, 0, 1, 2, 0, 1))
  metadata <- data.frame(FileName = paste0("t", 1:8),
                         Area_seabed_m2 = c(5, 6, 5, 7, 5, 6, 5, 6),
                         Substratum = rep(c("sand", "hard"), c(6, 2)))
  st4_data(counts, metadata, data_citation = "Test images")
}

test_that("settings of single images", {
  x <- run_data()
  s <- run_settings(x)
  expect_s3_class(s, "st4_settings")
  expect_equal(s$data_citation, "Test images")
  expect_equal(s$units, "8 images")
  # No stratum selected yet, so no stratum settings
  expect_null(s$stratum)

  s <- run_settings(get_stratum(define_strata(x, "Substratum"), "sand"))
  expect_equal(s$strata, "hard, sand")
  expect_equal(s$stratum, "Substratum = sand")
  expect_equal(s$n_strata, 2L)
  expect_equal(s$units, "6 images")
})

test_that("settings of composite SUs include how they were built", {
  sand <- get_stratum(define_strata(run_data(), "Substratum"), "sand")
  sus <- build_sample_units(sand, type = "images", size = 2, seed = 3)
  s <- run_settings(sus)
  expect_equal(s$su_type, "images")
  expect_equal(s$su_size, 2)
  expect_equal(s$seed, 3)
  # 6 sand images in SUs of 2: 3 SUs, 6 images used, none left over
  expect_equal(s$units, "3 composite SUs")
  expect_equal(s$images_used, 6)
  expect_equal(s$images_dropped, 0)
})

test_that("results carry the settings of the data they came from", {
  sand <- get_stratum(define_strata(run_data(), "Substratum"), "sand")
  sus <- build_sample_units(sand, type = "images", size = 2, seed = 3)

  s <- run_settings(su_metrics(sus, c("richness", "abundance")))
  expect_equal(s$metrics, c("richness", "abundance"))
  expect_equal(s$seed, 3)

  s <- run_settings(metric_cv(sus, "richness"))
  expect_equal(s$metrics, "richness")
  expect_equal(s$stratum, "Substratum = sand")

  s <- run_settings(sample_size_data(sus, delta = c(40, 80), power = 0.8))
  expect_equal(s$delta, c(40, 80))
  expect_equal(s$power, 0.8)
  expect_equal(s$alpha, 0.05)
  # 2 substrata defined, so 2 strata compared
  expect_equal(s$strata_compared, 2L)
  expect_equal(s$strata_compared_from, "define_strata()")
  expect_equal(s$su_size, 2)
  expect_equal(s$seed, 3)
})

test_that("settings of a sample size table", {
  s <- run_settings(sample_size_table(cv = c(10, 20), delta = 40,
                                      n_strata = 3))
  expect_equal(s$cv, c(10, 20))
  expect_equal(s$delta, 40)
  expect_equal(s$strata_compared, 3)
  expect_equal(s$strata_compared_from, "sample_size_control()")
  expect_null(s$data_citation)
})

test_that("settings of curves include the seed", {
  sand <- get_stratum(define_strata(run_data(), "Substratum"), "sand")
  curves <- su_curve(sand, "richness", times = 5, seed = 7)
  s <- run_settings(curves)
  expect_equal(s$times, 5)
  expect_equal(s$curve_seed, 7)
  expect_equal(s$max_images, 6)
  expect_equal(s$stratum, "Substratum = sand")
  # No seed given: none stored
  expect_null(run_settings(su_curve(sand, "richness", times = 5))$curve_seed)
})

test_that("printing lists every setting, and other objects give an error", {
  sand <- get_stratum(define_strata(run_data(), "Substratum"), "sand")
  out <- capture.output(print(run_settings(sand)))
  expect_equal(out[1], "Run settings")
  expect_match(out, "Data citation +Test images", all = FALSE)
  expect_match(out, "Stratum +Substratum = sand", all = FALSE)
  expect_error(run_settings(42), "No settings are stored on a numeric")
})
