# Small made-up data where the right answer is known
curve_data <- function() {
  counts <- data.frame(
    image = paste0("t", 1:6),
    a = c(2, 0, 1, 4, 0, 3),
    b = c(0, 3, 1, 0, 0, 2),
    c = c(0, 0, 0, 1, 0, 0)
  )
  metadata <- data.frame(
    FileName = paste0("t", 1:6),
    Area_seabed_m2 = c(5, 6, 5, 7, 5, 6),
    Substratum = "sand"
  )
  get_stratum(define_strata(st4_data(counts, metadata), "Substratum"), "sand")
}

# Three images that are all the same, so every random order gives the same
# curve
same_images <- function() {
  counts <- data.frame(image = c("t1", "t2", "t3"), a = 2, b = 1)
  metadata <- data.frame(FileName = c("t1", "t2", "t3"), Area_seabed_m2 = 5,
                         Substratum = "sand")
  get_stratum(define_strata(st4_data(counts, metadata), "Substratum"), "sand")
}

test_that("gives the right answer when every order is the same", {
  out <- su_curve(same_images(), c("richness", "density", "shannon"),
                  times = 10, seed = 1)
  # Each image has 2 of a and 1 of b on 5 m². After k images:
  #   area = 5k, individuals = 3k, richness = 2
  #   density = 3k / 5k = 0.6
  #   p_a = 2k / 3k = 2/3 and p_b = 1/3, so
  #   H' = -(2/3 * ln(2/3) + 1/3 * ln(1/3)) = 0.6365
  rich <- out[out$metric == "richness", ]
  expect_equal(rich$images, 1:3)
  expect_equal(rich$area, c(5, 10, 15))
  expect_equal(rich$individuals, c(3, 6, 9))
  expect_equal(rich$median, c(2, 2, 2))
  expect_equal(out$median[out$metric == "density"], rep(0.6, 3))
  h <- -(2 / 3 * log(2 / 3) + 1 / 3 * log(1 / 3))
  expect_equal(out$median[out$metric == "shannon"], rep(h, 3))
  # No spread, as every order is the same
  expect_equal(out$lower, out$upper)
  expect_equal(out$sd, rep(0, 9))
})

test_that("running totals give the same answer as re-summing at each step", {
  # The slow way, as in the script used for Benoist et al. (2019): for each
  # order, sum the first i images again at every step
  x <- curve_data()
  times <- 20
  out <- suppressWarnings(
    su_curve(x, c("richness", "shannon"), times = times, max_images = 10,
             seed = 3)
  )

  slow <- withr::with_seed(3, {
    rich <- shan <- matrix(NA_real_, times, 10)
    for (r in seq_len(times)) {
      order <- sample(6, 10, replace = TRUE)
      for (i in 1:10) {
        pooled <- colSums(st4_comm(x)[order[1:i], , drop = FALSE])
        rich[r, i] <- vegan::specnumber(pooled)
        shan[r, i] <- vegan::diversity(pooled, "shannon")
      }
    }
    list(rich = rich, shan = shan)
  })
  expect_equal(out$median[out$metric == "richness"],
               apply(slow$rich, 2, stats::median))
  expect_equal(out$mean[out$metric == "shannon"], colMeans(slow$shan))
  expect_equal(out$upper[out$metric == "shannon"],
               apply(slow$shan, 2, stats::quantile, probs = 0.975,
                     names = FALSE))
})

test_that("without replacement every order ends with all the images", {
  x <- curve_data()
  expect_warning(
    out <- su_curve(x, "richness", replace = FALSE, times = 20, seed = 1),
    "without replacement"
  )
  last <- out[out$images == 6, ]
  # All 6 images: taxa a, b and c are all present, so richness 3.
  # Area 5 + 6 + 5 + 7 + 5 + 6 = 34 m², with no spread.
  expect_equal(last$median, 3)
  expect_equal(last$area, 34)
  expect_equal(last$sd, 0)
  expect_error(su_curve(x, replace = FALSE, max_images = 7),
               "cannot go past the 6 images")
})

test_that("richness, area and individuals never drop along the curve", {
  # Adding an image can only add taxa, area and individuals. Each random
  # order rises, so the median and band across orders rise too.
  x <- synthetic_sand()
  for (replace in c(TRUE, FALSE)) {
    out <- suppressWarnings(
      su_curve(x, "richness", replace = replace, times = 50, seed = 1)
    )
    for (col in c("median", "lower", "upper", "area", "individuals")) {
      expect_true(all(diff(out[[col]]) >= 0), info = paste(col, replace))
    }
    # Richness can never be more than the taxa in the data
    expect_true(all(out$upper <= ncol(st4_comm(x))))
  }
})

test_that("records only the steps asked for", {
  out <- su_curve(curve_data(), "richness", steps = c(1, 5, 20), times = 20,
                  seed = 1)
  expect_equal(out$images, c(1, 5, 20))
  # With replacement the curve can go past the 6 images in the data
  expect_equal(attr(out, "settings")$max_images, 20)
})

test_that("a narrower band sits inside a wider one", {
  x <- curve_data()
  wide <- su_curve(x, "richness", times = 200, seed = 1)
  narrow <- su_curve(x, "richness", times = 200, seed = 1, band = 0.5)
  expect_true(all(narrow$lower >= wide$lower))
  expect_true(all(narrow$upper <= wide$upper))
  expect_equal(narrow$median, wide$median)
})

test_that("the same seed gives the same curves and leaves the session alone", {
  x <- curve_data()
  set.seed(42)
  before <- .Random.seed
  a <- su_curve(x, times = 20, seed = 7)
  expect_equal(.Random.seed, before)
  expect_equal(su_curve(x, times = 20, seed = 7), a)
  set.seed(5)
  b <- su_curve(x, times = 20)
  set.seed(5)
  expect_equal(su_curve(x, times = 20), b)
})

test_that("takes metrics as named functions", {
  out <- su_curve(same_images(), list(total = rowSums), times = 5, seed = 1)
  # Pooled individuals after k images: 3k
  expect_equal(out$median, c(3, 6, 9))
})

test_that("warns when the images drawn so far have no individuals", {
  # Image t5 has no individuals, so drawing it first gives an empty step
  expect_warning(su_curve(curve_data(), "shannon", steps = 1, times = 200,
                          seed = 1),
                 "had no individuals")
  # Richness of no individuals is 0, which needs no warning
  expect_no_warning(su_curve(curve_data(), "richness", steps = 1,
                             times = 200, seed = 1))
})

test_that("warns and stops where it should", {
  x <- curve_data()
  counts <- data.frame(image = c("a", "b"), sp = c(1, 2))
  meta <- data.frame(FileName = c("a", "b"), Area_seabed_m2 = c(5, 5))
  expect_warning(su_curve(st4_data(counts, meta), times = 5, seed = 1),
                 "No stratum selected")
  expect_error(su_curve(st4_comm(x)), "ST4 data from st4_data")
  sus <- build_sample_units(x, type = "images", size = 2, seed = 1)
  expect_error(su_curve(sus), "must hold single images")
  expect_error(su_curve(x, tims = 5), "Did you mean `times`")
})

test_that("control checks its settings", {
  expect_equal(su_curve_control()$times, 1000)
  expect_true(su_curve_control()$replace)
  expect_equal(su_curve_control(steps = c(5, 1, 5))$steps, c(1, 5))
  expect_error(su_curve_control(steps = c(1, 50), max_images = 10),
               "cannot go past")
  expect_error(su_curve_control(replace = NA), "TRUE or FALSE")
  expect_error(su_curve_control(times = 1), "at least 2")
  expect_error(su_curve_control(band = 1), "between 0 and 1")
})

test_that("print shows the settings and a few rows per metric", {
  out <- su_curve(curve_data(), c("richness", "density"), times = 20,
                  seed = 1)
  expect_output(print(out), "20 random orders of images, with replacement")
  expect_output(print(out), "Median and middle 95% shown")
  expect_output(print(out), "density")
})

test_that("keep_runs keeps every random order, and the curve summarises them", {
  out <- suppressWarnings(
    su_curve(curve_data(), c("richness", "abundance"), times = 20,
             replace = FALSE, seed = 1, keep_runs = TRUE)
  )
  runs <- su_runs(out)
  # 20 orders x 6 steps x 2 metrics = 240 rows
  expect_equal(nrow(runs), 20 * 6 * 2)
  # Each order lists its steps in order: 1, 2, ..., 6 images
  expect_equal(runs$images[1:6], 1:6)
  expect_equal(runs$run[1:7], c(rep(1, 6), 2))
  # Without replacement every order ends with all 6 images:
  # abundance a 10 + b 6 + c 1 = 17, area 5 + 6 + 5 + 7 + 5 + 6 = 34
  last <- runs[runs$images == 6 & runs$metric == "abundance", ]
  expect_true(all(last$value == 17))
  expect_true(all(last$area == 34))
  # The curve's median is the median of the runs at each step
  for (step in 1:6) {
    v <- runs$value[runs$metric == "richness" & runs$images == step]
    expect_equal(out$median[out$metric == "richness" & out$images == step],
                 stats::median(v))
  }
  expect_output(print(out), "su_runs\\(x\\)")
})

test_that("su_runs stops when the runs weren't kept", {
  out <- su_curve(curve_data(), "richness", times = 5, seed = 1)
  expect_error(su_runs(out), "keep_runs = TRUE")
  expect_error(su_runs(data.frame()), "su_curve")
  expect_error(su_curve(curve_data(), keep_runs = "yes"), "TRUE or FALSE")
})
