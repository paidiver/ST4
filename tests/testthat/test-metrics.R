# Small made-up data where the answers can be worked out by hand.
#
#   image  a  b  c  d   area (m²)
#   t1    3  1  0  0   2
#   t2    0  0  0  0   5
#   t3    1  1  1  1   8
#   t4    5  0  0  0   10
#
# p_i is the proportion of an image's individuals in taxon i.
# Shannon H' = -sum(p_i * ln p_i). Simpson D = sum(p_i^2).
# Simpson index = 1 - D. Inverse Simpson = 1 / D. Pielou J' = H' / ln(richness).
metrics_data <- function() {
  counts <- data.frame(
    image = c("t1", "t2", "t3", "t4"),
    a = c(3, 0, 1, 5),
    b = c(1, 0, 1, 0),
    c = c(0, 0, 1, 0),
    d = c(0, 0, 1, 0)
  )
  metadata <- data.frame(
    FileName = c("t1", "t2", "t3", "t4"),
    Area_seabed_m2 = c(2, 5, 8, 10)
  )
  st4_data(counts, metadata)
}

test_that("richness is the default", {
  out <- su_metrics(metrics_data())
  expect_equal(names(out), c("FileName", "richness"))
  expect_equal(out$FileName, c("t1", "t2", "t3", "t4"))
  # Taxa with a count above 0: t1 has a and b, t2 none, t3 all four, t4 only a
  expect_equal(out$richness, c(2, 0, 4, 1))
})

test_that("gives the right answers on known data", {
  # t2 has no individuals, so there is a warning
  expect_warning(
    out <- su_metrics(metrics_data(), c("abundance", "density", "shannon",
                                        "simpson", "invsimpson", "pielou")),
    "1 of 4 images have no individuals"
  )
  # Abundance is the row total: t1 3 + 1 = 4, t2 0, t3 1 + 1 + 1 + 1 = 4, t4 5
  expect_equal(out$abundance, c(4, 0, 4, 5))
  # Density is abundance / area: 4 / 2 = 2, 0 / 5 = 0, 4 / 8 = 0.5, 5 / 10 = 0.5
  expect_equal(out$density, c(2, 0, 0.5, 0.5))

  # t3 has four taxa with 1 each, so every p_i = 1/4
  #   H' = -4 * (1/4 * ln(1/4)) = ln 4 = 1.386
  #   D  = 4 * (1/4)^2 = 0.25, so 1 - D = 0.75 and 1 / D = 4
  #   J' = ln 4 / ln 4 = 1
  expect_equal(out$shannon[3], log(4))
  expect_equal(out$simpson[3], 0.75)
  expect_equal(out$invsimpson[3], 4)
  expect_equal(out$pielou[3], 1)

  # t1 has 3 of a and 1 of b, so p_a = 3/4 and p_b = 1/4
  #   H' = -(3/4 * ln(3/4) + 1/4 * ln(1/4)) = 0.2158 + 0.3466 = 0.5623
  #   D  = (3/4)^2 + (1/4)^2 = 0.5625 + 0.0625 = 0.625
  #   1 - D = 0.375 and 1 / D = 1.6
  #   J' = 0.5623 / ln 2 = 0.8113
  expect_equal(out$shannon[1], -(0.75 * log(0.75) + 0.25 * log(0.25)))
  expect_equal(out$simpson[1], 1 - 0.625)
  expect_equal(out$invsimpson[1], 1 / 0.625)
  expect_equal(out$pielou[1], out$shannon[1] / log(2))
})

test_that("matches calling vegan directly", {
  x <- metrics_data()
  out <- suppressWarnings(
    su_metrics(x, c("richness", "shannon", "simpson", "invsimpson"))
  )

  expect_equal(out$richness, unname(vegan::specnumber(st4_comm(x))))
  for (index in c("shannon", "simpson", "invsimpson")) {
    expect_equal(out[[index]], unname(vegan::diversity(st4_comm(x), index)))
  }
})

test_that("returns vegan's values for empty units, with a warning", {
  expect_warning(
    out <- su_metrics(metrics_data(), c("shannon", "simpson", "invsimpson",
                                        "pielou")),
    "1 of 4 images have no individuals"
  )
  # t2 is empty. vegan sums over no taxa, so H' = 0 and D = 0, giving
  #   Shannon 0, Simpson 1 - 0 = 1 and inverse Simpson 1 / 0 = Inf
  #   Pielou = H' / ln(richness) = 0 / ln 0 = 0 / -Inf = 0
  expect_equal(out$shannon[2], 0)
  expect_equal(out$simpson[2], 1)
  expect_equal(out$invsimpson[2], Inf)
  expect_equal(out$pielou[2], 0)
  # t4 has one taxon, so p_a = 5/5 = 1
  #   H' = -(1 * ln 1) = 0
  #   J' = H' / ln(richness) = 0 / ln 1 = 0 / 0 = NaN
  expect_equal(out$shannon[4], 0)
  expect_true(is.nan(out$pielou[4]))
})

test_that("no warning when empty units only affect other metrics", {
  # Richness, abundance and density are fine on an empty image: 0, 0 and 0
  expect_no_warning(su_metrics(metrics_data(),
                               c("richness", "abundance", "density")))
})

test_that("passes extra settings on to vegan", {
  out <- suppressWarnings(su_metrics(metrics_data(), "shannon", base = 2))
  # t3 with log base 2: H' = -4 * (1/4 * log2(1/4)) = log2 4 = 2
  expect_equal(out$shannon[3], 2)
})

test_that("takes any metric as a named function", {
  x <- metrics_data()
  out <- su_metrics(x, list("richness", max_count = function(m) {
    apply(m, 1, max)
  }))
  expect_equal(names(out), c("FileName", "richness", "max_count"))
  # Largest count in each row: t1 3, t2 0, t3 1, t4 5
  expect_equal(out$max_count, c(3, 0, 1, 5))
})

test_that("works on a selected stratum and the synthetic data", {
  files <- c(system.file("extdata", "synthetic_counts.csv", package = "ST4"),
             system.file("extdata", "synthetic_metadata.csv", package = "ST4"))
  x <- get_stratum(define_strata(st4_data(files[1], files[2]), "Substratum"), "sand")
  out <- su_metrics(x, c("richness", "density"))
  expect_equal(nrow(out), nrow(st4_comm(x)))
  expect_true(all(out$richness >= 0))
})

test_that("stops on bad metrics", {
  x <- metrics_data()
  expect_error(su_metrics(x, "shanon"), "Did you mean `shannon`")
  expect_error(su_metrics(x, "biomass"), "Unknown metric `biomass`")
  expect_error(su_metrics(x, list(function(m) rowSums(m))), "name")
  expect_error(su_metrics(x, list(bad = function(m) 1:2)), "one value per row")
  expect_error(su_metrics(x, c("richness", "richness")), "unique")
  expect_error(su_metrics(x, character(0)), "at least one")
  expect_error(su_metrics(data.frame()), "ST4 data from st4_data")
})

test_that("summary gives the survey design values for each metric", {
  m <- suppressWarnings(
    su_metrics(metrics_data(), c("richness", "abundance", "invsimpson"))
  )
  s <- summary(m)
  expect_s3_class(s, "summary.su_metrics")
  expect_equal(s$metric, c("richness", "abundance", "invsimpson"))

  # Richness: 2, 0, 4, 1. Mean 7 / 4 = 1.75
  # Deviations 0.25, -1.75, 2.25, -0.75. Squares sum to 8.75
  # SD = sqrt(8.75 / 3) = 1.7078. CV = 100 * 1.7078 / 1.75 = 97.59%
  # One zero (t2), none left out
  expect_equal(s$n_units[1], 4)
  expect_equal(s$mean[1], 1.75)
  expect_equal(s$sd[1], sqrt(8.75 / 3))
  expect_equal(s$cv[1], 100 * sqrt(8.75 / 3) / 1.75)
  expect_equal(s$zeros[1], 1)
  expect_equal(s$left_out[1], 0)

  # Abundance: 4, 0, 4, 5. Mean 13 / 4 = 3.25
  # Deviations 0.75, -3.25, 0.75, 1.75. Squares sum to 14.75
  # SD = sqrt(14.75 / 3) = 2.2174. CV = 100 * 2.2174 / 3.25 = 68.23%
  expect_equal(s$cv[2], 100 * sqrt(14.75 / 3) / 3.25)
  expect_equal(s$zeros[2], 1)

  # Inverse Simpson = 1 / sum(p_i^2)
  # t1: 1 / (0.75^2 + 0.25^2) = 1 / 0.625 = 1.6
  # t2: no individuals, Inf, so left out
  # t3: 1 / (4 * 0.25^2) = 4. t4: 1 / 1^2 = 1
  # Mean (1.6 + 4 + 1) / 3 = 2.2
  # Deviations -0.6, 1.8, -1.2. Squares sum to 5.04
  # SD = sqrt(5.04 / 2) = 1.5875. CV = 100 * 1.5875 / 2.2 = 72.16%
  expect_equal(s$n_units[3], 3)
  expect_equal(s$mean[3], 2.2)
  expect_equal(s$cv[3], 100 * sqrt(5.04 / 2) / 2.2)
  expect_equal(s$zeros[3], 0)
  expect_equal(s$left_out[3], 1)
})

test_that("summary matches metric_cv", {
  m <- su_metrics(metrics_data(), c("richness", "density"))
  cv <- metric_cv(metrics_data(), c("richness", "density"))
  s <- summary(m)
  expect_equal(s$n_units, cv$n_units)
  expect_equal(s$mean, cv$mean)
  expect_equal(s$sd, cv$sd)
  expect_equal(s$cv, cv$cv)
})

test_that("summary printout names the most variable metric", {
  s <- summary(suppressWarnings(
    su_metrics(metrics_data(), c("richness", "abundance", "invsimpson"))
  ))
  out <- capture.output(print(s))
  expect_match(out[1], "Summary of metrics for survey design")
  expect_match(out, "Data: 4 images, stratum all", all = FALSE)
  # Richness has the highest CV: 97.6% against 68.2% and 72.2%
  expect_match(out, "Most variable: richness \\(CV 97.6%\\)", all = FALSE)
  expect_match(out, "left out for that metric", all = FALSE)
})

test_that("summary works on a subset of the metric columns", {
  m <- su_metrics(metrics_data(), c("richness", "abundance", "density"))
  s <- summary(m[c("richness", "density")])
  expect_equal(s$metric, c("richness", "density"))
  expect_equal(s$mean[1], 1.75)
  expect_output(print(s), "Most variable")
  expect_error(summary(m["FileName"]), "No metric columns")
})

test_that("summary says when no CV can be worked out", {
  counts <- data.frame(image = c("a", "b"), sp = c(0, 0))
  meta <- data.frame(FileName = c("a", "b"), Area_seabed_m2 = c(5, 5))
  # Richness 0 and 0: mean 0, so no CV
  s <- summary(su_metrics(st4_data(counts, meta)))
  expect_true(is.na(s$cv))
  expect_equal(s$zeros, 2)
  expect_output(print(s), "No CV could be worked out")
})

# ---- Metrics added in #114 ---------------------------------------------------

# Runs `expr`, keeping its value and every warning message
with_warnings <- function(expr) {
  msgs <- character(0)
  value <- withCallingHandlers(expr, warning = function(w) {
    msgs <<- c(msgs, conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  list(value = value, warnings = msgs)
}

test_that("unbiased Simpson gives the right answers, NA below 2 individuals", {
  # 1 - sum n_i(n_i - 1) / (N(N - 1)):
  #   t1 (3, 1):       1 - (3*2 + 1*0) / (4*3) = 1 - 6/12 = 0.5
  #   t2 empty:        N(N - 1) = 0, so NA
  #   t3 (1, 1, 1, 1): 1 - 0 / (4*3) = 1
  #   t4 (5):          1 - 5*4 / (5*4) = 0
  res <- with_warnings(su_metrics(metrics_data(), "simpson_unb"))
  expect_match(res$warnings, "1 of 4 images have fewer than 2 individuals",
               all = FALSE)
  expect_equal(res$value$simpson_unb, c(0.5, NA, 1, 0))
})

test_that("Fisher's alpha matches vegan, NA where it has no meaning", {
  x <- metrics_data()
  # t2 has no individuals and t3 has one individual per taxon (S = N = 4),
  # so alpha is NA for both. t1 and t4 are as vegan gives them.
  res <- with_warnings(su_metrics(x, "fisher"))
  expect_match(res$warnings,
               "2 of 4 images have no individuals or only one individual",
               all = FALSE)
  out <- res$value
  expect_true(all(is.na(out$fisher[2:3])))
  expect_equal(out$fisher[c(1, 4)],
               unname(vegan::fisher.alpha(st4_comm(x)[c(1, 4), ])))
  # Check t1 against the formula S = alpha ln(1 + N / alpha), S = 2, N = 4
  a <- out$fisher[1]
  # (vegan solves for alpha to about 1e-6)
  expect_equal(a * log(1 + 4 / a), 2, tolerance = 1e-5)
})

test_that("renyi and tsallis give one column per scale", {
  out <- suppressWarnings(su_metrics(metrics_data(), c("renyi", "tsallis")))
  expect_equal(names(out), c("FileName", "renyi_0", "renyi_1", "renyi_2",
                             "tsallis_0", "tsallis_1", "tsallis_2"))
  # t1 (3, 1): p = 0.75, 0.25, sum p^2 = 0.625
  #   Renyi q = 0:   ln(S) = ln 2
  #   Renyi q = 1:   Shannon H' = -(0.75 ln 0.75 + 0.25 ln 0.25)
  #   Renyi q = 2:   ln(0.625) / (1 - 2) = -ln 0.625
  #   Tsallis q = 0: (1 - S) / (0 - 1) = S - 1 = 1
  #   Tsallis q = 2: (1 - 0.625) / (2 - 1) = 0.375
  h <- -(0.75 * log(0.75) + 0.25 * log(0.25))
  expect_equal(out$renyi_0[1], log(2))
  expect_equal(out$renyi_1[1], h)
  expect_equal(out$renyi_2[1], -log(0.625))
  expect_equal(out$tsallis_0[1], 1)
  expect_equal(out$tsallis_1[1], h)
  expect_equal(out$tsallis_2[1], 0.375)
})

test_that("other scales can be given in the name", {
  x <- metrics_data()
  out <- suppressWarnings(su_metrics(x, c("renyi_0.5", "tsallis_3")))
  expect_equal(names(out), c("FileName", "renyi_0.5", "tsallis_3"))
  expect_equal(out$renyi_0.5,
               as.numeric(suppressWarnings(vegan::renyi(st4_comm(x), scales = 0.5,
                                                        hill = FALSE))))
  expect_error(su_metrics(x, "renyi_"), "Unknown metric")
  expect_error(su_metrics(x, c("renyi", "renyi_1")), "unique")
})

test_that("new metrics match vegan on the dune data", {
  data("dune", package = "vegan", envir = environment())
  meta <- data.frame(FileName = rownames(dune), Area_seabed_m2 = 1)
  x <- st4_data(data.frame(site = rownames(dune), dune), meta)
  out <- su_metrics(x, c("simpson_unb", "fisher", "renyi_2", "tsallis_2"))
  # Every dune site has at least 2 individuals and fewer taxa than
  # individuals, so nothing is set to NA
  expect_equal(out$simpson_unb, unname(vegan::simpson.unb(dune)))
  expect_equal(out$fisher, unname(vegan::fisher.alpha(dune)))
  expect_equal(out$renyi_2,
               as.numeric(vegan::renyi(dune, scales = 2, hill = FALSE)))
  expect_equal(out$tsallis_2,
               as.numeric(vegan::tsallis(dune, scales = 2, hill = FALSE)))
})

test_that("new metrics work in curves, CVs and sample sizes", {
  x <- get_stratum(define_strata(synthetic_survey(), "Substratum"), "hard")
  m <- c("simpson_unb", "fisher", "renyi")
  cv <- suppressWarnings(metric_cv(x, m))
  expect_equal(cv$metric, c("simpson_unb", "fisher", "renyi_0", "renyi_1",
                            "renyi_2"))
  expect_true(all(is.finite(cv$cv)))
  n <- suppressWarnings(sample_size_data(x, delta = 40, metrics = m))
  expect_equal(nrow(n), 5)
  curves <- suppressWarnings(su_curve(x, m, times = 10, seed = 1))
  expect_setequal(unique(curves$metric), cv$metric)
  expect_equal(metric_label("renyi_2"), "Renyi (q = 2)")
  expect_equal(metric_label("fisher"), "Fisher's alpha")
})

test_that("column subsets of results print as plain tables (#128)", {
  x <- get_stratum(define_strata(synthetic_survey(), "Substratum"), "hard")
  cv <- metric_cv(x, c("richness", "density"))
  out <- capture.output(print(cv[, c("metric", "cv")]))
  expect_match(out[1], "metric +cv")
  n <- sample_size_data(x, delta = 40, metrics = c("richness", "density"))
  expect_no_error(capture.output(print(n[, c("metric", "n_delta_40")])))
  curves <- su_curve(x, "richness", times = 5, seed = 1)
  out <- capture.output(print(curves[1:3, c("images", "median")]))
  expect_length(out, 4)
  # Whole results and row subsets still print the full way
  expect_match(capture.output(print(curves[1:3, ]))[1],
               "Sample unit size curves")
})
