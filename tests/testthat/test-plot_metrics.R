# Small made-up data where the right answer is known
plot_data <- function() {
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
  get_stratum(define_strata(st4_data(counts, metadata,
                                     data_citation = "Test images"),
                            "Substratum"), "sand")
}

# Runs a plot at a few device sizes and checks the text size is put back
expect_plots <- function(make_plot) {
  for (size in list(c(14, 9), c(9, 5.75), c(5, 4))) {
    grDevices::pdf(NULL, width = size[1], height = size[2])
    expect_no_error(make_plot())
    expect_equal(graphics::par("cex"), 1)
    grDevices::dev.off()
  }
}

test_that("su_metrics results keep a description of the data", {
  m <- su_metrics(plot_data(), c("richness", "abundance"))
  expect_s3_class(m, "su_metrics")
  expect_s3_class(m, "data.frame")
  expect_equal(attr(m, "data"), "6 images, stratum Substratum = sand")
  expect_equal(attr(m, "unit"), "images")
  expect_equal(attr(m, "data_citation"), "Test images")
})

test_that("plot of su_metrics works", {
  m <- suppressWarnings(su_metrics(plot_data(), c("richness", "density",
                                                  "shannon", "invsimpson")))
  expect_plots(function() plot(m))
  expect_plots(function() plot(m, metrics = "richness"))
  expect_error(plot(m, metrics = "pielou"), "not in the results")
})

test_that("plot of metric_cv works alone and compared", {
  x <- plot_data()
  images <- metric_cv(x, c("richness", "abundance"))
  sus <- metric_cv(build_sample_units(x, type = "images", size = 2, seed = 1),
                   c("richness", "abundance"))
  expect_plots(function() plot(images))
  expect_plots(function() plot(images, sus))
  expect_error(plot(images, data.frame()), "metric_cv object")
})

test_that("plot of sample_size_data works, including more than max_n", {
  x <- plot_data()
  out <- sample_size_data(x, delta = c(20, 100),
                          metrics = c("richness", "abundance"), max_n = 10)
  expect_plots(function() plot(out))
})

test_that("helpers split the data description", {
  data <- "160 images, stratum Substratum = sand"
  expect_equal(describe_units(data), "160 images")
  expect_equal(describe_data_stratum(data), "Substratum = sand")
  expect_equal(format_bar_values(matrix(c(12.34, NA)), "%"),
               matrix(c("12.3%", "NA")))
})

test_that("plots don't show the data citation (#103)", {
  # plot_data() is cited as "Test images". Draw every plot of it to an
  # uncompressed PDF, where the text drawn can be read back.
  x <- plot_data()
  curves <- suppressWarnings(su_curve(x, "richness", times = 10, seed = 1))
  file <- withr::local_tempfile(fileext = ".pdf")
  grDevices::pdf(file, compress = FALSE)
  plot(suppressWarnings(su_metrics(x, "richness")))
  plot(metric_cv(x, "richness"))
  plot(sample_size_data(x, delta = 50))
  plot(curves)
  grDevices::dev.off()
  pdf_text <- readLines(file, warn = FALSE)
  # Kerning can split a string in the PDF, e.g. [(Data: T) 120 (est images)]
  expect_false(any(grepl("Data:|est images", pdf_text, useBytes = TRUE)))
  # The package version is still drawn
  expect_true(any(grepl("ST4", pdf_text, useBytes = TRUE)))
  # The SUs needed plot says to design for the longest bar
  expect_true(any(grepl("longest bar", pdf_text, useBytes = TRUE)))
})

test_that("each plot is on its own page, not drawn over the last one (#71)", {
  x <- plot_data()
  curves <- suppressWarnings(su_curve(x, c("richness", "abundance"),
                                      times = 10, seed = 1))
  plots <- list(
    function() plot(sample_size_table()),
    function() plot(curves),
    function() plot(suppressWarnings(su_metrics(x, c("richness", "abundance")))),
    function() plot(metric_cv(x, "richness")),
    function() plot(sample_size_data(x, delta = 50))
  )
  file <- withr::local_tempfile(fileext = ".pdf")
  grDevices::pdf(file, compress = FALSE)
  for (p in plots) p()
  graphics::plot(1:3) # an ordinary plot afterwards gets its own page too
  grDevices::dev.off()
  pdf_text <- readLines(file, warn = FALSE)
  n_pages <- sum(grepl("/Type /Page$|/Type /Page ", pdf_text, useBytes = TRUE))
  expect_equal(n_pages, length(plots) + 1)
})

test_that("the CV plot key names strata when the unit counts match (#101)", {
  x <- st4_data(
    system.file("extdata", "bodc_counts.csv", package = "ST4"),
    system.file("extdata", "bodc_metadata.csv", package = "ST4"))
  o1 <- metric_cv(get_stratum(define_strata(x, "Observer"), "Observer 1"), "richness")
  o2 <- metric_cv(get_stratum(define_strata(x, "Observer"), "Observer 2"), "richness")
  file <- withr::local_tempfile(fileext = ".pdf")
  grDevices::pdf(file, compress = FALSE)
  plot(o1, o2)
  grDevices::dev.off()
  pdf_text <- readLines(file, warn = FALSE)
  # Both have 82 images, so the key gives the strata. Kerning splits the
  # text in the PDF, e.g. [(Obser) -30 (v) 25 (er = Obser) -30 (v) 25 (er 1)]
  key <- grep("er = Obser", pdf_text, value = TRUE, useBytes = TRUE)
  expect_length(key, 2)
  expect_match(key[1], "er 1\\)")
  expect_match(key[2], "er 2\\)")
  expect_false(any(grepl("82 images", pdf_text, useBytes = TRUE)))
})
