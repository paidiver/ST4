# Small made-up data where the right answer is known
strata_data <- function() {
  counts <- data.frame(
    image = paste0("t", 1:6),
    asterias = c(2, 0, 1, 4, 0, 1),
    cerianthid = c(0, 3, 1, 0, 2, 1)
  )
  metadata <- data.frame(
    FileName = paste0("t", 1:6),
    Area_seabed_m2 = 7,
    Substratum = c("rock", "sand", "sand", "rock + sand", "mud", "sand"),
    Observer = c("O1", "O1", "O2", "O2", "O1", "O2"),
    Site = c(1, 4, 1, 4, 1, 4)
  )
  st4_data(counts, metadata)
}

test_that("a whole column makes one stratum per value", {
  x <- define_strata(strata_data(), "Substratum")
  s <- st4_settings(x)
  # Factor levels: mud, rock, rock + sand, sand
  expect_equal(names(s$strata), c("mud", "rock", "rock + sand", "sand"))
  expect_equal(s$n_strata, 4)
  expect_null(s$stratum)
  # All images are kept
  expect_equal(nrow(x), 6)
})

test_that("whole columns crossed make every combination, empty ones left out", {
  # 4 substrata x 2 observers = 8 combinations; with images: mud/O1,
  # rock/O1, sand/O1, rock + sand/O2, sand/O2 = 5
  expect_message(x <- define_strata(strata_data(), c("Substratum", "Observer")),
                 "3 of 8 combinations of Substratum, Observer have no images")
  expect_equal(names(st4_settings(x)$strata),
               c("mud / O1", "rock / O1", "sand / O1", "rock + sand / O2",
                 "sand / O2"))
  expect_equal(st4_settings(x)$n_strata, 5)
  # More than 2 columns: sand / O2 / 4 is t6 only
  y <- suppressMessages(define_strata(strata_data(),
                                      c("Substratum", "Observer", "Site")))
  expect_equal(get_stratum(y, "sand / O2 / 4")$FileName, "t6")
})

test_that("hand-picked strata: AND across columns, OR within one", {
  x <- suppressWarnings(define_strata(strata_data(),
    rock      = list(Substratum = "rock"),
    rock_sand = list(Substratum = c("rock", "sand")),
    sand_o1   = list(Substratum = "sand", Observer = "O1"),
    sand_o2   = list(Substratum = "sand", Observer = "O2")))
  # rock: t1 only; "rock + sand" (t4) is its own value, not matched
  expect_equal(get_stratum(x, "rock")$FileName, "t1")
  # rock or sand: t1, t2, t3, t6
  expect_equal(get_stratum(x, "rock_sand")$FileName, c("t1", "t2", "t3", "t6"))
  # sand and O1: t2; sand and O2: t3, t6
  expect_equal(get_stratum(x, "sand_o1")$FileName, "t2")
  expect_equal(get_stratum(x, "sand_o2")$FileName, c("t3", "t6"))
  expect_equal(st4_settings(x)$n_strata, 4)
})

test_that("strata can be mixed, and unnamed ones are named by definition", {
  # Observer and the sand/site 4 stratum share images: warning silenced
  x <- suppressWarnings(define_strata(strata_data(), "Observer",
                                      list(Substratum = "sand", Site = 4)))
  expect_equal(names(st4_settings(x)$strata),
               c("O1", "O2", "Substratum = sand & Site = 4"))
})

test_that("a warning is given when strata share images", {
  # rock (t1) is inside rock_sand (t1, t2, t3, t6): 1 image shared
  expect_warning(define_strata(strata_data(),
                               rock = list(Substratum = "rock"),
                               rock_sand = list(Substratum = c("rock", "sand"))),
                 "Strata share images: rock and rock_sand \\(1\\)")
  # Observers split the images, so no warning
  expect_no_warning(define_strata(strata_data(), "Observer"))
})

test_that("get_stratum keeps the images, all taxa, and the settings", {
  x <- define_strata(strata_data(), "Substratum")
  sand <- get_stratum(x, "sand")
  expect_s3_class(sand, c("st4_data", "data.frame"), exact = TRUE)
  expect_equal(sand$FileName, c("t2", "t3", "t6"))
  expect_equal(colnames(st4_comm(sand)), colnames(st4_comm(x)))
  # Sand t2, t3, t6: asterias 0 + 1 + 1 = 2, cerianthid 3 + 1 + 1 = 5
  expect_equal(sum(st4_comm(sand)), 7)
  expect_equal(st4_settings(sand)$stratum, "sand")
  expect_equal(st4_settings(sand)$n_strata, 4)
  # By number: the 4th stratum is sand
  expect_equal(get_stratum(x, 4)$FileName, sand$FileName)
  # One stratum: no name needed
  one <- define_strata(strata_data(), mud = list(Substratum = "mud"))
  expect_equal(get_stratum(one)$FileName, "t5")
})

test_that("strata from a whole column split the data with nothing lost", {
  x <- define_strata(strata_data(), "Substratum")
  parts <- lapply(names(st4_settings(x)$strata), function(s) get_stratum(x, s))
  expect_equal(sum(vapply(parts, nrow, integer(1))), nrow(x))
  expect_equal(sum(vapply(parts, function(p) sum(st4_comm(p)), numeric(1))),
               sum(st4_comm(x)))
})

test_that("print shows the strata and the chosen stratum", {
  x <- define_strata(strata_data(), "Observer")
  expect_output(print(x), "Strata compared: 2")
  expect_output(print(x), "O1 +3 +O1")
  expect_output(print(get_stratum(x, "O1")), "Stratum: Observer = O1")
  y <- define_strata(strata_data(), sand_o1 = list(Substratum = "sand",
                                                   Observer = "O1"))
  expect_output(print(get_stratum(y)),
                "Stratum: sand_o1 \\(Substratum = sand & Observer = O1\\)")
})

test_that("strata_table gives one row per stratum, a column per column used", {
  x <- suppressWarnings(define_strata(strata_data(), "Observer",
                                      rock = list(Substratum = "rock")))
  tab <- strata_table(x)
  expect_equal(tab$stratum, c("O1", "O2", "rock"))
  expect_equal(tab$images, c(3L, 3L, 1L))
  expect_equal(tab$Observer, c("O1", "O2", "(any)"))
  expect_equal(tab$Substratum, c("(any)", "(any)", "rock"))
})

test_that("define_strata stops on bad input", {
  x <- strata_data()
  expect_error(define_strata(x), "at least one stratum")
  expect_error(define_strata(x, "Depth"), "`Depth` can't hold strata")
  expect_error(define_strata(x, "FileName"), "`FileName` can't hold strata")
  expect_error(define_strata(x, list(Substratum = "gravel")),
               "Not in `Substratum`: gravel.*mud, rock, rock \\+ sand, sand")
  expect_error(define_strata(x, list(Substratum = "mud", Observer = "O2")),
               "No images in stratum")
  expect_error(define_strata(x, list("sand")), "list of column = values")
  expect_error(define_strata(x, list(Substratum = NA)), "not NA")
  expect_error(define_strata(x, rock = "Substratum"), "without a name")
  expect_error(define_strata(x, 42), "column name or a list")
  expect_error(define_strata(x, a = list(Substratum = "mud"),
                             a = list(Substratum = "rock")),
               "named more than once: a")
  expect_error(define_strata(data.frame(), "Substratum"), "ST4 data")
})

test_that("missing values in a column used stop with an error", {
  x <- strata_data()
  x$Observer[2] <- NA
  expect_error(define_strata(x, "Observer"),
               "1 images have no value in `Observer`")
  # Columns not used don't matter
  expect_no_error(define_strata(x, "Substratum"))
})

test_that("get_stratum stops on bad input", {
  x <- define_strata(strata_data(), "Observer")
  expect_error(get_stratum(strata_data(), "O1"), "No strata defined")
  expect_error(get_stratum(x), "`stratum` is needed, as 2 strata")
  expect_error(get_stratum(x, "O3"), "No stratum named `O3`.*O1, O2")
  expect_error(get_stratum(x, 3), "between 1 and 2")
  expect_error(get_stratum(x, c("O1", "O2")), "single name or number")
})

test_that("composite SUs can't be given strata", {
  x <- get_stratum(define_strata(strata_data(), "Observer"), "O1")
  sus <- build_sample_units(x, type = "images", size = 1, seed = 1)
  expect_error(define_strata(sus, "Observer"), "single images")
})

# 30 images with numeric strata of different kinds (#124)
numbers_data <- function() {
  counts <- data.frame(image = paste0("t", 1:30), a = rep(1:3, 10))
  metadata <- data.frame(
    FileName = paste0("t", 1:30),
    Area_seabed_m2 = 7,
    Site = rep(c(1, 4, 7), 10),                   # 10 images per code
    Site_text = rep(c("1", "4", "7"), 10),        # same, read as text
    Band = rep(c(100, 200, 300), each = 10),      # depth bands
    Depth = 350 + 1:30,                           # whole metres, all different
    Depth_dec = rep(c(350.5, 412.2, 488.9), 10)   # decimals, repeated
  )
  st4_data(counts, metadata)
}


test_that("strata_options lists each column, then its values", {
  x <- numbers_data()
  out <- strata_options(x)
  expect_s3_class(out, "strata_options")
  expect_named(out, c("column", "type", "value", "images"))
  # The id and area columns are left out
  expect_equal(unique(out$column),
               c("Site", "Site_text", "Band", "Depth", "Depth_dec"))
  # Site: the whole column (30 images), then levels 1, 4, 7 with 10 each
  site <- out[out$column == "Site", ]
  expect_equal(site$type, c("column", "value", "value", "value"))
  expect_equal(site$value, c(NA, "1", "4", "7"))
  expect_equal(site$images, c(30L, 10L, 10L, 10L))
  # Depth: 1 column row and 30 values with 1 image each
  expect_equal(sum(out$column == "Depth" & out$type == "value"), 30)
  # One column row per column
  expect_equal(out$column[out$type == "column"], unique(out$column))
})

test_that("strata_options keeps factor level order and lists NAs", {
  data("dune", package = "vegan", envir = environment())
  data("dune.env", package = "vegan", envir = environment())
  x <- suppressMessages(st4_data(single_table = cbind(dune, dune.env),
                                 taxa = names(dune)))
  out <- strata_options(x)
  # Moisture is a factor with levels 1, 2, 4, 5
  moisture <- out[out$column == "Moisture" & out$type == "value", ]
  expect_equal(moisture$value, c("1", "2", "4", "5"))
  expect_equal(out$images[out$column == "Use" & out$type == "column"], 20)

  y <- numbers_data()
  y$Site[1:2] <- NA
  site <- strata_options(y)
  site <- site[site$column == "Site", ]
  # t1 and t2 (sites 1 and 4) now missing: column 28 images;
  # values 9, 9, 10 and 2 NA. The NA row has type "value", the column row
  # has type "column".
  expect_equal(site$images, c(28L, 9L, 9L, 10L, 2L))
  expect_equal(site$type[is.na(site$value)], c("column", "value"))
})

test_that("strata_options prints the first n values per column", {
  printed <- capture.output(print(strata_options(numbers_data()), n = 5))
  expect_true("Site (column: 3 values, 30 images)" %in% printed)
  # Depth: 30 values, 5 shown, 25 more
  expect_true("Depth (column: 30 values, 30 images)" %in% printed)
  expect_true("  ... 25 more" %in% printed)
})

test_that("subsets of strata_options are plain data frames", {
  out <- strata_options(numbers_data())
  # 5 columns, so 5 rows of type "column"
  cols <- out[out$type == "column", ]
  expect_equal(class(cols), "data.frame")
  expect_equal(nrow(cols), 5)
  # Prints as a table, with no warnings
  expect_no_warning(capture.output(print(cols)))
  expect_equal(class(out[out$type == "value", ]), "data.frame")
})

test_that("define_strata gives st4_strata data that works as a data frame", {
  x0 <- strata_data()
  x <- define_strata(x0, "Observer")
  expect_equal(class(x), c("st4_strata", "st4_data", "data.frame"))
  # Same table as the data it came from
  expect_identical(as.data.frame(x), as.data.frame(x0))
  expect_equal(nrow(x), 6)
  expect_equal(x$Substratum, x0$Substratum)
  # Row subsets keep the strata
  y <- x[x$Site == 1, ]
  expect_s3_class(y, "st4_strata")
  # Site 1 is t1, t3, t5: O1 t1, t5; O2 t3
  expect_equal(strata_table(y)$images, c(2L, 1L))
  # Dropping a column the strata use drops the strata, not the data
  z <- x[, names(x) != "Observer"]
  expect_equal(class(z), c("st4_data", "data.frame"))
  expect_null(st4_settings(z)$strata)
})

test_that("get_stratum gives st4_data of one stratum", {
  x <- define_strata(strata_data(), "Observer")
  o1 <- get_stratum(x, "O1")
  expect_equal(class(o1), c("st4_data", "data.frame"))
  expect_output(print(o1), "Stratum: Observer = O1")
})

test_that("build_sample_units stops on several strata", {
  x <- define_strata(strata_data(), "Observer")
  expect_error(build_sample_units(x, type = "images", size = 2),
               "holds 2 strata. build_sample_units")
})

test_that("su_curve runs on every stratum, in one long table", {
  x <- define_strata(strata_data(), "Observer")
  curves <- su_curve(x, c("richness", "abundance"), times = 20, seed = 1)
  expect_s3_class(curves, "su_curve")
  expect_equal(names(curves)[1:3], c("stratum", "Observer", "images"))
  # 2 strata x 2 metrics x 3 images (each observer has 3 images)
  expect_equal(nrow(curves), 12)
  expect_equal(unique(curves$stratum), c("O1", "O2"))
  # The first stratum gives the same curves as on its own with the same seed
  o1 <- su_curve(get_stratum(x, "O1"), c("richness", "abundance"),
                 times = 20, seed = 1)
  expect_equal(curves$median[curves$stratum == "O1"], o1$median)
  expect_equal(attr(curves, "n_images"), c(O1 = 3L, O2 = 3L))
  expect_equal(attr(curves, "data"), "6 images in 2 strata (O1, O2)")
})

test_that("su_curve without replacement stops each curve at its stratum size", {
  # rock: 1 image (t1); sand: 3 images (t2, t3, t6)
  x <- define_strata(strata_data(), rock = list(Substratum = "rock"),
                     sand = list(Substratum = "sand"))
  expect_message(curves <- suppressWarnings(
    su_curve(x, "richness", times = 5, max_images = 3, replace = FALSE,
             seed = 1)), "Fewer images than `max_images` or `steps` in: rock")
  expect_equal(curves$images[curves$stratum == "rock"], 1)
  expect_equal(curves$images[curves$stratum == "sand"], 1:3)
})

test_that("metric_cv and sample_size_data run on every stratum", {
  x <- define_strata(strata_data(), "Observer")
  cv <- metric_cv(x, c("richness", "abundance"))
  expect_equal(names(cv)[1:3], c("stratum", "Observer", "metric"))
  expect_equal(cv$stratum, c("O1", "O1", "O2", "O2"))
  # Same numbers as each stratum on its own
  o2 <- metric_cv(get_stratum(x, "O2"), c("richness", "abundance"))
  expect_equal(cv$cv[cv$stratum == "O2"], o2$cv)

  out <- sample_size_data(x, delta = 100, metrics = "richness")
  # 2 strata defined, so 2 strata compared
  expect_equal(attr(out, "settings")$n_strata, 2)
  expect_equal(out$stratum, c("O1", "O2"))
  # O1 (t1, t2, t5): richness 1, 1, 1, so CV 0 and no n;
  # O2 (t3, t4, t6): richness 2, 1, 2
  expect_equal(out$cv[1], 0)
  expect_output(print(out), "Worst case: richness in O2")
})

test_that("results print the stratum, not the strata columns", {
  x <- define_strata(strata_data(), "Observer")
  printed <- capture.output(print(metric_cv(x, "richness")))
  expect_true(any(grepl("^ stratum +metric", printed)))
  expect_false(any(grepl("Observer +metric", printed)))
  curves <- su_curve(x, "richness", times = 5, seed = 1)
  expect_output(print(curves), "O2: richness")
  expect_output(print(curves), "View\\(as.data.frame\\(x\\)\\)")
  # One stratum: no stratum column printed
  one <- capture.output(print(metric_cv(get_stratum(x, "O1"), "richness")))
  expect_false(any(grepl("stratum +metric", one)))
})

test_that("warnings from each stratum are given once", {
  x <- define_strata(strata_data(), "Observer")
  noisy <- list(total = function(comm) {
    warning("noisy metric")
    rowSums(comm)
  })
  held <- character()
  withCallingHandlers(metric_cv(x, noisy), warning = function(w) {
    held <<- c(held, conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  expect_equal(sum(held == "noisy metric"), 1)
})

test_that("strata_table needs strata", {
  expect_error(strata_table(strata_data()), "No strata defined")
  # Kept on one stratum, for its settings
  x <- get_stratum(define_strata(strata_data(), "Observer"), "O1")
  expect_equal(strata_table(x)$stratum, c("O1", "O2"))
})

test_that("keep_runs works across strata and leaves the curves unchanged", {
  x <- define_strata(strata_data(), "Observer")
  a <- su_curve(x, "richness", times = 5, seed = 1)
  b <- su_curve(x, "richness", times = 5, seed = 1, keep_runs = TRUE)
  expect_equal(as.data.frame(a), as.data.frame(b)[names(a)],
               ignore_attr = TRUE)
  # O1 and O2 have 3 images each: 2 strata x 5 orders x 3 steps = 30 rows
  runs <- su_runs(b)
  expect_equal(nrow(runs), 30)
  expect_equal(unique(runs$stratum), c("O1", "O2"))
  expect_true("Observer" %in% names(runs))
})
