# Small made-up data where the right answer is known
strata_data <- function() {
  counts <- data.frame(
    image = c("t1", "t2", "t3", "t4"),
    asterias = c(2, 0, 1, 4),
    cerianthid = c(0, 3, 1, 0)
  )
  metadata <- data.frame(
    FileName = c("t1", "t2", "t3", "t4"),
    Area_seabed_m2 = c(7.4, 6.9, 7.1, 7.0),
    Substratum = c("hard", "sand", "sand", "hard + sand"),
    Habitat = c("hard", "sand", "sand", "intermediate")
  )
  st4_data(counts, metadata)
}

test_that("keeps only the images in the stratum", {
  y <- select_stratum(strata_data(), "sand", by = "Substratum")

  expect_s3_class(y, c("st4_data", "data.frame"), exact = TRUE)
  expect_equal(rownames(st4_comm(y)), c("t2", "t3"))
  expect_equal(y$FileName, c("t2", "t3"))
  expect_true(all(y$Substratum == "sand"))
})

test_that("matches the stratum exactly, not partly", {
  # "hard" must not pick up "hard + sand"
  y <- select_stratum(strata_data(), "hard", by = "Substratum")
  expect_equal(rownames(st4_comm(y)), "t1")
})

test_that("keeps all taxa and the counts for kept images", {
  x <- strata_data()
  y <- select_stratum(x, "sand", by = "Substratum")
  expect_equal(colnames(st4_comm(y)), colnames(st4_comm(x)))
  expect_equal(st4_comm(y), st4_comm(x)[c("t2", "t3"), ])
  # Sand images t2 and t3: asterias 0 + 1 = 1, cerianthid 3 + 1 = 4, total 5
  expect_equal(sum(st4_comm(y)), 5)
})

test_that("uses another column when given", {
  y <- select_stratum(strata_data(), "intermediate", by = "Habitat")
  expect_equal(rownames(st4_comm(y)), "t4")
  expect_equal(st4_settings(y)$by, "Habitat")
  expect_equal(st4_settings(y)$stratum, "intermediate")
})

test_that("strata split the data with nothing lost", {
  x <- strata_data()
  parts <- lapply(unique(x$Substratum),
                  function(s) select_stratum(x, s, by = "Substratum"))
  expect_equal(sum(vapply(parts, function(p) nrow(st4_comm(p)), numeric(1))),
               nrow(st4_comm(x)))
  expect_equal(sum(vapply(parts, function(p) sum(st4_comm(p)), numeric(1))),
               sum(st4_comm(x)))
})

test_that("keeps the unit type", {
  expect_equal(st4_settings(select_stratum(strata_data(), "sand", by = "Substratum"))$unit, "images")
})

test_that("print shows the stratum", {
  expect_output(print(select_stratum(strata_data(), "sand", by = "Substratum")),
                "Stratum: Substratum = sand")
})

test_that("stops on bad input", {
  x <- strata_data()
  expect_error(select_stratum(x, "mud", by = "Substratum"), "No images with Substratum = \"mud\"")
  expect_error(select_stratum(x, "mud", by = "Substratum"), "hard, hard \\+ sand, sand")
  expect_error(select_stratum(x, c("hard", "sand"), by = "Substratum"), "single value")
  expect_error(select_stratum(x, "sand", by = "Depth"), "`Depth` not found")
  expect_error(select_stratum(data.frame(), "sand"), "ST4 data from st4_data")
})

test_that("by is required, and the error lists the columns (#102)", {
  x <- strata_data()
  expect_error(select_stratum(x, "sand"),
               "`by` is needed.*Columns in the metadata: Substratum, Habitat")
  expect_error(select_stratum(x, "sand", by = "Depth"),
               "Column `Depth` not found.*Substratum, Habitat")
  # Any column can be used
  y <- select_stratum(x, "sand", by = "Habitat")
  expect_equal(rownames(st4_comm(y)), c("t2", "t3"))
})

# Metadata with strata columns of different kinds
coded_data <- function() {
  counts <- data.frame(image = paste0("t", 1:6), a = c(2, 0, 1, 4, 1, 3))
  metadata <- data.frame(
    FileName = paste0("t", 1:6),
    Area_seabed_m2 = 7,
    Substratum = c("hard", "sand", "sand", "hard", "sand", "hard"),
    Depth = c(350, 412, 488, 351, 530, 602),
    Site = c("1", "4", "7", "1", "4", "7"),
    Observer = c(1, 2, 1, 2, 1, 2)
  )
  metadata$Site_factor <- factor(metadata$Site)
  st4_data(counts, metadata)
}

test_that("text strata give no warning", {
  expect_no_warning(select_stratum(coded_data(), "sand", by = "Substratum"))
})

test_that("numeric strata warn, as they may not be groups (#111)", {
  x <- coded_data()
  expect_warning(y <- select_stratum(x, 350, by = "Depth"),
                 "`Depth` holds numbers \\(6 distinct values\\)")
  # The selection still runs
  expect_equal(rownames(st4_comm(y)), "t1")
  # Text that all reads as numbers warns too, when it isn't shared by many
  # images: here 3 site codes over 6 images, 2 images each
  expect_warning(select_stratum(x, "4", by = "Site"), "`Site` holds numbers")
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

test_that("whole numbers shared by many images are taken as codes (#124)", {
  x <- numbers_data()
  # 30 images / 3 values = 10 per value, at least 5: codes, no warning
  expect_no_warning(y <- select_stratum(x, 4, by = "Site"))
  expect_equal(nrow(st4_comm(y)), 10)
  expect_no_warning(select_stratum(x, "4", by = "Site_text"))
  expect_no_warning(select_stratum(x, 200, by = "Band"))
})

test_that("decimals and mostly-unique numbers still warn (#124)", {
  x <- numbers_data()
  # 30 images / 30 values = 1 per value: measurements
  expect_warning(select_stratum(x, 351, by = "Depth"),
                 "`Depth` holds numbers \\(30 distinct values\\)")
  # Decimals warn even when repeated
  expect_warning(select_stratum(x, 350.5, by = "Depth_dec"),
                 "`Depth_dec` holds numbers")
})

test_that("factor and observer columns give no warning", {
  x <- coded_data()
  expect_no_warning(y <- select_stratum(x, "4", by = "Site_factor"))
  expect_equal(rownames(st4_comm(y)), c("t2", "t5"))
  # Observers are often numbered, so their column is not checked
  expect_no_warning(select_stratum(x, 1, by = "Observer"))
})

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
