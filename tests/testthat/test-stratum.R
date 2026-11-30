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
  read_counts(counts, metadata)
}

test_that("keeps only the images in the stratum", {
  y <- select_stratum(strata_data(), "sand")

  expect_s3_class(y, c("su_images", "su_data"), exact = TRUE)
  expect_equal(rownames(y$comm), c("t2", "t3"))
  expect_equal(y$meta$FileName, c("t2", "t3"))
  expect_true(all(y$meta$Substratum == "sand"))
})

test_that("matches the stratum exactly, not partly", {
  # "hard" must not pick up "hard + sand"
  y <- select_stratum(strata_data(), "hard")
  expect_equal(rownames(y$comm), "t1")
})

test_that("keeps all taxa and the counts for kept images", {
  x <- strata_data()
  y <- select_stratum(x, "sand")
  expect_equal(colnames(y$comm), colnames(x$comm))
  expect_equal(y$comm, x$comm[c("t2", "t3"), ])
  # Sand images t2 and t3: asterias 0 + 1 = 1, cerianthid 3 + 1 = 4, total 5
  expect_equal(sum(y$comm), 5)
})

test_that("uses another column when given", {
  y <- select_stratum(strata_data(), "intermediate", by = "Habitat")
  expect_equal(rownames(y$comm), "t4")
  expect_equal(y$settings$by, "Habitat")
  expect_equal(y$settings$stratum, "intermediate")
})

test_that("strata split the data with nothing lost", {
  x <- strata_data()
  parts <- lapply(unique(x$meta$Substratum),
                  function(s) select_stratum(x, s))
  expect_equal(sum(vapply(parts, function(p) nrow(p$comm), numeric(1))),
               nrow(x$comm))
  expect_equal(sum(vapply(parts, function(p) sum(p$comm), numeric(1))),
               sum(x$comm))
})

test_that("keeps the unit type", {
  expect_equal(select_stratum(strata_data(), "sand")$settings$unit, "images")
})

test_that("print shows the stratum", {
  expect_output(print(select_stratum(strata_data(), "sand")),
                "Stratum: Substratum = sand")
})

test_that("stops on bad input", {
  x <- strata_data()
  expect_error(select_stratum(x, "mud"), "No images with Substratum = \"mud\"")
  expect_error(select_stratum(x, "mud"), "hard, hard \\+ sand, sand")
  expect_error(select_stratum(x, c("hard", "sand")), "single value")
  expect_error(select_stratum(x, "sand", by = "Depth"), "`Depth` not found")
  expect_error(select_stratum(data.frame(), "sand"), "su_data")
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
  read_counts(counts, metadata)
}

test_that("text strata give no warning", {
  expect_no_warning(select_stratum(coded_data(), "sand", by = "Substratum"))
})

test_that("numeric strata warn, as they may not be groups (#111)", {
  x <- coded_data()
  expect_warning(y <- select_stratum(x, 350, by = "Depth"),
                 "`Depth` holds numbers \\(6 distinct values\\)")
  # The selection still runs
  expect_equal(rownames(y$comm), "t1")
  # Text that all reads as numbers warns too
  expect_warning(select_stratum(x, "4", by = "Site"), "`Site` holds numbers")
})

test_that("factor and observer columns give no warning", {
  x <- coded_data()
  expect_no_warning(y <- select_stratum(x, "4", by = "Site_factor"))
  expect_equal(rownames(y$comm), c("t2", "t5"))
  # Observers are often numbered, so their column is not checked
  expect_no_warning(select_stratum(x, 1, by = "Observer"))
})
