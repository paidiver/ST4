bodc_file <- function(name) {
  system.file("extdata", paste0("bodc_", name, ".csv"), package = "ST4")
}

bodc <- function() read_counts(bodc_file("counts"), bodc_file("metadata"))

test_that("the BODC files read and join", {
  x <- bodc()
  # 82 images in the interobserver comparison, one row per image and
  # observer: 82 * 2 = 164. Reviewer labels: 83 finds by Observer 1 and 90 by
  # Observer 2, 173 in all. 140 labels in the set plus 5 not in it: 145.
  expect_equal(nrow(x$comm), 164)
  expect_equal(sum(x$comm), 173)
  expect_equal(ncol(x$comm), 145)
  # No image areas are published, so each image is 1 m²
  expect_true(all(x$meta$Area_seabed_m2 == 1))
  expect_equal(unique(x$meta$Survey), "KM1808")
})

test_that("each image appears once for each observer (#101)", {
  x <- bodc()
  expect_equal(as.vector(table(x$meta$Observer)), c(82, 82))
  image <- sub("_O[12]$", "", x$meta$FileName)
  expect_true(all(table(image) == 2))
  found <- tapply(rowSums(x$comm), x$meta$Observer, sum)
  expect_equal(as.vector(found), c(83, 90))
  # Images an observer found nothing in have counts of 0 for them
  empty <- tapply(rowSums(x$comm) == 0, x$meta$Observer, sum)
  expect_equal(as.vector(empty), c(15, 10))
})

test_that("the labels file lists every count column", {
  x <- bodc()
  labels <- utils::read.csv(bodc_file("labels"), na.strings = "")
  expect_equal(labels$label, colnames(x$comm))
  expect_equal(sum(labels$in_label_set), 140)
  # Labels not in the published set have no taxonomic name
  expect_true(all(is.na(labels$lowest_taxonomic_name[!labels$in_label_set])))
})

test_that("image ids start with the date and time the image was taken", {
  meta <- utils::read.csv(bodc_file("metadata"))
  taken <- as.POSIXct(sub("_O[12]$", "", meta$FileName),
                      format = "%Y%m%d%H%M%S", tz = "UTC")
  expect_equal(format(taken, "%Y-%m-%d %H:%M:%S"), meta$Datetime)
  # Cruise KM1808 ran from 14 May to 16 June 2018
  expect_true(all(taken >= as.POSIXct("2018-05-14", tz = "UTC") &
                    taken < as.POSIXct("2018-06-17", tz = "UTC")))
})
