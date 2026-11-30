# Made-up metadata:
#   s1-s5   Substratum sand,          Habitat sand
#   c1-c4   Substratum coarse,        Habitat coarse
#   m1-m3   Substratum sand + hard,   Habitat intermediate
#   h1      Substratum hard,          Habitat hard
observer_meta <- function() {
  data.frame(
    FileName = c(paste0("s", 1:5), paste0("c", 1:4), paste0("m", 1:3), "h1"),
    Area_seabed_m2 = 7,
    Substratum = rep(c("sand", "coarse", "sand + hard", "hard"),
                     c(5, 4, 3, 1)),
    Habitat = rep(c("sand", "coarse", "intermediate", "hard"), c(5, 4, 3, 1))
  )
}

test_that("each observer gets an equal share of each tag", {
  out <- assign_observers(observer_meta(), c("sand", "coarse"), 2, seed = 1)
  expect_s3_class(out, "observer_split")
  # 5 sand + 4 coarse images, each dealt out once
  expect_setequal(out$FileName, c(paste0("s", 1:5), paste0("c", 1:4)))
  expect_false(anyDuplicated(out$FileName) > 0)
  tab <- table(out$Group, out$Observer)
  # Sand: 5 images over 2 observers, 3 and 2. Coarse: 4 images, 2 and 2
  expect_equal(sort(as.vector(tab["sand", ])), c(2, 3))
  expect_equal(as.vector(tab["coarse", ]), c(2, 2))
})

test_that("the odd images left over don't all go to the same observer", {
  # 3 groups of 1 image each, 3 observers: the first observer dealt to moves
  # on each time, so each observer gets one image
  meta <- data.frame(FileName = c("a", "b", "c"), Area_seabed_m2 = 1,
                     Substratum = c("sand", "coarse", "hard"))
  out <- assign_observers(meta, c("sand", "coarse", "hard"), 3, seed = 1)
  expect_equal(as.vector(table(out$Observer)), c(1, 1, 1))
})

test_that("tags are found in any column, and 'all' needs every tag", {
  meta <- observer_meta()
  # "sand" is in both columns for s1-s5, but each image is picked once
  out <- assign_observers(meta, "sand", 2, seed = 1)
  expect_setequal(out$FileName, paste0("s", 1:5))
  # Only in the Habitat column
  out <- assign_observers(meta, "intermediate", 2, columns = "Habitat",
                          seed = 1)
  expect_setequal(out$FileName, paste0("m", 1:3))
  # "all": images that are sand + hard substratum and intermediate habitat
  out <- assign_observers(meta, c("sand + hard", "intermediate"), 2,
                          match = "all", seed = 1)
  expect_setequal(out$FileName, paste0("m", 1:3))
  # Grouped by the tags each image has, joined by " & "
  expect_equal(unique(out$Group), "sand + hard & intermediate")
  expect_error(assign_observers(meta, c("sand", "coarse"), 2, match = "all"),
               "No images have all of the tags")
})

test_that("shared images go to every observer", {
  out <- assign_observers(observer_meta(), c("sand", "coarse"),
                          c("A", "B", "C"), share = TRUE, n_shared = 2,
                          seed = 1)
  shared <- out[out$Shared, ]
  # 2 shared images from each of 2 groups, each seen by all 3 observers
  expect_equal(length(unique(shared$FileName)), 4)
  expect_true(all(table(shared$FileName) == 3))
  # The rest are dealt out once: 3 sand + 2 coarse
  rest <- out[!out$Shared, ]
  expect_equal(nrow(rest), 5)
  expect_false(anyDuplicated(rest$FileName) > 0)
  expect_length(intersect(rest$FileName, shared$FileName), 0)
  # A group smaller than n_shared is shared whole: h1 is the only hard image
  out <- assign_observers(observer_meta(), "hard", 2, share = TRUE,
                          n_shared = 5, seed = 1)
  expect_equal(out$FileName, c("h1", "h1"))
  expect_true(all(out$Shared))
})

test_that("tags not in the data are named, and counted as 0", {
  meta <- observer_meta()
  expect_warning(out <- assign_observers(meta, c("sand", "Sand"), 2, seed = 1),
                 "No images have the tag\\(s\\) \"Sand\"")
  printed <- capture.output(print(out))
  expect_match(printed, "Sand", all = FALSE)
  counts <- images_per_tag(out)
  expect_equal(unname(counts[, "Sand"]), c(0, 0))
  expect_equal(sum(counts[, "sand"]), 5)
})

test_that("works on su_data, and the same seed gives the same split", {
  x <- synthetic_survey()
  a <- assign_observers(x, c("sand", "coarse"), 2, seed = 3)
  b <- assign_observers(x, c("sand", "coarse"), 2, seed = 3)
  expect_equal(a, b)
  # 160 sand and 150 coarse images in the synthetic data
  expect_equal(nrow(a), 310)
  counts <- images_per_tag(a)
  expect_equal(unname(counts[, "sand"]), c(80, 80))
  expect_equal(unname(counts[, "coarse"]), c(75, 75))
  # A row subset prints the counts of its own rows
  printed <- capture.output(print(head(a, 3)))
  expect_match(printed, "Images: 3,", all = FALSE)
})

test_that("checks its inputs", {
  meta <- observer_meta()
  expect_error(assign_observers(meta, "sand", 1), "at least 2")
  expect_error(assign_observers(meta, "sand", c("A", "A")), "all different")
  expect_error(assign_observers(meta, 3, 2), "`tags` must be text")
  expect_error(assign_observers(meta, "sand", 2, columns = "Depth"),
               "Columns not found")
  expect_error(assign_observers(meta, "sand", 2, id = "Image"),
               "Column `Image` not found")
  expect_error(assign_observers(list(), "sand", 2), "data frame")
  # (with a warning naming "mud" too)
  expect_error(suppressWarnings(assign_observers(meta, "mud", 2)),
               "No images have any of the tags")
})
