# Small made-up tables where the right answer is known

counts_df <- function() {
  data.frame(
    image = c("t1", "t2", "t3"),
    asterias = c(2, 0, 1),
    cerianthid = c(0, 3, 1)
  )
}

metadata_df <- function() {
  data.frame(
    FileName = c("t3", "t1", "t2"),
    Area_seabed_m2 = c(7.1, 7.4, 6.9),
    Substratum = c("sand", "hard", "sand")
  )
}

test_that("joins by image id, not by row order", {
  x <- st4_data(counts_df(), metadata_df())

  expect_s3_class(x, c("st4_data", "data.frame"), exact = TRUE)
  expect_equal(rownames(st4_comm(x)), c("t1", "t2", "t3"))
  expect_equal(x$FileName, c("t1", "t2", "t3"))
  # metadata lists t3, t1, t2, so after the join the areas move to
  # t1 = 7.4, t2 = 6.9, t3 = 7.1
  expect_equal(x$Area_seabed_m2, c(7.4, 6.9, 7.1))
  expect_equal(x$Substratum, c("hard", "sand", "sand"))
  expect_equal(unname(st4_comm(x)[, "cerianthid"]), c(0, 3, 1))
})

test_that("keeps the totals", {
  x <- st4_data(counts_df(), metadata_df())
  # Counts: asterias 2 + 0 + 1 = 3, cerianthid 0 + 3 + 1 = 4, total 7
  expect_equal(sum(st4_comm(x)), 7)
  # Area: 7.1 + 7.4 + 6.9 = 21.4
  expect_equal(sum(x$Area_seabed_m2), 21.4)
  expect_equal(dim(st4_comm(x)), c(3, 2))
})

test_that("reads CSV files and drops blank-named columns", {
  counts_file <- withr::local_tempfile(fileext = ".csv")
  meta_file <- withr::local_tempfile(fileext = ".csv")
  # write.csv adds a blank-named row number column, like Jen's files
  c_df <- counts_df()
  rownames(c_df) <- c_df$image
  utils::write.csv(c_df[-1], counts_file)
  utils::write.csv(metadata_df(), meta_file)

  x <- st4_data(counts_file, meta_file)
  expect_equal(rownames(st4_comm(x)), c("t1", "t2", "t3"))
  expect_equal(names(st4_meta(x)), c("FileName", "Area_seabed_m2", "Substratum"))
})

test_that("uses other column names when given", {
  m <- metadata_df()
  names(m)[1:2] <- c("image_id", "area")
  x <- st4_data(counts_df(), m, id = "image_id", area = "area")
  expect_equal(st4_settings(x)$id, "image_id")
  expect_equal(st4_settings(x)$area, "area")
})

test_that("stops when image ids do not match", {
  m <- metadata_df()
  m$FileName[1] <- "t9"
  expect_error(st4_data(counts_df(), m), "do not match")
  expect_error(st4_data(counts_df(), m), "t3")
  expect_error(st4_data(counts_df(), m), "t9")
})

test_that("stops on repeated image ids", {
  m <- rbind(metadata_df(), metadata_df()[1, ])
  expect_error(st4_data(counts_df(), m), "repeated in the metadata")
})

test_that("stops on bad counts", {
  bad <- counts_df()
  bad$asterias[1] <- -1
  expect_error(st4_data(bad, metadata_df()), "whole numbers")
  bad$asterias[1] <- 1.5
  expect_error(st4_data(bad, metadata_df()), "whole numbers")
  bad$asterias[1] <- NA
  expect_error(st4_data(bad, metadata_df()), "whole numbers")
  expect_error(st4_data(counts_df()[1], metadata_df()), "taxon column")
})

test_that("stops on bad metadata", {
  m <- metadata_df()
  m$Area_seabed_m2[2] <- 0
  expect_error(st4_data(counts_df(), m), "Area_seabed_m2")
  expect_error(st4_data(counts_df(), metadata_df(), area = "nope"),
               "`nope` not found")
  expect_error(st4_data(counts_df(), "no_such_file.csv"), "not found")
  expect_error(st4_data(counts_df(), 42), "data frame or a file path")
})

test_that("print gives a summary", {
  x <- st4_data(counts_df(), metadata_df())
  expect_output(print(x), "Stratum: all \\(none selected\\)")
  expect_output(print(x), "^ST4 data: 3 images, 2 taxa, 7 individuals")
  expect_output(print(x), "Metadata columns: FileName, Area_seabed_m2, Substratum")
})

test_that("has a data citation, by default 'No Data Citation'", {
  x <- st4_data(counts_df(), metadata_df())
  expect_equal(st4_settings(x)$data_citation, "No Data Citation")
  expect_output(print(x), "Data citation: No Data Citation")

  y <- st4_data(counts_df(), metadata_df(),
                   data_citation = "  Made-up example images  ")
  # Spaces at either end are trimmed
  expect_equal(st4_settings(y)$data_citation, "Made-up example images")
})

test_that("the data citation cannot be removed or left empty", {
  for (bad in list("", "   ", NA_character_, NULL, character(0),
                   c("a", "b"), 42)) {
    expect_error(st4_data(counts_df(), metadata_df(), data_citation = bad),
                 "data_citation")
  }
})

test_that("the data citation is carried through later steps", {
  x <- st4_data(counts_df(), metadata_df(), data_citation = "Survey X")
  y <- get_stratum(define_strata(x, "Substratum"), "sand")
  expect_equal(st4_settings(y)$data_citation, "Survey X")
  expect_output(print(metric_cv(y)), "Data citation: Survey X")
  expect_output(print(sample_size_data(y, delta = 50)),
                "Data citation: Survey X")
})

# ---- Input types -------------------------------------------------------------

test_that("the counts id column can be named, and needn't come first", {
  # FileName is the last column, so it's used by name, not by position
  counts <- counts_df()[c("asterias", "cerianthid", "image")]
  names(counts)[3] <- "FileName"
  x <- st4_data(counts, metadata_df())
  expect_equal(st4_settings(x)$taxa, c("asterias", "cerianthid"))
  expect_equal(sum(st4_comm(x)), 7)
})

test_that("reads one table holding counts and metadata, with taxa named", {
  both <- merge(metadata_df(), setNames(counts_df(), c("FileName",
                                                       "asterias",
                                                       "cerianthid")))
  x <- st4_data(single_table = both, taxa = c("asterias", "cerianthid"))
  expect_equal(st4_settings(x)$taxa, c("asterias", "cerianthid"))
  expect_equal(names(st4_meta(x)), c("FileName", "Area_seabed_m2",
                                     "Substratum"))
  # Same as from two tables: 7 individuals, t2 has 3 cerianthids
  y <- st4_data(counts_df(), metadata_df())
  expect_equal(st4_comm(x)[rownames(st4_comm(y)), ], st4_comm(y))
  expect_error(st4_data(single_table = both), "`taxa` is needed")
  expect_error(st4_data(single_table = both, taxa = "ophiuroid"),
               "not found in `single_table`: ophiuroid")
  expect_error(st4_data(counts_df(), single_table = both, taxa = "asterias"),
               "not both")
})

test_that("asks for both tables, or a single table", {
  expect_error(st4_data(counts_df()), "`counts` and `metadata`.*single_table")
  expect_error(st4_data(counts_df(), metadata_df(), taxa = "asterias"),
               "only for `single_table`")
})

test_that("reads tibbles, tab-separated and xlsx files", {
  skip_if_not_installed("tibble")
  x <- st4_data(tibble::as_tibble(counts_df()),
                tibble::as_tibble(metadata_df()))
  expect_s3_class(x, c("st4_data", "data.frame"), exact = TRUE)
  expect_equal(sum(st4_comm(x)), 7)

  tsv <- withr::local_tempfile(fileext = ".tsv")
  utils::write.table(metadata_df(), tsv, sep = "\t", row.names = FALSE)
  expect_equal(st4_data(counts_df(), tsv)$Area_seabed_m2, c(7.4, 6.9, 7.1))

  skip_if_not_installed("readxl")
  skip_if_not_installed("writexl")
  xlsx <- withr::local_tempfile(fileext = ".xlsx")
  writexl::write_xlsx(counts_df(), xlsx)
  expect_equal(sum(st4_comm(st4_data(xlsx, metadata_df()))), 7)

  json <- withr::local_tempfile(fileext = ".json")
  writeLines("{}", json)
  expect_error(st4_data(json, metadata_df()), "Can't read `counts`")
})

test_that("taxon names must differ from metadata column names", {
  counts <- counts_df()
  names(counts)[2] <- "Substratum"
  expect_error(st4_data(counts, metadata_df()),
               "both the counts and the metadata: Substratum")
})

# ---- Behaves as a data frame -------------------------------------------------

test_that("works as a data frame, and subsets keep the ST4 settings", {
  x <- st4_data(counts_df(), metadata_df(), data_citation = "Test")
  expect_true(is.data.frame(x))
  expect_equal(dim(x), c(3, 5))
  # Rows: still ST4 data, with its settings
  sand <- x[x$Substratum == "sand", ]
  expect_s3_class(sand, "st4_data")
  expect_equal(st4_settings(sand)$data_citation, "Test")
  expect_equal(sum(st4_comm(sand)), 5)
  # Dropping a taxon or the area column gives a plain data frame
  expect_equal(class(x[, c("FileName", "asterias")]), "data.frame")
  expect_equal(class(as.data.frame(x)), "data.frame")
  expect_null(attr(as.data.frame(x), "st4"))
  # A single column is just a vector
  expect_equal(x[["asterias"]], c(2, 0, 1))
  expect_error(su_metrics(as.data.frame(x)), "ST4 data from st4_data")
})

# ---- iFDO / BODC files -------------------------------------------------------

ifdo_file <- function(name) {
  system.file("extdata", paste0("synthetic_ifdo_", name, ".xlsx"),
              package = "ST4")
}

test_that("iFDO files give the same counts as the synthetic CSVs", {
  skip_if_not_installed("readxl")
  csv <- synthetic_survey()
  expect_message(
    x <- st4_data(ifdo_file("annotations"), ifdo_file("images"),
                  labels = ifdo_file("labels")),
    "Counting the 3220 reviewed annotations"
  )
  expect_s3_class(x, "st4_data")
  expect_equal(st4_settings(x)$id, "image-filename")
  expect_equal(st4_settings(x)$area, "image-area-square-meter")
  # 600 images, 40 labels, 3220 individuals, as in the CSVs
  expect_equal(dim(st4_comm(x)), c(600, 40))
  expect_equal(st4_comm(x)[rownames(st4_comm(csv)), colnames(st4_comm(csv))],
               st4_comm(csv))
  # Strata columns kept as in the file; the site code is a number
  expect_setequal(unique(x$StratumType3), c(1, 4, 7))
  expect_setequal(get_stratum(define_strata(x, "StratumType1"), "sand")$`image-filename`,
               get_stratum(define_strata(csv, "Substratum"), "sand")$FileName)
})

test_that("creator picks one observer's own labels", {
  skip_if_not_installed("readxl")
  # Observer 1's labels include "taxon_99" and "Taxon_05", not in the set
  expect_warning(
    x <- st4_data(ifdo_file("annotations"), ifdo_file("images"),
                  labels = ifdo_file("labels"), creator = "Observer 1"),
    "not in the label set: .*taxon_99"
  )
  # The 40 labels in the set, plus the ones not in it
  expect_equal(utils::head(st4_settings(x)$taxa, 40),
               sprintf("taxon_%02d", 1:40))
  expect_true(all(c("taxon_99", "Taxon_05") %in% st4_settings(x)$taxa))
  # Every image is in the data, even those Observer 2 annotated (0 here)
  expect_equal(nrow(x), 600)
  expect_error(st4_data(ifdo_file("annotations"), ifdo_file("images"),
                        creator = "Observer 9"),
               "No annotations by \"Observer 9\"")
})

test_that("annotations can be a plain table, one row per individual", {
  ann <- data.frame(`image-filename` = c("t1", "t1", "t2", "t3"),
                    `annotation-label-name` = c("asterias", "asterias",
                                                "cerianthid", "asterias"),
                    check.names = FALSE)
  x <- st4_data(ann, metadata_df())
  # Rows in metadata order (t3, t1, t2). t1: 2 asterias; t2: 1
  # cerianthid; t3: 1 asterias
  expect_equal(x$FileName, c("t3", "t1", "t2"))
  expect_equal(st4_comm(x)[c("t1", "t2", "t3"), "asterias"],
               c(t1 = 2, t2 = 0, t3 = 1))
  expect_equal(st4_comm(x)[c("t1", "t2", "t3"), "cerianthid"],
               c(t1 = 0, t2 = 1, t3 = 0))
  # Labels set the columns: "ophiuroid" has no annotations, so all 0
  x <- st4_data(ann, metadata_df(),
                labels = c("asterias", "cerianthid", "ophiuroid"))
  expect_equal(unname(st4_comm(x)[, "ophiuroid"]), c(0, 0, 0))
  # An annotated image missing from the metadata is left out, with a warning
  ann$`image-filename`[4] <- "t9"
  expect_warning(st4_data(ann, metadata_df()), "not in the metadata.*t9")
  expect_error(st4_data(counts_df(), metadata_df(), creator = "A"),
               "only for annotations")
})

# ---- Data without ids or areas -----------------------------------------------

test_that("row names are used as ids, as in vegan's dune data", {
  skip_if_not_installed("vegan")
  data("dune", "dune.env", package = "vegan", envir = environment())
  # One table, ids only in the row names, no area column
  expect_message(
    expect_message(
      x <- st4_data(single_table = cbind(dune, dune.env), taxa = names(dune)),
      "row names as image ids"),
    "No seabed area column")
  expect_equal(x$FileName, rownames(dune))
  expect_equal(st4_settings(x)$taxa, names(dune))
  expect_null(st4_settings(x)$area)
  # Two tables give the same
  y <- suppressMessages(st4_data(dune, dune.env))
  expect_equal(st4_comm(y), st4_comm(x))
})

test_that("without areas, metrics work but density and SUs by area don't", {
  meta <- metadata_df()[-2]
  x <- suppressMessages(st4_data(counts_df(), meta))
  expect_false(has_area(x))
  expect_output(print(x), "7 individuals\n")
  expect_equal(su_metrics(x, "abundance")$abundance, c(2, 3, 2))
  expect_error(su_metrics(x, "density"), "Density needs a seabed area")
  expect_error(build_sample_units(x, type = "area", size = 10),
               "SUs by area need a seabed area")
  sus <- suppressWarnings(build_sample_units(x, type = "images", size = 1,
                                             seed = 1))
  expect_equal(names(st4_meta(sus)), c("SU", "n_images"))
  # An area column named but missing is an error
  expect_error(st4_data(counts_df(), meta, area = "Area"),
               "`Area` not found")
})

test_that("annotations of images missing from the metadata are left out", {
  ann <- data.frame(`image-filename` = c("t1", "t2", "t9"),
                    `annotation-label-name` = "asterias", check.names = FALSE)
  expect_warning(x <- st4_data(ann, metadata_df()),
                 "1 annotated images are not in the metadata.*t9")
  expect_equal(sum(st4_comm(x)), 2)
  # Repeated ids in the metadata stop, before counting
  m <- rbind(metadata_df(), metadata_df()[1, ])
  expect_error(st4_data(ann, m), "1 image ids repeated in the metadata: t3")
})
