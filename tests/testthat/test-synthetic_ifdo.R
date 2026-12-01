# The synthetic iFDO / BODC files (data-raw/synthetic_ifdo.R) hold the same
# data as the synthetic CSVs. These tests read the template sheets directly,
# to check the files themselves; test-st4_data.R checks reading them with
# st4_data().

# Reads one template sheet: names from the first row, data from the rows
# whose first cell is empty (the header rows all have a row label there)
read_template <- function(name, sheet) {
  file <- system.file("extdata", paste0("synthetic_ifdo_", name, ".xlsx"),
                      package = "ST4")
  x <- suppressMessages(readxl::read_excel(file, sheet = sheet,
                                           col_names = FALSE,
                                           col_types = "text"))
  x <- as.data.frame(x)
  out <- x[is.na(x[[1]]), -1, drop = FALSE]
  names(out) <- unlist(x[1, -1])
  rownames(out) <- NULL
  out
}

synthetic_csv <- function() {
  counts <- utils::read.csv(system.file("extdata", "synthetic_counts.csv",
                                        package = "ST4"),
                            row.names = 1, check.names = FALSE)
  meta <- utils::read.csv(system.file("extdata", "synthetic_metadata.csv",
                                      package = "ST4"), row.names = 1)
  list(counts = counts, meta = meta)
}

test_that("the image file has every image, its area and its strata", {
  skip_if_not_installed("readxl")
  images <- read_template("images", "Event items")
  csv <- synthetic_csv()
  expect_equal(nrow(images), 600)
  expect_setequal(images$`image-filename`, csv$meta$FileName)
  m <- csv$meta[match(images$`image-filename`, csv$meta$FileName), ]
  expect_equal(as.numeric(images$`image-area-square-meter`), m$Area_seabed_m2)
  expect_equal(images$StratumType1, m$Substratum)
  expect_equal(images$StratumType2, m$Habitat)
  # Site code is numeric, as in real data
  expect_setequal(images$StratumType3, c("1", "4", "7"))
})

test_that("the reviewer labels give back the synthetic counts exactly", {
  skip_if_not_installed("readxl")
  ann <- read_template("annotations", "annotation-attributes")
  csv <- synthetic_csv()
  reviewed <- ann[grepl("^Reviewer", ann$`annotation-creator`), ]
  counts <- table(factor(reviewed$`image-filename`,
                         levels = rownames(csv$counts)),
                  factor(reviewed$`annotation-label-name`,
                         levels = colnames(csv$counts)))
  expect_equal(unname(as.matrix(unclass(counts))),
               unname(as.matrix(csv$counts)))
  # 3220 individuals, each annotated by an observer and by the reviewer
  expect_equal(nrow(reviewed), 3220)
  expect_equal(nrow(ann), 2 * 3220)
})

test_that("images with no individuals are in the image file only", {
  skip_if_not_installed("readxl")
  images <- read_template("images", "Event items")
  ann <- read_template("annotations", "annotation-attributes")
  csv <- synthetic_csv()
  empty <- rownames(csv$counts)[rowSums(csv$counts) == 0]
  expect_gt(length(empty), 0)
  expect_true(all(empty %in% images$`image-filename`))
  expect_false(any(empty %in% ann$`image-filename`))
})

test_that("each observer sees every substratum, about equally", {
  skip_if_not_installed("readxl")
  images <- read_template("images", "Event items")
  ann <- read_template("annotations", "annotation-attributes")
  own <- ann[!grepl("^Reviewer", ann$`annotation-creator`), ]
  expect_setequal(own$`annotation-creator`, c("Observer 1", "Observer 2"))
  # Observer of each annotated image, by substratum
  by_image <- unique(own[c("image-filename", "annotation-creator")])
  expect_false(anyDuplicated(by_image$`image-filename`) > 0)
  substratum <- images$StratumType1[match(by_image$`image-filename`,
                                          images$`image-filename`)]
  tab <- table(substratum, by_image$`annotation-creator`)
  expect_true(all(tab > 0))
})

test_that("some observer labels are not in the label set", {
  skip_if_not_installed("readxl")
  ann <- read_template("annotations", "annotation-attributes")
  labels <- read_template("labels", "label-attributes")
  expect_equal(nrow(labels), 40)
  used <- unique(ann$`annotation-label-name`)
  expect_setequal(setdiff(used, labels$`label-name`), c("taxon_99", "Taxon_05"))
  # Reviewer labels are all in the set
  reviewed <- ann[grepl("^Reviewer", ann$`annotation-creator`), ]
  expect_true(all(reviewed$`annotation-label-name` %in% labels$`label-name`))
})
