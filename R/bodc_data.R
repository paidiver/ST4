#' BODC example data
#'
#' Real seabed image annotations from the abyssal Pacific, published by the
#' British Oceanographic Data Centre (BODC) under a CC BY 4.0 licence. Used by
#' the BODC demo script, `inst/scripts/demo_bodc.R`.
#'
#' Three CSV files:
#' * `bodc_counts.csv`: one row per image and observer, and one column per
#'   label (taxon). The first column holds the ids: the image file name and
#'   the observer, such as `20180525073903_O1`.
#' * `bodc_metadata.csv`: one row per image and observer, with columns
#'   `FileName` (id), `Observer` (`"Observer 1"` or `"Observer 2"`),
#'   `Area_seabed_m2`, `Survey` and `Datetime` (when the image was taken,
#'   UTC).
#' * `bodc_labels.csv`: one row per label, with its lowest taxonomic name and
#'   whether it is in the published label set.
#'
#' There are 82 images, each annotated by two observers: 164 rows, 173
#' individuals (83 found by Observer 1 and 90 by Observer 2) and 145 labels.
#' Use `Observer` as the strata column to compare the observers. The images
#' were taken
#' on RV Kilo Moana cruise KM1808 in 2018, in Areas of Particular
#' Environmental Interest 1, 4 and 7 in the western Clarion-Clipperton Zone.
#' The wider study is documented at \doi{10.3389/fmars.2021.671062}.
#'
#' @section Source:
#' Durden, J., Bingo, S. and Putts, M. (2026). Annotations in repeated seabed
#' photograph sets with independent review to assess inter- and
#' intraobserver variation in benthic biodiversity of metazoans (2018). NERC
#' EDS British Oceanographic Data Centre NOC.
#' \doi{10.5285/5f9b8ce1-0b4d-4061-e063-7086abc0b131}
#'
#' Durden, J., Bingo, S. and Putts, M. (2026). Labels used to assess benthic
#' biodiversity of metazoan megafauna in the western Clarion-Clipperton Zone
#' (CCZ). NERC EDS British Oceanographic Data Centre NOC.
#' \doi{10.5285/5f9ba3ef-e59d-446d-e063-7086abc00439}
#'
#' Licence: CC BY 4.0, <https://creativecommons.org/licenses/by/4.0/>. The
#' package code is under the Apache License 2.0.
#'
#' @section Changes made:
#' The data was collected to compare observers, not to survey the seabed, and
#' was changed as follows by `data-raw/bodc_data.R`:
#' * Only the interobserver comparison is kept: Observer 1 and Observer 2
#'   each annotated the same images. The labels given by the independent
#'   reviewer are used for both observers' finds, so the observers differ only
#'   in what they found, not in how they named it.
#' * One row per image and observer. Both observers looked at every image, so
#'   an image an observer found nothing in has counts of 0 for them.
#' * Each annotation is counted as one individual, and the annotations are
#'   turned into counts per image and label.
#' * Labels in the label set that were never used are kept as columns of 0.
#'   Five labels used in the annotations are not in the published label set.
#'   They are kept too, and marked in `bodc_labels.csv`.
#' * Observer, survey and date and time (from the image file name) are added
#'   to the metadata.
#'
#' @section Limits:
#' * No image areas are published, so each image is given an area of 1 m².
#'   Density is individuals per image, and SUs are built by number of images.
#' * Only images that at least one observer annotated are in the data. Images
#'   with no animals at all are missing, so there are fewer empty images than
#'   in a real survey (15 for Observer 1, 10 for Observer 2), CVs are lower
#'   and fewer SUs are needed.
#' * The two observer strata hold the same images, so they are not
#'   independent samples of the seabed. They show how much the choice of
#'   observer changes the results, not differences between places.
#'
#' @examples
#' counts_file <- system.file("extdata", "bodc_counts.csv", package = "ST4")
#' metadata_file <- system.file("extdata", "bodc_metadata.csv", package = "ST4")
#' x <- read_counts(counts_file, metadata_file)
#' x
#'
#' labels <- read.csv(system.file("extdata", "bodc_labels.csv", package = "ST4"))
#' head(labels)
#' @name bodc_data
NULL
