#' Synthetic example data
#'
#' Two made-up CSV files in the same format as real seabed survey data, for
#' trying out the package. None of the values come from a real survey.
#'
#' * `synthetic_counts.csv`: one row per image and one column per taxon. The
#'   first column holds the image ids.
#' * `synthetic_metadata.csv`: one row per image, with columns `FileName`
#'   (image id), `Substratum`, `Habitat`, `Latitude`, `Longitude` and
#'   `Area_seabed_m2`.
#'
#' There are 600 images of about 7 m² each and 40 taxa. The images are spread
#' over 7 substrata grouped into 4 habitats. Hard substrata have many more
#' individuals per image than sand and coarse ones, and each taxon is more
#' common in one habitat. A few taxa are common and most are rare. The
#' numbers of individuals per image in each substratum are set to roughly
#' match those published in Table 1 of Benoist et al. (2019). Coordinates are
#' placed near 0° N 0° E so they cannot be mistaken for a real site.
#'
#' The files follow the same layout as real data, so real files can be used
#' in their place by changing the file paths. They are made by
#' `data-raw/synthetic_data.R`.
#'
#' @references
#' Benoist, N.M.A., Morris, K.J., Bett, B.J., et al. (2019). Monitoring mosaic
#' biotopes in a marine conservation zone by autonomous underwater vehicle.
#' *Conservation Biology*, 33(5), 1174-1186. \doi{10.1111/cobi.13312}
#'
#' @examples
#' counts_file <- system.file("extdata", "synthetic_counts.csv", package = "ST4")
#' metadata_file <- system.file("extdata", "synthetic_metadata.csv",
#'                              package = "ST4")
#' x <- st4_data(counts_file, metadata_file)
#' x
#' @name synthetic_data
NULL

#' Synthetic example data in iFDO format
#'
#' The synthetic data (see [synthetic_data]) laid out as real annotated image
#' data is shared: image metadata in the iFDO metadata template and
#' annotations and labels in the BODC v3 submission templates, for reading
#' with [st4_data()]. None of the values come from a real survey.
#'
#' * `synthetic_ifdo_images.xlsx`: sheet `Event items`, one row per image
#'   with `image-filename`, `image-datetime`, `image-latitude`,
#'   `image-longitude`, `image-area-square-meter` and three strata columns:
#'   `StratumType1` (substratum), `StratumType2` (habitat) and `StratumType3`
#'   (a site code stored as a number: 1, 4 or 7). Sheet `Event header` holds
#'   the image set details.
#' * `synthetic_ifdo_annotations.xlsx`: sheet `annotation-attributes`, one row
#'   per annotation. Each image was annotated by Observer 1 or Observer 2
#'   (dealt out in turn within each substratum), and every annotation was
#'   then reviewed, so each individual has two rows: the observer's label
#'   (creator `"Observer 1"`) and the reviewer's (creator
#'   `"Reviewer identification (found by Observer 1)"`). Sheet
#'   `annotation-set-attributes` holds the annotation set details.
#' * `synthetic_ifdo_labels.xlsx`: sheet `label-attributes`, the 40 labels
#'   in the label set. Sheet `label-set-attributes` holds the label set
#'   details.
#'
#' Only the fields ST4 needs are filled in, as in real example data. As in
#' each template, the first rows of a sheet describe the columns and the data
#' rows start with an empty first cell.
#'
#' The reviewer labels give back `synthetic_counts.csv` exactly. About 8% of
#' the observers' own labels are a different taxon, and a few are not in the
#' label set (`"taxon_99"` and the typo `"Taxon_05"`). Images with no
#' individuals are in the image file but have no annotations. The files are
#' made by `data-raw/synthetic_ifdo.R`.
#'
#' @examples
#' ifdo <- function(name) {
#'   system.file("extdata", paste0("synthetic_ifdo_", name, ".xlsx"),
#'               package = "ST4")
#' }
#' if (requireNamespace("readxl", quietly = TRUE)) {
#'   # Counts from the reviewed annotations
#'   x <- st4_data(ifdo("annotations"), ifdo("images"), labels = ifdo("labels"))
#'   x
#'
#'   # Observer 1's own labels
#'   st4_data(ifdo("annotations"), ifdo("images"), creator = "Observer 1")
#' }
#' @name synthetic_ifdo
NULL

# Builds the synthetic data. Called by data-raw/synthetic_data.R, and by the
# tests to check the shipped files can be rebuilt exactly.
make_synthetic_data <- function(seed = 2026) {
  withr::with_seed(seed, {
    # Substrata, their habitat, number of images and mean individuals per image
    strata <- data.frame(
      substratum = c("hard", "hard + coarse", "hard + sand", "coarse + hard",
                     "sand + hard", "coarse", "sand"),
      habitat = c("hard", "hard", "hard", "intermediate", "intermediate",
                  "coarse", "sand"),
      n_images = c(30, 50, 50, 130, 30, 150, 160),
      mean_individuals = c(22, 17, 19, 2.5, 3.3, 0.7, 1.3)
    )
    habitats <- c("hard", "intermediate", "coarse", "sand")
    n_taxa <- 40

    # A few common taxa and many rare ones
    weight <- sort(stats::rlnorm(n_taxa, sdlog = 1.5), decreasing = TRUE)
    # Each taxon is 4 times as common in its preferred habitat
    preferred <- sample(habitats, n_taxa, replace = TRUE,
                        prob = c(0.5, 0.2, 0.15, 0.15))

    image_stratum <- rep(seq_len(nrow(strata)), strata$n_images)
    n_images <- length(image_stratum)
    image_habitat <- strata$habitat[image_stratum]

    pref <- outer(image_habitat, preferred, function(h, p) ifelse(h == p, 4, 1))
    share <- sweep(pref, 2, weight, "*")
    share <- share / rowSums(share)
    mu <- share * strata$mean_individuals[image_stratum]

    # Clumped counts: negative binomial, like real seabed fauna
    counts <- matrix(stats::rnbinom(length(mu), mu = mu, size = 0.5),
                     nrow = n_images)
    # Real files only list taxa that were seen, so every taxon gets at least
    # one individual, in an image of its preferred habitat
    for (j in which(colSums(counts) == 0)) {
      images <- which(image_habitat == preferred[j])
      i <- images[sample.int(length(images), 1)]
      counts[i, j] <- 1
    }

    ids <- sprintf("image_%04d", seq_len(n_images))
    dimnames(counts) <- list(ids, sprintf("taxon_%02d", seq_len(n_taxa)))

    area <- 7.3 * exp(stats::rnorm(n_images, sd = 0.08))
    area <- pmin(pmax(area, 4.6), 10.6)

    metadata <- data.frame(
      FileName = ids,
      Substratum = strata$substratum[image_stratum],
      Habitat = image_habitat,
      Latitude = round(stats::runif(n_images, 0, 0.05), 6),
      Longitude = round(stats::runif(n_images, 0, 0.05), 6),
      Area_seabed_m2 = round(area, 6)
    )
    # Real metadata files are not in the same row order as the counts
    metadata <- metadata[sample(n_images), ]

    list(counts = as.data.frame(counts), metadata = metadata)
  })
}

# Writes the two CSVs like utils::write.csv() with row names, as in the real
# files: a blank-named first column of image ids (counts) or row numbers
# (metadata)
write_synthetic_data <- function(data, dir) {
  utils::write.csv(data$counts, file.path(dir, "synthetic_counts.csv"))
  utils::write.csv(data$metadata, file.path(dir, "synthetic_metadata.csv"))
}
