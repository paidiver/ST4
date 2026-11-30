#' Select the images in one stratum
#'
#' Keeps only the images in one stratum. A stratum is any group of images
#' that share a tag in a metadata column: a substratum or habitat, but also a
#' depth band, site, observer, weather or tide state. Sample units are built
#' and compared within a single stratum, so this is usually the step after
#' [read_counts()].
#'
#' The number of different strata in the column is kept and used as the
#' number of strata compared by [sample_size_data()].
#'
#' All taxa are kept, including any with no individuals in the chosen stratum.
#' Taxa with zero counts do not change richness or the diversity indices.
#'
#' Strata should already be groups in the input, such as depth bands rather
#' than depths. A warning is given if the strata column holds numbers, or
#' text that all reads as numbers, that look like measurements: decimals, or
#' whole numbers that are mostly different from image to image. Whole numbers
#' shared by many images (5 or more per value on average), such as site codes
#' 1, 4 and 7 or depth bands 100, 200 and 300, are taken as group codes and
#' give no warning. To silence the warning for other codes, make the column a
#' factor first with [factor()]. Observer columns are not checked.
#'
#' @param x An `su_images` object from [read_counts()].
#' @param stratum The stratum to keep, for example `"sand"`.
#' @param by Name of the metadata column that holds the strata, such as
#'   `"Substratum"`. Any column can be used. There is no default, as the
#'   column names differ from one dataset to the next.
#'
#' @return An `su_images` object holding only the images in `stratum`. The chosen
#'   column and stratum are kept in `x$settings$by` and `x$settings$stratum`,
#'   and the number of strata in that column in `x$settings$n_strata`.
#'
#' @examples
#' counts <- data.frame(
#'   image = c("t1", "t2", "t3"),
#'   asterias = c(2, 0, 1),
#'   cerianthid = c(0, 3, 1)
#' )
#' metadata <- data.frame(
#'   FileName = c("t1", "t2", "t3"),
#'   Area_seabed_m2 = c(7.4, 6.9, 7.1),
#'   Substratum = c("hard", "sand", "sand")
#' )
#' x <- read_counts(counts, metadata)
#' select_stratum(x, "sand", by = "Substratum")
#' @export
select_stratum <- function(x, stratum, by) {
  if (!inherits(x, "su_data")) {
    stop("`x` must be an su_data object from read_counts().", call. = FALSE)
  }
  columns <- setdiff(names(x$meta), c(x$settings$id, x$settings$area))
  if (missing(by)) {
    stop("`by` is needed: the metadata column that holds the strata. ",
         "Columns in the metadata: ", paste(columns, collapse = ", "), ".",
         call. = FALSE)
  }
  if (!is.character(by) || length(by) != 1 || !by %in% names(x$meta)) {
    stop("Column `", paste(by, collapse = ", "), "` not found in the ",
         "metadata. Columns in the metadata: ",
         paste(columns, collapse = ", "), ".", call. = FALSE)
  }
  if (length(stratum) != 1 || is.na(stratum)) {
    stop("`stratum` must be a single value. One stratum at a time.",
         call. = FALSE)
  }

  values <- x$meta[[by]]
  check_categorical(values, by)
  keep <- !is.na(values) & values == stratum
  if (!any(keep)) {
    stop("No images with ", by, " = \"", stratum, "\". Strata in the data: ",
         show_some(sort(unique(values)), n = 20), call. = FALSE)
  }

  meta <- x$meta[keep, , drop = FALSE]
  rownames(meta) <- NULL
  out <- new_su_data(x$comm[keep, , drop = FALSE], meta,
                     id = x$settings$id, area = x$settings$area,
                     data_citation = x$settings$data_citation,
                     kind = class(x)[1])
  out$settings$by <- by
  out$settings$stratum <- stratum
  # Number of strata in the data, for sample_size_data()
  out$settings$n_strata <- length(unique(values[!is.na(values)]))
  out
}

# Warns if a strata column looks like measurements rather than groups: it
# holds numbers, or text that all reads as numbers, that are decimals or
# mostly unique. Whole numbers shared by many images are taken as group codes
# (site IDs, depth bands). Observer columns are left alone, as observers are
# often numbered.
check_categorical <- function(values, column, min_per_code = 5) {
  if (grepl("observer", column, ignore.case = TRUE)) return(invisible())
  if (is.factor(values) || is.logical(values)) return(invisible())
  v <- values[!is.na(values)]
  numeric_text <- is.character(v) && length(v) > 0 &&
    !anyNA(suppressWarnings(as.numeric(v)))
  if (!is.numeric(values) && !numeric_text) return(invisible())
  n <- as.numeric(v)
  # Codes: whole numbers, each shared by min_per_code images on average
  codes <- all(n == round(n)) && length(n) / length(unique(n)) >= min_per_code
  if (!codes) {
    warning("Strata column `", column, "` holds numbers (",
            length(unique(v)), " distinct values). Strata should be groups, ",
            "such as depth bands, not measurements. If the numbers are codes, ",
            "ignore this or make the column a factor first, e.g. ",
            "metadata$", column, " <- factor(metadata$", column, ").",
            call. = FALSE)
  }
  invisible()
}
