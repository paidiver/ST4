#' Select the images in one stratum
#'
#' Keeps only the images in one stratum. A stratum is any group of images
#' that share a tag in a metadata column: a substratum or habitat, but also a
#' depth band, site, observer, weather or tide state. Sample units are built
#' and compared within a single stratum, so this is usually the step after
#' [st4_data()].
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
#' @param x ST4 data from [st4_data()].
#' @param stratum The stratum to keep, for example `"sand"`.
#' @param by Name of the metadata column that holds the strata, such as
#'   `"Substratum"`. Any column can be used. There is no default, as the
#'   column names differ from one dataset to the next.
#'
#' @return ST4 data holding only the images in `stratum`. The chosen column,
#'   the stratum and the number of strata in that column are kept in its
#'   settings (see [run_settings()]).
#'
#' @examples
#' counts <- data.frame(
#'   FileName = c("t1", "t2", "t3"),
#'   asterias = c(2, 0, 1),
#'   cerianthid = c(0, 3, 1)
#' )
#' metadata <- data.frame(
#'   FileName = c("t1", "t2", "t3"),
#'   Area_seabed_m2 = c(7.4, 6.9, 7.1),
#'   Substratum = c("hard", "sand", "sand")
#' )
#' x <- st4_data(counts, metadata)
#' select_stratum(x, "sand", by = "Substratum")
#' @export
select_stratum <- function(x, stratum, by) {
  check_st4_data(x)
  s <- st4_settings(x)
  columns <- setdiff(names(st4_meta(x)), c(s$id, s$area))
  if (missing(by)) {
    stop("`by` is needed: the metadata column that holds the strata. ",
         "Columns in the metadata: ", paste(columns, collapse = ", "), ".",
         call. = FALSE)
  }
  if (!is.character(by) || length(by) != 1 || !by %in% columns) {
    stop("Column `", paste(by, collapse = ", "), "` not found in the ",
         "metadata. Columns in the metadata: ",
         paste(columns, collapse = ", "), ".", call. = FALSE)
  }
  if (length(stratum) != 1 || is.na(stratum)) {
    stop("`stratum` must be a single value. One stratum at a time.",
         call. = FALSE)
  }

  values <- x[[by]]
  check_categorical(values, by)
  keep <- !is.na(values) & values == stratum
  if (!any(keep)) {
    stop("No images with ", by, " = \"", stratum, "\". Strata in the data: ",
         show_some(sort(unique(values)), n = 20), call. = FALSE)
  }

  out <- x[keep, ]
  rownames(out) <- NULL
  # Number of strata in the data, for sample_size_data()
  set_st4_settings(out, by = by, stratum = stratum,
                   n_strata = length(unique(values[!is.na(values)])))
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

#' List the strata in the data
#'
#' Lists every metadata column as a factor: the column itself, then its
#' values (levels), with the number of images for each. Use it to choose the
#' strata to compare. A stratum is any group of images that share a tag in a
#' metadata column, such as a substratum, site or observer. A whole column
#' compares all of its values, such as every substratum.
#'
#' The image id and seabed area columns are left out. Missing values are
#' listed as `NA`. When printed, the first `n` values of each column are
#' shown; use `print(x, n = Inf)` or [View()] to see them all.
#'
#' @param x ST4 data from [st4_data()].
#'
#' @return A data frame with `column`, `type`, `value` and `images`. Each
#'   column has one row of type `"column"` (`value` is `NA`, `images` the
#'   number of images with a value in it), then one row of type `"value"` per
#'   value, with the number of images that have it.
#'
#' @examples
#' counts <- data.frame(
#'   FileName = c("t1", "t2", "t3", "t4"),
#'   asterias = c(2, 0, 1, 0),
#'   cerianthid = c(0, 3, 1, 1)
#' )
#' metadata <- data.frame(
#'   FileName = c("t1", "t2", "t3", "t4"),
#'   Area_seabed_m2 = c(7.4, 6.9, 7.1, 7.0),
#'   Substratum = c("hard", "sand", "sand", "mud"),
#'   Observer = c("A", "A", "B", "B")
#' )
#' x <- st4_data(counts, metadata)
#' strata_options(x)
#' @export
strata_options <- function(x) {
  check_st4_data(x)
  s <- st4_settings(x)
  meta <- st4_meta(x)
  columns <- setdiff(names(meta), c(s$id, s$area))
  rows <- lapply(columns, function(column) {
    values <- meta[[column]]
    counts <- table(factor(values), useNA = "ifany")
    data.frame(column = column,
               type = c("column", rep("value", length(counts))),
               value = c(NA, names(counts)),
               images = c(sum(!is.na(values)), as.integer(counts)))
  })
  out <- do.call(rbind, c(list(data.frame(column = character(),
                                           type = character(),
                                           value = character(),
                                           images = integer())), rows))
  rownames(out) <- NULL
  class(out) <- c("strata_options", "data.frame")
  out
}

#' @param n Number of values to show per column.
#' @param ... Not used.
#' @rdname strata_options
#' @export
print.strata_options <- function(x, n = 10, ...) {
  df <- as.data.frame(unclass(x))
  if (nrow(df) == 0) {
    cat("No metadata columns besides the image id and area.\n")
    return(invisible(x))
  }
  for (column in unique(df$column)) {
    whole <- df[df$column == column & df$type == "column", ]
    rows <- df[df$column == column & df$type == "value", ]
    n_values <- sum(!is.na(rows$value))
    cat(column, " (column: ", n_values, if (n_values == 1) " value, " else
          " values, ", whole$images, " images)\n", sep = "")
    shown <- utils::head(rows, n)
    value <- ifelse(is.na(shown$value), "NA", shown$value)
    cat(sprintf("  %-*s  %d\n", max(nchar(value)), value, shown$images),
        sep = "")
    if (nrow(rows) > n) cat("  ... ", nrow(rows) - n, " more\n", sep = "")
    cat("\n")
  }
  invisible(x)
}
