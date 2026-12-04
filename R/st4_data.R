#' Load survey data as an ST4 data frame
#'
#' Reads the counts and metadata of a seabed image survey, checks them and
#' joins them into one data frame with one row per image: the metadata
#' columns (image id, seabed area, strata and anything else) followed by one
#' column per taxon. The other functions in the package take this as input.
#'
#' Two tables are the usual input:
#' * `counts`: one row per image and one column per taxon, with the image ids
#'   in a column named like `id`, or else in the first column. Or one row per
#'   annotation, in the iFDO / BODC annotation format (see below).
#' * `metadata`: one row per image, with the image id, the seabed area in m²
#'   and the strata columns. Or the iFDO image metadata file.
#'
#' A single table holding both is read with `single_table`, and then `taxa`
#' must name the taxon columns.
#'
#' The tables are joined by image id, never by row order, so the rows can be
#' in any order. Every image must appear exactly once in both. Columns with a
#' blank name, such as the row numbers that [utils::write.csv()] adds, are
#' dropped.
#'
#' @section Input types:
#' Each table can be a data frame (or tibble) or a file path: `.csv`, `.tsv`,
#' `.txt` (tab-separated) or `.xlsx` (the first sheet, needs the readxl
#' package).
#'
#' @section iFDO / BODC files:
#' The iFDO image metadata template (`.xlsx` with an "Event items" sheet) can
#' be given as `metadata`. Its `image-filename` and `image-area-square-meter`
#' columns are used as the id and area, and empty columns are dropped.
#'
#' Annotations in the BODC annotation template (`.xlsx` with an
#' "annotation-attributes" sheet), or any table with the columns
#' `image-filename` and `annotation-label-name`, can be given as `counts`.
#' Each annotation is one individual, so they are counted per image and
#' label. Images with no annotations get counts of 0. Annotations of images
#' that are not in the metadata are left out, with a warning.
#'
#' Annotations that have been reviewed often appear twice: the observer's
#' label and the reviewer's. If the `annotation-human-reviewer` column shows
#' both, only the reviewed annotations are counted, with a message. Use
#' `creator` to count the annotations of chosen creators instead (the
#' `annotation-creator` column), for example one observer's own labels.
#'
#' `labels`, the BODC label template or a vector of label names, sets the
#' taxon columns: every label in the set gets a column, and annotation labels
#' not in the set are named in a warning.
#'
#' @param counts Counts per image, or annotations: a data frame or file path.
#' @param metadata Image metadata: a data frame or file path.
#' @param single_table Counts and metadata in one table, instead of `counts`
#'   and `metadata`.
#' @param taxa Names of the taxon columns in `single_table`.
#' @param labels For annotations: the label set, as the BODC label template
#'   file, a data frame with a `label-name` column, or a vector of names.
#' @param creator For annotations: count only the annotations by these
#'   creators (`annotation-creator` column).
#' @param id Name of the image id column. Defaults to `"FileName"`, or
#'   `"image-filename"` for iFDO metadata. If there is no such column, the
#'   row names are used, as in vegan's data (`vegan::dune`).
#' @param area Name of the seabed area column, in m². Defaults to
#'   `"Area_seabed_m2"`, or `"image-area-square-meter"` for iFDO metadata.
#'   The area is optional: without it, density and SUs built by area are not
#'   available.
#' @param data_citation Free text describing or citing the data, such as
#'   `"Haig Fras AUV survey 2012, Benoist et al. (2019)"`. It is carried
#'   through every later step and shown in printouts. It cannot be left
#'   empty.
#'
#' @return An `st4_data` object: a data frame with one row per image, the
#'   metadata columns then one column per taxon. It works like any data frame
#'   (`View()`, `[`, `$`, `head()`, dplyr). The settings (id and area
#'   columns, taxa, data citation) are kept as an attribute. If a subset drops
#'   the id, area or any taxon column, it becomes a plain data frame.
#'
#' @examples
#' counts <- data.frame(
#'   FileName = c("t1", "t2", "t3"),
#'   asterias = c(2, 0, 1),
#'   cerianthid = c(0, 3, 1)
#' )
#' metadata <- data.frame(
#'   FileName = c("t3", "t1", "t2"),
#'   Area_seabed_m2 = c(7.1, 7.4, 6.9),
#'   Substratum = c("sand", "hard", "sand")
#' )
#' x <- st4_data(counts, metadata, data_citation = "Made-up example images")
#' x
#'
#' # One table holding both
#' both <- merge(metadata, counts)
#' st4_data(single_table = both, taxa = c("asterias", "cerianthid"))
#'
#' # vegan's dune data: ids in the row names, no seabed area
#' data(dune, dune.env, package = "vegan")
#' st4_data(single_table = cbind(dune, dune.env), taxa = names(dune))
#'
#' # The synthetic example data from CSV files
#' st4_data(system.file("extdata", "synthetic_counts.csv", package = "ST4"),
#'          system.file("extdata", "synthetic_metadata.csv", package = "ST4"))
#'
#' # The same data in iFDO / BODC format
#' if (requireNamespace("readxl", quietly = TRUE)) {
#'   ifdo <- function(name) {
#'     system.file("extdata", paste0("synthetic_ifdo_", name, ".xlsx"),
#'                 package = "ST4")
#'   }
#'   st4_data(ifdo("annotations"), ifdo("images"), labels = ifdo("labels"))
#' }
#' @export
st4_data <- function(counts = NULL, metadata = NULL, single_table = NULL,
                     taxa = NULL, labels = NULL, creator = NULL, id = NULL,
                     area = NULL, data_citation = "No Data Citation") {
  check_text(data_citation, "data_citation")
  id_given <- !is.null(id)
  area_given <- !is.null(area)

  if (!is.null(single_table)) {
    if (!is.null(counts) || !is.null(metadata)) {
      stop("Give either `counts` and `metadata`, or `single_table`, not ",
           "both.", call. = FALSE)
    }
    table <- read_input(single_table, "single_table")
    id <- id %||% "FileName"
    area <- area %||% "Area_seabed_m2"
    if (!id_given) table <- row_name_ids(table, id)
    check_taxa_arg(taxa, table, id)
    metadata <- table[setdiff(names(table), taxa)]
    counts <- table[c(if (id %in% names(table)) id, taxa)]
  } else {
    if (is.null(counts) || is.null(metadata)) {
      stop("Give the counts and the metadata as `counts` and `metadata`. ",
           "If both are in one table, give it as `single_table` and name ",
           "the taxon columns with `taxa`.", call. = FALSE)
    }
    if (!is.null(taxa)) {
      stop("`taxa` is only for `single_table`. With separate counts, every ",
           "counts column apart from the id is a taxon.", call. = FALSE)
    }
    ifdo_meta <- is_ifdo_images(metadata)
    metadata <- if (ifdo_meta) read_ifdo_images(metadata) else
      read_input(metadata, "metadata")
    id <- id %||% if (ifdo_meta) "image-filename" else "FileName"
    area <- area %||% if (ifdo_meta) "image-area-square-meter" else
      "Area_seabed_m2"
  }
  metadata <- drop_blank_columns(metadata)
  if (!id_given && is.null(single_table)) {
    metadata <- row_name_ids(metadata, id)
  }
  if (!id %in% names(metadata)) {
    stop("Column `", id, "` not found in the metadata. Give the image id ",
         "column with `id`.", call. = FALSE)
  }
  # Seabed area is optional: without it, density and SUs by area can't be
  # worked out
  if (!area %in% names(metadata)) {
    if (area_given) {
      stop("Column `", area, "` not found in the metadata.", call. = FALSE)
    }
    message("No seabed area column (`", area, "`), so density and SUs by ",
            "area are not available. Give the area column with `area`.")
    area <- NULL
  }
  meta_ids <- as.character(metadata[[id]])
  dups <- unique(meta_ids[duplicated(meta_ids)])
  if (length(dups) > 0) {
    stop(length(dups), " image ids repeated in the metadata: ",
         show_some(dups), ". Each image must have one row.", call. = FALSE)
  }

  if (is.null(single_table) && is_annotations(counts)) {
    counts <- annotations_to_counts(read_annotations(counts), meta_ids,
                                    labels = labels, creator = creator,
                                    id = id)
  } else {
    if (!is.null(labels) || !is.null(creator)) {
      stop("`labels` and `creator` are only for annotations.", call. = FALSE)
    }
    if (is.null(single_table)) {
      counts <- read_input(counts, "counts")
      # Row names as ids only if there is no id column: every column numeric
      if (!id_given && all(vapply(counts, is.numeric, logical(1)))) {
        counts <- row_name_ids(counts, id, quiet = TRUE)
      }
    }
  }

  # Image ids: the `id` column of the counts, or else the first column (which
  # may have a blank name, as from write.csv())
  id_pos <- if (id %in% names(counts)) match(id, names(counts)) else 1
  count_ids <- as.character(counts[[id_pos]])
  counts <- drop_blank_columns(counts[-id_pos])
  if (ncol(counts) < 1) {
    stop("The counts need an image id column and at least one taxon column.",
         call. = FALSE)
  }
  check_ids(count_ids, meta_ids)

  comm <- as.matrix(counts)
  if (!is.numeric(comm) || anyNA(comm) || any(comm < 0) ||
      any(comm != round(comm))) {
    stop("Counts must be whole numbers of 0 or more, with no missing ",
         "values.", call. = FALSE)
  }
  clash <- intersect(colnames(comm), names(metadata))
  if (length(clash) > 0) {
    stop("Columns in both the counts and the metadata: ",
         paste(clash, collapse = ", "), ". Taxon names must differ from the ",
         "metadata column names.", call. = FALSE)
  }
  rownames(comm) <- count_ids

  # Metadata rows in the same order as the counts
  meta <- metadata[match(count_ids, meta_ids), , drop = FALSE]
  meta[[id]] <- as.character(meta[[id]])
  meta <- meta[c(id, setdiff(names(meta), id))]
  rownames(meta) <- NULL
  if (!is.null(area)) check_positive(meta[[area]], area)

  new_st4_data(meta, comm, list(id = id, area = area, unit = "images",
                                data_citation = trimws(data_citation)))
}

# ---- The st4_data class ------------------------------------------------------

# Makes an st4_data object: the metadata columns, then one column per taxon.
# `settings` holds the id and area column names, the unit ("images" or
# "composite SUs"), the data citation, and anything added later (stratum,
# how SUs were built). The taxon names are added to it here.
new_st4_data <- function(meta, comm, settings) {
  counts <- as.data.frame(comm, stringsAsFactors = FALSE, optional = TRUE)
  names(counts) <- colnames(comm)
  out <- cbind(meta, counts)
  names(out) <- c(names(meta), colnames(comm))
  rownames(out) <- NULL
  settings$taxa <- colnames(comm)
  structure(out, st4 = settings, class = c("st4_data", "data.frame"))
}

st4_settings <- function(x) attr(x, "st4")

# The counts as a matrix, one row per image or SU and one column per taxon,
# with the ids as row names: the community matrix that vegan uses
st4_comm <- function(x) {
  s <- st4_settings(x)
  comm <- as.matrix(as.data.frame(x)[s$taxa])
  rownames(comm) <- as.character(x[[s$id]])
  comm
}

# The metadata columns, as a plain data frame
st4_meta <- function(x) {
  as.data.frame(x)[setdiff(names(x), st4_settings(x)$taxa)]
}

# Seabed area of each row, or NA if the data has no area column
st4_area <- function(x) {
  area <- st4_settings(x)$area
  if (is.null(area)) rep(NA_real_, nrow(x)) else x[[area]]
}

has_area <- function(x) !is.null(st4_settings(x)$area)

# Changes the settings of `x`, keeping the rest
set_st4_settings <- function(x, ...) {
  s <- st4_settings(x)
  s[names(list(...))] <- list(...)
  attr(x, "st4") <- s
  x
}

is_composite <- function(x) identical(st4_settings(x)$unit, "composite SUs")

#' @export
as.data.frame.st4_data <- function(x, ...) {
  attr(x, "st4") <- NULL
  class(x) <- "data.frame"
  x
}

# Subsets stay st4_data while they keep the id, area and every taxon column,
# and become plain data frames otherwise
#' @export
`[.st4_data` <- function(x, ...) {
  s <- st4_settings(x)
  out <- NextMethod()
  if (!is.data.frame(out)) return(out)
  if (all(c(s$id, s$area, s$taxa) %in% names(out))) {
    # Strata data stays st4_strata while it keeps the columns the strata use
    strata_cols <- unique(unlist(lapply(s$strata, names)))
    if (inherits(x, "st4_strata") && all(strata_cols %in% names(out))) {
      class(out) <- c("st4_strata", "st4_data", "data.frame")
    } else {
      if (inherits(x, "st4_strata")) s[c("strata", "n_strata")] <- NULL
      class(out) <- c("st4_data", "data.frame")
    }
    attr(out, "st4") <- s
  } else {
    attr(out, "st4") <- NULL
    class(out) <- "data.frame"
  }
  out
}

#' Images in each composite sample unit
#'
#' @param x Composite sample units from [build_sample_units()].
#'
#' @return A data frame with one row per image used: the SU id (`SU`) and the
#'   image id.
#'
#' @examples
#' x <- st4_data(
#'   system.file("extdata", "synthetic_counts.csv", package = "ST4"),
#'   system.file("extdata", "synthetic_metadata.csv", package = "ST4")
#' )
#' sand <- get_stratum(define_strata(x, "Substratum"), "sand")
#' sus <- build_sample_units(sand, seed = 1)
#' head(su_members(sus))
#' @export
su_members <- function(x) {
  check_st4_data(x)
  if (!is_composite(x)) {
    stop("`x` holds single images, not composite SUs. Use ",
         "build_sample_units() first.", call. = FALSE)
  }
  st4_settings(x)$members
}

# Stops unless `x` is a whole st4_data object
check_st4_data <- function(x) {
  if (!inherits(x, "st4_data") || is.null(st4_settings(x))) {
    stop("`x` must be ST4 data from st4_data().", call. = FALSE)
  }
  s <- st4_settings(x)
  missing <- setdiff(c(s$id, s$area, s$taxa), names(x))
  if (length(missing) > 0) {
    stop("Columns missing from the ST4 data: ", show_some(missing),
         ". Load the data again with st4_data().", call. = FALSE)
  }
  invisible(x)
}

# Stops unless `x` holds single images. build_sample_units() and su_curve()
# pool images, so they cannot take composite SUs.
check_su_images <- function(x) {
  check_st4_data(x)
  if (is_composite(x)) {
    stop("`x` must hold single images, from st4_data() or get_stratum(). ",
         "It holds composite SUs.", call. = FALSE)
  }
}

#' @export
print.st4_data <- function(x, ...) {
  if (is.null(st4_settings(x))) return(print(as.data.frame(x), ...))
  s <- st4_settings(x)
  comm <- st4_comm(x)
  cat("ST4 data: ", nrow(x), " ", s$unit, ", ", ncol(comm), " taxa, ",
      sum(comm), " individuals",
      if (has_area(x)) paste0(", ", format(sum(x[[s$area]]), digits = 6),
                              " m\u00b2 of seabed"), "\n", sep = "")
  cat("Data citation: ", s$data_citation, "\n", sep = "")
  if (inherits(x, "st4_strata")) {
    cat("Strata compared: ", length(s$strata), "\n", sep = "")
    tab <- strata_table(x)
    print(utils::head(tab, 10), row.names = FALSE)
    if (nrow(tab) > 10) {
      cat("... ", nrow(tab) - 10, " more strata, see strata_table()\n",
          sep = "")
    }
    cat("\n")
  } else {
    cat("Stratum: ", describe_stratum(x), "\n", sep = "")
  }
  if (is_composite(x)) {
    control <- s$sample_units
    cat("SUs built by: ", control$type, ", at least ", format(control$size),
        " ", su_size_unit(control$type), " each\n", sep = "")
    cat("Images used: ", sum(x$n_images), ", ", s$n_dropped,
        " left over and dropped\n", sep = "")
    per_su <- range(x$n_images)
    cat("Images per SU: ", if (per_su[1] == per_su[2]) per_su[1] else
      paste(per_su, collapse = " to "), "\n", sep = "")
  }
  meta <- setdiff(names(x), s$taxa)
  cat("Metadata columns: ", paste(meta, collapse = ", "), "\n", sep = "")
  cat("Taxon columns: ", show_some(s$taxa), "\n\n", sep = "")
  shown <- c(meta, utils::head(s$taxa, 3))
  print(utils::head(as.data.frame(x)[shown]), row.names = FALSE)
  more <- c(if (nrow(x) > 6) paste(nrow(x) - 6, "more rows"),
            if (length(s$taxa) > 3) paste(length(s$taxa) - 3, "more taxa"))
  if (length(more) > 0) cat("... ", paste(more, collapse = ", "), "\n", sep = "")
  invisible(x)
}

# One-line descriptions of the data, for labelling printouts and plots
describe_stratum <- function(x) {
  s <- st4_settings(x)
  if (inherits(x, "st4_strata")) {
    return(paste0(length(s$strata), " strata (",
                  show_some(names(s$strata), n = 4), ")"))
  }
  if (is.null(s$stratum)) return("all (none selected)")
  label <- stratum_label(s$strata[[s$stratum]])
  if (identical(label, s$stratum) ||
      identical(s$stratum, paste(unlist(s$strata[[s$stratum]]),
                                 collapse = " / "))) label else
    paste0(s$stratum, " (", label, ")")
}

describe_data <- function(x) {
  if (inherits(x, "st4_strata")) {
    return(paste0(nrow(x), " ", st4_settings(x)$unit, " in ",
                  describe_stratum(x)))
  }
  paste0(nrow(x), " ", st4_settings(x)$unit, ", stratum ",
         describe_stratum(x))
}

# ---- Reading tables ----------------------------------------------------------

# A data frame (or tibble) as a plain data frame, or a table read from a file
read_input <- function(x, name) {
  if (is.data.frame(x)) {
    out <- as.data.frame(x, stringsAsFactors = FALSE)
    names(out) <- names(x)
    return(out)
  }
  if (!is.character(x) || length(x) != 1) {
    stop("`", name, "` must be a data frame or a file path.", call. = FALSE)
  }
  if (!file.exists(x)) {
    stop("File for `", name, "` not found: ", x, call. = FALSE)
  }
  switch(tolower(tools::file_ext(x)),
    csv = utils::read.csv(x, check.names = FALSE, stringsAsFactors = FALSE),
    tsv = , txt = , tab = utils::read.delim(x, check.names = FALSE,
                                            stringsAsFactors = FALSE),
    xlsx = , xls = {
      need_readxl()
      as.data.frame(readxl::read_excel(x), stringsAsFactors = FALSE)
    },
    stop("Can't read `", name, "` from a .", tools::file_ext(x), " file. ",
         "Use .csv, .tsv, .txt, .xlsx or a data frame.", call. = FALSE)
  )
}

# Row names as the image id column, when there is no id column and the row
# names are real names (as in vegan's data), not 1, 2, 3 made by R
row_name_ids <- function(x, id, quiet = FALSE) {
  if (id %in% names(x) || .row_names_info(x) < 0) return(x)
  if (!quiet) message("Using the row names as image ids (`", id, "`).")
  ids <- data.frame(rownames(x), stringsAsFactors = FALSE)
  names(ids) <- id
  out <- cbind(ids, x)
  rownames(out) <- NULL
  out
}

drop_blank_columns <- function(x) {
  x[!is.na(names(x)) & names(x) != ""]
}

check_taxa_arg <- function(taxa, table, id) {
  if (is.null(taxa)) {
    stop("`taxa` is needed with `single_table`: the names of the taxon ",
         "columns.", call. = FALSE)
  }
  if (!is.character(taxa) || anyNA(taxa) || length(taxa) == 0) {
    stop("`taxa` must be the names of the taxon columns.", call. = FALSE)
  }
  missing <- setdiff(taxa, names(table))
  if (length(missing) > 0) {
    stop("Taxon columns not found in `single_table`: ", show_some(missing),
         call. = FALSE)
  }
  if (id %in% taxa) stop("`taxa` includes the id column.", call. = FALSE)
}

need_readxl <- function() {
  if (!requireNamespace("readxl", quietly = TRUE)) {
    stop("Reading .xlsx files needs the readxl package: ",
         "install.packages(\"readxl\").", call. = FALSE)
  }
}

# Every image must appear once in each table
check_ids <- function(count_ids, meta_ids) {
  for (side in list(list(count_ids, "counts"), list(meta_ids, "metadata"))) {
    dups <- unique(side[[1]][duplicated(side[[1]])])
    if (length(dups) > 0) {
      stop("Image ids repeated in the ", side[[2]], ": ", show_some(dups),
           call. = FALSE)
    }
  }
  no_meta <- setdiff(count_ids, meta_ids)
  no_counts <- setdiff(meta_ids, count_ids)
  if (length(no_meta) > 0 || length(no_counts) > 0) {
    msg <- "Image ids in the counts and the metadata do not match."
    if (length(no_meta) > 0) {
      msg <- paste0(msg, "\n", length(no_meta), " in the counts only: ",
                    show_some(no_meta))
    }
    if (length(no_counts) > 0) {
      msg <- paste0(msg, "\n", length(no_counts), " in the metadata only: ",
                    show_some(no_counts))
    }
    stop(msg, call. = FALSE)
  }
}

# The first few values, so error messages stay short
show_some <- function(x, n = 5) {
  out <- paste(utils::head(x, n), collapse = ", ")
  if (length(x) > n) out <- paste0(out, ", ...")
  out
}
