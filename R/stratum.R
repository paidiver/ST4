#' Define the strata to compare
#'
#' Sets out the strata to compare. A stratum is any group of images that
#' share tags in the metadata: a substratum or habitat, but also a site,
#' depth band, observer, weather or tide state. Use [strata_options()] to see
#' the columns and values to choose from, and [get_stratum()] to take out the
#' images of one stratum.
#'
#' Strata are given in `...`, in two forms that can be mixed:
#'
#' * **Whole columns**: a column name, such as `"Substratum"`, makes one
#'   stratum per value. Several names, such as `c("Substratum", "Observer")`,
#'   make one stratum per combination of their values. Combinations with no
#'   images are left out, with a message.
#' * **Hand-picked strata**: a list of `column = values`, such as
#'   `rock_o1 = list(Substratum = "rock", Observer = "Observer 1")`. An image
#'   is in the stratum when it matches every column (AND). Several values in
#'   one column are pooled (OR), as an image has one value per column:
#'   `list(Substratum = c("rock", "sand"))` is rock or sand images.
#'
#' Strata from whole columns are named by their values, such as `"rock"` or
#' `"rock / Observer 1"`. Hand-picked strata without a name are named after
#' their definition, such as `"Substratum = rock & Observer = Observer 1"`.
#' Names must differ: name hand-picked strata to avoid a clash.
#'
#' The columns used are taken as factors. Images with no value (`NA`) in a
#' column used stop with an error: fix or drop them first. All images are
#' kept; strata only record which images belong to them, so an image can be
#' in several strata. A warning is given when strata share images, as
#' Equation 1 (see [sample_size()]) assumes the strata compared are separate
#' groups.
#'
#' The number of strata defined is the number of strata compared in
#' [sample_size_data()].
#'
#' @param x ST4 data of single images, from [st4_data()].
#' @param ... Strata: column names (whole columns) or named lists of
#'   `column = values` (hand-picked strata). See Details.
#'
#' @return `x` as `st4_strata` data: the same data frame, with the strata
#'   carried with it. It works as a data frame like the data from
#'   [st4_data()], and prints the strata first. See them with
#'   [strata_table()].
#'
#' @examples
#' counts <- data.frame(
#'   FileName = paste0("t", 1:6),
#'   asterias = c(2, 0, 1, 0, 3, 1),
#'   cerianthid = c(0, 3, 1, 1, 0, 2)
#' )
#' metadata <- data.frame(
#'   FileName = paste0("t", 1:6),
#'   Area_seabed_m2 = c(7.4, 6.9, 7.1, 7.0, 7.2, 6.8),
#'   Substratum = c("rock", "sand", "sand", "mud", "rock", "sand"),
#'   Observer = c("A", "A", "A", "B", "B", "B")
#' )
#' x <- st4_data(counts, metadata)
#' strata_options(x)
#'
#' # Every substratum
#' define_strata(x, "Substratum")
#'
#' # Every substratum and observer combination
#' define_strata(x, c("Substratum", "Observer"))
#'
#' # Hand-picked: rock, rock or sand pooled, and sand by observer A
#' x <- define_strata(x,
#'   rock      = list(Substratum = "rock"),
#'   rock_sand = list(Substratum = c("rock", "sand")),
#'   sand_a    = list(Substratum = "sand", Observer = "A"))
#' x
#' get_stratum(x, "sand_a")
#' @export
define_strata <- function(x, ...) {
  check_su_images(x)
  s <- st4_settings(x)
  meta <- st4_meta(x)
  usable <- setdiff(names(meta), c(s$id, s$area))
  args <- list(...)
  if (length(args) == 0) {
    stop("Give at least one stratum: a column name such as \"",
         usable[1], "\", or a list such as list(", usable[1], " = \"",
         meta[[usable[1]]][1], "\"). See strata_options(x).", call. = FALSE)
  }
  arg_names <- names(args) %||% rep("", length(args))

  strata <- list()
  for (i in seq_along(args)) {
    arg <- args[[i]]
    if (is.character(arg) && !is.list(arg)) {
      if (arg_names[i] != "") {
        stop("Whole columns are given without a name, e.g. \"Substratum\". ",
             "For a hand-picked stratum use a list: ", arg_names[i],
             " = list(column = values).", call. = FALSE)
      }
      check_strata_columns(arg, meta, usable)
      strata <- c(strata, cross_columns(arg, meta))
    } else if (is.list(arg)) {
      def <- check_stratum_def(arg, meta, usable)
      name <- if (arg_names[i] == "") stratum_label(def) else arg_names[i]
      if (!any(stratum_mask(meta, def))) {
        stop("No images in stratum `", name, "` (", stratum_label(def), ").",
             call. = FALSE)
      }
      strata <- c(strata, stats::setNames(list(def), name))
    } else {
      stop("Each stratum must be a column name or a list of ",
           "column = values. See ?define_strata.", call. = FALSE)
    }
  }

  repeated <- unique(names(strata)[duplicated(names(strata))])
  if (length(repeated) > 0) {
    stop("Strata named more than once: ", paste(repeated, collapse = ", "),
         ". Give each a different name.", call. = FALSE)
  }
  warn_shared_images(strata, meta)
  out <- set_st4_settings(x, strata = strata, stratum = NULL,
                          n_strata = length(strata))
  class(out) <- c("st4_strata", "st4_data", "data.frame")
  out
}

#' Take out the images of one stratum
#'
#' Keeps only the images in one of the strata set by [define_strata()].
#' Sample units are built and compared within one stratum, so this comes
#' before [su_curve()], [build_sample_units()] and [metric_cv()].
#'
#' All taxa are kept, including any with no individuals in the stratum. Taxa
#' with zero counts do not change richness or the diversity indices.
#'
#' @param x ST4 data with strata, from [define_strata()].
#' @param stratum Name or number of the stratum. Can be left out when only
#'   one stratum is defined.
#'
#' @return ST4 data (`st4_data`) holding only the images in `stratum`. The
#'   strata and the chosen stratum are kept in its settings (see
#'   [run_settings()]).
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
#' x <- define_strata(st4_data(counts, metadata), "Substratum")
#' get_stratum(x, "sand")
#' get_stratum(x, 2)
#' @export
get_stratum <- function(x, stratum) {
  check_su_images(x)
  strata <- st4_settings(x)$strata
  if (length(strata) == 0) {
    stop("No strata defined. Use define_strata() first.", call. = FALSE)
  }
  if (missing(stratum)) {
    if (length(strata) > 1) {
      stop("`stratum` is needed, as ", length(strata), " strata are ",
           "defined: ", show_some(names(strata), n = 10), call. = FALSE)
    }
    stratum <- 1
  }
  if (length(stratum) != 1 || is.na(stratum)) {
    stop("`stratum` must be a single name or number.", call. = FALSE)
  }
  if (is.numeric(stratum)) {
    if (stratum < 1 || stratum > length(strata) || stratum != round(stratum)) {
      stop("`stratum` must be between 1 and ", length(strata), ".",
           call. = FALSE)
    }
    stratum <- names(strata)[stratum]
  }
  if (!stratum %in% names(strata)) {
    stop("No stratum named `", stratum, "`. Strata defined: ",
         show_some(names(strata), n = 10), call. = FALSE)
  }
  keep <- stratum_mask(st4_meta(x), strata[[stratum]])
  out <- x[keep, ]
  rownames(out) <- NULL
  class(out) <- c("st4_data", "data.frame")
  set_st4_settings(out, stratum = stratum)
}

# The data of each stratum, as a named list: one entry per stratum for
# st4_strata data, otherwise one entry for the data as it is
split_strata <- function(x) {
  if (!inherits(x, "st4_strata")) {
    return(stats::setNames(list(x), st4_settings(x)$stratum %||% "all"))
  }
  strata <- st4_settings(x)$strata
  lapply(stats::setNames(seq_along(strata), names(strata)),
         function(i) get_stratum(x, i))
}

# Columns to put in front of a result with one row per `stratum`: the
# stratum name and, for st4_strata data, one column per strata column
stratum_columns <- function(x, stratum) {
  if (!inherits(x, "st4_strata")) return(data.frame(stratum = stratum))
  tab <- strata_table(x)
  tab$images <- NULL
  out <- tab[match(stratum, tab$stratum), , drop = FALSE]
  rownames(out) <- NULL
  out
}

# Names of the strata columns in a result, for printing
strata_column_names <- function(x) {
  if (!inherits(x, "st4_strata")) return(character())
  unique(unlist(lapply(st4_settings(x)$strata, names)))
}

# Runs `expr`, holding back its warnings, and gives each different warning
# once at the end. Used when the same code runs on every stratum.
with_unique_warnings <- function(expr) {
  held <- character()
  out <- withCallingHandlers(expr, warning = function(w) {
    held <<- c(held, conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  for (w in unique(held)) warning(w, call. = FALSE)
  out
}

# Plots draw one stratum for now
check_one_stratum_result <- function(x) {
  if ("stratum" %in% names(x) && length(unique(x$stratum)) > 1) {
    stop("Plots of several strata are not ready yet. Take one stratum out ",
         "with get_stratum() and plot its results.", call. = FALSE)
  }
}

# Functions that work on one stratum at a time stop when given several
check_one_stratum <- function(x, fn) {
  if (inherits(x, "st4_strata")) {
    stop("`x` holds ", length(st4_settings(x)$strata), " strata. ", fn,
         "() works on one stratum for now: take one out with ",
         "get_stratum() first.", call. = FALSE)
  }
}

# ---- Helpers -----------------------------------------------------------------

check_strata_columns <- function(columns, meta, usable) {
  missing_cols <- setdiff(columns, usable)
  if (length(missing_cols) > 0) {
    stop("Column ", paste0("`", missing_cols, "`", collapse = ", "),
         " can't hold strata. Columns that can: ",
         paste(usable, collapse = ", "), ".", call. = FALSE)
  }
  if (anyDuplicated(columns)) {
    stop("Column `", columns[duplicated(columns)][1], "` given twice.",
         call. = FALSE)
  }
  for (column in columns) {
    n_na <- sum(is.na(meta[[column]]))
    if (n_na > 0) {
      stop(n_na, " images have no value in `", column, "`. Fix or drop ",
           "them before defining strata.", call. = FALSE)
    }
  }
}

# Checks a hand-picked stratum and returns it as a list of character values
check_stratum_def <- function(def, meta, usable) {
  if (length(def) == 0 || is.null(names(def)) || any(names(def) == "")) {
    stop("A hand-picked stratum is a list of column = values, e.g. ",
         "list(Substratum = \"rock\").", call. = FALSE)
  }
  check_strata_columns(names(def), meta, usable)
  lapply(stats::setNames(names(def), names(def)), function(column) {
    wanted <- def[[column]]
    if (!is.atomic(wanted) || length(wanted) == 0 || anyNA(wanted)) {
      stop("Values for `", column, "` must be one or more values, not NA.",
           call. = FALSE)
    }
    wanted <- unique(as.character(wanted))
    levels <- levels(factor(meta[[column]]))
    unknown <- setdiff(wanted, levels)
    if (length(unknown) > 0) {
      stop("Not in `", column, "`: ", paste(unknown, collapse = ", "),
           ". Values in `", column, "`: ", show_some(levels, n = 20),
           call. = FALSE)
    }
    wanted
  })
}

# One stratum per combination of the values in `columns`, leaving out
# combinations with no images
cross_columns <- function(columns, meta) {
  levels <- lapply(stats::setNames(columns, columns),
                   function(column) levels(factor(meta[[column]])))
  combos <- expand.grid(levels, stringsAsFactors = FALSE)
  defs <- lapply(seq_len(nrow(combos)), function(i) as.list(combos[i, , drop = FALSE]))
  defs <- lapply(defs, function(def) lapply(def, as.character))
  found <- vapply(defs, function(def) any(stratum_mask(meta, def)), logical(1))
  if (!all(found)) {
    message(sum(!found), " of ", length(defs), " combinations of ",
            paste(columns, collapse = ", "), " have no images and are left ",
            "out.")
  }
  defs <- defs[found]
  stats::setNames(defs, vapply(defs, function(def) {
    paste(unlist(def), collapse = " / ")
  }, character(1)))
}

# TRUE for images in the stratum: every column matches one of its values
stratum_mask <- function(meta, def) {
  Reduce(`&`, lapply(names(def), function(column) {
    as.character(meta[[column]]) %in% def[[column]]
  }))
}

# "Substratum = rock + sand & Observer = Observer 1"
stratum_label <- function(def) {
  paste(names(def), "=", vapply(def, paste, character(1), collapse = " + "),
        collapse = " & ")
}

warn_shared_images <- function(strata, meta) {
  if (length(strata) < 2) return(invisible())
  masks <- vapply(strata, function(def) stratum_mask(meta, def),
                  logical(nrow(meta)))
  masks <- matrix(masks, nrow = nrow(meta))
  shared <- crossprod(masks)
  pairs <- which(upper.tri(shared) & shared > 0, arr.ind = TRUE)
  if (nrow(pairs) == 0) return(invisible())
  desc <- sprintf("%s and %s (%d)", names(strata)[pairs[, 1]],
                  names(strata)[pairs[, 2]], shared[pairs])
  warning("Strata share images: ", show_some(desc, n = 5), ". Equation 1 ",
          "assumes the strata compared are separate groups.", call. = FALSE)
}

#' The strata defined
#'
#' Lists the strata set by [define_strata()]: one row per stratum, with its
#' number of images and the values it takes from each column used. `(any)`
#' means the stratum doesn't use that column.
#'
#' @param x ST4 data with strata, from [define_strata()].
#'
#' @return A data frame with `stratum`, `images`, and one column per
#'   metadata column used by the strata.
#'
#' @examples
#' counts <- data.frame(
#'   FileName = paste0("t", 1:4),
#'   asterias = c(2, 0, 1, 0),
#'   cerianthid = c(0, 3, 1, 1)
#' )
#' metadata <- data.frame(
#'   FileName = paste0("t", 1:4),
#'   Area_seabed_m2 = c(7.4, 6.9, 7.1, 7.0),
#'   Substratum = c("rock", "sand", "sand", "rock"),
#'   Observer = c("A", "A", "B", "B")
#' )
#' x <- define_strata(st4_data(counts, metadata), c("Substratum", "Observer"))
#' strata_table(x)
#' @export
strata_table <- function(x) {
  check_st4_data(x)
  s <- st4_settings(x)
  strata <- s$strata
  if (length(strata) == 0) {
    stop("No strata defined. Use define_strata() first.", call. = FALSE)
  }
  meta <- st4_meta(x)
  columns <- unique(unlist(lapply(strata, names)))
  out <- data.frame(
    stratum = names(strata),
    images = vapply(strata, function(def) sum(stratum_mask(meta, def)),
                    integer(1)),
    row.names = NULL
  )
  for (column in columns) {
    out[[column]] <- vapply(strata, function(def) {
      if (is.null(def[[column]])) "(any)" else
        paste(def[[column]], collapse = " + ")
    }, character(1))
  }
  out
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
#' shown; use `print(x, n = Inf)` or [View()] to see them all. Subsets, such
#' as `opts[opts$type == "column", ]`, are plain data frames.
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

# Subsets, such as opts[opts$type == "column", ], are plain data frames
#' @export
`[.strata_options` <- function(x, ...) {
  out <- NextMethod()
  if (is.data.frame(out)) class(out) <- "data.frame"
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
