#' Split images between observers
#'
#' Picks the images with the given tags and shares them out between a number
#' of observers for annotation. Images are dealt out at random within each
#' tag, so every observer gets an equal share of every tag (to within one
#' image). This spreads each observer's bias across the tags, rather than,
#' say, all the sand images going to one observer and their bias being built
#' into the sand results.
#'
#' Tags are looked for in every metadata column, or only in `columns`. With
#' `match = "any"` an image is picked if it has at least one of the tags;
#' with `match = "all"` it needs every tag. Images are grouped by the tags
#' they have, so an image tagged both `"sand"` and `"intermediate"` (in
#' different columns) is in the group `"sand & intermediate"`, and each image
#' is dealt out once.
#' Within each group the images are shuffled and dealt to the observers in
#' turn. The observer dealt to first changes from group to group, so the odd
#' images left over do not all go to the same observer.
#'
#' With `share = TRUE`, `n_shared` images from each group go to every
#' observer, for comparing observers. The rest are dealt out as above.
#'
#' Tags are matched as a factor with the tags as the levels, so tags with no
#' images show as 0 in the table, and a warning names any tag not found in
#' the data (often a typo or a difference in case, such as `"Sand"`).
#'
#' @param x Image metadata: ST4 data from [st4_data()] or
#'   [select_stratum()], or a data frame with one row per image. Images do not
#'   need to be annotated yet.
#' @param tags The tags to pick images by, such as `c("sand", "coarse")`.
#' @param observers The number of observers, or their names, such as
#'   `c("Jen", "Emme")`.
#' @param match `"any"` to pick images with at least one of the tags, or
#'   `"all"` for images with every tag.
#' @param columns Metadata columns to look for the tags in. By default every
#'   column apart from the image id and seabed area.
#' @param share If `TRUE`, `n_shared` images from each group go to every
#'   observer.
#' @param n_shared Number of images from each group that every observer gets,
#'   when `share = TRUE`. Fewer if a group has fewer images.
#' @param id Name of the image id column, if `x` is a data frame.
#' @param seed Seed for the random shuffle. The same seed gives the same split.
#'
#' @return An `observer_split` object: a data frame with one row per image
#'   and observer, and columns `FileName` (image id), `Group` (the tags the
#'   image has), `Observer` and `Shared` (`TRUE` for images every observer
#'   gets). Printing it shows the number of images per observer and tag. Use
#'   `table()` on its columns for other counts, and [utils::write.csv()] to
#'   save it, for example one file per observer with
#'   `split(out, out$Observer)`.
#'
#' @examples
#' metadata <- read.csv(system.file("extdata", "synthetic_metadata.csv",
#'                                  package = "ST4"))
#'
#' # Sand and coarse images, split between 2 observers
#' out <- assign_observers(metadata, c("sand", "coarse"), observers = 2,
#'                         seed = 1)
#' out
#' head(out)
#'
#' # Hard habitat images, 3 named observers, 5 images seen by all of them
#' assign_observers(metadata, "hard", observers = c("A", "B", "C"),
#'                  columns = "Habitat", share = TRUE, seed = 1)
#'
#' # Images with both tags: sand + hard substratum in the intermediate habitat
#' assign_observers(metadata, c("sand + hard", "intermediate"), observers = 2,
#'                  match = "all", seed = 1)
#' @export
assign_observers <- function(x, tags, observers, match = c("any", "all"),
                             columns = NULL, share = FALSE, n_shared = 5,
                             id = "FileName", seed = NULL) {
  match <- match.arg(match)
  if (inherits(x, "st4_data")) {
    check_st4_data(x)
    meta <- st4_meta(x)
    id <- st4_settings(x)$id
    skip <- c(id, st4_settings(x)$area, "n_images")
  } else if (is.data.frame(x)) {
    meta <- x
    if (!id %in% names(meta)) {
      stop("Column `", id, "` not found. Give the image id column with `id`.",
           call. = FALSE)
    }
    skip <- c(id, "Area_seabed_m2")
  } else {
    stop("`x` must be ST4 data from st4_data() or a data frame ",
         "of image metadata.", call. = FALSE)
  }
  if (!is.character(tags) || length(tags) == 0 || anyNA(tags)) {
    stop("`tags` must be text, such as c(\"sand\", \"coarse\").",
         call. = FALSE)
  }
  tags <- unique(tags)
  observers <- observer_names(observers)
  if (is.null(columns)) columns <- setdiff(names(meta), skip)
  missing <- setdiff(columns, names(meta))
  if (length(missing) > 0) {
    stop("Columns not found in the metadata: ",
         paste(missing, collapse = ", "), call. = FALSE)
  }
  if (!is.logical(share) || length(share) != 1 || is.na(share)) {
    stop("`share` must be TRUE or FALSE.", call. = FALSE)
  }
  if (share) check_count(n_shared, "n_shared", min = 1)

  # Which tags each image has, in any of the columns
  has <- vapply(tags, function(tag) {
    Reduce(`|`, lapply(columns, function(col) {
      v <- as.character(meta[[col]])
      !is.na(v) & v == tag
    }), FALSE)
  }, logical(nrow(meta)))
  has <- matrix(has, nrow = nrow(meta), dimnames = list(NULL, tags))

  not_found <- tags[colSums(has) == 0]
  if (length(not_found) > 0) {
    warning("No images have the tag(s) ", paste0("\"", not_found, "\"",
                                                 collapse = ", "),
            ". Check the spelling and case.", call. = FALSE)
  }
  keep <- if (match == "any") rowSums(has) > 0 else rowSums(has) == ncol(has)
  if (!any(keep)) {
    stop("No images have ", if (match == "any") "any" else "all",
         " of the tags.", call. = FALSE)
  }

  # Group: the tags each image has, in the order given
  group <- apply(has[keep, , drop = FALSE], 1, function(h) {
    paste(tags[h], collapse = group_sep)
  })
  images <- as.character(meta[[id]][keep])
  groups <- unique(group[order(match(group, unique(group)))])

  deal <- function() {
    rows <- list()
    start <- 0
    for (g in groups) {
      ids <- images[group == g]
      ids <- ids[sample.int(length(ids))]
      shared <- character(0)
      if (share) {
        shared <- ids[seq_len(min(n_shared, length(ids)))]
        ids <- setdiff(ids, shared)
      }
      if (length(shared) > 0) {
        rows[[length(rows) + 1]] <- data.frame(
          FileName = rep(shared, each = length(observers)), Group = g,
          Observer = rep(observers, length(shared)), Shared = TRUE
        )
      }
      if (length(ids) > 0) {
        who <- observers[(start + seq_along(ids) - 1) %% length(observers) + 1]
        rows[[length(rows) + 1]] <- data.frame(FileName = ids, Group = g,
                                               Observer = who, Shared = FALSE)
        start <- (start + length(ids)) %% length(observers)
      }
    }
    do.call(rbind, rows)
  }
  out <- if (is.null(seed)) deal() else withr::with_seed(seed, deal())
  out <- out[order(match(out$Observer, observers), match(out$Group, groups)), ]
  rownames(out) <- NULL
  names(out)[1] <- id

  structure(out, tags = tags, observers = observers, match = match,
            columns = columns, share = share,
            n_shared = if (share) n_shared else NULL, seed = seed,
            class = c("observer_split", "data.frame"))
}

# Images per observer and tag, counted from the rows of `x`. Observers and
# tags are factors with every one as a level, so any with no images show as 0.
images_per_tag <- function(x) {
  tags <- attr(x, "tags")
  observers <- factor(x$Observer, levels = attr(x, "observers"))
  in_group <- strsplit(x$Group, group_sep, fixed = TRUE)
  counts <- vapply(tags, function(tag) {
    n <- tapply(vapply(in_group, function(g) tag %in% g, logical(1)),
                observers, sum)
    n[is.na(n)] <- 0
    n
  }, numeric(nlevels(observers)))
  matrix(counts, nrow = nlevels(observers),
         dimnames = list(Observer = levels(observers), Tag = tags))
}

#' @export
print.observer_split <- function(x, ...) {
  if (!is_whole_result(x, c("tags", "observers"),
                       c("Group", "Observer", "Shared"))) {
    return(print_plain(x, ...))
  }
  observers <- attr(x, "observers")
  n_images <- length(unique(x[[1]]))
  cat("Images split between observers\n")
  cat("Images: ", n_images, ", observers: ", length(observers), "\n", sep = "")
  cat("Tags (", attr(x, "match"), "): ",
      paste(attr(x, "tags"), collapse = ", "), "\n", sep = "")
  if (isTRUE(attr(x, "share"))) {
    cat("Shared: up to ", attr(x, "n_shared"), " images per group seen by ",
        "every observer (", length(unique(x[[1]][x$Shared])), " images)\n",
        sep = "")
  }
  cat("\nImages per observer and tag\n")
  print(images_per_tag(x))
  cat("\nImages per observer and group\n")
  print(table(Observer = factor(x$Observer, levels = observers),
              Group = factor(x$Group, levels = unique(x$Group))))
  invisible(x)
}

# Joins the tags of a group. Not " + ", which tags often contain (e.g. the
# substratum "sand + hard").
group_sep <- " & "

# Observer names from a number (Observer 1, Observer 2, ...) or given names
observer_names <- function(observers) {
  if (is.numeric(observers)) {
    check_count(observers, "observers", min = 2)
    return(paste("Observer", seq_len(observers)))
  }
  if (!is.character(observers) || length(observers) < 2 ||
      anyNA(observers) || anyDuplicated(observers)) {
    stop("`observers` must be a number of observers (2 or more) or their ",
         "names, all different.", call. = FALSE)
  }
  observers
}
