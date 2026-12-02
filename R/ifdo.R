# Reading the iFDO image metadata template and the BODC annotation and label
# templates, for st4_data(). Each template sheet has header rows, each with a
# row label in the first column ("iFDO Field", "Attribute name", ...), then
# the data rows with that first column empty. The first row holds the column
# names.

# Columns read as text, never as numbers: ids such as 20180525072343
ifdo_text_columns <- c("image-filename", "image-uuid", "image-UUID",
                       "annotation-uuid", "annotation-label-name",
                       "label-name", "label-name-uuid")

is_xlsx_with_sheet <- function(x, sheet) {
  if (!is.character(x) || length(x) != 1 || !file.exists(x) ||
      !tolower(tools::file_ext(x)) %in% c("xlsx", "xls")) {
    return(FALSE)
  }
  need_readxl()
  sheet %in% readxl::excel_sheets(x)
}

is_ifdo_images <- function(x) is_xlsx_with_sheet(x, "Event items")

# Annotations: the BODC template, or a table with one row per annotation
is_annotations <- function(x) {
  if (is_xlsx_with_sheet(x, "annotation-attributes")) return(TRUE)
  if (is.character(x) && length(x) == 1 && file.exists(x)) {
    x <- tryCatch(utils::head(read_input(x, "counts")), error = function(e) NULL)
  }
  is.data.frame(x) &&
    all(c("image-filename", "annotation-label-name") %in% clean_names(names(x)))
}

# Names without leading or trailing spaces, including non-breaking spaces,
# which the templates often have
clean_names <- function(x) {
  gsub("^[\\s\\x{00A0}]+|[\\s\\x{00A0}]+$", "", x, perl = TRUE)
}

# One sheet of a template, as a data frame of its data rows
read_template_sheet <- function(file, sheet) {
  need_readxl()
  x <- suppressMessages(readxl::read_excel(file, sheet = sheet,
                                           col_names = FALSE,
                                           col_types = "text"))
  x <- as.data.frame(x, stringsAsFactors = FALSE)
  header <- clean_names(unlist(x[1, ], use.names = FALSE))
  body <- x[is.na(x[[1]]), -1, drop = FALSE]
  names(body) <- header[-1]
  body <- body[!is.na(names(body)) & names(body) != ""]
  body <- body[rowSums(!is.na(body)) > 0, , drop = FALSE]
  rownames(body) <- NULL
  type_columns(body)
}

# Numbers to numbers, except the id columns
type_columns <- function(x) {
  names(x) <- clean_names(names(x))
  for (col in setdiff(names(x), ifdo_text_columns)) {
    if (is.character(x[[col]])) {
      x[[col]] <- utils::type.convert(x[[col]], as.is = TRUE)
    }
  }
  for (col in intersect(names(x), ifdo_text_columns)) {
    x[[col]] <- as.character(x[[col]])
  }
  x
}

# The image metadata from the iFDO template, without its empty columns
read_ifdo_images <- function(file) {
  x <- read_template_sheet(file, "Event items")
  x[vapply(x, function(v) !all(is.na(v)), logical(1))]
}

read_annotations <- function(x) {
  if (is_xlsx_with_sheet(x, "annotation-attributes")) {
    return(read_template_sheet(x, "annotation-attributes"))
  }
  x <- read_input(x, "counts")
  names(x) <- clean_names(names(x))
  x
}

read_labels <- function(labels) {
  if (is.character(labels) && length(labels) == 1 &&
      is_xlsx_with_sheet(labels, "label-attributes")) {
    labels <- read_template_sheet(labels, "label-attributes")
  }
  if (is.data.frame(labels)) {
    names(labels) <- clean_names(names(labels))
    if (!"label-name" %in% names(labels)) {
      stop("`labels` needs a `label-name` column.", call. = FALSE)
    }
    labels <- labels[["label-name"]]
  }
  if (!is.character(labels)) {
    stop("`labels` must be the BODC label template, a data frame with a ",
         "`label-name` column, or a vector of label names.", call. = FALSE)
  }
  unique(labels[!is.na(labels)])
}

# Counts per image and label from annotations, one row per individual.
# Returns a data frame: the image id column, then one column per label, with
# a row for every image in `image_ids` (0 for images with no annotations).
annotations_to_counts <- function(ann, image_ids, labels = NULL,
                                  creator = NULL, id = "image-filename") {
  for (col in c("image-filename", "annotation-label-name")) {
    if (!col %in% names(ann)) {
      stop("Column `", col, "` not found in the annotations.", call. = FALSE)
    }
  }
  ann <- ann[!is.na(ann[["annotation-label-name"]]), , drop = FALSE]

  if (!is.null(creator)) {
    if (!"annotation-creator" %in% names(ann)) {
      stop("`creator` needs an `annotation-creator` column.", call. = FALSE)
    }
    keep <- ann[["annotation-creator"]] %in% creator
    if (!any(keep)) {
      stop("No annotations by ", paste0("\"", creator, "\"", collapse = ", "),
           ". Creators in the data: ",
           show_some(unique(ann[["annotation-creator"]]), n = 10),
           call. = FALSE)
    }
    ann <- ann[keep, , drop = FALSE]
  } else if ("annotation-human-reviewer" %in% names(ann)) {
    reviewer <- ann[["annotation-human-reviewer"]]
    reviewed <- !is.na(reviewer) & !tolower(reviewer) %in% c("", "none")
    if (any(reviewed) && !all(reviewed)) {
      message("Counting the ", sum(reviewed), " reviewed annotations. The ",
              sum(!reviewed), " unreviewed ones are left out, as they are ",
              "the same individuals. Use `creator` to choose others.")
      ann <- ann[reviewed, , drop = FALSE]
    }
  }

  images <- as.character(ann[["image-filename"]])
  # Annotated images missing from the metadata have no area or strata, so
  # their annotations are left out
  not_in_meta <- setdiff(images, image_ids)
  if (length(not_in_meta) > 0) {
    drop <- images %in% not_in_meta
    warning(length(not_in_meta), " annotated images are not in the ",
            "metadata, so their ", sum(drop), " annotations are left out: ",
            show_some(not_in_meta), call. = FALSE)
    ann <- ann[!drop, , drop = FALSE]
    images <- images[!drop]
  }

  used <- ann[["annotation-label-name"]]
  taxa <- if (is.null(labels)) sort(unique(used)) else read_labels(labels)
  not_in_set <- setdiff(used, taxa)
  if (length(not_in_set) > 0) {
    warning("Annotation labels not in the label set: ",
            show_some(not_in_set, n = 10), ". They are counted as taxa of ",
            "their own.", call. = FALSE)
    taxa <- c(taxa, sort(not_in_set))
  }

  tab <- table(factor(images, levels = image_ids),
               factor(used, levels = taxa))
  counts <- as.data.frame.matrix(tab)
  out <- data.frame(id = image_ids, stringsAsFactors = FALSE)
  names(out) <- id
  out <- cbind(out, counts)
  names(out) <- c(id, taxa)
  rownames(out) <- NULL
  out
}
