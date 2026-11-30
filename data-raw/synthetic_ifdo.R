# Builds the synthetic example data in iFDO / BODC submission format
# (inst/extdata/synthetic_ifdo_*.xlsx) from the synthetic CSVs. Made-up values
# only. See ?synthetic_ifdo for what is in the files.
#
# The layout copies the latest formats: image metadata in the iFDO metadata
# template ("Event header" and "Event items" sheets) and annotations and
# labels in the BODC v3 submission templates. Only the fields ST4 needs are
# filled in, as in real example data: image filename, seabed area and strata.
#
# The reviewer labels give back synthetic_counts.csv exactly, so the files can
# be used to test reading iFDO data (#34).
#
# Needs writexl. Run from the package root: source("data-raw/synthetic_ifdo.R")

seed <- 2026
counts <- utils::read.csv("inst/extdata/synthetic_counts.csv", row.names = 1,
                          check.names = FALSE)
meta <- utils::read.csv("inst/extdata/synthetic_metadata.csv", row.names = 1)
counts <- counts[meta$FileName, ]
taxa <- colnames(counts)

# Deterministic UUID-like ids, so the files are the same each time
make_uuids <- function(n) {
  hex <- function(k) {
    vapply(seq_len(n), function(i) {
      paste(sample(c(0:9, letters[1:6]), k, replace = TRUE), collapse = "")
    }, character(1))
  }
  paste(hex(8), hex(4), hex(4), hex(4), hex(12), sep = "-")
}

# A sheet of a template: header rows (each starting with its row label), then
# the data rows with an empty first column, as in the templates
template_sheet <- function(header, data) {
  data <- data.frame(lapply(data, function(v) {
    v <- as.character(v)
    v[is.na(v)] <- ""
    v
  }), check.names = FALSE)
  body <- cbind(" " = "", data)
  names(body) <- paste0("V", seq_along(body))
  head <- as.data.frame(do.call(rbind, header), stringsAsFactors = FALSE)
  names(head) <- names(body)
  rbind(head, body)
}

# Two-column sheet of set attributes: name and value
attribute_sheet <- function(values) {
  data.frame(V1 = c("Attribute name", names(values)),
             V2 = c("Value", unname(values)))
}

withr::with_seed(seed, {

  # ---- Images ----------------------------------------------------------------

  # Site code as numbers, like real data (1, 4, 7), from the latitude
  site <- c(1, 4, 7)[cut(meta$Latitude, 3, labels = FALSE)]
  datetime <- format(as.POSIXct("2026-06-01 08:00:00", tz = "UTC") +
                       30 * (seq_len(nrow(meta)) - 1),
                     "%Y-%m-%d %H:%M:%OS")
  images <- data.frame(
    "image-filename" = meta$FileName,
    "image-datetime" = datetime,
    "image-latitude" = meta$Latitude,
    "image-longitude" = meta$Longitude,
    "image-area-square-meter" = meta$Area_seabed_m2,
    "StratumType1" = meta$Substratum,
    "StratumType2" = meta$Habitat,
    "StratumType3" = site,
    check.names = FALSE
  )
  image_header <- list(
    c("iFDO Field", names(images)),
    c("Allowed Value(s)",
      "<project>_<event>_<sensor>_[free-text_]<datetime>.[jpg,png,tif,raw,...]",
      "string", "number [minimum: -90; maximum: 90]",
      "number [minimum: -180; maximum: 180]", "number [exclusiveMinimum:0]",
      "", "", ""),
    c("Explanation",
      "A filename string to identify the image data on disk (no absolute path!)",
      "The fully-qualified ISO8601 UTC time of image acquisition",
      "Y-coordinate of the camera center in decimal degrees",
      "X-coordinate of the camera center in decimal degrees",
      "The footprint of the entire image in square meters.",
      "Substratum", "Habitat", "Site code")
  )
  image_set <- data.frame(
    V1 = c("iFDO fields", "image-set-name", "image-set-uuid", "image-project",
           "image-context", "image-abstract", "image-license"),
    V2 = c("Value", "ST4 synthetic image set", make_uuids(1), "ST4",
           "Synthetic example data",
           paste("Made-up seabed images for trying out the ST4 package.",
                 "None of the values come from a real survey."),
           "Apache-2.0")
  )

  # ---- Observers -------------------------------------------------------------

  # Each image goes to Observer 1 or 2, shuffled and dealt out in turn within
  # each substratum, so both see every substratum
  observer <- character(nrow(meta))
  for (s in unique(meta$Substratum)) {
    rows <- which(meta$Substratum == s)
    rows <- rows[sample.int(length(rows))]
    observer[rows] <- paste("Observer", rep_len(1:2, length(rows)))
  }

  # ---- Annotations -----------------------------------------------------------

  # One row per individual: the image and the true taxon
  cells <- which(as.matrix(counts) > 0, arr.ind = TRUE)
  n <- as.matrix(counts)[cells]
  individuals <- data.frame(
    image = rep(rownames(counts)[cells[, "row"]], n),
    taxon = rep(taxa[cells[, "col"]], n)
  )
  individuals <- individuals[order(match(individuals$image, meta$FileName)), ]
  individuals$observer <- observer[match(individuals$image, meta$FileName)]
  k <- nrow(individuals)

  # The observer's own label: mostly right, about 8% a different taxon, and a
  # few labels that are not in the label set (one unknown, one typo)
  own <- individuals$taxon
  wrong <- sample.int(k, round(0.08 * k))
  own[wrong] <- sample(taxa, length(wrong), replace = TRUE)
  not_in_set <- sample(setdiff(seq_len(k), wrong), 6)
  own[not_in_set] <- rep(c("taxon_99", "Taxon_05"), 3)

  specimen <- paste("Specimen", seq_len(k))
  coords <- paste0("[", sample(100:3900, k, TRUE), ", ",
                   sample(100:2900, k, TRUE), "]")
  annotations <- data.frame(
    "annotation-uuid" = make_uuids(2 * k),
    "image-filename" = rep(individuals$image, each = 2),
    "image-UUID" = "",
    "annotation-human-or-machine" = "Human",
    "annotation-creator" = c(rbind(
      individuals$observer,
      paste0("Reviewer identification (found by ", individuals$observer, ")")
    )),
    "annotation-creator-id" = "",
    "annotation-creation-datetime" = "",
    "annotation-label-name" = c(rbind(own, individuals$taxon)),
    "annotation-shape-name" = "Point",
    "annotation-coordinates" = rep(coords, each = 2),
    "annotation-measurement" = "",
    "annotation-human-reviewer" = rep(c("None", "Reviewer"), k),
    "annotation-human-reviewer-id" = "",
    "annotation-additional-info" = rep(specimen, each = 2),
    check.names = FALSE
  )
  annotation_header <- list(
    c("Attribute name", "annotation-uuid", "image-filename", "image-UUID",
      "annotation-human-or-machine", "annotation-creator", "",
      "annotation-creation-datetime", "annotation-label-name",
      "annotation-shape-name", "annotation-coordinates",
      "annotation-measurement", "annotation-human-reviewer", "",
      "annotation-additional-info"),
    c("Allowed value(s)", "UUID", "Text", "UUID", "Text", "Name",
      "Orcid or E-mail", "ISO 8601 date-time, UTC", "Text",
      "Controlled list based on svg shape standard",
      "Array of numbers [x1, y1, x2, y2, ...]", "Number", "Text (from list)",
      "Orcid or E-mail", "Text"),
    c("Description", "Unique identifier for the annotation",
      "Filename of the annotated image", "The image-uuid of the annotated file",
      "Whether annotation was made by a human or a machine",
      "Name of human(s) involved in annotation", "ID of human annotator",
      "Date and time of annotation", "Label assigned to annotation",
      "Shape of annotation", "Pixel coordinates of the shape's vertices",
      "In pixels", "Name of human reviewer", "ID of human reviewer",
      "Additional information"),
    c("Usage", "Required", "Required", "Required", "Required", "Required",
      "Recommended", "Recommended", "Required", "Required", "Recommended",
      "Optional", "Optional", "Optional", "Optional")
  )
  annotation_set <- attribute_sheet(c(
    "annotation-set-name" = "ST4 synthetic annotations",
    "annotation-set-project" = "ST4",
    "annotation-set-context" = "Synthetic example data",
    "annotation-set-abstract" = paste(
      "Made-up annotations for trying out the ST4 package. Each image was",
      "annotated by one of two observers, and every annotation was then",
      "reviewed. None of the values come from a real survey."),
    "annotation-set-creators" = "Observer 1, Observer 2",
    "annotation-set-license" = "Apache-2.0",
    "annotation-set-uuid" = make_uuids(1),
    "annotation-set-image-set-name" = "ST4 synthetic image set",
    "annotation-set-label-set-names" = "ST4 synthetic labels",
    "annotation-set-quantitative-or-qualitative" = "Quantitative",
    "annotation-set-quantification-type" = "Count"
  ))

  # ---- Labels ----------------------------------------------------------------

  labels <- data.frame(
    "label-name" = taxa,
    "label-parent-name" = "",
    "label-lowest-taxonomic-name" = sub("taxon_", "Synthetic taxon ", taxa),
    "label-lowest-AphiaID" = "",
    "label-name-is-lowest-taxon" = "True",
    "label-identification-qualifier" = "",
    "label-name-uuid" = make_uuids(length(taxa)),
    check.names = FALSE
  )
  label_header <- list(
    c("Attribute name", names(labels)),
    c("Allowed value(s)", "Text", "Text", "Text", "Integer", "True / False",
      "Text", "UUID"),
    c("Description", "Name of label as annotated", "Name of parent to label",
      "Most detailed taxonomic identification", "AphiaID",
      "If True, then label-name is the lowest taxon",
      "Open nomenclature terms", "UUID to differentiate similar labels"),
    c("Updated requirement", "Required", "Recommended", "Recommended",
      "Recommended", "Recommended", "Optional", "Required")
  )
  label_set <- attribute_sheet(c(
    "label-set-name" = "ST4 synthetic labels",
    "label-set-project" = "ST4",
    "label-set-context" = "Synthetic example data",
    "label-set-abstract" = "Made-up labels for the ST4 synthetic data.",
    "label-set-license" = "Apache-2.0",
    "label-set-uuid" = make_uuids(1)
  ))
})

writexl::write_xlsx(
  list("Event header" = image_set,
       "Event items" = template_sheet(image_header, images)),
  "inst/extdata/synthetic_ifdo_images.xlsx", col_names = FALSE
)
writexl::write_xlsx(
  list("annotation-set-attributes" = annotation_set,
       "annotation-attributes" = template_sheet(annotation_header,
                                                annotations)),
  "inst/extdata/synthetic_ifdo_annotations.xlsx", col_names = FALSE
)
writexl::write_xlsx(
  list("label-set-attributes" = label_set,
       "label-attributes" = template_sheet(label_header, labels)),
  "inst/extdata/synthetic_ifdo_labels.xlsx", col_names = FALSE
)
