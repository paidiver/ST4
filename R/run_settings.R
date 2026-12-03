#' Settings used to make a result
#'
#' Gets every setting behind a result in one place, like [stats::getCall()]
#' does for a model. Works on the data from [st4_data()],
#' [get_stratum()] and [build_sample_units()], and on the results of
#' [su_metrics()], [metric_cv()], [sample_size_table()], [sample_size_data()]
#' and [su_curve()].
#'
#' Results made from data also carry the settings of that data. For example
#' `run_settings(sample_size_data(sus, ...))` shows the stratum, sample unit
#' size and seed used to build `sus`, as well as the power and alpha.
#'
#' @param x A result from one of the functions above.
#' @param ... Not used.
#'
#' @return An `st4_settings` object: a named list of the settings used, so
#'   one can be taken out with `$`, for example `run_settings(sus)$seed`.
#'   Settings that don't apply to `x` are left out.
#'
#' @examples
#' counts_file <- system.file("extdata", "synthetic_counts.csv", package = "ST4")
#' metadata_file <- system.file("extdata", "synthetic_metadata.csv",
#'                              package = "ST4")
#' strata <- define_strata(st4_data(counts_file, metadata_file), "Substratum")
#' sand <- get_stratum(strata, "sand")
#' sus <- build_sample_units(sand, type = "area", size = 150, seed = 1)
#' run_settings(sus)
#'
#' from_sus <- sample_size_data(sus, delta = 40, metrics = "richness")
#' run_settings(from_sus)
#' run_settings(from_sus)$power
#' @export
run_settings <- function(x, ...) {
  UseMethod("run_settings")
}

#' @export
run_settings.default <- function(x, ...) {
  stop("No settings are stored on a ", class(x)[1], ". run_settings() ",
       "works on ST4 data and results, such as from build_sample_units() or ",
       "sample_size_data().", call. = FALSE)
}

#' @export
run_settings.st4_data <- function(x, ...) {
  new_settings(data_settings(x))
}

#' @export
run_settings.su_metrics <- function(x, ...) {
  new_settings(c(attr(x, "data_settings"), list(metrics = names(x)[-1])))
}

#' @export
run_settings.metric_cv <- function(x, ...) {
  new_settings(c(attr(x, "data_settings"), list(metrics = x$metric)))
}

#' @export
run_settings.sample_size_table <- function(x, ...) {
  s <- attr(x, "settings")
  new_settings(c(
    list(cv = as.numeric(rownames(x)), delta = as.numeric(colnames(x))),
    sample_size_settings(s, from_data = FALSE)
  ))
}

#' @export
run_settings.sample_size_data <- function(x, ...) {
  new_settings(c(
    attr(x, "data_settings"),
    list(metrics = x$metric, delta = attr(x, "delta")),
    sample_size_settings(attr(x, "settings"),
                         from_data = isTRUE(attr(x, "n_strata_from_data")))
  ))
}

#' @export
run_settings.su_curve <- function(x, ...) {
  s <- attr(x, "settings")
  new_settings(c(
    attr(x, "data_settings"),
    list(metrics = unique(x$metric), times = s$times, replace = s$replace,
         band = s$band, max_images = s$max_images,
         curve_seed = attr(x, "seed"))
  ))
}

#' @export
print.st4_settings <- function(x, ...) {
  cat("Run settings\n")
  values <- vapply(x, function(v) {
    v <- if (is.character(v)) v else format(v, trim = TRUE)
    paste(v, collapse = ", ")
  }, character(1))
  # Units and plain words for a few values; the stored values stay numbers
  if (!is.null(x$su_size)) {
    values[["su_size"]] <- paste(values[["su_size"]], su_size_unit(x$su_type))
  }
  if (isTRUE(is.infinite(x$max_n))) values[["max_n"]] <- "no limit"
  labels <- settings_labels[names(x)]
  labels[is.na(labels)] <- names(x)[is.na(labels)]
  cat(paste0("  ", format(labels), "  ", values), sep = "\n")
  invisible(x)
}

# Settings of ST4 data, for run_settings() and for results made
# from it. NULL entries are dropped by new_settings().
data_settings <- function(x) {
  s <- st4_settings(x)
  out <- list(
    data_citation = s$data_citation,
    units = paste(nrow(st4_comm(x)), s$unit),
    strata = if (length(s$strata) > 0) show_some(names(s$strata), n = 6),
    stratum = if (!is.null(s$stratum)) describe_stratum(x),
    n_strata = s$n_strata
  )
  if (is_composite(x)) {
    out <- c(out, list(
      su_type = s$sample_units$type,
      su_size = s$sample_units$size,
      images_used = sum(st4_meta(x)$n_images),
      images_dropped = s$n_dropped,
      seed = s$seed
    ))
  }
  out
}

sample_size_settings <- function(s, from_data) {
  list(
    alpha = s$alpha,
    power = s$power,
    strata_compared = s$n_strata,
    strata_compared_from = if (from_data) "define_strata()" else
      "sample_size_control()",
    min_n = s$min_n,
    max_n = s$max_n
  )
}

new_settings <- function(x) {
  structure(Filter(Negate(is.null), x), class = "st4_settings")
}

# Labels for print.st4_settings()
settings_labels <- c(
  data_citation = "Data citation",
  units = "Units",
  strata = "Strata defined",
  stratum = "Stratum",
  n_strata = "Number of strata",
  su_type = "SUs built by",
  su_size = "SU size (at least)",
  images_used = "Images used",
  images_dropped = "Images left over",
  seed = "Seed (SUs)",
  metrics = "Metrics",
  cv = "CVs (%)",
  delta = "Delta (%)",
  alpha = "Alpha",
  power = "Power",
  strata_compared = "Strata compared",
  strata_compared_from = "Strata compared from",
  min_n = "Min SUs",
  max_n = "Max SUs",
  times = "Random orders",
  replace = "With replacement",
  band = "Band",
  max_images = "Images drawn (up to)",
  curve_seed = "Seed (curves)"
)
