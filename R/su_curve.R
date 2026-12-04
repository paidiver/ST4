#' Settings for sample unit size curves
#'
#' Holds the settings used by [su_curve()]. Every setting has a default, so
#' you only need to give the ones you want to change. Settings can be changed
#' in the same three ways as [sample_size_control()].
#'
#' @param times Number of random orders of images to draw. The curve is the
#'   median over all of them. 1000 follows the script used for Benoist et al.
#'   (2019).
#' @param replace Draw images with replacement, as Benoist et al. (2019) did.
#'   An image can then be drawn more than once, and the curve can go past the
#'   number of images in the stratum. Without replacement each image is used
#'   once, so every order ends with the same images and the spread shrinks to
#'   0 at the last image. A warning is given when this is `FALSE`.
#' @param max_images Number of images to add up to. Leave it out to use the
#'   number of images in the stratum, or the largest of `steps` if given.
#' @param steps Numbers of images to record the curve at, for example
#'   `c(1, 2, 5, 10, 20, 50, 100)`. Leave it out to record every number of
#'   images up to `max_images`. Fewer steps run faster and give a smaller
#'   result.
#' @param band Share of the random orders inside the shaded band, centred on
#'   the median. 0.95 gives the band from the 2.5% to the 97.5% quantile.
#' @param ... Not used. A misspelt setting name ends up here and stops with
#'   an error that suggests the right name.
#'
#' @return A `su_curve_control` object: a list of every setting. The names of
#'   the settings you changed are kept in `attr(x, "changed")`.
#'
#' @references
#' Benoist, N.M.A., Morris, K.J., Bett, B.J., et al. (2019). Monitoring mosaic
#' biotopes in a marine conservation zone by autonomous underwater vehicle.
#' *Conservation Biology*, 33(5), 1174-1186. \doi{10.1111/cobi.13312}
#'
#' @examples
#' # All the defaults
#' su_curve_control()
#'
#' # Fewer orders, recorded at a few numbers of images
#' su_curve_control(times = 200, steps = c(1, 5, 10, 50, 100))
#' @export
su_curve_control <- function(times = 1000, replace = TRUE, max_images = NULL,
                             steps = NULL, band = 0.95, ...) {
  check_unknown_settings(list(...),
                         names(formals(su_curve_control)),
                         "su_curve_control")
  check_count(times, "times", min = 2)
  if (!is.logical(replace) || length(replace) != 1 || is.na(replace)) {
    stop("`replace` must be TRUE or FALSE.", call. = FALSE)
  }
  if (!is.null(max_images)) check_count(max_images, "max_images", min = 1)
  if (!is.null(steps)) {
    if (!is.numeric(steps) || length(steps) == 0 || anyNA(steps) ||
        any(steps < 1) || any(steps != round(steps))) {
      stop("`steps` must be whole numbers of 1 or more.", call. = FALSE)
    }
    steps <- sort(unique(steps))
    if (!is.null(max_images) && any(steps > max_images)) {
      stop("`steps` cannot go past `max_images` (", max_images, ").",
           call. = FALSE)
    }
  }
  check_probability(band, "band")

  new_control(
    list(times = times, replace = replace, max_images = max_images,
         steps = steps, band = band),
    changed = setdiff(names(match.call())[-1], ""),
    class = "su_curve_control"
  )
}

#' Sample unit size curves
#'
#' Shows how each metric changes as more images are pooled into one sample
#' unit, to help choose the sample unit size. Images are drawn in a random
#' order and added one at a time. At each step the metric is worked out on
#' all the images drawn so far, pooled: density is all the individuals over
#' all the seabed area, and diversity indices are worked out by vegan on the
#' summed counts. This is repeated for many random orders, and the curve is
#' the median at each number of images, with a band showing the spread.
#'
#' This follows the approach of Benoist et al. (2019). By default images are
#' drawn with replacement, as in that paper (see [su_curve_control()]).
#'
#' The curves are worked out from running totals of the counts, so each
#' random order needs only one call to vegan for each metric, however many
#' images there are.
#'
#' @param x Single images, from [get_stratum()]. Composite SUs
#'   cannot be used.
#' @param metrics Metrics to work out, as in [metric_cv()]. Defaults to
#'   richness.
#' @param control Settings from [su_curve_control()], or a list of them.
#' @param seed Seed for the random orders. The same seed gives the same
#'   curves. Setting it here does not change the random numbers used by the
#'   rest of your R session. If `NULL`, the session's random numbers are
#'   used, so [set.seed()] works as usual.
#' @param keep_runs Keep every random order, not just the summary. Get them
#'   with [su_runs()]. Off by default, as the table can be large (orders x
#'   steps x metrics x strata rows).
#' @param ... Settings to change, given straight to this function instead of
#'   through `control`. For example `times = 200`.
#'
#' @return A `su_curve` object: a data frame with one row per number of
#'   images and metric. The columns are `images`, `area` and `individuals`
#'   (medians over the random orders), `metric`, and the metric's `median`,
#'   `lower` and `upper` (edges of the band), `mean` and `sd`. The settings
#'   used are kept in `attr(x, "settings")`, and the random orders in
#'   `attr(x, "runs")` when `keep_runs = TRUE`.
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
#' strata <- define_strata(st4_data(counts_file, metadata_file), "Substratum")
#' sand <- get_stratum(strata, "sand")
#'
#' curves <- su_curve(sand, c("richness", "density"), times = 200, seed = 1)
#' curves
#'
#' # Every random order, one row per order, step and metric
#' curves <- su_curve(sand, "richness", times = 50, seed = 1, keep_runs = TRUE)
#' head(su_runs(curves))
#' @export
su_curve <- function(x, metrics = "richness", control = su_curve_control(),
                     seed = NULL, keep_runs = FALSE, ...) {
  check_su_images(x)
  if (!isTRUE(keep_runs) && !isFALSE(keep_runs)) {
    stop("`keep_runs` must be TRUE or FALSE.", call. = FALSE)
  }
  control <- resolve_control(control, list(...), su_curve_control)
  metrics <- as_metric_list(metrics)
  parts <- split_strata(x)
  several <- length(parts) > 1

  # Images and steps for each stratum
  plans <- lapply(parts, function(p) curve_steps(nrow(p), control, several))
  capped <- names(parts)[vapply(plans, `[[`, logical(1), "capped")]
  if (length(capped) > 0) {
    message("Without replacement a curve stops at the images in its ",
            "stratum. Fewer images than `max_images` or `steps` in: ",
            show_some(capped, n = 10))
  }
  if (!several) {
    control$max_images <- plans[[1]]$max_images
    control$steps <- plans[[1]]$steps
  }

  if (!several && is.null(st4_settings(x)$stratum)) {
    warning("No stratum selected, so the curves may mix strata. Use ",
            "define_strata() and get_stratum() first.", call. = FALSE)
  }
  if (!control$replace) {
    warning("Images are drawn without replacement, so every order ends with ",
            "the same images and the spread shrinks to 0 at the last image.",
            call. = FALSE)
  }

  # One seed covers every stratum
  draw <- function() {
    lapply(names(parts), function(name) {
      draw_curves(parts[[name]], metrics, control$times, plans[[name]]$steps,
                  plans[[name]]$max_images, control$replace)
    })
  }
  runs <- if (is.null(seed)) draw() else withr::with_seed(seed, draw())
  names(runs) <- names(parts)

  n_empty <- vapply(runs, `[[`, numeric(1), "n_empty")
  if (sum(n_empty) > 0 && any(is_diversity_metric(unlist(metrics)))) {
    n_steps <- sum(vapply(plans, function(p) length(p$steps), integer(1)))
    warning("In ", sum(n_empty), " of ", control$times * n_steps,
            " steps the images drawn so far had no individuals",
            if (several) paste0(" (strata: ",
                                show_some(names(runs)[n_empty > 0], n = 10),
                                ")"),
            ". Diversity indices there are as vegan gives them (Shannon 0, ",
            "Simpson 1, inverse Simpson Inf).", call. = FALSE)
  }

  probs <- c((1 - control$band) / 2, 1 - (1 - control$band) / 2)
  rows <- lapply(names(runs), function(stratum) {
    run <- runs[[stratum]]
    do.call(rbind, lapply(names(metrics), function(name) {
      v <- run$values[, , name, drop = TRUE]
      v <- matrix(v, nrow = control$times)
      band <- apply(v, 2, stats::quantile, probs = probs, na.rm = TRUE,
                    names = FALSE)
      data.frame(
        stratum = stratum,
        images = plans[[stratum]]$steps,
        area = apply(run$area, 2, stats::median),
        individuals = apply(run$individuals, 2, stats::median),
        metric = name,
        median = apply(v, 2, stats::median, na.rm = TRUE),
        lower = band[1, ],
        upper = band[2, ],
        mean = colMeans(v, na.rm = TRUE),
        sd = apply(v, 2, stats::sd, na.rm = TRUE)
      )
    }))
  })
  out <- do.call(rbind, rows)
  out <- cbind(stratum_columns(x, out$stratum), out[-1])
  kept <- if (keep_runs) runs_table(x, runs, plans, metrics, control$times)

  structure(out, settings = control, runs = kept,
            data = describe_data(x), stratum = describe_stratum(x),
            strata_columns = strata_column_names(x),
            n_images = vapply(parts, nrow, integer(1)),
            data_citation = st4_settings(x)$data_citation,
            data_settings = data_settings(x), seed = seed,
            class = c("su_curve", "data.frame"))
}

# Every random order as a long table: one row per order, step and metric
runs_table <- function(x, runs, plans, metrics, times) {
  rows <- lapply(names(runs), function(stratum) {
    run <- runs[[stratum]]
    steps <- plans[[stratum]]$steps
    do.call(rbind, lapply(names(metrics), function(name) {
      v <- matrix(run$values[, , name, drop = TRUE], nrow = times)
      # t(): one order's steps together, in order of images
      data.frame(stratum = stratum,
                 run = rep(seq_len(times), each = length(steps)),
                 images = rep(steps, times),
                 area = as.vector(t(run$area)),
                 individuals = as.vector(t(run$individuals)),
                 metric = name,
                 value = as.vector(t(v)))
    }))
  })
  out <- do.call(rbind, rows)
  cbind(stratum_columns(x, out$stratum), out[-1])
}

#' Every random order behind sample unit size curves
#'
#' The raw accumulations behind [su_curve()]: for each random order of
#' images, the metric after 1, 2, 3, ... images are pooled. The curve's
#' median and band are summaries of these.
#'
#' @param x A `su_curve` object made with `keep_runs = TRUE`.
#'
#' @return A data frame with one row per random order, step and metric:
#'   `stratum` (and the strata columns), `run` (the order, 1 to `times`),
#'   `images`, `area`, `individuals`, `metric` and `value`.
#'
#' @examples
#' counts_file <- system.file("extdata", "synthetic_counts.csv", package = "ST4")
#' metadata_file <- system.file("extdata", "synthetic_metadata.csv",
#'                              package = "ST4")
#' strata <- define_strata(st4_data(counts_file, metadata_file), "Substratum")
#' sand <- get_stratum(strata, "sand")
#' curves <- su_curve(sand, "richness", times = 50, seed = 1, keep_runs = TRUE)
#' runs <- su_runs(curves)
#' runs[runs$run == 1, ][1:10, ]
#' @export
su_runs <- function(x) {
  if (!inherits(x, "su_curve")) {
    stop("`x` must come from su_curve().", call. = FALSE)
  }
  runs <- attr(x, "runs")
  if (is.null(runs)) {
    stop("The random orders were not kept. Run su_curve() again with ",
         "`keep_runs = TRUE`.", call. = FALSE)
  }
  runs
}

# Steps for a curve on `n` images. Without replacement it can't pass `n`:
# error for one stratum, capped for several.
curve_steps <- function(n, control, several) {
  max_images <- control$max_images
  if (is.null(max_images)) {
    max_images <- if (is.null(control$steps)) n else max(control$steps)
  }
  capped <- !control$replace && max_images > n
  if (capped && !several) {
    stop("Without replacement the curve cannot go past the ", n, " images ",
         "in the data. Lower `max_images` or `steps`.", call. = FALSE)
  }
  if (capped) max_images <- n
  steps <- if (is.null(control$steps)) seq_len(max_images) else control$steps
  steps <- steps[steps <= max_images]
  list(steps = steps, max_images = max_images, capped = capped)
}

# `times` random orders: running totals of the counts, metrics at each step.
# Returns orders x steps (x metrics) arrays.
draw_curves <- function(x, metrics, times, steps, max_images, replace) {
  comm <- st4_comm(x)
  n <- nrow(comm)
  image_area <- st4_area(x)
  values <- array(NA_real_, dim = c(times, length(steps), length(metrics)),
                  dimnames = list(NULL, NULL, names(metrics)))
  area <- individuals <- matrix(NA_real_, times, length(steps))
  n_empty <- 0

  for (r in seq_len(times)) {
    order <- sample(n, max_images, replace = replace)
    pooled <- comm[order, , drop = FALSE]
    for (j in seq_len(ncol(pooled))) pooled[, j] <- cumsum(pooled[, j])
    pooled <- pooled[steps, , drop = FALSE]
    pooled_area <- cumsum(image_area[order])[steps]

    area[r, ] <- pooled_area
    individuals[r, ] <- rowSums(pooled)
    n_empty <- n_empty + sum(individuals[r, ] == 0)
    for (name in names(metrics)) {
      m <- metrics[[name]]
      values[r, , name] <- if (is.function(m)) m(pooled) else
        builtin_metric(m, pooled, pooled_area)
    }
  }
  list(values = values, area = area, individuals = individuals,
       n_empty = n_empty)
}

#' @export
print.su_curve <- function(x, ...) {
  if (!is_whole_result(x, "settings", c("images", "area", "individuals",
                                        "metric", "median", "lower",
                                        "upper"))) {
    return(print_plain(x, ...))
  }
  s <- attr(x, "settings")
  cat("Sample unit size curves\n")
  cat("Data: ", attr(x, "data"), "\n", sep = "")
  cat("Data citation: ", attr(x, "data_citation"), "\n", sep = "")
  cat(s$times, " random orders of images, ",
      if (s$replace) "with" else "without", " replacement. ",
      "Median and middle ", 100 * s$band, "% shown.\n", sep = "")

  # 10 rows per curve, or 5 with several strata
  df_all <- as.data.frame(unclass(x))
  strata <- unique(df_all$stratum)
  several <- length(strata) > 1
  n_rows <- if (several) 5 else 10
  for (stratum in strata) {
    for (name in unique(df_all$metric)) {
      df <- df_all[df_all$stratum == stratum & df_all$metric == name, ]
      steps <- df$images
      shown <- steps[unique(round(seq(1, length(steps), length.out = n_rows)))]
      df <- df[df$images %in% shown,
               c("images", "area", "individuals", "median", "lower", "upper")]
      df[-1] <- lapply(df[-1], signif, 4)
      cat("\n", if (several) paste0(stratum, ": "), name, "\n", sep = "")
      print(df, row.names = FALSE)
    }
  }
  if (several) {
    cat("\nA few steps shown per curve. See them all with",
        "View(as.data.frame(x)).\n")
  }
  if (!is.null(attr(x, "runs"))) {
    cat("\nEvery random order is kept: see su_runs(x).\n")
  }
  invisible(x)
}
