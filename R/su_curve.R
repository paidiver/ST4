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
#' @param metrics Metrics to work out, as in [su_metrics()]. Defaults to
#'   richness.
#' @param control Settings from [su_curve_control()], or a list of them.
#' @param seed Seed for the random orders. The same seed gives the same
#'   curves. Setting it here does not change the random numbers used by the
#'   rest of your R session. If `NULL`, the session's random numbers are
#'   used, so [set.seed()] works as usual.
#' @param ... Settings to change, given straight to this function instead of
#'   through `control`. For example `times = 200`.
#'
#' @return A `su_curve` object: a data frame with one row per number of
#'   images and metric. The columns are `images`, `area` and `individuals`
#'   (medians over the random orders), `metric`, and the metric's `median`,
#'   `lower` and `upper` (edges of the band), `mean` and `sd`. The settings
#'   used are kept in `attr(x, "settings")`.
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
#' plot(curves)
#' @export
su_curve <- function(x, metrics = "richness", control = su_curve_control(),
                     seed = NULL, ...) {
  check_su_images(x)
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

  structure(out, settings = control,
            data = describe_data(x), stratum = describe_stratum(x),
            strata_columns = strata_column_names(x),
            n_images = vapply(parts, nrow, integer(1)),
            data_citation = st4_settings(x)$data_citation,
            data_settings = data_settings(x), seed = seed,
            class = c("su_curve", "data.frame"))
}

# Draws `times` random orders of images. For each order, takes running totals
# of the counts down the images, keeps the rows at `steps` and works out every
# metric on those rows in one go. Returns arrays of
# orders x steps (x metrics).
# The largest number of images and the steps for a curve on `n` images.
# Without replacement a curve can't go past `n`: an error for one stratum,
# and capped at `n` when there are several.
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

  # About 10 rows per metric (5 when there are several strata), spread
  # along each curve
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
  invisible(x)
}

#' Plot sample unit size curves
#'
#' Draws one panel per metric from [su_curve()]. The line is the median over
#' the random orders of images and the shaded band holds the middle of them
#' (95% by default). A key under the panels says what the line and band
#' show.
#'
#' The sample unit size can be shown as seabed area, number of individuals or
#' number of images. Give one to use along the bottom, or two to add
#' the second along the top. The top axis is matched to the bottom one using
#' the median curves, so it is a guide.
#'
#' @param x A `su_curve` object from [su_curve()].
#' @param metrics Metrics to plot. Defaults to all of them.
#' @param x_axis Size measures for the bottom axis and, optionally, the top
#'   axis: `"area"`, `"individuals"` or `"images"`.
#' @param main Plot title.
#' @param ... Other graphical arguments passed on to [graphics::lines()] for
#'   the median lines, such as `lwd`.
#'
#' @return `x`, invisibly.
#'
#' @examples
#' counts_file <- system.file("extdata", "synthetic_counts.csv", package = "ST4")
#' metadata_file <- system.file("extdata", "synthetic_metadata.csv",
#'                              package = "ST4")
#' strata <- define_strata(st4_data(counts_file, metadata_file), "Substratum")
#' sand <- get_stratum(strata, "sand")
#' curves <- su_curve(sand, c("richness", "density"), times = 200, seed = 1)
#'
#' plot(curves)
#'
#' # Number of images along the bottom and seabed area along the top
#' plot(curves, x_axis = c("images", "area"))
#' @export
plot.su_curve <- function(x, metrics = NULL,
                          x_axis = c("area", "individuals"),
                          main = "Sample unit size curves", ...) {
  check_one_stratum_result(x)
  s <- attr(x, "settings")
  sizes <- c("area", "individuals", "images")
  if (!is.character(x_axis) || !length(x_axis) %in% 1:2 ||
      !all(x_axis %in% sizes) || anyDuplicated(x_axis)) {
    stop("`x_axis` must be one or two of \"area\", \"individuals\" and ",
         "\"images\".", call. = FALSE)
  }
  # No seabed areas in the data: number of images instead
  if (all(is.na(x$area)) && "area" %in% x_axis) {
    x_axis <- unique(replace(x_axis, x_axis == "area", "images"))
  }
  if (is.null(metrics)) metrics <- unique(x$metric)
  missing <- setdiff(metrics, x$metric)
  if (length(missing) > 0) {
    stop("Metrics not in the curves: ", paste(missing, collapse = ", "),
         call. = FALSE)
  }

  panels <- lapply(metrics, function(name) {
    df <- as.data.frame(unclass(x[x$metric == name, ]))
    list(label = metric_label(name), size = df[sizes], median = df$median,
         lower = df$lower, upper = df$upper)
  })

  key <- list(legend = c("median", paste0("middle ", 100 * s$band,
                                           "% of ", s$times, " random orders")),
              col = c(curve_line_colour, NA), lwd = c(2, NA),
              fill = c(NA, curve_band_colour), border = NA)
  line_args <- list(...)
  draw_panel <- function(p, bottom, top) {
    draw_su_curve_panel(p, x_axis, line_args, bottom, top)
  }

  plot_figure(panels, draw_panel, main = main,
              key = key,
              top_axis = length(x_axis) == 2)
  invisible(x)
}

curve_line_colour <- "#08306B"
curve_band_colour <- grDevices::adjustcolor("#2C7FB8", alpha.f = 0.25)

draw_su_curve_panel <- function(p, x_axis, line_args, bottom, top) {
  xv <- p$size[[x_axis[1]]]
  band_y <- c(p$lower, p$upper)
  ylim <- range(band_y[is.finite(band_y)], p$median[is.finite(p$median)])

  graphics::plot.new()
  graphics::plot.window(xlim = range(0, xv), ylim = ylim)
  panel_background(h = pretty(ylim, 3))

  ok <- is.finite(p$lower) & is.finite(p$upper)
  graphics::polygon(c(xv[ok], rev(xv[ok])), c(p$lower[ok], rev(p$upper[ok])),
                    col = curve_band_colour, border = NA)
  do.call(graphics::lines, c(list(xv, p$median, col = curve_line_colour,
                                  lwd = 2),
                             line_args))
  graphics::axis(2, at = pretty(ylim, 3), las = 1)
  graphics::box(col = "grey60")
  graphics::title(ylab = p$label, line = 3)
  draw_size_axes(p$size, x_axis, bottom, top)
}

# The size axes below and above a curve panel. They are drawn into the
# strips around the panels, so need xpd = NA. The top axis is placed using
# the median curves.
draw_size_axes <- function(size, x_axis, bottom, top) {
  old <- graphics::par(xpd = NA)
  on.exit(graphics::par(old))
  if (bottom) {
    graphics::axis(1)
    graphics::mtext(size_label(x_axis[1]), side = 1, line = 2.2,
                    cex = graphics::par("cex"))
  }
  if (top) {
    top_size <- size[[x_axis[2]]]
    ticks <- pretty(range(top_size))
    at <- suppressWarnings(stats::approx(top_size, size[[x_axis[1]]],
                                         xout = ticks, ties = mean)$y)
    keep <- !is.na(at)
    graphics::axis(3, at = at[keep], labels = ticks[keep])
    graphics::mtext(size_label(x_axis[2]), side = 3, line = 2.2,
                    cex = graphics::par("cex"))
  }
}

size_label <- function(size) {
  switch(size,
    area = "Seabed area (m\u00b2)",
    individuals = "Individuals",
    images = "Images"
  )
}

metric_label <- function(name) {
  labels <- c(richness = "Richness", abundance = "Individuals",
              density = "Density (/m\u00b2)", shannon = "Shannon H'",
              simpson = "Simpson 1 - D", invsimpson = "Inverse Simpson 1/D",
              pielou = "Pielou J'", simpson_unb = "Unbiased Simpson",
              fisher = "Fisher's alpha")
  if (name %in% names(labels)) return(labels[[name]])
  scaled <- parse_scaled_metric(name)
  if (!is.na(scaled$index)) {
    return(paste0(if (scaled$index == "renyi") "Renyi" else "Tsallis",
                  " (q = ", scaled$scale, ")"))
  }
  name
}
