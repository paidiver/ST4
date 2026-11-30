#' Plot a table of sample units required
#'
#' Draws a [sample_size_table()] as a heatmap with CV down the side and delta
#' along the top, laid out like Table 1 of Durden et al. (2016). Each cell
#' shows the number of SUs required per stratum. Cells are coloured by bins
#' of SUs needed, darker for more, so a table running from 3 to several
#' hundred SUs still shows clear steps. A key under the table gives the bins.
#'
#' @param x A `sample_size_table` object from [sample_size_table()].
#' @param breaks Upper end of each colour bin, in SUs needed, from low to
#'   high. Cells above the last break get one more bin. The default gives
#'   the bins 3, 4-5, 6-10, 11-20, 21-50, 51-100 and over 100. Use
#'   `breaks = 10` for the split of Durden et al. (2016): 10 or fewer
#'   against more than 10.
#' @param col Colours for the bins, one more than the number of `breaks`.
#'   Shades of blue by default.
#' @param max_shown Cells needing more than this are greyed out instead of
#'   coloured. Durden et al. (2016) grey out cells above 10. By default no
#'   cells are greyed out, unless `max_n` is set and cells need more.
#' @param main Plot title.
#' @param ... Other graphical arguments passed on to [graphics::image()].
#'
#' @return `x`, invisibly.
#'
#' @examples
#' plot(sample_size_table(), max_shown = 10)
#'
#' # Durden's split: 10 or fewer SUs against more than 10
#' plot(sample_size_table(), breaks = 10, col = c("lightblue", "grey60"))
#' @export
plot.sample_size_table <- function(x, breaks = c(3, 5, 10, 20, 50, 100),
                                   col = NULL, max_shown = NULL,
                                   main = "Sample units required per stratum",
                                   ...) {
  s <- attr(x, "settings")
  if (!is.numeric(breaks) || length(breaks) == 0 || anyNA(breaks) ||
      any(breaks < 1) || any(breaks != round(breaks)) ||
      is.unsorted(breaks, strictly = TRUE)) {
    stop("`breaks` must be whole numbers of 1 or more, from low to high.",
         call. = FALSE)
  }
  n_bins <- length(breaks) + 1
  if (is.null(col)) {
    col <- grDevices::hcl.colors(n_bins + 1, "Blues 3", rev = TRUE)[-1]
  }
  if (length(col) != n_bins) {
    stop("`col` must give ", n_bins, " colours, one more than the number of ",
         "`breaks`.", call. = FALSE)
  }
  m <- unclass(x)
  attr(m, "settings") <- NULL
  cv <- rownames(m)
  delta <- colnames(m)

  greyed <- is.na(m)
  if (!is.null(max_shown)) {
    check_count(max_shown, "max_shown", min = 1)
    greyed <- greyed | m > max_shown
  }
  shown <- m
  shown[greyed] <- NA

  # Bin of each cell: 1 for up to breaks[1], and so on, with n_bins for
  # cells above the last break. image() puts the first row at the bottom,
  # so flip the rows to read like the paper with the smallest CV at the top.
  bin <- matrix(findInterval(shown, breaks, left.open = TRUE) + 1,
                nrow = nrow(shown))
  z <- t(bin[rev(seq_along(cv)), , drop = FALSE])

  # Cell labels, with white text on dark colours
  labels <- t(m[rev(seq_along(cv)), , drop = FALSE])
  labels <- ifelse(is.na(labels), paste0(">", s$max_n), labels)
  dark <- colSums(grDevices::col2rgb(col) * c(0.299, 0.587, 0.114)) < 140
  text_col <- ifelse(!is.na(z) & dark[pmax(1, z)], "white", "black")

  # Key of the bins. Bins starting above max_shown are always greyed out, so
  # leave them out.
  lower <- c(1, utils::head(breaks, -1) + 1, breaks[length(breaks)] + 1)
  used <- if (is.null(max_shown)) seq_len(n_bins) else
    which(lower <= max_shown)
  key <- list(legend = bin_labels(breaks)[used], fill = col[used])
  if (any(greyed)) {
    key$legend <- c(key$legend, paste0(
      ">", if (is.null(max_shown)) s$max_n else max_shown
    ))
    key$fill <- c(key$fill, "grey85")
  }

  dots <- list(...) # extra arguments for image()

  old <- graphics::par(no.readonly = TRUE)
  on.exit(graphics::par(old))
  draw_sample_size_plot(
    z = z, cv = cv, delta = delta, greyed = greyed, colours = col,
    labels = labels, text_col = text_col, main = main, key = key,
    image_args = dots
  )

  invisible(x)
}

# Draws the whole heatmap figure
draw_sample_size_plot <- function(z, cv, delta, greyed, colours, labels,
                                  text_col, main, key, image_args) {
  # Outer margin at the bottom for the footer, and room under the heatmap for
  # the key
  graphics::par(oma = c(1.3, 0, 0, 0), mar = c(3.4, 4.5, 6.5, 1))

  graphics::plot.new()
  graphics::plot.window(xlim = c(0.5, length(delta) + 0.5),
                        ylim = c(0.5, length(cv) + 0.5), xaxs = "i", yaxs = "i")

  # Grey background first, so greyed (NA) cells show through the heatmap
  graphics::rect(0.5, 0.5, length(delta) + 0.5, length(cv) + 0.5,
                 col = "grey85", border = NA)
  if (!all(greyed)) {
    do.call(graphics::image,
            c(list(seq_along(delta), seq_along(cv), z, col = colours,
                   zlim = c(0.5, length(colours) + 0.5), add = TRUE),
              image_args))
  }
  graphics::title(ylab = "CV (%)")

  graphics::axis(3, at = seq_along(delta), labels = paste0(delta, "%"),
                 tick = FALSE)
  graphics::axis(2, at = seq_along(cv), labels = paste0(rev(cv), "%"),
                 tick = FALSE, las = 1)
  # mtext() sizes are absolute, so scale them with the window like other text
  graphics::mtext("Delta (%)", side = 3, line = 2.2,
                  cex = graphics::par("cex"))
  graphics::title(main, line = 4.75)

  graphics::text(rep(seq_along(delta), length(cv)),
                 rep(seq_along(cv), each = length(delta)),
                 labels, col = text_col, cex = 0.8)

  # Key of the bins, in one row under the heatmap
  old <- graphics::par(xpd = NA)
  on.exit(graphics::par(old))
  line_y <- graphics::par("csi") * diff(graphics::par("usr")[3:4]) /
    graphics::par("pin")[2] # height of a line of text, in plot units
  do.call(graphics::legend, c(
    list(x = mean(graphics::par("usr")[1:2]),
         y = graphics::par("usr")[3] - 0.3 * line_y, xjust = 0.5, yjust = 1,
         horiz = TRUE, bty = "n", cex = 0.8, border = "grey60",
         title = "SUs needed per stratum"),
    key
  ))

  # The footer gives the equation that made the table
  plot_footer(paste("Made with Durden et al. (2016) Eqn 1, from Sokal &",
                    "Rohlf (1995), for assumed CVs. No survey data used."))
  invisible()
}

# Small grey line along the bottom of the whole figure: optional `text` on the
# left (the method, for the heatmap) and the package version on the right.
# Needs an outer margin at the bottom (par(oma)). Drawn on the last line of
# that margin, below anything else in it, such as a key.
plot_footer <- function(text = NULL) {
  pkg <- utils::packageName()
  size <- 0.65 * graphics::par("cex") # mtext() sizes are absolute
  line <- graphics::par("oma")[1] - 1.1
  if (!is.null(text)) {
    graphics::mtext(text, side = 1, line = line, outer = TRUE, adj = 0.005,
                    cex = size, col = "grey45")
  }
  graphics::mtext(paste(pkg, utils::packageVersion(pkg)), side = 1,
                  line = line, outer = TRUE, adj = 0.995, cex = size,
                  col = "grey45")
}


# Labels for the colour bins: "3", "4-5", ..., ">100". The first bin starts
# at 1, so it is "up to" its break unless that is 1.
bin_labels <- function(breaks) {
  lower <- c(1, utils::head(breaks, -1) + 1)
  middle <- ifelse(lower == breaks, breaks,
                   paste0(lower, "-", breaks))
  middle[1] <- if (breaks[1] <= 3) breaks[1] else paste0("up to ", breaks[1])
  c(middle, paste0(">", breaks[length(breaks)]))
}
