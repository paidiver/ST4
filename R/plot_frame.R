# Shared layout for the figures with one or more panels: plain base R panels
# in one or two columns, the title above them, an optional key below them and
# the package version along the bottom. Called by plot_figure(), which keeps
# the user's graphics settings.
#
# `draw_panel(panel, bottom, top)` draws one panel. `bottom` and `top` say
# whether it should draw the x axis below it and the second x axis above it.
# With `shared_x = TRUE` the panels share the x axis, so it is drawn only
# under the lowest panel of each column, in a strip below the panels. Set
# `top_axis = TRUE` to leave room above the panels for a second x axis.
# `key`, if given, is a list of arguments for graphics::legend(), drawn in
# one row under the panels. `note`, if given, is a short line of text in the
# footer, bottom left.
draw_figure <- function(panels, draw_panel, main, key = NULL,
                        shared_x = TRUE, top_axis = FALSE, mar_left = 4.5,
                        note = NULL) {
  k <- length(panels)
  n_col <- if (k <= 3) 1 else 2
  n_row <- ceiling(k / n_col)
  cells <- matrix(seq_len(n_row * n_col), n_row, n_col, byrow = TRUE)
  cells[cells > k] <- 0
  cells <- rbind(0, cells, 0)

  # Outer margins, in lines of text: the version line and the key at the
  # bottom, the title at the top. Fixed-height strips above and below the
  # panels hold the shared x axes; the panels share the rest of the height.
  graphics::par(oma = c(1.3 + if (is.null(key)) 0 else 1.8, 0, 2.5, 0))
  strip_lines <- c(if (top_axis) 3.6 else 0.5, if (shared_x) 3.6 else 0.5)
  strip_cm <- strip_lines * graphics::par("cin")[2] * 2.54
  graphics::layout(cells,
                   heights = c(graphics::lcm(strip_cm[1]), rep(1, n_row),
                               graphics::lcm(strip_cm[2])))
  # layout() shrinks text when there are 3 or more rows; keep it full size
  graphics::par(cex = 1,
                mar = c(if (shared_x) 0.5 else 3.6, mar_left, 0.5, 1))

  # Each draw_panel() call starts a new plot, which moves to the next figure
  # of the layout
  for (i in seq_len(k)) {
    pos <- which(cells == i, arr.ind = TRUE)
    below <- cells[pos[1] + 1, pos[2]]
    draw_panel(panels[[i]], bottom = !shared_x || below == 0,
               top = top_axis && pos[1] == 2)
  }
  graphics::mtext(main, side = 3, line = 0.8, outer = TRUE, font = 2,
                  cex = 1.2)
  if (!is.null(key)) draw_key(key)
  plot_footer(note)
  invisible()
}

# Draws a key in one row, centred under the panels, in the outer margin
# above the version line. Positions are worked out in device units (ndc),
# then drawn from the current panel with xpd = NA.
draw_key <- function(key) {
  line <- graphics::par("csi") / graphics::par("din")[2] # in ndc
  old <- graphics::par(xpd = NA)
  on.exit(graphics::par(old))
  do.call(graphics::legend, c(
    list(x = graphics::grconvertX(0.5, "ndc", "user"),
         y = graphics::grconvertY(1.3 * line, "ndc", "user"),
         xjust = 0.5, yjust = 0, horiz = TRUE, bty = "n", cex = 0.8),
    key
  ))
}

# Panel background: faint grid lines at `h` and/or `v`
panel_background <- function(h = NULL, v = NULL) {
  if (!is.null(h)) graphics::abline(h = h, col = "grey92")
  if (!is.null(v)) graphics::abline(v = v, col = "grey92")
}

# Draws a figure with draw_figure(), keeping the user's graphics settings
plot_figure <- function(panels, draw_panel, main, key = NULL,
                        shared_x = TRUE, top_axis = FALSE, mar_left = 4.5,
                        note = NULL) {
  old <- graphics::par(no.readonly = TRUE)
  on.exit(graphics::par(old))
  draw_figure(panels, draw_panel, main = main, key = key,
              shared_x = shared_x, top_axis = top_axis, mar_left = mar_left,
              note = note)
}
