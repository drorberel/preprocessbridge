# Builds the project hex sticker: man/figures/logo.svg and logo.png
# Run from the project root. Needs: systemfonts, rsvg
# Design: the bridge works both ways. Top: a recipes step (orange) plugged into
# an mlr3 graph (blue). Bottom: a PipeOp (blue) plugged into a tidymodels
# recipe (orange). The arrows are the swap. The icons are one-hot encoding, normalization and a random forest tree.

bg <- "#14263D"; blue <- "#4FB3E8"; orange <- "#F58A4B"

# Text as outlines, so the SVG looks the same without the font installed
text_paths <- function(parts, cols, cx, baseline, width, family = "Segoe UI") {
  font <- systemfonts::match_fonts(family, weight = "bold")
  chars <- strsplit(paste(parts, collapse = ""), "")[[1]]
  cols <- rep(cols, nchar(parts))
  g <- systemfonts::glyph_info(chars, path = font$path, index = font$index,
                               size = 100, res = 72)
  k <- width / sum(g$x_advance)
  x <- cx - width / 2 + k * c(0, head(cumsum(g$x_advance), -1))
  out <- systemfonts::glyph_outline(g$index, path = font$path,
                                    index = font$index, size = 100,
                                    tolerance = 0.05)
  vapply(seq_along(chars), function(i) {
    o <- out[out$glyph == i, ]
    d <- vapply(split(o, o$contour), function(p) {
      paste0("M", paste(sprintf("%.2f %.2f", x[i] + k * p$x, baseline - k * p$y),
                        collapse = "L"), "Z")
    }, "")
    sprintf('<path fill="%s" d="%s"/>', cols[i], paste(d, collapse = ""))
  }, "")
}

s <- 98; x0 <- 259.81 - 1.5 * s
row_y <- c(126, 274)  # top edge of each pipeline

piece <- function(i, y0, fill, tab = TRUE) {
  x <- x0 + (i - 1) * s; cy <- y0 + s / 2
  edge <- if (tab) sprintf("V%g A14 14 0 1 1 %g %g", cy - 9, x + s, cy + 9) else ""
  sprintf('<path fill="%s" stroke="%s" stroke-width="5" stroke-linejoin="round" d="M%g %g H%g %s V%g H%g Z"/>',
          fill, bg, x, y0, x + s, edge, y0 + s, x)
}
icon <- function(i, y0, dx, body) {
  sprintf('<g transform="translate(%g %g) scale(.74)" fill="none" stroke="%s" stroke-width="6.5" stroke-linecap="round" stroke-linejoin="round">%s</g>',
          x0 + (i - 0.5) * s + dx, y0 + s / 2, bg, body)
}
# Pieces go right to left, so each tab sits on top of its neighbour
pipeline <- function(y0, host, guest) {
  c(piece(3, y0, host, tab = FALSE), piece(2, y0, guest), piece(1, y0, host),
    icon(1, y0, 0, onehot), icon(2, y0, 10, bell), icon(3, y0, 10, tree))
}
# Vertical arrow in the gap between pipelines; dir = -1 up, 1 down
arrow <- function(x, dir, col) {
  mid <- (row_y[1] + s + row_y[2]) / 2
  sprintf('<path transform="translate(%g %g) scale(1 %g)" fill="none" stroke="%s" stroke-width="6" stroke-linecap="round" stroke-linejoin="round" d="M0 -15 V15 M-10 5 L0 15 L10 5"/>',
          x, mid, dir, col)
}

# One-hot matrix: one filled cell per row
cells <- expand.grid(r = 1:3, c = 1:3)
onehot <- paste(sprintf(
  '<rect x="%g" y="%g" width="18" height="18" rx="3" stroke="none" fill="%s" fill-opacity="%s"/>',
  -33 + (cells$c - 1) * 24, -33 + (cells$r - 1) * 24, bg,
  ifelse(cells$c == c(2, 1, 3)[cells$r], "1", ".22")), collapse = "")
bell <- '<path d="M-34 28 H34"/><path d="M-34 20 C-14 20 -14 -30 0 -30 C14 -30 14 20 34 20"/>'
tree <- paste0(
  '<path d="M0 -28 L-22 2 M0 -28 L22 2 M-22 2 L-34 30 M-22 2 L-11 30 M22 2 L11 30 M22 2 L34 30" stroke-width="5"/>',
  sprintf('<g fill="%s" stroke="none"><circle cy="-28" r="9"/><circle cx="-22" cy="2" r="8"/><circle cx="22" cy="2" r="8"/>', bg),
  '<circle cx="-34" cy="30" r="7"/><circle cx="-11" cy="30" r="7"/><circle cx="11" cy="30" r="7"/><circle cx="34" cy="30" r="7"/></g>')

hex <- function(r) {
  a <- pi / 180 * (seq(0, 300, 60) - 90)
  paste(sprintf("%.2f,%.2f", 259.81 + r * cos(a), 300 + r * sin(a)), collapse = " ")
}

svg <- c(
  '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 519.62 600" role="img" aria-label="preprocessbridge logo">',
  sprintf('<clipPath id="l"><rect width="260.5" height="600"/></clipPath><polygon points="%s" fill="%s" clip-path="url(#l)"/>', hex(300), orange),
  sprintf('<clipPath id="r"><rect x="259.81" width="259.81" height="600"/></clipPath><polygon points="%s" fill="%s" clip-path="url(#r)"/>', hex(300), blue),
  sprintf('<polygon points="%s" fill="%s"/>', hex(282), bg),
  pipeline(row_y[1], host = blue, guest = orange),
  pipeline(row_y[2], host = orange, guest = blue),
  arrow(259.81 - 18, -1, orange), arrow(259.81 + 18, 1, blue),
  text_paths(c("preprocess", "bridge"), c(orange, blue),
             cx = 259.81, baseline = 430, width = 432),
  "</svg>")

writeLines(svg, "man/figures/logo.svg")
rsvg::rsvg_png("man/figures/logo.svg", "man/figures/logo.png", width = 1040)
