# Builds the bridge version of the hex sticker: logo_bridge.svg and logo_bridge.png
# Run from the project root. Needs: systemfonts, rsvg
# Design: a suspension bridge from tidymodels (orange) to mlr3 (blue). Its deck
# is one pipeline of interlocking steps from both frameworks: one-hot encoding,
# zero-variance removal, normalization and a random forest tree.

bg <- "#14263D"; blue <- "#4FB3E8"; orange <- "#F58A4B"; pale <- "#DCE8F2"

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

s <- 98; x0 <- 259.81 - 2 * s
deck <- 236                      # top edge of the deck
towers <- x0 + c(1, 3) * s
top <- 122                       # tower tops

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

# Zero variance: a constant feature, struck out
zerovar <- paste0(
  sprintf('<g fill="%s" stroke="none">', bg),
  paste(sprintf('<circle cx="%g" cy="0" r="6.5"/>', c(-30, -10, 10, 30)), collapse = ""),
  '</g><path d="M-22 28 L22 -28"/>')

# Main cable height at x: sags between the towers, drops to the deck outside
cable_y <- function(x) {
  half <- diff(towers) / 2
  ifelse(x > towers[1] & x < towers[2],
         205 - (205 - top) * ((x - 259.81) / half)^2,
         deck - (deck - top) * (1 - pmin(1, abs(abs(x - 259.81) - half) / s))^1.5)
}
cable <- function() {
  x <- seq(x0 + 7, x0 + 4 * s - 7, length.out = 201)
  hx <- x0 + s * seq(0.25, 3.75, 0.25)
  hx <- hx[!hx %in% towers]
  c(sprintf('<path d="M%g %.2f V%g" stroke="%s" stroke-width="3"/>', hx, cable_y(hx), deck, pale),
    sprintf('<path fill="none" stroke="%s" stroke-width="6" stroke-linejoin="round" d="M%s"/>',
            pale, paste(sprintf("%.2f %.2f", x, cable_y(x)), collapse = "L")))
}
tower <- function(x, col) {
  sprintf('<rect x="%g" y="%g" width="18" height="%g" rx="4" fill="%s"/>', x - 9, top - 10, 252, col)
}
wave <- function(y, n, col) {
  w <- 44
  sprintf('<path fill="none" stroke="%s" stroke-width="7" stroke-linecap="round" d="M%g %g %s"/>',
          col, 259.81 - n * w / 2, y,
          paste(rep(sprintf("q%g -12 %g 0 t%g 0", w / 4, w / 2, w / 2), n), collapse = " "))
}

hex <- function(r) {
  a <- pi / 180 * (seq(0, 300, 60) - 90)
  paste(sprintf("%.2f,%.2f", 259.81 + r * cos(a), 300 + r * sin(a)), collapse = " ")
}

cols <- c(orange, blue, orange, blue)
svg <- c(
  '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 519.62 600" role="img" aria-label="preprocessbridge logo">',
  sprintf('<clipPath id="l"><rect width="260.5" height="600"/></clipPath><polygon points="%s" fill="%s" clip-path="url(#l)"/>', hex(300), orange),
  sprintf('<clipPath id="r"><rect x="259.81" width="259.81" height="600"/></clipPath><polygon points="%s" fill="%s" clip-path="url(#r)"/>', hex(300), blue),
  sprintf('<polygon points="%s" fill="%s"/>', hex(282), bg),
  cable(), tower(towers[1], orange), tower(towers[2], blue),
  # Right to left, so each tab sits on top of its neighbour
  piece(4, deck, cols[4], tab = FALSE), piece(3, deck, cols[3]),
  piece(2, deck, cols[2]), piece(1, deck, cols[1]),
  icon(1, deck, 0, onehot), icon(2, deck, 10, zerovar),
  icon(3, deck, 10, bell), icon(4, deck, 10, tree),
  text_paths(c("preprocess", "bridge"), c(orange, blue),
             cx = 259.81, baseline = 424, width = 446),
  wave(480, 6, blue), wave(506, 4, orange), wave(532, 2, blue),
  "</svg>")

writeLines(svg, "man/figures/logo_bridge.svg")
rsvg::rsvg_png("man/figures/logo_bridge.svg", "man/figures/logo_bridge.png", width = 1040)
