# Builds the version with both framework logos: logo_hexes.svg and logo_hexes.png
# Run from the project root. Needs: systemfonts, rsvg
# Design: an arch bridge joins the tidymodels and mlr3 hex logos. At its
# centre, two puzzle pieces curl into each other like yin and yang, each with a
# tab locked into the other framework's piece.
# The logos in man/figures/logos are the official ones, unmodified:
#   tidymodels.svg  https://github.com/rstudio/hex-stickers
#   mlr3.svg        shipped with the mlr3 package (help/figures/logo.svg)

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

# Hexagon with a corner at the top
hex <- function(r, cx = 259.81, cy = 300) {
  a <- pi / 180 * (seq(0, 300, 60) - 90)
  paste(sprintf("%.2f,%.2f", cx + r * cos(a), cy + r * sin(a)), collapse = " ")
}

# Nest a logo SVG at its own aspect ratio, with a coloured outline behind it
logo_w <- 172; logo_cy <- 226; logo_dx <- 143
embed <- function(file, cx, col) {
  x <- paste(readLines(file, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  vb <- sub('(?s).*?viewBox="([^"]+)".*', "\\1", x, perl = TRUE)
  dims <- as.numeric(strsplit(vb, " ")[[1]])
  h <- logo_w * dims[4] / dims[3]
  body <- sub("(?s)^.*?<svg[^>]*>", "", x, perl = TRUE)  # keeps the closing tag
  body <- gsub(' id="[^"]*"', "", body)
  c(sprintf('<polygon points="%s" fill="%s"/>', hex(logo_w / sqrt(3) + 5, cx, logo_cy), col),
    sprintf('<svg x="%g" y="%g" width="%g" height="%g" viewBox="%s">%s',
            cx - logo_w / 2, logo_cy - h / 2, logo_w, h, vb, body))
}

# Arch; its ends are hidden behind the logos, its hangers behind the yin-yang
deck <- 200; half <- 100; top <- 88
arch_y <- function(x) deck - (deck - top) * (1 - ((x - 259.81) / half)^2)
arch <- function() {
  x <- seq(259.81 - half, 259.81 + half, length.out = 101)
  hx <- 259.81 + seq(-54, 54, 18)
  c(sprintf('<path d="M%g %.2f V%g" stroke="%s" stroke-width="3"/>', hx, arch_y(hx), deck, pale),
    sprintf('<path fill="none" stroke="%s" stroke-width="7" d="M%s"/>', pale,
            paste(sprintf("%.2f %.2f", x, arch_y(x)), collapse = "L")))
}
# Yin-yang of two puzzle pieces: R = radius, r = tab radius, neck = half the
# tab opening, at = where the tab sits on the curve (degrees below horizontal)
yinyang <- function(cy = 238, R = 67, r = 11, neck = 7, at = 40) {
  h <- R / 2
  a <- (at + c(-1, 1) * asin(neck / h) * 180 / pi) * pi / 180
  px <- h * cos(a); py <- -h + h * sin(a)
  # The seam is point symmetric: orange's tab, the centre, then blue's tab
  seam <- paste(
    sprintf("M0 %g A%g %g 0 0 1 %.2f %.2f", -R, h, h, px[1], py[1]),
    sprintf("A%g %g 0 1 1 %.2f %.2f A%g %g 0 0 1 0 0", r, r, px[2], py[2], h, h),
    sprintf("A%g %g 0 0 0 %.2f %.2f", h, h, -px[2], -py[2]),
    sprintf("A%g %g 0 1 0 %.2f %.2f A%g %g 0 0 0 0 %g", r, r, -px[1], -py[1], h, h, R))
  c(sprintf('<g transform="translate(259.81 %g)">', cy),
    sprintf('<circle r="%g" fill="%s"/>', R, blue),
    sprintf('<path fill="%s" d="%s A%g %g 0 0 1 0 %g Z"/>', orange, seam, R, R, -R),
    sprintf('<path fill="none" stroke="%s" stroke-width="5" stroke-linejoin="round" d="%s"/>', bg, seam),
    # Rim on top, to finish the seam ends cleanly
    sprintf('<circle r="%g" fill="none" stroke="%s" stroke-width="9"/>', R + 1.5, bg),
    sprintf('<circle cy="%g" r="8" fill="%s"/><circle cy="%g" r="8" fill="%s"/></g>', -h - 3, blue, h + 3, orange))
}
wave <- function(y, n, col) {
  w <- 44
  sprintf('<path fill="none" stroke="%s" stroke-width="7" stroke-linecap="round" d="M%g %g %s"/>',
          col, 259.81 - n * w / 2, y,
          paste(rep(sprintf("q%g -12 %g 0 t%g 0", w / 4, w / 2, w / 2), n), collapse = " "))
}

svg <- c(
  '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 519.62 600" role="img" aria-label="preprocessbridge logo">',
  sprintf('<clipPath id="l"><rect width="260.5" height="600"/></clipPath><polygon points="%s" fill="%s" clip-path="url(#l)"/>', hex(300), orange),
  sprintf('<clipPath id="r"><rect x="259.81" width="259.81" height="600"/></clipPath><polygon points="%s" fill="%s" clip-path="url(#r)"/>', hex(300), blue),
  sprintf('<polygon points="%s" fill="%s"/>', hex(282), bg),
  arch(),
  embed("man/figures/logos/tidymodels.svg", 259.81 - logo_dx, orange),
  embed("man/figures/logos/mlr3.svg", 259.81 + logo_dx, blue),
  yinyang(),
  text_paths(c("preprocess", "bridge"), c(orange, blue),
             cx = 259.81, baseline = 408, width = 446),
  wave(466, 6, blue), wave(494, 4, orange), wave(522, 2, blue),
  "</svg>")

writeLines(svg, "man/figures/logo_hexes.svg", useBytes = TRUE)
rsvg::rsvg_png("man/figures/logo_hexes.svg", "man/figures/logo_hexes.png", width = 1040)
