#!/usr/bin/env Rscript
# Hex sticker and favicons for lasi, bharatverse and the National Sample Survey packages:
# consumptionsurveyindia, educationsurveyindia, householdtravelsurveyindia, timeusesurveyindia.
# The same file is in data-raw/ of each package. Edit one, then copy it to all six.
# The package name comes from DESCRIPTION. The logos of nfhs1 to nfhs5 use the same colours and
# layout, and have their own script in those packages. logo_old.R is the previous design.
#
# Cream is the object, marigold is the subject, blue marks are cut out of the cream:
#   lasi                    an older person with a stick, and a health cross, in a house
#   consumptionsurveyindia  a full bowl with the rupee sign
#   educationsurveyindia    a student behind an open book
#   householdtravelsurveyindia  a household in the window of a bus
#   timeusesurveyindia      a clock with one part of the day
#   bharatverse             one package that joins its neighbours
# Flat fills only: no gradients, shadows, bevels or outlines.
#
# Usage, from the package root: Rscript data-raw/logo.R
# Writes man/figures/logo.{svg,png}, pkgdown/assets/logo.png and pkgdown/favicon/.
library(ggplot2)
library(hexSticker)

pkg <- read.dcf("DESCRIPTION", fields = "Package")[[1]]
fig <- "man/figures"
fav <- "pkgdown/favicon"
for (d in c(fig, fav, "pkgdown/assets")) dir.create(d, recursive = TRUE, showWarnings = FALSE)

# Contrast of the field is almost equal on white (4.5:1) and on a dark page (4.2:1).
blue <- "#1476DC" # field, cross
deep <- "#0B4FA8" # border
cream <- "#FFF6E5" # object, name
marigold <- "#F5A623" # subject, the part of the name that identifies the package

sysfonts::font_add_google("Albert Sans", "albert", regular.wt = 600, bold.wt = 700)
showtext::showtext_auto()

# A polygon with circular corners of radius r, so corners do not depend on line width.
rounded <- function(x, y, r) {
  p <- sf::st_polygon(list(cbind(c(x, x[1]), c(y, y[1]))))
  p <- sf::st_buffer(sf::st_buffer(p, -r, nQuadSegs = 60), r, nQuadSegs = 60)
  stats::setNames(as.data.frame(sf::st_coordinates(p)[, 1:2]), c("x", "y"))
}

# A person: a round head over a domed body that stands on the floor (y = 0).
head_of <- function(cx, r, top) {
  t <- seq(0, 2 * pi, length.out = 240)
  data.frame(x = cx + r * cos(t), y = top - r + r * sin(t))
}
body_of <- function(cx, w, h) {
  t <- seq(0, pi, length.out = 180)
  data.frame(x = c(cx + w / 2, cx + w / 2 * cos(t), cx - w / 2), y = c(0, h - w / 2 + w / 2 * sin(t), 0))
}

# Moves a shape by dx and dy.
move <- function(d, dx, dy) data.frame(x = d$x + dx, y = d$y + dy)

# A line of constant width with round ends.
stroke <- function(x, y, w) {
  p <- sf::st_buffer(sf::st_linestring(cbind(x, y)), w / 2, nQuadSegs = 60)
  stats::setNames(as.data.frame(sf::st_coordinates(p)[, 1:2]), c("x", "y"))
}
arc <- function(cx, cy, r, from, to) {
  t <- seq(from, to, length.out = 90) * pi / 180
  list(x = cx + r * cos(t), y = cy + r * sin(t))
}
hexagon <- function(cx, cy, r) {
  t <- (seq(0, 300, 60) + 30) * pi / 180
  rounded(cx + r * cos(t), cy + r * sin(t), 0.12)
}

# Each mark is drawn in x from -3.5 to 3.5 and y from -0.1 to 6.6.
# `name` has the lines of the name; a line is c(text, colour).
design <- switch(pkg,
  lasi = {
    hook <- arc(1.12, 2.3, 0.4, 180, 0)
    list(
      cream = list(rounded(x = c(-3.3, 3.3, 3.3, 0, -3.3), y = c(0, 0, 3.7, 6.5, 3.7), r = 0.4)),
      marigold = list(head_of(-0.95, 0.78, 4.6), body_of(-0.95, 2.4, 2.74)),
      # The cross is not red, because the red cross is a protected emblem.
      blue = list(
        stroke(c(hook$x, 1.52), c(hook$y, 0.16), 0.3),
        rounded(
          x = 1.52 + c(-.21, .21, .21, .62, .62, .21, .21, -.21, -.21, -.62, -.62, -.21),
          y = 3.95 + c(.62, .62, .21, .21, -.21, -.21, -.62, -.62, -.21, -.21, .21, .21), r = 0.07
        )
      ),
      name = list(c("lasi", cream))
    )
  },
  consumptionsurveyindia = {
    rim <- arc(0, 3.4, 3.2, 180, 360)
    heap <- arc(0, 3.7, 2.55, 0, 180)
    bowl <- arc(0.02, 2.28, 0.5, 90, -90)
    list(
      cream = list(
        rounded(rim$x, rim$y * 0.97 + 0.1, 0.2),
        rounded(c(-1.25, 1.25, 1.05, -1.05), c(0, 0, 0.6, 0.6), 0.1)
      ),
      marigold = list(rounded(heap$x, 3.7 + (heap$y - 3.7) * 0.95, 0.2)),
      blue = list(
        stroke(c(-0.72, 0.72), c(2.78, 2.78), 0.25),
        stroke(c(-0.72, 0.72), c(2.22, 2.22), 0.25),
        stroke(c(-0.72, bowl$x - 0.1, -0.72, 0.42), c(2.78, bowl$y, 1.78, 0.82), 0.25)
      ),
      name = list(c("consumption", marigold), c("surveyindia", cream))
    )
  },
  educationsurveyindia = {
    page <- function(side) rounded(side * c(0.14, 3.3, 3.3, 0.14), c(0, 0.75, 3.55, 2.8), 0.16)
    body <- sf::st_polygon(list(as.matrix(body_of(0, 3.7, 4.55)[c(seq_len(182), 1), ])))
    above <- sf::st_polygon(list(cbind(c(0, 4, 4, -4, -4, 0), c(3.15, 4.1, 7, 7, 4.1, 3.15))))
    body <- as.data.frame(sf::st_coordinates(sf::st_intersection(body, above))[, 1:2])
    list(
      cream = list(page(-1), page(1)),
      marigold = list(head_of(0, 0.85, 6.55), stats::setNames(body, c("x", "y"))),
      blue = list(),
      name = list(c("education", marigold), c("surveyindia", cream))
    )
  },
  householdtravelsurveyindia = {
    # The window is a gap between the parts of the body. The persons stand on its lower edge.
    sill <- 2.75
    person <- function(cx, r, w, h) {
      list(move(head_of(0, r, h), cx, sill), move(body_of(0, w, h - 2 * r - 0.12), cx, sill))
    }
    wheel <- function(cx) head_of(cx, 0.82, 1.64)
    arch <- function(cx) {
      a <- arc(cx, 0.82, 1.0, -5, 185)
      stroke(a$x, a$y, 0.28)
    }
    list(
      cream = list(
        rounded(c(-3.05, 3.05, 3.05, -3.05), c(0.75, 0.75, 2.75, 2.75), 0.3),
        rounded(c(-3.05, 3.05, 3.05, -3.05), c(5.65, 5.65, 6.3, 6.3), 0.32),
        rounded(c(-3.05, -2.62, -2.62, -3.05), c(1.5, 1.5, 5.98, 5.98), 0.05),
        rounded(c(3.05, 2.62, 2.62, 3.05), c(1.5, 1.5, 5.98, 5.98), 0.05),
        wheel(-1.6), wheel(1.6)
      ),
      marigold = c(person(-1.55, 0.5, 1.45, 2.5), person(0, 0.4, 1.15, 1.85), person(1.55, 0.5, 1.45, 2.5)),
      blue = list(arch(-1.6), arch(1.6)),
      name = list(c("householdtravel", marigold), c("surveyindia", cream))
    )
  },
  timeusesurveyindia = {
    cy <- 3.25
    part <- arc(0, cy, 2.15, 90, -30)
    tick <- function(a) {
      a <- a * pi / 180
      stroke(c(2.6, 2.95) * cos(a), cy + c(2.6, 2.95) * sin(a), 0.3)
    }
    list(
      cream = list(head_of(0, 3.3, cy + 3.3)),
      marigold = list(data.frame(x = c(0, part$x), y = c(cy, part$y))),
      blue = c(
        lapply(c(0, 90, 180, 270), tick),
        list(stroke(c(0, 0, 2.05 * cos(pi / 6)), c(cy + 2.35, cy, cy - 2.05 * sin(pi / 6)), 0.42))
      ),
      name = list(c("timeuse", marigold), c("surveyindia", cream))
    )
  },
  bharatverse = {
    a <- seq(0, 300, 60) * pi / 180
    list(
      cream = lapply(a, function(a) hexagon(2.12 * cos(a), 3.25 + 2.12 * sin(a), 1.08)),
      marigold = list(hexagon(0, 3.25, 1.08)),
      blue = list(),
      name = list(c("bharatverse", cream))
    )
  },
  stop("No logo for package ", pkg)
)

fill_with <- function(shapes, fill) lapply(shapes, function(d) geom_polygon(data = d, aes(x, y), fill = fill))

mark <- ggplot() +
  fill_with(design$cream, cream) +
  fill_with(design$marigold, marigold) +
  fill_with(design$blue, blue) +
  theme_void() +
  theme_transparent()

hex_svg <- function(file, name, ...) {
  sticker(
    mark + coord_fixed(xlim = c(-3.5, 3.5), ylim = c(-0.1, 6.6), expand = FALSE),
    package = name, p_family = "albert", p_fontface = "bold", p_color = cream,
    h_fill = blue, h_color = deep, h_size = 2.2, filename = file, ...
  )
}

# Remove the background: crop the SVG to the hex, w x h units. hexSticker draws the hex
# slightly squat, thus the crop is stretched to a regular hexagon. `pad` centres it in a square.
crop_svg <- function(file, w, h, pad = 0) {
  svg <- paste(readLines(file, warn = FALSE), collapse = "\n")
  box <- as.numeric(strsplit(sub("(?s).*?viewBox='([^']+)'.*", "\\1", svg, perl = TRUE), " ")[[1]])
  px <- 4000
  alpha <- magick::image_data(magick::image_read(rsvg::rsvg_png(charToRaw(svg), width = px)), "rgba")[4, , ] > as.raw(127)
  x <- range(which(rowSums(alpha) > 0)) + c(-1, 0)
  y <- range(which(colSums(alpha) > 0)) + c(-1, 0)
  u <- box[3] / px
  inner <- sub(
    "<svg [^>]*>",
    sprintf(
      "<svg xmlns='http://www.w3.org/2000/svg' xmlns:xlink='http://www.w3.org/1999/xlink' class='svglite' x='%g' width='%g' height='%g' viewBox='%.4f %.4f %.4f %.4f' preserveAspectRatio='none'>",
      pad, w, h, x[1] * u, y[1] * u, diff(x) * u, diff(y) * u
    ),
    sub("^<\\?xml[^>]*>\\s*", "", svg)
  )
  total <- w + 2 * pad
  writeLines(sprintf(
    "<svg xmlns='http://www.w3.org/2000/svg' width='%g' height='%g' viewBox='0 0 %g %g'>\n%s\n</svg>",
    total, h, total, h, inner
  ), file)
}

# Logo. A long name has two lines. They are higher, because the hex becomes narrow below them.
# The name has the same size in the logos of all the packages. Keep 4 in each script.
logo <- file.path(fig, "logo.svg")
lines <- design$name
if (length(lines) == 1L) {
  hex_svg(logo, pkg, p_size = 4, p_y = 0.52, s_x = 1, s_y = 1.18, s_width = 1.05, s_height = 1.0)
} else {
  text <- paste(vapply(lines, `[`, "", 1), collapse = "\n")
  hex_svg(logo, text, p_size = 4, p_y = 0.60, lineheight = 0.85, s_x = 1, s_y = 1.29, s_width = 0.91, s_height = 0.863)
}
crop_svg(logo, 1040, 1200)
# Each character is one path, in the order of the name.
svg <- readLines(logo)
glyphs <- grep("^<path d=", svg)
fills <- rep(vapply(lines, `[`, "", 2), nchar(vapply(lines, `[`, "", 1)))
stopifnot(length(glyphs) == length(fills), all(grepl(cream, svg[glyphs], fixed = TRUE)))
svg[glyphs] <- mapply(function(line, fill) sub(cream, fill, line, fixed = TRUE), svg[glyphs], fills)
writeLines(svg, logo)
rsvg::rsvg_png(logo, file.path(fig, "logo.png"), width = 1040, height = 1200)
file.copy(file.path(fig, "logo.png"), "pkgdown/assets/logo.png", overwrite = TRUE)

# Browser tab: the hex and the mark. The name is not legible at this size.
icon <- file.path(fav, "favicon.svg")
hex_svg(icon, "", p_size = 1, s_x = 1, s_y = 1.04, s_width = 1.35, s_height = 1.3)
crop_svg(icon, 1040, 1200, pad = 80)
rsvg::rsvg_png(icon, file.path(fav, "favicon-96x96.png"), width = 96, height = 96)
ico <- lapply(c(16, 32, 48), function(px) magick::image_read(rsvg::rsvg_png(icon, width = px, height = px)))
magick::image_write(do.call(c, ico), file.path(fav, "favicon.ico"), format = "ico")

# Home screen: an opaque square, because the system cuts the corners.
# The mark stays in the central safe circle (80% of the width).
home <- mark +
  coord_fixed(xlim = c(-6, 6), ylim = c(-2.75, 9.25), expand = FALSE) +
  theme(plot.background = element_rect(fill = blue, colour = NA), plot.margin = margin(0, 0, 0, 0))
home_icons <- c("apple-touch-icon" = 180, "web-app-manifest-192x192" = 192, "web-app-manifest-512x512" = 512)
for (n in names(home_icons)) {
  ggsave(file.path(fav, paste0(n, ".png")), home, width = home_icons[[n]], height = home_icons[[n]],
         units = "px", dpi = 72, bg = blue, device = ragg::agg_png)
}
manifest <- file.path(fav, "site.webmanifest")
if (!file.exists(manifest)) {
  writeLines(sprintf('{
  "name": "%s",
  "short_name": "%s",
  "icons": [
    { "src": "/web-app-manifest-192x192.png", "sizes": "192x192", "type": "image/png", "purpose": "maskable" },
    { "src": "/web-app-manifest-512x512.png", "sizes": "512x512", "type": "image/png", "purpose": "maskable" }
  ],
  "theme_color": "#000000",
  "background_color": "#000000",
  "display": "standalone"
}', pkg, pkg), manifest)
}
writeLines(gsub('(_color": ")#[0-9A-Fa-f]{6}', paste0("\\1", blue), readLines(manifest)), manifest)
