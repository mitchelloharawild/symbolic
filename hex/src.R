# Draws the symbolic hex sticker. Run from the package root.
#
# exp(i * pi) + 1 = 0, in blocks. Each letter hides what it does:
#   e   is a logarithmic spiral, with the curve y = exp(x) rising behind it
#   i   has a quarter turn behind it
#   pi  has a half turn behind it, with the same radius
# The waves along the bottom are cos and sin, the two parts of exp(i * t).

out_file <- "hex/symbolic.svg"

# ---- Canvas and palette ------------------------------------------------------

W <- 520; H <- 600
CX <- 260; CY <- 300; R <- 300

pal <- list(
  ink = "#10233a", cream = "#fff4dc",
  coral = "#ff6b4a", coral2 = "#ea5238",
  amber = "#ffb03a", amber2 = "#e5982c",
  teal = "#2bb3a3", teal2 = "#249a8d",
  violet = "#8d6bff", pink = "#ff8fb2", blue = "#1f8fd1"
)

# The block edges
mid <- 260        # e | everything else
exponent <- 166   # i, pi | +, 1
row <- 104        # height of the + 1 and = 0 rows
band <- exponent + 2 * row

# ---- SVG helpers -------------------------------------------------------------

fmt <- function(v) sub("\\.0$", "", sprintf("%.1f", v))
pts <- function(x, y) paste0(fmt(x), ",", fmt(y), collapse = " ")
polygon <- function(x, y, col) {
  sprintf('<polygon points="%s" fill="%s"/>', pts(x, y), col)
}
rect <- function(x, y, w, h, col) {
  sprintf('<rect x="%s" y="%s" width="%s" height="%s" fill="%s"/>',
          fmt(x), fmt(y), fmt(w), fmt(h), col)
}
circle <- function(x, y, r, col) {
  sprintf('<circle cx="%s" cy="%s" r="%s" fill="%s"/>', fmt(x), fmt(y), fmt(r), col)
}
# Blocks run 1px under the next ones drawn, so no seams show between them
block <- function(x, y, w, h, col) rect(x, y, w + 1, h + 1, col)

# ---- e: exponential growth ---------------------------------------------------

# y = exp(x), over the width of the block
growth <- function(x_max = 3.02, unit = 15) {
  x <- seq(0, 1, length.out = 80)
  polygon(c(x * mid, mid + 1, mid + 1, 0),
          c(band - unit * exp(x * x_max), band - unit * exp(x_max), band + 1, band + 1),
          pal$coral2)
}

# The spiral r = r0 * exp(b * angle), drawn anticlockwise from the crossbar.
# The stroke is a fixed share of the radius, so it grows with it.
spiral_e <- function(x, y, r0 = 70.5, b = .085, stroke = .45, to = 318) {
  a <- seq(0, to, length.out = 140) * pi / 180
  r <- r0 * exp(b * a)
  inner <- r * (1 - stroke)
  bar <- .17 * r0
  left <- -r0 * (1 - .6 * stroke) * exp(b * pi)
  c(
    polygon(x + c(r * cos(a), rev(inner * cos(a))),
            y - c(r * sin(a), rev(inner * sin(a))), pal$cream),
    polygon(x + c(left, r0 * .99, r0, r0, left),
            y + c(-bar, -bar, 0, bar, bar), pal$cream)
  )
}

# ---- i and pi: turns ---------------------------------------------------------

# A sector from angle 0, standing on the bottom of the exponent blocks
turn <- function(x, angle, col, r = 61) {
  a <- seq(0, angle, length.out = 60)
  polygon(x + c(0, r * cos(a)), exponent - c(0, r * sin(a)), col)
}
glyph_i <- function(x, top = 48, w = 30) {
  stem <- top + 1.45 * w
  c(circle(x, top + .56 * w, .56 * w, pal$ink),
    rect(x - w / 2, stem, w, exponent + 1 - stem, pal$ink))
}
glyph_pi <- function(x, top = 118, w = 96, stroke = 21) {
  leg <- function(x) rect(x, top + stroke - 1, stroke, exponent - top - stroke + 2, pal$cream)
  c(rect(x, top, w, stroke, pal$cream), leg(x + .14 * w), leg(x + .86 * w - stroke))
}

# ---- + 1 = 0 -----------------------------------------------------------------

glyph_plus <- function(x, y, arm = 39, stroke = 21) {
  c(rect(x - stroke / 2, y - arm, stroke, 2 * arm, pal$cream),
    rect(x - arm, y - stroke / 2, 2 * arm, stroke, pal$cream))
}
glyph_one <- function(x, top, bottom, stroke = 34) {
  c(rect(x, top, stroke, bottom - top + 1, pal$cream),
    polygon(x + c(1, 1, -.9 * stroke, -.9 * stroke),
            top + c(0, 1.05, 1.05, .6) * stroke, pal$cream))
}
glyph_equals <- function(x, y, w = 78, stroke = 21, gap = 20) {
  c(rect(x - w / 2, y - gap / 2 - stroke, w, stroke, pal$ink),
    rect(x - w / 2, y + gap / 2, w, stroke, pal$ink))
}
glyph_zero <- function(x, y, r = 42, stroke = 22) {
  c(circle(x, y, r, pal$cream), circle(x, y, r - stroke, pal$blue))
}

# ---- Waves: cos(t) and sin(t) ------------------------------------------------

# One full turn across the visible width of the bottom point
waves <- function(y = 526, height = 17, from = 104, to = 416) {
  x <- seq(0, W, length.out = 200)
  t <- (x - from) / (to - from) * 2 * pi
  below <- function(wave, col) polygon(c(x, W, 0), c(y - height * wave, H, H), col)
  c(below(cos(t), pal$amber),
    below(sin(t), pal$pink),
    below(pmin(cos(t), sin(t)), pal$coral))
}

# ---- Wordmark ----------------------------------------------------------------

# "symbolic" in Lexend SemiBold at 100px, as outlines so no font is needed
word_width <- 446.3
word <- paste0(
  "M24.9 1Q17.5 1 11.8 -1.4Q6 -3.9 2.5 -8.2L11.4 -15.8Q14.4 -12.5 18.2 -11.1",
  "Q22 -9.6 25.8 -9.6Q27.3 -9.6 28.6 -9.9Q29.8 -10.3 30.7 -11Q31.6 -11.6 32 -12.6",
  "Q32.5 -13.5 32.5 -14.6Q32.5 -16.8 30.7 -18Q29.7 -18.6 27.6 -19.4Q25.5 -20.1 22.2 -21",
  "Q17.1 -22.3 13.6 -24Q10 -25.8 7.9 -28Q6.1 -30.1 5.1 -32.5Q4.2 -35 4.2 -38",
  "Q4.2 -41.6 5.8 -44.5Q7.4 -47.5 10.3 -49.6Q13.1 -51.7 16.8 -52.9Q20.5 -54 24.6 -54",
  "Q28.7 -54 32.6 -53Q36.5 -52 39.9 -50.2Q43.2 -48.3 45.7 -45.8L38.1 -37.4",
  "Q36.3 -39.1 34 -40.5Q31.8 -41.9 29.4 -42.7Q27 -43.5 25.1 -43.5Q23.4 -43.5 22 -43.2",
  "Q20.7 -42.9 19.8 -42.3Q18.9 -41.6 18.4 -40.7Q18 -39.8 18 -38.7Q18 -37.6 18.6 -36.6",
  "Q19.1 -35.6 20.1 -34.9Q21.2 -34.3 23.3 -33.5Q25.5 -32.7 29.2 -31.7Q34 -30.4 37.4 -28.8",
  "Q40.7 -27.2 42.7 -25.1Q44.4 -23.3 45.2 -21Q46 -18.7 46 -15.9Q46 -11 43.3 -7.2",
  "Q40.5 -3.4 35.7 -1.2Q30.9 1 24.9 1ZM63.5 23 75.1 -4.2 75.3 4 49.5 -52.9H65.6L78.5 -22.4",
  "Q79.3 -20.7 80.1 -18.5Q80.8 -16.2 81.3 -14.2L78.9 -13.1Q79.6 -14.8 80.3 -17",
  "Q81.1 -19.2 81.9 -21.7L93 -52.9H109.2L87 0L77.9 23ZM116.7 0V-52.9H130.4L130.7 -42.8",
  "L128.6 -42.4Q129.7 -45 131.5 -47.1Q133.4 -49.2 135.8 -50.7Q138.2 -52.2 140.9 -53",
  "Q143.6 -53.9 146.3 -53.9Q150.4 -53.9 153.7 -52.6Q157 -51.3 159.3 -48.5",
  "Q161.6 -45.8 162.9 -41.3L160.7 -41.5L161.4 -43.1Q162.7 -45.5 164.7 -47.5",
  "Q166.7 -49.5 169.2 -50.9Q171.7 -52.3 174.4 -53.1Q177.1 -53.9 179.7 -53.9",
  "Q185.9 -53.9 190 -51.4Q194.1 -49 196.2 -44.1Q198.2 -39.2 198.2 -32.1V0H184V-31.1",
  "Q184 -34.7 183 -37Q182 -39.3 180.1 -40.5Q178.2 -41.6 175.2 -41.6Q172.9 -41.6 171 -40.9",
  "Q169 -40.1 167.5 -38.7Q166.1 -37.4 165.3 -35.6Q164.5 -33.7 164.5 -31.6V0H150.2V-31.2",
  "Q150.2 -34.5 149.2 -36.9Q148.2 -39.2 146.3 -40.4Q144.4 -41.6 141.6 -41.6",
  "Q139.3 -41.6 137.4 -40.9Q135.4 -40.1 134 -38.8Q132.6 -37.4 131.8 -35.6",
  "Q131 -33.8 131 -31.7V0ZM242.2 1Q238.7 1 235.4 0Q232.1 -1 229.4 -2.8",
  "Q226.7 -4.5 224.9 -6.7Q223.1 -9 222.6 -11.4L225.8 -12.6L225.1 -0.2H211.7V-74H226V-40.5",
  "L223.2 -41.6Q223.8 -44 225.5 -46.2Q227.2 -48.5 229.8 -50.2Q232.4 -52 235.5 -53",
  "Q238.6 -54 241.9 -54Q248.8 -54 254.2 -50.5Q259.7 -46.9 262.8 -40.7",
  "Q265.9 -34.5 265.9 -26.5Q265.9 -18.5 262.8 -12.3Q259.8 -6.1 254.4 -2.5Q249 1 242.2 1Z",
  "M238.8 -11.1Q242.8 -11.1 245.7 -13.1Q248.7 -15 250.4 -18.5Q252.1 -21.9 252.1 -26.5",
  "Q252.1 -31 250.4 -34.5Q248.8 -38 245.8 -39.9Q242.8 -41.8 238.8 -41.8",
  "Q234.8 -41.8 231.8 -39.9Q228.8 -38 227.1 -34.5Q225.5 -31 225.5 -26.5",
  "Q225.5 -21.9 227.1 -18.5Q228.8 -15 231.8 -13.1Q234.8 -11.1 238.8 -11.1ZM301.2 1",
  "Q293.1 1 286.8 -2.6Q280.4 -6.1 276.8 -12.3Q273.1 -18.5 273.1 -26.5",
  "Q273.1 -34.5 276.8 -40.7Q280.4 -46.9 286.8 -50.4Q293.1 -54 301.2 -54",
  "Q309.2 -54 315.5 -50.4Q321.9 -46.9 325.5 -40.7Q329.1 -34.5 329.1 -26.5",
  "Q329.1 -18.5 325.5 -12.3Q321.9 -6.1 315.5 -2.6Q309.2 1 301.2 1ZM301.2 -11.4",
  "Q305.1 -11.4 308.2 -13.3Q311.3 -15.3 313.1 -18.7Q314.8 -22.2 314.7 -26.5",
  "Q314.8 -30.9 313.1 -34.3Q311.3 -37.8 308.2 -39.7Q305.1 -41.7 301.2 -41.7",
  "Q297.2 -41.7 294.1 -39.7Q291 -37.7 289.2 -34.3Q287.4 -30.9 287.5 -26.5",
  "Q287.4 -22.2 289.2 -18.7Q291 -15.3 294.1 -13.3Q297.2 -11.4 301.2 -11.4ZM340 0V-74H354.2",
  "V0ZM369.8 0V-52.9H384V0ZM376.8 -63.7Q372.7 -63.7 370.4 -65.8Q368.1 -67.8 368.1 -71.5",
  "Q368.1 -74.9 370.4 -77Q372.8 -79.2 376.8 -79.2Q380.9 -79.2 383.2 -77.2",
  "Q385.5 -75.1 385.5 -71.5Q385.5 -68.1 383.2 -65.9Q380.8 -63.7 376.8 -63.7ZM422.2 1",
  "Q414.6 1 408.6 -2.6Q402.6 -6.2 399.2 -12.4Q395.7 -18.6 395.7 -26.5",
  "Q395.7 -34.4 399.2 -40.6Q402.6 -46.8 408.6 -50.4Q414.6 -54 422.2 -54",
  "Q429.3 -54 435.2 -51.4Q441.1 -48.8 444.4 -44.2L436.6 -34.8Q435.2 -36.7 433.1 -38.3",
  "Q431 -39.8 428.5 -40.7Q426.1 -41.6 423.5 -41.6Q419.4 -41.6 416.3 -39.6",
  "Q413.1 -37.7 411.3 -34.3Q409.5 -30.9 409.5 -26.5Q409.5 -22.3 411.3 -18.9",
  "Q413.2 -15.5 416.4 -13.5Q419.6 -11.5 423.6 -11.5Q426.2 -11.5 428.5 -12.2",
  "Q430.8 -12.9 432.9 -14.4Q434.9 -15.9 436.6 -18L444.3 -8.6Q441 -4.3 434.9 -1.6",
  "Q428.9 1 422.2 1Z"
)
wordmark <- function(size = 80, baseline = 458) {
  sprintf('<path transform="translate(%s %s) scale(%s)" fill="%s" d="%s"/>',
          fmt(CX - word_width * size / 200), fmt(baseline), size / 100, pal$cream, word)
}

# ---- Sticker -----------------------------------------------------------------

row1 <- exponent + row / 2
row2 <- row1 + row
body <- c(
  block(0, 0, mid, band, pal$coral), growth(), spiral_e(140, 246),
  block(260, 0, 92, exponent, pal$amber), turn(291, pi / 2, pal$amber2), glyph_i(306),
  block(352, 0, 168, exponent, pal$teal), turn(413, pi, pal$teal2), glyph_pi(365),
  block(260, exponent, 130, row, pal$ink), glyph_plus(325, row1),
  block(390, exponent, 130, row, pal$violet), glyph_one(446, exponent + 13, exponent + row),
  block(260, exponent + row, 130, row, pal$pink), glyph_equals(325, row2),
  block(390, exponent + row, 130, row, pal$blue), glyph_zero(455, row2),
  block(0, band, W, H - band, pal$ink), wordmark(), waves()
)

a <- seq(0, 300, by = 60) * pi / 180
svg <- paste0(
  sprintf('<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 %s %s" role="img" aria-label="symbolic hex sticker">', W, H),
  sprintf('<defs><clipPath id="hex"><polygon points="%s"/></clipPath></defs>', pts(CX + R * sin(a), CY - R * cos(a))),
  sprintf('<g clip-path="url(#hex)">%s</g></svg>', paste(body, collapse = ""))
)
writeLines(svg, out_file)
