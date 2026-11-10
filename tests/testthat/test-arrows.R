glyph_polygon <- function(g) Filter(function(x) inherits(x, "polygon"), g$children)[[1]]

test_that("both glyphs draw, and they are not the same shape", {
  dart <- north_arrow_circle("dart")
  delta <- north_arrow_circle("delta")
  expect_true(grid::is.grob(dart))
  expect_true(grid::is.grob(delta))
  expect_false(identical(length(glyph_polygon(dart)$x),
                         length(glyph_polygon(delta)$x)))
})

test_that("the glyph stays inside the ring", {
  for (glyph in c("dart", "delta")) {
    g <- north_arrow_circle(glyph)
    p <- glyph_polygon(g)
    x <- as.numeric(p$x); y <- as.numeric(p$y)
    r <- sqrt((x - frazil:::ARROW_CX)^2 + (y - frazil:::ARROW_CY)^2)
    expect_lt(max(r), frazil:::ARROW_R)
  }
})

test_that("the delta keeps the proportions it was fitted to", {
  p <- glyph_polygon(north_arrow_circle("delta"))
  x <- as.numeric(p$x); y <- as.numeric(p$y)
  # The fitted shape is drawn 0.622 as wide as it is tall. That ratio is the
  # first thing to go when the delta is redrawn from memory as a symmetric
  # chevron, so the number is pinned here and not only in the constant.
  expect_equal(diff(range(x)) / diff(range(y)), 0.622, tolerance = 0.01)
  # Its lowest point is the left tip and not a point on its centre line. That
  # one-sided sweep is the whole character of the shape.
  expect_lt((x[which.min(y)] - min(x)) / diff(range(x)), 0.05)
})

test_that("the arrow is drawn in a square viewport, so the ring is round", {
  g <- north_arrow_circle("dart")
  # The unit's name is read with unitType(), because grid stores it as an
  # integer code and the attribute comes back as "6".
  expect_equal(grid::unitType(g$vp$width), "snpc")
  expect_equal(grid::unitType(g$vp$height), "snpc")
})

test_that("the colors default to the house map palette", {
  g <- north_arrow_circle("delta")
  ring <- Filter(function(x) inherits(x, "circle"), g$children)[[1]]
  expect_equal(ring$gp$col, frazil:::MAP_COAST)
  # An unfilled ring carries fill = NA, which grid reads as no fill at all.
  expect_true(is.na(ring$gp$fill))
  expect_equal(glyph_polygon(g)$gp$fill, frazil:::MAP_COAST)
  # Filling the ring swaps the two: the ring takes the glyph color and the
  # glyph is cut out of it in the page color.
  f <- north_arrow_circle("delta", filled = TRUE)
  expect_equal(Filter(function(x) inherits(x, "circle"), f$children)[[1]]$gp$fill,
               frazil:::MAP_COAST)
  expect_equal(glyph_polygon(f)$gp$fill, frazil:::MAP_PAPER)
})

test_that("a halo adds a backing disc and a halo under the letter", {
  plain <- north_arrow_circle("delta")
  haloed <- north_arrow_circle("delta", halo = "#ffffff")
  # One disc, plus one copy of the letter for each offset of its halo.
  expect_equal(length(haloed$children) - length(plain$children), 17)
  discs <- Filter(function(x) inherits(x, "circle"), haloed$children)
  expect_equal(length(discs), 2)
  # The backing sits outside the ring, or the ring would be drawn over.
  expect_gt(as.numeric(discs[[1]]$r), as.numeric(discs[[2]]$r))
})

test_that("an unknown glyph is refused", {
  expect_error(north_arrow_circle("compass"))
})
