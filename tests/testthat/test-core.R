spaces <- c("oklab", "oklch")
hex_pattern <- "^#[0-9A-F]{6}$"

oklab_dist <- function(x, y) {
  sqrt(sum((farver::decode_colour(x, to = "oklab") -
              farver::decode_colour(y, to = "oklab"))^2))
}

# Smallest circular difference between two hues, in degrees
hue_diff <- function(h1, h2) abs(((h1 - h2 + 180) %% 360) - 180)

# okpal_seq ---------------------------------------------------------------

test_that("okpal_seq returns n hex colours and keeps both endpoints", {
  for (space in spaces) {
    for (n in c(2, 3, 10, 256)) {
      pal <- okpal_seq("#1B0A55", "#FDE725", n = n, space = space)
      expect_length(pal, n)
      expect_match(pal, hex_pattern)
      expect_equal(pal[1], "#1B0A55")
      expect_equal(pal[n], "#FDE725")
    }
  }
})

test_that("okpal_seq with n = 1 returns low", {
  for (space in spaces) {
    expect_equal(okpal_seq("#1B0A55", "#FDE725", n = 1, space = space),
                 "#1B0A55")
  }
})

test_that("okpal_seq accepts R colour names", {
  for (space in spaces) {
    pal <- okpal_seq("navy", "gold", n = 5, space = space)
    expect_equal(pal[c(1, 5)], c("#000080", "#FFD700"))
  }
})

test_that("OKLCH keeps sRGB boundary colours exact as endpoints", {
  primaries <- c("#FF0000", "#00FF00", "#0000FF", "#FFFF00", "#00FFFF",
                 "#FF00FF", "#000080")
  for (col in primaries) {
    expect_equal(okpal_seq(col, "#888888", n = 5, space = "oklch")[1], col)
    expect_equal(okpal_seq("#888888", col, n = 5, space = "oklch")[5], col)
  }
})

test_that("okpal_seq defaults to OKLAB", {
  expect_equal(okpal_seq("red", "blue", n = 7),
               okpal_seq("red", "blue", n = 7, space = "oklab"))
})

test_that("OKLCH grey -> red does not sweep unrelated hues", {
  pal <- okpal_seq("#888888", "#FF0000", n = 5, space = "oklch")
  h <- farver::decode_colour(pal, to = "oklch")[, "h"]
  red_h <- farver::decode_colour("#FF0000", to = "oklch")[1, "h"]
  # The first colour is grey, so its hue is undefined
  expect_true(all(hue_diff(h[-1], red_h) < 5))
})

# okpal_div ---------------------------------------------------------------

test_that("okpal_div returns n colours with mid at the centre for odd n", {
  for (space in spaces) {
    pal <- okpal_div("#2166AC", "#F7F7F7", "#B2182B", n = 11, space = space)
    expect_length(pal, 11)
    expect_equal(pal[c(1, 6, 11)], c("#2166AC", "#F7F7F7", "#B2182B"))
  }
})

test_that("okpal_div with n = 3 returns the three anchors", {
  anchors <- c("#2166AC", "#F7F7F7", "#B2182B")
  for (space in spaces) {
    expect_equal(
      okpal_div(anchors[1], anchors[2], anchors[3], n = 3, space = space),
      anchors
    )
  }
})

test_that("okpal_div is symmetric for even and odd n", {
  for (space in spaces) {
    for (n in c(4, 10, 11)) {
      pal <- okpal_div("#2166AC", "#F7F7F7", "#B2182B", n = n, space = space)
      flipped <- okpal_div("#B2182B", "#F7F7F7", "#2166AC", n = n,
                           space = space)
      expect_length(pal, n)
      expect_equal(pal, rev(flipped))
    }
  }
})

# okpal_multi -------------------------------------------------------------

test_that("okpal_multi with two anchors matches okpal_seq", {
  for (space in spaces) {
    expect_equal(okpal_multi(c("#1B0A55", "#FDE725"), n = 7, space = space),
                 okpal_seq("#1B0A55", "#FDE725", n = 7, space = space))
  }
})

test_that("okpal_multi returns exactly n colours for three or more anchors", {
  anchors <- c("#440154", "#3B528B", "#21918C", "#FDE725")
  for (space in spaces) {
    for (n in c(2, 5, 15, 16)) {
      pal <- okpal_multi(anchors, n = n, space = space)
      expect_length(pal, n)
      expect_equal(pal[c(1, n)], anchors[c(1, 4)])
    }
  }
})

# oklch_qualitative -------------------------------------------------------

test_that("oklch_qualitative returns n unique colours", {
  for (n in c(1, 6, 8)) {
    pal <- oklch_qualitative(n)
    expect_length(pal, n)
    expect_match(pal, hex_pattern)
    expect_equal(anyDuplicated(pal), 0L)
  }
})

test_that("oklch_qualitative spaces hues evenly", {
  pal <- oklch_qualitative(4, h_start = 45)
  h <- farver::decode_colour(pal, to = "oklch")[, "h"]
  expect_true(all(hue_diff(h, c(45, 135, 225, 315)) < 3))
})

test_that("gamut mapping preserves lightness and hue at high chroma", {
  pal <- oklch_qualitative(12, L = 0.7, C = 0.35)
  lch <- farver::decode_colour(pal, to = "oklch")
  expect_true(all(abs(lch[, "l"] - 0.7) < 0.01))
  expect_true(all(hue_diff(lch[, "h"], seq(0, 330, by = 30)) < 3))
  # No sRGB hue reaches this chroma at L = 0.7, so all must be reduced
  expect_true(all(lch[, "c"] < 0.35))
})

test_that("extreme lightness gives black and white", {
  expect_equal(unique(oklch_qualitative(3, L = 0)), "#000000")
  expect_equal(unique(oklch_qualitative(3, L = 1)), "#FFFFFF")
})

# cb_safe_palette ---------------------------------------------------------

test_that("cb_safe_palette fits 8 colours by default without warning", {
  expect_silent(pal <- cb_safe_palette(8))
  expect_length(pal, 8)
  expect_match(pal, hex_pattern)
  expect_true(all(cb_check(pal, cvd = c("deutan", "protan"))$safe))
})

test_that("cb_safe_palette is deterministic", {
  expect_equal(cb_safe_palette(6), cb_safe_palette(6))
})

test_that("zero tolerances restrict the search to a single ring", {
  expect_silent(small <- cb_safe_palette(4, L_tol = 0, C_tol = 0))
  expect_length(small, 4)
  l <- farver::decode_colour(small, to = "oklch")[, "l"]
  expect_true(all(abs(l - 0.7) < 0.01))

  expect_warning(large <- cb_safe_palette(8, L_tol = 0, C_tol = 0),
                 "of 8 requested")
  expect_lt(length(large), 8)
  expect_gt(length(large), 0)
})

test_that("cb_safe_palette keeps its distance from avoid", {
  avoid <- cb_safe_palette(3)
  expect_silent(new <- cb_safe_palette(3, avoid = avoid))
  expect_length(new, 3)
  expect_length(intersect(new, avoid), 0)
  expect_true(all(cb_check(c(avoid, new), cvd = c("deutan", "protan"))$safe))
})

test_that("avoid works with normal vision only", {
  avoid <- oklch_qualitative(4)
  expect_silent(new <- cb_safe_palette(4, avoid = avoid, cvd = NULL))
  expect_length(new, 4)
  expect_true(all(cb_check(c(avoid, new), cvd = NULL)$safe))
  expect_equal(new, cb_safe_palette(4, avoid = avoid, cvd = character(0)))
})

test_that("avoid accepts colours that are not safe among themselves", {
  # The two reds are closer than min_dist to each other
  avoid <- c("#D00000", "#D20000")
  expect_silent(new <- cb_safe_palette(2, L = 0.7, C = 0.15, avoid = avoid))
  chk <- cb_check(c(avoid, new), cvd = c("deutan", "protan"))
  involves_new <- chk$col_i %in% new | chk$col_j %in% new
  expect_equal(sum(involves_new), 5)
  expect_true(all(chk$safe[involves_new]))
  expect_false(all(chk$safe))
})

test_that("cb_safe_palette can protect against all three CVD types", {
  types <- c("deutan", "protan", "tritan")
  expect_silent(pal <- cb_safe_palette(5, cvd = types))
  expect_length(pal, 5)
  expect_true(all(cb_check(pal, cvd = types)$safe))
})

# cb_check ----------------------------------------------------------------

check_cols <- c("col_i", "col_j", "dist_normal", "dist_deutan", "dist_protan",
                "dist_tritan", "min_dist", "safe")

test_that("cb_check returns one row per pair", {
  cols <- c("#FF0000", "#00FF00", "#0000FF", "#FF8800")
  res <- cb_check(cols)
  expect_s3_class(res, "data.frame")
  expect_named(res, check_cols)
  expect_equal(nrow(res), choose(4, 2))
  expect_equal(res$col_i, cols[c(1, 1, 1, 2, 2, 3)])
  expect_equal(res$col_j, cols[c(2, 3, 4, 3, 4, 4)])
  expect_equal(res$dist_normal[1], round(oklab_dist(cols[1], cols[2]), 4))
})

test_that("cb_check on a single colour returns an empty frame", {
  res <- cb_check("#FF0000")
  expect_s3_class(res, "data.frame")
  expect_equal(nrow(res), 0)
  expect_named(res, check_cols)
})

test_that("cb_check min_dist only considers the requested cvd types", {
  cols <- c("#FF0000", "#00FF00", "#0000FF")
  all_types <- cb_check(cols)
  expect_equal(all_types$min_dist,
               with(all_types, pmin(dist_normal, dist_deutan, dist_protan,
                                    dist_tritan)))
  deutan <- cb_check(cols, cvd = "deutan")
  expect_equal(deutan$min_dist, with(deutan, pmin(dist_normal, dist_deutan)))
  normal <- cb_check(cols, cvd = NULL)
  expect_equal(normal$min_dist, normal$dist_normal)
})

test_that("cb_check accepts R colour names", {
  named <- cb_check(c("red", "blue"))
  hex <- cb_check(c("#FF0000", "#0000FF"))
  expect_equal(named$col_i, "red")
  expect_equal(named[-(1:2)], hex[-(1:2)])
})

# ggplot2 scales ----------------------------------------------------------

test_that("continuous scales build for both spaces", {
  for (space in spaces) {
    expect_s3_class(scale_colour_oklab(space = space), "ScaleContinuous")
    expect_s3_class(scale_fill_oklab(space = space), "ScaleContinuous")
    expect_s3_class(scale_colour_oklab_div(space = space), "ScaleContinuous")
    expect_s3_class(scale_fill_oklab_div(space = space), "ScaleContinuous")
  }
  expect_equal(scale_colour_oklab()$aesthetics, "colour")
  expect_equal(scale_fill_oklab()$aesthetics, "fill")
})

test_that("diverging scales place mid at midpoint for asymmetric data", {
  for (scale_fn in list(scale_colour_oklab_div, scale_fill_oklab_div)) {
    sc <- scale_fn(midpoint = 0)
    sc$train(c(-2, 6))
    expect_lt(oklab_dist(sc$map(0), "#F7F7F7"), 0.01)
    expect_lt(oklab_dist(sc$map(6), "#B2182B"), 0.01)

    # Without a midpoint, mid sits at the centre of the limits instead
    sc <- scale_fn(midpoint = NULL)
    sc$train(c(-2, 6))
    expect_lt(oklab_dist(sc$map(2), "#F7F7F7"), 0.01)
    expect_gt(oklab_dist(sc$map(0), "#F7F7F7"), 0.05)
  }
})

test_that("a user-supplied rescaler overrides midpoint", {
  sc <- scale_fill_oklab_div(midpoint = 0, rescaler = scales::rescale)
  sc$train(c(-2, 6))
  expect_lt(oklab_dist(sc$map(2), "#F7F7F7"), 0.01)
})

# Signal every deprecation, not just the first one per session
with_deprecations <- function(expr) {
  old <- options(lifecycle_verbosity = "warning")
  on.exit(options(old))
  force(expr)
}

test_that("discrete scales raise no deprecation warning", {
  expect_silent(with_deprecations(scale_colour_oklch_d()))
  expect_silent(with_deprecations(scale_fill_oklch_d()))
  expect_silent(with_deprecations(scale_colour_cb()))
  expect_silent(with_deprecations(scale_fill_cb()))
})

test_that("discrete scales map each category to its palette colour", {
  df <- data.frame(x = 1:3, y = 1:3, g = c("a", "b", "c"))
  p_colour <- ggplot2::ggplot(df, ggplot2::aes(x, y, colour = g)) +
    ggplot2::geom_point()
  p_fill <- ggplot2::ggplot(df, ggplot2::aes(x, y, fill = g)) +
    ggplot2::geom_col()

  mapped <- function(p, aes) as.character(ggplot2::layer_data(p)[[aes]])
  expect_setequal(mapped(p_colour + scale_colour_cb(), "colour"),
                  cb_safe_palette(3))
  expect_setequal(mapped(p_fill + scale_fill_cb(), "fill"),
                  cb_safe_palette(3))
  expect_setequal(mapped(p_colour + scale_colour_oklch_d(), "colour"),
                  oklch_qualitative(3))
  expect_setequal(mapped(p_fill + scale_fill_oklch_d(), "fill"),
                  oklch_qualitative(3))
})

test_that("color spellings are aliases", {
  expect_identical(scale_color_oklab, scale_colour_oklab)
  expect_identical(scale_color_oklab_div, scale_colour_oklab_div)
  expect_identical(scale_color_oklch_d, scale_colour_oklch_d)
  expect_identical(scale_color_cb, scale_colour_cb)
})

# Input validation --------------------------------------------------------

test_that("invalid colours are rejected and the argument is named", {
  expect_error(okpal_seq("not a colour", "#FFFFFF"), "`low`")
  expect_error(okpal_seq("#FFFFFF", "#GGGGGG"), "`high`")
  expect_error(okpal_seq(c("red", "blue"), "#FFFFFF"), "`low`")
  expect_error(okpal_seq(1, "#FFFFFF"), "`low`")
  expect_error(okpal_div("#000000", "bad", "#FFFFFF"), "`mid`")
  expect_error(okpal_multi(c("#000000", "#XYZ")), "`colours`")
  expect_error(okpal_multi("#000000"), "`colours`")
  expect_error(okpal_multi(character(0)), "`colours`")
  expect_error(cb_check(c("#000000", NA)), "`colours`")
  expect_error(cb_check(c("#000000", "")), "`colours`")
  expect_error(cb_check(character(0)), "`colours`")
  expect_error(cb_safe_palette(3, avoid = "bad"), "`avoid`")
  expect_error(cb_safe_palette(3, avoid = character(0)), "`avoid`")
})

test_that("invalid n is rejected", {
  for (n in list(0, -1, 1.5, NA, NA_real_, Inf, "3", c(1, 2))) {
    expect_error(okpal_seq("red", "blue", n = n), "`n`")
    expect_error(okpal_div("red", "white", "blue", n = n), "`n`")
    expect_error(okpal_multi(c("red", "blue"), n = n), "`n`")
    expect_error(oklch_qualitative(n), "`n`")
    expect_error(cb_safe_palette(n), "`n`")
  }
})

test_that("invalid space is rejected", {
  expect_error(okpal_seq("red", "blue", space = "rgb"), "oklab")
  expect_error(okpal_div("red", "white", "blue", space = "rgb"), "oklab")
  expect_error(okpal_multi(c("red", "blue"), space = "rgb"), "oklab")
  expect_error(scale_colour_oklab(space = "rgb"), "oklab")
})

test_that("invalid numeric parameters are rejected", {
  expect_error(oklch_qualitative(3, L = 1.1), "`L`")
  expect_error(oklch_qualitative(3, C = -0.1), "`C`")
  expect_error(oklch_qualitative(3, h_start = Inf), "`h_start`")
  expect_error(cb_safe_palette(3, L = 2), "`L`")
  expect_error(cb_safe_palette(3, C = -1), "`C`")
  expect_error(cb_safe_palette(3, severity = 1.5), "`severity`")
  expect_error(cb_safe_palette(3, min_dist = -1), "`min_dist`")
  expect_error(cb_safe_palette(3, L_tol = -1), "`L_tol`")
  expect_error(cb_safe_palette(3, C_tol = -1), "`C_tol`")
  expect_error(cb_safe_palette(3, tol_steps = 0), "`tol_steps`")
  expect_error(cb_check("red", severity = -1), "`severity`")
  expect_error(cb_check("red", min_dist = NA), "`min_dist`")
  expect_error(scale_colour_oklab_div(midpoint = "a"), "`midpoint`")
})

test_that("invalid cvd is rejected", {
  expect_error(cb_safe_palette(3, cvd = "blue"), "`cvd`")
  expect_error(cb_safe_palette(3, cvd = c("deutan", NA)), "`cvd`")
  expect_error(cb_check("red", cvd = "blue"), "`cvd`")
  expect_error(cb_check("red", cvd = 1), "`cvd`")
})
