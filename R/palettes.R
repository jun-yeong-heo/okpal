#' Generate a sequential palette
#'
#' Interpolates between two colours in a perceptually uniform space,
#' avoiding the muddy mid-tones of RGB interpolation.
#'
#' @section Choosing a space:
#' * `"oklab"` follows a straight line through the colour space. It is the
#'   safest choice, but can lose chroma when blending distant hues.
#' * `"oklch"` interpolates chroma and hue separately, with hue following
#'   the shortest arc. Transitions between distant hues stay vivid. Colours
#'   outside the sRGB gamut are mapped back by reducing chroma, which
#'   preserves lightness and hue.
#'
#' @param low Colour for the low end. A hex string or R colour name.
#' @param high Colour for the high end. A hex string or R colour name.
#' @param n Number of colours to generate (default 256). Both ends are
#'   always included when `n >= 2`; `n = 1` returns the first colour.
#' @param space Interpolation space: `"oklab"` (default) or `"oklch"`.
#' @return Character vector of `n` hex colour strings.
#' @seealso [okpal_div()], [okpal_multi()], [scale_colour_oklab()]
#' @export
#' @examples
#' okpal_seq("#1B0A55", "#FDE725", n = 10)
#' okpal_seq("navy", "gold", n = 5)
#'
#' # OKLCH keeps the transition between distant hues vivid
#' okpal_seq("#FF0000", "#0000FF", n = 10, space = "oklch")
okpal_seq <- function(low, high, n = 256L, space = c("oklab", "oklch")) {
  .check_colours(low, "low", max_len = 1L)
  .check_colours(high, "high", max_len = 1L)
  n <- .check_n(n)
  space <- match.arg(space)
  .interp_multi(c(low, high), n = n, space = space)
}

#' Generate a diverging palette
#'
#' Interpolates from `low` through `mid` to `high`. The two halves are
#' symmetric, and for odd `n` the central colour is exactly `mid`.
#'
#' @inheritParams okpal_seq
#' @param mid Colour for the midpoint. A hex string or R colour name.
#' @inherit okpal_seq return
#' @inheritSection okpal_seq Choosing a space
#' @seealso [okpal_seq()], [okpal_multi()], [scale_colour_oklab_div()]
#' @export
#' @examples
#' okpal_div("#2166AC", "#F7F7F7", "#B2182B", n = 11)
okpal_div <- function(low, mid, high, n = 256L, space = c("oklab", "oklch")) {
  .check_colours(low, "low", max_len = 1L)
  .check_colours(mid, "mid", max_len = 1L)
  .check_colours(high, "high", max_len = 1L)
  n <- .check_n(n)
  space <- match.arg(space)
  .interp_multi(c(low, mid, high), n = n, space = space)
}

#' Generate a multi-anchor palette
#'
#' Interpolates through any number of evenly spaced anchor colours.
#'
#' @inheritParams okpal_seq
#' @param colours Character vector of at least two colours, given as hex
#'   strings or R colour names.
#' @inherit okpal_seq return
#' @inheritSection okpal_seq Choosing a space
#' @seealso [okpal_seq()], [okpal_div()]
#' @export
#' @examples
#' okpal_multi(c("#440154", "#21918C", "#FDE725"), n = 15)
okpal_multi <- function(colours, n = 256L, space = c("oklab", "oklch")) {
  .check_colours(colours, "colours", min_len = 2L)
  n <- .check_n(n)
  space <- match.arg(space)
  .interp_multi(colours, n = n, space = space)
}

#' Generate a qualitative palette in OKLCH space
#'
#' Creates evenly spaced hues at a fixed lightness and chroma, so all
#' colours carry a similar visual weight. Where the requested chroma does
#' not fit in the sRGB gamut it is reduced for that hue, preserving
#' lightness and hue.
#'
#' The result is not checked for colourblind safety; use
#' [cb_safe_palette()] for that.
#'
#' @param n Number of colours (default 8).
#' @param L Lightness, from 0 to 1 (default 0.7).
#' @param C Chroma, at least 0 (default 0.15).
#' @param h_start Starting hue in degrees (default 0).
#' @return Character vector of `n` hex colour strings.
#' @seealso [cb_safe_palette()], [scale_colour_oklch_d()]
#' @export
#' @examples
#' oklch_qualitative(6)
oklch_qualitative <- function(n = 8L, L = 0.7, C = 0.15, h_start = 0) {
  n <- .check_n(n)
  .check_scalar_range(L, "L", 0, 1)
  .check_scalar_range(C, "C", 0)
  .check_scalar_range(h_start, "h_start")
  hues <- (h_start + seq(0, 360, length.out = n + 1L)[seq_len(n)]) %% 360
  .encode_oklch_gamut(cbind(l = rep(L, n), c = rep(C, n), h = hues))
}
