#' Continuous sequential colour and fill scales
#'
#' Drop-in replacements for [ggplot2::scale_colour_gradient()] that
#' interpolate in OKLAB or OKLCH space.
#'
#' @inheritParams okpal_seq
#' @param n Number of colours in the internal ramp (default 256).
#' @param ... Additional arguments passed to
#'   [ggplot2::scale_colour_gradientn()] or
#'   [ggplot2::scale_fill_gradientn()].
#' @return A ggplot2 scale object.
#' @seealso [okpal_seq()]
#' @export
#' @examples
#' library(ggplot2)
#' ggplot(faithfuld, aes(waiting, eruptions, fill = density)) +
#'   geom_tile() +
#'   scale_fill_oklab(low = "#1B0A55", high = "#FDE725")
scale_colour_oklab <- function(low = "#132B43", high = "#56B1F7",
                               n = 256L, space = c("oklab", "oklch"), ...) {
  pal <- okpal_seq(low, high, n = n, space = space)
  ggplot2::scale_colour_gradientn(colours = pal, ...)
}

#' @rdname scale_colour_oklab
#' @export
scale_color_oklab <- scale_colour_oklab

#' @rdname scale_colour_oklab
#' @export
scale_fill_oklab <- function(low = "#132B43", high = "#56B1F7",
                             n = 256L, space = c("oklab", "oklch"), ...) {
  pal <- okpal_seq(low, high, n = n, space = space)
  ggplot2::scale_fill_gradientn(colours = pal, ...)
}

#' Rescaler that centres a continuous scale on midpoint
#' NULL gives the plain ggplot2 default.
#' @noRd
.mid_rescaler <- function(midpoint) {
  if (is.null(midpoint)) return(scales::rescale)
  .check_scalar_range(midpoint, "midpoint")
  function(x, to = c(0, 1), from = range(x, na.rm = TRUE)) {
    scales::rescale_mid(x, to = to, from = from, mid = midpoint)
  }
}

#' Continuous diverging colour and fill scales
#'
#' Like [ggplot2::scale_colour_gradient2()], but interpolating in OKLAB or
#' OKLCH space. The `mid` colour is placed at `midpoint` even when the
#' data are not symmetric around it.
#'
#' @inheritParams okpal_div
#' @param midpoint Data value shown in the `mid` colour (default 0). If the
#'   scale has a transformation, give the value after transformation.
#'   `NULL` places `mid` at the centre of the scale limits.
#' @param n Number of colours in the internal ramp (default 256).
#' @param ... Additional arguments passed to
#'   [ggplot2::scale_colour_gradientn()] or
#'   [ggplot2::scale_fill_gradientn()].
#' @param rescaler Optional rescaling function, as in
#'   [ggplot2::continuous_scale()]. Overrides `midpoint` when given.
#' @return A ggplot2 scale object.
#' @seealso [okpal_div()]
#' @export
#' @examples
#' library(ggplot2)
#' df <- data.frame(x = 1:9, value = -2:6)
#' ggplot(df, aes(x, 1, fill = value)) +
#'   geom_tile() +
#'   scale_fill_oklab_div(midpoint = 0)
scale_colour_oklab_div <- function(low = "#2166AC", mid = "#F7F7F7",
                                   high = "#B2182B", midpoint = 0,
                                   n = 256L, space = c("oklab", "oklch"),
                                   ..., rescaler = NULL) {
  pal <- okpal_div(low, mid, high, n = n, space = space)
  if (is.null(rescaler)) rescaler <- .mid_rescaler(midpoint)
  ggplot2::scale_colour_gradientn(colours = pal, ..., rescaler = rescaler)
}

#' @rdname scale_colour_oklab_div
#' @export
scale_color_oklab_div <- scale_colour_oklab_div

#' @rdname scale_colour_oklab_div
#' @export
scale_fill_oklab_div <- function(low = "#2166AC", mid = "#F7F7F7",
                                 high = "#B2182B", midpoint = 0,
                                 n = 256L, space = c("oklab", "oklch"),
                                 ..., rescaler = NULL) {
  pal <- okpal_div(low, mid, high, n = n, space = space)
  if (is.null(rescaler)) rescaler <- .mid_rescaler(midpoint)
  ggplot2::scale_fill_gradientn(colours = pal, ..., rescaler = rescaler)
}

#' Discrete qualitative colour and fill scales
#'
#' Assigns evenly spaced OKLCH hues with consistent lightness and chroma.
#' For colourblind-safe colours use [scale_colour_cb()].
#'
#' @inheritParams oklch_qualitative
#' @param ... Additional arguments passed to [ggplot2::discrete_scale()].
#' @return A ggplot2 scale object.
#' @seealso [oklch_qualitative()]
#' @export
#' @examples
#' library(ggplot2)
#' ggplot(mpg, aes(displ, hwy, colour = class)) +
#'   geom_point() +
#'   scale_colour_oklch_d()
scale_colour_oklch_d <- function(L = 0.7, C = 0.15, h_start = 0, ...) {
  pal_fn <- function(n) oklch_qualitative(n, L = L, C = C, h_start = h_start)
  ggplot2::discrete_scale("colour", palette = pal_fn, ...)
}

#' @rdname scale_colour_oklch_d
#' @export
scale_color_oklch_d <- scale_colour_oklch_d

#' @rdname scale_colour_oklch_d
#' @export
scale_fill_oklch_d <- function(L = 0.7, C = 0.15, h_start = 0, ...) {
  pal_fn <- function(n) oklch_qualitative(n, L = L, C = C, h_start = h_start)
  ggplot2::discrete_scale("fill", palette = pal_fn, ...)
}

#' Discrete colourblind-safe colour and fill scales
#'
#' Assigns colours from [cb_safe_palette()], sized to the number of levels
#' in the data.
#'
#' @inheritParams cb_safe_palette
#' @param L Target lightness, from 0 to 1 (default 0.7).
#' @param C Target chroma, at least 0 (default 0.15).
#' @param ... Additional arguments passed to [ggplot2::discrete_scale()].
#' @return A ggplot2 scale object.
#' @seealso [cb_safe_palette()], [cb_check()]
#' @export
#' @examples
#' library(ggplot2)
#' ggplot(mpg, aes(displ, hwy, colour = class)) +
#'   geom_point() +
#'   scale_colour_cb()
scale_colour_cb <- function(L = 0.7, C = 0.15, severity = 1, min_dist = 0.05,
                            L_tol = 0.15, C_tol = 0.06,
                            cvd = c("deutan", "protan"), ...) {
  pal_fn <- function(n) {
    cb_safe_palette(n, L = L, C = C, severity = severity, min_dist = min_dist,
                    L_tol = L_tol, C_tol = C_tol, cvd = cvd)
  }
  ggplot2::discrete_scale("colour", palette = pal_fn, ...)
}

#' @rdname scale_colour_cb
#' @export
scale_color_cb <- scale_colour_cb

#' @rdname scale_colour_cb
#' @export
scale_fill_cb <- function(L = 0.7, C = 0.15, severity = 1, min_dist = 0.05,
                          L_tol = 0.15, C_tol = 0.06,
                          cvd = c("deutan", "protan"), ...) {
  pal_fn <- function(n) {
    cb_safe_palette(n, L = L, C = C, severity = severity, min_dist = min_dist,
                    L_tol = L_tol, C_tol = C_tol, cvd = cvd)
  }
  ggplot2::discrete_scale("fill", palette = pal_fn, ...)
}
