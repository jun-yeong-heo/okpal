#' okpal: OKLAB/OKLCH Perceptual Color Interpolation and Colorblind-Safe
#' Palettes
#'
#' @description
#' Provides perceptually uniform color gradients by interpolating in OKLAB
#' and OKLCH color spaces via farver, tools for generating and diagnosing
#' colorblind-safe palettes using CVD simulation from colorspace, and
#' ready-to-use scales for ggplot2.
#'
#' @section Palettes:
#' * [okpal_seq()]: sequential
#' * [okpal_div()]: diverging
#' * [okpal_multi()]: any number of anchor colours
#' * [oklch_qualitative()]: evenly spaced hues
#'
#' @section Colorblind safety:
#' * [cb_safe_palette()]: generate a safe palette, optionally distant from
#'   existing colours
#' * [cb_check()]: diagnose a palette
#'
#' @section ggplot2 scales:
#' * [scale_colour_oklab()], [scale_fill_oklab()]: continuous sequential
#' * [scale_colour_oklab_div()], [scale_fill_oklab_div()]: continuous
#'   diverging
#' * [scale_colour_oklch_d()], [scale_fill_oklch_d()]: discrete, evenly
#'   spaced hues
#' * [scale_colour_cb()], [scale_fill_cb()]: discrete, colorblind-safe
#'
#' Each `scale_colour_*()` function also has a `scale_color_*()` alias.
#'
#' @docType package
#' @name okpal-package
"_PACKAGE"
