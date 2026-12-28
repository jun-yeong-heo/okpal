#' Generate a colourblind-safe qualitative palette
#'
#' Picks `n` colours that stay distinguishable under normal vision and
#' under each requested type of simulated colour vision deficiency (CVD).
#' Colours are chosen greedily: each one maximises the smallest OKLAB
#' distance to those already chosen.
#'
#' The search starts on a single OKLCH ring at lightness `L` and chroma
#' `C`. If `n` colours do not fit, it widens step by step up to
#' `L_tol` and `C_tol` away from that ring, and stops at the first step
#' that fits. Small palettes therefore keep a uniform lightness and
#' chroma, and only larger ones trade some uniformity for separation. Set
#' `L_tol = 0, C_tol = 0` to stay on the single ring.
#'
#' @param n Number of colours (default 8).
#' @param L Target lightness, from 0 to 1. `NULL` (default) uses 0.7, or
#'   the median lightness of `avoid` when that is given.
#' @param C Target chroma, at least 0. `NULL` (default) uses 0.15, or the
#'   median chroma of `avoid` when that is given.
#' @param severity CVD severity, from 0 to 1 (default 1, full dichromacy).
#' @param min_dist Minimum OKLAB distance between any two colours, under
#'   every vision type considered (default 0.05).
#' @param L_tol Maximum lightness deviation from `L` (default 0.15).
#' @param C_tol Maximum chroma deviation from `C` (default 0.06).
#' @param tol_steps Number of search steps, the first being the single
#'   ring (default 5).
#' @param cvd CVD types to protect against: any of `"deutan"`, `"protan"`
#'   and `"tritan"`. `NULL` considers normal vision only.
#' @param avoid Optional character vector of existing colours. New colours
#'   also keep at least `min_dist` from these. They are not included in
#'   the result.
#' @return Character vector of hex colour strings. If fewer than `n`
#'   colours fit, those found are returned with a warning.
#' @seealso [cb_check()] to diagnose a palette, [scale_colour_cb()] for
#'   use with ggplot2.
#' @export
#' @examples
#' cb_safe_palette(8)
#'
#' # Protect against all three types of CVD
#' cb_safe_palette(5, cvd = c("deutan", "protan", "tritan"))
#'
#' # Extend an existing palette
#' brand <- c("#D55E00", "#0072B2")
#' c(brand, cb_safe_palette(3, avoid = brand))
cb_safe_palette <- function(n = 8L, L = NULL, C = NULL, severity = 1,
                            min_dist = 0.05, L_tol = 0.15, C_tol = 0.06,
                            tol_steps = 5L, cvd = c("deutan", "protan"),
                            avoid = NULL) {
  n <- .check_n(n)
  .check_scalar_range(severity, "severity", 0, 1)
  .check_scalar_range(min_dist, "min_dist", 0)
  .check_scalar_range(L_tol, "L_tol", 0)
  .check_scalar_range(C_tol, "C_tol", 0)
  tol_steps <- .check_n(tol_steps, "tol_steps")
  cvd <- .check_cvd(cvd)

  default_L <- 0.7
  default_C <- 0.15
  avoid_spaces <- NULL
  if (!is.null(avoid)) {
    .check_colours(avoid, "avoid")
    avoid_lch <- farver::decode_colour(avoid, to = "oklch")
    default_L <- stats::median(avoid_lch[, "l"])
    default_C <- stats::median(avoid_lch[, "c"])
    avoid_spaces <- .cvd_spaces(avoid, severity, cvd)
  }
  if (is.null(L)) L <- default_L else .check_scalar_range(L, "L", 0, 1)
  if (is.null(C)) C <- default_C else .check_scalar_range(C, "C", 0)

  n_steps <- if (L_tol == 0 && C_tol == 0) 1L else tol_steps
  best_sel <- integer(0)
  best_hex <- character(0)

  for (k in seq_len(n_steps)) {
    grid <- .build_ring_grid(L, C,
                             .tol_offsets(L_tol, tol_steps, k),
                             .tol_offsets(C_tol, tol_steps, k))
    cand_spaces <- .cvd_spaces(grid$hex, severity, cvd)
    sel <- .greedy_maximin(cand_spaces, avoid_spaces, n, min_dist,
                           grid$centre_idx)
    if (length(sel) > length(best_sel)) {
      best_sel <- sel
      best_hex <- grid$hex
    }
    if (length(sel) >= n) break
  }

  if (length(best_sel) < n) {
    warning(
      sprintf(
        paste("Only placed %d of %d requested colours at min_dist = %g",
              "(L_tol = %g, C_tol = %g, tol_steps = %d).",
              "Lower `min_dist` or raise the tolerances to fit more."),
        length(best_sel), n, min_dist, L_tol, C_tol, tol_steps
      ),
      call. = FALSE
    )
  }
  best_hex[best_sel]
}

#' Check the colourblind safety of a palette
#'
#' Computes the OKLAB distance between every pair of colours under normal
#' vision and under simulated deuteranopia, protanopia and tritanopia, and
#' flags pairs that are too close to tell apart.
#'
#' @param colours Character vector of colours, given as hex strings or R
#'   colour names.
#' @param severity CVD severity, from 0 to 1 (default 1, full dichromacy).
#' @param min_dist Distance below which a pair is flagged as unsafe
#'   (default 0.05).
#' @param cvd CVD types that count towards `min_dist` and `safe`: any of
#'   `"deutan"`, `"protan"` and `"tritan"` (default all three). `NULL`
#'   considers normal vision only. Normal vision always counts, and all
#'   four distances are always reported.
#' @return A data.frame with one row per pair of colours and columns:
#'   * `col_i`, `col_j`: the two colours.
#'   * `dist_normal`, `dist_deutan`, `dist_protan`, `dist_tritan`: OKLAB
#'     distance under each vision type.
#'   * `min_dist`: smallest distance over the vision types considered.
#'   * `safe`: whether that distance reaches the `min_dist` threshold.
#'
#'   Distances are rounded to 4 decimals, but `safe` is evaluated before
#'   rounding.
#' @seealso [cb_safe_palette()]
#' @export
#' @examples
#' cb_check(c("#FF0000", "#00FF00", "#0000FF"))
#'
#' # Matches the default guarantee of cb_safe_palette()
#' cb_check(cb_safe_palette(4), cvd = c("deutan", "protan"))
cb_check <- function(colours, severity = 1, min_dist = 0.05,
                     cvd = c("deutan", "protan", "tritan")) {
  .check_colours(colours, "colours")
  .check_scalar_range(severity, "severity", 0, 1)
  .check_scalar_range(min_dist, "min_dist", 0)
  cvd <- .check_cvd(cvd)

  colours <- unname(colours)
  spaces <- .cvd_spaces(colours, severity, c("deutan", "protan", "tritan"))

  # All pairs i < j, ordered by i then j
  n_after <- rev(seq_along(colours)) - 1L
  i <- rep(seq_along(colours), times = n_after)
  j <- i + sequence(n_after)
  dists <- lapply(spaces, function(lab) {
    sqrt(rowSums((lab[i, , drop = FALSE] - lab[j, , drop = FALSE])^2))
  })
  md <- do.call(pmin, unname(dists[c("normal", cvd)]))

  data.frame(
    col_i = colours[i],
    col_j = colours[j],
    dist_normal = round(dists$normal, 4),
    dist_deutan = round(dists$deutan, 4),
    dist_protan = round(dists$protan, 4),
    dist_tritan = round(dists$tritan, 4),
    min_dist = round(md, 4),
    safe = md >= min_dist,
    stringsAsFactors = FALSE
  )
}
