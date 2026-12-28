# Internal utilities for okpal
# These are not exported

# Input validation --------------------------------------------------------

#' Validate a character vector of colours (hex strings or R colour names)
#' @noRd
.check_colours <- function(x, arg, min_len = 1L, max_len = Inf) {
  ok <- is.character(x) && length(x) >= min_len && length(x) <= max_len &&
    !anyNA(x) && all(nzchar(x))
  if (!ok) {
    size <- if (max_len == 1) {
      "a single colour string"
    } else {
      sprintf("a character vector of at least %d colour(s)", as.integer(min_len))
    }
    stop(sprintf("`%s` must be %s, without NA or empty strings.", arg, size),
         call. = FALSE)
  }

  decoded <- tryCatch(farver::decode_colour(x), error = function(e) NULL)
  if (is.null(decoded) || anyNA(decoded)) {
    stop(sprintf(
      "`%s` must contain valid colours: hex strings like \"#1B0A55\" or R colour names like \"steelblue\".",
      arg
    ), call. = FALSE)
  }
  invisible(x)
}

#' Validate a whole number >= min_val and return it as integer
#' @noRd
.check_n <- function(n, arg = "n", min_val = 1L) {
  ok <- is.numeric(n) && length(n) == 1L && !is.na(n) && is.finite(n) &&
    n >= min_val && n == floor(n)
  if (!ok) {
    stop(sprintf("`%s` must be a single whole number >= %d.",
                 arg, as.integer(min_val)), call. = FALSE)
  }
  as.integer(n)
}

#' Validate a single finite number between min_val and max_val (inclusive)
#' @noRd
.check_scalar_range <- function(x, arg, min_val = -Inf, max_val = Inf) {
  ok <- is.numeric(x) && length(x) == 1L && !is.na(x) && is.finite(x) &&
    x >= min_val && x <= max_val
  if (!ok) {
    stop(sprintf("`%s` must be a single finite number in [%g, %g].",
                 arg, min_val, max_val), call. = FALSE)
  }
  invisible(x)
}

#' Validate CVD types; NULL / character(0) means normal vision only
#' @noRd
.check_cvd <- function(cvd) {
  if (length(cvd) == 0L) return(character(0))
  types <- c("deutan", "protan", "tritan")
  if (!is.character(cvd) || !all(cvd %in% types)) {
    stop("`cvd` must be NULL or a subset of \"deutan\", \"protan\", \"tritan\".",
         call. = FALSE)
  }
  unique(cvd)
}

# Gamut mapping -----------------------------------------------------------

#' Test whether OKLCH coordinates fall inside the sRGB gamut
#' Converts to XYZ with farver, then to linear sRGB. Ottosson's direct
#' matrices differ from farver's by up to 7e-4 at the gamut boundary, which
#' would put sRGB primaries out of gamut.
#' @noRd
.in_srgb_gamut_oklch <- function(l, c, h, eps = 1e-5) {
  xyz <- farver::convert_colour(cbind(l = l, c = c, h = h),
                                from = "oklch", to = "xyz") / 100

  r  <-  3.2404542 * xyz[, 1L] - 1.5371385 * xyz[, 2L] - 0.4985314 * xyz[, 3L]
  g  <- -0.9692660 * xyz[, 1L] + 1.8760108 * xyz[, 2L] + 0.0415560 * xyz[, 3L]
  bl <-  0.0556434 * xyz[, 1L] - 0.2040259 * xyz[, 2L] + 1.0572252 * xyz[, 3L]

  r >= -eps & r <= 1 + eps &
    g >= -eps & g <= 1 + eps &
    bl >= -eps & bl <= 1 + eps
}

#' Encode OKLCH coordinates as hex, reducing chroma to fit the sRGB gamut
#' Lightness and hue are preserved (CSS Color 4 style chroma reduction),
#' whereas plain channel clipping would shift both.
#' @param mat N x 3 numeric matrix with columns "l", "c", "h"
#' @noRd
.encode_oklch_gamut <- function(mat) {
  l <- pmax(0, pmin(1, mat[, "l"]))
  c <- pmax(0, mat[, "c"])
  h <- mat[, "h"] %% 360
  c[l <= 0 | l >= 1] <- 0

  idx <- which(!.in_srgb_gamut_oklch(l, c, h))
  if (length(idx) > 0L) {
    lo <- numeric(length(idx))
    hi <- c[idx]
    for (i in seq_len(18L)) {
      mid <- (lo + hi) / 2
      inside <- .in_srgb_gamut_oklch(l[idx], mid, h[idx])
      lo[inside] <- mid[inside]
      hi[!inside] <- mid[!inside]
    }
    c[idx] <- lo
  }

  unname(farver::encode_colour(cbind(l = l, c = c, h = h), from = "oklch"))
}

# Interpolation -----------------------------------------------------------

#' Interpolate across two or more anchor colours
#' Output colours are sampled at evenly spaced positions along the whole
#' anchor path, so both endpoints are always kept (n >= 2) and diverging
#' palettes are symmetric around the middle anchor.
#' @noRd
.interp_multi <- function(colours, n = 256L, space = c("oklab", "oklch")) {
  space <- match.arg(space)
  stopifnot(length(colours) >= 2L, n >= 1L)

  if (n == 1L) {
    return(unname(farver::encode_colour(farver::decode_colour(colours[1L]))))
  }

  segments <- length(colours) - 1L
  u <- seq(0, segments, length.out = n)
  seg_idx <- pmin(as.integer(floor(u)) + 1L, segments)
  t_local <- u - (seg_idx - 1L)

  if (space == "oklab") {
    lab <- farver::decode_colour(colours, to = "oklab")
    from <- lab[seg_idx, , drop = FALSE]
    to <- lab[seg_idx + 1L, , drop = FALSE]
    mat <- from + t_local * (to - from)
    return(unname(farver::encode_colour(mat, from = "oklab")))
  }

  lch <- farver::decode_colour(colours, to = "oklch")
  l1 <- lch[seg_idx, "l"]
  l2 <- lch[seg_idx + 1L, "l"]
  c1 <- lch[seg_idx, "c"]
  c2 <- lch[seg_idx + 1L, "c"]
  h1 <- lch[seg_idx, "h"]
  h2 <- lch[seg_idx + 1L, "h"]

  # Hue is arbitrary for achromatic colours. Let them inherit the other
  # endpoint's hue to avoid sweeping through an unrelated hue arc.
  achromatic <- 1e-3
  mask1 <- c1 < achromatic & c2 >= achromatic
  h1[mask1] <- h2[mask1]
  mask2 <- c2 < achromatic & c1 >= achromatic
  h2[mask2] <- h1[mask2]

  # Shortest-arc hue interpolation
  dh <- h2 - h1
  dh[dh > 180] <- dh[dh > 180] - 360
  dh[dh < -180] <- dh[dh < -180] + 360

  .encode_oklch_gamut(cbind(
    l = l1 + t_local * (l2 - l1),
    c = c1 + t_local * (c2 - c1),
    h = (h1 + t_local * dh) %% 360
  ))
}

# Colourblind-safe search -------------------------------------------------

#' Linearly scaled offsets for tolerance step k of tol_steps
#' Step 1 is always a single 0 (= single ring). Later steps expand.
#' @noRd
.tol_offsets <- function(tol, tol_steps, k) {
  if (tol <= 0 || k <= 1L) return(0)
  sf <- (k - 1) / max(1L, tol_steps - 1L)
  seq(-tol * sf, tol * sf, length.out = 2L * k - 1L)
}

#' Build a gamut-mapped, deduplicated grid of OKLCH candidate rings
#' The centre ring comes first, so it wins when duplicates are dropped.
#' @return list(hex, centre_idx), where centre_idx indexes the centre ring
#' @noRd
.build_ring_grid <- function(L_center, C_center, L_offsets, C_offsets,
                             hue_step = 3) {
  L_mid <- pmax(0, pmin(1, L_center))
  C_mid <- pmax(0, C_center)
  L_vals <- unique(c(L_mid, pmax(0, pmin(1, L_center + L_offsets))))
  C_vals <- unique(c(C_mid, pmax(0, C_center + C_offsets)))
  all_hues <- seq(0, 360 - hue_step, by = hue_step)

  grid <- expand.grid(h = all_hues, l = L_vals, c = C_vals,
                      KEEP.OUT.ATTRS = FALSE)
  hex <- .encode_oklch_gamut(cbind(l = grid$l, c = grid$c, h = grid$h))
  is_centre <- abs(grid$l - L_mid) < 1e-9 & abs(grid$c - C_mid) < 1e-9

  keep <- !duplicated(hex)
  list(hex = hex[keep], centre_idx = which(is_centre[keep]))
}

#' OKLAB coordinates under normal vision and each requested CVD type
#' @return named list of N x 3 matrices; "normal" always comes first
#' @noRd
.cvd_spaces <- function(hex, severity, cvd) {
  # Normalise R colour names and #RRGGBBAA to plain #RRGGBB
  hex <- unname(farver::encode_colour(farver::decode_colour(hex)))
  simulate <- list(
    deutan = colorspace::deutan,
    protan = colorspace::protan,
    tritan = colorspace::tritan
  )
  spaces <- list(normal = farver::decode_colour(hex, to = "oklab"))
  for (type in cvd) {
    sim <- simulate[[type]](hex, severity = severity)
    spaces[[type]] <- farver::decode_colour(sim, to = "oklab")
  }
  spaces
}

#' Distance from every candidate to one point, minimised over all spaces
#' @param point_list named list of length-3 OKLAB vectors, one per space
#' @noRd
.space_min_dist <- function(cand_spaces, point_list) {
  d2 <- rep(Inf, nrow(cand_spaces[[1L]]))
  for (space in names(cand_spaces)) {
    m <- cand_spaces[[space]]
    p <- point_list[[space]]
    d2 <- pmin(d2, (m[, 1L] - p[[1L]])^2 + (m[, 2L] - p[[2L]])^2 +
                 (m[, 3L] - p[[3L]])^2)
  }
  sqrt(d2)
}

#' Greedy maximin selection of up to n candidates
#' Each pick maximises the minimum distance, across all vision types, to
#' the colours to avoid and to those already picked. Stops early once the
#' best remaining candidate is closer than min_dist.
#' @return integer vector of selected indices (length <= n)
#' @noRd
.greedy_maximin <- function(cand_spaces, avoid_spaces, n, min_dist,
                            centre_idx) {
  ncand <- nrow(cand_spaces[[1L]])
  min_d <- rep(Inf, ncand)
  dist_to_row <- function(spaces, i) {
    .space_min_dist(cand_spaces, lapply(spaces, function(m) m[i, ]))
  }

  if (!is.null(avoid_spaces) && nrow(avoid_spaces[[1L]]) > 0L) {
    for (i in seq_len(nrow(avoid_spaces[[1L]]))) {
      min_d <- pmin(min_d, dist_to_row(avoid_spaces, i))
    }
    selected <- integer(0)
  } else {
    # Seed with the centre-ring colour furthest from the ring's mean, i.e.
    # at one extreme of the range that remains visible under CVD.
    if (length(centre_idx) == 0L) centre_idx <- seq_len(ncand)
    ref <- cand_spaces[[min(2L, length(cand_spaces))]]
    ring <- ref[centre_idx, , drop = FALSE]
    d_from_mean <- .space_min_dist(list(ref = ring), list(ref = colMeans(ring)))
    seed <- centre_idx[which.max(d_from_mean)]
    selected <- seed
    min_d <- pmin(min_d, dist_to_row(cand_spaces, seed))
    min_d[seed] <- -Inf
  }

  while (length(selected) < n) {
    best <- which.max(min_d)
    if (length(best) == 0L || !is.finite(min_d[best]) ||
        min_d[best] < min_dist) {
      break
    }
    selected <- c(selected, best)
    min_d <- pmin(min_d, dist_to_row(cand_spaces, best))
    min_d[selected] <- -Inf
  }
  selected
}
