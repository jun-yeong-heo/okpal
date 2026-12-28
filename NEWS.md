# okpal 0.3.0

okpal now focuses on three things: OKLAB/OKLCH palettes, colorblind-safe
palettes, and ggplot2 scales.

## Breaking changes

* Palette functions are consolidated, with the interpolation space now
  chosen by a `space` argument:

  | Removed | Use instead |
  |---|---|
  | `oklab_seq()`, `oklch_seq()` | `okpal_seq(space = )` |
  | `oklab_div()`, `oklch_div()` | `okpal_div(space = )` |
  | `oklab_multi()` | `okpal_multi()` |
  | `cb_safe_palette_relaxed()` | `cb_safe_palette()` |
  | `cb_contrast()`, `cb_contrast_relaxed()` | `cb_safe_palette(avoid = )` |
  | `okpal_contrast()`, `okpal_contrast_relaxed()` | `cb_safe_palette(avoid = , cvd = NULL)` |
  | `plot_palette()` | `colorspace::swatchplot()` |
  | `pheatmap_oklab()`, `pheatmap_oklab_div()` | `okpal_seq()`, `okpal_div()` |
  | `cheatmap_oklab()`, `cheatmap_oklab_div()` | `circlize::colorRamp2()` with an okpal palette |

* `okpal_from()`, `cb_from()`, `cb_adjust()` and `cb_safe_nearest()` are
  removed without a direct replacement.
* `cb_safe_palette()` now widens its lightness/chroma search by default
  when `n` colours do not fit on a single ring, and returns different
  colours than before. Use `L_tol = 0, C_tol = 0` to stay on the ring.
* `scale_*_oklab_div()` now centres `mid` on `midpoint = 0` by default.
  Use `midpoint = NULL` for the previous behaviour.
* `cb_check()` now includes normal vision in `min_dist` and `safe`.

## New features

* `scale_colour_cb()`, `scale_color_cb()` and `scale_fill_cb()` are
  discrete ggplot2 scales backed by `cb_safe_palette()`.
* `scale_*_oklab_div()` gains `midpoint`, which keeps `mid` at a given
  data value even when the data are asymmetric.
* `cb_safe_palette()` gains `avoid`, to extend an existing palette, and
  `cvd`, to choose which CVD types to protect against. It now also
  enforces `min_dist` under normal vision.
* `cb_check()` gains a `cvd` argument and a `dist_normal` column.
* OKLCH colours outside the sRGB gamut are now mapped back by reducing
  chroma, preserving lightness and hue instead of clipping RGB channels.
* Colour arguments accept R colour names and `#RRGGBBAA` strings (alpha
  is dropped) as well as `#RRGGBB`.

## Bug fixes

* Diverging and multi-anchor palettes are now sampled evenly along the
  whole anchor path. Diverging palettes are symmetric, odd `n` places
  `mid` exactly at the centre, and the last anchor is no longer lost for
  small `n` (e.g. `n = 3`).
* Discrete scales no longer use the `scale_name` argument deprecated in
  ggplot2 3.5.0.
* `n` and other numeric arguments are now validated with clear errors.

## Performance and dependencies

* The greedy colour search is vectorised, replacing nested R loops.
* `scales` is a new import and `graphics` is no longer needed. The
  suggested packages `pheatmap`, `ComplexHeatmap`, `circlize` and
  `patchwork` are dropped.

# okpal 0.2.0

## Bug fixes

* `interp_multi()` (and therefore `oklab_div()`, `oklch_div()`,
  `oklab_multi()`) now returns exactly `n` colours instead of `n + 1`
  for palettes built from three or more anchors.
* `cb_safe_nearest()`'s internal safety check no longer always returns
  `TRUE`. The function now actually searches for a safer hue.
* `interp_oklch()` no longer sweeps through an unrelated hue arc when
  one endpoint is achromatic (e.g. grey → red); it now inherits the
  chromatic endpoint's hue.

## New functions

* `cb_safe_palette_relaxed()`, `cb_contrast_relaxed()`,
  `okpal_contrast_relaxed()` widen the OKLCH search progressively
  along lightness and chroma when the single-ring strict variants
  cannot place `n` colours. With `L_tol = 0`, `C_tol = 0` they are
  identical to the strict variants (backward compatible).

## Behaviour changes

* All exported functions that take hex colour input now validate the
  input via an internal helper and raise a clear error on malformed
  hex strings instead of silently propagating a `farver` error.
* The `space` argument of `scale_*_oklab*()`, `pheatmap_oklab*()`,
  `cheatmap_oklab*()`, `okpal_from()`, and `cb_from()` is now
  validated with `match.arg()`. Invalid values raise an explicit
  error rather than silently falling back to `"oklab"`.
* `cb_check()` no longer accumulates rows via `rbind()` inside a
  loop; the result is otherwise identical.
* `cb_adjust()` now tries both ±hue directions when nudging a
  problematic colour, reducing oscillation.

## Documentation and infrastructure

* `okpal_contrast()`, `cb_contrast()`, and `cb_safe_palette()` now
  document the geometric limitation that prevents them from filling
  large `n` when the input is already spread evenly across a single
  L/C ring, and cross-reference the `*_relaxed` variants.
* `DESCRIPTION` Imports is cleaned up: `grDevices` removed (unused),
  `graphics` and `stats` added (used by `plot.R` and
  `generators.R`).
* GitHub Actions `R-CMD-check` workflow added.
* README gains a "When the strict ring is full" subsection
  illustrating the strict / relaxed trade-off.

# okpal 0.1.0

* Initial release.
