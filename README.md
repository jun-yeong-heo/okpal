# okpal

OKLAB/OKLCH-based perceptual color interpolation and colorblind-safe palettes for R.

Built on [farver](https://github.com/thomasp85/farver) (color space conversion) and [colorspace](https://colorspace.R-Forge.R-project.org/) (CVD simulation).

## Why?

Standard RGB interpolation produces muddy, desaturated mid-tones when blending between two colours. This happens because RGB is not perceptually uniform — equal numeric steps don't correspond to equal visual steps. OKLAB (Björn Ottosson, 2020) solves this by providing a colour space where Euclidean distance closely tracks human perception.

## Installation

```r
# install.packages("devtools")
devtools::install_github("jun-yeong-heo/okpal")
```

## Quick start

```r
library(okpal)
library(ggplot2)

# Palettes are plain hex vectors; inputs can be hex strings or R colour names
okpal_seq("#1B0A55", "#FDE725", n = 10)
okpal_div("#2166AC", "#F7F7F7", "#B2182B", n = 11)

# Sequential scale
ggplot(faithfuld, aes(waiting, eruptions, fill = density)) +
  geom_tile() +
  scale_fill_oklab(low = "#1B0A55", high = "#FDE725")

# Diverging scale: `mid` stays at `midpoint`, even for asymmetric data
df <- data.frame(x = 1:9, value = -2:6)
ggplot(df, aes(x, 1, fill = value)) +
  geom_tile() +
  scale_fill_oklab_div(midpoint = 0)

# Colorblind-safe discrete scale
ggplot(mpg, aes(displ, hwy, colour = class)) +
  geom_point() +
  scale_colour_cb()

# Preview any palette, including how it looks under CVD
pal <- cb_safe_palette(8)
colorspace::swatchplot(pal, cvd = TRUE)
```

## OKLAB vs OKLCH interpolation

Palette functions and continuous scales take a `space` argument:

- **`"oklab"`** (default) interpolates in Cartesian coordinates (L, a, b), a straight line through the colour space. Best within a similar hue family. It can lose chroma when blending distant hues, because the line may pass near the neutral axis.
- **`"oklch"`** interpolates in polar coordinates (lightness, chroma, hue), with hue following the shortest arc. Best for blending distant hues (e.g. red → blue) with vivid mid-tones. Colours outside the sRGB gamut are mapped back by reducing chroma, which preserves lightness and hue.

```r
colorspace::swatchplot(
  OKLAB = okpal_seq("#FF0000", "#0000FF", n = 15, space = "oklab"),
  OKLCH = okpal_seq("#FF0000", "#0000FF", n = 15, space = "oklch")
)
```

## Colorblind-safe palettes

```r
# 8 colours, distinguishable under normal vision, deuteranopia and protanopia
pal <- cb_safe_palette(8)

# Also protect against tritanopia
cb_safe_palette(5, cvd = c("deutan", "protan", "tritan"))

# Extend an existing palette with colours that stay distinct from it
brand <- c("#D55E00", "#0072B2")
c(brand, cb_safe_palette(3, avoid = brand))

# Diagnose any palette: pairwise OKLAB distances per vision type
cb_check(c("#FF0000", "#00FF00", "#0000FF"))
```

`cb_safe_palette()` starts from a single ring of fixed lightness and chroma, and widens the search (up to `L_tol` and `C_tol`) only when `n` colours don't fit. Set `L_tol = 0, C_tol = 0` to stay on the single ring. If the request still cannot be met, it warns and returns the colours it could place.

`cb_check()` considers all three CVD types by default, while `cb_safe_palette()` protects against deutan and protan. Pass the same `cvd` to both when comparing.

## Using with heatmaps

Palettes work directly with heatmap packages:

```r
mat <- matrix(rnorm(200), 20, 10)

# pheatmap
pheatmap::pheatmap(mat, color = okpal_seq("#1B0A55", "#FDE725"))

# ComplexHeatmap
col_fn <- circlize::colorRamp2(seq(-3, 3, length.out = 256), okpal_div("#2166AC", "#F7F7F7", "#B2182B"))
ComplexHeatmap::Heatmap(mat, col = col_fn)
```

## Function reference

| Function | Description |
|---|---|
| `okpal_seq()` | Sequential palette |
| `okpal_div()` | Diverging palette |
| `okpal_multi()` | Palette through any number of anchor colours |
| `oklch_qualitative()` | Qualitative palette with evenly spaced hues |
| `cb_safe_palette()` | Generate a colorblind-safe palette, optionally distant from existing colours |
| `cb_check()` | Diagnose the colorblind safety of a palette |
| `scale_colour_oklab()` / `scale_fill_oklab()` | ggplot2 continuous sequential scale |
| `scale_colour_oklab_div()` / `scale_fill_oklab_div()` | ggplot2 continuous diverging scale with `midpoint` |
| `scale_colour_oklch_d()` / `scale_fill_oklch_d()` | ggplot2 discrete scale with evenly spaced hues |
| `scale_colour_cb()` / `scale_fill_cb()` | ggplot2 discrete colorblind-safe scale |

Each `scale_colour_*()` function also has a `scale_color_*()` alias.

## Dependencies

- [farver](https://cran.r-project.org/package=farver) (>= 2.1.0) — OKLAB/OKLCH conversion
- [colorspace](https://cran.r-project.org/package=colorspace) — CVD simulation
- [ggplot2](https://cran.r-project.org/package=ggplot2) (>= 3.5.0) — scale functions
- [scales](https://cran.r-project.org/package=scales) — midpoint rescaling

## License

MIT
