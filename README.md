# ggpointillist

**Experimental.** This package is an early mockup. The interface, defaults, and look may change or disappear without notice, and it is not on CRAN.

ggpointillist paints the filled areas of a ggplot2 chart as fields of small, optically mixed dots, in the manner of the pointillist painters. It is inspired by Kieran Healy's [ggwatercolor](https://kjhealy.github.io/ggwatercolor/).

## Usage

Swap the geom name and nothing else: `geom_bar()` becomes `geom_bar_pointillist()`. Aesthetics, stats, and positions behave as in ggplot2.

```r
library(ggplot2)
library(ggpointillist)

ggplot(mpg, aes(class, fill = class)) +
  geom_bar_pointillist(seed = 343) +
  theme_canvas() +
  theme(legend.position = "none")
```

Available geoms: `geom_col_pointillist()`, `geom_bar_pointillist()`, `geom_histogram_pointillist()`, `geom_tile_pointillist()`, `geom_area_pointillist()`, `geom_density_pointillist()`, and `geom_polygon_pointillist()`.

## How it works

Dots are placed when the graphics device draws the plot, on a jittered hexagonal lattice sized in millimetres, so the texture is the same at any figure size and PDF output keeps vector circles. Each dot's colour wanders around the fill in OKLCh space, and a small share of dots take the complementary hue.

| Argument | Default | Meaning |
|---|---|---|
| `dot_size` | 0.8 | Typical dot diameter, mm |
| `spread` | 1 | How far dot colours wander from the fill |
| `complement` | 0.06 | Share of dots in the complementary hue |
| `edge` | 1 | Width of the soft zone at shape edges, mm |
| `seed` | `NULL` | Random seed; drawn at layer creation if not given |

## Known limitations

- Polygon holes are ignored.
- Heatmaps look weak: each tile is stippled separately.
- Large numbers of polygons render slowly.
- No sf support yet.
