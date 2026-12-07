# ggproto objects ----

draw_rects <- function(self, data, panel_params, coord, paint) {
  polys <- rects_to_polygons(data)
  munched <- ggplot2::coord_munch(coord, polys, panel_params, is_closed = TRUE)
  pointillist_grob(as_polys(munched, munched$poly_id), paint)
}

draw_ribbons <- function(self, data, panel_params, coord, paint, flipped_aes = FALSE) {
  polys <- ribbons_to_polygons(data, flipped_aes)
  munched <- ggplot2::coord_munch(coord, polys, panel_params, is_closed = TRUE)
  pointillist_grob(as_polys(munched, munched$poly_id), paint)
}

draw_polygons <- function(self, data, panel_params, coord, paint) {
  munched <- ggplot2::coord_munch(coord, data, panel_params, is_closed = TRUE)
  pointillist_grob(as_polys(munched, munched$group), paint)
}

#' Legend key drawn as a small patch of dots
#'
#' @inheritParams ggplot2::draw_key_rect
#' @export
draw_key_pointillist <- function(data, params, size) {
  patch <- list(
    x = c(0.05, 0.95, 0.95, 0.05),
    y = c(0.95, 0.95, 0.05, 0.05),
    fill = data$fill %||% "grey35",
    alpha = data$alpha %||% NA
  )
  pointillist_grob(list(patch), params$paint)
}

#' @rdname ggpointillist-ggproto
#' @format NULL
#' @usage NULL
#' @export
GeomColPointillist <- ggplot2::ggproto("GeomColPointillist", ggplot2::GeomCol,
  draw_panel = draw_rects,
  draw_key = draw_key_pointillist
)

#' @rdname ggpointillist-ggproto
#' @format NULL
#' @usage NULL
#' @export
GeomTilePointillist <- ggplot2::ggproto("GeomTilePointillist", ggplot2::GeomTile,
  draw_panel = draw_rects,
  draw_key = draw_key_pointillist
)

#' @rdname ggpointillist-ggproto
#' @format NULL
#' @usage NULL
#' @export
GeomAreaPointillist <- ggplot2::ggproto("GeomAreaPointillist", ggplot2::GeomArea,
  draw_panel = draw_ribbons,
  draw_key = draw_key_pointillist
)

#' @rdname ggpointillist-ggproto
#' @format NULL
#' @usage NULL
#' @export
GeomPolygonPointillist <- ggplot2::ggproto("GeomPolygonPointillist", ggplot2::GeomPolygon,
  draw_panel = draw_polygons,
  draw_key = draw_key_pointillist
)

#' ggproto classes for ggpointillist
#'
#' @name ggpointillist-ggproto
#' @keywords internal
NULL

# Layer constructors ----

#' Pointillist versions of the filled ggplot2 geoms
#'
#' Each geom accepts the same aesthetics as its ggplot2 counterpart and paints the fill as a field of small dots. Dot positions and colours are computed when the plot is drawn, so sizes are physical lengths on the page and the look is the same at any panel size. The fill colour is the average the eye sees; individual dots wander around it in hue, chroma, and lightness.
#'
#' @inheritParams ggplot2::geom_col
#' @param stat The statistical transformation to use on the data, as a string naming a ggplot2 stat (e.g. `"count"`, `"bin"`, `"density"`).
#' @param dot_size Typical dot diameter in mm.
#' @param spread How far dot colours wander from the fill: 0 paints every dot the fill colour, 1 is the default divisionist mix, 2 is loud.
#' @param complement Share of dots painted in the complementary hue.
#' @param edge Width in mm of the soft zone at each shape's edge, where dots thin out.
#' @param seed Random seed for dot placement and colour. If `NULL`, one is drawn when the layer is created.
#' @name geom_pointillist
NULL

pointillist_layer <- function(geom, stat, mapping, data, position, show.legend, inherit.aes, paint, params) {
  ggplot2::layer(
    geom = geom,
    stat = stat,
    mapping = mapping,
    data = data,
    position = position,
    show.legend = show.legend,
    inherit.aes = inherit.aes,
    params = c(list(paint = paint), params)
  )
}

#' @rdname geom_pointillist
#' @export
geom_col_pointillist <- function(mapping = NULL, data = NULL, position = "stack", ..., dot_size = 0.8, spread = 1, complement = 0.06, edge = 1, seed = NULL, na.rm = FALSE, show.legend = NA, inherit.aes = TRUE) {
  pointillist_layer(GeomColPointillist, "identity", mapping, data, position, show.legend, inherit.aes,
    paint = paint_params(dot_size, spread, complement, edge, seed),
    params = list(na.rm = na.rm, ...)
  )
}

#' @rdname geom_pointillist
#' @export
geom_bar_pointillist <- function(mapping = NULL, data = NULL, stat = "count", position = "stack", ..., dot_size = 0.8, spread = 1, complement = 0.06, edge = 1, seed = NULL, na.rm = FALSE, show.legend = NA, inherit.aes = TRUE) {
  pointillist_layer(GeomColPointillist, stat, mapping, data, position, show.legend, inherit.aes,
    paint = paint_params(dot_size, spread, complement, edge, seed),
    params = list(na.rm = na.rm, ...)
  )
}

#' @rdname geom_pointillist
#' @export
geom_histogram_pointillist <- function(mapping = NULL, data = NULL, stat = "bin", position = "stack", ..., dot_size = 0.8, spread = 1, complement = 0.06, edge = 1, seed = NULL, na.rm = FALSE, show.legend = NA, inherit.aes = TRUE) {
  pointillist_layer(GeomColPointillist, stat, mapping, data, position, show.legend, inherit.aes,
    paint = paint_params(dot_size, spread, complement, edge, seed),
    params = list(na.rm = na.rm, ...)
  )
}

#' @rdname geom_pointillist
#' @export
geom_tile_pointillist <- function(mapping = NULL, data = NULL, stat = "identity", position = "identity", ..., dot_size = 0.8, spread = 1, complement = 0.06, edge = 1, seed = NULL, na.rm = FALSE, show.legend = NA, inherit.aes = TRUE) {
  pointillist_layer(GeomTilePointillist, stat, mapping, data, position, show.legend, inherit.aes,
    paint = paint_params(dot_size, spread, complement, edge, seed),
    params = list(na.rm = na.rm, ...)
  )
}

#' @rdname geom_pointillist
#' @export
geom_area_pointillist <- function(mapping = NULL, data = NULL, stat = "align", position = "stack", ..., dot_size = 0.8, spread = 1, complement = 0.06, edge = 1, seed = NULL, na.rm = FALSE, orientation = NA, show.legend = NA, inherit.aes = TRUE) {
  pointillist_layer(GeomAreaPointillist, stat, mapping, data, position, show.legend, inherit.aes,
    paint = paint_params(dot_size, spread, complement, edge, seed),
    params = list(na.rm = na.rm, orientation = orientation, ...)
  )
}

#' @rdname geom_pointillist
#' @export
geom_density_pointillist <- function(mapping = NULL, data = NULL, stat = "density", position = "identity", ..., dot_size = 0.8, spread = 1, complement = 0.06, edge = 1, seed = NULL, na.rm = FALSE, orientation = NA, show.legend = NA, inherit.aes = TRUE) {
  pointillist_layer(GeomAreaPointillist, stat, mapping, data, position, show.legend, inherit.aes,
    paint = paint_params(dot_size, spread, complement, edge, seed),
    params = list(na.rm = na.rm, orientation = orientation, ...)
  )
}

#' @rdname geom_pointillist
#' @export
geom_polygon_pointillist <- function(mapping = NULL, data = NULL, stat = "identity", position = "identity", ..., dot_size = 0.8, spread = 1, complement = 0.06, edge = 1, seed = NULL, na.rm = FALSE, show.legend = NA, inherit.aes = TRUE) {
  pointillist_layer(GeomPolygonPointillist, stat, mapping, data, position, show.legend, inherit.aes,
    paint = paint_params(dot_size, spread, complement, edge, seed),
    params = list(na.rm = na.rm, ...)
  )
}

# Theme ----

#' A plain canvas theme
#'
#' @param base_size Base font size in points.
#' @param canvas Background colour.
#' @export
theme_canvas <- function(base_size = 11, canvas = "#F4EFE4") {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      plot.background = ggplot2::element_rect(fill = canvas, colour = NA),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(colour = "#E3DBCB", linewidth = 0.3)
    )
}

`%||%` <- function(x, y) if (is.null(x)) y else x
