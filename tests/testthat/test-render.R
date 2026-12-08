render <- function(plot) {
  withr::local_pdf(NULL)
  grid::grid.force(ggplot2::ggplotGrob(plot), draw = FALSE)
}

dot_count <- function(grob) {
  if (inherits(grob, "pointillist_grob")) {
    return(sum(purrr::map_int(grob$children, \(child) length(child$x))))
  }
  sum(purrr::map_int(c(grob$children, grob$grobs), dot_count))
}

dots <- function(grob) {
  if (inherits(grob, "pointillist_grob")) {
    return(purrr::map(unname(grob$children), \(child) list(as.numeric(child$x), as.numeric(child$y), child$gp$fill)))
  }
  purrr::map(c(grob$children, grob$grobs), dots) |> purrr::list_flatten() |> unname()
}

gg_df <- tibble::tibble(
  x = c(1, 2, 3, 1, 2, 3),
  y = c(2, 3, 1, 1, 2, 2),
  group = rep(c("a", "b"), each = 3)
)

layers <- list(
  col = ggplot2::ggplot(gg_df, ggplot2::aes(x, y, fill = group)) + geom_col_pointillist(seed = 343),
  bar = ggplot2::ggplot(gg_df, ggplot2::aes(group, fill = group)) + geom_bar_pointillist(seed = 343),
  histogram = ggplot2::ggplot(gg_df, ggplot2::aes(y, fill = group)) + geom_histogram_pointillist(seed = 343, bins = 3),
  tile = ggplot2::ggplot(gg_df, ggplot2::aes(x, group, fill = y)) + geom_tile_pointillist(seed = 343),
  area = ggplot2::ggplot(gg_df, ggplot2::aes(x, y, fill = group)) + geom_area_pointillist(seed = 343),
  density = ggplot2::ggplot(gg_df, ggplot2::aes(y, fill = group)) + geom_density_pointillist(seed = 343),
  polygon = ggplot2::ggplot(gg_df, ggplot2::aes(x, y, fill = group)) + geom_polygon_pointillist(seed = 343)
)

test_that("every geom renders", {
  for (name in names(layers)) {
    expect_gt(dot_count(render(layers[[name]] + theme_canvas())), 100, label = name)
  }
})

test_that("a seed fixes the painting", {
  reseeded <- ggplot2::ggplot(gg_df, ggplot2::aes(x, y, fill = group)) + geom_col_pointillist(seed = 344)
  expect_identical(dots(render(layers$col)), dots(render(layers$col)))
  expect_false(identical(dots(render(layers$col)), dots(render(reseeded))))
})
