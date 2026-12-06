# Paint parameters ----

paint_params <- function(dot_size, spread, complement, edge, seed) {
  list(
    dot_size = dot_size,
    spread = spread,
    complement = complement,
    edge = edge,
    seed = seed %||% sample.int(.Machine$integer.max, 1)
  )
}

# Dot placement ----

# Hexagonal lattice with jitter: even coverage without visible rows.
lattice_points <- function(px, py, spacing) {
  gx <- seq(min(px) - spacing, max(px) + spacing, by = spacing)
  gy <- seq(min(py) - spacing, max(py) + spacing, by = spacing * sqrt(3) / 2)
  row <- rep(seq_along(gy), each = length(gx))
  n <- length(row)
  list(
    x = rep(gx, times = length(gy)) + (row %% 2) * spacing / 2 + stats::runif(n, -0.35, 0.35) * spacing,
    y = rep(gy, each = length(gx)) + stats::runif(n, -0.35, 0.35) * spacing
  )
}

# Even-odd containment and distance to the boundary, one pass over the edges.
inside_and_depth <- function(x, y, px, py) {
  n_edge <- length(px)
  inside <- logical(length(x))
  depth <- rep(Inf, length(x))
  for (i in seq_len(n_edge)) {
    j <- if (i == n_edge) 1 else i + 1
    x1 <- px[i]
    y1 <- py[i]
    dx <- px[j] - x1
    dy <- py[j] - y1
    crosses <- ((y1 > y) != (py[j] > y)) & (x < dx * (y - y1) / dy + x1)
    inside <- xor(inside, crosses)
    len2 <- dx^2 + dy^2
    t <- if (len2 > 0) pmin(1, pmax(0, ((x - x1) * dx + (y - y1) * dy) / len2)) else 0
    depth <- pmin(depth, sqrt((x - x1 - t * dx)^2 + (y - y1 - t * dy)^2))
  }
  list(inside = inside, depth = depth)
}

# Dot colour ----

# Each dot is a nearby hue around the fill in OKLCh; a few take the complement.
dot_colours <- function(fill, alpha, n, spread, complement) {
  base <- farver::convert_colour(t(grDevices::col2rgb(fill)), "rgb", "oklch")
  l <- base[1, 1] + stats::rnorm(n, 0, 0.07 * spread)
  c <- base[1, 2] * exp(stats::rnorm(n, 0, 0.3 * spread))
  h <- replace(base[1, 3], is.na(base[1, 3]), 0) + stats::rnorm(n, 0, 22 * spread)
  flip <- stats::runif(n) < complement
  h[flip] <- h[flip] + 180
  c[flip] <- c[flip] * 0.8
  lch <- cbind(pmin(1, pmax(0, l)), pmax(0, c), h %% 360)
  farver::encode_colour(lch, alpha = if (is.na(alpha)) NULL else alpha, from = "oklch")
}

# One polygon, in mm ----

paint_polygon <- function(px, py, fill, alpha, paint) {
  if (is.na(fill) || length(px) < 3) {
    return(NULL)
  }
  pts <- lattice_points(px, py, spacing = paint$dot_size * 0.8)
  hit <- inside_and_depth(pts$x, pts$y, px, py)
  keep_prob <- pmin(1, 0.3 + 0.7 * hit$depth / paint$edge)
  keep <- hit$inside & stats::runif(length(pts$x)) < keep_prob
  n <- sum(keep)
  if (n == 0) {
    return(NULL)
  }
  order <- sample.int(n)
  tibble::tibble(
    x = pts$x[keep][order],
    y = pts$y[keep][order],
    r = paint$dot_size / 2 * exp(stats::rnorm(n, 0, 0.2)),
    colour = dot_colours(fill, alpha, n, paint$spread, paint$complement)
  )
}

# Grob ----

# polys: list of list(x, y, fill, alpha) with x and y in npc.
pointillist_grob <- function(polys, paint, name = NULL) {
  grid::gTree(polys = polys, paint = paint, name = name, cl = "pointillist_grob")
}

#' @exportS3Method grid::makeContent
makeContent.pointillist_grob <- function(x) {
  w <- grid::convertWidth(grid::unit(1, "npc"), "mm", valueOnly = TRUE)
  h <- grid::convertHeight(grid::unit(1, "npc"), "mm", valueOnly = TRUE)
  dots <- withr::with_seed(x$paint$seed, {
    x$polys |>
      purrr::map(\(p) paint_polygon(p$x * w, p$y * h, p$fill, p$alpha, x$paint)) |>
      purrr::list_rbind()
  })
  if (nrow(dots) == 0) {
    return(grid::setChildren(x, grid::gList()))
  }
  circles <- grid::circleGrob(
    x = grid::unit(dots$x, "mm"),
    y = grid::unit(dots$y, "mm"),
    r = grid::unit(dots$r, "mm"),
    gp = grid::gpar(fill = dots$colour, col = NA)
  )
  grid::setChildren(x, grid::gList(circles))
}

# Data to polygons ----

# Munched panel data (one polygon per poly_id) to the list the grob wants.
as_polys <- function(munched, id) {
  munched |>
    split(id) |>
    purrr::map(\(d) list(x = d$x, y = d$y, fill = d$fill[1], alpha = d$alpha[1])) |>
    unname()
}

rects_to_polygons <- function(data) {
  n <- nrow(data)
  tibble::tibble(
    x = as.vector(rbind(data$xmin, data$xmax, data$xmax, data$xmin)),
    y = as.vector(rbind(data$ymax, data$ymax, data$ymin, data$ymin)),
    fill = rep(data$fill, each = 4),
    alpha = rep(data$alpha, each = 4),
    poly_id = rep(seq_len(n), each = 4)
  )
}

ribbons_to_polygons <- function(data, flipped_aes) {
  data <- ggplot2::flip_data(data, flipped_aes)
  polys <- data |>
    split(data$group) |>
    purrr::imap(\(d, g) {
      d <- d[order(d$x), ]
      tibble::tibble(
        x = c(d$x, rev(d$x)),
        y = c(d$ymax, rev(d$ymin)),
        fill = d$fill[1],
        alpha = d$alpha[1],
        poly_id = g
      )
    }) |>
    purrr::list_rbind()
  ggplot2::flip_data(polys, flipped_aes)
}
