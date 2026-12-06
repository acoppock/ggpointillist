# Setup ----

devtools::load_all(".")
library(ggplot2)

out_dir <- commandArgs(trailingOnly = TRUE)[1]

palette <- c("#2E5E8C", "#D9822B", "#5E8C3A", "#B23A48", "#7A5195", "#E1B12C", "#3A8C8C")

save_plot <- function(plot, name) {
  ggsave(file.path(out_dir, paste0(name, ".png")), plot, width = 7, height = 4.5, dpi = 200, device = ragg::agg_png)
}

# Bar chart ----

gg_df <- mpg
p_bar <- ggplot(gg_df, aes(class, fill = class)) +
  geom_bar_pointillist(seed = 343) +
  scale_fill_manual(values = palette) +
  labs(x = NULL, y = "Cars") +
  theme_canvas() +
  theme(legend.position = "none")
save_plot(p_bar, "bar")

# Stacked area with legend ----

gg_df <- economics_long |>
  subset(variable %in% c("psavert", "uempmed", "unemploy")) |>
  transform(value = value01)
p_area <- ggplot(gg_df, aes(date, value, fill = variable)) +
  geom_area_pointillist(seed = 343) +
  scale_fill_manual(values = palette[c(1, 2, 4)]) +
  labs(x = NULL, y = "Rescaled value", fill = NULL) +
  theme_canvas()
save_plot(p_area, "area")

# Overlapping densities ----

gg_df <- iris
p_density <- ggplot(gg_df, aes(Sepal.Length, fill = Species)) +
  geom_density_pointillist(seed = 343, alpha = 0.8) +
  annotate("text", x = c(5.0, 5.9, 6.6), y = c(1.32, 0.86, 0.72), label = levels(iris$Species)) +
  scale_fill_manual(values = palette[c(3, 5, 6)]) +
  labs(x = "Sepal length", y = "Density") +
  theme_canvas() +
  theme(legend.position = "none")
save_plot(p_density, "density")

# Heatmap ----

gg_df <- faithfuld
p_tile <- ggplot(gg_df, aes(waiting, eruptions, fill = density)) +
  geom_tile_pointillist(seed = 343, dot_size = 1, edge = 0.1) +
  scale_fill_gradient(low = "#F2D58A", high = "#23406B") +
  theme_canvas() +
  theme(legend.position = "none")
save_plot(p_tile, "tile")
