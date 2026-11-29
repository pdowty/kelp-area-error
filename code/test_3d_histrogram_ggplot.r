library(ggplot2)
library(dplyr)

set.seed(42)
df <- rbind(
  data.frame(x_pos = 1, y = rnorm(120, mean = 4, sd = 1.2)),
  data.frame(x_pos = 2, y = rnorm(150, mean = 6, sd = 1.5)),
  data.frame(x_pos = 4, y = rnorm(100, mean = 5, sd = 0.9))
)

breaks <- seq(0, 11, by = 1)
x_half <- 0.16 # half-width of each vertical histogram bar along X

# Oblique projection offsets per 1 unit of Z (count)
# Positive x_shift and positive y_shift push larger Z values up-and-right for depth
dx_per_z <- 0.035
dy_per_z <- 0.025

# Build polygon vertices for every non-empty bin
polys <- list()
idx <- 1L

for (xp in unique(df$x_pos)) {
  sub_y <- df$y[df$x_pos == xp]
  h <- hist(sub_y, breaks = breaks, plot = FALSE)
  
  for (i in seq_along(h$counts)) {
    cnt <- h$counts[i]
    if (cnt > 0) {
      y0 <- h$breaks[i] + 0.05
      y1 <- h$breaks[i + 1] - 0.05
      x0 <- xp - x_half
      x1 <- xp + x_half
      
      # Front face at z = 0 (4 corners)
      fx <- c(x0, x1, x1, x0)
      fy <- c(y0, y0, y1, y1)
      
      # Back/extruded face at z = cnt (shifted by Z * projection offset)
      ox <- cnt * dx_per_z
      oy <- cnt * dy_per_z
      bx <- fx + ox
      by <- fy + oy
      
      # Combine into a closed front/back/side outline or draw visible faces
      # Here we draw the top face and right/extruded side face for clear 3D depth
      top_df <- data.frame(
        poly_id = paste0(xp, "_", i, "_top"),
        x_pos = factor(xp),
        y_mid = (y0 + y1) / 2,
        cnt = cnt,
        x = c(fx[3], fx[4], bx[4], bx[3]),
        y = c(fy[3], fy[4], by[4], by[3]),
        face = "top"
      )
      
      side_df <- data.frame(
        poly_id = paste0(xp, "_", i, "_side"),
        x_pos = factor(xp),
        y_mid = (y0 + y1) / 2,
        cnt = cnt,
        x = c(fx[2], fx[3], bx[3], bx[2]),
        y = c(fy[2], fy[3], by[3], by[2]),
        face = "side"
      )
      
      front_df <- data.frame(
        poly_id = paste0(xp, "_", i, "_front"),
        x_pos = factor(xp),
        y_mid = (y0 + y1) / 2,
        cnt = cnt,
        x = fx,
        y = fy,
        face = "front"
      )
      
      polys[[idx]] <- rbind(front_df, top_df, side_df)
      idx <- idx + 1L
    }
  }
}

plot_df <- bind_rows(polys)

# Sort back-to-front by x_pos and y_mid so closer bars overlap cleanly
plot_df <- plot_df %>%
  arrange(desc(as.numeric(as.character(x_pos))), y_mid)

p <- ggplot(plot_df, aes(x = x, y = y, group = poly_id)) +
  geom_polygon(
    aes(fill = x_pos, alpha = face),
    color = "gray20",
    linewidth = 0.35
  ) +
  scale_alpha_manual(
    values = c(front = 0.95, top = 0.75, side = 0.60),
    guide = "none"
  ) +
  scale_x_continuous(breaks = unique(df$x_pos)) +
  labs(
    x = "X Position",
    y = "Y Value (Vertical Bins)",
    fill = "X Group",
    caption = "Z extrusion (frequency) projected diagonally along X and Y"
  ) +
  theme_minimal()