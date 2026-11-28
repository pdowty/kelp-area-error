# Must be set BEFORE loading rgl so it does not fail trying to open an X11/OpenGL window
options(rgl.useNULL = TRUE)
library(rgl)

set.seed(42)
# Example data: vertical measurements (y) at specific x positions
df <- rbind(
  data.frame(x_pos = 1, y = rnorm(120, mean = 4, sd = 1.2)),
  data.frame(x_pos = 2, y = rnorm(150, mean = 6, sd = 1.5)),
  data.frame(x_pos = 4, y = rnorm(100, mean = 5, sd = 0.9))
)

breaks <- seq(0, 11, by = 1)
x_thickness <- 0.35

open3d()
clear3d()

for (xp in unique(df$x_pos)) {
  sub_y <- df$y[df$x_pos == xp]
  h <- hist(sub_y, breaks = breaks, plot = FALSE)
  
  for (i in seq_along(h$counts)) {
    cnt <- h$counts[i]
    if (cnt > 0) {
      y0 <- h$breaks[i]
      y1 <- h$breaks[i + 1]
      y_mid <- (y0 + y1) / 2
      y_len <- (y1 - y0) * 0.92 # small gap between vertical bins
      
      # Extrude from z = 0 to z = cnt
      z_mid <- cnt / 2
      
      box <- cube3d() |>
        scale3d(x_thickness / 2, y_len / 2, cnt / 2) |>
        translate3d(xp, y_mid, z_mid)
      
      shade3d(box, col = "steelblue", alpha = 0.9)
      wire3d(box, col = "gray20", lwd = 0.8)
    }
  }
}

axes3d(edges = "bbox")
title3d(xlab = "X Position", ylab = "Y Value (Vertical Bins)", zlab = "Frequency (Z)")

# Make x,y,z axes equal in visual box size. Adjust e.g. c(1.5,1.5,1) as needed.
aspect3d(2,2,1)

# Render interactively via WebGL (works in RStudio Viewer and browsers on macOS & Windows)
rglwidget()



