# C1_1_fig_planes.R
# Creates 3D plane intersection figures for Quarto (HTML + PDF)

# Load libraries
library(plotly)
library(rgl)

# Output folder
fig_dir <- "figures"
if (!dir.exists(fig_dir)) dir.create(fig_dir)

# Grid for plotly surfaces
x <- seq(-5, 5, length.out = 30)
y <- seq(-5, 5, length.out = 30)
grid <- expand.grid(x = x, y = y)

# Helper: Plotly interactive plots

plot_planes <- function(type = c("unique", "none", "infinite")) {
    type <- match.arg(type)
    
    if (type == "unique") {
        grid$z1 <- with(grid, x + y)
        grid$z2 <- with(grid, 2*x - y)
        grid$z3 <- with(grid, -x + 2*y)
    } else if (type == "none") {
        grid$z1 <- with(grid, x + y)
        grid$z2 <- with(grid, 2*x - y)
        grid$z3 <- with(grid, 2*x - y + 3)  # shifted plane
    } else { # infinite
        grid$z1 <- with(grid, x + y)
        grid$z2 <- with(grid, 2*x - y)
        grid$z3 <- with(grid, x + y)  # duplicate plane
    }
    
    fig <- plot_ly(showscale = FALSE) %>%
        add_surface(x=~x, y=~y, z=matrix(grid$z1,30,30), opacity=0.5, colorscale="Blues") %>%
        add_surface(x=~x, y=~y, z=matrix(grid$z2,30,30), opacity=0.5, colorscale="Reds") %>%
        add_surface(x=~x, y=~y, z=matrix(grid$z3,30,30), opacity=0.5, colorscale="Greens")
    fig
}


# Helper: rgl static PNGs

save_plane_png <- function(type = c("unique", "none", "infinite")) {
    type <- match.arg(type)
    pngfile <- file.path(fig_dir, paste0("planes_1_", type, ".png"))
    x1 <- c(-3,3); y1 <- c(-3,3); z1 <- c(-3,3)
    open3d(silent = TRUE)
    par3d(windowRect = c(0,100,500,600))
    view3d(theta = 0, phi = -75, zoom = .6)
    if (type == "unique") {
        plot3d(x=x1, y=y1, z=z1, type = "n")
        planes3d(1, 1, -1, 0, alpha=0.5, col="blue")
        planes3d(2, -1, -1, 0, alpha=0.5, col="red")
        planes3d(-1, 2, -1, 0, alpha=0.5, col="green")
    } else if (type == "none") {
        plot3d(x=x1, y=y1, z=z1, type = "n")
        planes3d(1, 1, -1, 0, alpha=0.5, col="blue")
        planes3d(2, -1, -1, 0, alpha=0.5, col="red")
        planes3d(2, -1, -1, -3, alpha=0.5, col="green") # shifted
    } else { # infinite
        plot3d(x=x1, y=y1, z=z1, type = "n")
        planes3d(1, 1, -1, 0, alpha=0.5, col="blue")
        planes3d(2, -1, -1, 0, alpha=0.5, col="red")
        planes3d(1, 1, -1, 0, alpha=0.5, col="green") # duplicate
    }
    rgl.snapshot(pngfile)
    close3d()
}

# Pre-generate static images (only once, or if missing)
for (case in c("unique", "none", "infinite")) {
    f <- file.path(fig_dir, paste0("planes_1_", case, ".png"))
    if (!file.exists(f)) save_plane_png(case)
}

