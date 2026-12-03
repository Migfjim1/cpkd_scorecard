library(terra)
library(tidyterra)
library(ggplot2)
library(ggnewscale)
library(sf)
library(tigris)

options(tigris_use_cache = TRUE)

# ---- Paths ----
dir  <- "/Users/mjimenez/Desktop/cpkd_scorecard/data/"
eta  <- rast(file.path(dir, "stopover_16264_fall_eta_masked.tif"))
core <- rast(file.path(dir, "stopover_KLOT_fall_core_habitat.tif"))
conn <- rast(file.path(dir, "stopover_KLOT_fall_connection_zones.tif"))

names(eta) <- "eta"; names(core) <- "core"; names(conn) <- "conn"

# Crop to the extent of actual (non-NA) data
eta <- trim(eta)

# ---- Match CRS/grid to the ETA raster ----
core <- project(core, eta, method = "near")
conn <- project(conn, eta, method = "near")

# Keep only "present" cells so the rest is transparent
core <- ifel(core > 0, 1, NA)
conn <- ifel(conn > 0, 1, NA)

# ---- Basemap: state lines + interstates/major roads ----
states <- states(cb = TRUE, progress_bar = FALSE) |> st_transform(crs(eta))
roads  <- primary_roads(progress_bar = FALSE) |> st_transform(crs(eta))

# Zoom extent from the trimmed ETA raster (with a little padding)
e   <- ext(eta)
pad <- 0.02 * max(e[2] - e[1], e[4] - e[3])
xlim <- c(e[1] - pad, e[2] + pad)
ylim <- c(e[3] - pad, e[4] + pad)

# ---- Alpha for connection zones (play with this) ----
conn_alpha <- 0.5

# ---- Map 0: Base map only ----
p0 <- ggplot() +
  geom_sf(data = states, fill = "grey95", color = "grey40", linewidth = 0.4) +
  geom_sf(data = roads, color = "grey60", linewidth = 0.3)

# ---- Map 1: Base + ETA (viridis) ----
p1 <- p0 +
  geom_spatraster(data = eta, aes(fill = eta), na.rm = TRUE) +
  scale_fill_viridis_c(option = "viridis", na.value = NA)

# ---- Map 2: + core habitat (yellow) ----
p2 <- p1 +
  new_scale_fill() +
  geom_spatraster(data = core, aes(fill = core), na.rm = TRUE) +
  scale_fill_gradient(low = "yellow", high = "yellow", na.value = NA)

# ---- Map 3: + connection zones (yellow, semi-transparent) ----
p3 <- p2 +
  new_scale_fill() +
  geom_spatraster(data = conn, aes(fill = conn), alpha = conn_alpha, na.rm = TRUE) +
  scale_fill_gradient(low = "yellow", high = "yellow", na.value = NA)

# ---- Shared extent, no legend, transparent background ----
finish <- function(p) {
  p + coord_sf(xlim = xlim, ylim = ylim, expand = FALSE) +
    theme_void() +
    theme(
      legend.position  = "none",
      plot.background  = element_rect(fill = "transparent", color = NA),
      panel.background = element_rect(fill = "transparent", color = NA)
    )
}

p0 <- finish(p0); p1 <- finish(p1); p2 <- finish(p2); p3 <- finish(p3)

# ---- Save (bg = "transparent" makes the PNG background see-through) ----
out <- file.path(dir, "..", "maps")
dir.create(out, showWarnings = FALSE)

save_map <- function(p, name) {
  ggsave(file.path(out, name), p, width = 8, height = 8, dpi = 300, bg = "transparent")
}

save_map(p0, "map0_basemap.png")
save_map(p1, "map1_eta.png")
save_map(p2, "map2_eta_core.png")
save_map(p3, "map3_eta_core_conn.png")