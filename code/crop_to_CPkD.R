#lead packages
library(terra)

# setting output names up here as i play around w things
out_fall   <- "stopover_fall_cpkd.tif"
out_spring <- "stopover_sp_cpkd.tif"
out_dir    <- "/Users/mjimenez/Desktop/cpkd_scorecard/data"

# load dem bitches up
shp           <- vect("data/CPD_Natural_Areas_2026/CPkD Natural Areas.shp")
fall_raster   <- rast("data/stopover_16264_fall_eta_masked.tif")
spring_raster <- rast("data/stopover_16264_spring_eta_masked.tif")

# reproject shp
shp_fall <- project(shp, crs(fall_raster))

# crop/save
fall_clip <- crop(fall_raster, shp_fall, snap = "out")
spring_clip <- crop(spring_raster, shp_spring, snap = "out")

# remove top value (outlier) before saving
fall_clip[fall_clip == global(fall_clip, "max", na.rm = TRUE)[1, 1]] <- NA
spring_clip[spring_clip == global(spring_clip, "max", na.rm = TRUE)[1, 1]] <- NA

# save
writeRaster(fall_clip, file.path(out_dir, out_fall), overwrite = TRUE)
writeRaster(spring_clip, file.path(out_dir, out_spring), overwrite = TRUE)
