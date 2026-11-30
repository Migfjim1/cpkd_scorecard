library(terra)

# ---- CONFIG -----------------------------------------------------------------
in_file  <- "data/stopover_estimates/Chicago, IL--IN/stopover_16264_spring.tif"
out_dir  <- "data"

# Pick the layer by number (e.g. 3) or by name (e.g. "2019-10-05").
# Leave as NULL to just list the layers first.

r <- rast(in_file)

# Show what's in the stack
layers <- data.frame(index = seq_len(nlyr(r)), name = names(r))
print(layers)
layer    <- 4
# -----------------------------------------------------------------------------
message(nlyr(r), " layers, ", nrow(r), " rows x ", ncol(r), " cols, CRS: ",
        crs(r, describe = TRUE)$name)

if (is.null(layer)) {
  message("\nSet `layer` above (number or name) and re-run to export it.")
} else {
  if (is.character(layer) && !layer %in% names(r)) {
    stop("No layer named '", layer, "'. Check the names printed above.")
  }
  if (is.numeric(layer) && (layer < 1 || layer > nlyr(r))) {
    stop("Layer index must be between 1 and ", nlyr(r), ".")
  }
  
  r1 <- r[[layer]]
  
  # Build a file-name-safe label from the layer name
  label    <- gsub("[^A-Za-z0-9_-]", "_", names(r1))
  base     <- tools::file_path_sans_ext(basename(in_file))
  out_file <- file.path(out_dir, paste0(base, "_", label, ".tif"))
  
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  writeRaster(r1, out_file, overwrite = TRUE,
              gdal = c("COMPRESS=DEFLATE", "TILED=YES"))
  message("Wrote single-layer raster: ", out_file)
}

