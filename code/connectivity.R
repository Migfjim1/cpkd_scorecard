###############################################################################
# Stopover habitat connectivity: KLOT fall
# Steps: habitat -> patches -> core patches -> local continuity ->
#        friction surface -> least-cost links between core pairs ->
#        ranked connection corridors
###############################################################################

library(terra)
library(dplyr)
library(landscapemetrics)

# -----------------------------------------------------------------------------
# 0. PARAMETERS
# -----------------------------------------------------------------------------
in_file  <- "/Users/mjimenez/Desktop/stopover_uwi/data/stopover_estimates/Chicago, IL--IN/stopover_16264_spring.tif"
out_dir  <- "/Users/mjimenez/Desktop/tmp/test"
out_stub <- "stopover_KLOT_spring"

hab_prob     <- 0.80   # quantile of eta defining suitable habitat
window_km    <- 3      # moving window for local habitat proportion
min_core_km2 <- 5      # minimum patch size to count as "core"

# Friction surface (how hard it is to move through a cell)
eta_scale_q  <- 0.95   # eta quantile used to rescale eta to 0-1
min_quality  <- 0.05   # floor on quality so friction stays finite

# Links between core pairs
max_link_km  <- 60     # max friction-weighted gap between two cores to consider
top_n_links  <- 10     # keep only the N highest-opportunity links
corridor_tol <- 0.10   # corridor = cells within 10% of the least-cost path cost
max_iter     <- 500    # costDist iterations (raise if you get a convergence warning)

# -----------------------------------------------------------------------------
# 1. LOAD AND PROJECT
# -----------------------------------------------------------------------------
fall     <- rast(in_file)
eta      <- fall[["eta_masked"]]
eta_proj <- project(eta, "EPSG:32616")

cell_area_km2 <- prod(res(eta_proj)) / 1e6
cell_km       <- res(eta_proj)[1] / 1000

# -----------------------------------------------------------------------------
# 2. HABITAT THRESHOLD AND BINARY MAP
# -----------------------------------------------------------------------------
v <- values(eta_proj, mat = FALSE)
v <- v[is.finite(v)]

threshold <- quantile(v, probs = hab_prob, na.rm = TRUE)
print(threshold)

habitat <- ifel(eta_proj >= threshold, 1, 0)
plot(habitat, main = "Potential Stopover Habitat")

habitat_only <- ifel(habitat == 1, 1, NA)

# -----------------------------------------------------------------------------
# 3. HABITAT PATCHES AND AREAS
# -----------------------------------------------------------------------------
patch_id <- patches(habitat_only, directions = 8)
plot(patch_id, main = "Contiguous Stopover Habitat Patches")

patch_table <- as.data.frame(freq(patch_id))
patch_table$area_km2 <- patch_table$count * cell_area_km2
patch_table <- patch_table %>% arrange(desc(area_km2))
print(head(patch_table, 20))

# -----------------------------------------------------------------------------
# 4. LOCAL HABITAT CONTINUITY
# -----------------------------------------------------------------------------
local_habitat <- function(habitat, window_km) {
  cell_res    <- res(habitat)
  ncol_window <- round((window_km * 1000) / cell_res[1])
  nrow_window <- round((window_km * 1000) / cell_res[2])
  ncol_window <- ncol_window + (ncol_window %% 2 == 0)
  nrow_window <- nrow_window + (nrow_window %% 2 == 0)
  w <- matrix(1, nrow = nrow_window, ncol = ncol_window)
  focal(habitat, w = w, fun = "mean", na.rm = TRUE, fillvalue = NA)
}

continuity <- local_habitat(habitat, window_km)
names(continuity) <- paste0("habitat_continuity_", window_km, "km")
plot(continuity, main = paste0("Local Habitat Proportion - ", window_km, " km"))

writeRaster(continuity,
            file.path(out_dir, paste0(out_stub, "_continuity.tif")),
            overwrite = TRUE, datatype = "FLT4S")

# -----------------------------------------------------------------------------
# 5. CORE HABITAT PATCHES
# -----------------------------------------------------------------------------
core_table <- patch_table[patch_table$area_km2 >= min_core_km2, ]
core_ids   <- core_table$value
n_core     <- length(core_ids)

if (n_core < 2) {
  stop("Fewer than 2 core patches at min_core_km2 = ", min_core_km2,
       ". Lower the threshold; connections need at least two cores.")
}

core_habitat   <- ifel(patch_id %in% core_ids, 1, NA)
core_patch_ids <- ifel(patch_id %in% core_ids, patch_id, NA)

plot(core_habitat,
     main = paste0("Core Habitat Patches (>= ", min_core_km2, " km2)"))

core_np <- lsm_c_np(core_habitat, directions = 8)
core_ca <- lsm_c_ca(core_habitat)

cat("\nNumber of core patches:      ", core_np$value,
    "\nTotal core area (km2):       ", core_ca$value / 100,
    "\nCross-check count:           ", nrow(core_table),
    "\nCross-check total area (km2):", sum(core_table$area_km2), "\n")

# -----------------------------------------------------------------------------
# 6. FRICTION SURFACE (uses eta + continuity)
#    High eta and high local habitat = easy to move through
# -----------------------------------------------------------------------------
eta_ref    <- quantile(v, eta_scale_q, na.rm = TRUE)
eta_scaled <- clamp(eta_proj / eta_ref, lower = 0, upper = 1)

quality  <- clamp(sqrt(eta_scaled * continuity), lower = min_quality, upper = 1)
friction <- 1 / quality
names(friction) <- "friction"

# -----------------------------------------------------------------------------
# 7. LEAST-COST DISTANCE FROM EACH CORE PATCH
#    Output units: friction-weighted km (>= straight-line km)
# -----------------------------------------------------------------------------
core_k <- lapply(core_ids, function(id) ifel(core_patch_ids == id, 1, NA))

cost_list <- lapply(seq_len(n_core), function(k) {
  src <- ifel(is.na(core_k[[k]]), friction, 0)   # 0 marks the source patch
  costDist(src, target = 0, maxiter = max_iter) / 1000
})

# -----------------------------------------------------------------------------
# 8. LINKS BETWEEN EVERY PAIR OF CORE PATCHES
# -----------------------------------------------------------------------------
pair_idx <- t(combn(n_core, 2))
links <- data.frame(
  a = pair_idx[, 1],
  b = pair_idx[, 2]
)
links$core_a  <- core_ids[links$a]
links$core_b  <- core_ids[links$b]
links$area_a  <- core_table$area_km2[links$a]
links$area_b  <- core_table$area_km2[links$b]
links$least_cost_km <- NA_real_

for (r in seq_len(nrow(links))) {
  total <- cost_list[[links$a[r]]] + cost_list[[links$b[r]]]
  links$least_cost_km[r] <- global(total, "min", na.rm = TRUE)[1, 1]
}

# Opportunity = big cores that are cheap to connect (gravity-style score)
links$opportunity <- (links$area_a * links$area_b) /
  pmax(links$least_cost_km, cell_km)^2

links <- links %>%
  filter(is.finite(least_cost_km), least_cost_km <= max_link_km) %>%
  arrange(desc(opportunity)) %>%
  mutate(rank = row_number())

if (nrow(links) == 0) {
  stop("No core pairs within max_link_km = ", max_link_km, ". Raise max_link_km.")
}

top_links <- head(links, top_n_links)

# -----------------------------------------------------------------------------
# 9. CORRIDORS FOR THE TOP LINKS
#    Corridor = non-core cells whose best route through them is within
#    corridor_tol of the least-cost path between the two cores
# -----------------------------------------------------------------------------
corr_list <- vector("list", nrow(top_links))
top_links$corridor_area_km2 <- NA_real_
top_links$corridor_mean_quality <- NA_real_

for (r in seq_len(nrow(top_links))) {
  total <- cost_list[[top_links$a[r]]] + cost_list[[top_links$b[r]]]
  least <- top_links$least_cost_km[r]
  
  corr <- ifel(total <= least * (1 + corridor_tol) & is.na(core_habitat),
               top_links$rank[r], NA)
  
  corr_list[[r]] <- corr
  top_links$corridor_area_km2[r] <-
    global(corr, "notNA")[1, 1] * cell_area_km2
  top_links$corridor_mean_quality[r] <-
    global(mask(quality, corr), "mean", na.rm = TRUE)[1, 1]
}

# One layer; where corridors overlap, the best-ranked link wins
connection_corridors <- min(rast(corr_list), na.rm = TRUE)
names(connection_corridors) <- "link_rank"

connection_zones <- ifel(!is.na(connection_corridors), 1, NA)
names(connection_zones) <- "connection_zones"

print(top_links %>%
        select(rank, core_a, core_b, area_a, area_b,
               least_cost_km, opportunity,
               corridor_area_km2, corridor_mean_quality))

cat("\nTotal corridor area (km2):",
    global(connection_zones, "notNA")[1, 1] * cell_area_km2, "\n")

# -----------------------------------------------------------------------------
# 10. PLOT AND EXPORT
# -----------------------------------------------------------------------------
plot(eta_proj, col = grey.colors(100, start = 0.95, end = 0.4),
     main = "Connection Corridors (colored by rank) and Core Habitat (black)",
     legend = FALSE)
plot(connection_corridors, add = TRUE)
plot(core_habitat, col = "black", add = TRUE, legend = FALSE)

names(core_habitat) <- "core_habitat"

writeRaster(core_habitat,
            file.path(out_dir, paste0(out_stub, "_core_habitat.tif")),
            overwrite = TRUE)
writeRaster(connection_corridors,
            file.path(out_dir, paste0(out_stub, "_connection_corridors.tif")),
            overwrite = TRUE)
writeRaster(connection_zones,
            file.path(out_dir, paste0(out_stub, "_connection_zones.tif")),
            overwrite = TRUE)
write.csv(top_links,
          file.path(out_dir, paste0(out_stub, "_core_links.csv")),
          row.names = FALSE)
