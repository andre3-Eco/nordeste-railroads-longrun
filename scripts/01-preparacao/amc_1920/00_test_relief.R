library(sf)
library(terra)
library(elevatr)

# Test with sf dataframe
poly <- st_sf(id = 1, geometry = st_sfc(st_polygon(list(matrix(c(
  -48, -18,
  -34, -18,
  -34, -2,
  -48, -2,
  -48, -18
), ncol = 2, byrow = TRUE))), crs = 4326))

cat("Testing get_elev_raster with z=5...\n")
t0 <- Sys.time()
elev <- get_elev_raster(locations = poly, z = 5, clip = "bbox")
cat("Finished in", round(difftime(Sys.time(), t0, units = "secs"), 1), "seconds.\n")
print(elev)
