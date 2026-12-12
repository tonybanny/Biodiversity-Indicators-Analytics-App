# Derive national Human Footprint statistics from the Williams et al. (2020) rasters.
# Download: for y in 2000 2005 2010 2013; curl -L -o hfp$y.tif https://media.githubusercontent.com/media/scabecks/humanfootprint_2000-2013/master/spatial_data/hfp/hfp${y}_merisINT.tif
# Run in the download folder; copy hfp_country.csv to inst/extdata/library/derived_hfp_williams2020.csv
suppressMessages({library(terra); library(sf)})
terraOptions(memfrac = 0.6, progress = 0)
w <- sf::st_as_sf(rnaturalearthdata::countries50)
w$iso3 <- ifelse(w$iso_a3 == "-99", w$adm0_a3, w$iso_a3)
w <- st_transform(w[, "iso3"], "ESRI:54009")
w$id <- seq_len(nrow(w))
r0 <- rast("hfp2013.tif")
z <- rasterize(vect(w), r0, field = "id", filename = "zones.tif", overwrite = TRUE, datatype = "INT2U")
out <- list()
for (y in c(2000, 2005, 2010, 2013)) {
  r <- rast(sprintf("hfp%d.tif", y))
  m <- zonal(r, z, fun = "mean", na.rm = TRUE)
  intact <- zonal(r < 4, z, fun = "mean", na.rm = TRUE)
  names(m) <- c("id", "mean"); names(intact) <- c("id", "intact")
  d <- merge(m, intact, by = "id"); d$year <- y
  out[[length(out) + 1]] <- d; cat(y, nrow(d), "\n")
}
d <- do.call(rbind, out); d$iso3 <- w$iso3[d$id]
write.csv(d, "hfp_country.csv", row.names = FALSE)
