#!/usr/bin/env Rscript
# =============================================================================
# prep_map_geometry.R
#
# One-off: converts the municipal boundaries (OCHA / CONRED 2019, adm2 layer,
# 340 municipalities + 2 lakes) into a small table for the app's map tab.
# Run it again only if the boundaries change; the monthly job does NOT need it.
#
#   Input : <shapefile dir>/gtm_admbnda_adm2_ocha_conred_20190207.shp
#   Output: shiny/procurement-network/data/municipios.rds, a data.table with
#           pcode ("GT" + department + municipality, e.g. GT2201), name, dept,
#           and geom = the feature's GEOMETRY as a ready-made GeoJSON string.
#
# The app pastes these strings into a GeoJSON FeatureCollection (adding a colour
# per municipality) and gives it to leaflet, so `sf` is NOT needed in the
# browser; it is only used here, at build time. Coordinates are rounded to 4
# decimals (about 11 m). A plain .geojson copy is written next to the script
# output in data/ only if you pass a second argument (for use in a GIS).
#
# Usage: Rscript scripts/prep_map_geometry.R [shapefile_dir] [optional_geojson_out]
# =============================================================================

suppressPackageStartupMessages({library(sf); library(data.table); library(geojsonsf)})

args <- commandArgs(trailingOnly = TRUE)
shp_dir <- if (length(args)) args[1] else
  "/Users/djm6232/Documents/diego-romero/_data_raw/gtm_adm_ocha_conred_2019_SHP"
proj_dir <- normalizePath(file.path(dirname(sub("--file=", "",
              grep("--file=", commandArgs(FALSE), value = TRUE)[1])), ".."))
out <- file.path(proj_dir, "shiny", "procurement-network", "data", "municipios.rds")

g <- st_read(file.path(shp_dir, "gtm_admbnda_adm2_ocha_conred_20190207.shp"), quiet = TRUE)
g <- st_transform(g, 4326)
g <- g[, c("ADM2_PCODE", "ADM2_ES", "ADM1_ES")]
names(g)[1:3] <- c("pcode", "name", "dept")
g <- st_make_valid(g)
g <- g[order(g$pcode), ]

geom <- geojsonsf::sfc_geojson(sf::st_geometry(g), digits = 4)
tab <- data.table(pcode = g$pcode, name = g$name, dept = g$dept, geom = as.character(geom))
saveRDS(tab, out, compress = "xz")
cat(sprintf("Wrote %s: %d municipalities/areas, %.2f MB\n", out, nrow(tab), file.size(out) / 1024^2))

if (length(args) >= 2)   # optional plain GeoJSON for GIS use
  st_write(g, args[2], driver = "GeoJSON", quiet = TRUE, delete_dsn = TRUE,
           layer_options = c("COORDINATE_PRECISION=4"))
