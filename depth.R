# depth.R — the 50, 100 and 200 m isobaths the atlas draws on every map
# (Heessen et al. 2015, ch. 5.3.2), from the GEBCO 2026 grid.
#
# GEBCO Compilation Group (2026) GEBCO 2026 Grid; public domain, acknowledge the
# source. Read from a local subset of it (35-89°N, 45°W-69°E, 15 arc-seconds):
# set OBUSATLAS_GEBCO to its path, or to any GeoTIFF of GEBCO elevations
# covering the atlas's area.
#
# Run from this folder:  Rscript depth.R
# Writes data/depth.rds: the lines as an sf table, one row per line, `depth`.

suppressPackageStartupMessages({
  library(terra)
  library(sf)
})

gebco <- Sys.getenv("OBUSATLAS_GEBCO",
  path.expand("~/stasi/fishydata/raw/aux/gebco_2026_n89.0_s35.0_w-45.0_e69.0_geotiff.tif"))
AREA   <- ext(-17, 32, 34.5, 67)
LEVELS <- c(50, 100, 200)
# GEBCO's 15 arc-seconds averaged to 1 arc-minute (about 1.9 km north-south):
# finer than the 0.25° the maps are drawn at, and lines a map at this scale can carry
FACT   <- 4
# Lines shorter than this many degrees (closed rings around a bank or an islet
# of a few cells) are left out
MIN_LEN <- 0.05

r <- crop(rast(gebco), AREA)
r <- aggregate(r, fact = FACT, fun = "mean")
# every cell: as.contour() samples a grid down to 100,000 cells unless told;
# and R's contour routine cuts a line of over 25,000 segments short unless told
options(max.contour.segments = 1e6)
iso <- as.contour(r, levels = -LEVELS, maxcells = Inf)
iso <- st_as_sf(iso)
# The Mediterranean and the Black Sea, where none of the surveys fishes, left out
sea <- st_union(st_as_sfc(st_bbox(c(xmin = -5.5, ymin = 34, xmax = 33, ymax = 42), crs = 4326)),
                st_as_sfc(st_bbox(c(xmin = 0, ymin = 34, xmax = 33, ymax = 47.5), crs = 4326)))
sf_use_s2(FALSE)
iso <- suppressMessages(suppressWarnings(st_difference(st_set_crs(iso, 4326), sea)))
iso <- st_cast(st_cast(iso, "MULTILINESTRING", warn = FALSE), "LINESTRING", warn = FALSE)
iso$len <- as.numeric(st_length(st_transform(iso, "+proj=eqc"))) / 111320
iso <- iso[iso$len >= MIN_LEN, ]
iso$depth <- factor(paste(-iso$level, "m"), levels = paste(LEVELS, "m"))
iso <- iso[, "depth"]
iso <- st_set_crs(iso, 4326)
dir.create("data", showWarnings = FALSE)
saveRDS(iso, "data/depth.rds")
message(nrow(iso), " lines, ", sum(lengths(st_geometry(iso))) / 2, " points")
print(table(iso$depth))
