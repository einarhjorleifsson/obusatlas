# map.R — the atlas's distribution maps drawn with ogis.
#
#   Rscript map.R            serves the map on http://127.0.0.1:8791 until stopped
#   source("map.R"); m       in R: `m` is the og_map, printed it opens
#
# Reads data/ (build.R, depth.R). The cells are a grid layer, as ogis's effort
# map draws its cells: DuckDB cuts each tile as the page asks for it, of the
# species and the view chosen alone. Every view is precomputed, because the
# atlas's mean is a mean of means, which the page cannot redo from other views.

suppressPackageStartupMessages({
  library(dplyr)
  library(sf)
  library(ogis)
})

dir  <- Sys.getenv("OBUSATLAS_DATA", "data")
meta <- readRDS(file.path(dir, "meta.rds"))

SEASONS <- c("All year", "Q1-Q2", "Q3-Q4")
START <- list(species = "Gadus morhua", view = "All year · all years")

# The colours: the atlas's classes, a factor of ten apart, in steps of magma,
# pale for rare to dark for massive, and white for a cell fished where the
# species was not caught. ogis colours a grid on a log scale, its colours at
# even steps between a floor and a cap; with the floor at 0.00001 and the cap at
# 100,000 an hour, a decade is K colours of the palette, and repeating each
# class's colour over its decades makes the steps. A class changes colour within
# a twentieth of a decade of its bound.
CLASS_COLOURS <- c(
  "fished, not caught" = "#ffffff",
  setNames(substr(viridisLite::magma(7, begin = 0.05, end = 0.92, direction = -1), 1, 7), meta$classes)
)
CLASS_RANGES <- c("", " 0.0001-0.1", " 0.1-1", " 1-10", " 10-100", " 100-1,000", " 1,000-10,000", " 10,000 on")
FLOOR <- 1e-5
CAP <- 1e5
DECADES <- c(1, 3, 1, 1, 1, 1, 1, 1)   # each class's span: under 0.0001; rare 0.0001-0.1; ...; massive 10,000 on
K <- 20
stopifnot(sum(DECADES) == log10(CAP / FLOOR), length(DECADES) == length(CLASS_COLOURS))
atlas_palette <- list(
  id = "atlas", label = "atlas classes (magma)", source = "viridisLite",
  colors = rep(unname(CLASS_COLOURS), DECADES * K), use = "grid"
)
NO_NUMBER <- "#999999"   # ogis's colour for a cell with no value

fish <- arrow::read_parquet(file.path(dir, "species.parquet")) |>
  mutate(name = if_else(is.na(english), latin, paste0(latin, " (", english, ")"))) |>
  arrange(latin)
# The season and the years, in one list: each season with all years, the
# atlas's years (1977-2013), the years since, then the decades. No comma in a
# value: the page's address reads a comma as two values.
tolower_first <- function(x) sub("^All years", "all years", x)
view_levels <- function(period) {
  p <- unique(period)
  first <- c("All years", grep("the atlas", p, value = TRUE), grep(" on$", p, value = TRUE))
  p <- c(first, sort(setdiff(p, first)))
  as.vector(t(outer(SEASONS, tolower_first(p), paste, sep = " · ")))
}

# The tables the tiles are cut from, in DuckDB's memory: each by the view, as
# the page names it
con <- DBI::dbConnect(duckdb::duckdb())
invisible(DBI::dbExecute(con, "LOAD spatial"))
pq <- function(f) DBI::dbQuoteString(con, normalizePath(file.path(dir, paste0(f, ".parquet"))))
view_sql <- "season || ' · ' || regexp_replace(period, '^All years', 'all years')"
invisible(DBI::dbExecute(con, sprintf(
  "CREATE TABLE fished AS SELECT %s AS view, cell_lon, cell_lat, n_hauls, n_hauls_all, n_units
   FROM read_parquet(%s) ORDER BY view, cell_lon, cell_lat", view_sql, pq("fished"))))
invisible(DBI::dbExecute(con, sprintf(
  "CREATE TABLE atlas AS SELECT latin, %s AS view, cell_lon, cell_lat, cpue
   FROM read_parquet(%s) ORDER BY latin, view", view_sql, pq("atlas"))))
invisible(DBI::dbExecute(con, sprintf(
  "CREATE TABLE presence AS SELECT latin, %s AS view, cell_lon, cell_lat, n_present
   FROM read_parquet(%s) ORDER BY latin, view", view_sql, pq("presence"))))
# the views with hauls (Q3-Q4 has none before the 1980s)
has <- DBI::dbGetQuery(con, "SELECT DISTINCT view FROM fished")$view
VIEWS <- intersect(view_levels(DBI::dbGetQuery(con, sprintf("SELECT DISTINCT period FROM read_parquet(%s)", pq("fished")))$period), has)
stopifnot(setequal(VIEWS, has))

# One tile: every cell fished in the view, with the species' mean where it was
# caught, 0 where it was not, and no value where it was caught with no mean (no
# number given, or caught only in hauls not averaged)
W <- meta$cell[1] / 2
H <- meta$cell[2] / 2
tiles <- function(z, x, y, params) {
  sp <- params$atlas_species %||% START$species
  vw <- params$atlas_view %||% START$view
  n2 <- 2^z
  lat <- function(t) atan(sinh(pi * (1 - 2 * t / n2))) * 180 / pi
  bd <- c(x / n2 * 360 - 180, lat(y + 1), (x + 1) / n2 * 360 - 180, lat(y))
  sql <- sprintf("
    WITH f AS (SELECT * FROM fished WHERE view = %2$s
                 AND cell_lon BETWEEN %3$.6f AND %4$.6f AND cell_lat BETWEEN %5$.6f AND %6$.6f),
    a AS (SELECT cell_lon, cell_lat, cpue FROM atlas WHERE latin = %1$s AND view = %2$s),
    p AS (SELECT cell_lon, cell_lat, n_present FROM presence WHERE latin = %1$s AND view = %2$s),
    c AS (
      SELECT f.n_hauls, f.n_hauls_all, f.n_units, coalesce(p.n_present, 0) AS n_present,
             CASE WHEN p.n_present IS NULL THEN 0 WHEN a.cpue > 0 THEN a.cpue END AS cpue,
             ST_MakeEnvelope(radians(f.cell_lon - %7$.6f) * 6378137,
                             ln(tan(pi() / 4 + radians(f.cell_lat - %8$.6f) / 2)) * 6378137,
                             radians(f.cell_lon + %7$.6f) * 6378137,
                             ln(tan(pi() / 4 + radians(f.cell_lat + %8$.6f) / 2)) * 6378137) AS env
      FROM f LEFT JOIN a USING (cell_lon, cell_lat) LEFT JOIN p USING (cell_lon, cell_lat))
    SELECT ST_AsMVT({'geometry': ST_AsMVTGeom(env, ST_Extent(ST_TileEnvelope(%9$d, %10$d, %11$d)), 4096, 64, true),
                     'cpue': cpue, 'n_units': CAST(n_units AS INTEGER), 'n_hauls': CAST(n_hauls AS INTEGER),
                     'n_present': CAST(n_present AS INTEGER), 'n_hauls_all': CAST(n_hauls_all AS INTEGER)},
                    'cells', 4096) AS tile
    FROM c",
    DBI::dbQuoteString(con, sp), DBI::dbQuoteString(con, vw), bd[1] - W, bd[3] + W, bd[2] - H, bd[4] + H, W, H,
    as.integer(z), as.integer(x), as.integer(y))
  t <- DBI::dbGetQuery(con, sql)$tile[[1]]
  if (is.null(t)) raw(0) else t
}

built <- as.integer(as.numeric(Sys.time()))
cells <- og_layer(
  "atlas", "grid", label = "Average numbers per hour",
  info = paste(
    "The colours are the atlas's classes while the floor and the cap are where the map opens (0.00001 and",
    "100,000 an hour); moving them, or Fit, spreads the colours anew. White: fished, the species not caught.",
    "Grey: caught, with no mean, as it was reported with no number or caught only in hauls not averaged."),
  tiles = tiles,
  meta = function() list(
    options = list(
      atlas_species = data.frame(value = fish$latin, name = fish$name),
      atlas_view = data.frame(value = VIEWS)
    ),
    v = built
  ),
  filters = list(
    list(id = "atlas_species", label = "Species", meta = TRUE),
    list(id = "atlas_view", label = "Season and years", meta = TRUE)
  ),
  metrics = list(list(field = "cpue", label = "Numbers per hour", per = FALSE)),
  popup = list(fields = list(
    list(field = "cpue", label = "per hour, the atlas's mean", format = "value", per = FALSE),
    list(field = "n_units", label = "surveys averaged", format = "count"),
    list(field = "n_hauls", label = "hauls averaged", format = "count"),
    list(field = "n_present", label = "hauls that caught it (every haul)", format = "count"),
    list(field = "n_hauls_all", label = "hauls in all, invalid ones too", format = "count")
  )),
  legend = c(
    Map(function(k, r) list(label = paste0(k, r), swatch = list(fill = CLASS_COLOURS[[k]], stroke = "#bdbdbd")),
        names(CLASS_COLOURS), CLASS_RANGES, USE.NAMES = FALSE),
    list(list(label = "caught, no mean", swatch = list(fill = NO_NUMBER, stroke = NO_NUMBER)))
  ),
  source_layer = "cells", minzoom = 2, maxzoom = 12, opacity = 85
)
cells$config$bounds <- list(-16, 35.5, 31, 66)
cells$config$start <- list(
  atlas_species = START$species, atlas_view = START$view,
  palette = "atlas", stretch = "even", opacity = 85, floor = FLOOR, cap = CAP
)

# Depth: the 50, 100 and 200 m isobaths the atlas draws, from GEBCO 2026 (depth.R)
iso <- readRDS(file.path(dir, "depth.rds"))

# The shoreline drawn over the cells, and the land, which covers the parts of
# cells that lie on land: Natural Earth's 1:10m coastline and countries
# (rnaturalearthhires; public domain), cut to the atlas's area
sf_use_s2(FALSE)
AREA <- st_bbox(c(xmin = -20, ymin = 33, xmax = 35, ymax = 68), crs = 4326)
shore <- suppressWarnings(suppressMessages(st_crop(rnaturalearthhires::coastline10, AREA))) |>
  st_collection_extract("LINESTRING", warn = FALSE) |>
  st_cast("LINESTRING", warn = FALSE) |>
  select(geometry)
land <- suppressWarnings(suppressMessages(st_crop(st_make_valid(rnaturalearthhires::countries10), AREA))) |>
  st_union() |>
  suppressMessages() |>
  st_sf(geometry = _)

texts <- list(
  about_1 = paste(
    "The view of the Fish atlas of the Celtic Sea, North Sea, and Baltic Sea (Heessen, Daan & Ellis",
    "(eds) 2015, ch. 5.3.2), extended to the Bay of Biscay and the Iberian coast, from ICES's",
    "DATRAS bottom-trawl surveys."),
  about_2 = paste(
    "Each sub-rectangle (a quarter of an ICES rectangle, 0.5° by 0.25°) shows the average number",
    "caught per hour, in three steps: the mean over valid hauls by year, season and survey; the",
    "mean of those over the years and seasons chosen, by survey; and the mean of those over",
    "surveys, so that each survey counts once. A gear's catchability enters as it is: a cell",
    "fished by two surveys averages a GOV and a beam trawl with equal weight. The classes are the",
    "atlas's, a factor of ten apart."),
  about_3 = paste(
    "Valid hauls are V, and BITS's N, A and C, as the atlas reads them; a tow shorter than a third",
    "of its survey's median is left out. Each haul's numbers per hour are obus's: the submitted",
    "totals, a haul with no duration left out, a catch with no number unknown rather than zero.",
    "The hauls that caught it count every haul, invalid ones included, as the atlas's presence maps",
    "do. No record is corrected: the atlas's re-identifications and redistributions of higher taxa",
    "are not made here."),
  about_4 = paste0(
    "Experimental. Built ", format(meta$built, "%Y-%m-%d"), " with obus ", meta$obus, " from ",
    meta$tables, ". Data: ICES DATRAS, ICES, Copenhagen. Depth lines: GEBCO Compilation Group (2026)",
    " GEBCO 2026 Grid. Shoreline and land: Natural Earth.")
)

m <- og_map(
  title = "Fish atlas: average numbers per hour",
  view = list(bounds = c(-16, 35.5, 31, 66)),
  basemaps = og_basemaps(first = "light"),
  palettes = c(list(atlas_palette), og_palettes()),
  texts = texts,
  about = names(texts)
) |>
  og_add_layer(cells) |>
  og_polygon(
    data = land, fill = "#e3e3e3", colour = "#e3e3e3", linewidth = 0.5, opacity = 1, "line-opacity" = 0,
    name = "Land", id = "land", popup = FALSE,
    info = "Natural Earth's 1:10m land, over the cells: it hides the parts of cells on land, and the base map's names with them."
  ) |>
  og_line(
    data = iso, colour = depth, palette = c("50 m" = "#c4c4c4", "100 m" = "#969696", "200 m" = "#6b6b6b"),
    linewidth = 0.8, opacity = 0.9, name = "Depth 50, 100 and 200 m", id = "depth", popup = FALSE,
    info = "The atlas's isobaths, from the GEBCO 2026 grid averaged to 1 arc-minute; rings shorter than about 5 km left out."
  ) |>
  og_line(
    data = shore, colour = "#1f1f1f", linewidth = 1, opacity = 1, name = "Shoreline", id = "shore", popup = FALSE,
    info = "Natural Earth's 1:10m coastline (public domain), drawn over the cells."
  )

if (!interactive()) {
  og_serve(m, port = 8791, open = FALSE, wait = TRUE)
}
