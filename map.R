# map.R — the atlas's distribution maps drawn with ogis.
#
#   Rscript map.R            serves the map on http://127.0.0.1:8791 until stopped
#   source("map.R"); m       in R: `m` is the og_map, printed it opens
#
# export_static.R sources it with STATIC set to TRUE: the same map, written as
# a static page, its tiles made in the browser by static.js, and not served.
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
STATIC <- isTRUE(get0("STATIC", ifnotfound = FALSE))

SEASONS <- c("All year", names(meta$halves))
PERIOD <- paste(meta$years, collapse = "-")
START <- list(species = "Gadus morhua", view = paste("All year", PERIOD, sep = " \u00b7 "), measure = "numbers")
# The two halves of the years the change compares
SPANS <- c(before = paste0(meta$years[1], "-", meta$split), after = paste0(meta$split + 1, "-", meta$years[2]))
MEASURES <- c(numbers = "numbers per hour", weight = "weight per hour (kg)",
              occurrence = "probability of capture", caught = "numbers per hour where caught",
              length = "mean length (cm)",
              change = paste0("change in numbers per hour, ", SPANS[["after"]], " against ", SPANS[["before"]]))
stopifnot(setequal(names(MEASURES), names(meta$measures)))

# The colours: the atlas's classes, a factor of ten apart, in steps of magma,
# pale for rare to dark for massive; white for a cell fished where the species
# was not caught; pale blue for one fished where an invertebrate was not looked
# for (its survey, year, quarter and country never reported it). ogis colours a
# grid on a log scale, its colours at even steps between a floor and a cap; with
# the floor at 0.000001 and the cap at 100,000 an hour, a decade is K colours of
# the palette, and repeating each class's colour over its decades makes the
# steps. A class changes colour within a fiftieth of a decade of its bound. The
# two states are drawn as values in their bands: 0, and NOT_RECORDED.
CLASS_COLOURS <- c(
  "fished, not caught" = "#ffffff",
  "fished, not recorded (invertebrates)" = "#c6dbef",
  setNames(substr(viridisLite::magma(7, begin = 0.05, end = 0.92, direction = -1), 1, 7), meta$classes)
)
CLASS_RANGES <- c("", "", " 0.0001-0.1", " 0.1-1", " 1-10", " 10-100", " 100-1,000", " 1,000-10,000", " 10,000 on")
FLOOR <- 1e-6
CAP <- 1e5
DECADES <- c(1, 1, 3, 1, 1, 1, 1, 1, 1)   # each band's span: not caught; not recorded; rare 0.0001-0.1; ...
NOT_RECORDED <- 10^-4.5
K <- 50
stopifnot(sum(DECADES) == log10(CAP / FLOOR), length(DECADES) == length(CLASS_COLOURS))
atlas_palette <- list(
  id = "atlas", label = "atlas classes (magma)", source = "viridisLite",
  colors = rep(unname(CLASS_COLOURS), DECADES * K), use = "grid"
)
NO_NUMBER <- "#999999"   # ogis's colour for a cell with no value
# The measures drawn by classes of their own (build.R): occurrence, the mean
# length (each taxon's own classes) and the change, each class drawn in the
# seven steps at a value in the middle of its step's band (BAND_V); the legend
# reads them as shares, lengths or changes (page.js). The change is drawn in a
# diverging palette of its own, blue for less, red for more and white for about
# the same: ColorBrewer's RdBu, three steps a side (colour-blind safe). White
# being taken, its cells fished and not caught are a light grey, and an
# invertebrate's cells not looked for a pale yellow rather than the pale blue,
# which would read as less
OCC_CLASSES <- meta$occ_classes
CLASS_SETS <- list(occurrence = meta$occ_classes, length = meta$len_classes, change = meta$change_classes)
BAND_V <- 10^c(-2.5, -0.5, 0.5, 1.5, 2.5, 3.5, 4.5)
CHANGE_COLOURS <- c("#053061", "#2166ac", "#92c5de", "#ffffff", "#f4a582", "#b2182b", "#67001f")
CHANGE_STATES <- c("#d4d4d4", "#efe3a8")   # fished, not caught; fished, not recorded (invertebrates)
CHANGE_LABELS <- c(paste0("caught ", SPANS[["before"]], " only"), "down 3x or more", "down 1.5-3x",
                   "about the same", "up 1.5-3x", "up 3x or more", paste0("caught ", SPANS[["after"]], " only"))
stopifnot(all(lengths(CLASS_SETS) == length(meta$classes)), length(BAND_V) == length(meta$classes),
          !anyDuplicated(c(meta$classes, unlist(CLASS_SETS))))
change_palette <- list(
  id = "atlas-change", label = "change (RdBu)", source = "ColorBrewer",
  colors = rep(c(CHANGE_STATES, CHANGE_COLOURS), DECADES * K), use = "grid"
)
# Drawn as tiles only: a bubble's area says nothing of a length or a change
TILES_ONLY <- c("length", "change")

# The species list, in sections: fish, then the fish rarely recorded, then the
# fish recorded only to genus or higher, as submitted (never pooled with their
# species: a genus may join a southern and a northern species); the same for
# invertebrates. The atlas's pooled groups of species hard to tell apart (its
# Table 5.1) sit among the fish, beside their species.
RARE <- 20   # hauls, every survey and year, invalid hauls too
SPECIES_RANKS <- c("Species", "Subspecies", "Variety", "Forma", "pooled")
taxa <- arrow::read_parquet(file.path(dir, "species.parquet")) |>
  mutate(
    higher = !rank %in% SPECIES_RANKS,
    rare = !higher & rank != "pooled" & hauls <= RARE,
    section = paste0(if_else(group == "fish", "Fish", "Invertebrates"),
                     case_when(higher ~ ", genus or higher only",
                               rare ~ paste0(", rare (in ", RARE, " hauls or fewer)"),
                               .default = "")),
    name = paste0(latin,
                  if_else(is.na(english), "", paste0(" (", english, ")")),
                  if_else(higher, paste0(" \u00b7 ", tolower(rank)), ""),
                  if_else(rare, paste0(" \u00b7 ", hauls, if_else(hauls == 1, " haul", " hauls")), ""))
  )
SECTIONS <- as.vector(t(outer(c("Fish", "Invertebrates"), c(
  "", paste0(", rare (in ", RARE, " hauls or fewer)"), ", genus or higher only"
), paste0)))
taxa <- taxa |> arrange(match(section, SECTIONS), latin)
INVERTEBRATES <- taxa$latin[taxa$group == "invertebrate"]
# The views: the whole year and each half, over the one span of years. No
# comma in a value: the page's address reads a comma as two values.
VIEWS <- paste(SEASONS, PERIOD, sep = " \u00b7 ")

# The tables the tiles are cut from, in DuckDB's memory: each by the view, as
# the page names it
con <- DBI::dbConnect(duckdb::duckdb())
invisible(DBI::dbExecute(con, "LOAD spatial"))
pq <- function(f) DBI::dbQuoteString(con, normalizePath(file.path(dir, paste0(f, ".parquet"))))
view_sql <- "season || ' \u00b7 ' || period"
invisible(DBI::dbExecute(con, sprintf(
  "CREATE TABLE fished AS SELECT %s AS view, cell_lon, cell_lat, n_hauls, n_hauls_all, n_units
   FROM read_parquet(%s) ORDER BY view, cell_lon, cell_lat", view_sql, pq("fished"))))
invisible(DBI::dbExecute(con, sprintf(
  "CREATE TABLE atlas AS SELECT latin, measure, %s AS view, cell_lon, cell_lat, cpue,
          CAST(class AS VARCHAR) AS class, n_hauls, n_units
   FROM read_parquet(%s) ORDER BY latin, measure, view", view_sql, pq("atlas"))))
# the change's two means, for its popup (page.js)
invisible(DBI::dbExecute(con, sprintf(
  "CREATE TABLE halves AS SELECT latin, %s AS view, cell_lon, cell_lat, before, after
   FROM read_parquet(%s) WHERE measure = 'change' AND class <> 'absent' ORDER BY latin, view",
  view_sql, pq("atlas"))))
duckdb::duckdb_register(con, "class_v", data.frame(class = unlist(CLASS_SETS, use.names = FALSE),
                                                   v = rep(BAND_V, length(CLASS_SETS))))
invisible(DBI::dbExecute(con, sprintf(
  "CREATE TABLE presence AS SELECT latin, %s AS view, cell_lon, cell_lat, n_present
   FROM read_parquet(%s) ORDER BY latin, view", view_sql, pq("presence"))))
stopifnot(setequal(VIEWS, DBI::dbGetQuery(con, "SELECT DISTINCT view FROM fished")$view))
# The bubbles' scale, each species and measure its own, as obusdash's: the
# largest bubble at the 95th percentile of the species' cell means over the
# whole year, so that the halves share it and one extreme cell does not shrink
# the rest; a cell above it is drawn at full size, with a darker edge.
# Occurrence's is fixed: the largest bubble where every haul caught it. The
# measures drawn as tiles only have none.
invisible(DBI::dbExecute(con, sprintf(
  "CREATE TABLE tops AS SELECT latin, measure,
          CASE WHEN measure = 'occurrence' THEN 1.0 ELSE quantile_cont(cpue, 0.95) END AS top FROM atlas
   WHERE view = %s AND cpue > 0 AND measure NOT IN (%s) GROUP BY latin, measure",
  DBI::dbQuoteString(con, VIEWS[1]), paste(DBI::dbQuoteString(con, TILES_ONLY), collapse = ", "))))
TOPS <- DBI::dbGetQuery(con, "SELECT latin, measure, top FROM tops")
# The taxa with a mean somewhere by weight, by length, or with a change: the
# species list when one of those is chosen
HAS <- DBI::dbGetQuery(con, "
  SELECT DISTINCT measure, latin FROM atlas
  WHERE measure IN ('weight', 'length', 'change') AND class NOT IN ('absent', 'caught, not counted')
  ORDER BY measure, latin")
HAS <- lapply(split(HAS$latin, HAS$measure), I)
# The page opens on the survey area: the extent of the cells fished
EXTENT <- DBI::dbGetQuery(con, "SELECT min(cell_lon) AS lon0, min(cell_lat) AS lat0, max(cell_lon) AS lon1,
                                       max(cell_lat) AS lat1 FROM fished")
BOUNDS <- round(c(EXTENT$lon0, EXTENT$lat0, EXTENT$lon1, EXTENT$lat1) + c(-1, -1, 1, 1) * meta$cell[c(1, 2, 1, 2)] / 2, 3)
# Who fished each cell, by view: each survey's countries and their hauls, for
# the cell's popup (page.js)
FISHED_BY <- arrow::read_parquet(file.path(dir, "fished.parquet"),
                                 col_select = c("season", "period", "cell_lon", "cell_lat", "fished_by"))
FISHED_BY <- lapply(split(FISHED_BY, paste(FISHED_BY$season, FISHED_BY$period, sep = " \u00b7 ")),
                    function(d) as.list(setNames(d$fished_by, paste0(d$cell_lon, ",", d$cell_lat))))
stopifnot(setequal(names(FISHED_BY), VIEWS))
# Where each taxon was recorded over the whole year (every haul): its number of
# cells and their extent, for the page's "zoom to its records"
FOUND <- DBI::dbGetQuery(con, sprintf(
  "SELECT latin, count(*) AS n, min(cell_lon) AS lon0, min(cell_lat) AS lat0, max(cell_lon) AS lon1,
          max(cell_lat) AS lat1 FROM presence WHERE view = %s GROUP BY latin", DBI::dbQuoteString(con, VIEWS[1])))

# One tile: every cell fished in the view, with the species' mean where it was
# caught, 0 where it was not, and no value where it was caught with no mean (no
# number given, or caught only in hauls not averaged)
W <- meta$cell[1] / 2
H <- meta$cell[2] / 2
tiles <- function(z, x, y, params) {
  sp <- params$atlas_species %||% START$species
  vw <- params$atlas_view %||% START$view
  ms <- params$atlas_measure %||% START$measure
  if (!ms %in% names(MEASURES)) ms <- START$measure
  inv <- sp %in% INVERTEBRATES
  n2 <- 2^z
  lat <- function(t) atan(sinh(pi * (1 - 2 * t / n2))) * 180 / pi
  bd <- c(x / n2 * 360 - 180, lat(y + 1), (x + 1) / n2 * 360 - 180, lat(y))
  sql <- sprintf("
    WITH f AS (SELECT * FROM fished WHERE view = %2$s
                 AND cell_lon BETWEEN %3$.6f AND %4$.6f AND cell_lat BETWEEN %5$.6f AND %6$.6f),
    a AS (SELECT cell_lon, cell_lat, cpue, class, class_v.v AS cv, n_hauls AS a_hauls, n_units AS a_units
          FROM atlas LEFT JOIN class_v USING (class) WHERE latin = %1$s AND view = %2$s AND measure = %14$s),
    h AS (SELECT cell_lon, cell_lat, before AS b, after AS f FROM halves
          WHERE latin = %1$s AND view = %2$s AND %14$s = 'change'),
    p AS (SELECT cell_lon, cell_lat, n_present FROM presence WHERE latin = %1$s AND view = %2$s),
    c AS (
      SELECT f.n_hauls_all, coalesce(p.n_present, 0) AS n_present,
             -- the hauls and surveys averaged: the species' own where it has a mean (an invertebrate's where
             -- it was looked for), else the cell's (a fish) or none (an invertebrate not looked for)
             coalesce(a.a_hauls, CASE WHEN %12$s THEN 0 ELSE f.n_hauls END) AS n_hauls,
             coalesce(a.a_units, CASE WHEN %12$s THEN 0 ELSE f.n_units END) AS n_units,
             -- the mean as drawn: a class's value; 0 where fished and not caught; NOT_RECORDED where an
             -- invertebrate was not looked for; none where it was caught with no mean
             CASE WHEN a.class = 'caught, not counted' THEN NULL
                  WHEN a.class = 'absent' THEN 0
                  -- a measure with classes of its own by its class; a weight under the lowest class's
                  -- 0.0001 kg an hour drawn in it
                  WHEN a.cv IS NOT NULL THEN a.cv
                  WHEN a.cpue > 0 THEN greatest(a.cpue, 1.0001e-4)
                  WHEN p.n_present IS NOT NULL THEN NULL
                  WHEN %12$s THEN %13$.10g
                  ELSE 0 END AS v,
             CASE WHEN a.class = 'absent' OR (p.n_present IS NULL AND NOT %12$s) THEN 0
                  WHEN a.cv IS NOT NULL OR a.cpue > 0 THEN a.cpue END AS cpue,
             h.b, h.f,
             ST_MakeEnvelope(radians(f.cell_lon - %7$.6f) * 6378137,
                             ln(tan(pi() / 4 + radians(f.cell_lat - %8$.6f) / 2)) * 6378137,
                             radians(f.cell_lon + %7$.6f) * 6378137,
                             ln(tan(pi() / 4 + radians(f.cell_lat + %8$.6f) / 2)) * 6378137) AS env
      FROM f LEFT JOIN a USING (cell_lon, cell_lat) LEFT JOIN p USING (cell_lon, cell_lat)
             LEFT JOIN h USING (cell_lon, cell_lat))
    SELECT ST_AsMVT({'geometry': ST_AsMVTGeom(env, ST_Extent(ST_TileEnvelope(%9$d, %10$d, %11$d)), 4096, 64, true),
                     'v': v, 'cpue': cpue, 'n_units': CAST(n_units AS INTEGER), 'n_hauls': CAST(n_hauls AS INTEGER),
                     'n_present': CAST(n_present AS INTEGER), 'n_hauls_all': CAST(n_hauls_all AS INTEGER),
                     'b': b, 'f': f},
                    'cells', 4096) AS tile
    FROM c",
    DBI::dbQuoteString(con, sp), DBI::dbQuoteString(con, vw), bd[1] - W, bd[3] + W, bd[2] - H, bd[4] + H, W, H,
    as.integer(z), as.integer(x), as.integer(y), if (inv) "true" else "false", NOT_RECORDED,
    DBI::dbQuoteString(con, ms))
  t <- DBI::dbGetQuery(con, sql)$tile[[1]]
  # the centres of the cells that recorded the species (every haul), in the tile
  # that holds the centre only (a circle is drawn whole, across tiles): where it
  # has a mean, the page's bubble, by its share of the
  # species' scale (q, up to 1), from which the page sizes it on the scale chosen
  sql2 <- sprintf("
    SELECT ST_AsMVT({'geometry': ST_AsMVTGeom(ST_Point(radians(p.cell_lon) * 6378137,
                                                        ln(tan(pi() / 4 + radians(p.cell_lat) / 2)) * 6378137),
                                              ST_Extent(ST_TileEnvelope(%3$d, %4$d, %5$d)), 4096, 0, false),
                     'q': CASE WHEN a.cpue > 0 THEN least(a.cpue / t.top, 1) END,
                     'over': CAST(a.cpue > t.top AS INTEGER)},
                    'centres', 4096) AS tile
    FROM presence p
      LEFT JOIN atlas a ON a.latin = p.latin AND a.view = p.view AND a.cell_lon = p.cell_lon
                       AND a.cell_lat = p.cell_lat AND a.measure = %10$s
      LEFT JOIN tops t ON t.latin = p.latin AND t.measure = %10$s
    WHERE p.latin = %1$s AND p.view = %2$s
      AND p.cell_lon >= %6$.6f AND p.cell_lon < %7$.6f AND p.cell_lat >= %8$.6f AND p.cell_lat < %9$.6f",
    DBI::dbQuoteString(con, sp), DBI::dbQuoteString(con, vw), as.integer(z), as.integer(x), as.integer(y),
    bd[1], bd[3], bd[2], bd[4], DBI::dbQuoteString(con, ms))
  t2 <- DBI::dbGetQuery(con, sql2)$tile[[1]]
  # a tile is a list of layers: two tiles end to end are one with both
  c(t %||% raw(0), t2 %||% raw(0))
}

built <- as.integer(as.numeric(Sys.time()))
cells <- og_layer(
  "atlas", "grid", label = "Average catch per hour",
  info = paste(
    "In numbers or in weight (kg), as chosen; as the probability of capture, the share of hauls that",
    "caught it; in numbers where caught, over the hauls that caught it alone; as its mean length; or as",
    "the change in numbers per hour between the two halves of the years. As tiles, the atlas's classes, on a",
    "fixed scale (the mean length's each taxon's own); as bubbles, on the species' own (occurrence on a fixed",
    "one, every haul the largest; the mean length and the change as tiles only). White: fished, the species",
    "not caught.",
    "Pale blue: fished, but an invertebrate not looked for there (its survey, year, quarter and country never",
    "reported it). Grey: caught, with no mean, as it was reported with no number (or, by weight, not weighed)",
    "or caught only in hauls not averaged."),
  tiles = tiles,
  meta = function() list(
    options = list(
      atlas_measure = data.frame(value = names(MEASURES), name = unname(MEASURES)),
      atlas_species = data.frame(value = taxa$latin, name = taxa$name),
      atlas_view = data.frame(value = VIEWS, name = sub(paste0(" \u00b7 ", PERIOD), "", VIEWS))
    ),
    v = built
  ),
  filters = list(
    list(id = "atlas_measure", label = "Measure", meta = TRUE),
    list(id = "atlas_species", label = "Species", meta = TRUE),
    list(id = "atlas_view", label = paste0("Season, ", PERIOD), meta = TRUE)
  ),
  metrics = list(list(field = "v", label = "Numbers per hour", per = FALSE)),
  popup = list(fields = list(
    list(field = "cpue", label = "per hour, the atlas's mean (numbers, or kg)", format = "value", per = FALSE),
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
cells$config$bounds <- as.list(BOUNDS)
cells$config$start <- list(
  atlas_measure = START$measure, atlas_species = START$species, atlas_view = START$view,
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
    "are not made here. Records submitted only to a genus or a family are mapped as they are, never",
    "pooled with their species. The atlas's groups of species hard to tell apart (its Table 5.1) are",
    "offered pooled as well, beside the species, each with the records of its genera."),
  about_4 = paste(
    "Invertebrates are mapped as the fish are, but for their zeros: the surveys began recording them at",
    "different times, by survey and by country, and the hauls do not say so. A haul counts as a zero",
    "for an invertebrate only where its survey, year, quarter and country reported that taxon in some",
    "haul; elsewhere it was not looked for, and the cell is pale blue."),
  about_4b = paste(
    "By weight, the same steps on kilograms per hour, from the submitted catch weights; none is predicted",
    "from lengths. Some surveys weigh few taxa or none (DYFS, SNS) and others skip some years, and the",
    "hauls do not say so: a survey, year, quarter and country that caught a taxon but weighed it in fewer",
    "than nine in ten of those hauls is left out of that taxon's weight map, its hauls that did not catch",
    "it with them. Where only such surveys caught it, the cell is grey. The species list by weight holds",
    "the taxa with a mean by weight somewhere."),
  about_4c = paste(
    "Occurrence, the probability of capture: each haul counts 1 where it caught the taxon and 0 where it did",
    "not, by the same three steps, so the share of hauls that caught it, each survey counting once. It takes",
    "the hauls the catch maps average, and a record with no number counts as caught. It is a chance per",
    "haul, so it depends on the gear and the length of the tow: it shows where a taxon is caught, not how",
    "many there are. As tiles, classes of its own in the same colours; as bubbles, on a fixed scale."),
  about_4d = paste(
    "Numbers per hour where caught: the same three steps over the hauls that caught the taxon alone. With the",
    "probability of capture it splits the average catch in two, roughly its product: a taxon caught rarely",
    "but in large numbers is told from one caught often in small."),
  about_4e = paste(
    "Mean length: in each year, season and survey, the mean length of the catch per hour, from the length",
    "frequencies raised to the haul, at the middle of each length class; then the mean over years and seasons,",
    "and over surveys. A taxon keeps the length type most of its records give (carapace length for Nephrops,",
    "for one), records of another left out. A survey's gear selects sizes: a cell fished by a beam trawl and a",
    "GOV averages two size ranges. The classes are each taxon's own, the sevenths of its cells over the whole",
    "year, pale for the smallest."),
  about_4f = paste0(
    "Change: numbers per hour in ", SPANS[["after"]], " against ", SPANS[["before"]], ", by the same steps",
    " within each half. A survey enters a cell only where it fished it in at least ", meta$min_years,
    " years of each half, so that a change is never one survey's catch against another's; the cell's",
    " change is the mean of those surveys in the later half against their mean in the earlier: blue is less,",
    " red more, white about the same. A cell fished and never caught is light grey, an invertebrate's cell",
    " not looked for pale yellow, and a cell caught in, but not compared, grey. A change in a survey's gear, area or recording within its",
    " years is not seen here, and a cell of few hauls changes by chance: the popup gives both means and",
    " the hauls."),
  about_5 = paste0(
    "Experimental. Built ", format(meta$built, "%Y-%m-%d"), " with obus ", meta$obus, " from ",
    meta$tables, ". Data: ICES DATRAS, ICES, Copenhagen. Depth lines: GEBCO Compilation Group (2026)",
    " GEBCO 2026 Grid. Shoreline and land: Natural Earth.")
)

m <- og_map(
  title = "Fish atlas: average catch per hour, fish and invertebrates",
  view = list(bounds = BOUNDS),
  basemaps = og_basemaps(first = "light"),
  palettes = c(list(atlas_palette, change_palette), og_palettes()),
  texts = texts,
  about = names(texts),
  # the land, the depth lines and the shoreline in a box of their own, folded
  # when the page opens (drawn all the same), as the base map's is
  sections = list(Reference = list(open = FALSE))
) |>
  og_add_layer(cells, section = "Atlas") |>
  og_polygon(
    data = land, fill = "#e3e3e3", colour = "#e3e3e3", linewidth = 0.5, opacity = 1, "line-opacity" = 0,
    name = "Land", id = "land", popup = FALSE, section = "Reference",
    info = "Natural Earth's 1:10m land, over the cells: it hides the parts of cells on land, and the base map's names with them."
  ) |>
  og_line(
    data = iso, colour = depth, palette = c("50 m" = "#c4c4c4", "100 m" = "#969696", "200 m" = "#6b6b6b"),
    linewidth = 0.8, opacity = 0.9, name = "Depth 50, 100 and 200 m", id = "depth", popup = FALSE,
    section = "Reference",
    info = "The atlas's isobaths, from the GEBCO 2026 grid averaged to 1 arc-minute; rings shorter than about 5 km left out."
  ) |>
  og_line(
    data = shore, colour = "#8a8a8a", linewidth = 0.8, opacity = 1, name = "Shoreline", id = "shore", popup = FALSE,
    section = "Reference",
    info = "Natural Earth's 1:10m coastline (public domain), drawn over the cells."
  ) |>
  # The scale is the atlas's classes, fixed: the grid's controls that move it
  # (the palette, the stretch, the floor and the cap, Fit to view) are hidden,
  # the opacity kept, and ogis's own "no value" line, which "caught, no mean"
  # already says. The page's script, page.js: the species list split by group,
  # chosen in a list of its own above it (ogis's lists have no groups), and the
  # cells as bubbles, a choice beside the atlas's tiles. By the page's own
  # element ids and layer ids, which a later ogis may change.
  og_script(
    paste0(
      "const SECTIONS = ", jsonlite::toJSON(lapply(SECTIONS, function(k) list(k, taxa$latin[taxa$section == k])),
                                           auto_unbox = TRUE), ";\n",
      "const TOPS = ", jsonlite::toJSON(lapply(split(TOPS, TOPS$measure), function(d) as.list(setNames(d$top, d$latin))),
                                        auto_unbox = TRUE, digits = NA), ";\n",
      "const HAS = Object.fromEntries(Object.entries(", jsonlite::toJSON(HAS), ").map(([k, v]) => [k, new Set(v)]));\n",
      "const FOUND = ", jsonlite::toJSON(setNames(lapply(seq_len(nrow(FOUND)), function(i) unlist(FOUND[i, -1])),
                                                  FOUND$latin), digits = NA), ";\n",
      "const CELL = ", jsonlite::toJSON(meta$cell), ";\n",
      "const CLASSES = ", jsonlite::toJSON(meta$classes), ";\n",
      "const BANDS = ", jsonlite::toJSON(list(
        v = BAND_V, sets = CLASS_SETS, occ = OCC_CLASSES, change = CHANGE_LABELS,
        colours = list(atlas = unname(CLASS_COLOURS[meta$classes]), change = CHANGE_COLOURS,
                       states = list(atlas = unname(CLASS_COLOURS[1:2]), change = CHANGE_STATES),
                       state_names = names(CLASS_COLOURS[1:2])),
        len = meta$len_breaks, spans = as.list(SPANS), tiles_only = TILES_ONLY, min_years = jsonlite::unbox(meta$min_years),
        measures = names(MEASURES)), digits = NA, auto_unbox = FALSE), ";\n",
      "const FISHED_BY = ", jsonlite::toJSON(FISHED_BY, auto_unbox = TRUE), ";\n",
      # the static page's tiles, made in the browser by map.R's rules (export_static.R)
      if (STATIC) paste0(
        "const START = ", jsonlite::toJSON(START, auto_unbox = TRUE), ";\n",
        "const NOT_RECORDED = ", sprintf("%.10g", NOT_RECORDED), ";\n",
        paste(readLines("static.js", encoding = "UTF-8"), collapse = "\n"), "\n"),
      paste(readLines("page.js", encoding = "UTF-8"), collapse = "\n")
    ),
    css = paste(
      ".row:has(> #palette), .row:has(> #stretch), .row.range:has(#lo), .dual-vals, .row:has(> #fit), #novalue",
      "{ display: none; }",
      "#bubble-key { margin: 6px 0 2px; font-size: 12px; }",
      "body.atlas-classes #lyr-atlas .legend .ends { display: none; }",
      ".fished-by { margin-top: 5px; padding-top: 4px; border-top: 1px solid #e0e0e0; font-size: 11px; color: #444; }",
      "#atlas-records { font-size: 12px; color: #444; margin: 2px 0 4px; }",
      "#atlas-records button { font-size: 12px; margin-left: 6px; }",
      "#bubble-key svg { display: block; overflow: visible; }",
      "#bubble-key .bk-note { color: #555; margin-top: 4px; line-height: 1.3; }",
      "#bubble-key .sw { display: inline-block; width: 12px; height: 10px; border: 1px solid #bdbdbd;",
      "vertical-align: -1px; margin-right: 4px; }"
    )
  )

if (!interactive() && !STATIC) {
  og_serve(m, port = 8791, open = FALSE, wait = TRUE)
}
