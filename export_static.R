# export_static.R — the map as a static page, static/, with no R and no server.
#
#   LANG=en_US.UTF-8 LC_ALL=en_US.UTF-8 Rscript export_static.R
#
# map.R's map, written by ogis's og_bundle(): the page, its reference layers
# and its libraries. ogis bundles a grid layer only from rows it sums in the
# browser, and the atlas's means cannot be summed: so the atlas layer goes in
# with one token row, which keeps its controls, legend and popups, and its
# tiles are made in the browser by static.js, by map.R's rules, from files
# written here beside the page (static/atlas/).
#
# A page opened from disk cannot fetch its files: serve the folder over http,
#   cd static && python3 -m http.server 8792
# On GitHub Pages: release_static.R packs it, upload_release.R attaches it to
# the data-dev release, and .github/workflows/pages.yml publishes it.

STATIC <- TRUE
source("map.R")
OUT <- "static"

# The page. Land, depth and shoreline are tiles to zoom 10, drawn larger beyond
token <- data.frame(
  x = 0L, y = 0L, atlas_measure = START$measure, atlas_species = START$species, atlas_view = START$view,
  v = 0, cpue = 0, n_units = 0, n_hauls = 0, n_present = 0, n_hauls_all = 0
)
FIELDS <- c("v", "cpue", "n_units", "n_hauls", "n_present", "n_hauls_all")
og_bundle(m, OUT, maxzoom = 10, overwrite = TRUE, grids = list(atlas = list(
  rows = token, unit = 0.25, levels = 1,
  columns = c(atlas_measure = "atlas_measure", atlas_species = "atlas_species", atlas_view = "atlas_view"),
  sums = FIELDS, fields = setNames(as.list(FIELDS), FIELDS)
)))

# The atlas's files: every cell fished or with a record, by an index
ad <- file.path(OUT, "atlas")
unlink(ad, recursive = TRUE)
dir.create(file.path(ad, "t"), recursive = TRUE)
json <- function(x, f) {
  writeLines(jsonlite::toJSON(x, digits = I(6), na = "null"), f, useBytes = TRUE)
}
cell_index <- DBI::dbGetQuery(con, "
  SELECT cell_lon, cell_lat FROM (SELECT cell_lon, cell_lat FROM fished UNION SELECT cell_lon, cell_lat FROM presence)
  ORDER BY cell_lat, cell_lon")
cell_index$i <- seq_len(nrow(cell_index)) - 1L
duckdb::duckdb_register(con, "cell_index", cell_index)

fished <- DBI::dbGetQuery(con, "
  SELECT f.view, c.i, f.n_hauls AS h, f.n_hauls_all AS a, f.n_units AS u
  FROM fished f JOIN cell_index c USING (cell_lon, cell_lat) ORDER BY view, i")
stopifnot(!anyNA(fished))
json(list(
  cell = meta$cell, lon = cell_index$cell_lon, lat = cell_index$cell_lat,
  fished = lapply(split(fished[-1], fished$view), as.list)
), file.path(ad, "cells.json"))

# By taxon: the means by view and measure, the mean null where caught with no
# mean ("caught, not counted", a mean of 0 or none); for a measure with classes
# of its own, each mean's class, as an index into its set (map.R's CLASS_SETS),
# so that its colour is the served map's whatever the rounding of the mean, null
# where absent or not counted; for the change, its two means
means <- DBI::dbGetQuery(con, "
  SELECT a.latin, a.view, a.measure, c.i, CASE WHEN a.class = 'caught, not counted' THEN NULL ELSE a.cpue END AS c,
         a.n_hauls AS h, a.n_units AS u, a.class AS k, hv.before AS b, hv.after AS f
  FROM atlas a JOIN cell_index c USING (cell_lon, cell_lat)
    LEFT JOIN halves hv ON a.measure = 'change' AND hv.latin = a.latin AND hv.view = a.view
                       AND hv.cell_lon = a.cell_lon AND hv.cell_lat = a.cell_lat
  ORDER BY latin, view, measure, i")
stopifnot(all(is.na(means$c) | means$c >= 0))
present <- DBI::dbGetQuery(con, "
  SELECT p.latin, p.view, c.i, p.n_present AS n
  FROM presence p JOIN cell_index c USING (cell_lon, cell_lat) ORDER BY latin, view, i")
means <- split(means[-1], means$latin)
present <- split(present[-1], present$latin)
file_of <- gsub("[^A-Za-z0-9]+", "_", taxa$latin, perl = TRUE)
stopifnot(!anyDuplicated(file_of), all(names(means) %in% taxa$latin), all(names(present) %in% taxa$latin))
for (k in seq_along(taxa$latin)) {
  sp <- taxa$latin[k]
  a <- means[[sp]]
  p <- present[[sp]]
  views <- lapply(setNames(VIEWS, VIEWS), function(v) {
    x <- list()
    if (!is.null(p) && any(p$view == v)) {
      pv <- p[p$view == v, ]
      x$p <- list(i = pv$i, n = pv$n)
    }
    for (ms in names(MEASURES)) {
      if (is.null(a) || !any(a$view == v & a$measure == ms)) next
      av <- a[a$view == v & a$measure == ms, ]
      x[[ms]] <- list(i = av$i, c = av$c, h = av$h, u = av$u)
      if (ms %in% names(CLASS_SETS)) x[[ms]]$k <- match(av$k, CLASS_SETS[[ms]]) - 1L
      if (ms == "change") x[[ms]][c("b", "f")] <- list(av$b, av$f)
    }
    if (length(x)) x else NULL
  })
  json(list(inv = jsonlite::unbox(sp %in% INVERTEBRATES), views = Filter(Negate(is.null), views)),
       file.path(ad, "t", paste0(file_of[k], ".json")))
}

DBI::dbDisconnect(con, shutdown = TRUE)
files <- list.files(OUT, recursive = TRUE, full.names = TRUE)
cat(sprintf("%s: %d files, %.1f MB, of which atlas/ %.1f MB (%d taxa)\n", OUT, length(files),
            sum(file.size(files)) / 1e6,
            sum(file.size(files[startsWith(files, file.path(OUT, "atlas"))])) / 1e6, length(taxa$latin)))
