# build.R — the Fish Atlas's distribution maps, for every fish species in DATRAS's
# bottom-trawl surveys from the Baltic to the Gulf of Cádiz.
#
# The method is Heessen, Daan & Ellis (eds) 2015, *Fish atlas of the Celtic Sea,
# North Sea, and Baltic Sea*, ch. 5.3.2 (imbus/DATRAS/external/Heessen 2015 Fish
# atlas - Ch5.pdf). The catch of each haul, in numbers per hour, is obus's
# (dr_add_catch(): the submitted totals, its zeros and its NA rules). What this
# script adds is the atlas's averaging, in three steps, per sub-rectangle (a
# quarter of an ICES rectangle, 0.5° x 0.25°):
#   1. the mean over hauls by year, season and survey;
#   2. the mean of those over the years and seasons of a survey;
#   3. the mean of those over surveys: each survey counts once, whatever its
#      number of hauls, so its gear's catchability enters the average as it is.
# The atlas says "gear" where this says survey. In DATRAS a survey is one gear
# and one protocol, except in the early years of NS-IBTS and BITS, whose national
# gears are pooled here with the survey's standard one. Set UNIT to "Gear" to
# average by DATRAS's gear code instead.
#
# Each map is made for every season (both, Q1-Q2, Q3-Q4) and period (all years,
# the atlas's years 1977-2013 and the years since, each decade): the atlas
# pooled them all, the choice is this app's extension.
#
# Run from this folder:  Rscript build.R
# Writes data/atlas.parquet, data/presence.parquet, data/fished.parquet and
# data/meta.rds.

suppressPackageStartupMessages({
  library(dplyr)
  library(obus)
})

out <- Sys.getenv("OBUSATLAS_OUT", "data")
dir.create(out, showWarnings = FALSE, recursive = TRUE)

# The bottom-trawl surveys of the north-east Atlantic and the Baltic. Left out:
# Can-Mar (north-west Atlantic), BTS-GSA17 (Adriatic), IS-IDPS and NS-IDPS
# (pelagic trawls), NSSS (a sandeel dredge).
SURVEYS <- c(
  # Baltic
  "BITS", "SE-SOUND", "CODS-Q4",
  # North Sea, Skagerrak and Kattegat, eastern Channel
  "NS-IBTS", "BTS", "DYFS", "SNS", "NL-BSAS", "FR-CGFS",
  # Celtic Seas and the shelf edge to the west
  "SWC-IBTS", "SCOWCGFS", "SCOROC", "ROCKALL", "IE-IGFS", "IE-IAMS", "NIGFS",
  "SP-PORC", "FR-WCGFS", "DWS",
  # Bay of Biscay and the Iberian coast: the extension beyond the atlas
  "EVHOE", "BTS-VIII", "SP-NORTH", "PT-IBTS", "SP-ARSA"
)
# Fish, by WoRMS class in obus's species table
FISH <- c("Teleostei", "Elasmobranchii", "Holocephali", "Petromyzonti", "Chondrostei", "Myxini")
# Valid hauls, as the atlas reads them: V, and BITS's N (no oxygen), A
# (additional) and C (calibration) as subsets of V. I (invalid) and M (midwater)
# are not averaged; the presence maps take every haul, invalid ones included.
VALID <- c("V", "N", "A", "C")
# A tow under a third of its survey's median duration is not averaged (the
# atlas: under 10 minutes where the standard tow is 30, under 5 where it is 15).
SHORT <- 1 / 3
CELL  <- c(0.5, 0.25)
UNIT  <- "Survey"
CHUNK <- 60
# The atlas's abundance classes: average numbers per hour, a factor of 10 apart
BREAKS <- c(1e-4, 0.1, 1, 10, 100, 1000, 1e4, Inf)
CLASSES <- c("rare", "frequent", "regular", "common", "numerous", "abundant", "massive")

say <- function(...) message(format(Sys.time(), "%H:%M:%S"), "  ", sprintf(...))
t0 <- Sys.time()

med <- dr_con("HH") |>
  filter(Survey %in% !!SURVEYS, HaulDuration > 0) |>
  group_by(Survey) |>
  summarise(med_dur = median(HaulDuration, na.rm = TRUE), .groups = "drop") |>
  collect()

decades <- function(x) paste0(x, "s")

hh <- dr_con("HH") |>
  filter(Survey %in% !!SURVEYS) |>
  dr_add_cell(size = CELL) |>
  filter(!is.na(cell_lon), !is.na(cell_lat)) |>
  mutate(season = if_else(Quarter <= 2L, "Q1-Q2", "Q3-Q4"),
         decade = Year - Year %% 10L,
         unit   = !!rlang::sym(UNIT)) |>
  left_join(med, by = "Survey", copy = TRUE) |>
  mutate(short   = coalesce(HaulDuration > 0 & HaulDuration < med_dur * !!SHORT, FALSE),
         rate_ok = coalesce(DataType == "C", FALSE) | coalesce(HaulDuration > 0, FALSE),
         averaged = HaulValidity %in% !!VALID & !short) |>
  select(.id, Survey, Year, Quarter, season, decade, unit, cell_lon, cell_lat,
         HaulValidity, short, rate_ok, averaged, DataType, HaulDuration)

# The views: a step-1 group (one year, one season) belongs to its own season
# and to both; to all years, to its decade, and to the atlas's years
# (1977-2013) or the years since.
ATLAS_YEARS <- c(1977L, 2013L)
season_map <- tibble(season = c("Q1-Q2", "Q1-Q2", "Q3-Q4", "Q3-Q4"),
                     season_v = c("Q1-Q2", "All year", "Q3-Q4", "All year"))
years_v <- hh |> distinct(Year) |> collect() |> pull() |> sort()
period_map <- bind_rows(
  tibble(Year = years_v, period = "All years"),
  tibble(Year = years_v, period = decades(years_v - years_v %% 10L)),
  tibble(Year = years_v[years_v >= ATLAS_YEARS[1] & years_v <= ATLAS_YEARS[2]],
         period = paste0(ATLAS_YEARS[1], "-", ATLAS_YEARS[2], " (the atlas)")),
  tibble(Year = years_v[years_v > ATLAS_YEARS[2]], period = paste0(ATLAS_YEARS[2] + 1L, " on"))
)

# Which hauls entered each map, species aside: the cells fished, by view
haul_views <- hh |>
  inner_join(season_map, by = "season", copy = TRUE) |>
  inner_join(period_map, by = "Year", copy = TRUE)
fished <- haul_views |>
  group_by(season = season_v, period, cell_lon, cell_lat) |>
  summarise(n_hauls_all = n(),
            n_hauls   = sum(as.integer(averaged & rate_ok), na.rm = TRUE),
            n_units   = n_distinct(if_else(averaged & rate_ok, unit, NA_character_)),
            years     = paste0(min(Year, na.rm = TRUE), "-", max(Year, na.rm = TRUE)),
            .groups = "drop") |>
  collect()
units_by_cell <- haul_views |>
  filter(averaged, rate_ok) |>
  count(season = season_v, period, cell_lon, cell_lat, unit) |>
  collect() |>
  arrange(unit) |>
  group_by(season, period, cell_lon, cell_lat) |>
  summarise(units = paste0(unit, " (", n, ")", collapse = ", "), .groups = "drop")
fished <- left_join(fished, units_by_cell, by = c("season", "period", "cell_lon", "cell_lat"))
say("%d hauls, %d cells fished in some view", hh |> count() |> pull(), n_distinct(paste(fished$cell_lon, fished$cell_lat)))

# The fish species with a record in these hauls
fish <- dr_con("species") |>
  filter(class %in% !!FISH) |>
  select(Valid_Aphia, latin, english = species) |>
  collect()
spp <- dr_con("HL_summary") |>
  filter(Valid_Aphia %in% !!fish$Valid_Aphia) |>
  semi_join(hh, by = ".id") |>
  distinct(Valid_Aphia) |>
  pull()
fish <- filter(fish, Valid_Aphia %in% spp) |> arrange(latin)
# For a trial run: OBUSATLAS_ONLY="Gadus morhua,Merluccius merluccius"
only <- strsplit(Sys.getenv("OBUSATLAS_ONLY"), ",")[[1]]
if (length(only)) fish <- filter(fish, latin %in% only)
say("%d fish species", nrow(fish))

# Presence, from every haul, invalid ones included (the atlas's presence maps)
presence <- dr_con("HL_summary") |>
  filter(Valid_Aphia %in% !!fish$Valid_Aphia) |>
  distinct(.id, Valid_Aphia) |>
  inner_join(haul_views |> select(.id, season = season_v, period, cell_lon, cell_lat, averaged),
             by = ".id") |>
  group_by(Valid_Aphia, season, period, cell_lon, cell_lat) |>
  summarise(n_present = n(),
            n_present_averaged = sum(as.integer(averaged), na.rm = TRUE),
            .groups = "drop") |>
  collect() |>
  left_join(fish |> select(Valid_Aphia, latin), by = "Valid_Aphia") |>
  left_join(fished |> select(season, period, cell_lon, cell_lat, n_hauls_all),
            by = c("season", "period", "cell_lon", "cell_lat")) |>
  select(latin, season, period, cell_lon, cell_lat, n_present, n_hauls_all, n_present_averaged)
say("presence: %d rows", nrow(presence))

# The averaged hauls, for dr_add_catch()
hh_avg <- hh |> filter(averaged)

atlas_chunk <- function(sp) {
  catch <- dr_add_catch(hh_avg, sp) |>
    mutate(rate = n_totalnumber_hour)
  # Step 1: by cell, year, season and survey. obus's rules: a haul with no
  # defined rate is left out; a haul that caught the species but gave no
  # number is unknown, and where every catch in the group is, the mean is NA.
  step1 <- catch |>
    group_by(latin, cell_lon, cell_lat, Year, season, decade, unit) |>
    summarise(n_known   = sum(as.integer(!is.na(rate)), na.rm = TRUE),
              total     = sum(rate, na.rm = TRUE),
              n_unknown = sum(as.integer(present & rate_ok & is.na(rate)), na.rm = TRUE),
              n_counted = sum(as.integer(present & !is.na(rate)), na.rm = TRUE),
              .groups = "drop") |>
    mutate(uncounted = n_unknown > 0 & n_counted == 0,
           m1 = if_else(n_known > 0 & !uncounted, total / n_known, NA_real_))
  # Step 2: by cell and survey, over the years and seasons of a view
  step2 <- step1 |>
    inner_join(season_map, by = "season", copy = TRUE) |>
    inner_join(period_map, by = "Year", copy = TRUE) |>
    group_by(latin, cell_lon, cell_lat, unit, season = season_v, period) |>
    summarise(m2 = mean(m1, na.rm = TRUE),
              n_groups = sum(as.integer(!is.na(m1)), na.rm = TRUE),
              n_uncounted = sum(as.integer(uncounted), na.rm = TRUE),
              .groups = "drop")
  # Step 3: by cell, over surveys, each counting once
  step3 <- step2 |>
    group_by(latin, cell_lon, cell_lat, season, period) |>
    summarise(cpue = mean(m2, na.rm = TRUE),
              n_units = sum(as.integer(!is.na(m2)), na.rm = TRUE),
              n_uncounted = sum(n_uncounted, na.rm = TRUE),
              .groups = "drop") |>
    filter(coalesce(cpue, 0) > 0 | n_uncounted > 0)
  keep <- compute(step3)
  # Each survey's own mean in the cells kept, for the click
  by_unit <- step2 |>
    semi_join(keep, by = c("latin", "cell_lon", "cell_lat", "season", "period")) |>
    filter(!is.na(m2)) |>
    select(latin, cell_lon, cell_lat, season, period, unit, m2) |>
    collect()
  list(cells = collect(keep), by_unit = by_unit)
}

chunks <- split(fish$Valid_Aphia, ceiling(seq_along(fish$Valid_Aphia) / CHUNK))
res <- vector("list", length(chunks))
for (i in seq_along(chunks)) {
  res[[i]] <- atlas_chunk(chunks[[i]])
  say("chunk %d of %d: %d cells", i, length(chunks), nrow(res[[i]]$cells))
}
cells   <- bind_rows(lapply(res, `[[`, "cells"))
by_unit <- bind_rows(lapply(res, `[[`, "by_unit"))

fmt <- function(x) trimws(formatC(signif(x, 3), format = "fg", digits = 3, big.mark = ","))
by_unit_txt <- by_unit |>
  arrange(unit) |>
  group_by(latin, cell_lon, cell_lat, season, period) |>
  summarise(by_survey = paste0(unit, " ", fmt(m2), collapse = "; "), .groups = "drop")

atlas <- cells |>
  left_join(by_unit_txt, by = c("latin", "cell_lon", "cell_lat", "season", "period")) |>
  left_join(fished |> select(season, period, cell_lon, cell_lat, n_hauls, n_units_fished = n_units, years),
            by = c("season", "period", "cell_lon", "cell_lat")) |>
  mutate(class = case_when(is.na(cpue) | cpue == 0 ~ "caught, not counted",
                           cpue < BREAKS[1] ~ NA_character_,
                           .default = as.character(cut(cpue, c(BREAKS), labels = CLASSES, right = FALSE)))) |>
  filter(!is.na(class)) |>
  mutate(class = factor(class, levels = c(CLASSES, "caught, not counted"))) |>
  select(latin, season, period, cell_lon, cell_lat, cpue, class, n_hauls, n_units, by_survey, years)

arrow::write_parquet(atlas, file.path(out, "atlas.parquet"))
arrow::write_parquet(presence, file.path(out, "presence.parquet"))
arrow::write_parquet(fished, file.path(out, "fished.parquet"))
arrow::write_parquet(fish, file.path(out, "species.parquet"))
saveRDS(list(
  built = Sys.time(),
  obus = as.character(packageVersion("obus")),
  obus_sha = packageDescription("obus")$RemoteSha,
  tables = obus:::DR_WEB,
  surveys = SURVEYS, valid = VALID, short = SHORT, cell = CELL, unit = UNIT, atlas_years = ATLAS_YEARS,
  breaks = BREAKS, classes = CLASSES
), file.path(out, "meta.rds"))
say("done: %d atlas cells, %d presence cells, in %.1f min", nrow(atlas), nrow(presence),
    as.numeric(difftime(Sys.time(), t0, units = "mins")))
