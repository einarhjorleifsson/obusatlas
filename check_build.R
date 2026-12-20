# check_build.R — the stored atlas against the three steps redone by hand,
# in memory, from obus's dr_add_catch() for a sample of species, cells and views:
# fish, and invertebrates with their zeros only where they were looked for (the
# survey, year, quarter and country reported the taxon in some haul), and the
# atlas's pooled groups (each haul's rate the sum of its members', unknown where
# any member's is); in numbers and in weight, the weight without the surveys,
# years, quarters and countries that caught the taxon (any member, for a
# pooled group) but weighed it in fewer than meta$weighed of those hauls.
#
# Run from this folder after build.R:  Rscript check_build.R

suppressPackageStartupMessages({
  library(dplyr)
  library(obus)
})

dir   <- Sys.getenv("OBUSATLAS_DATA", "data")
meta  <- readRDS(file.path(dir, "meta.rds"))
taxa  <- arrow::read_parquet(file.path(dir, "species.parquet"))
atlas <- arrow::read_parquet(file.path(dir, "atlas.parquet")) |>
  left_join(taxa |> select(latin, Valid_Aphia, group, rank, english), by = "latin") |>
  filter(class != "caught, not counted")
set.seed(20261220)
cases <- bind_rows(lapply(names(meta$measures), function(m) {
  fish <- filter(atlas, group == "fish", measure == m)
  inv  <- filter(atlas, group == "invertebrate", measure == m)
  bind_rows(
    fish |> filter(season == "All year") |> slice_sample(n = 4),
    fish |> filter(season == names(meta$halves)[1]) |> slice_sample(n = 4),
    fish |> filter(n_units > 1, !grepl("pooled", latin)) |> slice_sample(n = 4),
    fish |> filter(season == names(meta$halves)[2]) |> slice_sample(n = 4),
    inv |> filter(class != "absent", n_units > 1) |> slice_sample(n = 4),
    inv |> filter(class != "absent", season != "All year") |> slice_sample(n = 4),
    inv |> filter(class == "absent") |> slice_sample(n = 4),
    fish |> filter(rank == "pooled") |> slice_sample(n = 6)
  )
}))
# a pooled group's members, as build.R stored them
members <- function(rank, english, aphia) {
  if (rank != "pooled") return(aphia)
  taxa$Valid_Aphia[taxa$latin %in% strsplit(english, ", ")[[1]] & taxa$rank != "pooled"]
}
cases$aphia <- Map(members, cases$rank, cases$english, cases$Valid_Aphia)

med <- dr_con("HH") |>
  filter(Survey %in% !!meta$surveys, between(Year, !!meta$years[1], !!meta$years[2]), HaulDuration > 0) |>
  group_by(Survey) |>
  summarise(med_dur = median(HaulDuration, na.rm = TRUE), .groups = "drop") |>
  collect()

# where an invertebrate was looked for
looked_for <- function(aphia) {
  dr_con("HL_summary") |>
    filter(Valid_Aphia == !!aphia) |>
    distinct(.id) |>
    inner_join(dr_con("HH") |> filter(Survey %in% !!meta$surveys), by = ".id") |>
    distinct(Survey, Year, Quarter, Country) |>
    collect()
}

# where a taxon (any member of a pooled group) was caught and not weighed: the
# submissions that gave its weight in fewer than meta$weighed of their catches
unweighed <- function(aphia) {
  dr_con("HL_summary") |>
    filter(Valid_Aphia %in% !!aphia) |>
    inner_join(dr_con("HH") |>
                 filter(Survey %in% !!meta$surveys, between(Year, !!meta$years[1], !!meta$years[2])) |>
                 select(.id, Country), by = ".id") |>
    collect() |>
    group_by(Valid_Aphia, .id, Survey, Year, Quarter, Country) |>
    summarise(w = any(!is.na(w_haul)), .groups = "drop") |>
    group_by(Valid_Aphia, Survey, Year, Quarter, Country) |>
    summarise(share = mean(w), .groups = "drop") |>
    filter(share < meta$weighed) |>
    distinct(Survey, Year, Quarter, Country)
}

by_hand <- function(sp, aphia, group, measure, lon, lat, season, period) {
  h <- dr_con("HH") |>
    filter(Survey %in% !!meta$surveys, between(Year, !!meta$years[1], !!meta$years[2])) |>
    dr_add_cell(size = meta$cell) |>
    filter(abs(cell_lon - !!lon) < 1e-9, abs(cell_lat - !!lat) < 1e-9) |>
    collect()
  if (group == "invertebrate") h <- semi_join(h, looked_for(aphia), by = c("Survey", "Year", "Quarter", "Country"))
  if (measure == "weight") h <- anti_join(h, unweighed(aphia), by = c("Survey", "Year", "Quarter", "Country"))
  if (nrow(h) == 0) return(NA_real_)
  h <- h |>
    left_join(med, by = "Survey") |>
    mutate(season = ifelse(Quarter %in% meta$halves[[1]], names(meta$halves)[1], names(meta$halves)[2]),
           short = !is.na(HaulDuration) & HaulDuration > 0 & HaulDuration < med_dur * meta$short) |>
    filter(HaulValidity %in% meta$valid, !short)
  if (season != "All year") h <- h[h$season == season, ]
  col <- meta$measures[[measure]]
  k <- if (measure == "weight") 1000 else 1
  catch <- dr_add_catch(h, aphia) |>
    group_by(.id, Year, season, Survey, DataType, HaulDuration) |>
    summarise(rate = if (anyNA(.data[[col]])) NA_real_ else sum(.data[[col]]) / k,
              present = any(present %in% TRUE), .groups = "drop") |>
    mutate(rate_ok = DataType %in% "C" | coalesce(HaulDuration > 0, FALSE))
  # occurrence: caught or not, in the hauls with a rate
  if (measure == "occurrence") catch <- mutate(catch, rate = if_else(rate_ok, as.numeric(present), NA_real_))
  # step 1: mean over the hauls with a known rate, by year, season and survey;
  # none where it was caught only in hauls that gave no number (obus's rule:
  # caught and not counted is not caught at zero)
  s1 <- catch |>
    group_by(Year, season, Survey) |>
    summarise(m1 = if (any(present & rate_ok & is.na(rate)) && !any(present & !is.na(rate))) NA_real_
                   else mean(rate, na.rm = TRUE), .groups = "drop") |>
    filter(is.finite(m1))
  # step 2: mean over years and seasons, by survey; step 3: mean over surveys
  s2 <- s1 |> group_by(Survey) |> summarise(m2 = mean(m1), .groups = "drop")
  mean(s2$m2)
}

cases$by_hand <- mapply(by_hand, cases$latin, cases$aphia, cases$group, cases$measure, cases$cell_lon,
                        cases$cell_lat, cases$season, cases$period)
# relative, or absolute where the stored mean is 0
cases$diff <- abs(cases$by_hand - cases$cpue) / pmax(cases$cpue, 1)
print(cases |> select(measure, group, latin, season, cell_lon, cell_lat, class, cpue, by_hand, diff) |>
        as.data.frame(), digits = 4)
stopifnot(all(cases$diff < 1e-9))
cat("All", nrow(cases), "cases agree.\n")
