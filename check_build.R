# check_build.R — the stored atlas against the three steps redone by hand,
# in memory, from obus's dr_add_catch() for a sample of species, cells and views:
# fish, and invertebrates with their zeros only where they were looked for (the
# survey, year, quarter and country reported the taxon in some haul), and the
# atlas's pooled groups (each haul's rate the sum of its members', unknown where
# any member's is); in numbers and in weight, the weight without the surveys,
# years, quarters and countries that caught the taxon (any member, for a
# pooled group) but weighed it in fewer than meta$weighed of those hauls; as
# occurrence; in numbers where caught; as the mean length, from HL_length; and
# as the change, its two means. The new measures' absent cells are numbers'
# own, checked there, and are not sampled again.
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
  if (m %in% c("caught", "length", "change")) inv <- filter(inv, class != "absent")
  bind_rows(
    fish |> filter(season == "All year") |> slice_sample(n = 4),
    fish |> filter(season == names(meta$halves)[1]) |> slice_sample(n = 4),
    fish |> filter(n_units > 1, !grepl("pooled", latin)) |> slice_sample(n = 4),
    fish |> filter(season == names(meta$halves)[2]) |> slice_sample(n = 4),
    inv |> filter(class != "absent", n_units > 1) |> slice_sample(n = 4),
    inv |> filter(class != "absent", season != "All year") |> slice_sample(n = 4),
    inv |> filter(class == "absent") |> slice_sample(n = 4),
    fish |> filter(n_units > 2) |> slice_sample(n = 2),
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

# the mean length: each haul's catch per hour at length, at the classes'
# midpoints, in the taxon's own length type (records with none kept); a haul
# left out where any of it is unknown
length_by_hand <- function(h, aphia) {
  per_haul <- dr_con("HL_length") |>
    filter(Valid_Aphia %in% !!aphia, .id %in% !!h$.id) |>
    select(.id, Valid_Aphia, length_cm, accuracy, LengthType, n_hour) |>
    collect() |>
    left_join(meta$len_types, by = "Valid_Aphia") |>
    filter(is.na(LengthType) | is.na(main_type) | LengthType == main_type) |>
    group_by(.id) |>
    summarise(ok = all(!is.na(n_hour) & !is.na(length_cm) & !is.na(accuracy)),
              s_n = sum(n_hour, na.rm = TRUE), s_nl = sum(n_hour * (length_cm + accuracy / 2), na.rm = TRUE)) |>
    filter(ok, s_n > 0) |>
    inner_join(h, by = ".id") |>
    filter(DataType %in% "C" | coalesce(HaulDuration > 0, FALSE))
  s1 <- per_haul |> group_by(Year, season, Survey) |> summarise(m1 = sum(s_nl) / sum(s_n), .groups = "drop")
  mean(group_by(s1, Survey) |> summarise(m2 = mean(m1)) |> pull(m2))
}

by_hand <- function(sp, aphia, group, measure, lon, lat, season, period) {
  h <- dr_con("HH") |>
    filter(Survey %in% !!meta$surveys, between(Year, !!meta$years[1], !!meta$years[2])) |>
    dr_add_cell(size = meta$cell) |>
    filter(abs(cell_lon - !!lon) < 1e-9, abs(cell_lat - !!lat) < 1e-9) |>
    collect()
  if (group == "invertebrate") h <- semi_join(h, looked_for(aphia), by = c("Survey", "Year", "Quarter", "Country"))
  if (measure == "weight") h <- anti_join(h, unweighed(aphia), by = c("Survey", "Year", "Quarter", "Country"))
  if (nrow(h) == 0) return(c(v = NA_real_, b = NA_real_, f = NA_real_))
  h <- h |>
    left_join(med, by = "Survey") |>
    mutate(season = ifelse(Quarter %in% meta$halves[[1]], names(meta$halves)[1], names(meta$halves)[2]),
           short = !is.na(HaulDuration) & HaulDuration > 0 & HaulDuration < med_dur * meta$short) |>
    filter(HaulValidity %in% meta$valid, !short)
  if (season != "All year") h <- h[h$season == season, ]
  if (measure == "length") return(c(v = length_by_hand(h, aphia), b = NA_real_, f = NA_real_))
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
  # where caught: over the hauls that caught it with a number alone
  s1 <- catch |>
    group_by(Year, season, Survey) |>
    summarise(m1 = if (measure == "caught") {
                     if (any(present & !is.na(rate))) mean(rate[present & !is.na(rate)]) else NA_real_
                   } else if (any(present & rate_ok & is.na(rate)) && !any(present & !is.na(rate))) NA_real_
                   else mean(rate, na.rm = TRUE), .groups = "drop") |>
    filter(is.finite(m1))
  # the change: by survey within each half, the surveys that fished the cell in
  # meta$min_years years of each, then each half's mean over them
  if (measure == "change") {
    s2 <- s1 |>
      mutate(half = if_else(Year <= meta$split, "b", "f")) |>
      group_by(Survey, half) |>
      summarise(m2 = mean(m1), years = n_distinct(Year), .groups = "drop") |>
      group_by(Survey) |>
      filter(sum(half == "b" & years >= meta$min_years) == 1, sum(half == "f" & years >= meta$min_years) == 1) |>
      ungroup()
    return(c(v = NA_real_, b = mean(s2$m2[s2$half == "b"]), f = mean(s2$m2[s2$half == "f"])))
  }
  # step 2: mean over years and seasons, by survey; step 3: mean over surveys
  s2 <- s1 |> group_by(Survey) |> summarise(m2 = mean(m1), .groups = "drop")
  c(v = mean(s2$m2), b = NA_real_, f = NA_real_)
}

hand <- t(mapply(by_hand, cases$latin, cases$aphia, cases$group, cases$measure, cases$cell_lon,
                  cases$cell_lat, cases$season, cases$period))
cases$by_hand <- hand[, "v"]
cases$b_hand <- hand[, "b"]
cases$f_hand <- hand[, "f"]
# relative, or absolute where the stored mean is 0; the change by its two means
rel <- function(x, y) abs(x - y) / pmax(y, 1)
cases$diff <- if_else(cases$measure == "change",
                      pmax(rel(cases$b_hand, cases$before), rel(cases$f_hand, cases$after)),
                      rel(cases$by_hand, cases$cpue))
print(cases |> select(measure, group, latin, season, cell_lon, cell_lat, class, cpue, by_hand, before, b_hand,
                      after, f_hand, diff) |>
        as.data.frame(), digits = 4)
stopifnot(all(cases$diff < 1e-9))
cat("All", nrow(cases), "cases agree.\n")
