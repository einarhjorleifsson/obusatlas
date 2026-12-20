# check_build.R — the stored atlas against the three steps redone by hand,
# in memory, from obus's dr_add_catch() for a sample of species, cells and views.
#
# Run from this folder after build.R:  Rscript check_build.R

suppressPackageStartupMessages({
  library(dplyr)
  library(obus)
})

meta  <- readRDS("data/meta.rds")
atlas <- arrow::read_parquet("data/atlas.parquet")

set.seed(20261220)
cases <- bind_rows(
  atlas |> filter(season == "All year", period == "All years") |> slice_sample(n = 4),
  atlas |> filter(season != "All year", period != "All years") |> slice_sample(n = 4),
  atlas |> filter(grepl(";", by_survey)) |> slice_sample(n = 4),
  atlas |> filter(grepl("the atlas| on$", period)) |> slice_sample(n = 4)
)

med <- dr_con("HH") |>
  filter(Survey %in% !!meta$surveys, HaulDuration > 0) |>
  group_by(Survey) |>
  summarise(med_dur = median(HaulDuration, na.rm = TRUE), .groups = "drop") |>
  collect()

by_hand <- function(sp, lon, lat, season, period) {
  h <- dr_con("HH") |>
    filter(Survey %in% !!meta$surveys) |>
    dr_add_cell(size = meta$cell) |>
    filter(abs(cell_lon - !!lon) < 1e-9, abs(cell_lat - !!lat) < 1e-9) |>
    collect() |>
    left_join(med, by = "Survey") |>
    mutate(season = ifelse(Quarter <= 2, "Q1-Q2", "Q3-Q4"),
           decade = paste0(Year - Year %% 10, "s"),
           short = !is.na(HaulDuration) & HaulDuration > 0 & HaulDuration < med_dur * meta$short) |>
    filter(HaulValidity %in% meta$valid, !short)
  if (season != "All year") h <- h[h$season == season, ]
  yrs <- meta$atlas_years
  keep <- switch(period,
    "All years" = rep(TRUE, nrow(h)),
    if (grepl("the atlas", period)) h$Year >= yrs[1] & h$Year <= yrs[2]
    else if (grepl(" on$", period)) h$Year > yrs[2]
    else h$decade == period)
  h <- h[keep, ]
  catch <- dr_add_catch(h, sp)
  # step 1: mean over the hauls with a known rate, by year, season and survey
  s1 <- aggregate(n_totalnumber_hour ~ Year + season + Survey, data = catch, FUN = mean)
  # step 2: mean over years and seasons, by survey; step 3: mean over surveys
  s2 <- aggregate(n_totalnumber_hour ~ Survey, data = s1, FUN = mean)
  mean(s2$n_totalnumber_hour)
}

cases$by_hand <- mapply(by_hand, cases$latin, cases$cell_lon, cases$cell_lat, cases$season, cases$period)
cases$rel_diff <- abs(cases$by_hand - cases$cpue) / cases$cpue
print(cases |> select(latin, season, period, cell_lon, cell_lat, cpue, by_hand, rel_diff, by_survey) |>
        as.data.frame(), digits = 4)
stopifnot(all(cases$rel_diff < 1e-9))
cat("All", nrow(cases), "cases agree.\n")
