# build.R — the Fish Atlas's distribution maps, for every fish and invertebrate
# taxon in DATRAS's bottom-trawl surveys from the Baltic to the Gulf of Cádiz.
#
# The method is Heessen, Daan & Ellis (eds) 2015, *Fish atlas of the Celtic Sea,
# North Sea, and Baltic Sea*, ch. 5.3.2 (imbus/DATRAS/external/Heessen 2015 Fish
# atlas - Ch5.pdf). The catch of each haul, per hour, is obus's
# (dr_add_catch(): the submitted totals, its zeros and its NA rules). What this
# script adds is the atlas's averaging, in three steps, per sub-rectangle (a
# quarter of an ICES rectangle, 0.5° x 0.25°):
#   1. the mean over hauls by year, season and survey;
#   2. the mean of those over the years and seasons of a survey;
#   3. the mean of those over surveys: each survey counts once, whatever its
#      number of hauls, so its gear's catchability enters the average as it is.
# The atlas says "gear" where this says survey: its surveys are named by gear
# type (beam trawl, GOV, baca, Pandalus trawl, TV-3; ch. 5.3.5), and it does not
# say whether it told beam widths apart. A DATRAS survey can hold several gears,
# pooled here within the survey: national gears in the early years of NS-IBTS
# and BITS; 4 m beams (BE, GB), a 7 m (DE) and an 8 m (NL) in BTS; 3 m and 6 m
# in DYFS. Set UNIT to "Gear" to average by DATRAS's gear code instead.
#
# Each map is made for the whole year and for each half (YEARS and HALVES below),
# over one span of years.
#
# Invertebrates are mapped as the fish are, but for their zeros. The surveys
# began recording invertebrates at different times, by survey and by country
# within a survey (FR-CGFS from 2014, NS-IBTS's countries between 1972 and
# 1990, NL-BSAS never), and HH's BycatchSpeciesCode does not say so: it gives
# "all species" on nearly every haul. A haul is a zero for an invertebrate only
# where its survey, year, quarter and country reported that taxon in some haul;
# elsewhere it was not looked for, and is left out of the means. A cell fished
# where it was never looked for is "not recorded", told apart from a zero.
#
# Each map is made twice: in numbers per hour, as the atlas, and in weight per
# hour (kg), from the submitted catch weights; none is predicted from lengths.
# Some surveys weigh few taxa or none (DYFS, SNS), others skip some years (BTS
# before 2007, SWC-IBTS before 2011), and HH does not say so. A survey, year,
# quarter and country that caught a taxon but weighed it in fewer than WEIGHED of
# those hauls leaves that taxon's weight map, its zeros with its catches;
# otherwise its zeros would count while its catches could not, pulling the mean
# down. A survey that never caught the taxon keeps its hauls: what was not
# caught weighs nothing, weighed or not.
#
# And a third time as occurrence, the probability of capture: each haul 1 where
# it caught the taxon and 0 where it did not, by the same three steps, so the
# share of hauls that caught it with each survey counting once. It takes the
# hauls the catch maps average (a valid haul with no rate, of which there is
# about one, left out as there), and a record with no number counts as caught.
#
# Three more measures, each by the same three steps, so each survey counts once:
# - the catch where caught: numbers per hour over the hauls that caught the
#   taxon alone, so that a taxon caught rarely in large numbers is told from one
#   caught often in small;
# - the mean length (cm), from obus's HL_length: in each year, season and
#   survey, the mean length of the catch per hour, at the midpoints of the
#   length classes; then the mean of those over years and seasons, and over
#   surveys. A taxon keeps the length type it is mostly measured in (records
#   with no type kept), the rest left out. A haul whose lengths cannot be raised
#   (no sub-sampling factor, no duration) is left out. Each taxon's classes are
#   its own: the sevenths of its cell means over the whole year;
# - the change in numbers per hour, the later half of the years against the
#   earlier, by survey: a survey enters a cell only where it fished it in at
#   least MIN_YEARS years of each half, so that a change is never one survey
#   against another; the cell's change is the mean over those surveys of the
#   later half against the mean of the earlier.
# Where an invertebrate was looked for and not caught, each is absent, as in
# numbers.
#
# Run from this folder:  Rscript build.R
# Writes data/atlas.parquet, data/presence.parquet, data/fished.parquet,
# data/species.parquet and data/meta.rds.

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
# Fish, by WoRMS class in obus's species table; invertebrates, every other
# phylum, with the tunicates and the lancelets. The birds and mammals are left out.
FISH <- c("Teleostei", "Elasmobranchii", "Holocephali", "Petromyzonti", "Chondrostei", "Myxini")
INVERTEBRATE_CHORDATES <- c("Ascidiacea", "Thaliacea", "Appendicularia", "Leptocardii")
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
# The years mapped: one span, the recent decades
YEARS <- c(2004L, 2025L)
# The halves of the year, by DATRAS's Quarter (the survey's quarter, not the
# month's, so that a survey is never split): the atlas's winter/spring and
# summer/autumn, for its reasons, which hold for 2004-2025 too. Few surveys run
# in Q2, and Q3 and Q4 surveys often run across 1 October. Q4-Q1 and Q2-Q3 would
# put both BITS surveys, EVHOE, SP-NORTH, PT-IBTS, IE-IGFS and SWC-IBTS in the
# winter half, so the summer half would hold almost nothing outside the North
# Sea, and comparing the halves would compare areas rather than seasons.
HALVES <- list("Q1-Q2" = 1:2, "Q3-Q4" = 3:4)
stopifnot(length(HALVES) == 2, setequal(unlist(HALVES), 1:4))

# The measures, each obus's rate per haul: numbers per hour, and weight per
# hour (w_hour, in g; mapped in kg). WEIGHED: the share of a submission's hauls
# that caught a taxon that must carry its weight for the submission to enter
# that taxon's weight map (per taxon, the catches weighed are all or none in
# most submissions)
MEASURES <- c(numbers = "n_totalnumber_hour", weight = "w_hour", occurrence = "present",
              caught = "n_totalnumber_hour", length = "n_hour", change = "n_totalnumber_hour")
WEIGHED <- 0.9
# Occurrence's classes, the share of hauls that caught the taxon: finer where
# most cells are, at the low end
OCC_BREAKS <- c(0, 0.05, 0.1, 0.2, 0.4, 0.6, 0.8, Inf)
OCC_CLASSES <- c("under 5%", "5-10%", "10-20%", "20-40%", "40-60%", "60-80%", "80-100%")
# The mean length's classes, each taxon's own (LEN_BREAKS, below)
LEN_CLASSES <- paste("length", 1:7)
# The change: the years to SPLIT against those after; a survey compared where it
# fished the cell in MIN_YEARS years of each half; classes by the ratio of the
# later mean to the earlier, and where the taxon was caught in one half only
SPLIT <- YEARS[1] + (YEARS[2] - YEARS[1] + 1) %/% 2 - 1
MIN_YEARS <- 3
CHANGE_BREAKS <- c(1 / 3, 2 / 3, 1.5, 3)
CHANGE_CLASSES <- c("before only", "down 3x or more", "down 1.5-3x", "about the same", "up 1.5-3x",
                    "up 3x or more", "after only")
PERIOD <- paste0(YEARS[1], "-", YEARS[2])
# The atlas's groups of species hard to tell apart (Heessen et al. 2015, Table
# 5.1), each offered pooled beside its species: the species the table lists, the
# records of their genus, and of the family where the atlas's account is the
# family; for a genus the table lists, every species of it. The atlas's names as
# WoRMS now has them: Liza ramada and L. aurata are Chelon, Hippocampus
# ramulosus is H. guttulatus, Gobiusculus flavescens is a Pomatoschistus. Gobiidae
# records are in none of the goby groups, which they would not tell apart.
POOLED <- list(
  list(latin = "Mustelus \u00b7 pooled", members = c("Mustelus mustelus", "Mustelus asterias", "Mustelus")),
  list(latin = "Alosa \u00b7 pooled", members = c("Alosa alosa", "Alosa fallax", "Alosa")),
  list(latin = "Argentina \u00b7 pooled", members = c("Argentina silus", "Argentina sphyraena", "Argentina")),
  list(latin = "Alepocephalus \u00b7 pooled",
       members = c("Alepocephalus bairdii", "Alepocephalus rostratus", "Alepocephalus", "Alepocephalidae")),
  list(latin = "Paralepididae \u00b7 pooled",
       members = c("Arctozenus risso", "Paralepis coregonoides", "Arctozenus", "Paralepis", "Paralepididae")),
  list(latin = "Lepadogaster \u00b7 pooled", members = c("Lepadogaster candolii", "Lepadogaster lepadogaster", "Lepadogaster")),
  list(latin = "Gaidropsarus \u00b7 pooled",
       members = c("Gaidropsarus macrophthalmus", "Gaidropsarus mediterraneus", "Gaidropsarus vulgaris", "Gaidropsarus")),
  list(latin = "Echiodon \u00b7 pooled", members = c("Echiodon dentatus", "Echiodon drummondii", "Echiodon")),
  list(latin = "Atherina \u00b7 pooled", members = c("Atherina boyeri", "Atherina presbyter", "Atherina")),
  list(latin = "Syngnathus \u00b7 pooled",
       members = c("Syngnathus rostellatus", "Syngnathus acus", "Syngnathus typhle", "Nerophis ophidion",
                   "Syngnathus", "Nerophis")),
  list(latin = "Hippocampus \u00b7 pooled", members = c("Hippocampus hippocampus", "Hippocampus guttulatus", "Hippocampus")),
  list(latin = "Sebastes \u00b7 pooled", members = c("Sebastes norvegicus", "Sebastes mentella", "Sebastes")),
  list(latin = "Liparis \u00b7 pooled", members = c("Liparis liparis", "Liparis montagui", "Liparis")),
  list(latin = "Mugilidae \u00b7 pooled",
       members = c("Chelon labrosus", "Chelon ramada", "Chelon auratus", "Chelon", "Liza", "Mugilidae")),
  list(latin = "Ammodytidae \u00b7 pooled", members = "Ammodytidae", genera = c("Ammodytes", "Gymnammodytes", "Hyperoplus")),
  list(latin = "Aphia \u00b7 translucent gobies pooled", members = c("Aphia minuta", "Crystallogobius linearis", "Crystallogobius")),
  list(latin = "Pomatoschistus \u00b7 small gobies pooled", genera = c("Pomatoschistus", "Buenia", "Gobiusculus")),
  list(latin = "Gobius \u00b7 large gobies pooled", genera = c("Gobius", "Neogobius", "Lesueurigobius", "Thorogobius")),
  list(latin = "Triglops \u00b7 pooled", members = c("Triglops pingelii", "Triglops murrayi", "Triglops"))
)

# The atlas's abundance classes: average numbers per hour, a factor of 10 apart
BREAKS <- c(1e-4, 0.1, 1, 10, 100, 1000, 1e4, Inf)
CLASSES <- c("rare", "frequent", "regular", "common", "numerous", "abundant", "massive")

say <- function(...) message(format(Sys.time(), "%H:%M:%S"), "  ", sprintf(...))
t0 <- Sys.time()

med <- dr_con("HH") |>
  filter(Survey %in% !!SURVEYS, between(Year, !!YEARS[1], !!YEARS[2]), HaulDuration > 0) |>
  group_by(Survey) |>
  summarise(med_dur = median(HaulDuration, na.rm = TRUE), .groups = "drop") |>
  collect()

hh <- dr_con("HH") |>
  filter(Survey %in% !!SURVEYS, between(Year, !!YEARS[1], !!YEARS[2])) |>
  dr_add_cell(size = CELL) |>
  filter(!is.na(cell_lon), !is.na(cell_lat)) |>
  mutate(season = if_else(Quarter %in% !!HALVES[[1]], !!names(HALVES)[1], !!names(HALVES)[2]),
         unit   = !!rlang::sym(UNIT)) |>
  left_join(med, by = "Survey", copy = TRUE) |>
  mutate(short   = coalesce(HaulDuration > 0 & HaulDuration < med_dur * !!SHORT, FALSE),
         rate_ok = coalesce(DataType == "C", FALSE) | coalesce(HaulDuration > 0, FALSE),
         averaged = HaulValidity %in% !!VALID & !short) |>
  select(.id, Survey, Year, Quarter, Country, season, unit, cell_lon, cell_lat,
         HaulValidity, short, rate_ok, averaged, DataType, HaulDuration)

# The views: a step-1 group (one year, one half) belongs to its own half and
# to the whole year, over the one span of years
season_map <- tibble(season = rep(names(HALVES), each = 2),
                     season_v = as.vector(rbind(names(HALVES), "All year")))
years_v <- hh |> distinct(Year) |> collect() |> pull() |> sort()
period_map <- tibble(Year = years_v, period = PERIOD)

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
# Who fished each cell, for its popup: each survey's countries and their hauls
# (every haul, invalid ones too, as n_hauls_all), the most hauls first
fished_by <- haul_views |>
  count(season = season_v, period, cell_lon, cell_lat, Survey, Country) |>
  collect() |>
  arrange(desc(n), Country) |>
  group_by(season, period, cell_lon, cell_lat, Survey) |>
  summarise(countries = paste(Country, n, collapse = ", "), n = sum(n), .groups = "drop") |>
  arrange(desc(n), Survey) |>
  group_by(season, period, cell_lon, cell_lat) |>
  summarise(fished_by = paste0(Survey, ": ", countries, collapse = "; "), .groups = "drop")
fished <- left_join(fished, fished_by, by = c("season", "period", "cell_lon", "cell_lat"))
say("%d hauls, %d cells fished in some view", hh |> count() |> pull(), n_distinct(paste(fished$cell_lon, fished$cell_lat)))

# The fish and invertebrate taxa with a record in these hauls, each with its
# rank and the number of hauls that recorded it (every haul, invalid ones too)
taxa <- dr_con("species") |>
  mutate(group = case_when(kingdom != "Animalia" ~ NA_character_,   # algae and diatoms are not invertebrates
                           class %in% !!FISH ~ "fish",
                           phylum != "Chordata" | class %in% !!INVERTEBRATE_CHORDATES |
                             latin == "Tunicata" ~ "invertebrate")) |>
  filter(!is.na(group)) |>
  select(Valid_Aphia, latin, english = species, group, rank) |>
  collect()
records <- dr_con("HL_summary") |>
  filter(Valid_Aphia %in% !!taxa$Valid_Aphia) |>
  distinct(.id, Valid_Aphia) |>
  semi_join(hh, by = ".id")
hauls_by_taxon <- records |> count(Valid_Aphia, name = "hauls") |> collect()
taxa <- inner_join(taxa, hauls_by_taxon, by = "Valid_Aphia") |> arrange(group, latin)
# the maps are keyed by name: two taxa with one name (a homonym across kingdoms) would be drawn as one
stopifnot(!anyDuplicated(taxa$latin))
# For a trial run: OBUSATLAS_ONLY="Gadus morhua,Merluccius merluccius"
only <- strsplit(Sys.getenv("OBUSATLAS_ONLY"), ",")[[1]]
if (length(only)) taxa <- filter(taxa, latin %in% only)
say("%d fish and %d invertebrate taxa", sum(taxa$group == "fish"), sum(taxa$group == "invertebrate"))

# Where each invertebrate was looked for: the surveys, years, quarters and
# countries that reported it in some haul
reported <- records |>
  filter(Valid_Aphia %in% !!taxa$Valid_Aphia[taxa$group == "invertebrate"]) |>
  inner_join(hh |> select(.id, Survey, Year, Quarter, Country), by = ".id") |>
  distinct(Valid_Aphia, Survey, Year, Quarter, Country) |>
  compute()

# Where each taxon was caught but not weighed: the surveys, years, quarters and
# countries that gave its weight in fewer than WEIGHED of the hauls that caught it
unweighed <- dr_con("HL_summary") |>
  filter(Valid_Aphia %in% !!taxa$Valid_Aphia) |>
  semi_join(hh, by = ".id") |>
  group_by(.id, Valid_Aphia) |>
  summarise(w = max(as.integer(!is.na(w_haul)), na.rm = TRUE), .groups = "drop") |>
  inner_join(hh |> select(.id, Survey, Year, Quarter, Country), by = ".id") |>
  group_by(Valid_Aphia, Survey, Year, Quarter, Country) |>
  summarise(weighed = mean(w, na.rm = TRUE), .groups = "drop") |>
  filter(weighed < !!WEIGHED) |>
  select(Valid_Aphia, Survey, Year, Quarter, Country) |>
  compute()
SUBMISSION <- c("Survey", "Year", "Quarter", "Country")

# Presence, from every haul, invalid ones included (the atlas's presence maps)
presence <- dr_con("HL_summary") |>
  filter(Valid_Aphia %in% !!taxa$Valid_Aphia) |>
  distinct(.id, Valid_Aphia) |>
  inner_join(haul_views |> select(.id, season = season_v, period, cell_lon, cell_lat, averaged),
             by = ".id") |>
  group_by(Valid_Aphia, season, period, cell_lon, cell_lat) |>
  summarise(n_present = n(),
            n_present_averaged = sum(as.integer(averaged), na.rm = TRUE),
            .groups = "drop") |>
  collect() |>
  left_join(taxa |> select(Valid_Aphia, latin), by = "Valid_Aphia") |>
  left_join(fished |> select(season, period, cell_lon, cell_lat, n_hauls_all),
            by = c("season", "period", "cell_lon", "cell_lat")) |>
  select(latin, season, period, cell_lon, cell_lat, n_present, n_hauls_all, n_present_averaged)
say("presence: %d rows", nrow(presence))

# The averaged hauls, for dr_add_catch()
hh_avg <- hh |> filter(averaged)

# Each taxon's length type: the one most of its records with a type give; the
# records of another type are left out of its mean length, those with none kept
len_types <- dr_con("HL_length") |>
  filter(Valid_Aphia %in% !!taxa$Valid_Aphia, !is.na(LengthType)) |>
  semi_join(hh_avg, by = ".id") |>
  count(Valid_Aphia, LengthType) |>
  collect() |>
  arrange(Valid_Aphia, desc(n), LengthType) |>
  group_by(Valid_Aphia) |>
  mutate(share = n / sum(n)) |>
  ungroup()
say("length types: %d taxa with one; %.2f%% of their typed rows of another type, left out",
    n_distinct(len_types$Valid_Aphia), 100 * sum(len_types$n[duplicated(len_types$Valid_Aphia)]) / sum(len_types$n))
len_types <- len_types |> distinct(Valid_Aphia, .keep_all = TRUE) |> select(Valid_Aphia, main_type = LengthType)

atlas_chunk <- function(sp, invertebrates = FALSE, measure = "numbers") {
  if (measure == "length") return(length_steps(taxa |> filter(Valid_Aphia %in% sp) |> select(Valid_Aphia, latin)))
  catch <- dr_add_catch(hh_avg, sp)
  # occurrence: caught or not, in the hauls with a rate
  catch <- if (measure == "occurrence") {
    mutate(catch, rate = if_else(rate_ok, if_else(present, 1, 0), NA_real_))
  } else {
    mutate(catch, rate = !!rlang::sym(MEASURES[[measure]]))
  }
  # by weight, in kg, and without the submissions that caught a taxon unweighed
  if (measure == "weight") {
    catch <- catch |>
      mutate(rate = rate / 1000) |>
      anti_join(unweighed, by = c("Valid_Aphia", SUBMISSION))
  }
  # an invertebrate's hauls: those where it was looked for
  if (invertebrates) {
    catch <- semi_join(catch, reported, by = c("Valid_Aphia", SUBMISSION))
  }
  if (measure == "change") return(change_steps(catch))
  atlas_steps(catch, invertebrates, measure)
}

# A pooled group's catch: its members' numbers (or weights) per hour summed in
# each haul; unknown where a member was caught with no value, or where the haul
# has no rate (obus's rules, kept through the sum). By weight, a submission that
# caught any member unweighed leaves the group's map.
pooled_catch <- function(name, aphia, measure = "numbers") {
  catch <- dr_add_catch(hh_avg, aphia)
  # occurrence: any member caught, in the hauls with a rate
  if (measure == "occurrence") {
    return(catch |>
      group_by(.id, Survey, Year, Quarter, Country, season, unit, cell_lon, cell_lat, rate_ok) |>
      summarise(n_caught = sum(as.integer(present), na.rm = TRUE), .groups = "drop") |>
      mutate(latin = !!name, present = n_caught > 0,
             rate = if_else(rate_ok, if_else(present, 1, 0), NA_real_)))
  }
  col <- rlang::sym(MEASURES[[measure]])
  k <- if (measure == "weight") 1000 else 1
  if (measure == "weight") {
    catch <- anti_join(catch, unweighed |> filter(Valid_Aphia %in% !!aphia) |> distinct(Survey, Year, Quarter, Country),
                       by = SUBMISSION)
  }
  catch |>
    group_by(.id, Survey, Year, Quarter, Country, season, unit, cell_lon, cell_lat, rate_ok) |>
    summarise(n_members = n(),
              n_rate    = sum(as.integer(!is.na(!!col)), na.rm = TRUE),
              rate_sum  = sum(!!col, na.rm = TRUE),
              n_caught  = sum(as.integer(present), na.rm = TRUE),
              .groups = "drop") |>
    mutate(latin = !!name, present = n_caught > 0,
           rate = if_else(n_rate == n_members, rate_sum / !!k, NA_real_))
}

# Step 1: by cell, year, season and survey. obus's rules: a haul with no
# defined rate is left out; a haul that caught the species but gave no number
# is unknown, and where every catch in the group is, the mean is NA. Where
# caught: the mean over the hauls that caught it with a number, none where none
# did; n_used, the hauls the mean is over.
step1_of <- function(catch, caught_only = FALSE) {
  m1 <- if (caught_only) quote(if_else(n_counted > 0, total / n_counted, NA_real_))
        else quote(if_else(n_known > 0 & !uncounted, total / n_known, NA_real_))
  catch |>
    group_by(latin, cell_lon, cell_lat, Year, season, unit) |>
    summarise(n_known   = sum(as.integer(!is.na(rate)), na.rm = TRUE),
              total     = sum(rate, na.rm = TRUE),
              n_unknown = sum(as.integer(present & rate_ok & is.na(rate)), na.rm = TRUE),
              n_counted = sum(as.integer(present & !is.na(rate)), na.rm = TRUE),
              .groups = "drop") |>
    mutate(uncounted = n_unknown > 0 & n_counted == 0,
           m1 = !!m1,
           n_used = !!(if (caught_only) quote(n_counted) else quote(n_known)))
}

atlas_steps <- function(catch, invertebrates = FALSE, measure = "numbers") {
  step1 <- step1_of(catch, caught_only = measure == "caught")
  # Step 2: by cell and survey, over the years and seasons of a view
  step2 <- step1 |>
    inner_join(season_map, by = "season", copy = TRUE) |>
    inner_join(period_map, by = "Year", copy = TRUE) |>
    group_by(latin, cell_lon, cell_lat, unit, season = season_v, period) |>
    summarise(m2 = mean(m1, na.rm = TRUE),
              n_groups = sum(as.integer(!is.na(m1)), na.rm = TRUE),
              n_uncounted = sum(as.integer(uncounted), na.rm = TRUE),
              n_known = sum(n_used, na.rm = TRUE),
              .groups = "drop")
  # Step 3: by cell, over surveys, each counting once
  step3 <- step2 |>
    group_by(latin, cell_lon, cell_lat, season, period) |>
    summarise(cpue = mean(m2, na.rm = TRUE),
              n_units = sum(as.integer(!is.na(m2)), na.rm = TRUE),
              n_uncounted = sum(n_uncounted, na.rm = TRUE),
              n_hauls = sum(n_known, na.rm = TRUE),
              .groups = "drop") |>
    # a fish's zeros are every haul's, left to the cells fished; an
    # invertebrate's are kept, as where it was looked for
    filter(coalesce(cpue, 0) > 0 | n_uncounted > 0 | (!!invertebrates & !is.na(cpue))) |>
    mutate(measure = !!measure)
  list(cells = collect(step3))
}

# The change: step 1 as in numbers; step 2 by survey within each half of the
# years; a survey kept where it fished the cell in MIN_YEARS years of each half
# (a year with a mean); step 3 each half's mean over the surveys kept
change_steps <- function(catch) {
  halves <- step1_of(catch) |>
    filter(!is.na(m1)) |>
    inner_join(season_map, by = "season", copy = TRUE) |>
    mutate(half = if_else(Year <= !!SPLIT, "before", "after")) |>
    group_by(latin, cell_lon, cell_lat, unit, season = season_v, half) |>
    summarise(m2 = mean(m1, na.rm = TRUE), n_years = n_distinct(Year), n_known = sum(n_used, na.rm = TRUE),
              .groups = "drop")
  both <- halves |>
    group_by(latin, cell_lon, cell_lat, unit, season) |>
    summarise(b  = max(if_else(half == "before", m2, NA_real_), na.rm = TRUE),
              f  = max(if_else(half == "after", m2, NA_real_), na.rm = TRUE),
              yb = max(if_else(half == "before", n_years, 0), na.rm = TRUE),
              yf = max(if_else(half == "after", n_years, 0), na.rm = TRUE),
              n_known = sum(n_known, na.rm = TRUE),
              .groups = "drop") |>
    filter(yb >= !!MIN_YEARS, yf >= !!MIN_YEARS)
  step3 <- both |>
    group_by(latin, cell_lon, cell_lat, season) |>
    summarise(before = mean(b, na.rm = TRUE), after = mean(f, na.rm = TRUE),
              n_units = n(), n_hauls = sum(n_known, na.rm = TRUE), .groups = "drop") |>
    filter(before > 0 | after > 0) |>
    mutate(period = !!PERIOD, measure = "change", n_uncounted = 0,
           cpue = if_else(before > 0, after / before, NA_real_))
  list(cells = collect(step3))
}

# The mean length: each haul's catch per hour at each length (n_hour), at the
# classes' midpoints, the haul left out where any of it is unknown; step 1 the
# mean length of the group's catch per hour, steps 2 and 3 as in numbers. `map`
# names each Valid_Aphia's taxon (its own, or a pooled group's)
length_steps <- function(map) {
  map <- left_join(map, len_types, by = "Valid_Aphia")
  hauls <- dr_con("HL_length") |>
    filter(Valid_Aphia %in% !!map$Valid_Aphia) |>
    select(.id, Valid_Aphia, length_cm, accuracy, LengthType, n_hour) |>
    inner_join(map, by = "Valid_Aphia", copy = TRUE) |>
    filter(is.na(LengthType) | is.na(main_type) | LengthType == main_type) |>
    group_by(.id, latin) |>
    summarise(n_rows = n(),
              n_ok = sum(as.integer(!is.na(n_hour) & !is.na(length_cm) & !is.na(accuracy)), na.rm = TRUE),
              s_n  = sum(n_hour, na.rm = TRUE),
              s_nl = sum(n_hour * (length_cm + accuracy / 2), na.rm = TRUE),
              .groups = "drop") |>
    filter(n_ok == n_rows, s_n > 0) |>
    inner_join(hh_avg |> filter(rate_ok) |> select(.id, Year, season, unit, cell_lon, cell_lat), by = ".id")
  step3 <- hauls |>
    group_by(latin, cell_lon, cell_lat, Year, season, unit) |>
    summarise(m1 = sum(s_nl, na.rm = TRUE) / sum(s_n, na.rm = TRUE), n_used = n(), .groups = "drop") |>
    inner_join(season_map, by = "season", copy = TRUE) |>
    inner_join(period_map, by = "Year", copy = TRUE) |>
    group_by(latin, cell_lon, cell_lat, unit, season = season_v, period) |>
    summarise(m2 = mean(m1, na.rm = TRUE), n_known = sum(n_used, na.rm = TRUE), .groups = "drop") |>
    group_by(latin, cell_lon, cell_lat, season, period) |>
    summarise(cpue = mean(m2, na.rm = TRUE), n_units = n(), n_hauls = sum(n_known, na.rm = TRUE), .groups = "drop") |>
    mutate(measure = "length", n_uncounted = 0)
  list(cells = collect(step3))
}

chunks <- c(
  lapply(split(taxa$Valid_Aphia[taxa$group == "fish"], ceiling(seq_len(sum(taxa$group == "fish")) / CHUNK)),
         function(v) list(sp = v, inv = FALSE)),
  lapply(split(taxa$Valid_Aphia[taxa$group == "invertebrate"],
               ceiling(seq_len(sum(taxa$group == "invertebrate")) / CHUNK)),
         function(v) list(sp = v, inv = TRUE))
)
res <- list()
for (measure in names(MEASURES)) for (i in seq_along(chunks)) {
  res[[length(res) + 1]] <- atlas_chunk(chunks[[i]]$sp, chunks[[i]]$inv, measure)
  say("%s, chunk %d of %d (%s): %d cells", measure, i, length(chunks),
      if (chunks[[i]]$inv) "invertebrates" else "fish", nrow(res[[length(res)]]$cells))
}
# The pooled groups: each group's members among the taxa recorded
pooled <- bind_rows(lapply(POOLED, function(g) {
  genus <- sub(" .*", "", taxa$latin)
  hit <- taxa$group == "fish" & (taxa$latin %in% g$members | genus %in% g$genera)
  tibble(latin = g$latin, Valid_Aphia = taxa$Valid_Aphia[hit], member = taxa$latin[hit])
}))
for (measure in names(MEASURES)) for (g in unique(pooled$latin)) {
  aphia <- pooled$Valid_Aphia[pooled$latin == g]
  res[[length(res) + 1]] <- switch(measure,
    length = length_steps(tibble(Valid_Aphia = aphia, latin = g)),
    change = change_steps(pooled_catch(g, aphia, measure)),
    atlas_steps(pooled_catch(g, aphia, measure), measure = measure))
  say("%s, pooled %s (%d taxa): %d cells", measure, g, length(aphia), nrow(res[[length(res)]]$cells))
}
pooled_presence <- records |>
  inner_join(pooled |> select(latin, Valid_Aphia), by = "Valid_Aphia", copy = TRUE) |>
  distinct(.id, latin) |>
  inner_join(haul_views |> select(.id, season = season_v, period, cell_lon, cell_lat, averaged), by = ".id") |>
  group_by(latin, season, period, cell_lon, cell_lat) |>
  summarise(n_present = n(), n_present_averaged = sum(as.integer(averaged), na.rm = TRUE), .groups = "drop") |>
  collect() |>
  left_join(fished |> select(season, period, cell_lon, cell_lat, n_hauls_all),
            by = c("season", "period", "cell_lon", "cell_lat")) |>
  select(latin, season, period, cell_lon, cell_lat, n_present, n_hauls_all, n_present_averaged)
presence <- bind_rows(presence, pooled_presence)
pooled_taxa <- records |>
  inner_join(pooled |> select(latin, Valid_Aphia), by = "Valid_Aphia", copy = TRUE) |>
  distinct(.id, latin) |>
  count(latin, name = "hauls") |>
  collect() |>
  left_join(pooled |> group_by(latin) |> summarise(english = paste(member, collapse = ", ")), by = "latin") |>
  mutate(group = "fish", rank = "pooled")
taxa <- bind_rows(taxa, pooled_taxa)

cells <- bind_rows(lapply(res, `[[`, "cells"))

# The classes; in numbers, under 0.0001 an hour is absent, as in the atlas: a
# fish's such cell is dropped (the cells fished show it), an invertebrate's
# kept, as one where it was looked for. In weight (kg) the same classes, a
# factor of ten apart; only zero is absent, anything above it at least the
# lowest class (a few grams over many hours is still a catch). "caught, not
# counted" is, by weight, caught and not weighed. Occurrence has classes of
# its own, and only zero is absent.
inv_latin <- taxa$latin[taxa$group == "invertebrate"]
# The mean length's classes: each taxon's sevenths of its cell means over the
# whole year, to the centimetre (half or a tenth where they lie close),
# strictly increasing; every view of the taxon on them
len_breaks <- function(x) {
  q <- unname(quantile(x, (1:6) / 7, type = 7))
  u <- if (q[6] - q[1] >= 6) 1 else if (q[6] - q[1] >= 1.5) 0.5 else 0.1
  b <- round(q / u) * u
  for (k in 2:6) if (b[k] <= b[k - 1]) b[k] <- b[k - 1] + u
  round(b, 1)
}
len_all <- filter(cells, measure == "length", season == "All year")
LEN_BREAKS <- lapply(split(len_all$cpue, len_all$latin), len_breaks)
cells$len_k <- NA_integer_
for (l in names(LEN_BREAKS)) {
  i <- which(cells$measure == "length" & cells$latin == l)
  cells$len_k[i] <- findInterval(cells$cpue[i], LEN_BREAKS[[l]]) + 1L
}
cells <- mutate(cells, chg_k = case_when(measure != "change" ~ NA_integer_,
                                         before == 0 ~ 7L, after == 0 ~ 1L,
                                         .default = findInterval(after / before, CHANGE_BREAKS) + 2L))
atlas <- cells |>
  mutate(low = if_else(measure %in% c("numbers", "caught"), BREAKS[1], 0),
         class = case_when(measure == "length" ~ LEN_CLASSES[len_k],
                           measure == "change" ~ CHANGE_CLASSES[chg_k],
                           n_uncounted > 0 & (is.na(cpue) | cpue == 0) ~ "caught, not counted",
                           is.na(cpue) ~ NA_character_,
                           (cpue < low | cpue == 0) & latin %in% inv_latin ~ "absent",
                           cpue < low | cpue == 0 ~ NA_character_,
                           measure == "occurrence" ~ as.character(cut(cpue, OCC_BREAKS, labels = OCC_CLASSES, right = FALSE)),
                           cpue < BREAKS[1] ~ CLASSES[1],
                           .default = as.character(cut(cpue, c(BREAKS), labels = CLASSES, right = FALSE)))) |>
  filter(!is.na(class)) |>
  select(latin, measure, season, period, cell_lon, cell_lat, cpue, class, n_hauls, n_units, before, after)
# Where an invertebrate was looked for and not caught: absent by every measure
# that has no zeros of its own
absent_inv <- filter(atlas, measure == "numbers", class == "absent", cpue == 0)
atlas <- bind_rows(atlas, lapply(c("caught", "length", "change"), function(m) mutate(absent_inv, measure = m))) |>
  mutate(class = factor(class, levels = c("absent", CLASSES, OCC_CLASSES, LEN_CLASSES, CHANGE_CLASSES,
                                          "caught, not counted")))
stopifnot(!anyNA(atlas$class),
          !anyDuplicated(select(atlas, latin, measure, season, period, cell_lon, cell_lat)))

arrow::write_parquet(atlas, file.path(out, "atlas.parquet"))
arrow::write_parquet(presence, file.path(out, "presence.parquet"))
arrow::write_parquet(fished, file.path(out, "fished.parquet"))
arrow::write_parquet(taxa, file.path(out, "species.parquet"))
saveRDS(list(
  built = Sys.time(),
  obus = as.character(packageVersion("obus")),
  obus_sha = packageDescription("obus")$RemoteSha,
  tables = obus:::DR_WEB,
  surveys = SURVEYS, valid = VALID, short = SHORT, cell = CELL, unit = UNIT, years = YEARS, halves = HALVES,
  breaks = BREAKS, classes = CLASSES, fish = FISH, invertebrate_chordates = INVERTEBRATE_CHORDATES,
  measures = MEASURES, weighed = WEIGHED, occ_breaks = OCC_BREAKS, occ_classes = OCC_CLASSES,
  len_classes = LEN_CLASSES, len_breaks = LEN_BREAKS, len_types = len_types,
  split = SPLIT, min_years = MIN_YEARS, change_breaks = CHANGE_BREAKS, change_classes = CHANGE_CLASSES,
  pooled = POOLED
), file.path(out, "meta.rds"))
say("done: %d atlas cells, %d presence cells, in %.1f min", nrow(atlas), nrow(presence),
    as.numeric(difftime(Sys.time(), t0, units = "mins")))
