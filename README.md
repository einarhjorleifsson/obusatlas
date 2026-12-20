# obusatlas: the Fish Atlas's distribution maps, from the Baltic to Cádiz

An experiment. It redraws the distribution maps of Heessen, Daan & Ellis (eds)
2015, *Fish atlas of the Celtic Sea, North Sea, and Baltic Sea* (ch. 5.3.2), for
every fish species in ICES DATRAS's bottom-trawl surveys, and extends them south
to the Bay of Biscay and the Iberian coast (EVHOE, BTS-VIII, SP-NORTH, PT-IBTS,
SP-ARSA). Only the spatial view: no depth or length distributions, no trends.

- **`build.R`** computes the maps with obus (the catch of each haul from
  `dr_add_catch()`) and the atlas's averaging, in three steps per
  sub-rectangle (0.5° × 0.25°): the mean over hauls by year, season and survey;
  the mean of those by survey; the mean over surveys, each counting once. It
  writes them for every season (both, Q1–Q2, Q3–Q4) and period (all years, the
  atlas's years 1977–2013, 2014 on, each decade) to `data/`, with the hauls that
  caught each species (every haul, invalid ones too) and the cells fished. About
  two minutes.
- **`check_build.R`** redoes the three steps by hand, in memory, for a sample of
  species, cells and views, and requires the stored values to agree.
- **`depth.R`** makes the 50, 100 and 200 m isobaths the atlas draws on every
  map from the GEBCO 2026 grid (GEBCO Compilation Group (2026) GEBCO 2026 Grid;
  public domain), read from a local subset (`OBUSATLAS_GEBCO` names another).
- **`map.R`** draws them with ogis as a grid layer, as ogis's effort map draws
  its cells: DuckDB cuts each tile for the species and the view chosen alone,
  in a few milliseconds. The cells are coloured in the atlas's classes (a factor
  of ten apart) in steps of magma, a palette of the map's own; white where the
  cells were fished and the species not caught; grey where it was caught with no
  mean. The steps hold at the floor and cap the map opens with; moving them
  spreads the colours anew, and the palette list has ogis's continuous ones too.
  A click gives the cell's mean and its hauls. With the 50, 100 and 200 m
  isobaths, and Natural Earth's 1:10m shoreline drawn over the cells (a land
  layer over the cells hides their parts on land, and the base map's names
  with them; untick it to see the names). `Rscript map.R` serves it on http://127.0.0.1:8791 within seconds.
  A view is an address:
  `?atlas_species=Merluccius merluccius&atlas_view=All year · 2014 on`.

## What it does not do

- No record is corrected. The atlas re-identified misidentified species,
  pooled 19 groups of confusable taxa (its Table 5.1), split higher taxa into
  species and imputed lengths; none of that is done here.
- The atlas weighs gears equally; here each survey counts once, which is the
  same where a survey uses one gear (all but the early years of NS-IBTS and
  BITS). `UNIT <- "Gear"` in `build.R` averages by DATRAS's gear code instead.
