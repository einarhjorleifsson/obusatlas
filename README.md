# obusatlas: the Fish Atlas's distribution maps, from the Baltic to Cádiz

An experiment. It redraws the distribution maps of Heessen, Daan & Ellis (eds)
2015, *Fish atlas of the Celtic Sea, North Sea, and Baltic Sea* (ch. 5.3.2), for
every fish and invertebrate taxon in ICES DATRAS's bottom-trawl surveys (animals
only: the algae some surveys record are left out), and extends them south
to the Bay of Biscay and the Iberian coast (EVHOE, BTS-VIII, SP-NORTH, PT-IBTS,
SP-ARSA). Only the spatial view: no depth or length distributions, and of
time and length only what a map can hold, a cell's mean length and its change
between the two halves of the years.

- **`build.R`** computes the maps with obus (the catch of each haul from
  `dr_add_catch()`) and the atlas's averaging, in three steps per
  sub-rectangle (0.5° × 0.25°): the mean over hauls by year, season and survey;
  the mean of those by survey; the mean over surveys, each counting once. It
  writes them for 2004–2025 (`YEARS`), for the whole year and for each half,
  Q1–Q2 and Q3–Q4 (`HALVES`, by DATRAS's survey quarter), to `data/`, with the
  hauls that caught each species (every haul, invalid ones too) and the cells
  fished. Each map in six measures: in numbers per hour, as the atlas; in
  weight per hour (kg); as the probability of capture; in numbers where
  caught; as the mean length; and as the change in numbers per hour. About a
  quarter of an hour.
  - **The halves** are the atlas's winter/spring and summer/autumn, for its
    reasons, which hold for 2004–2025: few surveys run in Q2, and Q3 and Q4
    surveys often run across 1 October. Q4–Q1 and Q2–Q3 would put both BITS
    surveys, EVHOE, SP-NORTH, PT-IBTS, IE-IGFS and SWC-IBTS in the winter half,
    leaving the summer half almost nothing outside the North Sea: the two maps
    would differ by where they were fished, not by season.
  - **Invertebrates' zeros.** The surveys began recording invertebrates at
    different times, by survey and by country within a survey, and the hauls do
    not say so (`BycatchSpeciesCode` is "all species" almost everywhere). So a
    haul is a zero for an invertebrate only where its survey, year, quarter and
    country reported that taxon in some haul; elsewhere it was not looked for.
  - **Pooled groups.** The atlas's 19 groups of species hard to tell apart (its
    Table 5.1) are also built pooled: each haul's rate the sum of its members'
    (the listed species and the records of their genus or family), unknown
    where any member's is. Records submitted only to a genus or a family are
    otherwise mapped as they are, never pooled with their species: a genus may
    join a southern and a northern species.
  - **Weight** is the submitted catch weight (obus's `w_hour`), none predicted
    from lengths. Some surveys weigh few taxa or none (DYFS, SNS), others skip
    years (BTS before 2007, SWC-IBTS before 2011), and the hauls do not say so.
    Per taxon a submission mostly weighs all its catches or none, so a survey,
    year, quarter and country that caught a taxon but weighed it in fewer than
    nine in ten of those hauls (`WEIGHED`) leaves that taxon's weight map, its
    hauls that did not catch it with them: counting its zeros while its catches
    could not count would pull the mean down. A survey that never caught the
    taxon keeps its hauls, since what was not caught weighs nothing.
  - **Occurrence**, the probability of capture: each haul 1 where it caught the
    taxon and 0 where it did not, by the same three steps, so the share of hauls
    that caught it with each survey counting once. It takes the hauls the catch
    maps average, and a record with no number counts as caught. It is a chance
    per haul, so it depends on the gear and the length of the tow. Its classes
    are its own (`OCC_BREAKS`: under 5%, 5-10%, 10-20%, then steps of 20%).
  - **Numbers where caught**: the same three steps over the hauls that caught
    the taxon alone. With the probability of capture it splits the mean catch
    in two, roughly its product, so a taxon caught rarely but in large numbers
    is told from one caught often in small. Its classes are the atlas's.
  - **Mean length** (cm), from obus's `HL_length`: in each year, season and
    survey, the mean length of the catch per hour (`n_hour`) at the midpoints of
    the length classes (`LengthClass` is a class's lower bound); then the mean
    of those over years and seasons, and over surveys. A taxon keeps the length
    type most of its typed records give (carapace length for Nephrops), records
    of another type left out, those with none kept (a fifth of a percent of the
    typed rows go). A haul whose lengths cannot be raised (no sub-sampling
    factor, no duration) is left out. A gear selects sizes, so a cell fished by
    a beam trawl and a GOV averages two size ranges. Each taxon's classes are
    its own: the sevenths of its cell means over the whole year, to the
    centimetre (`LEN_BREAKS` in `meta.rds`).
  - **Change**: numbers per hour in 2015–2025 against 2004–2014 (`SPLIT`), by
    the same steps within each half. A survey enters a cell only where it
    fished it in at least three years of each half (`MIN_YEARS`), so that a
    change is never one survey's catch against another's; the cell's change is
    the mean of those surveys in the later half against their mean in the
    earlier, in seven classes (`CHANGE_BREAKS`: down 3x or more, down 1.5–3x,
    about the same, up 1.5–3x, up 3x or more, and caught in one half only). A
    change of gear, area or recording within a survey is not seen, and a cell
    of few hauls changes by chance.
  - Where an invertebrate was looked for and not caught, the last three
    measures take numbers' zeros.
- **`check_build.R`** redoes the three steps by hand, in memory, for a sample of
  fish, invertebrates (with their zeros as above) and pooled groups, cells and
  views, in each of the six measures (the change by its two means, the mean
  length from `HL_length`), and requires the stored values to agree.
- **`depth.R`** makes the 50, 100 and 200 m isobaths the atlas draws on every
  map from the GEBCO 2026 grid (GEBCO Compilation Group (2026) GEBCO 2026 Grid;
  public domain), read from a local subset (`OBUSATLAS_GEBCO` names another).
- **`map.R`** draws them with ogis as a grid layer, as ogis's effort map draws
  its cells: DuckDB cuts each tile for the species and the view chosen alone,
  in a few milliseconds. "Measure" picks one of the six; by weight, by length
  or as a change the species list holds only the taxa with such a mean
  somewhere. Occurrence's tiles use the same seven colours for its own classes,
  and its bubbles a fixed scale, the largest where every haul caught it. The
  mean length's tiles use them for each taxon's own classes, pale for the
  smallest. The change is drawn in a diverging palette of its own, blue for
  less, red for more and white for about the same (ColorBrewer RdBu, three
  steps a side, colour-blind safe); white being taken, its cells fished and not
  caught are a light grey, and an invertebrate's cells not looked for a pale
  yellow rather than the pale blue, which would read as less. The popup gives
  both means.
  The mean length and the change are drawn as tiles only.
  The cells are drawn in one of two ways, chosen in "Cells as". Bubbles, the
  default, in ColorBrewer Set1 red, as obusdash draws them: on the species' own
  scale (the largest bubble at the 95th percentile of its cells over the whole
  year, shared by the two halves so that a seasonal shift shows; a cell above
  it drawn at full size with a darker edge), one size for a value across the
  whole map, the largest spilling over its cell unless "within its cell" is
  chosen. "Bubble area by" sets the area by the square root of the value (the
  default), by the value itself, or by its order of magnitude (a quarter of the
  area for each tenfold step, over four). The square root keeps a species far
  denser in one sea than another readable in both: cod, far more numerous per
  hour in the Baltic than in the North Sea, and less so by weight (its Baltic
  cod are lighter). For the probability of capture, a share from 0 to 1, the
  default is the value itself; a choice made in the list holds whatever the
  measure. Or tiles, in the atlas's
  classes (a factor of ten apart, in numbers or in kg) in steps of magma, a
  palette of the map's own, on one fixed scale for every species. Either way, white where the cells were fished and the species not
  caught; pale blue where an invertebrate was not looked for; grey where it was
  caught with no mean; the base map where the cell was not fished in that
  view. Under the species list, the number of cells where it was recorded (over
  the whole year, every haul), a button that zooms to them, and "Follow the
  species", unticked, which does so for every species chosen. Every bubble
  gets a small added area (a radius of 1.5 pixels), so that a taxon of one
  record shows at any zoom; added rather than a minimum size, which drew most
  cells of a common species alike when zoomed out. The bubbles and the controls are drawn by the page's
  own script, `page.js`, over ogis's layer, without changes to ogis. A Group list
  above the species list picks what it holds: fish, or invertebrates, each in
  three parts. The main list, with the pooled groups beside their species. The
  rare, recorded in 20 hauls or fewer: rare by occurrence (the hauls that
  recorded them, every survey and year, invalid hauls too), not by the numbers
  caught. And those recorded only to genus or higher. The scale is fixed: the grid's controls that would move it (palette,
  stretch, floor and cap, Fit to view) are hidden by a style of the page's own.
  A click gives the cell's mean and its hauls, and who fished it: each survey's
  countries and their hauls in the view, which is where an invertebrate's pale
  blue comes from (in NS-IBTS, only England records the benthos in full). With the 50, 100 and 200 m
  isobaths, and Natural Earth's 1:10m shoreline in grey over the cells (a land
  layer over the cells hides their parts on land, and the base map's names
  with them; untick it to see the names). These three are in a box of their
  own, Reference, folded when the page opens. The page opens on the cells
  fished, Cádiz to the Baltic. `Rscript map.R` serves it on
  http://127.0.0.1:8791 within seconds.
  A view is an address:
  `?atlas_species=Merluccius merluccius&atlas_view=Q3-Q4 · 2004-2025`, with
  `atlas_measure=weight`, `occurrence`, `caught`, `length` or `change`, `cells=tiles`, `size=numbers`,
  `sqrt` or `log`, `spill=0` or `follow=1` where the choice is not the default.
  ogis rewrites the address before the page's script runs and drops the
  page's own choices, so the script reads them from the address the page was
  opened with and writes them back.
  MapLibre (6.19, as ogis has it) pauses a source while one of its layers is
  restyled, and a new tile address that comes meanwhile is then only read
  again from the tiles it holds, so the map kept the measure before (and
  zooming mixed in the new one). The page restyles its layers when the measure
  changes (the bubbles' default area, the change's palette), so it asks for
  the tiles again once the style has caught up.

## The static page

The same map with no R and no server, for GitHub Pages. `export_static.R`
writes it to `static/` (about 30 MB, in seconds, after `build.R` and
`depth.R`), with ogis's `og_bundle()`. ogis bundles a grid layer only from rows
it can add up in the browser, and the atlas's means cannot be added up. So the
atlas layer goes in with one token row, which keeps its controls, legend and
popups, and `static.js` makes its tiles in the browser, by the rules of
`map.R`'s SQL, from a file per taxon beside the page (`static/atlas/`).
Checked against the served map on seven cases (fish and invertebrates,
numbers and weight, the three views, a pooled group, a genus in one cell),
every cell agrees. A page opened from disk cannot fetch its files: serve it,

```
LANG=en_US.UTF-8 LC_ALL=en_US.UTF-8 Rscript export_static.R
cd static && python3 -m http.server 8792
```

It is published as obusdash's static page is, from a release rather than from
git. While the atlas is experimental there is one release, `data-dev`, and each
upload overwrites it:

```
Rscript release_static.R                     # static/ to release/static-site.tar.gz
LC_ALL=en_US.UTF-8 Rscript upload_release.R  # attach it to data-dev (R's GitHub credential)
```

`upload_release.R` prints the line that starts `.github/workflows/pages.yml`,
which downloads the archive and deploys it as it is: nothing is built on
GitHub, and a push alone does not publish. In the repository's settings, Pages
takes its source from GitHub Actions.

## What it does not do

- No record is corrected. The atlas re-identified misidentified species, split
  higher taxa into species and imputed lengths; none of that is done here. Its
  19 groups of confusable taxa (Table 5.1) are offered pooled, beside the
  species rather than in their place.
- The atlas weighs gears equally; here each survey counts once. A DATRAS
  survey can hold several gears, which are pooled within it: national gears in
  the early years of NS-IBTS and BITS, 4, 7 and 8 m beams in BTS, 3 and 6 m
  beams in DYFS. `UNIT <- "Gear"` in `build.R` averages by DATRAS's gear code
  instead.
