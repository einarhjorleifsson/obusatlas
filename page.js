// page.js — the atlas page's own script, run by ogis once its layers are added
// (og_script() in map.R, which puts SECTIONS, TOPS, HAS, BANDS and the rest in
// front of it).

// Asking for the tiles again ---------------------------------------------------
// MapLibre (6.19, as ogis has it) pauses a source while a layer of it is
// restyled (its radius, its visibility, the colours of a palette), and a new
// tile address that comes meanwhile (ogis's, for a new measure, species or
// view) is then only read again from the tiles it holds: the map kept the
// measure before, and zooming mixed in tiles of the new one. So whenever the
// page restyles the atlas's layers, it asks for the tiles again once the style
// has caught up (by the first frame drawn after).
let refetching = false;
const refetchAtlas = () => {
  const map = og.map;
  if (!map || refetching) return;
  refetching = true;
  map.once("render", () => {
    refetching = false;
    const s = map.getSource("atlas");
    if (s?.tiles) s.setTiles([...s.tiles]);
  });
  map.triggerRepaint();
};

// The species list by group -------------------------------------------------
// A list of the groups above the species list, the species list holding the
// chosen group's only, and by weight, by length or as a change only the taxa
// with a mean of it somewhere (HAS). The group is not in the address: it is the
// one that holds the species there. A species with no such mean gives way, when
// that measure is chosen, to the first of its group's that has one.
const sel = document.getElementById("atlas_species");
const measureSel = document.getElementById("atlas_measure");
const measure = () => BANDS.measures.includes(measureSel?.value) ? measureSel.value : "numbers";
if (sel) {
  const byValue = new Map([...sel.options].map(o => [o.value, o]));
  const groupsFor = m => SECTIONS.map(([label, values]) =>
      [label, values.filter(x => byValue.has(x) && (!HAS[m] || HAS[m].has(x)))])
    .filter(([, values]) => values.length);
  let groups = groupsFor(measure());
  const row = sel.parentElement, lab = row.querySelector("label");
  const grow = row.cloneNode(false), glab = lab.cloneNode(false), pick = document.createElement("select");
  pick.id = "atlas_group";
  pick.className = sel.className;
  glab.textContent = "Group";
  glab.htmlFor = pick.id;
  grow.append(glab, pick);
  row.before(grow);
  const fill = i => sel.replaceChildren(...groups[i][1].map(x => byValue.get(x)));
  const pickChanged = () => sel.dispatchEvent(new Event("change", { bubbles: true }));
  // the groups for the measure, the species kept where the list holds it,
  // else the first of the same group (or of the first group)
  const regroup = (label) => {
    const v = sel.value;
    groups = groupsFor(measure());
    pick.replaceChildren(...groups.map(([l, values], i) => new Option(`${l} (${values.length})`, String(i))));
    let at = groups.findIndex(([, values]) => values.includes(v));
    const kept = at >= 0;
    if (!kept) at = Math.max(0, groups.findIndex(([l]) => l === label));
    pick.value = String(at);
    fill(at);
    if (kept) sel.value = v; else { sel.selectedIndex = 0; pickChanged(); }
  };
  regroup();
  pick.addEventListener("change", () => {
    fill(+pick.value);
    sel.selectedIndex = 0;
    pickChanged();
  });
  measureSel?.addEventListener("change", () => regroup(groups[+pick.value]?.[0]));
}

// The legend by measure: by weight, the classes in kilograms; as occurrence,
// shares of hauls; by length, the taxon's own classes in cm; as a change, the
// change's classes in its own colours, with its own for the cells fished and
// not caught or not looked for (BANDS, map.R); and the unit under the bar. ogis writes them after this script has run and again on its own events,
// so the layer's box is watched; a label is set only where it differs, which
// ends the round its own change starts. A swatch's colour is set beside it,
// which the watch does not see.
(() => {
  const box = document.getElementById("lyr-atlas") ?? document.body;
  const kg = t => {
    const m = /^(rare|frequent|regular|common|numerous|abundant|massive) (.+)$/.exec(t);
    if (!m) return t;
    return m[1] === "rare" ? "under 0.1 kg" : m[2].replace(" on", " kg on").replace(/(\d)$/, "$1 kg");
  };
  const cm = x => String(+(+x).toFixed(1));
  const lengths = sp => {
    const b = BANDS.len[sp];
    return b ? [`under ${cm(b[0])} cm`, ...b.slice(1).map((x, i) => `${cm(b[i])}-${cm(x)} cm`), `${cm(b[5])} cm on`] : null;
  };
  const NO_MEAN = { length: "caught, no length", change: "caught, not compared" };
  const UNITS = {
    numbers: "Numbers per hour", weight: "Kilograms per hour", occurrence: "Share of hauls that caught it",
    caught: "Numbers per hour where caught", length: "Mean length (cm)",
    change: `Numbers per hour, ${BANDS.spans.after} against ${BANDS.spans.before}`
  };
  const relabel = () => {
    const ms = measure(), sp = document.getElementById("atlas_species")?.value;
    // a measure of classes of its own: the bar's end numbers, ogis's per-hour scale, hidden (map.R's css)
    document.body.classList.toggle("atlas-classes", !!BANDS.sets[ms]);
    const labels = ms === "occurrence" ? BANDS.occ : ms === "change" ? BANDS.change : ms === "length" ? lengths(sp) : null;
    const colours = ms === "change" ? BANDS.colours.change : BANDS.colours.atlas;
    for (const el of document.querySelectorAll("#atlas-legend span[data-t]")) {
      const d = el.dataset.t, i = CLASSES.indexOf(d.split(" ")[0]);
      const t = i >= 0 && labels ? labels[i] : i >= 0 && ms === "weight" ? kg(d) : NO_MEAN[ms] && d === "caught, no mean" ? NO_MEAN[ms] : d;
      if (el.textContent !== t) el.textContent = t;
      const si = BANDS.colours.state_names.indexOf(d), sw = el.previousElementSibling;
      const c = i >= 0 ? colours[i] : si >= 0 ? BANDS.colours.states[ms === "change" ? "change" : "atlas"][si] : null;
      if (c && sw && sw.dataset.c !== c) { sw.dataset.c = c; sw.style.background = c; }
    }
    // the unit, the longest one written there first ("Numbers per hour" begins two others)
    const unit = document.getElementById("unitlab");
    const was = unit && Object.values(UNITS).sort((a, b) => b.length - a.length).find(u => unit.textContent.includes(u));
    if (was && was !== UNITS[ms]) unit.textContent = unit.textContent.replace(was, UNITS[ms]);
  };
  new MutationObserver(relabel).observe(box, { childList: true, characterData: true, subtree: true });
  measureSel?.addEventListener("change", relabel);
  sel?.addEventListener("change", relabel);
  relabel();
})();

// The cells as bubbles --------------------------------------------------------
// As obusdash draws them: the area of a bubble by the cell's mean per hour,
// zero at zero, the largest bubble at the species' own scale (TOPS: the 95th
// percentile of its cell means over the whole year), a cell above it drawn at
// full size with a thin darker edge. "Bubble area by" is by default the square
// root of the catch, which keeps a species far denser in one sea than another
// readable in both (cod: the Baltic about twenty times the North Sea per hour);
// the catch itself, and its order of magnitude (each tenfold step below the
// largest a quarter of its area, over four steps), are the alternatives. For
// the probability of capture, a share from 0 to 1, the default is the share
// itself. A choice made in the list, or given in the address, holds whatever
// the measure. The mean length and the change are drawn as tiles only, the
// choice of bubbles kept for the other measures. The largest bubble's diameter is 0.78 of a cell's
// width, a cell's height at 50°N, on one scale for the whole map (fitted to
// each cell's own height it would shrink the southern bubbles, where Mercator
// draws the cells flatter); "spills over", the default, makes it 1.7 times that.
// A small area is added to every bubble (a radius of FLOOR_R pixels), so that a
// taxon of one record shows at any zoom: added, not a minimum, so no two values
// are drawn the same size (a minimum drew most cells of a common species alike
// when zoomed out). Under the
// bubbles the cells keep their states: pale under a bubble, white where the
// species was not caught, pale blue where an invertebrate was not looked for,
// grey where it was caught with no mean. The bubbles are drawn over the land
// and the depth lines, under the shoreline; the cells' popups work as before.
(() => {
  const map = og.map;
  const INK = "#e41a1c", RING = "#a50f15";   // ColorBrewer Set1 red; a thin darker red edge above the scale
  const R0 = 0.5 / 360 * 512 / 2 * 0.78;   // the largest bubble's radius at zoom 0, in pixels
  const FLOOR_R = 1.5;                      // the radius of the area added to every bubble, in pixels
  const UNDER = ["case", ["!", ["has", "v"]], "#999999",
                         ["==", ["get", "v"], 0], "#ffffff",
                         ["<", ["get", "v"], 1e-4], "#c6dbef",
                         "#f2f2f2"];
  // bubbles that spill over unless the address says otherwise (cells=tiles, spill=0).
  // ogis rewrites the address before this script runs and drops the page's own
  // settings, so they are read from the address the page was opened with (or
  // reloaded at), which the browser keeps; writeAddress() below puts them back
  const opened = performance.getEntriesByType("navigation")[0]?.name;
  const q0 = new URLSearchParams(opened ? new URL(opened).search : location.search);
  let style = q0.get("cells") === "tiles" ? "tiles" : "bubbles";
  let spill = q0.get("spill") !== "0";
  // the bubble's area as a share of the largest, from the cell's share q of the
  // species' scale (0 < q <= 1): in MapLibre's expressions and for the key
  const SCALES = {
    numbers: { label: "the value", area: q => q, expr: q => q,
               keys: [1 / 4, 1 / 2, 1], text: "the catch per hour" },
    sqrt: { label: "its square root", area: q => Math.sqrt(q), expr: q => ["sqrt", q],
            keys: [1 / 16, 1 / 4, 1], text: "the square root of the catch per hour" },
    log: { label: "its log (tenfold steps)", area: q => Math.max(0.02, (Math.log10(q) + 4) / 4),
           expr: q => ["max", 0.02, ["/", ["+", ["log10", q], 4], 4]],
           keys: [1e-3, 1e-2, 1e-1, 1], text: "the order of magnitude of the catch per hour (a quarter of the area for each tenfold step; below a ten-thousandth of the largest, the smallest size)" },
  };
  let chosen = SCALES[q0.get("size")] ? q0.get("size") : null;
  const defaultSize = () => measure() === "occurrence" ? "numbers" : "sqrt";
  const size = () => chosen ?? defaultSize();
  const tilesOnly = () => BANDS.tiles_only.includes(measure());
  const shown = () => tilesOnly() ? "tiles" : style;

  // the controls, after the season's
  const vrow = document.getElementById("atlas_view")?.parentElement;
  if (!vrow || !map) return;
  const control = (label, id, opts) => {
    const r = vrow.cloneNode(false), l = vrow.querySelector("label").cloneNode(false), s = document.createElement("select");
    l.textContent = label;
    l.htmlFor = id;
    s.id = id;
    s.className = document.getElementById("atlas_view").className;
    for (const [v, t] of opts) s.append(new Option(t, v));
    r.append(l, s);
    return [r, s];
  };
  const [cellsRow, cellsSel] = control("Cells as", "atlas_cells",
    [["bubbles", "bubbles: scaled to the species"], ["tiles", "tiles: the atlas's classes"]]);
  const [spillRow, spillSel] = control("Largest bubble", "atlas_spill",
    [["1", "spills over"], ["0", "within its cell"]]);
  const [sizeRow, sizeSel] = control("Bubble area by", "atlas_size",
    Object.entries(SCALES).map(([k, v]) => [k, v.label]));
  vrow.after(cellsRow, sizeRow, spillRow);
  cellsSel.value = style;
  spillSel.value = spill ? "1" : "0";
  sizeSel.value = size();

  // the key, in place of the classes' bar and swatches
  const key = document.createElement("div");
  key.id = "bubble-key";
  const swatches = document.getElementById("atlas-legend");
  const bar = document.querySelector("#lyr-atlas .legend") ?? document.getElementById("bar")?.parentElement;
  (swatches ?? bar)?.after(key);

  const fmt = v => v >= 100 ? Math.round(v).toLocaleString("en") : String(+v.toPrecision(2));
  // a bubble's radius: its share of the largest bubble's area at that zoom, plus
  // the floor's area. The zoom may feed only a top-level interpolate, so the
  // floor is put in each whole zoom's stop, interpolated as MapLibre does
  // between them (exponential, base 2), which the key repeats
  const stop = (area, z) => Math.sqrt(FLOOR_R ** 2 + area * (R0 * (spill ? 1.7 : 1) * 2 ** z) ** 2);
  const radius = () => {
    const a = SCALES[size()].expr(["get", "q"]), f = R0 * (spill ? 1.7 : 1), stops = [];
    for (let z = 0; z <= 24; z++) stops.push(z, ["sqrt", ["+", FLOOR_R ** 2, ["*", a, (f * 2 ** z) ** 2]]]);
    return ["interpolate", ["exponential", 2], ["zoom"], ...stops];
  };
  const radiusAt = (area, z) => {
    const z0 = Math.min(23, Math.max(0, Math.floor(z))), t = 2 ** (z - z0) - 1;
    return stop(area, z0) + (stop(area, z0 + 1) - stop(area, z0)) * t;
  };
  const drawKey = () => {
    const sp = document.getElementById("atlas_species").value, top = TOPS[measure()]?.[sp];
    const per = measure() === "weight" ? "kg per hour" : measure() === "caught" ? "per hour where caught" : "per hour";
    // occurrence: shares of hauls, on a fixed scale, nothing above its top
    const occ = measure() === "occurrence", label = v => occ ? `${+(v * 100).toPrecision(2)}%` : fmt(v);
    const sw = (c, t) => `<div><span class="sw" style="background:${c}"></span>${t}</div>`;
    const states = sw("#f2f2f2", "under a bubble") + sw("#ffffff", "fished, not caught") +
      sw("#c6dbef", "fished, not recorded (invertebrates)") + sw("#999999", "caught, no mean");
    if (!top) { key.innerHTML = `<div class="bk-note">${occ ? "Caught in none of the hauls averaged" : `No mean ${measure() === "weight" ? "by weight " : ""}anywhere`}: no bubbles.</div>` + states; return; }
    const S = SCALES[size()], last = S.keys.length - 1;
    const vals = S.keys.map(k => k * top), rs = S.keys.map(k => Math.min(28, radiusAt(S.area(k), map.getZoom())));
    const h = 2 * Math.max(rs[last], 4) + 2;
    let x = 4, svg = "";
    vals.forEach((v, i) => {
      const ri = rs[i];
      const edge = i === last && !occ;
      svg += `<circle cx="${x + ri}" cy="${h / 2}" r="${ri}" fill="${INK}" fill-opacity="0.85" stroke="${edge ? RING : "#fff"}" stroke-width="${edge ? 1 : 0.5}"/>` +
             `<text x="${x + 2 * ri + 3}" y="${h / 2 + 4}" font-size="11">${edge ? "≥ " : ""}${label(v)}</text>`;
      x += 2 * ri + 10 + 6.2 * (label(v).length + (edge ? 2 : 0));
    });
    // drawn to its own width, shrunk to the sidebar's if wider
    key.innerHTML = `<svg width="${x}" height="${h}" viewBox="0 0 ${x} ${h}" style="max-width:100%;height:auto">${svg}</svg>` +
      (occ ? `<div class="bk-note">Bubble area by ${S.text.replace("the catch per hour", "the share of hauls that caught it")}, ` +
             `on a fixed scale: the largest where every haul caught it. Bubbles grow with the zoom.</div>`
           : `<div class="bk-note">Bubble area by ${measure() === "caught" ? S.text.replace("per hour", "per hour where caught") : S.text}, on this species' scale: the largest at ${fmt(top)} ${per}, ` +
             `the 95th percentile of its cells over the whole year; a darker edge, above it. Bubbles grow with the zoom.</div>`) + states;
  };

  // Where the taxon was recorded: its number of cells over the whole year,
  // every haul, and a button to zoom to them. The map moves to a taxon's
  // records only when asked: the button, or "Follow the species" ticked (off
  // unless the address has follow=1), which fits the map to each taxon chosen.
  const foundRow = document.createElement("div");
  foundRow.id = "atlas-records";
  document.getElementById("atlas_species").parentElement.after(foundRow);
  const zoomToRecords = () => {
    const found = FOUND[document.getElementById("atlas_species").value];
    if (!found) return;
    const [, lon0, lat0, lon1, lat1] = found;
    map.fitBounds([[lon0 - 0.5, lat0 - 0.25], [lon1 + 0.5, lat1 + 0.25]], { padding: 60, maxZoom: 7 });
  };
  let follow = q0.get("follow") === "1";
  const followLabel = document.createElement("label");
  const followBox = document.createElement("input");
  followBox.type = "checkbox";
  followBox.id = "atlas_follow";
  followBox.checked = follow;
  followLabel.append(followBox, " Follow the species");
  followLabel.htmlFor = followBox.id;
  followBox.addEventListener("change", () => {
    follow = followBox.checked;
    if (follow) zoomToRecords();
    writeAddress();
  });
  const showFound = found => {
    if (!found) { foundRow.replaceChildren("No record in these years. ", followLabel); return; }
    const n = found[0];
    foundRow.textContent = `Recorded in ${n} cell${n === 1 ? "" : "s"}. `;
    const b = document.createElement("button");
    b.type = "button";
    b.textContent = "Zoom to them";
    b.addEventListener("click", zoomToRecords);
    foundRow.append(b, document.createElement("br"), followLabel);
  };

  // a layout or paint property set only where it differs; true where it did
  const set = (kind, id, name, value) => {
    const cur = kind === "layout" ? map.getLayoutProperty(id, name) : map.getPaintProperty(id, name);
    if (JSON.stringify(cur) === JSON.stringify(value)) return false;
    if (kind === "layout") map.setLayoutProperty(id, name, value); else map.setPaintProperty(id, name, value);
    return true;
  };
  // the change in its own palette, the other measures in the atlas's (map.R)
  const palette = () => {
    const pal = document.getElementById("palette"), want = measure() === "change" ? "atlas-change" : "atlas";
    if (!pal || pal.value === want || ![...pal.options].some(o => o.value === want)) return false;
    pal.value = want;
    pal.dispatchEvent(new Event("change"));
    return true;
  };
  const addLayers = () => {
    if (!map.getSource("atlas") || map.getLayer("atlas-bubbles")) return false;
    map.addLayer({ id: "atlas-under", type: "fill", source: "atlas", "source-layer": "cells",
                   layout: { visibility: "none" },
                   paint: { "fill-color": UNDER, "fill-outline-color": "#ffffff" } },
                 map.getLayer("land-fill") ? "land-fill" : undefined);
    map.addLayer({ id: "atlas-bubbles", type: "circle", source: "atlas", "source-layer": "centres",
                   filter: ["has", "q"],
                   layout: { visibility: "none", "circle-sort-key": ["-", 0, ["get", "q"]] },
                   paint: { "circle-color": INK, "circle-radius": radius(),
                            "circle-stroke-color": ["case", ["==", ["get", "over"], 1], RING, "#ffffff"],
                            "circle-stroke-width": ["case", ["==", ["get", "over"], 1], 1, 0.5] } },
                 map.getLayer("shore-line") ? "shore-line" : undefined);
    return true;
  };
  const apply = () => {
    let restyled = addLayers();
    const bubbles = shown() === "bubbles";
    const on = bubbles && document.getElementById("atlas")?.checked !== false;
    const op = +(document.getElementById("opacity")?.value ?? 85) / 100;
    showFound(FOUND[document.getElementById("atlas_species").value]);
    if (map.getLayer("atlas-bubbles")) {
      restyled = set("layout", "atlas-under", "visibility", on ? "visible" : "none") | restyled;
      restyled = set("layout", "atlas-bubbles", "visibility", on ? "visible" : "none") | restyled;
      // the cells under the bubbles hide the atlas's colours; the opacity is the bubbles'
      restyled = set("paint", "atlas-under", "fill-opacity", 1) | restyled;
      restyled = set("paint", "atlas-bubbles", "circle-radius", radius()) | restyled;
      restyled = set("paint", "atlas-bubbles", "circle-opacity", op * (spill ? 0.65 : 1)) | restyled;
    }
    restyled = palette() | restyled;
    if (restyled) refetchAtlas();
    // the mean length and the change as tiles, the choice of bubbles kept for the others
    cellsSel.disabled = tilesOnly();
    cellsSel.value = shown();
    cellsSel.title = tilesOnly() ? "This measure is drawn as tiles only" : "";
    spillRow.style.display = bubbles ? "" : "none";
    sizeRow.style.display = bubbles ? "" : "none";
    sizeSel.value = size();
    key.style.display = bubbles ? "" : "none";
    if (swatches) swatches.style.display = bubbles ? "none" : "";
    if (bar) bar.style.display = bubbles ? "none" : "";
    if (bubbles) drawKey();
  };

  // the choice in the address, which ogis writes from its own controls alone
  const replace = history.replaceState.bind(history);
  history.replaceState = (state, title, url) => {
    try {
      const u = new URL(url ?? location.href, location.href);
      if (style === "tiles") u.searchParams.set("cells", "tiles"); else u.searchParams.delete("cells");
      if (style === "bubbles" && !spill) u.searchParams.set("spill", "0"); else u.searchParams.delete("spill");
      if (style === "bubbles" && chosen) u.searchParams.set("size", chosen); else u.searchParams.delete("size");
      if (follow) u.searchParams.set("follow", "1"); else u.searchParams.delete("follow");
      url = u.pathname + u.search + u.hash;
    } catch (e) { /* the address as ogis wrote it */ }
    return replace(state, title, url);
  };
  const writeAddress = () => history.replaceState(history.state, "", location.href);

  cellsSel.addEventListener("change", () => { style = cellsSel.value; apply(); writeAddress(); });
  spillSel.addEventListener("change", () => { spill = spillSel.value === "1"; apply(); writeAddress(); });
  sizeSel.addEventListener("change", () => {
    chosen = sizeSel.value === defaultSize() ? null : sizeSel.value;
    apply();
    writeAddress();
  });
  document.getElementById("atlas_species").addEventListener("change", () => { apply(); if (follow) zoomToRecords(); });
  document.getElementById("atlas")?.addEventListener("change", apply);
  measureSel?.addEventListener("change", apply);
  document.getElementById("opacity")?.addEventListener("input", apply);
  map.on("zoomend", () => { if (shown() === "bubbles") drawKey(); });
  // a new base map rebuilds the style, and with it these layers
  map.on("styledata", () => { if (map.getSource("atlas") && !map.getLayer("atlas-bubbles")) apply(); });
  apply();
  writeAddress();
})();

// Who fished the cell --------------------------------------------------------
// Under the cell's popup, each survey's countries and their hauls in the view
// (every haul, invalid ones too, as "hauls in all"), the most hauls first: the
// "not looked for" of an invertebrate is a survey and country that never
// reported it. ogis opens the popup in its own click handler, registered
// before this script runs, so it is open by the time this one is called.
(() => {
  const map = og.map;
  if (!map || typeof FISHED_BY === "undefined") return;
  const centre = (x, s) => Math.floor(x / s) * s + s / 2;
  map.on("click", e => {
    if (e.originalEvent.featureShown || !map.getLayer("atlas")) return;
    if (!map.queryRenderedFeatures(e.point, { layers: ["atlas"] }).length) return;
    const box = map.getContainer().querySelector(".maplibregl-popup-content");
    if (!box || box.querySelector(".fished-by")) return;
    // the first line in the measure's terms: ogis writes it as a mean per hour
    const pr = map.queryRenderedFeatures(e.point, { layers: ["atlas"] })[0]?.properties ?? {};
    const c = pr.cpue, first = box.querySelector("b"), rest = first?.nextSibling, ms = measure();
    const num = v => v >= 100 ? Math.round(v).toLocaleString("en") : String(+v.toPrecision(2));
    const line = (b, t) => { first.textContent = b; rest.textContent = t; };
    const both = typeof pr.b === "number" && typeof pr.f === "number";
    if (first && rest && ms !== "numbers" && ms !== "weight") {
      if (c === 0 && !both) line("not caught", " in the hauls averaged");
      else if (ms === "occurrence" && typeof c === "number") line(`${+(c * 100).toPrecision(2)}%`, " of hauls caught it, the atlas's mean");
      else if (ms === "caught" && typeof c === "number") line(num(c), " per hour where caught, the atlas's mean");
      else if (ms === "length" && typeof c === "number") line(`${+c.toFixed(1)} cm`, " mean length, the atlas's three steps");
      else if (ms === "length") line("no length", ": caught, but not measured in the hauls averaged");
      else if (ms === "change" && both) {
        line(pr.b === 0 ? `caught ${BANDS.spans.after} only` : pr.f === 0 ? `caught ${BANDS.spans.before} only` : `×${+(pr.f / pr.b).toPrecision(2)}`,
             `: ${num(pr.b)} per hour in ${BANDS.spans.before}, ${num(pr.f)} in ${BANDS.spans.after}, the surveys compared`);
      } else if (ms === "change") line("not compared", `: caught, but no survey fished the cell in ${BANDS.min_years} years of each half`);
    }
    const view = document.getElementById("atlas_view")?.value;
    const by = FISHED_BY[view]?.[`${centre(e.lngLat.lng, CELL[0])},${centre(e.lngLat.lat, CELL[1])}`];
    if (!by) return;
    const d = document.createElement("div");
    d.className = "fished-by";
    d.append("Fished by (survey: country and hauls)");
    for (const line of by.split("; ")) d.append(document.createElement("br"), line);
    box.append(d);
  });
})();
