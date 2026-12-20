// page.js — the atlas page's own script, run by ogis once its layers are added
// (og_script() in map.R, which puts SECTIONS and TOPS in front of it).

// The species list by group -------------------------------------------------
// A list of the groups above the species list, the species list holding the
// chosen group's only, and by weight only the taxa with a mean by weight
// (WEIGHED). The group is not in the address: it is the one that holds the
// species there. A species with no mean by weight gives way, when weight is
// chosen, to the first of its group's that has one.
const sel = document.getElementById("atlas_species");
const measureSel = document.getElementById("atlas_measure");
const measure = () => ["weight", "occurrence"].includes(measureSel?.value) ? measureSel.value : "numbers";
if (sel) {
  const byValue = new Map([...sel.options].map(o => [o.value, o]));
  const groupsFor = m => SECTIONS.map(([label, values]) =>
      [label, values.filter(x => byValue.has(x) && (m !== "weight" || WEIGHED.has(x)))])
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

// By weight, the legend's classes in kilograms and the unit under the bar; as
// occurrence, the classes as shares of hauls (OCC, map.R) and its own unit.
// ogis writes both after this script has run and again on its own events, so
// the layer's box is watched; a label is set only where it differs, which ends
// the round its own change starts.
(() => {
  const box = document.getElementById("lyr-atlas") ?? document.body;
  const kg = t => {
    const m = /^(rare|frequent|regular|common|numerous|abundant|massive) (.+)$/.exec(t);
    if (!m) return t;
    return m[1] === "rare" ? "under 0.1 kg" : m[2].replace(" on", " kg on").replace(/(\d)$/, "$1 kg");
  };
  const share = t => {
    const i = CLASSES.indexOf(t.split(" ")[0]);
    return i < 0 ? t : OCC.classes[i];
  };
  const UNITS = { numbers: "Numbers per hour", weight: "Kilograms per hour", occurrence: "Share of hauls that caught it" };
  const relabel = () => {
    const ms = measure();
    // as occurrence the bar's end numbers, ogis's per-hour scale, are hidden (map.R's css)
    document.body.classList.toggle("atlas-occ", ms === "occurrence");
    for (const el of document.querySelectorAll("#atlas-legend span[data-t]")) {
      const t = ms === "occurrence" ? share(el.dataset.t) : ms === "weight" ? kg(el.dataset.t) : el.dataset.t;
      if (el.textContent !== t) el.textContent = t;
    }
    const unit = document.getElementById("unitlab");
    if (unit) {
      for (const u of Object.values(UNITS)) {
        if (u !== UNITS[ms] && unit.textContent.includes(u)) unit.textContent = unit.textContent.replace(u, UNITS[ms]);
      }
    }
  };
  new MutationObserver(relabel).observe(box, { childList: true, characterData: true, subtree: true });
  measureSel?.addEventListener("change", relabel);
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
// the measure. The largest bubble's diameter is 0.78 of a cell's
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
    const per = measure() === "weight" ? "kg per hour" : "per hour";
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
           : `<div class="bk-note">Bubble area by ${S.text}, on this species' scale: the largest at ${fmt(top)} ${per}, ` +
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

  const addLayers = () => {
    if (!map.getSource("atlas") || map.getLayer("atlas-bubbles")) return;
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
  };
  const apply = () => {
    addLayers();
    const on = style === "bubbles" && document.getElementById("atlas")?.checked !== false;
    const op = +(document.getElementById("opacity")?.value ?? 85) / 100;
    showFound(FOUND[document.getElementById("atlas_species").value]);
    if (map.getLayer("atlas-bubbles")) {
      map.setLayoutProperty("atlas-under", "visibility", on ? "visible" : "none");
      map.setLayoutProperty("atlas-bubbles", "visibility", on ? "visible" : "none");
      // the cells under the bubbles hide the atlas's colours; the opacity is the bubbles'
      map.setPaintProperty("atlas-under", "fill-opacity", 1);
      map.setPaintProperty("atlas-bubbles", "circle-radius", radius());
      map.setPaintProperty("atlas-bubbles", "circle-opacity", op * (spill ? 0.65 : 1));
    }
    spillRow.style.display = style === "bubbles" ? "" : "none";
    sizeRow.style.display = style === "bubbles" ? "" : "none";
    sizeSel.value = size();
    key.style.display = style === "bubbles" ? "" : "none";
    if (swatches) swatches.style.display = style === "bubbles" ? "none" : "";
    if (bar) bar.style.display = style === "bubbles" ? "none" : "";
    if (style === "bubbles") drawKey();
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
  map.on("zoomend", () => { if (style === "bubbles") drawKey(); });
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
    // as occurrence, the mean on the first line as a share of hauls
    const c = map.queryRenderedFeatures(e.point, { layers: ["atlas"] })[0]?.properties.cpue, first = box.querySelector("b");
    if (measure() === "occurrence" && typeof c === "number" && first?.nextSibling) {
      first.textContent = `${+(c * 100).toPrecision(2)}%`;
      first.nextSibling.textContent = " of hauls caught it, the atlas's mean";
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
