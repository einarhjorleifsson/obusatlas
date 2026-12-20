// static.js — the atlas's tiles made in the browser, for the static page.
//
// In the served map R cuts each tile from DuckDB (map.R's tiles()). A static
// page has no server: export_static.R bundles the atlas layer with one token
// row, so that ogis writes its controls, legend and popups as usual and asks
// for its tiles at bundle-grid://atlas/{z}/{x}/{y}?<the filters>, and this
// script answers those addresses in ogis's place. It makes each tile by the
// rules of map.R's SQL, from the files export_static.R writes beside the page:
//   atlas/cells.json       the cells, and by view those fished: their hauls
//                          averaged (h), every haul (a) and surveys (u);
//   atlas/t/<taxon>.json   by view, the hauls that caught the taxon (p), and
//                          by measure its means (c; null where caught with no
//                          mean), hauls (h) and surveys (u) averaged; for a
//                          measure with classes of its own (BANDS.sets), each
//                          mean's class too (k, null where absent or not
//                          counted); for the change, its two means (b, f).
// A cell is an index into cells.json's lon and lat. map.R puts START, BANDS and
// NOT_RECORDED in front of this script, and page.js after it.
(() => {
  const DIR = "atlas/";
  const get = url => fetch(url).then(r => {
    if (!r.ok) throw new Error(`${url}: ${r.status}`);
    return r.json();
  });
  // a taxon's file: its name with every run of other characters than letters
  // and digits one "_", as export_static.R writes it
  const file = sp => `${DIR}t/${sp.replace(/[^A-Za-z0-9]+/g, "_")}.json`;
  const cellsAt = get(`${DIR}cells.json`);
  const taxa = new Map();
  const taxon = sp => {
    if (!taxa.has(sp)) taxa.set(sp, get(file(sp)).catch(e => { taxa.delete(sp); throw e; }));
    return taxa.get(sp);
  };

  // A vector tile's bytes, each layer [name, keys, features, type], a feature
  // [geometry commands, values by key (null: the key left out)], values doubles
  const writer = () => {
    let buf = new Uint8Array(1024), pos = 0;
    const grow = n => {
      if (pos + n > buf.length) {
        const b = new Uint8Array(Math.max(2 * buf.length, pos + n));
        b.set(buf.subarray(0, pos));
        buf = b;
      }
    };
    const w = {
      varint(v) { grow(10); while (v > 127) { buf[pos++] = (v % 128) | 128; v = Math.floor(v / 128); } buf[pos++] = v; },
      double(v) { grow(8); new DataView(buf.buffer).setFloat64(pos, v, true); pos += 8; },
      field(tag, bytes) { w.varint(tag); w.varint(bytes.length); grow(bytes.length); buf.set(bytes, pos); pos += bytes.length; },
      bytes() { return buf.slice(0, pos); }
    };
    return w;
  };
  const text = new TextEncoder();
  const mvtLayer = (name, keys, feats, type) => {
    const layer = writer(), index = new Map(), values = [];
    layer.varint(15 << 3); layer.varint(2);
    layer.field(1 << 3 | 2, text.encode(name));
    for (const [geom, vals] of feats) {
      const feat = writer(), tags = writer(), g = writer();
      vals.forEach((v, k) => {
        if (v === null || v === undefined) return;
        let i = index.get(v);
        if (i === undefined) { i = values.length; index.set(v, i); values.push(v); }
        tags.varint(k); tags.varint(i);
      });
      feat.field(2 << 3 | 2, tags.bytes());
      feat.varint(3 << 3); feat.varint(type);
      for (const c of geom) g.varint(c);
      feat.field(4 << 3 | 2, g.bytes());
      layer.field(2 << 3 | 2, feat.bytes());
    }
    for (const k of keys) layer.field(3 << 3 | 2, text.encode(k));
    for (const v of values) { const val = writer(); val.varint(3 << 3 | 1); val.double(v); layer.field(4 << 3 | 2, val.bytes()); }
    layer.varint(5 << 3); layer.varint(4096);
    return layer.bytes();
  };
  const zz = v => (v << 1) ^ (v >> 31);

  const CELL_KEYS = ["v", "cpue", "n_units", "n_hauls", "n_present", "n_hauls_all", "b", "f"];
  const tile = async url => {
    const m = url.match(/\/(\d+)\/(\d+)\/(\d+)(?:\?(.*))?$/);
    const z = +m[1], x = +m[2], y = +m[3], q = new URLSearchParams(m[4] ?? "");
    const sp = q.get("atlas_species") || START.species, vw = q.get("atlas_view") || START.view;
    let ms = q.get("atlas_measure") || START.measure;
    if (!BANDS.measures.includes(ms)) ms = START.measure;
    const [C, T] = await Promise.all([cellsAt, taxon(sp)]);
    const f = C.fished[vw];
    if (!f) return new ArrayBuffer(0);
    const tv = T.views[vw] ?? {}, a = tv[ms], p = tv.p, inv = T.inv, top = TOPS[ms]?.[sp];
    const A = new Map(), P = new Map();
    if (a) a.i.forEach((ci, k) => A.set(ci, k));
    if (p) p.i.forEach((ci, k) => P.set(ci, p.n[k]));

    // the tile's bounds, and a place in its units (4,096, 64 beyond its edges)
    const n = 2 ** z, lon0 = x / n * 360 - 180, lon1 = (x + 1) / n * 360 - 180;
    const latOf = t => Math.atan(Math.sinh(Math.PI * (1 - 2 * t / n))) * 180 / Math.PI;
    const lat0 = latOf(y + 1), lat1 = latOf(y);
    const merc = lat => Math.log(Math.tan(Math.PI / 4 + lat * Math.PI / 360)), mN = merc(lat1), mS = merc(lat0);
    const ext = 4096, clamp = v => Math.max(-64, Math.min(ext + 64, v));
    const tx = lon => Math.round((lon - lon0) / (lon1 - lon0) * ext);
    const ty = lat => Math.round((mN - merc(lat)) / (mN - mS) * ext);
    const W = C.cell[0] / 2, H = C.cell[1] / 2;

    // every cell fished in the view: the taxon's mean where it was caught, 0
    // where it was not, NOT_RECORDED where an invertebrate was not looked for,
    // and no value where it was caught with no mean
    const cells = [];
    f.i.forEach((ci, k) => {
      const lon = C.lon[ci], lat = C.lat[ci];
      if (lon < lon0 - W || lon > lon1 + W || lat < lat0 - H || lat > lat1 + H) return;
      const left = clamp(tx(lon - W)), right = clamp(tx(lon + W)), top_ = clamp(ty(lat + H)), bottom = clamp(ty(lat - H));
      if (left === right || top_ === bottom) return;
      const ai = A.get(ci), pn = P.get(ci), has = ai !== undefined;
      const c = has ? a.c[ai] : undefined;
      // a measure with classes of its own: by its class, its mean as it is (a
      // change caught in the later half only has none)
      const kc = has && a.k ? a.k[ai] : null, cls = kc !== null && kc !== undefined;
      const noMean = has && !cls && c === null, absent = has && !cls && c === 0;
      const v = noMean ? null : absent ? 0 : cls ? BANDS.v[kc] : has && c > 0 ? Math.max(c, 1.0001e-4)
        : pn !== undefined ? null : inv ? NOT_RECORDED : 0;
      const cpue = absent || (pn === undefined && !inv) ? 0 : cls || (has && c > 0) ? c : null;
      const b = has && a.b ? a.b[ai] : null, fv = has && a.f ? a.f[ai] : null;
      const nh = has && a.h[ai] !== null ? a.h[ai] : inv ? 0 : f.h[k];
      const nu = has && a.u[ai] !== null ? a.u[ai] : inv ? 0 : f.u[k];
      cells.push([[9, zz(left), zz(top_), 26, zz(right - left), 0, 0, zz(bottom - top_), zz(left - right), 0, 15],
                  [v, cpue, nu, nh, pn ?? 0, f.a[k], b, fv]]);
    });
    // the centres of the cells that caught the taxon (every haul), in the tile
    // that holds the centre: q, the mean's share of the taxon's scale (up to
    // 1), and over, whether it is above it
    const centres = [];
    if (p) p.i.forEach(ci => {
      const lon = C.lon[ci], lat = C.lat[ci];
      if (lon < lon0 || lon >= lon1 || lat < lat0 || lat >= lat1) return;
      const ai = A.get(ci), c = ai === undefined ? null : a.c[ai];
      // the means are written to six digits: one equal to the scale's top (a
      // species in few cells) must not come out above it
      const qv = c > 0 && top ? Math.min(c / top, 1) : null;
      const over = c === null || !top ? null : c > top * (1 + 1e-5) ? 1 : 0;
      centres.push([[9, zz(tx(lon)), zz(ty(lat))], [qv, over]]);
    });
    const out = writer();
    out.field(3 << 3 | 2, mvtLayer("cells", CELL_KEYS, cells, 3));
    out.field(3 << 3 | 2, mvtLayer("centres", ["q", "over"], centres, 1));
    return out.bytes().buffer;
  };

  // ogis registered its own answer to these addresses, for bundled rows; this
  // one takes its place. Tiles ogis asked for before still come back from its
  // own, so once the map is idle they are asked for again, at another address
  // (MapLibre fetches nothing again for the address it holds)
  maplibregl.addProtocol("bundle-grid", async req => {
    try {
      return { data: await tile(req.url) };
    } catch (e) {
      console.error("atlas tile", e);
      return { data: new ArrayBuffer(0) };
    }
  });
  const map = og.map;
  if (map) {
    map.once("idle", () => {
      const src = map.getSource("atlas");
      if (src?.tiles) src.setTiles(src.tiles.map(u => `${u}${u.includes("?") ? "&" : "?"}made=page`));
    });
    map.triggerRepaint();
  }
})();
