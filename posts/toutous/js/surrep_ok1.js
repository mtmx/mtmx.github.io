/* ============================================================================
   surrep.js — Sur / sous-représentation des races de chiens par département
   Version interactive (D3 v7) du graphique ggplot "geom_image" :
     x = écart (part dans le département − part en France), échelle puissance 0,6
     y = part de la race dans le département,                échelle puissance 0,6
     couleur = écart (palette divergente), taille = population
   Utilisation : un <div class="surrep"></div> + d3 v7 + ce script.
   Options (attributs data-* du div) :
     data-csv         CSV principal (défaut data/surrep_dep_race.csv)
                      colonnes : departement, race, population, pct_pop_tot, diff_pct_fr [, image_loc]
     data-geo         geojson des départements (facultatif, pour afficher les noms)
     data-ref         CSV facultatif (nom_s, image_hund_loc) si image_loc est absent du CSV principal
     data-img-base    préfixe ajouté devant les chemins d'images (défaut : aucun)
     data-default     département affiché au départ (défaut 63)
     data-x-limits    "-0.08,0.08"      data-y-limits "0,0.11"      data-power "0.6"
     data-title, data-subtitle, data-caption, data-tint (0 à 1 : opacité de la teinte des images)
   ============================================================================ */
(function () {
  "use strict";

  const DEFAULTS = {
    csv: "data/surrep_dep_race.csv",
    geo: "",
    ref: "",
    imgBase: "",
    defaultDep: "63",
    xLimits: [-1, 1],
    yLimits: [0, 0.11],
    power: 0.5,
    tint: 1,
    title: "Sur-représentation / sous-représentation des races sur le département",
    subtitle: "par rapport à la moyenne française.",
    caption: "Source : Icad, 2023.",
    xTitle: "Différence entre la part de la race dans l'ensemble des chiens du département vs celle de la race en France",
    yTitle: "Part de la race dans l'ensemble des chiens du département",
    yTitleShort: "Part de la race dans le département"
  };

  // palette du script R : rev(c(...)), 11 couleurs réparties sur ±0,082 (milieu = 0)
  const PALETTE = ["#094220", "#00441b", "#238b45","#41ae76", "#66c2a4", "#99d8c9", "grey",
                   "#fc9272", "#ef3b2c","#ef3b2c", "#99000d", "#67000d", "#511019"].reverse();
  const CLIM = 0.982;
  const SIZE_BREAKS = [100, 1000, 10000];
  const MS = 700;                                   // durée des transitions

  const CSS = `
  .sr-root { --sr-halo: rgba(255,255,255,.85); --sr-grid: rgba(128,128,128,.22); font-size: 15px; position: relative; }
  .quarto-dark .sr-root, [data-bs-theme="dark"] .sr-root { --sr-halo: rgba(25,25,25,.85); }
  .sr-controls { display: flex; justify-content: space-between; align-items: flex-start; gap: 14px; margin: 0 0 10px; }
  .sr-ctl-left { display: flex; flex-direction: column; gap: 6px; min-width: 0; }
  .sr-hint { font-size: 12px; opacity: .65; }
  .sr-minimap { width: 150px; flex: none; }
  .sr-minimap svg { display: block; width: 100%; height: auto; overflow: visible; }
  .sr-dep { fill: rgba(128,128,128,.28); stroke: rgba(128,128,128,.75); stroke-width: .4; cursor: pointer; outline: none; }
  .sr-dep:hover, .sr-dep:focus { fill: rgba(224,112,42,.55); }
  .sr-dep.sr-sel { fill: #e0702a; stroke: currentColor; stroke-width: .8; }
  .sr-dep.sr-nodata { fill: rgba(128,128,128,.12); cursor: default; }
  .sr-lead line { stroke-width: 1.2px; opacity: .75; pointer-events: none; }
  .sr-lead circle { stroke: #fff; stroke-width: 1px; pointer-events: none; }
  @media (max-width: 560px) { .sr-minimap { width: 108px; } }
  .sr-controls label { display: inline-flex; gap: 8px; align-items: center; margin: 0; }
  .sr-select { font: inherit; padding: 5px 8px; border-radius: 6px; border: 1px solid rgba(128,128,128,.5); background: transparent; color: inherit; max-width: 100%; }
  .sr-title { font-weight: 700; font-size: 1.15em; line-height: 1.25; margin: 6px 0 0; }
  .sr-sub { margin: 2px 0 8px; opacity: .75; }
  .sr-legends { display: flex; flex-wrap: wrap; gap: 8px 36px; align-items: flex-end; margin: 4px 0 6px; font-size: 12px; }
  .sr-leg-title { font-weight: 600; margin-bottom: 4px; }
  .sr-leg-bar { width: 220px; max-width: 100%; height: 12px; border-radius: 2px; }
  .sr-leg-scale { display: flex; justify-content: space-between; width: 220px; max-width: 100%; opacity: .8; }
  .sr-leg-size { display: flex; align-items: flex-end; gap: 14px; }
  .sr-leg-size > div { display: flex; flex-direction: column; align-items: center; gap: 3px; opacity: .85; }
  .sr-leg-dot { border-radius: 50%; background: rgba(128,128,128,.55); }
  .sr-plot { position: relative; width: 100%; }
  .sr-plot svg { display: block; width: 100%; overflow: visible; }
  .sr-plot text { fill: currentColor; font-family: inherit; }
  .sr-axis path, .sr-axis line { stroke: rgba(128,128,128,.55); }
  .sr-axis text { font-size: 11px; opacity: .8; }
  .sr-grid line { stroke: var(--sr-grid); }
  .sr-grid path { display: none; }
  .sr-zero { stroke: currentColor; stroke-width: 1.2; }
  .sr-pt { cursor: pointer; }
  .sr-lab { font-weight: 700; paint-order: stroke; stroke: var(--sr-halo); stroke-width: 2.5px; stroke-linejoin: round; pointer-events: none; }
  .sr-axtitle { font-size: 12px; opacity: .85; }
  .sr-xtitle { text-align: center; font-size: 12px; opacity: .85; margin: 4px 0 0; }
  .sr-caption { font-size: 12px; opacity: .6; margin: 6px 0 0; }
  .sr-tip { position: absolute; pointer-events: none; display: none; z-index: 5; padding: 7px 10px; border-radius: 6px; font-size: 12.5px; line-height: 1.4;
            background: rgba(25,30,38,.94); color: #fff; box-shadow: 0 4px 14px rgba(0,0,0,.25); max-width: 260px; }
  .sr-tip b { display: block; font-size: 13.5px; margin-bottom: 2px; }
  .sr-warn { font-size: 12px; color: #c0392b; margin: 6px 0 0; word-break: break-all; }
  .sr-msg { padding: 16px; opacity: .7; }
  `;

  const nf = new Intl.NumberFormat("fr-FR");
  const pct = (v, d = 1) => (v * 100).toLocaleString("fr-FR", { minimumFractionDigits: d, maximumFractionDigits: d }) + " %";
  const signed = (v, d = 1) => (v > 0 ? "+" : v < 0 ? "−" : "") + Math.abs(v * 100).toLocaleString("fr-FR", { minimumFractionDigits: d, maximumFractionDigits: d });
  const tickPct = v => { const n = Math.round(v * 100); return (n < 0 ? "−" : "") + Math.abs(n) + " %"; };
  const clamp = (v, a, b) => Math.max(a, Math.min(b, v));
  // "01" -> "1", "2A" -> "2A" : clé commune
  const depKey = s => String(s).trim().toUpperCase().replace(/^0+(?=\d)/, "");
  const depCode = k => (/^\d$/.test(k) ? "0" + k : k);
  const num = (s, d) => { const a = String(s || "").split(",").map(parseFloat); return a.length === 2 && a.every(Number.isFinite) ? a : d; };

  const colorScale = d3.scaleLinear()
    .domain(d3.range(PALETTE.length).map(i => -CLIM + i * 2 * CLIM / (PALETTE.length - 1)))
    .range(PALETTE).interpolate(d3.interpolateRgb).clamp(true);

  function injectCSS() {
    if (document.getElementById("sr-css")) return;
    const st = document.createElement("style"); st.id = "sr-css"; st.textContent = CSS; document.head.appendChild(st);
  }

  function readOptions(el) {
    const d = el.dataset;
    return {
      csv: d.csv || DEFAULTS.csv, geo: d.geo || DEFAULTS.geo, ref: d.ref || DEFAULTS.ref,
      imgBase: d.imgBase || DEFAULTS.imgBase, defaultDep: depKey(d.default || DEFAULTS.defaultDep),
      xLimits: num(d.xLimits, DEFAULTS.xLimits), yLimits: num(d.yLimits, DEFAULTS.yLimits),
      power: d.power ? +d.power : DEFAULTS.power, tint: d.tint !== undefined ? +d.tint : DEFAULTS.tint,
      title: d.title || DEFAULTS.title, subtitle: d.subtitle || DEFAULTS.subtitle, caption: d.caption || DEFAULTS.caption,
      xTitle: d.xTitle || DEFAULTS.xTitle, yTitle: d.yTitle || DEFAULTS.yTitle, yTitleShort: DEFAULTS.yTitleShort
    };
  }

  const imgCache = new Map();                                   // url -> Promise<bool>
  const loadImg = url => {
    if (!imgCache.has(url)) imgCache.set(url, new Promise(res => {
      const i = new Image(); i.onload = () => res(true); i.onerror = () => res(false); i.src = url;
      setTimeout(() => res(false), 8000);
    }));
    return imgCache.get(url);
  };
  const imgOK = new Map();

  /* Placement sans chevauchement : chaque race = un rectangle (image + nom). Les rectangles sont
     rappelés vers leur vraie position (x, y) tout en étant écartés les uns des autres ; la plus petite
     population se déplace le plus. Un trait relie ensuite l'image décalée à sa vraie position. */
  function placeAll(data, x, y, B) {
    const MAXD = 0.015;
    const n = data.length;
    const it = data.map((d, i) => {
      const ax = x(d.diff), ay = y(d.pct);
      const bx = [x(d.diff - MAXD), x(d.diff + MAXD)].sort((a, b) => a - b);   // déplacement limité à ±1,5 point
      const by = [y(Math.max(0, d.pct - MAXD)), y(d.pct + MAXD)].sort((a, b) => a - b);
      return { d, ax, ay, x: ax, y: ay, bx, by, k: i, m: d.vis * d.vis,
               hw: Math.max(d.vis, d.lw) / 2 + 1.5, up: d.vis / 2 + 1, dn: d.vis / 2 + d.lh + 3 };
    });
    const fit = p => {
      const lx = Math.max(p.bx[0], B.x0 + p.hw), hx = Math.min(p.bx[1], B.x1 - p.hw);
      const ly = Math.max(p.by[0], B.y0 + p.up), hy = Math.min(p.by[1], B.y1 - p.dn);
      p.x = lx <= hx ? clamp(p.x, lx, hx) : p.ax;
      p.y = ly <= hy ? clamp(p.y, ly, hy) : clamp(p.ay, B.y0 + p.up, Math.max(B.y0 + p.up, B.y1 - p.dn));
    };
    it.forEach(fit);
    const ITER = 800, FREE = 560;
    for (let t = 0; t < ITER; t++) {
      const k = t < ITER - FREE ? 0.01 + 0.08 * (1 - t / (ITER - FREE)) : 0;   // rappel vers la vraie position
      if (k) it.forEach(p => { p.x += (p.ax - p.x) * k; p.y += (p.ay - p.y) * k; });
      for (let i = 0; i < n; i++) for (let j = i + 1; j < n; j++) {
        const a = it[i], b = it[j];
        const ox = a.hw + b.hw - Math.abs(a.x - b.x);
        if (ox <= 0) continue;
        const oy = Math.min(a.y + a.dn, b.y + b.dn) - Math.max(a.y - a.up, b.y - b.up);
        if (oy <= 0) continue;
        const wa = b.m / (a.m + b.m), wb = 1 - wa;
        if (ox < oy) {
          const s = a.x === b.x ? (a.k < b.k ? -1 : 1) : Math.sign(a.x - b.x);
          a.x += s * ox * wa; b.x -= s * ox * wb;
        } else {
          const ca = a.y + (a.dn - a.up) / 2, cb = b.y + (b.dn - b.up) / 2;
          const s = ca === cb ? (a.k < b.k ? -1 : 1) : Math.sign(ca - cb);
          a.y += s * oy * wa; b.y -= s * oy * wb;
        }
      }
      it.forEach(fit);
    }
    // dernier filet de sécurité : les chevauchements restants (souvent coincés contre l'axe) sont dégagés vers le haut
    for (let t = 0; t < 300; t++) {
      let any = false;
      for (let i = 0; i < n; i++) for (let j = i + 1; j < n; j++) {
        const A = it[i], Bb = it[j];
        const ox = A.hw + Bb.hw - Math.abs(A.x - Bb.x);
        const oy = Math.min(A.y + A.dn, Bb.y + Bb.dn) - Math.max(A.y - A.up, Bb.y - Bb.up);
        if (ox <= 0.5 || oy <= 0.5) continue;
        any = true;
        const up = A.y <= Bb.y ? A : Bb;                       // celui du haut remonte
        up.y -= oy + 0.5; fit(up);
      }
      if (!any) break;
    }
    it.forEach(p => {
      p.d.ax = p.ax; p.d.ay = p.ay; p.d.nx = p.x; p.d.ny = p.y;
      p.d.moved = Math.hypot(p.x - p.ax, p.y - p.ay) > Math.max(5, p.d.vis * 0.45);
    });
  }

  function init(el) {
    if (el.__surrep) return;
    el.__surrep = true;
    if (typeof d3 === "undefined") { el.textContent = "surrep.js : D3 (v7) n'est pas chargé."; return; }
    injectCSS();
    const o = readOptions(el);
    el.classList.add("sr-root");
    el.innerHTML = `
      <div class="sr-controls">
        <div class="sr-ctl-left">
          <label>Département <select class="sr-select" aria-label="Choix du département"></select></label>
          <div class="sr-hint">Ou cliquez sur la carte&nbsp;→</div>
        </div>
        <div class="sr-minimap"><svg viewBox="0 0 150 150" role="group" aria-label="Carte des départements"></svg></div>
      </div>
      <div class="sr-title" role="heading" aria-level="3"></div>
      <div class="sr-sub"></div>
      <div class="sr-legends">
        <div><div class="sr-leg-title">Sous-représentation / Sur-représentation</div><div class="sr-leg-bar"></div>
          <div class="sr-leg-scale"><span>−8 %</span><span>0</span><span>+8 %</span></div></div>
        <div><div class="sr-leg-title">Population</div><div class="sr-leg-size"></div></div>
      </div>
      <div class="sr-plot"><svg role="img" aria-label="Graphique de sur et sous-représentation des races"></svg><div class="sr-tip"></div></div>
      <div class="sr-xtitle"></div>
      <div class="sr-caption"></div>
      <div class="sr-warn"></div>`;
    const q = s => el.querySelector(s);
    q(".sr-xtitle").textContent = o.xTitle;
    q(".sr-caption").textContent = o.caption;
    q(".sr-leg-bar").style.background = `linear-gradient(to right, ${PALETTE.join(",")})`;

    Promise.all([
      d3.csv(o.csv),
      o.geo ? d3.json(o.geo).catch(() => null) : null,
      o.ref ? d3.csv(o.ref).catch(() => null) : null
    ]).then(([raw, geo, ref]) => start(el, o, raw, geo, ref))
      .catch(err => { q(".sr-plot").innerHTML = `<div class="sr-msg">Données indisponibles (${o.csv} : ${err.message || err}).</div>`; });
  }

  function start(el, o, raw, geo, ref) {
    const q = s => el.querySelector(s);
    const refImg = new Map();
    (ref || []).forEach(d => refImg.set((d.nom_s || "").trim(), (d.image_hund_loc || "").trim()));
    const imgUrl = p => (p && /\.(png|jpe?g|webp|gif|svg)$/i.test(p.trim())) ? o.imgBase + encodeURI(p.trim()) : null;

    const rows = raw.map(d => {
      const race = String(d.race ?? d.nom_s ?? "").trim();
      return { dep: depKey(d.departement), race, pop: +d.population, pct: +d.pct_pop_tot, diff: +d.diff_pct_fr,
               img: imgUrl(d.image_loc !== undefined ? d.image_loc : refImg.get(race)) };
    }).filter(d => d.race && d.dep && [d.pop, d.pct, d.diff].every(Number.isFinite));
    if (!rows.length) { q(".sr-plot").innerHTML = '<div class="sr-msg">Aucune ligne valide dans le CSV.</div>'; return; }

    // une race ne doit apparaître qu'une fois par département : lignes strictement identiques -> une seule ;
    // lignes différentes pour la même race (ex. deux graphies) -> cumul des effectifs et parts
    const norm = r => r.normalize("NFD").replace(/[\u0300-\u036f]/g, "").replace(/[\s'’-]+/g, " ").toLowerCase().trim();
    const merged = [];
    d3.group(rows, d => d.dep + "|" + norm(d.race)).forEach(g => {
      const uniq = []; g.forEach(r => { if (!uniq.some(u => u.pop === r.pop && u.pct === r.pct && u.diff === r.diff)) uniq.push(r); });
      const m = { ...(uniq.find(r => r.img) || uniq[0]) };
      if (uniq.length > 1) { m.pop = d3.sum(uniq, r => r.pop); m.pct = d3.sum(uniq, r => r.pct); m.diff = d3.sum(uniq, r => r.diff); }
      merged.push(m);
    });
    const byDep = d3.group(merged, d => d.dep);
    const names = new Map();
    if (geo && geo.features) geo.features.forEach(f => {
      const p = f.properties || {}; const k = depKey(p.INSEE_DEP ?? p.departement ?? ""); if (k) names.set(k, p.NOM_DEP || "");
    });
    const deps = [...byDep.keys()].sort((a, b) => (parseInt(a) || 999) - (parseInt(b) || 999) || a.localeCompare(b));
    const label = k => depCode(k) + (names.get(k) ? " – " + names.get(k) : "");

    const sel = q(".sr-select");
    deps.forEach(k => { const op = document.createElement("option"); op.value = k; op.textContent = label(k); sel.appendChild(op); });
    let current = byDep.has(o.defaultDep) ? o.defaultDep : deps[0];
    sel.value = current;

    // identifiant stable des filtres de teinte, un par race
    const raceIds = new Map([...new Set(rows.map(d => d.race))].map((r, i) => [r, i]));
    const uid = "sr" + Math.random().toString(36).slice(2, 7);

    const plot = q(".sr-plot"), svg = d3.select(plot).select("svg"), tip = d3.select(q(".sr-tip"));
    const defs = svg.append("defs");
    const gGrid = svg.append("g").attr("class", "sr-grid");
    const gX = svg.append("g").attr("class", "sr-axis");
    const gY = svg.append("g").attr("class", "sr-axis");
    const zero = svg.append("line").attr("class", "sr-zero");
    const gPts = svg.append("g");
    const gLabs = svg.append("g").style("pointer-events", "none");   // noms au-dessus de toutes les images
    const yTitle = svg.append("text").attr("class", "sr-axtitle").attr("text-anchor", "middle");

    // mesure du texte (pour réserver la place des noms)
    const mctx = document.createElement("canvas").getContext("2d");
    const fam = getComputedStyle(el).fontFamily;
    const measure = (t, fs) => { mctx.font = `700 ${fs}px ${fam}`; return mctx.measureText(t).width; };
    const wrap = (text, fs, maxW) => {                                  // 2 lignes maximum
      if (measure(text, fs) <= maxW || !text.includes(" ")) return [text];
      const w = text.split(" "); let best = [text], bestV = Infinity;
      for (let i = 1; i < w.length; i++) {
        const a = w.slice(0, i).join(" "), b = w.slice(i).join(" "), v = Math.max(measure(a, fs), measure(b, fs));
        if (v < bestV) { bestV = v; best = [a, b]; }
      }
      return best;
    };

    // mini-carte cliquable (deps.geojson)
    const featKey = f => depKey((f.properties || {}).INSEE_DEP ?? (f.properties || {}).departement ?? "");
    let markSel = () => {};
    if (geo && geo.features && geo.features.length) {
      let c = geo.features[0].geometry.coordinates; while (Array.isArray(c) && Array.isArray(c[0])) c = c[0];
      const proj = Math.abs(c[0]) > 1000 ? d3.geoIdentity().reflectY(true)           // coordonnées projetées (Lambert-93)
                                          : d3.geoConicConformal().parallels([44, 49]).rotate([-3, 0]);
      proj.fitExtent([[3, 3], [147, 147]], geo);
      const mini = d3.select(q(".sr-minimap svg"));
      const mpaths = mini.selectAll("path").data(geo.features).join("path").attr("d", d3.geoPath(proj))
        .attr("class", f => "sr-dep" + (byDep.has(featKey(f)) ? "" : " sr-nodata"))
        .attr("role", "button").attr("tabindex", f => byDep.has(featKey(f)) ? 0 : null)
        .attr("aria-label", f => (f.properties || {}).NOM_DEP || featKey(f));
      mpaths.append("title").text(f => depCode(featKey(f)) + " – " + ((f.properties || {}).NOM_DEP || ""));
      const pick = f => { const k = featKey(f); if (byDep.has(k) && k !== current) { sel.value = k; show(k, true); } };
      mpaths.on("click", (ev, f) => pick(f)).on("keydown", (ev, f) => { if (ev.key === "Enter" || ev.key === " ") { ev.preventDefault(); pick(f); } });
      markSel = k => mpaths.classed("sr-sel", f => featKey(f) === k);
    } else { q(".sr-minimap").style.display = "none"; q(".sr-hint").style.display = "none"; }

    let token = 0, lastData = null;

    async function show(key, animate) {
      current = key; sel.value = key; markSel(key);
      const data = byDep.get(key).slice().sort((a, b) => b.pop - a.pop);   // grosses populations dessinées en premier
      const my = ++token;
      await Promise.all(data.filter(d => d.img && !imgOK.has(d.img)).map(d => loadImg(d.img).then(ok => imgOK.set(d.img, ok))));
      if (my !== token) return;                                            // sélection plus récente entre-temps
      lastData = data;
      // diagnostic : images référencées mais introuvables (=> affichées en disques)
      const bad = data.filter(d => d.img && imgOK.get(d.img) === false);
      q(".sr-warn").textContent = bad.length
        ? `${bad.length} image(s) introuvable(s), par ex. ${new URL(bad[0].img, document.baseURI).href} — vérifiez que le dossier d'images est publié à cet endroit (ou utilisez data-img-base).`
        : "";
      if (bad.length) console.warn("surrep.js : images introuvables", bad.map(d => new URL(d.img, document.baseURI).href));
      q(".sr-title").textContent = o.title;
      q(".sr-sub").textContent = (names.get(key) ? names.get(key) + " (" + depCode(key) + ")" : "Département " + depCode(key)) + " · " + o.subtitle;
      render(data, animate);
    }

    function render(data, animate) {
      const W = Math.max(plot.clientWidth, 280), narrow = W < 560;
      const H = Math.round(narrow ? clamp(W * 2.1, 640, 900) : clamp(W * 0.8, 460, 800));
      const M = narrow ? { t: 10, r: 14, b: 30, l: 46 } : { t: 12, r: 26, b: 34, l: 72 };
      const iw = W - M.l - M.r, ih = H - M.t - M.b;
      svg.attr("viewBox", `0 0 ${W} ${H}`).attr("height", H);

      const x = d3.scalePow().exponent(o.power).domain(o.xLimits).range([M.l, M.l + iw]).clamp(true);
      const y = d3.scalePow().exponent(o.power).domain(o.yLimits).range([M.t + ih, M.t]).clamp(true);
      const xs = narrow ? 0.04 : 0.2;
      const xt = d3.range(Math.ceil(o.xLimits[0] / xs - 1e-9), Math.floor(o.xLimits[1] / xs + 1e-9) + 1).map(i => +(i * xs).toFixed(2));
      const yt = d3.range(Math.ceil(o.yLimits[0] / 0.01 - 1e-9), Math.floor(o.yLimits[1] / 0.01 + 1e-9) + 1).map(i => +(i * 0.01).toFixed(2));

      gGrid.selectAll("*").remove();
      gGrid.append("g").attr("transform", `translate(${M.l},0)`).call(d3.axisLeft(y).tickValues(yt).tickSize(-iw).tickFormat(""));
      gGrid.append("g").attr("transform", `translate(0,${M.t + ih})`).call(d3.axisBottom(x).tickValues(xt).tickSize(-ih).tickFormat(""));
      gX.attr("transform", `translate(0,${M.t + ih})`).call(d3.axisBottom(x).tickValues(xt).tickFormat(tickPct).tickSizeOuter(0));
      gX.selectAll("text").attr("class", null);
      gY.attr("transform", `translate(${M.l},0)`).call(d3.axisLeft(y).tickValues(yt).tickFormat(tickPct).tickSizeOuter(0));
      [gX, gY].forEach(g => g.selectAll(".tick text").style("font-size", "11px").style("opacity", .8));
      zero.attr("x1", x(0)).attr("x2", x(0)).attr("y1", M.t).attr("y2", M.t + ih);
      yTitle.attr("transform", `translate(${narrow ? 10 : 16},${M.t + ih / 2}) rotate(-90)`).text(narrow ? o.yTitleShort : o.yTitle);

      // tailles : population -> côté de l'image (échelle "aire", comme scale_size_continuous)
      const pmin = d3.min(data, d => d.pop), pmax = d3.max(data, d => d.pop);
      const t01 = p => pmax > pmin ? Math.sqrt((p - pmin) / (pmax - pmin)) : 0.5;
      const sMin = narrow ? 12 : 16, sMax = clamp(iw * 0.06, narrow ? 24 : 28, 48);
      const sideOf = p => sMin + t01(p) * (sMax - sMin);
      const fsOf = p => (narrow ? 7.5 : 8.5) + t01(p) * (narrow ? 2 : 3.5);

      // gabarit de chaque race (image + nom), puis placement sans chevauchement
      data.forEach(d => {
        d.hasImg = !!(d.img && imgOK.get(d.img));
        d.side = sideOf(d.pop); d.fs = fsOf(d.pop);
        d.vis = d.hasImg ? d.side : d.side * 0.6;                    // taille visible (disque si pas d'image)
        d.lines = wrap(d.race, d.fs, narrow ? 62 : 90);
        d.lw = d3.max(d.lines, l => measure(l, d.fs));
        d.lh = d.lines.length * d.fs * 1.08;
      });
      placeAll(data, x, y, { x0: M.l, x1: M.l + iw, y0: M.t, y1: M.t + ih });

      // filtres de teinte (silhouette colorée par l'écart, comme l'aesthetic color de geom_image)
      const flt = defs.selectAll("filter").data(data.filter(d => d.hasImg), d => d.race);
      const fe = flt.enter().append("filter").attr("id", d => `${uid}-${raceIds.get(d.race)}`).attr("color-interpolation-filters", "sRGB")
        .attr("x", "-5%").attr("y", "-5%").attr("width", "110%").attr("height", "110%");
      fe.append("feFlood").attr("flood-opacity", o.tint).attr("flood-color", d => colorScale(d.diff)).attr("result", "f");
      fe.append("feComposite").attr("in", "f").attr("in2", "SourceAlpha").attr("operator", "in").attr("result", "c");
      const mg = fe.append("feMerge"); mg.append("feMergeNode").attr("in", "SourceGraphic"); mg.append("feMergeNode").attr("in", "c");
      const T = s => animate ? s.transition().duration(MS) : s;
      T(flt.select("feFlood")).attr("flood-color", d => colorScale(d.diff));

      // images / disques
      const pts = gPts.selectAll("g.sr-pt").data(data, d => d.race);
      pts.exit().interrupt().transition().duration(animate ? 250 : 0).style("opacity", 0).remove();
      const ent = pts.enter().append("g").attr("class", "sr-pt").style("opacity", 0)
        .attr("transform", d => `translate(${d.nx},${d.ny})`);
      ent.append("image"); ent.append("circle");
      const all = ent.merge(pts).order();

      all.each(function (d) {
        const g = d3.select(this), c = colorScale(d.diff);
        g.select("image").style("display", d.hasImg ? null : "none").attr("href", d.hasImg ? d.img : null)
          .attr("x", -d.side / 2).attr("y", -d.side / 2).attr("width", d.side).attr("height", d.side)
          .attr("filter", d.hasImg ? `url(#${uid}-${raceIds.get(d.race)})` : null);
        g.select("circle").style("display", d.hasImg ? "none" : null).attr("r", d.vis / 2)
          .attr("stroke", "rgba(255,255,255,.8)").attr("stroke-width", 1).attr("fill", c);
      });
      T(all).attr("transform", d => `translate(${d.nx},${d.ny})`).style("opacity", 1);

      // noms (toujours tous affichés, sur 1 ou 2 lignes, sous l'image)
      const labPos = d => `translate(${d.nx},${d.ny + d.vis / 2 + d.fs * 0.95})`;
      const labs = gLabs.selectAll("text.sr-lab").data(data, d => d.race);
      labs.exit().interrupt().transition().duration(animate ? 250 : 0).style("opacity", 0).remove();
      const labEnt = labs.enter().append("text").attr("class", "sr-lab").attr("text-anchor", "middle").style("opacity", 0).attr("transform", labPos);
      const labAll = labEnt.merge(labs).attr("font-size", d => d.fs).each(function (d) {
        const t = d3.select(this); t.selectAll("tspan").remove();
        d.lines.forEach((l, i) => t.append("tspan").attr("x", 0).attr("dy", i ? d.fs * 1.08 : 0).text(l));
      });
      T(labAll).attr("transform", labPos).style("opacity", 0.92);
      const labOf = d => labAll.filter(l => l.race === d.race);

      all.on("pointerenter pointermove", function (ev, d) {
        d3.select(this).raise(); labOf(d).raise();
        const [px, py] = d3.pointer(ev, plot);
        tip.style("display", "block").html(
          `<b>${d.race}</b>Population : ${nf.format(d.pop)} chien${d.pop > 1 ? "s" : ""}<br>` +
          `Part dans le département : ${pct(d.pct, 1)}<br>` +
          `Écart vs France : <span style="color:${d3.color(colorScale(d.diff)).brighter(.7)}">${signed(d.diff)} pt</span>`);
        const tw = tip.node().offsetWidth, th = tip.node().offsetHeight;
        tip.style("left", clamp(px + 14, 0, plot.clientWidth - tw) + "px")
           .style("top", (py - th - 12 < 0 ? py + 18 : py - th - 12) + "px");
      }).on("pointerleave", () => tip.style("display", "none"));
      svg.on("click", ev => { if (ev.target === svg.node()) tip.style("display", "none"); });

      // légende des tailles (mêmes tailles que les points)
      const lg = q(".sr-leg-size"); lg.innerHTML = "";
      let lb = SIZE_BREAKS.filter(b => b >= pmin && b <= pmax);
      if (lb.length < 2) lb = [...new Set([...lb, pmin, pmax])].sort((a, b) => a - b);
      lb.forEach(b => {
        const s = sideOf(b), div = document.createElement("div");
        div.innerHTML = `<span class="sr-leg-dot" style="width:${s}px;height:${s}px"></span><span>${nf.format(b)}</span>`;
        lg.appendChild(div);
      });
    }

    sel.addEventListener("change", () => show(sel.value, true));
    let raf = 0;
    new ResizeObserver(() => { cancelAnimationFrame(raf); raf = requestAnimationFrame(() => lastData && render(lastData, false)); }).observe(plot);
    show(current, false);
  }

  window.SurRep = { init };
  const auto = () => document.querySelectorAll(".surrep").forEach(init);
  if (document.readyState === "loading") document.addEventListener("DOMContentLoaded", auto); else auto();
})();
