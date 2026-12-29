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
    xLimits: [-0.08, 0.08],
    yLimits: [0, 0.11],
    power: 0.6,
    tint: 1,
    title: "Sur-représentation / sous-représentation des races sur le département",
    subtitle: "par rapport à la moyenne française.",
    caption: "Source : Icad, 2023.",
    xTitle: "Différence entre la part de la race dans l'ensemble des chiens du département vs celle de la race en France",
    yTitle: "Part de la race dans l'ensemble des chiens du département",
    yTitleShort: "Part de la race dans le département"
  };

  // palette du script R : rev(c(...)), 11 couleurs réparties sur ±0,082 (milieu = 0)
  const PALETTE = ["#094220", "#00441b", "#238b45", "#66c2a4", "#ccece6", "grey",
                   "#fc9272", "#ef3b2c", "#99000d", "#67000d", "#511019"].reverse();
  const CLIM = 0.082;
  const SIZE_BREAKS = [100, 1000, 10000];
  const MS = 700;                                   // durée des transitions

  const CSS = `
  .sr-root { --sr-halo: rgba(255,255,255,.85); --sr-grid: rgba(128,128,128,.22); font-size: 15px; position: relative; }
  .quarto-dark .sr-root, [data-bs-theme="dark"] .sr-root { --sr-halo: rgba(25,25,25,.85); }
  .sr-controls { display: flex; flex-wrap: wrap; gap: 8px 22px; align-items: center; margin: 0 0 10px; }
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
  const signed = (v, d = 2) => (v > 0 ? "+" : v < 0 ? "−" : "") + Math.abs(v * 100).toLocaleString("fr-FR", { minimumFractionDigits: d, maximumFractionDigits: d });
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

  function init(el) {
    if (el.__surrep) return;
    el.__surrep = true;
    if (typeof d3 === "undefined") { el.textContent = "surrep.js : D3 (v7) n'est pas chargé."; return; }
    injectCSS();
    const o = readOptions(el);
    el.classList.add("sr-root");
    el.innerHTML = `
      <div class="sr-controls">
        <label>Département <select class="sr-select" aria-label="Choix du département"></select></label>
        <label><input type="checkbox" class="sr-all"> Afficher tous les noms de races</label>
      </div>
      <div class="sr-title" role="heading" aria-level="3"></div>
      <div class="sr-sub"></div>
      <div class="sr-legends">
        <div><div class="sr-leg-title">Sur-représentation</div><div class="sr-leg-bar"></div>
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

    const byDep = d3.group(rows, d => d.dep);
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

    let token = 0, lastData = null;

    async function show(key, animate) {
      current = key;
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
      const H = Math.round(clamp(W * 0.78, 420, 760));
      const M = narrow ? { t: 10, r: 14, b: 30, l: 46 } : { t: 12, r: 26, b: 34, l: 72 };
      const iw = W - M.l - M.r, ih = H - M.t - M.b;
      svg.attr("viewBox", `0 0 ${W} ${H}`).attr("height", H);

      const x = d3.scalePow().exponent(o.power).domain(o.xLimits).range([M.l, M.l + iw]).clamp(true);
      const y = d3.scalePow().exponent(o.power).domain(o.yLimits).range([M.t + ih, M.t]).clamp(true);
      const xs = narrow ? 0.04 : 0.02;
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
      const sMin = narrow ? 14 : 18, sMax = clamp(iw * 0.075, 32, 58);
      const sideOf = p => sMin + t01(p) * (sMax - sMin);
      const fsOf = p => (narrow ? 8 : 9) + t01(p) * (narrow ? 2.5 : 3.5);

      // noms de races : on masque ceux qui chevauchent un nom déjà placé (priorité aux grosses populations)
      const showAll = q(".sr-all").checked, placed = [];
      data.forEach(d => {
        d.side = sideOf(d.pop); d.fs = fsOf(d.pop);
        const w = d.race.length * d.fs * 0.58, cx = clamp(x(d.diff), M.l + w / 2, M.l + iw - w / 2);
        const top = y(d.pct) + d.side / 2 + 1, b = { x0: cx - w / 2 - 2, x1: cx + w / 2 + 2, y0: top - 1, y1: top + d.fs + 1 };
        d.lx = cx - x(d.diff);
        d.showLab = showAll || !placed.some(p => b.x0 < p.x1 && b.x1 > p.x0 && b.y0 < p.y1 && b.y1 > p.y0);
        if (d.showLab) placed.push(b);
      });

      // filtres de teinte (silhouette colorée par l'écart, comme l'aesthetic color de geom_image)
      const flt = defs.selectAll("filter").data(data.filter(d => d.img && imgOK.get(d.img)), d => d.race);
      const fe = flt.enter().append("filter").attr("id", d => `${uid}-${raceIds.get(d.race)}`).attr("color-interpolation-filters", "sRGB")
        .attr("x", "-5%").attr("y", "-5%").attr("width", "110%").attr("height", "110%");
      fe.append("feFlood").attr("flood-opacity", o.tint).attr("flood-color", d => colorScale(d.diff)).attr("result", "f");
      fe.append("feComposite").attr("in", "f").attr("in2", "SourceAlpha").attr("operator", "in").attr("result", "c");
      const mg = fe.append("feMerge"); mg.append("feMergeNode").attr("in", "SourceGraphic"); mg.append("feMergeNode").attr("in", "c");
      const T = s => animate ? s.transition().duration(MS) : s;
      T(flt.select("feFlood")).attr("flood-color", d => colorScale(d.diff));

      // points
      const pts = gPts.selectAll("g.sr-pt").data(data, d => d.race);
      pts.exit().interrupt().transition().duration(animate ? 250 : 0).style("opacity", 0).remove();
      const ent = pts.enter().append("g").attr("class", "sr-pt").style("opacity", 0)
        .attr("transform", d => `translate(${x(d.diff)},${y(d.pct)})`);
      ent.append("image"); ent.append("circle");
      const all = ent.merge(pts).order();

      all.each(function (d) {
        const g = d3.select(this), ok = d.img && imgOK.get(d.img), c = colorScale(d.diff);
        g.select("image").style("display", ok ? null : "none").attr("href", ok ? d.img : null)
          .attr("x", -d.side / 2).attr("y", -d.side / 2).attr("width", d.side).attr("height", d.side)
          .attr("filter", ok ? `url(#${uid}-${raceIds.get(d.race)})` : null);
        g.select("circle").style("display", ok ? "none" : null).attr("r", d.side * 0.3)
          .attr("stroke", "rgba(255,255,255,.8)").attr("stroke-width", 1).attr("fill", c);
      });
      T(all).attr("transform", d => `translate(${x(d.diff)},${y(d.pct)})`).style("opacity", 1);

      const labs = gLabs.selectAll("text.sr-lab").data(data, d => d.race);
      labs.exit().interrupt().transition().duration(animate ? 250 : 0).style("opacity", 0).remove();
      const labEnt = labs.enter().append("text").attr("class", "sr-lab").attr("text-anchor", "middle").style("opacity", 0)
        .attr("transform", d => `translate(${x(d.diff) + d.lx},${y(d.pct) + d.side / 2 + d.fs})`);
      const labAll = labEnt.merge(labs).text(d => d.race).attr("font-size", d => d.fs);
      T(labAll).attr("transform", d => `translate(${x(d.diff) + d.lx},${y(d.pct) + d.side / 2 + d.fs})`).style("opacity", d => d.showLab ? 0.9 : 0);
      const labOf = d => labAll.filter(l => l.race === d.race);

      all.on("pointerenter pointermove", function (ev, d) {
        d3.select(this).raise(); labOf(d).interrupt().raise().style("opacity", 1);
        const [px, py] = d3.pointer(ev, plot);
        tip.style("display", "block").html(
          `<b>${d.race}</b>Population : ${nf.format(d.pop)} chien${d.pop > 1 ? "s" : ""}<br>` +
          `Part dans le département : ${pct(d.pct, 2)}<br>` +
          `Écart vs France : <span style="color:${d3.color(colorScale(d.diff)).brighter(.7)}">${signed(d.diff)} pt</span>`);
        const tw = tip.node().offsetWidth, th = tip.node().offsetHeight;
        tip.style("left", clamp(px + 14, 0, plot.clientWidth - tw) + "px")
           .style("top", (py - th - 12 < 0 ? py + 18 : py - th - 12) + "px");
      }).on("pointerleave", function (ev, d) {
        labOf(d).style("opacity", d.showLab ? 0.9 : 0);
        tip.style("display", "none");
      });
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
    q(".sr-all").addEventListener("change", () => lastData && render(lastData, true));
    let raf = 0;
    new ResizeObserver(() => { cancelAnimationFrame(raf); raf = requestAnimationFrame(() => lastData && render(lastData, false)); }).observe(plot);
    show(current, false);
  }

  window.SurRep = { init };
  const auto = () => document.querySelectorAll(".surrep").forEach(init);
  if (document.readyState === "loading") document.addEventListener("DOMContentLoaded", auto); else auto();
})();
