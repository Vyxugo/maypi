// The planet, the sheet and its pages. Every piece of the sheet can be selected,
// dragged, resized, recoloured, rewritten, replaced or removed, like in a slide.
(() => {
  const $ = (s, r = document) => r.querySelector(s), $$ = (s, r = document) => [...r.querySelectorAll(s)];
  const phone = () => innerWidth <= 820;
  let lang = "es", style = "cascade", chosen = false, map = null, sel = null, fresh = false, zoom = 1, inside = false, pages = { at: 0, items: [] };
  let rows = [], active = 0, file = "", world = null, pins = [], count = 0, sharpFor = "";
  const t = k => (TEXT[lang] || TEXT.en)[k] ?? k;
  const act = (type, data = {}) => Shiny.setInputValue("act", { type, ...data, n: Math.random() }, { priority: "event" });
  const work = (type, data) => { busy(true, t("working"), true); act(type, data); };
  const el = (tag, props = {}, ...kids) => { const e = document.createElement(tag); for (const [k, v] of Object.entries(props)) k.startsWith("on") ? e.addEventListener(k.slice(2), v) : k === "class" ? e.className = v : k in e ? e[k] = v : e.setAttribute(k, v); e.append(...kids.filter(x => x != null)); return e; };
  const clamp = (x, a, b) => Math.min(b, Math.max(a, x));

  const ICON = {
    undo: "M9 7H15a5 5 0 0 1 0 10H8M9 7l3-3M9 7l3 3", redo: "M15 7H9a5 5 0 0 0 0 10h7M15 7l-3-3M15 7l-3 3", plus: "M12 5v14M5 12h14", minus: "M5 12h14", text: "M5 7V5h14v2M12 5v14M9 19h6",
    image: "M4 5h16v14H4zM4 16l5-5 4 4 2-2 5 5M15.5 9.5h.01", down: "M12 4v11M7 11l5 5 5-5M5 20h14", close: "M6 6l12 12M18 6L6 18", trash: "M5 7h14M10 4h4M7 7l1 13h8l1-13M10 11v5M14 11v5",
    hand: "M12 3v18M3 12h18M12 3l-2.5 2.5M12 3l2.5 2.5M12 21l-2.5-2.5M12 21l2.5-2.5M3 12l2.5-2.5M3 12l2.5 2.5M21 12l-2.5-2.5M21 12l-2.5 2.5", near: "M11 4a7 7 0 1 0 0 14 7 7 0 0 0 0-14zM16 16l4 4M8 11h6M11 8v6", far: "M11 4a7 7 0 1 0 0 14 7 7 0 0 0 0-14zM16 16l4 4M8 11h6",
    file: "M6 3h8l4 4v14H6zM14 3v4h4M12 17v-6M9.5 13.5L12 11l2.5 2.5", ideas: "M9 18h6M10 21h4M8.5 14.5A6 6 0 1 1 15.500 14.5c-.7.7-1 1.300-1 2h-5c0-.7-.3-1.300-1-2z", camera: "M4 8h3l2-3h6l2 3h3v11H4zM12 10a3.500 3.500 0 1 0 0 7 3.500 3.500 0 0 0 0-7z"
  };
  Object.assign(ICON, {
    home: "M4 11l8-7 8 7M6 9.500V20h12V9.500M10 20v-6h4v6", map: "M12 21s6.500-6 6.500-11a6.500 6.500 0 0 0-13 0c0 5 6.500 11 6.500 11zM12 7.700a2.300 2.300 0 1 0 0 4.600 2.300 2.300 0 0 0 0-4.600z", examples: "M4 4h6.500v6.500H4zM13.500 4H20v6.500h-6.500zM4 13.500h6.500V20H4zM13.500 13.500H20V20h-6.500z",
    guide: "M12 3a9 9 0 1 0 0 18 9 9 0 0 0 0-18zM9.500 9.700a2.500 2.500 0 1 1 3.700 2.200c-.800.450-1.200 1-1.200 1.900M12 16.900h.01", planet: "M12 3a9 9 0 1 0 0 18 9 9 0 0 0 0-18zM3 12h18M12 3c5 5 5 13 0 18M12 3c-5 5-5 13 0 18", layers: "M12 4l9 5-9 5-9-5zM3 14l9 5 9-5",
    extent: "M4 9V4h5M15 4h5v5M20 15v5h-5M9 20H4v-5", copy: "M9 9h11v11H9zM15 9V4H4v11h5", code: "M8 7l-5 5 5 5M16 7l5 5-5 5", back: "M9 7H15a5 5 0 0 1 0 10H8M9 7l3-3M9 7l3 3", same: "M4 5h9v9H4zM16 9h4v10H9v-2",
    options: "M4 7h9M17 7h3M4 17h3M11 17h9M15 4.500v5M9 14.500v5", square: "M5 5h14v14H5z", rounded: "M9 5h6a4 4 0 0 1 4 4v6a4 4 0 0 1-4 4H9a4 4 0 0 1-4-4V9a4 4 0 0 1 4-4z", round: "M12 4a8 8 0 1 0 0 16 8 8 0 0 0 0-16z",
    tl: "M4 4h16v16H4zM7.500 7.500h3v3h-3z", tr: "M4 4h16v16H4zM13.500 7.500h3v3h-3z", bl: "M4 4h16v16H4zM7.500 13.500h3v3h-3z", br: "M4 4h16v16H4zM13.500 13.500h3v3h-3z"
  });
  const GITHUB = "M12 2a10 10 0 0 0-3.160 19.490c.5.090.68-.220.68-.480v-1.700c-2.780.600-3.370-1.340-3.370-1.340-.450-1.160-1.110-1.470-1.110-1.470-.910-.620.070-.610.070-.610 1 .070 1.530 1.030 1.530 1.030.890 1.530 2.340 1.090 2.910.830.090-.650.350-1.090.630-1.340-2.220-.250-4.550-1.110-4.550-4.940 0-1.090.390-1.980 1.030-2.680-.100-.250-.450-1.270.100-2.650 0 0 .840-.270 2.750 1.020a9.560 9.560 0 0 1 5 0c1.910-1.290 2.750-1.020 2.750-1.020.550 1.380.200 2.400.100 2.650.640.700 1.030 1.590 1.030 2.680 0 3.840-2.340 4.690-4.570 4.930.360.310.680.920.680 1.850v2.750c0 .270.180.580.690.480A10 10 0 0 0 12 2z";
  const icon = k => { const s = document.createElementNS("http://www.w3.org/2000/svg", "svg"); s.setAttribute("viewBox", "0 0 24 24"); s.setAttribute("aria-hidden", "true"); const p = document.createElementNS(s.namespaceURI, "path"); p.setAttribute("d", k === "github" ? GITHUB : ICON[k]); if (k === "github") s.classList.add("solid"); s.append(p); return s; };
  const iconButton = (k, label, f, cls = "ico") => el("button", { type: "button", class: cls, title: label, "aria-label": label, onclick: f }, icon(k));

  // Choices: value and word.
  const CHOICES = {
    background: [["", "auto"], ["none"], ["satellite"], ["topographic"], ["relief", "reliefBg"], ["elevation"], ["slope"], ["landcover", "landcoverBg"], ["streets"], ["gray"], ["ocean"], ["sentinel"], ["ndvi"], ["ndre"], ["gndvi"], ["evi"], ["savi"], ["ndmi"], ["ndwi"], ["vhi"], ["agriculture"], ["infrared"]],
    focus: [["", "auto"], ["country"], ["region"], ["province"], ["district"]],
    palette: [["inkaverse"], ["andes"], ["gray", "grayPal"]],
    lang: [["en", "English"], ["es", "Español"], ["pt", "Português"]],
    connector: [["lines"], ["curve"], ["arrow"], ["none", "noLines"]],
    symbol: [["pin"], ["circle"], ["star"], ["triangle"], ["square"], ["chakana"]],
    north: [["arrow"], ["rose"], ["cross"], ["circle"], ["chakana"]],
    frame: [["simple", "simpleFrame"], ["double"], ["zebra"], ["antique"], ["corners"]],
    context: [["none"], ["satellite"], ["relief", "reliefBg"], ["ocean"], ["gray"]]
  };
  const fill = (s, name, value) => { s.replaceChildren(...CHOICES[name].map(([v, k]) => el("option", { value: v }, t(k || v)))); s.value = value ?? ""; if (s.selectedIndex < 0) s.selectedIndex = 0; };

  function translate() {
    document.documentElement.lang = lang;
    $$("[data-t]").forEach(e => e.textContent = t(e.dataset.t));
    $$("[data-h]").forEach(e => { e.title = t(e.dataset.h); e.setAttribute("aria-label", t(e.dataset.h)); });
    $$("select[data-opt]").forEach(s => CHOICES[s.dataset.opt] && fill(s, s.dataset.opt, s.value));
    $$(".langs button").forEach(b => { b.classList.toggle("on", b.value === lang); b.setAttribute("aria-pressed", b.value === lang); });
    mode(); places(); strip(); inspect(); mini();
  }

  // Home, map, examples and help ----------------------------------------------
  const here = () => document.body.dataset.view === "map";
  function go(v) {
    if (!$("#v-" + v) && v !== "map") v = "home";
    document.body.dataset.view = v; $(".app").inert = v !== "map"; $$(".page").forEach(p => { p.hidden = p.id !== "v-" + v; p.scrollTop = 0; });
    $$(".menu a").forEach(a => a.getAttribute("href") === "#" + v ? a.setAttribute("aria-current", "page") : a.removeAttribute("aria-current"));
    if (v === "map") requestAnimationFrame(() => { if (world) world.invalidateSize(); if (!isWorld()) fit(); });
  }

  // Planet -------------------------------------------------------------------
  const isWorld = () => $(".app").dataset.mode === "world";
  function mode(m) {
    if (m) $(".app").dataset.mode = m;
    $("#planet span").textContent = t(isWorld() ? "sheetBack" : "planet");
    $(".begin").hidden = !isWorld() || !!map || rows.some(r => at(r));
    if (m === "sheet") requestAnimationFrame(fit);
    if (m === "world") { select(null); setTimeout(() => world && world.invalidateSize(), 60); }
  }
  const at = r => { const k = /^\s*\(?\s*(-?\d+(?:\.\d+)?)\s*[,; \t]\s*(-?\d+(?:\.\d+)?)\s*\)?\s*(?:[,;]\s*(.*))?$/.exec(r.coords || ""); return k && Math.abs(k[1]) <= 90 && Math.abs(k[2]) <= 180 ? { lat: +k[1], lng: +k[2], name: k[3] || "" } : null; };
  const PIN = '<svg viewBox="0 0 32 44"><path d="M16 1C7.700 1 1.500 7.300 1.500 15.300 1.500 26 16 43 16 43s14.500-17 14.500-27.700C30.500 7.300 24.300 1 16 1z" fill="#D8343A" stroke="#fff" stroke-width="2"/><path d="M13 8h6v3h3v6h-3v3h-6v-3h-3v-6h3z" fill="#F0B93A"/></svg>';
  function drawPins() {
    if (!world) return; pins.forEach(p => p.remove()); pins = [];
    rows.forEach((r, i) => {
      const k = at(r); if (!k) return;
      const p = L.marker(k, { draggable: true, icon: L.divIcon({ className: "pin" + (i === active ? " on" : ""), html: PIN, iconSize: [32, 44], iconAnchor: [16, 43] }) }).addTo(world);
      if (r.name) p.bindTooltip(document.createTextNode(r.name).textContent.replace(/[<>&]/g, ""), { permanent: true, direction: "right", offset: [14, -28], className: "pin-name" });
      p.on("dragend", () => { const g = p.getLatLng().wrap(); r.coords = `${g.lat.toFixed(5)}, ${g.lng.toFixed(5)}`; active = i; changed(); places(); });
      p.on("click", () => { active = i; places(); approach(k); });
      pins.push(p);
    });
  }
  const view = () => { const b = rows.map(at).filter(Boolean); return b.length ? L.latLngBounds(b.map(k => [k.lat, k.lng])) : null; };
  const pad = () => ({ padding: [60, 60] });
  function fly(b, near = 9) { if (world && b) world.flyToBounds(b, { ...pad(), maxZoom: Math.max(near, Math.min(world.getZoom(), 15)), duration: 1.1 }); }
  // Like in a geographic information system: every click puts the pin and comes
  // closer, until the plot is seen. After that a click only moves the pin.
  const calm = () => matchMedia("(prefers-reduced-motion: reduce)").matches;
  const closer = z => z < 6 ? 8 : z < 10 ? 12 : z < 14 ? 16 : z;
  function approach(k) { if (world) world.flyTo(k, closer(world.getZoom()), { duration: 0.9, animate: !calm() }); }
  function lens(k) {
    if (!world) return;
    if (k !== "all") return world.setZoom(Math.round(world.getZoom()) + (k === "in" ? 1 : -1));
    const b = view(); if (b) world.flyToBounds(b, { ...pad(), maxZoom: 12, duration: 0.9, animate: !calm() }); else world.flyTo([2, -52], 3, { duration: 0.9, animate: !calm() });
  }
  function ready() {
    const w = window.HTMLWidgets && HTMLWidgets.find("#world"), m = w && w.getMap && w.getMap();
    if (!m) return setTimeout(ready, 150);
    world = m; m.invalidateSize(); drawPins();
    L.control.scale({ imperial: false, position: "bottomleft", maxWidth: 120 }).addTo(m);
    // A double click only zooms, so the pin waits for a moment.
    let one = 0;
    m.on("dblclick", () => { clearTimeout(one); one = 0; });
    m.on("click", e => {
      clearTimeout(one);
      if (e.originalEvent && e.originalEvent.detail > 1) return;
      one = setTimeout(() => {
        const g = e.latlng.wrap(), r = rows[active] || rows[0]; file = "";
        r.coords = `${g.lat.toFixed(5)}, ${g.lng.toFixed(5)}`; changed(); places(); approach(e.latlng);
      }, 240);
    });
  }

  // Sites ---------------------------------------------------------------------
  const blank = () => ({ k: ++count, name: "", coords: "", group: "", photos: [] });
  const changed = () => $("#create").classList.toggle("hot", !!map);
  function guess() { if (!chosen && !map) { const s = rows.filter(r => at(r)).length > 1 ? "sites" : "cascade"; if (s !== style) card(s); } }
  function places() {
    if (!rows.length) rows = [blank()]; active = clamp(active, 0, rows.length - 1);
    const box = $("#places"); box.classList.toggle("one", rows.length === 1);
    if (file) { box.replaceChildren(el("div", { class: "place on file" }, el("div", {}, el("b", {}, t("fileUsed")), el("span", {}, file)), iconButton("close", t("removePlace"), () => { file = ""; rows = [blank()]; places(); }))); drawPins(); mode(); return; }
    box.replaceChildren(...rows.map((r, i) => {
      const pic = el("button", { type: "button", class: "pic" + (r.photos.length ? " has" : ""), title: t(r.photos.length ? "photoMore" : "photoAdd"), "aria-label": t(r.photos.length ? "photoMore" : "photoAdd"), onclick: () => ask("photos", { row: r.k }) }, icon(r.photos.length ? "plus" : "camera"));
      const name = el("input", { type: "text", placeholder: t("namePh"), value: r.name, "aria-label": t("namePh"), oninput: e => { r.name = e.target.value; changed(); }, onchange: () => drawPins(), onfocus: () => mark(i) });
      const pos = el("input", { type: "text", placeholder: t("coordPh"), value: r.coords, "aria-label": "latitude, longitude", spellcheck: false, onfocus: () => mark(i), oninput: e => { r.coords = e.target.value; changed(); }, onchange: () => settle(r), onkeydown: e => { if (e.key === "Enter") { settle(r); if (at(r)) create(); } },
        onpaste: e => { const s = (e.clipboardData.getData("text") || "").trim().split(/\r?\n/).filter(x => x.trim()); if (s.length < 2) return; e.preventDefault(); rows.splice(i, 1, ...s.map(x => ({ ...blank(), coords: x.trim() }))); rows.forEach(split); changed(); places(); fly(view()); } });
      const d = el("div", { class: "place" + (i === active ? " on" : "") }, pic, el("div", { class: "two" }, name, pos), rows.length > 1 ? iconButton("close", t("removePlace"), () => { rows.splice(i, 1); changed(); places(); }, "ico small") : null);
      if (r.photos.length) d.append(el("div", { class: "shots" }, ...r.photos.map((f, j) => { const b = el("button", { type: "button", title: t("remove"), "aria-label": t("remove"), onclick: () => { r.photos.splice(j, 1); changed(); places(); if (map && at(r)) create(true); } }, icon("close")); b.style.backgroundImage = `url("${f.url}")`; return b; })));
      drop(d, fs => ask("photos", { row: r.k }, fs)); return d;
    }));
    drawPins(); guess(); mode();
  }
  function mark(i) { active = i; $$(".place").forEach((e, j) => e.classList.toggle("on", i === j)); }
  const split = r => { const k = at(r); if (k && k.name) { r.name = r.name || k.name; r.coords = `${k.lat}, ${k.lng}`; } };
  function settle(r) {
    split(r); if (!r.coords.trim()) return places(); if (at(r)) { places(); fly(view()); } else act("parse", { row: r.k, coords: r.coords });
  }

  // Files: chosen, dropped or pasted -------------------------------------------
  function ask(id, target, files) {
    if (target) act("target", target);
    const f = $("#" + id); if (!files) { f.value = ""; f.click(); return; }
    const d = new DataTransfer(); [...files].slice(0, f.multiple ? 20 : 1).forEach(x => d.items.add(x)); f.files = d.files; window.jQuery(f).trigger("change");
  }
  const isImage = f => /^image\//.test(f.type) || /\.(png|jpe?g|webp|tiff?|heic)$/i.test(f.name);
  function drop(e, f) {
    e.addEventListener("dragover", v => { v.preventDefault(); v.stopPropagation(); e.classList.add("over"); });
    e.addEventListener("dragleave", () => e.classList.remove("over"));
    e.addEventListener("drop", v => { v.preventDefault(); v.stopPropagation(); e.classList.remove("over"); const fs = [...v.dataTransfer.files].filter(isImage); if (fs.length) f(fs, v); });
  }
  const under = v => { const r = paper().getBoundingClientRect(), x = (v.clientX - r.left) / r.width, y = (v.clientY - r.top) / r.height; return { x, y, q: map && map.pieces.filter(q => ["photo", "window"].includes(q.kind) && x > q.x && x < q.x + q.w && y > q.y && y < q.y + q.h).pop() }; };

  // Sheet ------------------------------------------------------------------------
  const paper = () => $(".paper");
  let base = 0;
  function fit() {
    const p = paper(), s = $(".stage"); if (!p.dataset.ratio) return; const r = +p.dataset.ratio;
    base = Math.min(s.clientWidth - 24, (s.clientHeight - 24) * r); if (base <= 0) return;
    p.style.width = base * zoom + "px"; p.style.height = base * zoom / r + "px"; $("#zfit").textContent = Math.round(zoom * 100) + "%"; s.classList.toggle("wide", zoom > 1.01); mini();
  }
  function setZoom(z, v) {
    const s = $(".stage"), p = paper(), a = p.getBoundingClientRect(), b = s.getBoundingClientRect(), x = v ? v.clientX : b.left + b.width / 2, y = v ? v.clientY : b.top + b.height / 2, fx = (x - a.left) / a.width, fy = (y - a.top) / a.height;
    zoom = clamp(z, 0.5, 6); if (Math.abs(zoom - 1) < 0.04) zoom = 1; fit();
    const c = p.getBoundingClientRect(); s.scrollLeft += c.left + fx * c.width - x; s.scrollTop += c.top + fy * c.height - y; sharp();
  }
  const later = (f, ms = 450) => { let k; return (...a) => { clearTimeout(k); k = setTimeout(() => f(...a), ms); }; };
  const sharp = later(() => { if (map && zoom > 1.3 && sharpFor !== map.src) { sharpFor = map.src; act("sharp"); } }, 700);
  addEventListener("resize", later(fit, 80));

  function draw(m) {
    if (holding) { waiting = m; return; }
    const other = map && map.page !== m.page, first = !map; map = m; const p = paper(), i = $("img", p), next = new Image();
    if (other) { zoom = 1; inside = false; }
    style = m.options.style; card(style); $("#create").classList.remove("hot");
    next.onload = () => {
      if (map !== m) return;
      i.src = m.src; i.alt = m.caption; p.dataset.ratio = m.width / m.height;
      $$(".piece", p).forEach(e => e.remove()); m.pieces.slice().sort((a, b) => b.w * b.h - a.w * a.h).forEach((q, z) => p.append(piece(q, z)));
      const last = fresh && m.pieces.filter(q => q.id.startsWith(fresh)).pop(), typing = fresh === "text"; fresh = false; if (last) sel = last.id;
      if (sel && !m.pieces.some(q => q.id === sel)) sel = null;
      $$("[data-map]").forEach(b => b.hidden = false); $("#code").textContent = m.code; $("[data-act=undo]").disabled = !m.undo; $("[data-act=redo]").disabled = !m.redo;
      if (first || isWorld()) mode("sheet"); fit(); select(sel); busy(false); if (zoom > 1.3) sharp();
      if (last && typing) { const f = $(".right input[type=text]"); if (f) { f.focus(); f.select(); } }
    };
    next.src = m.src; options(m);
  }
  // The options of the page that is open.
  function options(m) {
    if (!m) return Object.fromEntries($$("[data-opt]").map(e => [e.dataset.opt, e.type === "checkbox" ? e.checked : e.value]));
    const v = { ...m.options, ...m.block, qr: m.qr }; $$("[data-opt]").forEach(e => { const k = e.dataset.opt; if (!(k in v) || e === document.activeElement) return; if (e.type === "checkbox") e.checked = !!v[k]; else e.value = k === "font" && v[k] === "Arial" ? "" : v[k] ?? ""; });
  }

  const box = q => ({ left: q.x * 100 + "%", top: q.y * 100 + "%", width: q.w * 100 + "%", height: q.h * 100 + "%" });
  function piece(q, z) {
    const d = el("div", { class: "piece", tabIndex: 0, role: "button" }, el("i"));
    d.dataset.id = q.id; d.dataset.kind = q.kind; d.setAttribute("aria-label", name(q)); Object.assign(d.style, box(q), { zIndex: z + 1 });
    d.addEventListener("pointerdown", e => grab(e, d, q)); d.addEventListener("focus", () => { if (sel !== q.id && !pan) select(q.id); });
    d.addEventListener("dblclick", () => { if (q.kind === "text") inline(d, q); if (["photo", "window"].includes(q.kind)) ask("swap", { id: q.id }); });
    return d;
  }
  const name = q => q.kind === "text" ? q.text : t("p_" + (q.kind === "panel" ? q.id : q.kind));
  const now = () => map && map.pieces.find(q => q.id === sel);
  function select(id) { if (id !== sel) inside = false; sel = id; $$(".piece").forEach(e => { e.classList.toggle("on", e.dataset.id === id); e.classList.toggle("inside", inside && e.dataset.id === "main"); }); inspect(); mini(); }

  // Actions of the selected piece. The images have a small bar next to them, never
  // on top, and the view of the main map is changed from the bar above the sheet.
  function mini() {
    $(".mini")?.remove(); const q = now(), top = $("#inmap"); top.hidden = true; if (!q || isWorld() || holding) return;
    const go = f => e => { e.stopPropagation(); f(); };
    if (q.id === "main") {
      const z = map.options.zoom || 1; top.hidden = false; $('.piece[data-id="main"]')?.classList.toggle("inside", inside);
      top.replaceChildren(iconButton("far", t("mapOut"), go(() => work("view", { zoom: z / 1.25 }))), iconButton("near", t("mapIn"), go(() => work("view", { zoom: z * 1.25 }))), iconButton("hand", t("panIn"), go(() => { inside = !inside; mini(); }), "ico" + (inside ? " on" : "")));
    }
    if (!["photo", "window"].includes(q.kind)) return;
    const b = el("div", { class: "mini" }, el("button", { type: "button", class: "tool", onclick: go(() => ask("swap", { id: q.id })) }, icon("image"), t("replace")), iconButton("trash", t("remove"), go(() => work("remove", { id: q.id }))));
    ["pointerdown", "dblclick"].forEach(k => b.addEventListener(k, e => e.stopPropagation())); paper().append(b);
    const p = paper(), W = p.clientWidth, H = p.clientHeight, w = b.offsetWidth, h = b.offsetHeight, a = p.getBoundingClientRect(), s = $(".stage").getBoundingClientRect();
    const x0 = s.left - a.left + 4, y0 = s.top - a.top + 4, x1 = s.right - a.left - w - 4, y1 = s.bottom - a.top - h - 4, over = q.y * H - h - 10, below = (q.y + q.h) * H + 14;
    b.style.left = clamp((q.x + q.w / 2) * W - w / 2, x0, Math.max(x0, x1)) + "px"; b.style.top = (over >= y0 ? Math.min(over, y1) : below <= y1 ? below : y0) + "px";
  }

  // A map that arrives while a piece is being moved waits until the piece is released.
  let pan = null, space = false, holding = false, waiting = null;
  function drag(e, f, end) {
    holding = true; $(".mini")?.remove();
    const move = v => f(v), up = v => { removeEventListener("pointermove", move); removeEventListener("pointerup", up); removeEventListener("pointercancel", up); holding = false; const sent = end(v), m = waiting; waiting = null; if (m) sent ? map = m : draw(m); };
    addEventListener("pointermove", move); addEventListener("pointerup", up); addEventListener("pointercancel", up);
  }
  function scroll(e, click) {
    const s = $(".stage"), x = e.clientX, y = e.clientY, l = s.scrollLeft, k = s.scrollTop; e.preventDefault(); pan = true; let far = false; s.classList.add("moving");
    drag(e, v => { if (Math.hypot(v.clientX - x, v.clientY - y) > 4) far = true; s.scrollLeft = l - v.clientX + x; s.scrollTop = k - v.clientY + y; }, () => { s.classList.remove("moving"); pan = null; if (!far && click) click(); else mini(); });
  }
  function grab(e, d, q) {
    if (e.target.closest("input")) return; if (e.button === 1 || space) return scroll(e); if (e.button) return; e.stopPropagation();
    const was = sel === q.id, touch = e.pointerType === "touch";
    // With the sheet enlarged, a map that is not selected moves the sheet.
    if (zoom > 1.01 && !was && q.kind === "panel" && !touch) return scroll(e, () => { d.focus({ preventScroll: true }); select(q.id); });
    // On a phone the first touch selects and the next one moves, so the page can still scroll.
    if (touch && !was) { select(q.id); return; }
    e.preventDefault(); d.focus({ preventScroll: true }); if (!was) select(q.id);
    const p = paper(), W = p.clientWidth, H = p.clientHeight, size = e.target.tagName === "I", look = inside && q.id === "main" && !size, x0 = e.clientX, y0 = e.clientY, free = q.kind === "panel" || q.kind === "photo" || q.kind === "window" && q.link != null;
    let moved = false, dx = 0, dy = 0, kw = 1, kh = 1;
    drag(e, v => {
      dx = v.clientX - x0; dy = v.clientY - y0; if (!moved && Math.hypot(dx, dy) < 4) return;
      if (!moved) { moved = true; d.classList.add("drag"); Object.assign(d.style, { backgroundImage: `url("${$("img", p).src}")`, backgroundSize: `${W}px ${H}px`, backgroundPosition: `${-q.x * W - 2}px ${-q.y * H - 2}px` }); }
      if (look) d.style.backgroundPosition = `${-q.x * W - 2 + dx}px ${-q.y * H - 2 + dy}px`;
      else if (size) {
        kw = Math.max(0.15, (q.w * W + dx) / (q.w * W)); kh = free && !v.shiftKey ? Math.max(0.15, (q.h * H + dy) / (q.h * H)) : kw;
        d.style.width = q.w * W * kw + "px"; d.style.height = q.h * H * kh + "px"; d.style.backgroundSize = `${W * kw}px ${H * kh}px`; d.style.backgroundPosition = `${-q.x * W * kw - 2}px ${-q.y * H * kh - 2}px`;
      } else { d.style.left = q.x * W + dx + "px"; d.style.top = q.y * H + dy + "px"; }
    }, v => {
      if (!moved) { mini(); return false; }
      if (v.type === "pointercancel") { d.classList.remove("drag"); d.style.backgroundImage = "none"; Object.assign(d.style, box(q)); mini(); return false; }
      if (look) work("view", { x: -dx / (q.w * W), y: dy / (q.h * H) }); else if (size) work("size", { id: q.id, w: kw, h: kh }); else work("move", { id: q.id, dx: dx / W * map.width, dy: -dy / H * map.height });
      return true;
    });
  }

  function inline(d, q) {
    const i = el("input", { class: "inline", value: q.text }); let done = false; $(".mini")?.remove();
    const end = ok => { if (done) return; done = true; const v = i.value; i.remove(); if (ok && v !== q.text) work("text", { key: q.label, value: v }); };
    i.addEventListener("keydown", e => { e.stopPropagation(); if (e.key === "Enter") end(true); if (e.key === "Escape") end(false); });
    i.addEventListener("blur", () => end(true)); d.append(i); i.focus(); i.select();
  }

  // Pages -----------------------------------------------------------------------
  function strip() {
    const s = $(".strip"); if (!pages.items.length) return s.replaceChildren(); const some = pages.items.filter(p => p.ready).length;
    s.replaceChildren(...pages.items.map((p, i) => {
      const b = el("button", { type: "button", class: "leaf" + (i + 1 === pages.at ? " on" : "") + (p.ready ? "" : " later"), title: p.ready ? `${t("page")} ${i + 1}` : t("openPage"), "aria-label": `${t("page")} ${i + 1}`, onclick: () => open(i + 1) }, el("img", { src: p.src, alt: "", draggable: false }), el("span", {}, String(i + 1)));
      const d = el("div", { class: "slot" }, b); if (pages.items.length > 1 && (some > 1 || !p.ready)) d.append(iconButton("close", t("delPage"), () => work("delpage", { i: i + 1, at: pages.at }), "ico cut")); return d;
    }), iconButton("plus", t("addPage"), () => { mode("sheet"); work("addpage"); }, "ico add"));
    $("#whichbox").hidden = some < 2; if (some < 2) $("#which").value = "one";
  }
  function open(i) { if (i < 1 || i > pages.items.length) return; if (i === pages.at) return mode("sheet"); sel = null; $(".mini")?.remove(); work("page", { i }); }

  // Panel of the selected piece ---------------------------------------------------
  const colour = (label, value, f) => el("label", {}, el("input", { type: "color", value: value || "#000000", onchange: e => f(e.target.value) }), el("span", {}, label));
  const pick = (key, value) => { const s = el("select", { "aria-label": t(key === "lang" ? "mapLang" : key), onchange: e => work("option", { name: key, value: e.target.value }) }); fill(s, key, value); return el("div", { class: "field" }, el("label", {}, t(key === "lang" ? "mapLang" : key)), s); };
  const range = (label, value, min, max, step, f) => el("div", { class: "field" }, el("label", {}, label), el("input", { type: "range", min, max, step, value, "aria-label": label, onchange: e => f(+e.target.value) }));
  const tone = o => (k, q) => colour(q && q.names && q.names[k] || t("c_" + k), o.colors[k], v => work("palette", { name: k, value: v }));

  // Buttons with a picture: one of them is on.
  const picks = (label, list, value, f) => el("div", { class: "field" }, el("label", {}, label), el("div", { class: "picks", role: "group", "aria-label": label }, ...list.map(([v, word, pic]) => el("button", { type: "button", class: v === value ? "on" : "", title: word, "aria-label": word, "aria-pressed": v === value, onclick: () => f(v) }, pic))));
  // Corner of the main map where the north arrow, the scale or the legend goes.
  function corner(q, k) {
    const m = map.pieces.find(p => p.id === "main"), gx = 2.5 / map.width, gy = 2.5 / map.height, x = k[1] === "l" ? m.x + gx : m.x + m.w - q.w - gx, y = k[0] === "t" ? m.y + gy : m.y + m.h - q.h - gy;
    work("move", { id: q.id, dx: (x - q.x) * map.width, dy: (q.y - y) * map.height });
  }

  // In a narrow window the panel takes the place of the sites, never of the map.
  let whole = false;
  function inspect() {
    const r = $(".right"), q = now(); if (!map) return; const o = map.options, color = tone(o); r.hidden = false; if (q) whole = false; r.classList.toggle("some", !!q || whole); $("#whole").classList.toggle("on", whole);
    if (!q) {
      r.replaceChildren(el("h2", {}, el("span", {}, t("whole")), iconButton("close", t("close"), () => { whole = false; inspect(); }, "ico narrow")), el("p", { class: "hint" }, t("help")), pick("lang", o.lang), pick("symbol", o.symbol), pick("connector", o.connector), pick("palette", o.palette),
        el("div", { class: "colors" }, color("site"), color("first"), color("second")),
        el("div", { class: "capt" }, el("label", {}, t("caption")), el("p", {}, map.caption), el("div", { class: "row-mp" }, el("button", { type: "button", class: "link", onclick: () => navigator.clipboard.writeText(map.caption).then(() => toast(t("copied"), true)) }, icon("copy"), t("copy")), el("button", { type: "button", class: "link", onclick: () => $("dialog").showModal() }, icon("code"), t("code")))));
      return;
    }
    const c = [el("h2", {}, el("span", {}, q.kind === "text" ? t("text") : name(q)), ...(q.id === "main" ? [] : [iconButton("trash", t("remove"), () => work("remove", { id: q.id }))]), iconButton("close", t("close"), () => select(null)))];
    if (q.kind === "text") c.push(el("div", { class: "field" }, el("label", {}, t("text")), el("input", { type: "text", value: q.text, onchange: e => work("text", { key: q.label, value: e.target.value }) })));
    if (q.kind === "legend") c.push(el("div", {}, el("label", {}, t("items")), ...q.items.map(i => el("div", { class: "item" + (i.text ? "" : " off") }, el("input", { type: "text", value: i.text || i.key, "aria-label": i.key, onchange: e => work("text", { key: i.key, value: e.target.value }) }), el("button", { type: "button", class: "ico small", title: t("remove"), "aria-label": t("remove") + " " + i.key, onclick: () => work("text", { key: i.key, value: i.text ? "" : i.key }) }, icon(i.text ? "close" : "plus"))))));
    if (q.kind === "north") c.push(picks(t("model"), CHOICES.north.map(([v]) => [v, t(v), el("img", { src: `north/${v}.png`, alt: "" })]), o.north, v => work("option", { name: "north", value: v })));
    if (["north", "scale", "legend"].includes(q.kind)) c.push(picks(t("place"), ["tl", "tr", "bl", "br"].map(k => [k, t(k), icon(k)]), "", k => corner(q, k)));
    if (q.shape) {
      const same = map.pieces.filter(p => p.shape && ["photo", "window"].includes(p.kind));
      c.push(picks(t("shape"), ["square", "rounded", "round"].map(k => [k, t("f_" + k), icon(k)]), q.shape, v => work("shape", { id: q.id, value: v })));
      if (same.length > 1 && same.includes(q) && same.some(p => p.shape !== q.shape)) c.push(el("button", { type: "button", class: "link", onclick: () => work("shapeall", { value: q.shape }) }, icon("same"), t("shapeAll")));
    }
    if (q.id === "main") c.push(pick("background", o.background), range(t("zoom"), o.zoom, 0.5, 4, 0.1, v => work("view", { zoom: v })), pick("frame", o.frame));
    if (q.id === "country") c.push(pick("context", o.context));
    if (["photo", "window"].includes(q.kind)) c.push(el("button", { type: "button", class: "tool wide", onclick: () => ask("swap", { id: q.id }) }, icon("image"), t("replace")));
    if (q.link != null && map.sites.length) { const s = el("select", { "aria-label": t("link"), onchange: e => work("link", { id: q.id, value: e.target.value }) }, el("option", { value: 0 }, t("noLink")), ...map.sites.map((n, i) => el("option", { value: i + 1 }, n))); s.value = q.link; c.push(el("div", { class: "field" }, el("label", {}, t("link")), s)); }
    if (q.kind === "window") c.push(el("div", { class: "field" }, el("label", {}, t("radius")), el("input", { type: "number", min: 20, step: 50, value: o.radius, "aria-label": t("radius"), onchange: e => work("option", { name: "radius", value: +e.target.value }) })));
    const cs = el("div", { class: "colors" }); (q.colors || []).forEach(k => cs.append(color(k, q)));
    if (["text", "north", "scale"].includes(q.kind)) cs.append(colour(t("color"), q.color, v => work("color", { id: q.id, value: v })));
    if (q.kind === "legend") cs.append(colour(t("fill"), q.color || "#FFFFFF", v => work("color", { id: q.id, value: v })));
    if (cs.children.length) c.push(cs);
    if (["text", "legend", "north", "scale"].includes(q.kind)) c.push(range(t("size"), q.scale, 0.5, 3, 0.1, v => work("scale", { id: q.id, value: v })));
    if (q.edited) c.push(el("button", { type: "button", class: "link", onclick: () => work("restore", { id: q.id }) }, icon("back"), t("back")));
    r.replaceChildren(...c);
  }

  // Messages ----------------------------------------------------------------------
  function busy(on, text, soft) { const b = $(".busy"); b.classList.toggle("on", on); b.classList.toggle("soft", !!soft); if (text) b.textContent = text; $("#create").disabled = on && !soft; }
  let hide; function toast(text, ok, more) { const m = $(".toast-mp"); m.replaceChildren(text, ...(more ? [el("button", { type: "button", onclick: () => { m.classList.remove("on"); more[1](); } }, more[0])] : [])); m.classList.toggle("ok", !!ok); m.classList.add("on"); clearTimeout(hide); hide = setTimeout(() => m.classList.remove("on"), ok && !more ? 2200 : 7000); }
  const STEPS = [[/^Reading/, "s_site"], [/^Detailed/, "s_fine"], [/^Boundaries/, "s_bound"], [/^Background/, "s_bg"], [/^Ready/, "s_ready"]];
  const ERRORS = [[/in the sea/, "e_sea"], [/swapped/, "e_swap"], [/UTM/, "e_utm"], [/coordinates|decimal degrees|latitude/i, "e_coord"], [/too large/, "e_big"], [/photo/i, "e_photo"], [/file|layer/i, "e_file"], [/connection|server|answer/i, "e_net"]];
  const find = (list, s) => { const k = list.find(([r]) => r.test(s)); return k ? t(k[1]) : s; };

  function card(s) { style = s; $$(".styles button").forEach(x => { const on = x.value === s; x.classList.toggle("on", on); x.setAttribute("aria-pressed", on); }); }
  function create(stay) {
    rows.forEach(split); const some = rows.filter(r => r.coords.trim());
    if (!some.length && !file) { mode("world"); return toast(t("needSite")); }
    if (!stay) { sel = null; if (!map) fly(view(), 11); } busy(true, t("s_site"), !!map);
    act("create", { rows: file ? [] : some.map(r => ({ name: r.name, coords: r.coords, group: r.group || "", photos: r.photos.map(f => f.id) })), style, lang, options: options() });
  }

  document.addEventListener("DOMContentLoaded", () => {
    lang = (navigator.language || "en").slice(0, 2); if (!TEXT[lang]) lang = "en";
    $$("[data-i]").forEach(e => e.prepend(icon(e.dataset.i)));
    $(".langs").addEventListener("click", e => { if (e.target.value) { lang = e.target.value; translate(); } });
    $$("[data-link]").forEach(b => b.addEventListener("click", () => b.dataset.link ? window.open(b.dataset.link, "_blank", "noopener") : toast(t("soon"), true)));
    const choose = s => { chosen = true; card(s); $(".peek").hidden = true; if (map) { sel = null; mode("sheet"); work("style", { style }); } };
    $(".styles").addEventListener("click", e => { const b = e.target.closest("button"); if (b) choose(b.value); });
    $$("[data-use]").forEach(b => b.addEventListener("click", () => { location.hash = "map"; choose(b.dataset.use); }));
    addEventListener("hashchange", () => go(location.hash.slice(1)));
    // Large example while the pointer is over a style.
    const peek = $(".peek"); let wait;
    $$(".styles button").forEach(b => { b.addEventListener("pointerenter", e => { if (e.pointerType !== "mouse") return; clearTimeout(wait); wait = setTimeout(() => { const r = b.getBoundingClientRect(), d = $(".dock").getBoundingClientRect(); $("img", peek).src = `styles/${b.value}.jpg`; peek.style.left = d.right + 14 + "px"; peek.style.top = clamp(r.top - 90, 80, innerHeight - 380) + "px"; peek.hidden = false; }, 350); }); b.addEventListener("pointerleave", () => { clearTimeout(wait); peek.hidden = true; }); });
    $("#create").addEventListener("click", () => create());
    $("#planet").addEventListener("click", () => mode(isWorld() ? "sheet" : "world"));
    $$("[data-opt]").forEach(e => e.addEventListener("change", () => { if (map) work("option", { name: e.dataset.opt, value: e.type === "checkbox" ? e.checked : e.value }); }));
    $$("[data-act]").forEach(b => b.addEventListener("click", () => work(b.dataset.act)));
    $("#addtext").addEventListener("click", () => { mode("sheet"); fresh = "text"; work("addtext", { text: t("newText") }); });
    $$("[data-lens]").forEach(b => b.addEventListener("click", () => lens(b.dataset.lens)));
    $("#whole").addEventListener("click", () => { whole = !whole; mode("sheet"); select(null); });
    $("#addimage").addEventListener("click", () => { mode("sheet"); ask("extra", {}); });
    $("#extra").addEventListener("change", () => { fresh = "image"; });
    ["swap", "extra"].forEach(k => window.jQuery("#" + k).on("change", () => { if ($("#" + k).files.length) busy(true, t("working"), true); }));
    $$("[data-file]").forEach(b => { const f = $("#" + b.dataset.file); b.addEventListener("click", () => ask(b.dataset.file));
      ["dragover", "dragleave", "drop"].forEach(k => b.addEventListener(k, e => { e.preventDefault(); e.stopPropagation(); b.classList.toggle("over", k === "dragover"); if (k === "drop" && e.dataTransfer.files.length) ask(b.dataset.file, null, e.dataTransfer.files); })); });
    $("#another").addEventListener("click", () => { file = ""; const k = rows.findIndex(r => !r.coords.trim()); if (k >= 0) active = k; else { rows.push(blank()); active = rows.length - 1; } mode("world"); places(); $$(".place")[active]?.scrollIntoView({ block: "nearest" }); if (!phone()) $$(".place input")[active * 2]?.focus(); });

    // Zoom of the sheet with the wheel, the buttons or the keyboard.
    $(".stage").addEventListener("wheel", e => { if (isWorld()) return; e.preventDefault(); if (e.shiftKey) { $(".stage").scrollLeft += e.deltaY; return; } setZoom(zoom * Math.exp(-clamp(e.deltaY, -120, 120) * 0.0018), e); }, { passive: false });
    $("#zin").addEventListener("click", () => setZoom(zoom * 1.25)); $("#zout").addEventListener("click", () => setZoom(zoom / 1.25)); $("#zfit").addEventListener("click", () => setZoom(1));
    $(".stage").addEventListener("pointerdown", e => { if (e.target.closest(".piece, .mini")) return; if (zoom > 1.01 && e.pointerType !== "touch") scroll(e, () => select(null)); else select(null); });
    $(".stage").addEventListener("scroll", later(mini, 120), { passive: true });

    // Images dropped or pasted on the sheet.
    addEventListener("dragover", e => { e.preventDefault(); if (!here() || isWorld() || !map) return; const k = under(e); $$(".piece").forEach(d => d.classList.toggle("over", !!k.q && d.dataset.id === k.q.id)); paper().classList.toggle("over", !k.q); });
    addEventListener("dragleave", e => { if (!e.relatedTarget) { paper().classList.remove("over"); $$(".piece.over").forEach(d => d.classList.remove("over")); } });
    addEventListener("drop", e => {
      e.preventDefault(); paper().classList.remove("over"); $$(".piece.over").forEach(d => d.classList.remove("over")); const fs = [...e.dataTransfer.files]; if (!fs.length || !here()) return;
      const im = fs.filter(isImage); if (!im.length) return ask("sitefile", null, fs);
      if (isWorld() || !map) return ask("photos", { row: rows[active].k }, im);
      const k = under(e); if (k.q && im.length === 1) ask("swap", { id: k.q.id }, im); else ask("extra", { x: clamp(k.x, 0, 1), y: clamp(k.y, 0, 1) }, im);
    });
    addEventListener("paste", e => { if (e.target.matches("input, textarea") || !here() || !map || isWorld()) return; const im = [...e.clipboardData.files].filter(isImage); if (!im.length) return; const q = now(); if (q && ["photo", "window"].includes(q.kind)) ask("swap", { id: q.id }, im); else ask("extra", {}, im); });

    $("#down").addEventListener("click", e => { e.stopPropagation(); $(".pop").hidden = !$(".pop").hidden; });
    document.addEventListener("pointerdown", e => { if (!e.target.closest(".down")) $(".pop").hidden = true; });
    $("#save").addEventListener("click", () => { Shiny.setInputValue("save", { which: $("#which").value, format: $("#fmt").value, width: $("#wide").value, dpi: $("#dpi").value }, { priority: "event" }); $(".pop").hidden = true; setTimeout(() => $("#get").click(), 350); });
    $("#copycode").addEventListener("click", () => navigator.clipboard.writeText($("#code").textContent).then(() => { $("dialog").close(); toast(t("copied"), true); }));
    document.addEventListener("keyup", e => { if (e.key === " ") { space = false; $(".stage").classList.remove("hand"); } });
    document.addEventListener("keydown", e => {
      if (e.target.matches("input, textarea, select") || $("dialog").open || !here() || !map || isWorld()) return;
      const q = now(), k = { ArrowLeft: [-1, 0], ArrowRight: [1, 0], ArrowUp: [0, 1], ArrowDown: [0, -1] }[e.key], ctrl = e.ctrlKey || e.metaKey, low = e.key.toLowerCase();
      if (ctrl && low === "z") { e.preventDefault(); work(e.shiftKey ? "redo" : "undo"); } else if (ctrl && low === "y") { e.preventDefault(); work("redo"); }
      else if (e.key === "+" || e.key === "=") { e.preventDefault(); setZoom(zoom * 1.25); } else if (e.key === "-") { e.preventDefault(); setZoom(zoom / 1.25); } else if (e.key === "0") { e.preventDefault(); setZoom(1); }
      else if (e.key === "PageDown" || e.key === "PageUp") { e.preventDefault(); open(pages.at + (e.key === "PageDown" ? 1 : -1)); }
      else if (e.key === " " && !e.target.closest("button")) { e.preventDefault(); space = true; $(".stage").classList.add("hand"); }
      else if (q && k) { e.preventDefault(); const s = e.shiftKey ? 5 : 1; work("move", { id: q.id, dx: k[0] * s, dy: k[1] * s }); }
      else if (q && q.id !== "main" && (e.key === "Delete" || e.key === "Backspace")) { e.preventDefault(); work("remove", { id: q.id }); }
      else if (e.key === "Escape") select(null);
    });
    rows = [blank()]; translate(); go(location.hash.slice(1)); ready();
  });

  window.jQuery(document).on("shiny:connected", () => {
    const on = (k, f) => Shiny.addCustomMessageHandler(k, f), many = x => [].concat(x || []);
    on("map", draw);
    on("pages", m => { pages = { at: m.at, items: many(m.items) }; strip(); });
    on("rows", m => { file = m.file || ""; rows = many(m.rows).map(r => ({ ...blank(), name: r.name || "", coords: r.coords, group: r.group || "", photos: many(r.photos) })); active = 0; places(); if (!map) { fly(m.box ? L.latLngBounds([m.box[0], m.box[2]], [m.box[1], m.box[3]]) : view()); } else changed(); if (map && m.rows && pages.items.length && !m.box) $("#create").classList.toggle("hot", !m.file && isWorld()); });
    on("photo", m => { const r = rows.find(r => r.k === m.row) || rows[active]; r.photos.push(...many(m.photos)); changed(); places(); if (map && at(r)) create(true); });
    on("parsed", m => { const r = rows.find(r => r.k === m.row); if (!r) return; if (m.error) return toast(find(ERRORS, m.error)); r.coords = m.coords; if (m.name && !r.name) r.name = m.name; places(); fly(view()); });
    on("sharp", m => { if (!map || map.page !== m.page || map.src !== m.was) return; const i = new Image(); i.onload = () => { if (map.src === m.was) $("img", paper()).src = m.src; }; i.src = m.src; });
    on("step", m => busy(true, find(STEPS, m.text), !!map));
    on("history", m => { $("[data-act=undo]").disabled = !m.undo; $("[data-act=redo]").disabled = !m.redo; if (map) { map.undo = m.undo; map.redo = m.redo; } });
    on("alert", m => toast(t("e_part") + ". " + find(ERRORS, m.text)));
    on("idle", _ => busy(false)); on("gone", _ => { busy(false); toast(t("pageGone"), true, [t("undo"), () => work("backpage")]); });
    on("fail", m => { busy(false); if (map) draw(map); toast(find(ERRORS, m.text)); });
    on("files", m => $("#" + m.id).replaceChildren(...many(m.names).map(n => el("span", {}, n))));
  });
  window.jQuery(document).on("shiny:disconnected", () => busy(false));
})();
