/* figkit canvas app.
 *
 * The server (R/app.R) sends the whole figure state after every change:
 * one transparent PNG layer per element and per tag (named by a hash of its
 * pixels, so a moved element keeps its file), plus, for every element, its
 * script geometry (mm, top-left origin), drawn box and which arguments are
 * editable. This file stacks the layers, draws transparent overlays on top,
 * lets the user select / move / resize / nudge / align / add / delete, and
 * sends each finished edit back with Shiny.setInputValue(). Edits are shown
 * at once (layers are just moved); the server patches the script and
 * replies with a fresh state, so nothing here is the source of truth.
 */
(function () {
  "use strict";

  var GRID = 1;          // grid step (mm)
  var NUDGE = 0.5;       // arrow-key step (mm); Shift: x10
  var SNAP_PX = 7;       // edge-snapping distance (screen px)
  var MIN_SIZE = 2;      // smallest box when resizing (mm)
  var MIN_PAGE = 10;     // smallest page side (mm)
  var PALETTE = ["#1e78dc", "#d6336c", "#2b8a3e", "#e8590c", "#7048e8", "#0c8599", "#a61e4d", "#5c940d"];

  var S = {
    st: null, pending: null, scale: 4, fit: true, sel: [],
    snap: true, grid: false, guides: false, areas: false, margin: 2,
    op: null, nudge: null, viewTimer: null, lastPpm: null,
    layerEls: {}, files: {}, modal: null, onFiles: null, toastTimer: null,
    clipboard: [], pasteCount: 0
  };
  var D = {};

  // ---- small helpers ------------------------------------------------------
  function h(tag, attrs, kids) {
    var e = document.createElement(tag);
    attrs = attrs || {};
    Object.keys(attrs).forEach(function (k) {
      if (k === "class") e.className = attrs[k];
      else if (k === "text") e.textContent = attrs[k];
      else if (k.slice(0, 2) === "on") e.addEventListener(k.slice(2), attrs[k]);
      else e.setAttribute(k, attrs[k]);
    });
    (kids || []).forEach(function (k) { if (k) e.appendChild(typeof k === "string" ? document.createTextNode(k) : k); });
    return e;
  }
  function r1(v) { return Math.round(v * 10) / 10; }
  function px(mm) { return mm * S.scale + "px"; }
  function copy(o) { return JSON.parse(JSON.stringify(o)); }
  function byId(id) {
    if (!S.st) return null;
    for (var i = 0; i < S.st.elements.length; i++) {
      if (S.st.elements[i].id === id) return S.st.elements[i];
    }
    return null;
  }
  function layerById(id) {
    if (!S.st || !S.st.layers) return null;
    for (var i = 0; i < S.st.layers.length; i++) if (S.st.layers[i].id === id) return S.st.layers[i];
    return null;
  }
  function isSel(id) { return S.sel.indexOf(id) >= 0; }
  function selected() { return S.sel.map(byId).filter(Boolean); }
  function typing() {
    var a = document.activeElement;
    return a && (a.tagName === "INPUT" || a.tagName === "TEXTAREA" || a.tagName === "SELECT");
  }
  function send(name, value) {
    value = value || {};
    value.nonce = Math.random();
    if (window.Shiny && Shiny.setInputValue) {
      Shiny.setInputValue(name, value, { priority: "event" });
    }
  }
  function busy(on) {
    D.status.classList.toggle("busy", !!on);
    D.status.textContent = on ? "Rendering…" : (S.st ? "Saved to " + S.st.file : "");
  }
  function quoteList(ids) { return ids.map(function (i) { return "'" + i + "'"; }).join(", "); }
  function hashStr(s) { var x = 0; for (var i = 0; i < s.length; i++) x = (x * 31 + s.charCodeAt(i)) | 0; return Math.abs(x); }
  function groupColour(name) { return PALETTE[hashStr(name) % PALETTE.length]; }

  // Overlay box of an element (mm).
  function overlayBox(e) {
    var g = e.geom;
    if (e.type === "line") {
      var x0 = Math.min(g.x, g.xend), y0 = Math.min(g.y, g.yend);
      return { x: x0, y: y0, w: Math.abs(g.xend - g.x), h: Math.abs(g.yend - g.y) };
    }
    if (e.type === "text" || e.type === "scalebar") return e.drawn;
    return { x: g.x, y: g.y, w: g.w, h: g.h };
  }

  // Overlay box after changing an element's geometry from g0 to ng.
  function boxFor(e, g0, ng) {
    if (e.type === "text" || e.type === "scalebar") {
      return { x: e.drawn.x + ng.x - g0.x, y: e.drawn.y + ng.y - g0.y, w: e.drawn.w, h: e.drawn.h };
    }
    return overlayBox({ type: e.type, geom: ng });
  }

  // Map a box through the change of an element's frame from b0 to b.
  function mapBox(L, mode, b0, b) {
    var sx = b0.w > 1e-6 ? b.w / b0.w : 1, sy = b0.h > 1e-6 ? b.h / b0.h : 1;
    if (mode === "translate") return { x: L.x + b.x - b0.x, y: L.y + b.y - b0.y, w: L.w, h: L.h };
    var x = b.x + (L.x - b0.x) * sx, y = b.y + (L.y - b0.y) * sy;
    if (mode === "anchor") return { x: x, y: y, w: L.w, h: L.h };
    return { x: x, y: y, w: L.w * sx, h: L.h * sy };
  }

  // ---- layout ---------------------------------------------------------------
  function build() {
    var root = document.getElementById("fk-root");
    if (!root || D.root) return;
    D.root = root;

    D.file = h("span", { id: "fk-file" });
    D.zoom = h("span", { id: "fk-zoom" });
    D.undo = h("button", { title: "Undo (Ctrl+Z)", text: "↶ Undo", onclick: function () { send("fk_undo"); } });
    D.redo = h("button", { title: "Redo (Ctrl+Y)", text: "↷ Redo", onclick: function () { send("fk_redo"); } });
    D.status = h("span", { id: "fk-status" });
    function toggle(label, key, title, after) {
      var cb = h("input", { type: "checkbox", onchange: function (ev) { S[key] = ev.target.checked; if (after) after(); } });
      if (S[key]) cb.checked = true;
      return h("label", { title: title }, [cb, label]);
    }
    root.appendChild(h("div", { id: "fk-toolbar" }, [
      D.file,
      h("span", { class: "fk-sep" }),
      h("button", { title: "Zoom out", text: "−", onclick: function () { zoom(1 / 1.25); } }),
      D.zoom,
      h("button", { title: "Zoom in", text: "+", onclick: function () { zoom(1.25); } }),
      h("button", { title: "Fit to window", text: "Fit", onclick: function () { S.fit = true; render(); } }),
      h("span", { class: "fk-sep" }),
      toggle("Snap", "snap", "Snap to the grid, guides and other elements (hold Alt to switch off while dragging)"),
      toggle("Grid", "grid", "Show a 5 mm grid", function () { D.page.classList.toggle("show-grid", S.grid); }),
      toggle("Guides", "guides", "Show the journal's column widths and a margin (set in the Page panel)", function () { drawGuides(); }),
      toggle("Plot areas", "areas", "Outline each panel's plot area, coloured by alignment group", function () { drawAreas(); }),
      h("span", { class: "fk-sep" }),
      menu("Add", [
        { label: "Panel (.rds)…", run: function () { pickFile("panel"); } },
        { label: "Image…", run: function () { pickFile("image"); } },
        { label: "Text", run: function () { addElement("text"); } },
        { label: "Arrow", run: function () { addElement("arrow"); } },
        { label: "Line", run: function () { addElement("line"); } },
        { label: "Box", run: function () { addElement("rect"); } },
        { label: "Placeholder", run: function () { addElement("placeholder"); } },
        { label: "Scale bar…", run: function () { pickScalebar(); },
          enabled: function () { return !!(S.st && S.st.elements.some(function (e) { return e.type === "image"; })); } },
        { label: "Legend of selected panel", run: function () { addElement("legend"); },
          enabled: function () { var s = selected(); return s.length === 1 && s[0].type === "panel"; } }
      ]),
      D.undo, D.redo,
      h("button", { title: "Re-run the script", text: "⟳ Reload", onclick: function () { send("fk_reload"); } }),
      menu("Export", [
        { label: "Run the script's exports", title: "Run the script for real, so its fig_export() calls write their files", run: function () { busy(true); send("fk_export", { mode: "script" }); } },
        { label: "Export as…", run: exportAs }
      ]),
      D.status
    ]));

    D.layers = h("div", { id: "fk-layers" });
    D.gridEl = h("div", { id: "fk-grid" });
    D.colguides = h("div", { id: "fk-colguides" });
    D.areasEl = h("div", { id: "fk-areas" });
    D.layer = h("div", { id: "fk-layer" });
    D.guides = h("div", { id: "fk-guides" });
    D.marquee = h("div", { id: "fk-marquee" });
    D.pageHandles = h("div", { id: "fk-pagehandles" });
    D.page = h("div", { id: "fk-page" }, [D.layers, D.gridEl, D.colguides, D.areasEl, D.layer, D.guides, D.marquee, D.pageHandles]);
    D.viewport = h("div", { id: "fk-viewport", tabindex: "0" }, [D.page]);
    root.appendChild(D.viewport);

    D.error = h("div", { id: "fk-error" });
    D.toast = h("div", { id: "fk-toast" });
    D.props = h("div");
    D.propsTitle = h("h3", { text: "Page" });
    D.checks = h("div");
    root.appendChild(h("div", { id: "fk-side" }, [
      D.error, D.toast,
      h("section", {}, [D.propsTitle, D.props]),
      h("section", {}, [h("h3", { text: "Checks" }), D.checks]),
      h("section", {}, [h("h3", { text: "Keys" }), helpText()])
    ]));

    D.viewport.addEventListener("pointerdown", onPointerDown);
    window.addEventListener("pointermove", onPointerMove);
    window.addEventListener("pointerup", onPointerUp);
    window.addEventListener("keydown", onKey);
    window.addEventListener("resize", function () { if (S.fit) render(); });
    document.addEventListener("click", function () { closeMenus(); });
    busy(true);
  }

  function helpText() {
    var d = h("div", { class: "fk-help" });
    d.innerHTML =
      "Drag to move, handles to resize. <kbd>Shift</kbd>-click or drag a box on the page to select several.<br>" +
      "<kbd>←</kbd><kbd>↑</kbd><kbd>→</kbd><kbd>↓</kbd> nudge 0.5 mm, with <kbd>Shift</kbd> 5 mm.<br>" +
      "<kbd>Alt</kbd> while dragging: no snapping.<br>" +
      "<kbd>Del</kbd> delete, <kbd>Ctrl</kbd>+<kbd>A</kbd> select all, <kbd>Esc</kbd> deselect.<br>" +
      "<kbd>Ctrl</kbd>+<kbd>C</kbd> copy, <kbd>Ctrl</kbd>+<kbd>V</kbd> paste.<br>" +
      "<kbd>Ctrl</kbd>+<kbd>Z</kbd> undo, <kbd>Ctrl</kbd>+<kbd>Y</kbd> redo.<br>" +
      "▲ Forward / ▼ Back: change z-order (which element is on top).<br>" +
      "Drag the page's corner to resize it. Every change is written to the script; exported files update when you press Export.";
    return d;
  }

  // ---- menus, dialogs, notices ------------------------------------------------
  function menu(label, items) {
    var list = h("div", { class: "fk-menu-list" });
    var wrap = h("div", { class: "fk-menu" });
    items.forEach(function (it) {
      var b = h("button", { class: "fk-menu-item", text: it.label, onclick: function (ev) {
        ev.stopPropagation();
        if (b.disabled) return;
        closeMenus();
        it.run();
      } });
      if (it.title) b.title = it.title;
      it.btn = b;
      list.appendChild(b);
    });
    var top = h("button", { text: label + " ▾", onclick: function (ev) {
      ev.stopPropagation();
      var open = wrap.classList.contains("open");
      closeMenus();
      if (open) return;
      items.forEach(function (it) { it.btn.disabled = it.enabled ? !it.enabled() : false; });
      wrap.classList.add("open");
    } });
    wrap.appendChild(top);
    wrap.appendChild(list);
    return wrap;
  }
  function closeMenus() {
    document.querySelectorAll(".fk-menu.open").forEach(function (m) { m.classList.remove("open"); });
  }

  function modal(title, body, actions) {
    closeModal();
    var box = h("div", { class: "fk-modal" }, [h("h3", { text: title }), body, h("div", { class: "fk-modal-actions" }, actions)]);
    var bg = h("div", { class: "fk-modal-bg" }, [box]);
    bg.addEventListener("pointerdown", function (ev) { if (ev.target === bg) closeModal(); });
    document.body.appendChild(bg);
    S.modal = bg;
    return box;
  }
  function closeModal() {
    if (S.modal) { S.modal.remove(); S.modal = null; S.onFiles = null; }
    if (D.viewport) D.viewport.focus({ preventScroll: true });
  }
  function button(text, fn, cls) { return h("button", { class: cls || "", text: text, onclick: fn }); }

  function toast(msg, type) {
    D.toast.textContent = msg;
    D.toast.className = "show " + (type || "info");
    clearTimeout(S.toastTimer);
    S.toastTimer = setTimeout(function () { D.toast.className = ""; }, 8000);
  }
  function showError(msg) {
    D.error.textContent = msg || "";
    D.error.classList.toggle("show", !!msg);
  }

  function pickFile(kind) {
    var chosen = null;
    var list = h("div", { class: "fk-filelist" }, [h("div", { class: "fk-empty", text: "Looking for files…" })]);
    var filter = h("input", { type: "text", class: "fk-input", placeholder: "Filter, or type a path relative to the working directory" });
    function add() {
      var p = chosen || filter.value.trim();
      if (!p) return;
      closeModal();
      addElement(kind, { path: p });
    }
    function draw() {
      var files = S.files[kind];
      if (!files) return;
      list.innerHTML = "";
      var q = filter.value.toLowerCase();
      var shown = files.filter(function (f) { return f.toLowerCase().indexOf(q) >= 0; }).slice(0, 400);
      if (!shown.length) list.appendChild(h("div", { class: "fk-empty", text: files.length ? "No matching files; Add uses the path as typed." : "No files found under the working directory." }));
      shown.forEach(function (f) {
        list.appendChild(h("div", {
          class: "fk-file" + (f === chosen ? " chosen" : ""), text: f,
          onclick: function () { chosen = f; filter.value = f; draw(); },
          ondblclick: function () { chosen = f; add(); }
        }));
      });
    }
    filter.addEventListener("input", function () { chosen = null; draw(); });
    filter.addEventListener("keydown", function (ev) { if (ev.key === "Enter") add(); });
    var note = h("div", { class: "fk-note", text: kind === "panel" ?
      "An .rds file holding a ggplot (save one with fig_save_panel() or saveRDS())." :
      "PNG, JPEG, TIFF or PDF. It is placed by width and keeps its aspect ratio." });
    modal(kind === "panel" ? "Add a panel" : "Add an image", h("div", {}, [filter, list, note]),
          [button("Cancel", closeModal), button("Add", add, "primary")]);
    S.onFiles = function (k) { if (k === kind) draw(); };
    if (S.files[kind]) draw();
    send("fk_files", { kind: kind });
    filter.focus();
  }

  function exportAs() {
    var path = h("input", { type: "text", class: "fk-input", value: (S.st && S.st.export_default) || "figure.pdf" });
    var dpi = h("input", { type: "number", class: "fk-input fk-short", value: "300", min: "72", step: "50" });
    function go() {
      closeModal();
      busy(true);
      send("fk_export", { mode: "file", path: path.value, dpi: parseFloat(dpi.value) || 300 });
    }
    path.addEventListener("keydown", function (ev) { if (ev.key === "Enter") go(); });
    modal("Export as", h("div", {}, [
      h("label", { class: "fk-field" }, ["File (relative to the working directory)", path]),
      h("label", { class: "fk-field" }, ["Resolution for PNG / TIFF / JPEG (dpi)", dpi]),
      h("div", { class: "fk-note", text: "The format follows the extension: .pdf, .svg, .png, .tif or .jpg. This does not change the script; add fig_export() to it to make the export part of the figure." })
    ]), [button("Cancel", closeModal), button("Export", go, "primary")]);
    path.focus();
    path.select();
  }

  function confirmBox(title, text, okText, fn) {
    modal(title, h("p", { text: text }), [button("Cancel", closeModal), button(okText, function () { closeModal(); fn(); }, "danger")]);
  }

  function pickScalebar() {
    if (!S.st) return;
    var images = S.st.elements.filter(function (e) { return e.type === "image"; });
    if (!images.length) { toast("Add an image first.", "info"); return; }
    var imgSel = h("select", { class: "fk-input" });
    images.forEach(function (e) {
      var o = h("option", { value: e.id, text: e.id });
      if (S.sel.indexOf(e.id) >= 0) o.selected = true;
      imgSel.appendChild(o);
    });
    var lengthInput = h("input", { type: "number", class: "fk-input", value: "10", min: "0.1", step: "1" });
    var psInput = h("input", { type: "number", class: "fk-input", placeholder: "e.g. 0.325", min: "0.0001", step: "any" });
    var unitInput = h("input", { type: "text", class: "fk-input", value: "µm" });
    var cornerSel = h("select", { class: "fk-input" });
    ["bottomright", "bottomleft", "topright", "topleft"].forEach(function (c) {
      cornerSel.appendChild(h("option", { value: c, text: c }));
    });
    function add() {
      var ps = parseFloat(psInput.value);
      if (!isFinite(ps) || ps <= 0) { psInput.focus(); return; }
      var len = parseFloat(lengthInput.value);
      if (!isFinite(len) || len <= 0) { lengthInput.focus(); return; }
      closeModal();
      busy(true);
      send("fk_add", {
        type: "scalebar", on: imgSel.value,
        length: len, pixel_size: ps,
        unit: unitInput.value.trim() || "µm",
        corner: cornerSel.value
      });
    }
    psInput.addEventListener("keydown", function (ev) { if (ev.key === "Enter") add(); });
    modal("Add a scale bar", h("div", {}, [
      h("label", { class: "fk-field" }, ["Image", imgSel]),
      h("label", { class: "fk-field" }, ["Bar length (physical units, e.g. µm)", lengthInput]),
      h("label", { class: "fk-field" }, ["Pixel size (units per pixel, e.g. 0.325)", psInput]),
      h("label", { class: "fk-field" }, ["Unit label", unitInput]),
      h("label", { class: "fk-field" }, ["Corner", cornerSel]),
      h("div", { class: "fk-note", text: "The bar length in mm is computed from the pixel size, so it stays correct when the image is resized." })
    ]), [button("Cancel", closeModal), button("Add", add, "primary")]);
    psInput.focus();
  }

  // ---- adding and deleting -------------------------------------------------------
  function snapHalf(v) { return Math.max(0, Math.round(v * 2) / 2); }

  function addElement(type, extra) {
    var st = S.st;
    if (!st) return;
    var W = st.width, H = st.height, cx = W / 2, cy = H / 2, spec = { type: type };
    if (type === "panel") {
      var pw = Math.min(60, W * 0.45), ph = Math.min(45, H * 0.45);
      spec.x = cx - pw / 2; spec.y = cy - ph / 2; spec.w = pw; spec.h = ph;
    } else if (type === "image") {
      var iw = Math.min(40, W * 0.4);
      spec.x = cx - iw / 2; spec.y = cy - iw / 3; spec.w = iw;
    } else if (type === "text") {
      spec.x = cx; spec.y = cy; spec.label = "Text";
    } else if (type === "line" || type === "arrow") {
      spec.x = cx - 10; spec.y = cy; spec.xend = cx + 10; spec.yend = cy;
    } else if (type === "rect" || type === "placeholder") {
      spec.x = cx - 15; spec.y = cy - 10; spec.w = 30; spec.h = 20;
      if (type === "placeholder") spec.label = "placeholder";
    } else if (type === "legend") {
      var p = selected()[0];
      if (!p || p.type !== "panel") { toast("Select a panel first.", "info"); return; }
      spec.from = p.id;
      spec.x = Math.min(p.geom.x + p.geom.w + 2, W - 15);
      spec.y = p.geom.y;
    }
    ["x", "y", "w", "h", "xend", "yend"].forEach(function (k) { if (spec[k] != null) spec[k] = snapHalf(spec[k]); });
    Object.keys(extra || {}).forEach(function (k) { spec[k] = extra[k]; });
    busy(true);
    send("fk_add", spec);
  }

  function copySelection() {
    var els = selected().filter(function (e) {
      if (e.type === "scalebar" || e.type === "legend") return false;
      if ((e.type === "panel" || e.type === "image") && !e.source) return false;
      return true;
    });
    if (!els.length) return;
    S.clipboard = els.map(copy);
    S.pasteCount = 0;
    toast("Copied " + els.length + " element" + (els.length !== 1 ? "s" : "") + ".", "info");
  }

  function pasteSelection() {
    if (!S.clipboard.length || !S.st) return;
    S.pasteCount++;
    var off = S.pasteCount * 2;
    var specs = S.clipboard.map(function (e) {
      var spec = { type: e.type }, g = e.geom;
      spec.x = r1(g.x + off); spec.y = r1(g.y + off);
      if (e.type === "panel") { spec.w = g.w; spec.h = g.h; }
      else if (e.type === "image") { spec.w = g.w; }
      else if (e.type === "line" || e.type === "arrow") {
        spec.xend = r1(g.xend + off); spec.yend = r1(g.yend + off);
      } else if (e.type === "rect" || e.type === "legend") { spec.w = g.w; spec.h = g.h; }
      if (e.type === "panel" || e.type === "image") spec.path = e.source;
      if (e.type === "text") spec.label = e.label || "Text";
      if (e.type === "legend") spec.from = e.from;
      if (e.type === "placeholder") spec.label = e.label || "placeholder";
      return spec;
    });
    busy(true);
    send("fk_paste", { specs: specs });
  }

  function deleteSelection() {
    var els = selected().filter(function (e) { return e.deletable; });
    if (!els.length) {
      if (S.sel.length) toast("This element cannot be deleted from the canvas (it is not in a pipe chain with a literal id).", "info");
      return;
    }
    var ids = els.map(function (e) { return e.id; });
    var deps = [];
    S.st.elements.forEach(function (e) {
      var dep = (e.type === "scalebar" && ids.indexOf(e.on) >= 0) || (e.type === "legend" && ids.indexOf(e.from) >= 0);
      if (dep && ids.indexOf(e.id) < 0) deps.push(e.id);
    });
    var text = "Remove " + quoteList(ids) + (deps.length ? " and " + quoteList(deps) + " (which depend" + (deps.length === 1 ? "s" : "") + " on " + (ids.length === 1 ? "it" : "them") + ")" : "") +
      " from the script? Undo brings " + (ids.length + deps.length === 1 ? "it" : "them") + " back.";
    confirmBox("Delete", text, "Delete", function () {
      S.sel = [];
      busy(true);
      send("fk_delete", { ids: ids.concat(deps) });
    });
  }

  // ---- view -----------------------------------------------------------------------
  function zoom(f) {
    S.fit = false;
    S.scale = Math.max(0.5, Math.min(40, S.scale * f));
    render();
  }

  function sendView() {
    clearTimeout(S.viewTimer);
    S.viewTimer = setTimeout(function () {
      var ppm = S.scale * (window.devicePixelRatio || 1);
      if (S.lastPpm && Math.abs(ppm - S.lastPpm) / S.lastPpm < 0.15) return;
      S.lastPpm = ppm;
      send("fk_view", { ppm: ppm });
    }, 300);
  }

  function render() {
    var st = S.st;
    if (!st || !D.root) return;
    if (S.fit) {
      var vw = D.viewport.clientWidth - 56, vh = D.viewport.clientHeight - 56;
      S.scale = Math.max(0.5, Math.min(vw / st.width, vh / st.height));
    }
    D.zoom.textContent = Math.round(S.scale / (96 / 25.4) * 100) + "%";
    D.file.textContent = st.file + (st.object ? "  ›  " + st.object : "");
    D.undo.disabled = !st.can_undo;
    D.redo.disabled = !st.can_redo;
    D.page.style.width = px(st.width);
    D.page.style.height = px(st.height);
    D.page.style.background = st.background && st.background !== "NA" ? st.background : "#fff";
    var g = 5 * S.scale;
    D.gridEl.style.backgroundImage =
      "linear-gradient(to right, rgba(0,120,220,.15) 1px, transparent 1px)," +
      "linear-gradient(to bottom, rgba(0,120,220,.15) 1px, transparent 1px)";
    D.gridEl.style.backgroundSize = g + "px " + g + "px";
    drawLayers();
    drawOverlays();
    drawAreas();
    drawGuides();
    drawPageHandles();
    drawSide();
    drawChecks();
    sendView();
  }

  // One <img> per layer. A layer whose file is unchanged is only moved; a
  // new file is loaded first and then swapped in (no flicker).
  function placeLayer(img, L) {
    img.style.left = px(L.x); img.style.top = px(L.y);
    img.style.width = px(L.w); img.style.height = px(L.h);
  }
  function drawLayers() {
    var seen = {};
    (S.st.layers || []).forEach(function (L, i) {
      seen[L.id] = true;
      var img = S.layerEls[L.id];
      if (!img) {
        img = h("img", { class: "fk-layerimg", alt: "", draggable: "false" });
        D.layers.appendChild(img);
        S.layerEls[L.id] = img;
      }
      img.style.zIndex = i + 1;
      img._L = L;
      if (img._src === L.src) {
        placeLayer(img, L);
      } else if (img._want !== L.src) {
        img._want = L.src;
        var pre = new Image();
        pre.onload = function () {
          if (img._want !== L.src) return;
          img.src = L.src;
          img._src = L.src;
          placeLayer(img, img._L);
        };
        pre.src = L.src;
      }
    });
    Object.keys(S.layerEls).forEach(function (id) {
      if (!seen[id]) { S.layerEls[id].remove(); delete S.layerEls[id]; }
    });
  }

  function drawOverlays() {
    D.layer.innerHTML = "";
    D.guides.innerHTML = "";
    var single = S.sel.length === 1;
    S.st.elements.forEach(function (e) {
      var b = overlayBox(e);
      var pad = e.type === "line" ? 1.5 : 0;
      var div = h("div", {
        class: "fk-el" + (e.movable ? "" : " locked") + (isSel(e.id) ? " selected" : "") +
          (e.type === "text" ? " text-el" : "") + (e.type === "scalebar" ? " scalebar-el" : ""),
        "data-id": e.id
      });
      div.style.left = px(b.x - pad);
      div.style.top = px(b.y - pad);
      div.style.width = px(Math.max(b.w + 2 * pad, 0.8));
      div.style.height = px(Math.max(b.h + 2 * pad, 0.8));
      div.appendChild(h("span", { class: "fk-label", text: e.id + (e.movable ? "" : " (locked)") }));
      if (e.type === "line") div.appendChild(lineSvg(e, b, pad));
      if (single && isSel(e.id)) addHandles(div, e, b, pad);
      D.layer.appendChild(div);
      e._div = div;
    });
  }

  function lineSvg(e, b, pad) {
    var ns = "http://www.w3.org/2000/svg";
    var svg = document.createElementNS(ns, "svg");
    svg.setAttribute("class", "fk-lineel");
    svg.setAttribute("width", "100%");
    svg.setAttribute("height", "100%");
    var l = document.createElementNS(ns, "line");
    var g = e.geom;
    l.setAttribute("x1", (g.x - b.x + pad) * S.scale);
    l.setAttribute("y1", (g.y - b.y + pad) * S.scale);
    l.setAttribute("x2", (g.xend - b.x + pad) * S.scale);
    l.setAttribute("y2", (g.yend - b.y + pad) * S.scale);
    l.setAttribute("stroke", isSel(e.id) ? "#1e78dc" : "transparent");
    l.setAttribute("stroke-dasharray", "4 3");
    svg.appendChild(l);
    return svg;
  }

  function addHandles(div, e, b, pad) {
    if (e.type === "line" && e.movable) {
      var g = e.geom;
      [["p1", g.x, g.y], ["p2", g.xend, g.yend]].forEach(function (p) {
        var hd = h("div", { class: "fk-handle " + p[0], "data-handle": p[0] });
        hd.style.left = px(p[1] - b.x + pad);
        hd.style.top = px(p[2] - b.y + pad);
        div.appendChild(hd);
      });
      return;
    }
    if (!e.resizable) return;
    var dirs = e.aspect ? ["nw", "ne", "se", "sw"] : ["nw", "n", "ne", "e", "se", "s", "sw", "w"];
    dirs.forEach(function (d) {
      var hd = h("div", { class: "fk-handle " + d, "data-handle": d });
      hd.style.left = (d.indexOf("w") >= 0 ? 0 : d.indexOf("e") >= 0 ? 100 : 50) + "%";
      hd.style.top = (d.indexOf("n") >= 0 ? 0 : d.indexOf("s") >= 0 ? 100 : 50) + "%";
      div.appendChild(hd);
    });
  }

  // Plot-area outlines, coloured by alignment group.
  function drawAreas() {
    D.areasEl.innerHTML = "";
    if (!S.areas || !S.st) return;
    S.st.elements.forEach(function (e) {
      if (!e.area) return;
      var a = e.area, groups = [];
      if (e.align_row) groups.push("row: " + e.align_row);
      if (e.align_col) groups.push("col: " + e.align_col);
      var col = e.align_row ? groupColour("r" + e.align_row) : e.align_col ? groupColour("c" + e.align_col) : "#888";
      var d = h("div", { class: "fk-area" + (groups.length ? "" : " ungrouped") });
      d.style.left = px(a.x); d.style.top = px(a.y); d.style.width = px(a.w); d.style.height = px(a.h);
      d.style.borderColor = col;
      if (e.align_col && e.align_row) d.style.borderLeftColor = d.style.borderRightColor = groupColour("c" + e.align_col);
      d.appendChild(h("span", { class: "fk-area-label", text: groups.length ? groups.join(" · ") : "not aligned" }));
      d.lastChild.style.background = col;
      D.areasEl.appendChild(d);
    });
  }

  // Journal column widths and a margin.
  function guideLines() {
    var st = S.st, xs = [], ys = [];
    if (!S.guides || !st) return { xs: xs, ys: ys, cols: [] };
    var m = S.margin, cols = [];
    if (m > 0) { xs.push(m, st.width - m); ys.push(m, st.height - m); }
    if (st.journal && st.journal.columns) {
      Object.keys(st.journal.columns).forEach(function (k) {
        var v = st.journal.columns[k];
        if (v <= st.width + 1e-6) { xs.push(v); cols.push({ name: k, x: v }); }
      });
    }
    return { xs: xs, ys: ys, cols: cols };
  }
  function drawGuides() {
    D.colguides.innerHTML = "";
    if (!S.guides || !S.st) return;
    var st = S.st, m = S.margin, gl = guideLines();
    if (m > 0) {
      var r = h("div", { class: "fk-margin" });
      r.style.left = px(m); r.style.top = px(m);
      r.style.width = px(Math.max(0, st.width - 2 * m)); r.style.height = px(Math.max(0, st.height - 2 * m));
      D.colguides.appendChild(r);
    }
    gl.cols.forEach(function (c) {
      var v = h("div", { class: "fk-colguide" }, [h("span", { text: c.name + " " + c.x + " mm" })]);
      v.style.left = px(c.x);
      D.colguides.appendChild(v);
    });
    if (st.journal && st.journal.max_height && st.journal.max_height <= st.height) {
      var hz = h("div", { class: "fk-colguide h" }, [h("span", { text: "max height " + st.journal.max_height + " mm" })]);
      hz.style.top = px(st.journal.max_height);
      D.colguides.appendChild(hz);
    }
  }

  function drawPageHandles() {
    D.pageHandles.innerHTML = "";
    if (!S.st || !S.st.page_editable) return;
    ["e", "s", "se"].forEach(function (d) {
      D.pageHandles.appendChild(h("div", { class: "fk-pagehandle " + d, "data-page-handle": d, title: "Drag to resize the page" }));
    });
  }

  // ---- side panel ---------------------------------------------------------------
  function numberInput(value, disabled, onchange) {
    var input = h("input", { type: "number", step: "0.5", value: value == null ? "" : r1(value) });
    if (disabled) input.disabled = true;
    input.addEventListener("change", function () {
      var nv = parseFloat(input.value);
      if (isFinite(nv)) onchange(nv);
    });
    input.addEventListener("keydown", function (ev) { if (ev.key === "Enter") input.blur(); });
    return input;
  }
  function textInput(value, disabled, placeholder, onchange) {
    var input = h("input", { type: "text", value: value == null ? "" : value, placeholder: placeholder || "" });
    if (disabled) input.disabled = true;
    input.addEventListener("change", function () { onchange(input.value); });
    input.addEventListener("keydown", function (ev) { if (ev.key === "Enter") input.blur(); });
    return input;
  }
  function row(grid, label, input) {
    grid.appendChild(h("span", { class: "k", text: label }));
    grid.appendChild(input);
  }
  function selectInput(options, current, disabled, onchange) {
    var sel = h("select", {});
    options.forEach(function (opt) {
      var o = h("option", { value: opt[0], text: opt[1] || opt[0] });
      if (opt[0] === current) o.selected = true;
      sel.appendChild(o);
    });
    if (disabled) sel.disabled = true;
    else sel.addEventListener("change", function () { onchange(sel.value); });
    return sel;
  }

  function fieldsFor(e) {
    if (e.type === "line") return ["x", "y", "xend", "yend"];
    if (e.type === "text") return ["x", "y"];
    if (e.type === "scalebar") return [];
    return ["x", "y", "w", "h"];  // panel, image, rect, legend, placeholder
  }

  function drawSide() {
    D.props.innerHTML = "";
    var els = selected();
    if (!els.length) { D.propsTitle.textContent = "Page"; drawPage(); return; }
    if (els.length === 1) { D.propsTitle.textContent = "Selected"; drawProps(els[0]); return; }
    D.propsTitle.textContent = els.length + " selected";
    drawMulti(els);
  }

  function drawPage() {
    var st = S.st, grid = h("div", { class: "fk-props" });
    row(grid, "width", numberInput(st.width, !st.page_editable, function (v) { setPage({ width: v }); }));
    row(grid, "height", numberInput(st.height, !st.page_editable, function (v) { setPage({ height: v }); }));
    row(grid, "margin", numberInput(S.margin, false, function (v) { S.margin = Math.max(0, v); drawGuides(); }));
    D.props.appendChild(grid);
    var notes = [];
    if (!st.page_editable) notes.push("The page size is not two literal numbers in figure(), so it is locked.");
    if (st.journal) {
      var cols = Object.keys(st.journal.columns || {}).map(function (k) { return k + " " + st.journal.columns[k]; });
      notes.push(st.journal.name + " columns (mm): " + (cols.length ? cols.join(", ") : "not stated") +
        (st.journal.max_height ? "; max height " + st.journal.max_height : "") + ". Turn on Guides to see them.");
    } else {
      notes.push("Set journal = in figure() (see fig_journals()) to show its column widths as guides.");
    }
    notes.push("The margin is a guide only (not written to the script). Click an element to edit it.");
    notes.forEach(function (n) { D.props.appendChild(h("div", { class: "fk-note", text: n })); });
  }

  function setPage(values) {
    var st = S.st;
    Object.keys(values).forEach(function (k) { values[k] = Math.max(MIN_PAGE, r1(values[k])); });
    if (values.width != null) st.width = values.width;
    if (values.height != null) st.height = values.height;
    busy(true);
    send("fk_set", { page: true, values: values });
    render();
  }

  function drawProps(e) {
    D.props.appendChild(h("div", { class: "fk-selname", text: e.id + "  ·  " + e.type }));
    var grid = h("div", { class: "fk-props" });
    fieldsFor(e).forEach(function (a) {
      var locked = e.args[a] === "locked" ||
        ((a === "x" || a === "y" || a === "xend" || a === "yend") && !e.movable) ||
        ((a === "w" || a === "h") && !e.resizable) ||
        (e.aspect && (a === "w" || a === "h") && a !== e.aspect);
      row(grid, a + " (mm)", numberInput(e.geom[a], locked, function (nv) {
        var values = {};
        values[a] = nv;
        sendEdits([{ id: e.id, values: values }]);
      }));
    });
    if (e.type === "text") {
      row(grid, "text", textInput(e.label, e.args.label === "locked", "", function (v) {
        if (!v.length) return;
        setArgs([e.id], { label: v });
      }));
      row(grid, "size (pt)", textInput(e.size == null ? "" : e.size, e.args.size === "locked", "style default", function (v) {
        var n = parseFloat(v);
        if (v.trim() === "") setArgs([e.id], {}, ["size"]);
        else if (isFinite(n) && n > 0) setArgs([e.id], { size: n });
      }));
      row(grid, "angle (°)", textInput(e.angle == null || e.angle === 0 ? "" : e.angle, e.args.angle === "locked", "0", function (v) {
        var n = parseFloat(v);
        if (v.trim() === "" || n === 0) setArgs([e.id], {}, ["angle"]);
        else if (isFinite(n)) setArgs([e.id], { angle: n });
      }));
      row(grid, "face", selectInput(
        [["plain"], ["bold"], ["italic"], ["bold.italic", "bold italic"]],
        e.face || "plain", e.args.face === "locked",
        function (v) { if (v === "plain") setArgs([e.id], {}, ["face"]); else setArgs([e.id], { face: v }); }
      ));
      row(grid, "colour", textInput(e.text_colour || "black", e.args.colour === "locked", "black", function (v) {
        v = v.trim();
        if (!v || v === "black") setArgs([e.id], {}, ["colour"]);
        else setArgs([e.id], { colour: v });
      }));
    }
    if (e.type === "line" || e.type === "arrow") {
      row(grid, "linewidth (mm)", textInput(e.linewidth == null ? "" : e.linewidth, e.args.linewidth === "locked", "style default", function (v) {
        var n = parseFloat(v);
        if (v.trim() === "") setArgs([e.id], {}, ["linewidth"]);
        else if (isFinite(n) && n > 0) setArgs([e.id], { linewidth: n });
      }));
      row(grid, "linetype", selectInput(
        [["solid"], ["dashed"], ["dotted"], ["dotdash", "dot-dash"]],
        e.linetype || "solid", e.args.linetype === "locked",
        function (v) { if (v === "solid") setArgs([e.id], {}, ["linetype"]); else setArgs([e.id], { linetype: v }); }
      ));
      row(grid, "colour", textInput(e.line_colour || "black", e.args.colour === "locked", "black", function (v) {
        v = v.trim();
        if (!v || v === "black") setArgs([e.id], {}, ["colour"]);
        else setArgs([e.id], { colour: v });
      }));
    }
    if (e.type === "panel") {
      var rowLocked = e.args.align_row === "locked" || e.args.align === "locked";
      row(grid, "align row", textInput(e.align_row, rowLocked, "none", function (v) {
        v = v.trim();
        if (v) setArgs([e.id], { align_row: v }, ["align"]); else setArgs([e.id], {}, ["align_row", "align"]);
      }));
      row(grid, "align col", textInput(e.align_col, e.args.align_col === "locked", "none", function (v) {
        v = v.trim();
        if (v) setArgs([e.id], { align_col: v }); else setArgs([e.id], {}, ["align_col"]);
      }));
      var colsLocked = e.args.colours === "locked";
      var colsSel = h("select", {});
      [["apply", "apply style"], ["keep", "keep own"]].forEach(function (opt) {
        var o = h("option", { value: opt[0], text: opt[1] });
        if (e.colours === opt[0]) o.selected = true;
        colsSel.appendChild(o);
      });
      if (!colsLocked) colsSel.addEventListener("change", function () {
        if (colsSel.value === "apply") setArgs([e.id], {}, ["colours"]);
        else setArgs([e.id], { colours: colsSel.value });
      });
      colsSel.disabled = colsLocked;
      row(grid, "colours", colsSel);
    }
    if (e.type === "image") {
      var fitLocked = e.args.fit === "locked";
      var fitSel = h("select", {});
      ["contain", "cover", "stretch"].forEach(function (v) {
        var o = h("option", { value: v, text: v });
        if (e.fit === v) o.selected = true;
        fitSel.appendChild(o);
      });
      if (!fitLocked) fitSel.addEventListener("change", function () { setArgs([e.id], { fit: fitSel.value }); });
      fitSel.disabled = fitLocked;
      row(grid, "fit", fitSel);
    }
    if (e.type === "panel" || e.type === "image") {
      var tagLocked = e.args.tag === "locked";
      var tagCur = e.tag_arg;
      row(grid, "tag", textInput(
        tagCur === "auto" || tagCur == null ? "" : tagCur,
        tagLocked, "auto",
        function (v) {
          v = v.trim().toLowerCase();
          if (!v || v === "auto") setArgs([e.id], {}, ["tag"]);
          else if (v === "none" || v === "false") setArgs([e.id], { tag: false });
          else setArgs([e.id], { tag: v });
        }
      ));
    }
    D.props.appendChild(grid);
    var notes = [];
    if (e.type === "scalebar") notes.push("Scale bars follow their image; edit length or corner in the script.");
    if (e.aspect) notes.push("Aspect ratio locked: only " + e.aspect + " is written; the other side follows the image.");
    if (!e.movable && e.type !== "scalebar") notes.push("Locked: its position is not a literal number in the script (or its id is not unique).");
    if (e.type === "legend" && e.args.w === "absent") notes.push("Natural size; resizing adds w and h to the script.");
    if (e.type === "panel") notes.push("Panels with the same align row get their plot areas' top and bottom edges lined up (columns: left and right). Turn on Plot areas to see them.");
    if (e.source) notes.push("Source: " + e.source);
    notes.forEach(function (n) { D.props.appendChild(h("div", { class: "fk-note", text: n })); });
    if (e.deletable && e.type !== "scalebar") {
      var canFwd = e.z_index != null && e.z_index < e.z_max;
      var canBack = e.z_index != null && e.z_index > 1;
      var zWrap = h("div", { class: "fk-actions" });
      var fwdBtn = button("▲ Forward", function () { busy(true); send("fk_move_z", { id: e.id, direction: "forward" }); });
      var backBtn = button("▼ Back", function () { busy(true); send("fk_move_z", { id: e.id, direction: "back" }); });
      fwdBtn.disabled = !canFwd;
      fwdBtn.title = "Bring one step forward (higher z-order, rendered on top)";
      backBtn.disabled = !canBack;
      backBtn.title = "Send one step back (lower z-order, rendered below)";
      zWrap.appendChild(backBtn);
      zWrap.appendChild(fwdBtn);
      D.props.appendChild(zWrap);
    }
    if (e.deletable) {
      D.props.appendChild(h("div", { class: "fk-actions" }, [button("Delete", deleteSelection, "danger")]));
    }
  }

  function drawMulti(els) {
    var movable = els.filter(function (e) { return e.movable; });
    var wrap = h("div", { class: "fk-actions" });
    function act(label, title, fn, enabled) {
      var b = button(label, fn);
      b.title = title;
      if (enabled === false) b.disabled = true;
      wrap.appendChild(b);
    }
    D.props.appendChild(h("div", { class: "fk-subhead", text: "Align" }));
    act("⇤ Left", "Align left edges", function () { alignSel("left"); }, movable.length > 1);
    act("↔ Centre", "Align horizontal centres", function () { alignSel("hcentre"); }, movable.length > 1);
    act("⇥ Right", "Align right edges", function () { alignSel("right"); }, movable.length > 1);
    act("⤒ Top", "Align top edges", function () { alignSel("top"); }, movable.length > 1);
    act("↕ Middle", "Align vertical centres", function () { alignSel("vcentre"); }, movable.length > 1);
    act("⤓ Bottom", "Align bottom edges", function () { alignSel("bottom"); }, movable.length > 1);
    D.props.appendChild(wrap);
    wrap = h("div", { class: "fk-actions" });
    D.props.appendChild(h("div", { class: "fk-subhead", text: "Distribute (equal gaps)" }));
    act("Horizontally", "Equal horizontal gaps between the selected elements", function () { distributeSel("x"); }, movable.length > 2);
    act("Vertically", "Equal vertical gaps between the selected elements", function () { distributeSel("y"); }, movable.length > 2);
    D.props.appendChild(wrap);
    var panels = els.filter(function (e) { return e.type === "panel"; });
    if (panels.length > 1) {
      wrap = h("div", { class: "fk-actions" });
      D.props.appendChild(h("div", { class: "fk-subhead", text: "Line up plot areas" }));
      act("As a row", "Same align_row group: plot areas' top and bottom edges line up", function () { linkPanels(panels, "row"); });
      act("As a column", "Same align_col group: plot areas' left and right edges line up", function () { linkPanels(panels, "col"); });
      act("Unlink", "Remove these panels' alignment groups", function () {
        setArgs(panels.map(function (p) { return p.id; }), {}, ["align_row", "align", "align_col"]);
      }, panels.some(function (p) { return p.align_row || p.align_col; }));
      D.props.appendChild(wrap);
    }
    if (movable.length < els.length) {
      D.props.appendChild(h("div", { class: "fk-note", text: (els.length - movable.length) + " locked element(s) are left where they are." }));
    }
    D.props.appendChild(h("div", { class: "fk-actions" }, [button("Delete " + els.length, deleteSelection, "danger")]));
  }

  function drawChecks() {
    D.checks.innerHTML = "";
    var c = S.st.checks || [];
    if (!c.length) {
      D.checks.appendChild(h("div", { class: "fk-ok", text: "✔ No problems found." }));
    }
    c.forEach(function (k) {
      var r = h("div", { class: "fk-check " + k.severity }, [
        h("span", { class: "sev" }),
        h("span", { text: (k.id ? "[" + k.id + "] " : "") + k.message })
      ]);
      if (k.id) {
        r.setAttribute("data-id", k.id);
        r.addEventListener("click", function () { setSel([k.id]); });
      }
      D.checks.appendChild(r);
    });
    (S.st.warnings || []).forEach(function (w) {
      D.checks.appendChild(h("div", { class: "fk-check warning" }, [h("span", { class: "sev" }), h("span", { text: w })]));
    });
  }

  function setSel(ids) {
    flushNudge();
    S.sel = ids.filter(function (id) { return byId(id); });
    if (S.st) { drawOverlays(); drawSide(); }
  }
  function toggleSel(id) {
    if (isSel(id)) setSel(S.sel.filter(function (s) { return s !== id; }));
    else setSel(S.sel.concat([id]));
  }

  // ---- editing ----------------------------------------------------------------
  function sendEdits(edits) {
    edits.forEach(function (ed) { Object.keys(ed.values).forEach(function (k) { ed.values[k] = r1(ed.values[k]); }); });
    edits = edits.filter(function (ed) { return Object.keys(ed.values).length; });
    if (!edits.length) return;
    busy(true);
    if (edits.length === 1) send("fk_edit", edits[0]);
    else send("fk_edits", { edits: edits });
  }
  function setArgs(ids, values, remove) {
    busy(true);
    send("fk_set", { ids: ids, values: values || {}, remove: remove || [] });
  }

  // What moves with element e: its layer, its tag, scale bars on it.
  function attached(e) {
    var out = [];
    (S.st.layers || []).forEach(function (L) {
      var mode = null;
      if (L.owner === e.id) mode = L.kind === "tag" ? "translate" : (e.type === "text" ? "translate" : "scale");
      else {
        var o = byId(L.owner);
        if (o && o.type === "scalebar" && o.on === e.id) mode = "anchor";
      }
      if (mode) out.push({ id: L.id, L0: copy(L), mode: mode });
    });
    S.st.elements.forEach(function (o) {
      if (o.type === "scalebar" && o.on === e.id) out.push({ el: o.id, drawn0: copy(o.drawn), mode: "anchor" });
    });
    return out;
  }

  function startItem(e) {
    return { e: e, id: e.id, g0: copy(e.geom), b0: overlayBox(e), drawn0: copy(e.drawn),
             area0: e.area ? copy(e.area) : null, att: attached(e) };
  }

  // Show item `it` with geometry ng (layers and overlay), without the server.
  function preview(it, ng) {
    var e = it.e, b = boxFor(e, it.g0, ng), div = e._div, pad = e.type === "line" ? 1.5 : 0;
    if (div) {
      div.style.left = px(b.x - pad); div.style.top = px(b.y - pad);
      div.style.width = px(Math.max(b.w + 2 * pad, 0.8)); div.style.height = px(Math.max(b.h + 2 * pad, 0.8));
      if (e.type === "line") {
        var old = div.querySelector("svg");
        if (old) div.replaceChild(lineSvg({ id: e.id, geom: ng }, b, pad), old);
        div.querySelectorAll(".fk-handle").forEach(function (hd) {
          var p = hd.getAttribute("data-handle") === "p1" ? [ng.x, ng.y] : [ng.xend, ng.yend];
          hd.style.left = px(p[0] - b.x + pad); hd.style.top = px(p[1] - b.y + pad);
        });
      }
    }
    it.att.forEach(function (a) {
      if (!a.L0) return;
      var img = S.layerEls[a.id];
      if (img) placeLayer(img, mapBox(a.L0, a.mode, it.b0, b));
    });
    return b;
  }

  // Keep the edit in the local state until the server's state arrives, so
  // further edits start from it and nothing jumps back.
  function applyLocal(it, ng) {
    var e = byId(it.id);
    if (!e) return;
    var b = boxFor({ type: e.type, drawn: it.drawn0 }, it.g0, ng);
    e.geom = ng;
    e.drawn = e.type === "text" || e.type === "scalebar" ? b : mapBox(it.drawn0, "scale", it.b0, b);
    if (it.area0) e.area = mapBox(it.area0, "scale", it.b0, b);
    it.att.forEach(function (a) {
      if (a.L0) {
        var L = layerById(a.id);
        if (L) { var nb = mapBox(a.L0, a.mode, it.b0, b); L.x = nb.x; L.y = nb.y; L.w = nb.w; L.h = nb.h; }
      } else if (a.el) {
        var o = byId(a.el);
        if (o) { o.drawn = mapBox(a.drawn0, "anchor", it.b0, b); o.geom = o.drawn; }
      }
    });
  }

  function shifted(g0, type, dx, dy) {
    var ng = copy(g0);
    ng.x = g0.x + dx; ng.y = g0.y + dy;
    if (type === "line") { ng.xend = g0.xend + dx; ng.yend = g0.yend + dy; }
    return ng;
  }
  function roundGeom(ng) { Object.keys(ng).forEach(function (k) { ng[k] = r1(ng[k]); }); return ng; }

  // Commit item geometries: local state first, then one edit to the server.
  function commit(items, ngs) {
    var edits = [];
    items.forEach(function (it, i) {
      var ng = roundGeom(ngs[i]);
      var keys = fieldsFor(it.e);
      if (it.e.aspect) keys = keys.filter(function (k) { return k !== (it.e.aspect === "w" ? "h" : "w"); });
      var values = {};
      keys.forEach(function (k) { if (Math.abs(ng[k] - r1(it.g0[k])) > 1e-9) values[k] = ng[k]; });
      if (!Object.keys(values).length) return;
      if (it.e.aspect) {
        // the other side follows the image's aspect ratio
        var ratio = it.g0.h / it.g0.w;
        if (it.e.aspect === "w") ng.h = ng.w * ratio; else ng.w = ng.h / ratio;
      }
      applyLocal(it, ng);
      edits.push({ id: it.id, values: values });
    });
    if (S.pending) { S.st = S.pending; S.pending = null; items.forEach(function (it, i) { applyLocal(it, ngs[i]); }); }
    render();
    sendEdits(edits);
  }

  function alignSel(how) {
    var items = selected().filter(function (e) { return e.movable; }).map(startItem);
    if (items.length < 2) return;
    var bs = items.map(function (it) { return it.b0; });
    var minX = Math.min.apply(null, bs.map(function (b) { return b.x; }));
    var maxX = Math.max.apply(null, bs.map(function (b) { return b.x + b.w; }));
    var minY = Math.min.apply(null, bs.map(function (b) { return b.y; }));
    var maxY = Math.max.apply(null, bs.map(function (b) { return b.y + b.h; }));
    var ngs = items.map(function (it) {
      var b = it.b0, dx = 0, dy = 0;
      if (how === "left") dx = minX - b.x;
      if (how === "right") dx = maxX - (b.x + b.w);
      if (how === "hcentre") dx = (minX + maxX) / 2 - (b.x + b.w / 2);
      if (how === "top") dy = minY - b.y;
      if (how === "bottom") dy = maxY - (b.y + b.h);
      if (how === "vcentre") dy = (minY + maxY) / 2 - (b.y + b.h / 2);
      return shifted(it.g0, it.e.type, dx, dy);
    });
    commit(items, ngs);
  }

  function distributeSel(axis) {
    var items = selected().filter(function (e) { return e.movable; }).map(startItem);
    if (items.length < 3) return;
    var pos = axis === "x" ? "x" : "y", size = axis === "x" ? "w" : "h";
    items.sort(function (a, b) { return (a.b0[pos] + a.b0[size] / 2) - (b.b0[pos] + b.b0[size] / 2); });
    var first = items[0].b0, last = items[items.length - 1].b0;
    var span = last[pos] + last[size] - first[pos];
    var total = items.reduce(function (s, it) { return s + it.b0[size]; }, 0);
    var gap = (span - total) / (items.length - 1), at = first[pos];
    var ngs = items.map(function (it) {
      var d = at - it.b0[pos];
      at += it.b0[size] + gap;
      return shifted(it.g0, it.e.type, axis === "x" ? d : 0, axis === "y" ? d : 0);
    });
    commit(items, ngs);
  }

  function linkPanels(panels, dir) {
    var key = dir === "row" ? "align_row" : "align_col";
    var used = {};
    S.st.elements.forEach(function (e) { if (e[key]) used[e[key]] = true; });
    var name = panels.map(function (p) { return p[key]; }).filter(Boolean)[0];
    if (!name) { var n = 1; while (used[dir + n]) n++; name = dir + n; }
    var values = {};
    values[key] = name;
    setArgs(panels.map(function (p) { return p.id; }), values, dir === "row" ? ["align"] : []);
  }

  // ---- snapping -------------------------------------------------------------------
  function snapLines(except) {
    var st = S.st, xs = [0, st.width / 2, st.width], ys = [0, st.height / 2, st.height];
    st.elements.forEach(function (e) {
      if (except.indexOf(e.id) >= 0 || e.type === "scalebar") return;
      var b = overlayBox(e);
      xs.push(b.x, b.x + b.w / 2, b.x + b.w);
      ys.push(b.y, b.y + b.h / 2, b.y + b.h);
    });
    var gl = guideLines();
    return { xs: xs.concat(gl.xs), ys: ys.concat(gl.ys) };
  }

  function snapAxis(pts, cands, thr) {
    var best = null;
    pts.forEach(function (p) {
      cands.forEach(function (c) {
        var d = c - p;
        if (Math.abs(d) <= thr && (!best || Math.abs(d) < Math.abs(best.d))) best = { d: d, at: c };
      });
    });
    return best;
  }

  function gridSnap(v) { return Math.round(v / GRID) * GRID; }

  function guides(gx, gy) {
    D.guides.innerHTML = "";
    if (gx != null) { var v = h("div", { class: "fk-guide v" }); v.style.left = px(gx); D.guides.appendChild(v); }
    if (gy != null) { var hh = h("div", { class: "fk-guide h" }); hh.style.top = px(gy); D.guides.appendChild(hh); }
  }

  function union(bs) {
    var x1 = Infinity, y1 = Infinity, x2 = -Infinity, y2 = -Infinity;
    bs.forEach(function (b) { x1 = Math.min(x1, b.x); y1 = Math.min(y1, b.y); x2 = Math.max(x2, b.x + b.w); y2 = Math.max(y2, b.y + b.h); });
    return { x: x1, y: y1, w: x2 - x1, h: y2 - y1 };
  }

  function pageMm(ev) {
    var r = D.page.getBoundingClientRect();
    return { x: (ev.clientX - r.left) / S.scale, y: (ev.clientY - r.top) / S.scale };
  }

  // ---- pointer ------------------------------------------------------------------
  function onPointerDown(ev) {
    if (ev.button !== 0 || S.modal || !S.st) return;
    var t = ev.target;
    var ph = t.getAttribute && t.getAttribute("data-page-handle");
    if (ph) {
      ev.preventDefault();
      flushNudge();
      S.op = { kind: "page", dir: ph, sx: ev.clientX, sy: ev.clientY, W0: S.st.width, H0: S.st.height, moved: false };
      return;
    }
    var handle = t.getAttribute && t.getAttribute("data-handle");
    var div = t.closest ? t.closest(".fk-el") : null;
    if (!div) {
      ev.preventDefault();
      D.viewport.focus({ preventScroll: true });
      flushNudge();
      var p0 = pageMm(ev);
      S.op = { kind: "marquee", p0: p0, add: ev.shiftKey, moved: false, sx: ev.clientX, sy: ev.clientY };
      return;
    }
    var e = byId(div.getAttribute("data-id"));
    if (!e) return;
    ev.preventDefault();
    D.viewport.focus({ preventScroll: true });
    flushNudge();
    var collapse = null;
    if (ev.shiftKey) {
      toggleSel(e.id);
      if (!isSel(e.id)) return;
    } else if (!isSel(e.id)) {
      setSel([e.id]);
    } else if (S.sel.length > 1) {
      collapse = e.id;
    }
    if (handle) {
      if (!e.movable) return;
      S.op = { kind: handle, sx: ev.clientX, sy: ev.clientY, items: [startItem(e)], moved: false, lines: snapLines([e.id]) };
      return;
    }
    var items = selected().filter(function (x) { return x.movable; }).map(startItem);
    if (!items.length || !e.movable) { S.op = { kind: "none", collapse: collapse }; return; }
    S.op = {
      kind: "move", sx: ev.clientX, sy: ev.clientY, items: items, moved: false,
      bb0: union(items.map(function (it) { return it.b0; })), lines: snapLines(S.sel), collapse: collapse
    };
  }

  function onPointerMove(ev) {
    var op = S.op;
    if (!op || op.kind === "none") return;
    var dx = (ev.clientX - op.sx) / S.scale, dy = (ev.clientY - op.sy) / S.scale;
    if (!op.moved && Math.abs(dx) * S.scale < 2 && Math.abs(dy) * S.scale < 2) return;
    op.moved = true;
    var snap = S.snap && !ev.altKey, thr = SNAP_PX / S.scale, gx = null, gy = null;
    if (op.kind === "marquee") { drawMarquee(op, pageMm(ev)); return; }
    if (op.kind === "page") { pageResize(op, dx, dy, snap, thr); return; }
    var it = op.items[0], ng;
    if (op.kind === "move") {
      var b0 = op.bb0;
      if (snap) {
        var sx = snapAxis([b0.x + dx, b0.x + dx + b0.w / 2, b0.x + dx + b0.w], op.lines.xs, thr);
        var sy = snapAxis([b0.y + dy, b0.y + dy + b0.h / 2, b0.y + dy + b0.h], op.lines.ys, thr);
        var ref = op.items.length === 1 ? it.g0 : b0;
        if (sx) { dx += sx.d; gx = sx.at; } else dx = gridSnap(ref.x + dx) - ref.x;
        if (sy) { dy += sy.d; gy = sy.at; } else dy = gridSnap(ref.y + dy) - ref.y;
      }
      op.ngs = op.items.map(function (x) { return shifted(x.g0, x.e.type, dx, dy); });
      op.items.forEach(function (x, i) { preview(x, op.ngs[i]); });
      guides(gx, gy);
      if (op.items.length === 1) drawLiveProps(op.ngs[0]);
      return;
    }
    if (op.kind === "p1" || op.kind === "p2") {
      var kx = op.kind === "p1" ? "x" : "xend", ky = op.kind === "p1" ? "y" : "yend";
      var px0 = it.g0[kx] + dx, py0 = it.g0[ky] + dy;
      if (snap) {
        var ax = snapAxis([px0], op.lines.xs, thr), ay = snapAxis([py0], op.lines.ys, thr);
        if (ax) { px0 += ax.d; gx = ax.at; } else px0 = gridSnap(px0);
        if (ay) { py0 += ay.d; gy = ay.at; } else py0 = gridSnap(py0);
      }
      ng = copy(it.g0);
      ng[kx] = px0; ng[ky] = py0;
    } else {
      var r = resize(op, it, dx, dy, snap, thr);
      ng = r.g; gx = r.gx; gy = r.gy;
    }
    op.ngs = [ng];
    preview(it, ng);
    guides(gx, gy);
    drawLiveProps(ng);
  }

  // New geometry while dragging resize handle op.kind ("n", "se", ...).
  function resize(op, it, dx, dy, snap, thr) {
    var d = op.kind, g0 = it.g0, gx = null, gy = null;
    var x1 = g0.x, y1 = g0.y, x2 = g0.x + g0.w, y2 = g0.y + g0.h;
    function sn(v, cands) {
      if (!snap) return { v: v, at: null };
      var s = snapAxis([v], cands, thr);
      return s ? { v: v + s.d, at: s.at } : { v: gridSnap(v), at: null };
    }
    var s;
    if (d.indexOf("w") >= 0) { s = sn(x1 + dx, op.lines.xs); x1 = Math.min(s.v, x2 - MIN_SIZE); gx = s.at; }
    if (d.indexOf("e") >= 0) { s = sn(x2 + dx, op.lines.xs); x2 = Math.max(s.v, x1 + MIN_SIZE); gx = s.at; }
    if (d.indexOf("n") >= 0) { s = sn(y1 + dy, op.lines.ys); y1 = Math.min(s.v, y2 - MIN_SIZE); gy = s.at; }
    if (d.indexOf("s") >= 0) { s = sn(y2 + dy, op.lines.ys); y2 = Math.max(s.v, y1 + MIN_SIZE); gy = s.at; }
    var g = { x: x1, y: y1, w: x2 - x1, h: y2 - y1 };
    if (it.e.aspect) {
      // keep the image's aspect ratio; the horizontal drag decides
      var ratio = g0.h / g0.w;
      g.h = g.w * ratio;
      if (d.indexOf("n") >= 0) g.y = g0.y + g0.h - g.h;
      gy = null;
    }
    return { g: g, gx: gx, gy: gy };
  }

  function drawMarquee(op, p) {
    var x = Math.min(op.p0.x, p.x), y = Math.min(op.p0.y, p.y);
    op.rect = { x: x, y: y, w: Math.abs(p.x - op.p0.x), h: Math.abs(p.y - op.p0.y) };
    var m = D.marquee.style;
    m.display = "block";
    m.left = px(x); m.top = px(y); m.width = px(op.rect.w); m.height = px(op.rect.h);
  }

  function pageResize(op, dx, dy, snap, thr) {
    var W = op.W0, H = op.H0, gx = null;
    if (op.dir.indexOf("e") >= 0) {
      W = op.W0 + dx;
      var cols = S.st.journal && S.st.journal.columns ? Object.keys(S.st.journal.columns).map(function (k) { return S.st.journal.columns[k]; }) : [];
      var s = snap ? snapAxis([W], cols, thr) : null;
      if (s) { W = s.at; gx = s.at; } else if (snap) W = gridSnap(W);
    }
    if (op.dir.indexOf("s") >= 0) { H = op.H0 + dy; if (snap) H = gridSnap(H); }
    op.W = Math.max(MIN_PAGE, W); op.H = Math.max(MIN_PAGE, H);
    D.page.style.width = px(op.W); D.page.style.height = px(op.H);
    guides(gx, null);
    D.status.textContent = r1(op.W) + " × " + r1(op.H) + " mm";
  }

  function drawLiveProps(ng) {
    var e = selected()[0];
    if (!e || S.sel.length !== 1) return;
    var inputs = D.props.querySelectorAll("input[type=number]");
    fieldsFor(e).forEach(function (a, i) { if (inputs[i] && ng[a] != null) inputs[i].value = r1(ng[a]); });
  }

  function onPointerUp() {
    var op = S.op;
    if (!op) return;
    S.op = null;
    guides(null, null);
    if (op.kind === "none") { if (op.collapse) setSel([op.collapse]); return; }
    if (op.kind === "marquee") {
      D.marquee.style.display = "none";
      if (!op.moved || !op.rect) { if (!op.add) setSel([]); return; }
      var r = op.rect, hits = [];
      S.st.elements.forEach(function (e) {
        if (e.type === "scalebar") return;
        var b = overlayBox(e);
        if (b.x <= r.x + r.w && b.x + b.w >= r.x && b.y <= r.y + r.h && b.y + b.h >= r.y) hits.push(e.id);
      });
      setSel(op.add ? S.sel.concat(hits.filter(function (id) { return !isSel(id); })) : hits);
      return;
    }
    if (op.kind === "page") {
      busy(false);
      if (!op.moved) return;
      var values = {};
      if (r1(op.W) !== r1(op.W0)) values.width = op.W;
      if (r1(op.H) !== r1(op.H0)) values.height = op.H;
      if (Object.keys(values).length) setPage(values); else render();
      return;
    }
    if (!op.moved || !op.ngs) {
      if (op.collapse) setSel([op.collapse]);
      return;
    }
    commit(op.items, op.ngs);
  }

  // ---- keys ---------------------------------------------------------------------
  function onKey(ev) {
    if (S.modal) { if (ev.key === "Escape") closeModal(); return; }
    if (typing()) return;
    var mod = ev.ctrlKey || ev.metaKey;
    if (mod && (ev.key === "z" || ev.key === "Z")) {
      ev.preventDefault();
      flushNudge();
      send(ev.shiftKey ? "fk_redo" : "fk_undo");
      return;
    }
    if (mod && (ev.key === "y" || ev.key === "Y")) { ev.preventDefault(); send("fk_redo"); return; }
    if (mod && (ev.key === "a" || ev.key === "A")) {
      ev.preventDefault();
      setSel(S.st ? S.st.elements.filter(function (e) { return e.type !== "scalebar"; }).map(function (e) { return e.id; }) : []);
      return;
    }
    if (mod && (ev.key === "c" || ev.key === "C")) { ev.preventDefault(); copySelection(); return; }
    if (mod && (ev.key === "v" || ev.key === "V")) { ev.preventDefault(); pasteSelection(); return; }
    if (ev.key === "Escape") { closeMenus(); setSel([]); return; }
    if ((ev.key === "Delete" || ev.key === "Backspace") && S.sel.length) { ev.preventDefault(); deleteSelection(); return; }
    var dirs = { ArrowLeft: [-1, 0], ArrowRight: [1, 0], ArrowUp: [0, -1], ArrowDown: [0, 1] };
    if (!dirs[ev.key] || !S.sel.length) return;
    var key = S.sel.join("\u0001");
    ev.preventDefault();
    var step = NUDGE * (ev.shiftKey ? 10 : 1);
    if (!S.nudge || S.nudge.key !== key) {
      flushNudge();
      var items = selected().filter(function (e) { return e.movable; }).map(startItem);
      if (!items.length) return;
      S.nudge = { key: key, items: items, dx: 0, dy: 0 };
    }
    var n = S.nudge;
    n.dx += dirs[ev.key][0] * step;
    n.dy += dirs[ev.key][1] * step;
    n.ngs = n.items.map(function (it) { return shifted(it.g0, it.e.type, n.dx, n.dy); });
    n.items.forEach(function (it, i) { preview(it, n.ngs[i]); });
    if (n.items.length === 1) drawLiveProps(n.ngs[0]);
    clearTimeout(n.timer);
    n.timer = setTimeout(flushNudge, 450);
  }

  function flushNudge() {
    var n = S.nudge;
    if (!n) return;
    clearTimeout(n.timer);
    S.nudge = null;
    if (!n.ngs || (!n.dx && !n.dy)) return;
    commit(n.items, n.ngs);
  }

  // ---- server messages ----------------------------------------------------------
  function register() {
    if (!window.Shiny || !Shiny.addCustomMessageHandler) return false;
    Shiny.addCustomMessageHandler("fk_state", function (st) {
      showError(null);
      var firstLoad = !S.st;
      if (st.select) S.sel = [st.select];
      S.sel = S.sel.filter(function (id) { return (st.elements || []).some(function (e) { return e.id === id; }); });
      if (S.op || S.nudge) { S.pending = st; busy(false); return; }
      S.st = st;
      busy(false);
      render();
      if (firstLoad) {
        var stale = (st.checks || []).filter(function (c) {
          return c.severity !== "note" && c.message && c.message.toLowerCase().indexOf("stale") >= 0;
        });
        if (stale.length) {
          toast(stale.length + " panel" + (stale.length !== 1 ? "s" : "") +
                " may be stale — check the Checks panel.", "warning");
        }
      }
    });
    Shiny.addCustomMessageHandler("fk_error", function (m) {
      showError(m.message);
      busy(false);
      if (S.st && !S.op) render();
    });
    Shiny.addCustomMessageHandler("fk_busy", function (m) { busy(m.busy); });
    Shiny.addCustomMessageHandler("fk_notice", function (m) { busy(false); toast(m.message, m.type); });
    Shiny.addCustomMessageHandler("fk_files", function (m) {
      S.files[m.kind] = m.files || [];
      if (S.onFiles) S.onFiles(m.kind);
    });
    return true;
  }

  function start() {
    build();
    if (!register()) {
      document.addEventListener("shiny:connected", register, { once: true });
    }
  }
  if (document.readyState === "loading") document.addEventListener("DOMContentLoaded", start);
  else start();
})();
