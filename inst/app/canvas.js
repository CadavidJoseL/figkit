/* figkit canvas app.
 *
 * The server (R/app.R) sends the whole figure state after every change:
 * a PNG render of the page plus, for every element, its script geometry
 * (mm, top-left origin), its drawn box, and which numbers are editable.
 * This file draws transparent overlays on top of the render, lets the user
 * move / resize / nudge them, and sends each finished edit back with
 * Shiny.setInputValue("fk_edit", ...). The server patches the script and
 * replies with a fresh state, so nothing here is the source of truth.
 */
(function () {
  "use strict";

  var GRID = 1;          // grid step (mm)
  var NUDGE = 0.5;       // arrow-key step (mm); Shift: x10
  var SNAP_PX = 7;       // edge-snapping distance (screen px)
  var MIN_SIZE = 2;      // smallest box when resizing (mm)

  var S = {
    st: null, pending: null, scale: 4, fit: true, sel: null,
    snap: true, grid: false, op: null, nudge: null, viewTimer: null,
    lastPpm: null, pngShown: null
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
    (kids || []).forEach(function (k) { if (k) e.appendChild(k); });
    return e;
  }
  function r1(v) { return Math.round(v * 10) / 10; }
  function px(mm) { return mm * S.scale + "px"; }
  function byId(id) {
    if (!S.st) return null;
    for (var i = 0; i < S.st.elements.length; i++) {
      if (S.st.elements[i].id === id) return S.st.elements[i];
    }
    return null;
  }
  function typing() {
    var a = document.activeElement;
    return a && (a.tagName === "INPUT" || a.tagName === "TEXTAREA");
  }
  function send(name, value) {
    if (window.Shiny && Shiny.setInputValue) {
      Shiny.setInputValue(name, value, { priority: "event" });
    }
  }
  function busy(on) {
    D.status.classList.toggle("busy", !!on);
    D.status.textContent = on ? "Rendering…" : (S.st ? "Saved to " + S.st.file : "");
  }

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

  // ---- layout ---------------------------------------------------------------
  function build() {
    var root = document.getElementById("fk-root");
    if (!root || D.root) return;
    D.root = root;

    D.file = h("span", { id: "fk-file" });
    D.zoom = h("span", { id: "fk-zoom" });
    D.undo = h("button", { title: "Undo (Ctrl+Z)", text: "↶ Undo", onclick: function () { send("fk_undo", Date.now()); } });
    D.redo = h("button", { title: "Redo (Ctrl+Y)", text: "↷ Redo", onclick: function () { send("fk_redo", Date.now()); } });
    D.status = h("span", { id: "fk-status" });
    var snap = h("input", { type: "checkbox", checked: "checked", onchange: function (ev) { S.snap = ev.target.checked; } });
    var grid = h("input", { type: "checkbox", onchange: function (ev) { S.grid = ev.target.checked; D.page.classList.toggle("show-grid", S.grid); } });
    root.appendChild(h("div", { id: "fk-toolbar" }, [
      D.file,
      h("span", { class: "fk-sep" }),
      h("button", { title: "Zoom out", text: "−", onclick: function () { zoom(1 / 1.25); } }),
      D.zoom,
      h("button", { title: "Zoom in", text: "+", onclick: function () { zoom(1.25); } }),
      h("button", { title: "Fit to window", text: "Fit", onclick: function () { S.fit = true; render(); } }),
      h("span", { class: "fk-sep" }),
      h("label", {}, [snap, document.createTextNode("Snap")]),
      h("label", {}, [grid, document.createTextNode("Grid")]),
      h("span", { class: "fk-sep" }),
      D.undo, D.redo,
      h("button", { title: "Re-run the script", text: "⟳ Reload", onclick: function () { send("fk_reload", Date.now()); } }),
      D.status
    ]));

    D.render = h("img", { id: "fk-render", alt: "" });
    D.gridEl = h("div", { id: "fk-grid" });
    D.layer = h("div", { id: "fk-layer" });
    D.guides = h("div", { id: "fk-guides" });
    D.page = h("div", { id: "fk-page" }, [D.render, D.gridEl, D.layer, D.guides]);
    D.viewport = h("div", { id: "fk-viewport", tabindex: "0" }, [D.page]);
    root.appendChild(D.viewport);

    D.error = h("div", { id: "fk-error" });
    D.props = h("div");
    D.checks = h("div");
    root.appendChild(h("div", { id: "fk-side" }, [
      D.error,
      h("section", {}, [h("h3", { text: "Selected" }), D.props]),
      h("section", {}, [h("h3", { text: "Checks" }), D.checks]),
      h("section", {}, [h("h3", { text: "Keys" }), helpText()])
    ]));

    D.layer.addEventListener("pointerdown", onPointerDown);
    window.addEventListener("pointermove", onPointerMove);
    window.addEventListener("pointerup", onPointerUp);
    window.addEventListener("keydown", onKey);
    window.addEventListener("resize", function () { if (S.fit) render(); });
    D.viewport.addEventListener("pointerdown", function (ev) {
      if (ev.target === D.viewport || ev.target === D.page || ev.target === D.layer) select(null);
    });
    busy(true);
  }

  function helpText() {
    var d = h("div", { class: "fk-help" });
    d.innerHTML =
      "Drag to move, handles to resize.<br>" +
      "<kbd>←</kbd><kbd>↑</kbd><kbd>→</kbd><kbd>↓</kbd> nudge 0.5 mm, " +
      "with <kbd>Shift</kbd> 5 mm.<br>" +
      "<kbd>Alt</kbd> while dragging: no snapping.<br>" +
      "<kbd>Ctrl</kbd>+<kbd>Z</kbd> undo, <kbd>Ctrl</kbd>+<kbd>Y</kbd> redo, <kbd>Esc</kbd> deselect.<br>" +
      "Every change is written to the script; exports update when you run it.";
    return d;
  }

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

  // ---- drawing --------------------------------------------------------------
  function render() {
    var st = S.st;
    if (!st || !D.root) return;
    if (S.fit) {
      var vw = D.viewport.clientWidth - 48, vh = D.viewport.clientHeight - 48;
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
    if (S.pngShown !== st.png) {
      // Keep the dragged preview where it is until the new render has
      // loaded, then swap image and overlays together (no jump back).
      var img = new Image();
      img.onload = function () {
        if (S.st !== st) return;
        D.render.src = st.png;
        S.pngShown = st.png;
        if (!S.op && !S.nudge) drawOverlays();
      };
      img.src = st.png;
    } else {
      drawOverlays();
    }
    drawProps();
    drawChecks();
    sendView();
  }

  function drawOverlays() {
    D.layer.innerHTML = "";
    D.guides.innerHTML = "";
    S.st.elements.forEach(function (e) {
      var b = overlayBox(e);
      var pad = e.type === "line" ? 1.5 : 0;
      var div = h("div", {
        class: "fk-el" + (e.movable ? "" : " locked") + (e.id === S.sel ? " selected" : "") +
          (e.type === "text" ? " text-el" : "") + (e.type === "scalebar" ? " scalebar-el" : ""),
        "data-id": e.id
      });
      div.style.left = px(b.x - pad);
      div.style.top = px(b.y - pad);
      div.style.width = px(Math.max(b.w + 2 * pad, 0.8));
      div.style.height = px(Math.max(b.h + 2 * pad, 0.8));
      div.appendChild(h("span", { class: "fk-label", text: e.id + (e.movable ? "" : " (locked)") }));
      if (e.type === "line") div.appendChild(lineSvg(e, b, pad));
      if (e.id === S.sel) addHandles(div, e, b, pad);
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
    l.setAttribute("stroke", e.id === S.sel ? "#1e78dc" : "transparent");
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

  function fieldsFor(e) {
    if (e.type === "line") return ["x", "y", "xend", "yend"];
    if (e.type === "text") return ["x", "y"];
    if (e.type === "scalebar") return [];
    return ["x", "y", "w", "h"];
  }

  function drawProps() {
    var e = byId(S.sel);
    D.props.innerHTML = "";
    if (!e) {
      D.props.appendChild(h("div", { class: "fk-empty", text: "Click an element to select it." }));
      return;
    }
    D.props.appendChild(h("div", { style: "font-weight:600;margin-bottom:6px", text: e.id + "  ·  " + e.type }));
    var grid = h("div", { class: "fk-props" });
    fieldsFor(e).forEach(function (a) {
      var v = e.geom[a];
      var locked = e.args[a] === "locked" ||
        ((a === "x" || a === "y" || a === "xend" || a === "yend") && !e.movable) ||
        ((a === "w" || a === "h") && !e.resizable) ||
        (e.aspect && (a === "w" || a === "h") && a !== e.aspect);
      var input = h("input", { type: "number", step: "0.5", value: r1(v) });
      if (locked) input.disabled = true;
      input.addEventListener("change", function () {
        var nv = parseFloat(input.value);
        if (!isFinite(nv)) return;
        var values = {};
        values[a] = nv;
        edit(e.id, values);
      });
      input.addEventListener("keydown", function (ev) { if (ev.key === "Enter") input.blur(); });
      grid.appendChild(h("span", { class: "k", text: a + " (mm)" }));
      grid.appendChild(input);
    });
    D.props.appendChild(grid);
    var notes = [];
    if (e.type === "scalebar") notes.push("Scale bars follow their image; edit length or corner in the script.");
    if (e.aspect) notes.push("Aspect ratio locked: only " + e.aspect + " is written; the other side follows the image.");
    if (!e.movable && e.type !== "scalebar") notes.push("Locked: its position is not a literal number in the script (or its id is not unique).");
    if (e.type === "legend" && e.args.w === "absent") notes.push("Natural size; resizing adds w and h to the script.");
    if (e.source) notes.push("Source: " + e.source);
    notes.forEach(function (n) { D.props.appendChild(h("div", { class: "fk-note", text: n })); });
  }

  function drawChecks() {
    D.checks.innerHTML = "";
    var c = S.st.checks || [];
    if (!c.length) {
      D.checks.appendChild(h("div", { class: "fk-ok", text: "✔ No problems found." }));
    }
    c.forEach(function (k) {
      var row = h("div", { class: "fk-check " + k.severity }, [
        h("span", { class: "sev" }),
        h("span", { text: (k.id ? "[" + k.id + "] " : "") + k.message })
      ]);
      if (k.id) {
        row.setAttribute("data-id", k.id);
        row.addEventListener("click", function () { select(k.id); });
      }
      D.checks.appendChild(row);
    });
    (S.st.warnings || []).forEach(function (w) {
      D.checks.appendChild(h("div", { class: "fk-check warning" }, [h("span", { class: "sev" }), h("span", { text: w })]));
    });
  }

  function select(id) {
    if (S.sel === id) return;
    flushNudge();
    S.sel = id;
    if (S.st) { drawOverlays(); drawProps(); }
  }

  function showError(msg) {
    D.error.textContent = msg || "";
    D.error.classList.toggle("show", !!msg);
  }

  // ---- editing ----------------------------------------------------------------
  function edit(id, values) {
    Object.keys(values).forEach(function (k) { values[k] = r1(values[k]); });
    busy(true);
    send("fk_edit", { id: id, values: values, nonce: Math.random() });
  }

  // Candidate snap lines (mm) from the page and the other elements.
  function snapLines(exceptId) {
    var st = S.st, xs = [0, st.width / 2, st.width], ys = [0, st.height / 2, st.height];
    st.elements.forEach(function (e) {
      if (e.id === exceptId || e.type === "scalebar") return;
      var b = overlayBox(e);
      xs.push(b.x, b.x + b.w / 2, b.x + b.w);
      ys.push(b.y, b.y + b.h / 2, b.y + b.h);
    });
    return { xs: xs, ys: ys };
  }

  // Best correction moving any of `pts` onto a candidate line.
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

  function onPointerDown(ev) {
    if (ev.button !== 0) return;
    var t = ev.target, handle = t.getAttribute && t.getAttribute("data-handle");
    var div = t.closest ? t.closest(".fk-el") : null;
    if (!div) return;
    var e = byId(div.getAttribute("data-id"));
    if (!e) return;
    ev.preventDefault();
    D.viewport.focus({ preventScroll: true });
    if (S.sel !== e.id) select(e.id);
    if (!e.movable) return;
    flushNudge();
    S.op = {
      kind: handle || "move", id: e.id, e: e, sx: ev.clientX, sy: ev.clientY,
      g0: JSON.parse(JSON.stringify(e.geom)), b0: overlayBox(e), moved: false,
      lines: snapLines(e.id)
    };
    startGhost(S.op);
  }

  function onPointerMove(ev) {
    var op = S.op;
    if (!op) return;
    var dx = (ev.clientX - op.sx) / S.scale, dy = (ev.clientY - op.sy) / S.scale;
    if (!op.moved && Math.abs(dx) * S.scale < 2 && Math.abs(dy) * S.scale < 2) return;
    op.moved = true;
    var snap = S.snap && !ev.altKey, thr = SNAP_PX / S.scale;
    var g0 = op.g0, b0 = op.b0, gx = null, gy = null, ng;
    if (op.kind === "move") {
      if (snap) {
        var sx = snapAxis([b0.x + dx, b0.x + dx + b0.w / 2, b0.x + dx + b0.w], op.lines.xs, thr);
        var sy = snapAxis([b0.y + dy, b0.y + dy + b0.h / 2, b0.y + dy + b0.h], op.lines.ys, thr);
        if (sx) { dx += sx.d; gx = sx.at; } else dx = gridSnap(g0.x + dx) - g0.x;
        if (sy) { dy += sy.d; gy = sy.at; } else dy = gridSnap(g0.y + dy) - g0.y;
      }
      ng = JSON.parse(JSON.stringify(g0));
      ng.x = g0.x + dx; ng.y = g0.y + dy;
      if (op.e.type === "line") { ng.xend = g0.xend + dx; ng.yend = g0.yend + dy; }
    } else if (op.kind === "p1" || op.kind === "p2") {
      var kx = op.kind === "p1" ? "x" : "xend", ky = op.kind === "p1" ? "y" : "yend";
      var px0 = g0[kx] + dx, py0 = g0[ky] + dy;
      if (snap) {
        var ax = snapAxis([px0], op.lines.xs, thr), ay = snapAxis([py0], op.lines.ys, thr);
        if (ax) { px0 += ax.d; gx = ax.at; } else px0 = gridSnap(px0);
        if (ay) { py0 += ay.d; gy = ay.at; } else py0 = gridSnap(py0);
      }
      ng = JSON.parse(JSON.stringify(g0));
      ng[kx] = px0; ng[ky] = py0;
    } else {
      var r = resize(op, dx, dy, snap, thr);
      ng = r.g; gx = r.gx; gy = r.gy;
    }
    op.ng = ng;
    guides(gx, gy);
    moveOverlay(op, ng);
  }

  // New geometry while dragging resize handle op.kind ("n", "se", ...).
  function resize(op, dx, dy, snap, thr) {
    var d = op.kind, g0 = op.g0, gx = null, gy = null;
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
    if (op.e.aspect) {
      // keep the image's aspect ratio; the horizontal drag decides
      var ratio = g0.h / g0.w;
      g.h = g.w * ratio;
      if (d.indexOf("n") >= 0) g.y = g0.y + g0.h - g.h;
      gy = null;
    }
    return { g: g, gx: gx, gy: gy };
  }

  function startGhost(op) {
    var e = op.e, st = S.st, dr = e.drawn;
    if (e.type === "line" || !dr || dr.w <= 0 || dr.h <= 0) return;
    var cover = h("div", { class: "fk-cover" });
    cover.style.left = px(dr.x); cover.style.top = px(dr.y);
    cover.style.width = px(dr.w); cover.style.height = px(dr.h);
    cover.style.background = D.page.style.background || "#fff";
    var ghost = h("div", { class: "fk-ghost" });
    ghost.style.backgroundImage = "url('" + st.png + "')";
    op.cover = cover; op.ghost = ghost;
  }

  function moveOverlay(op, ng) {
    var e = op.e, div = e._div, b0 = op.b0;
    var tmp = { type: e.type, geom: ng, drawn: e.drawn };
    var b;
    if (e.type === "text" || e.type === "scalebar") {
      b = { x: e.drawn.x + ng.x - op.g0.x, y: e.drawn.y + ng.y - op.g0.y, w: e.drawn.w, h: e.drawn.h };
    } else {
      b = overlayBox(tmp);
    }
    var pad = e.type === "line" ? 1.5 : 0;
    div.style.left = px(b.x - pad); div.style.top = px(b.y - pad);
    div.style.width = px(Math.max(b.w + 2 * pad, 0.8)); div.style.height = px(Math.max(b.h + 2 * pad, 0.8));
    if (e.type === "line") {
      var old = div.querySelector("svg");
      if (old) div.replaceChild(lineSvg(tmp.id ? tmp : { id: e.id, geom: ng }, b, pad), old);
      div.querySelectorAll(".fk-handle").forEach(function (hd) {
        var p = hd.getAttribute("data-handle") === "p1" ? [ng.x, ng.y] : [ng.xend, ng.yend];
        hd.style.left = px(p[0] - b.x + pad); hd.style.top = px(p[1] - b.y + pad);
      });
    }
    if (op.ghost) {
      if (!op.ghost.parentNode) { D.layer.insertBefore(op.cover, D.layer.firstChild); D.layer.insertBefore(op.ghost, op.cover.nextSibling); }
      // map the drawn box through the move/resize of the frame
      var sxf = b0.w > 0 ? b.w / b0.w : 1, syf = b0.h > 0 ? b.h / b0.h : 1;
      var dr = e.drawn;
      var gl = b.x + (dr.x - b0.x) * sxf, gt = b.y + (dr.y - b0.y) * syf;
      var gs = op.ghost.style;
      gs.left = px(gl); gs.top = px(gt); gs.width = px(dr.w * sxf); gs.height = px(dr.h * syf);
      gs.backgroundSize = (S.st.width * S.scale * sxf) + "px " + (S.st.height * S.scale * syf) + "px";
      gs.backgroundPosition = (-dr.x * S.scale * sxf) + "px " + (-dr.y * S.scale * syf) + "px";
    }
    drawLiveProps(ng);
  }

  function drawLiveProps(ng) {
    var inputs = D.props.querySelectorAll("input");
    var e = byId(S.sel);
    if (!e) return;
    fieldsFor(e).forEach(function (a, i) { if (inputs[i] && ng[a] != null) inputs[i].value = r1(ng[a]); });
  }

  function onPointerUp() {
    var op = S.op;
    if (!op) return;
    S.op = null;
    guides(null, null);
    if (S.pending) { S.st = S.pending; S.pending = null; }
    if (!op.moved || !op.ng) { if (op.ghost && op.ghost.parentNode) { op.ghost.remove(); op.cover.remove(); } return; }
    var values = {}, e = op.e, ng = op.ng, g0 = op.g0;
    var keys = fieldsFor(e);
    if (e.aspect) keys = keys.filter(function (k) { return k !== (e.aspect === "w" ? "h" : "w"); });
    keys.forEach(function (k) { if (Math.abs(r1(ng[k]) - r1(g0[k])) > 1e-9) values[k] = ng[k]; });
    if (Object.keys(values).length) edit(e.id, values);
    else render();
  }

  // Arrow keys: move the overlay at once, send one edit after a pause.
  function onKey(ev) {
    if (typing()) return;
    var mod = ev.ctrlKey || ev.metaKey;
    if (mod && (ev.key === "z" || ev.key === "Z")) {
      ev.preventDefault();
      flushNudge();
      send(ev.shiftKey ? "fk_redo" : "fk_undo", Date.now());
      return;
    }
    if (mod && (ev.key === "y" || ev.key === "Y")) { ev.preventDefault(); send("fk_redo", Date.now()); return; }
    if (ev.key === "Escape") { select(null); return; }
    var dirs = { ArrowLeft: [-1, 0], ArrowRight: [1, 0], ArrowUp: [0, -1], ArrowDown: [0, 1] };
    if (!dirs[ev.key] || !S.sel) return;
    var e = byId(S.sel);
    if (!e || !e.movable) return;
    ev.preventDefault();
    var step = NUDGE * (ev.shiftKey ? 10 : 1);
    if (!S.nudge || S.nudge.id !== e.id) {
      flushNudge();
      S.nudge = { id: e.id, e: e, dx: 0, dy: 0, g0: JSON.parse(JSON.stringify(e.geom)), b0: overlayBox(e) };
    }
    S.nudge.dx += dirs[ev.key][0] * step;
    S.nudge.dy += dirs[ev.key][1] * step;
    var n = S.nudge, ng = JSON.parse(JSON.stringify(n.g0));
    ng.x = n.g0.x + n.dx; ng.y = n.g0.y + n.dy;
    if (e.type === "line") { ng.xend = n.g0.xend + n.dx; ng.yend = n.g0.yend + n.dy; }
    n.ng = ng;
    moveOverlay({ e: e, g0: n.g0, b0: n.b0 }, ng);
    clearTimeout(n.timer);
    n.timer = setTimeout(flushNudge, 450);
  }

  function flushNudge() {
    var n = S.nudge;
    if (!n) return;
    clearTimeout(n.timer);
    S.nudge = null;
    if (!n.ng || (!n.dx && !n.dy)) return;
    var values = { x: n.ng.x, y: n.ng.y };
    if (n.e.type === "line") { values.xend = n.ng.xend; values.yend = n.ng.yend; }
    edit(n.id, values);
  }

  // ---- server messages ----------------------------------------------------------
  function register() {
    if (!window.Shiny || !Shiny.addCustomMessageHandler) return false;
    Shiny.addCustomMessageHandler("fk_state", function (st) {
      showError(null);
      if (S.sel && !(st.elements || []).some(function (e) { return e.id === S.sel; })) S.sel = null;
      if (S.op || S.nudge) { S.pending = st; busy(false); return; }
      S.st = st;
      busy(false);
      render();
    });
    Shiny.addCustomMessageHandler("fk_error", function (m) {
      showError(m.message);
      busy(false);
      if (S.st && !S.op) render();
    });
    Shiny.addCustomMessageHandler("fk_busy", function (m) { busy(m.busy); });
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
