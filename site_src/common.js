// Shared by every page: data, text, tables, tooltips and chart basics.
const $ = (q, from = document) => from.querySelector(q);
const DATA = JSON.parse($("#data").textContent);

// Text is always added as text, so a name can never turn into markup.
function build(node, attrs, children) {
  for (const [k, v] of Object.entries(attrs || {})) {
    if (v === null || v === undefined || v === false) continue;
    if (k.startsWith("on")) node.addEventListener(k.slice(2), v);
    else node.setAttribute(k, v === true ? "" : v);
  }
  node.append(...children.flat().filter((c) => c !== null && c !== undefined && c !== false));
  return node;
}
const el = (tag, attrs, ...children) => build(document.createElement(tag), attrs, children);
const s = (tag, attrs, ...children) => build(document.createElementNS("http://www.w3.org/2000/svg", tag), attrs, children);

const missing = (n) => n === null || n === undefined || Number.isNaN(n);
const fmt = (n, digits = 0) => missing(n) ? "–" : Number(n).toLocaleString("en-US", { minimumFractionDigits: digits, maximumFractionDigits: digits });
function signed(n, digits = 1) {
  if (missing(n)) return "–";
  const text = fmt(Math.abs(n), digits);
  if (Number(text.replace(/,/g, "")) === 0) return text;
  return (n > 0 ? "+" : "−") + text;
}
const percent = (n, digits = 1) => missing(n) ? "–" : `${fmt(n * 100, digits)}%`;
const capital = (text) => text.charAt(0).toUpperCase() + text.slice(1);
const list = (v) => v === null || v === undefined ? [] : [].concat(v);
// Lower case without accents, so "stutzle" finds Stützle.
const plainText = (text) => text.normalize("NFD").replace(/[\u0300-\u036f]/g, "").toLowerCase().trim();
const teamName = (abbrev) => DATA.teams[abbrev] || abbrev;
const seasonName = (code) => `${String(code).slice(0, 4)}-${String(code).slice(6)}`;

// columns: key, label, num, text(row) giving text or a node, sortBy(row), title, class, low (smaller is better, so sort it first)
// options: sort, down, mark(row), label, limit (rows shown before "Show more")
function sortableTable(target, columns, rows, options = {}) {
  let by = options.sort || columns[0].key;
  let down = options.down || false;
  const value = (col, row) => (col.sortBy ? col.sortBy(row) : row[col.key]);
  const body = el("tbody");
  let shown = options.limit || Infinity;
  const more = el("button", { type: "button", class: "more-rows", onclick: () => { shown += 50; draw(); } }, "Show more");
  const heads = columns.map((col) => el("th", { scope: "col", class: [col.num && "num", col.class].filter(Boolean).join(" ") || null },
    el("button", { type: "button", title: col.title, onclick: () => {
      if (by === col.key) down = !down;
      else { by = col.key; down = Boolean(col.num) && !col.low; }
      draw();
    } }, col.label)));
  function draw() {
    const col = columns.find((c) => c.key === by);
    const sorted = [...rows].sort((a, b) => {
      const p = value(col, a), q = value(col, b);
      if (missing(p) || missing(q)) return missing(p) - missing(q);
      const order = typeof p === "string" ? p.localeCompare(q) : p - q;
      return down ? -order : order;
    });
    heads.forEach((th, i) => {
      if (columns[i].key === by) th.setAttribute("aria-sort", down ? "descending" : "ascending");
      else th.removeAttribute("aria-sort");
    });
    more.hidden = sorted.length <= shown;
    body.replaceChildren(...sorted.slice(0, shown).map((row) => el("tr", { class: options.mark && options.mark(row) ? "marked" : null },
      columns.map((c, i) => el(i === 0 ? "th" : "td", { class: c.num ? "num" : null, scope: i === 0 ? "row" : null },
        c.text ? c.text(row) : missing(row[c.key]) ? "–" : String(row[c.key]))))));
  }
  draw();
  target.replaceChildren(el("div", { class: "scroll", tabindex: "0", role: "region", "aria-label": options.label || "Table" },
    el("table", {}, el("thead", {}, el("tr", {}, heads)), body)), more);
  return { update(next) { rows = next; shown = options.limit || Infinity; draw(); } };
}

// A row of buttons where one is always on.
function segmented(target, choices, start, change) {
  const state = { value: start };
  const buttons = choices.map(([key, label]) => el("button", { type: "button", onclick: () => { pick(key); change(key); } }, label));
  const pick = (key) => {
    state.value = key;
    buttons.forEach((b, i) => b.setAttribute("aria-pressed", String(choices[i][0] === key)));
  };
  pick(start);
  target.replaceChildren(...buttons);
  return state;
}

// One tooltip, shown by mouse, touch or keyboard focus.
const tip = el("div", { class: "tip", role: "status", hidden: true });
document.body.append(tip);
function tooltip(node, lines) {
  const show = () => {
    const text = typeof lines === "function" ? lines() : lines;
    tip.replaceChildren(...text.map((line, i) => el(i ? "span" : "b", {}, line)));
    tip.hidden = false;
    const r = node.getBoundingClientRect(), t = tip.getBoundingClientRect();
    const left = Math.min(Math.max(8, r.left + r.width / 2 - t.width / 2), document.documentElement.clientWidth - t.width - 8);
    const above = r.top - t.height - 8;
    tip.style.left = `${left}px`;
    tip.style.top = `${above > 8 ? above : r.bottom + 8}px`;
  };
  const hide = () => { tip.hidden = true; };
  node.addEventListener("pointerenter", show);
  node.addEventListener("pointerdown", show);
  node.addEventListener("pointerleave", (e) => { if (e.pointerType === "mouse") hide(); });
  node.addEventListener("focus", show);
  node.addEventListener("blur", hide);
}
addEventListener("scroll", () => { tip.hidden = true; }, { passive: true, capture: true });
addEventListener("keydown", (e) => { if (e.key === "Escape") tip.hidden = true; });

// Charts are drawn at their real width, so text stays readable on a phone.
function onResize(box, draw) {
  let last = 0;
  new ResizeObserver(() => {
    const width = Math.floor(box.clientWidth);
    if (width && width !== last) { last = width; draw(box, width); }
  }).observe(box);
}
const svg = (width, height, label) => s("svg", { width, height, viewBox: `0 0 ${width} ${height}`, role: "group", "aria-label": label });
function scale(domain, range) {
  const f = (v) => range[0] + ((v - domain[0]) / (domain[1] - domain[0])) * (range[1] - range[0]);
  f.domain = domain;
  return f;
}
function ticks([from, to], step) {
  const out = [];
  for (let i = Math.ceil(from / step - 1e-9); i * step <= to + 1e-9; i++) out.push(Math.round(i * step * 1e6) / 1e6 + 0);
  return out;
}

// Horizontal bars from zero. rows: name, value, text, tip, home
function hbars(box, width, rows, label, options = {}) {
  const row = options.row || 34, left = options.left || 84, gap = 64;
  const low = Math.min(0, ...rows.map((r) => r.value)), high = Math.max(0, ...rows.map((r) => r.value));
  const x = scale([low, high], [left + (low < 0 ? gap : 0), width - (high > 0 ? gap : 8)]);
  const c = svg(width, rows.length * row + 4, label);
  rows.forEach((r, i) => {
    const y = i * row + 2, a = x(Math.min(0, r.value)), b = x(Math.max(0, r.value)), up = r.value >= 0;
    const w = Math.max(b - a, 1), q = Math.min(4, w), h = Math.min(20, row - 10), t = y + (row - h) / 2;
    // Rounded at the end that carries the value, square at zero.
    const shape = up ? `M${a},${t}h${w - q}q${q},0 ${q},${q}v${h - 2 * q}q0,${q} ${-q},${q}h${q - w}z`
      : `M${b},${t}h${q - w}q${-q},0 ${-q},${q}v${h - 2 * q}q0,${q} ${q},${q}h${w - q}z`;
    const g = s("g", { class: "hit", tabindex: "0", role: "img", "aria-label": `${r.name}: ${r.text}` },
      s("rect", { x: 0, y, width, height: row, class: "target" }),
      s("text", { x: 0, y: y + row / 2 + 4, class: r.home ? "row home" : "row" }, r.name),
      s("path", { d: shape, class: r.home ? "bar-mark home" : "bar-mark" }),
      s("text", { x: up ? b + 8 : a - 8, y: y + row / 2 + 4, class: "value", "text-anchor": up ? "start" : "end" }, r.text));
    if (r.tip) tooltip(g, r.tip);
    c.append(g);
  });
  c.append(s("line", { x1: x(0), x2: x(0), y1: 0, y2: rows.length * row + 4, class: "axis" }));
  box.replaceChildren(c);
}
