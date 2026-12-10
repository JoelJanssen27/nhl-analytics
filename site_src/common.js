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
const teamName = (abbrev) => DATA.teams[abbrev] || abbrev;
const seasonName = (code) => `${String(code).slice(0, 4)}-${String(code).slice(6)}`;

// columns: key, label, num, text(row), sortBy(row), title, low (smaller is better, so sort it first)
function sortableTable(target, columns, rows, options = {}) {
  let by = options.sort || columns[0].key;
  let down = options.down || false;
  const value = (col, row) => (col.sortBy ? col.sortBy(row) : row[col.key]);
  const body = el("tbody");
  const heads = columns.map((col) => el("th", { scope: "col", class: col.num ? "num" : null },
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
    body.replaceChildren(...sorted.map((row) => el("tr", { class: options.mark && options.mark(row) ? "marked" : null },
      columns.map((c, i) => el(i === 0 ? "th" : "td", { class: c.num ? "num" : null, scope: i === 0 ? "row" : null },
        c.text ? c.text(row) : missing(row[c.key]) ? "–" : String(row[c.key]))))));
  }
  draw();
  target.replaceChildren(el("div", { class: "scroll", tabindex: "0", role: "region", "aria-label": options.label || "Table" },
    el("table", {}, el("thead", {}, el("tr", {}, heads)), body)));
  return { update(next) { rows = next; draw(); } };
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
  for (let i = Math.ceil(from / step - 1e-9); i * step <= to + 1e-9; i++) out.push(Math.round(i * step * 1e6) / 1e6);
  return out;
}
