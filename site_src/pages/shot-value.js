(() => {
  const d = DATA.shot_value;
  const main = d.matched.find((g) => g.window === d.window);
  const clear = d.same_direction && d.matched.every((g) => g.low > 0);
  $("#verdict").textContent = clear ? "Hit the net. Even a save is worth more than a miss." : "The numbers don't clearly separate a save from a miss.";
  $("#verdict-text").textContent = `From the same distance, 100 saved shots leave a team ${fmt(main.gap, 1)} expected goals better off than 100 misses. `
    + `The answer points the same way whether I look ${d.matched.map((g) => g.window).join(", ").replace(/, (\d+)$/, " or $1")} seconds ahead. `
    + "One likely reason is rebounds, though this data can't prove why.";
  if (!clear) $("#verdict-text").textContent = "The range of likely answers includes zero, or the answer changes with how far ahead I look.";

  const chicago = list(d.chicago && d.chicago.matched)[0];
  const rows = d.matched.map((g) => ({ ...g, name: `League, ${g.window} s` }));
  if (chicago) rows.push({ ...chicago, name: `Chicago, ${d.window} s`, home: true });
  const crosses = chicago && chicago.low < 0 && chicago.high > 0;
  $("#chicago-note").textContent = !chicago ? "Chicago has too few shots to say yet."
    : crosses ? `Chicago's own number this season rests on ${fmt(chicago.attempts)} attempts. That is too few shots to say, which is why its line is so long.`
    : `Chicago's own number this season rests on ${fmt(chicago.attempts)} attempts.`;

  onResize($("#gap"), (box, width) => {
    const row = 38, left = 112, top = 8, height = top + rows.length * row + 26;
    const domain = [Math.min(0, ...rows.map((r) => r.low)) - 0.1, Math.max(...rows.map((r) => r.high)) + 0.1];
    const x = scale(domain, [left, width - 44]);
    const c = svg(width, height, "Gap between a save and a miss, with ranges");
    ticks(domain, 0.5).forEach((v) => c.append(
      s("line", { x1: x(v), x2: x(v), y1: top, y2: height - 24, class: v === 0 ? "axis" : "grid" }),
      s("text", { x: x(v), y: height - 8, class: "tick", "text-anchor": "middle" }, v === 0 ? "0" : signed(v, 1))));
    rows.forEach((r, i) => {
      const y = top + i * row + row / 2;
      const g = s("g", { class: "hit", tabindex: "0", role: "img", "aria-label": `${r.name}: ${signed(r.gap, 2)}, range ${signed(r.low, 2)} to ${signed(r.high, 2)}` },
        s("rect", { x: left, y: y - row / 2, width: width - left, height: row, class: "target" }),
        s("line", { x1: x(r.low), x2: x(r.high), y1: y, y2: y, class: r.home ? "range home" : "range" }),
        s("circle", { cx: x(r.gap), cy: y, r: 6, class: r.home ? "dot home" : "dot main" }));
      tooltip(g, [r.name, `${signed(r.gap, 2)} per 100 attempts`, `Range ${signed(r.low, 2)} to ${signed(r.high, 2)}`, `${fmt(r.attempts)} attempts`]);
      c.append(s("text", { x: 0, y: y + 4, class: r.home ? "row home" : "row" }, r.name), g,
        s("text", { x: x(r.high) + 8, y: y + 4, class: "value" }, signed(r.gap, 2)));
    });
    box.replaceChildren(c);
  });

  const names = { save: "Saved", miss: "Missed", block: "Blocked" };
  onResize($("#outcomes"), (box, width) => hbars(box, width, ["save", "miss", "block"].map((o) => {
    const r = d.outcomes.find((v) => v.outcome === o);
    return { name: names[o], value: r.net, text: signed(r.net, 2),
      tip: [names[o], `${signed(r.net, 2)} net per 100 attempts`, `For ${fmt(r.next_for, 2)}, against ${fmt(r.next_against, 2)}`, `${fmt(r.attempts)} attempts`] };
  }), "Value of the next 20 seconds after a save, a miss and a block"));

  const areas = ["net front", "slot", "outside", "point"];
  const at = (a, o) => (d.by_area.find((r) => r.area === a && r.outcome === o) || {}).net;
  sortableTable($("#areas"), [
    { key: "area", label: "Area", text: (r) => capital(r.area), sortBy: (r) => areas.indexOf(r.area) },
    { key: "save", label: "Saved", num: true, text: (r) => signed(r.save, 2) },
    { key: "miss", label: "Missed", num: true, text: (r) => signed(r.miss, 2) },
    { key: "gap", label: "Difference", num: true, text: (r) => signed(r.gap, 2) },
  ], areas.map((area) => ({ area, save: at(area, "save"), miss: at(area, "miss"), gap: at(area, "save") - at(area, "miss") })), { sort: "area", label: "Value by area" });

  $("#mix-box").hidden = !list(d.chicago_mix).length;
  const share = (k) => ({ key: k, label: capital(k), num: true, text: (r) => percent(r[k]) });
  sortableTable($("#mix"), [{ key: "chicago", label: "Team", text: (r) => r.chicago ? "Chicago" : "Rest of the league", sortBy: (r) => r.chicago ? 0 : 1 },
    share("saved"), share("missed"), share("blocked")], list(d.chicago_mix), { sort: "chicago", mark: (r) => r.chicago, label: "How attempts end" });
})();
