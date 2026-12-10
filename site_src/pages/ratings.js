(() => {
  const r = DATA.ratings;
  const methods = {
    "ratings": "These ratings",
    "average pulled to the middle": "Same idea, no opponent adjustment",
    "season average": "Plain season average",
    "every team average": "Calling every team average",
  };
  $("#test-season").textContent = seasonName(r.test.season);
  sortableTable($("#test"), [
    { key: "method", label: "Method", text: (row) => methods[row.method], sortBy: (row) => methods[row.method] },
    { key: "rmse", label: "Typical miss", num: true, low: true, text: (row) => fmt(row.rmse, 3), title: "Expected goals per 60 minutes. Lower is better." },
  ], r.test.errors, { sort: "rmse", label: "Test results" });
  const miss = Object.fromEntries(r.test.errors.map((e) => [e.method, e.rmse]));
  const gain = miss["average pulled to the middle"] - miss.ratings;
  $("#test-note").textContent = [
    miss.ratings < miss["season average"] ? "Lower is better, and the ratings beat a plain season average." : "Lower is better, and the ratings did not beat a plain season average.",
    gain < 0.002
      ? "Adjusting for opponents added almost nothing. The gain comes from pulling every team toward average and counting home ice."
      : "Adjusting for opponents accounts for part of the gain.",
    "The misses look large because any single game is hard to predict.",
  ].join(" ");

  if (!r.enough_games || !r.teams || !r.teams.length) {
    $("#early").hidden = false;
    $("#ratings").hidden = true;
    return;
  }

  const record = (t) => {
    const extra = t.points - 2 * t.wins;
    return `${t.wins}-${t.gp - t.wins - extra}-${extra}`;
  };
  sortableTable($("#table"), [
    { key: "team", label: "Team", text: (t) => teamName(t.team), sortBy: (t) => teamName(t.team) },
    { key: "rank", label: "Rank", num: true, low: true },
    { key: "net", label: "Net", num: true, text: (t) => signed(t.net, 2) },
    { key: "off", label: "Offense", num: true, text: (t) => signed(t.off, 2) },
    { key: "def", label: "Defense", num: true, text: (t) => signed(t.def, 2) },
    { key: "xgf60", label: "xG for", num: true, text: (t) => fmt(t.xgf60, 2), title: "Expected goals created per 60 minutes at 5v5, before any adjustment" },
    { key: "xga60", label: "xG against", num: true, low: true, text: (t) => fmt(t.xga60, 2), title: "Expected goals allowed per 60 minutes at 5v5, before any adjustment" },
    { key: "points", label: "Record", num: true, text: record, title: "Wins, losses, overtime losses. Sorts by points." },
  ], r.teams, { sort: "rank", mark: (t) => t.team === DATA.home, label: "Team ratings" });

  onResize($("#chart"), (box, width) => {
    const height = Math.min(540, Math.max(340, width * 0.72));
    const m = { top: 26, right: 18, bottom: 40, left: 46 };
    const reach = (k) => Math.ceil(Math.max(...r.teams.map((t) => Math.abs(t[k]))) * 10 + 0.5) / 10;
    const x = scale([-reach("off"), reach("off")], [m.left, width - m.right]);
    const y = scale([-reach("def"), reach("def")], [height - m.bottom, m.top]);
    const c = svg(width, height, "Offense and defense ratings for all 32 teams. The table below has the same numbers.");
    const step = width < 480 ? 0.4 : 0.2;
    ticks(x.domain, step).forEach((v) => c.append(
      s("line", { x1: x(v), x2: x(v), y1: m.top, y2: height - m.bottom, class: v === 0 ? "axis" : "grid" }),
      s("text", { x: x(v), y: height - m.bottom + 16, class: "tick", "text-anchor": "middle" }, signed(v, 1))));
    ticks(y.domain, step).forEach((v) => c.append(
      s("line", { x1: m.left, x2: width - m.right, y1: y(v), y2: y(v), class: v === 0 ? "axis" : "grid" }),
      s("text", { x: m.left - 8, y: y(v) + 4, class: "tick", "text-anchor": "end" }, signed(v, 1))));
    c.append(
      s("text", { x: width - m.right, y: height - 6, class: "label", "text-anchor": "end" }, "Better offense →"),
      s("text", { x: 2, y: 14, class: "label" }, "↑ Better defense"));

    const dots = r.teams.map((t) => ({ t, home: t.team === DATA.home, cx: x(t.off), cy: y(t.def) }));
    const taken = dots.map((d) => ({ x0: d.cx - 6, x1: d.cx + 6, y0: d.cy - 6, y1: d.cy + 6 }));
    const free = (b) => taken.every((p) => b.x1 < p.x0 || b.x0 > p.x1 || b.y1 < p.y0 || b.y0 > p.y1);
    // Chicago first, then the teams furthest from average, until labels would collide.
    const order = [...dots].sort((a, b) => b.home - a.home || Math.abs(b.t.net) - Math.abs(a.t.net));
    const labels = [];
    order.forEach((d) => {
      const text = d.home ? teamName(d.t.team) : d.t.team;
      const w = text.length * (d.home ? 8.4 : 8.6);
      const spots = [[10, 4, "start"], [-10, 4, "end"], [0, -11, "middle"], [0, 19, "middle"]];
      for (const [i, [dx, dy, anchor]] of spots.entries()) {
        const left = d.cx + dx - (anchor === "end" ? w : anchor === "middle" ? w / 2 : 0);
        const b = { x0: left, x1: left + w, y0: d.cy + dy - 10, y1: d.cy + dy + 2 };
        const fits = b.x0 >= m.left - 10 && b.x1 <= width && b.y0 >= m.top - 8 && b.y1 <= height - m.bottom && free(b);
        // Chicago is always named, even in a crowd.
        if (!fits && !(d.home && i === spots.length - 1)) continue;
        taken.push(b);
        labels.push(s("text", { x: d.cx + dx, y: d.cy + dy, "text-anchor": anchor, class: d.home ? "name home" : "name" }, text));
        break;
      }
    });
    order.reverse().forEach((d) => {
      const dot = s("g", { class: "hit", tabindex: "0", role: "img", "aria-label": `${teamName(d.t.team)}: offense ${signed(d.t.off, 2)}, defense ${signed(d.t.def, 2)}` },
        s("circle", { cx: d.cx, cy: d.cy, r: 12, class: "target" }),
        s("circle", { cx: d.cx, cy: d.cy, r: d.home ? 7 : 5, class: d.home ? "dot home" : "dot" }));
      tooltip(dot, [teamName(d.t.team), `Offense ${signed(d.t.off, 2)}`, `Defense ${signed(d.t.def, 2)}`, `Net ${signed(d.t.net, 2)}, ranked ${d.t.rank} of ${r.teams.length}`]);
      c.append(dot);
    });
    c.append(...labels);
    box.replaceChildren(c);
  });
})();
