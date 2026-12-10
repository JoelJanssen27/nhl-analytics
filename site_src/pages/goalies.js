(() => {
  const d = DATA.goalies;
  const min = d.scope.min_ranked_shots;
  const day = (date) => new Date(`${date}T12:00:00Z`).toLocaleDateString("en-US", { timeZone: "UTC", month: "short", day: "numeric" });
  const nth = (n) => n + (n % 100 >= 11 && n % 100 <= 13 ? "th" : { 1: "st", 2: "nd", 3: "rd" }[n % 10] || "th");
  const save = (n) => missing(n) ? "–" : n >= 0.9995 ? "1.000" : fmt(n, 3).replace(/^0/, "");
  const league = list(d.league);
  $("#early").hidden = d.enough_games;

  function stat(label, value, note) {
    return el("div", { class: "stat" }, el("span", {}, label), el("b", {}, value), note ? el("small", {}, note) : null);
  }

  function running(target, g) {
    const games = list(g.games);
    onResize(target, (box, width) => {
      const height = 210, m = { top: 14, right: 46, bottom: 26, left: 40 };
      const values = [0, ...games.map((r) => r.running)];
      const low = Math.floor(Math.min(...values) / 2) * 2, high = Math.max(Math.ceil(Math.max(...values) / 2) * 2, low + 2);
      const x = scale([0, games.length], [m.left, width - m.right]), y = scale([low, high], [height - m.bottom, m.top]);
      const c = svg(width, height, `Running goals saved above expected for ${g.name}`);
      ticks([low, high], high - low > 10 ? 4 : 2).forEach((v) => c.append(
        s("line", { x1: m.left, x2: width - m.right, y1: y(v), y2: y(v), class: v === 0 ? "axis" : "grid" }),
        s("text", { x: m.left - 8, y: y(v) + 4, class: "tick", "text-anchor": "end" }, v === 0 ? "0" : signed(v, 0))));
      c.append(s("path", { d: values.map((v, i) => `${i ? "L" : "M"}${x(i)},${y(v)}`).join(""), class: "line" }),
        s("text", { x: x(1), y: height - 6, class: "tick", "text-anchor": "start" }, day(games[0].date)),
        s("text", { x: width - m.right, y: height - 6, class: "tick", "text-anchor": "end" }, day(games[games.length - 1].date)));
      const slot = Math.max((width - m.left - m.right) / games.length, 4);
      games.forEach((r, i) => {
        const last = i === games.length - 1;
        const dot = s("g", { class: "hit", tabindex: "0", role: "img", "aria-label": `${day(r.date)} against ${teamName(r.opponent)}: ${signed(r.gsax, 1)}, running ${signed(r.running, 1)}` },
          s("rect", { x: x(i + 1) - slot / 2, y: m.top, width: slot, height: height - m.top - m.bottom, class: "target" }),
          s("circle", { cx: x(i + 1), cy: y(r.running), r: last || games.length < 12 ? 5 : 3.5, class: "dot main" }));
        tooltip(dot, [`${day(r.date)}, ${teamName(r.opponent)}`, `${r.shots} shots, ${r.goals} goals allowed`, `This game ${signed(r.gsax, 1)}`, `Running total ${signed(r.running, 1)}`]);
        c.append(dot);
      });
      c.append(s("text", { x: x(games.length) + 10, y: y(values[values.length - 1]) + 5, class: "value" }, signed(values[values.length - 1], 1)));
      box.replaceChildren(c);
    });
  }

  const splits = [
    { key: "situation", label: "Situation", sortBy: (r) => r.order },
    { key: "shots", label: "Shots", num: true, text: (r) => fmt(r.shots) },
    { key: "sv", label: "Save %", num: true, text: (r) => save(r.sv) },
    { key: "xsv", label: "Expected", num: true, text: (r) => save(r.xsv), title: "The save percentage an average goalie would have on the same shots" },
    { key: "gsax", label: "GSAx", num: true, text: (r) => signed(r.gsax, 1) },
  ];
  const order = (rows) => list(rows).filter((r) => r.shots > 0).map((r, i) => ({ ...r, order: i }));

  function card(g) {
    const all = list(g.situations).find((r) => r.situation === "All");
    const rebounds = list(g.rebounds)[0];
    const chart = el("div", { class: "chart" }), where = el("div"), situations = el("div"), log = el("div"), before = el("div");
    const last = order(g.last_season);
    const node = el("section", { class: "card goalie" },
      el("h2", {}, g.name, " ", g.small_sample ? el("span", { class: "tag" }, `Small sample: under ${min} shots`) : null),
      el("p", { class: "hint" }, `${g.wins}-${g.losses}-${g.overtime_losses} in ${g.gp} ${g.gp === 1 ? "game" : "games"}, ${g.starts} started`),
      el("div", { class: "stats" },
        stat("Save %", save(all.sv), `Expected ${save(all.xsv)}`),
        stat("GSAx", signed(all.gsax, 1), g.rank ? `${nth(g.rank)} of ${league.length} goalies` : "Not ranked yet"),
        stat("GSAx per 60 min", signed(g.gsax60, 2), `${fmt(all.shots)} shots faced`),
        rebounds ? stat("Rebounds per save", percent(rebounds.rate), `League ${percent(d.league_rebound_rate)}`) : null),
      el("h3", {}, "Running GSAx by game"), chart,
      el("div", { class: "two" },
        el("div", {}, el("h3", {}, "By situation"), situations),
        el("div", {}, el("h3", {}, "By where the shot came from"), where)),
      el("details", {}, el("summary", {}, "Game log"), log),
      last.length ? el("details", {}, el("summary", {}, "Last season"), before) : null);
    running(chart, g);
    sortableTable(situations, splits, order(g.situations), { sort: "situation", label: `${g.name} by situation` });
    if (last.length) sortableTable(before, splits, last, { sort: "situation", label: `${g.name} last season` });
    sortableTable(where, [
      { key: "area", label: "Area", text: (r) => capital(r.area), sortBy: (r) => r.order },
      { key: "attempts", label: "Attempts", num: true, title: "Goals, saves and misses" },
      { key: "goals", label: "Goals", num: true },
      { key: "sxg", label: "Expected", num: true, text: (r) => fmt(r.sxg, 1) },
      { key: "gsax", label: "GSAx", num: true, text: (r) => signed(r.gsax, 1) },
    ], list(g.areas).map((r, i) => ({ ...r, order: i })), { sort: "area", label: `${g.name} by area` });
    const results = { W: "Win", L: "Loss", O: "OT loss" };
    sortableTable(log, [
      { key: "date", label: "Date", text: (r) => day(r.date) },
      { key: "opponent", label: "Opponent", text: (r) => teamName(r.opponent), sortBy: (r) => teamName(r.opponent) },
      { key: "decision", label: "Result", text: (r) => results[r.decision] || "No decision", sortBy: (r) => results[r.decision] || "No decision" },
      { key: "started", label: "Started", text: (r) => r.started ? "Yes" : "No", sortBy: (r) => r.started ? 0 : 1 },
      { key: "minutes", label: "Minutes", num: true, text: (r) => fmt(r.minutes) },
      { key: "shots", label: "Shots", num: true },
      { key: "goals", label: "Goals", num: true },
      { key: "gsax", label: "GSAx", num: true, text: (r) => signed(r.gsax, 1) },
    ], list(g.games), { sort: "date", down: true, limit: 15, label: `${g.name} game log` });
    return node;
  }

  const goalies = list(d.goalies).filter((g) => list(g.games).length).sort((a, b) => b.starts - a.starts);
  $("#none").hidden = goalies.length > 0;
  $("#cards").append(...goalies.map(card));

  $("#league-note").textContent = league.length
    ? `Goalies who have faced at least ${min} shots on goal, in all situations.`
    : `No goalie has faced ${min} shots on goal yet. This table fills in as the season goes.`;
  if (league.length) sortableTable($("#league"), [
    { key: "name", label: "Goalie", text: (r) => el("span", {}, r.name, " ", el("small", {}, r.team)) },
    { key: "rank", label: "Rank", num: true, low: true },
    { key: "gsax", label: "GSAx", num: true, text: (r) => signed(r.gsax, 1) },
    { key: "sv", label: "Save %", num: true, text: (r) => save(r.sv) },
    { key: "xsv", label: "Expected", num: true, text: (r) => save(r.xsv) },
    { key: "shots", label: "Shots", num: true, text: (r) => fmt(r.shots) },
  ], league, { sort: "rank", limit: 15, mark: (r) => r.team === DATA.home, label: "League goalies" });
})();
