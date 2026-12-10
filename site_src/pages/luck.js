(() => {
  const d = DATA.luck;
  const groups = { shooting: "Team finishing, 5v5", goaltending: "Team goaltending, 5v5", skaters: "Skater finishing, even strength", goalies: "Goalies, even strength" };
  sortableTable($("#carry"), [
    { key: "group", label: "Gap", text: (r) => groups[r.group], sortBy: (r) => groups[r.group] },
    { key: "r", label: "Carry-over", num: true, text: (r) => fmt(r.r, 2) },
    { key: "k", label: "Attempts for half credit", num: true, low: true, text: (r) => fmt(r.k) },
  ], d.carryover.filter((r) => groups[r.group]), { sort: "r", down: true, label: "How much carries over" });

  if (!d.enough_games || !list(d.teams).length) {
    $("#early").hidden = false;
    $("#luck").hidden = true;
    return;
  }

  const min = d.scope.min_attempts;
  const plain = (key, label, digits, more) => ({ key, label, num: true, text: (r) => fmt(r[key], digits), ...more });
  const plus = (key, label, more) => ({ key, label, num: true, text: (r) => signed(r[key], 1), ...more });
  const views = {
    teams: {
      label: "Teams", rows: d.teams.map((t) => ({ ...t, lasting: t.lasting_for + t.lasting_against })),
      heading: "Teams: goals better or worse than expected",
      what: "At 5v5. Finishing is goals scored above expected. Goaltending is goals prevented compared with expected. The total adds the two.",
      name: { key: "team", label: "Team", text: (t) => teamName(t.team), sortBy: (t) => teamName(t.team) },
      more: [plus("diff_for", "Finishing"), plus("diff_against", "Goaltending")],
    },
    skaters: {
      label: "Skaters", rows: d.skaters, small: min.skater,
      heading: "Skaters: goals above or below expected",
      what: "At even strength.",
      more: [plain("goals", "Goals"), plain("sxg", "xG", 1), plain("attempts", "Attempts")],
    },
    goalies: {
      label: "Goalies", rows: d.goalies, small: min.goalie,
      heading: "Goalies: goals prevented compared with expected",
      what: "At even strength only. The Chicago Goalies page covers all situations, so its totals differ.",
      more: [plain("goals", "Goals allowed", 0, { low: true }), plain("sxg", "xG faced", 1), plain("attempts", "Attempts faced")],
    },
  };
  const player = { key: "name", label: "Name", text: (p) => el("span", {}, p.name, " ", el("small", {}, p.team)) };
  let view = "teams";
  let table;

  function rows() {
    const words = plainText($("#search").value).split(" ").filter(Boolean);
    return views[view].rows.filter((r) => {
      const text = plainText(`${r.name || ""} ${r.team} ${teamName(r.team)}`);
      return (!$("#chicago").checked || r.team === DATA.home)
        && (!r.small_sample || $("#small").checked)
        && words.every((w) => text.includes(w));
    });
  }
  function refresh() {
    const now = rows();
    table.update(now);
    const v = views[view];
    $("#count").textContent = now.length ? "" : `No ${v.label.toLowerCase()} match.`
      + (v.small && !$("#small").checked ? " Try including small samples." : "");
  }
  function show() {
    const v = views[view];
    $("#heading").textContent = v.heading;
    $("#what").textContent = v.what;
    $("#small-box").hidden = !v.small;
    if (v.small) $("#small-label").textContent = `Include small samples (under ${v.small} attempts)`;
    const reach = Math.max(...v.rows.map((r) => Math.max(up(r), -downTo(r))));
    table = sortableTable($("#table"), [
      v.name || player, plus("diff", "Total"),
      { key: "bar", label: "Gap in goals", text: (r) => bar(r, reach), sortBy: (r) => r.diff, num: true, class: "wide" },
      plus("lasting", "Likely to last"), ...v.more,
    ], rows(), { sort: "diff", down: order.value === "hot", limit: view === "teams" ? 32 : 20, mark: (r) => r.team === DATA.home, label: v.heading });
    refresh();
  }

  // Parts on the same side of zero stack; parts that disagree point opposite ways.
  const luckOf = (r) => r.diff - r.lasting;
  const up = (r) => Math.max(r.lasting, 0) + Math.max(luckOf(r), 0);
  const downTo = (r) => Math.min(r.lasting, 0) + Math.min(luckOf(r), 0);
  function bar(r, reach) {
    const w = innerWidth < 640 ? 110 : 190, h = 14, x = scale([-reach, reach], [0, w]);
    const lasting = [Math.min(0, r.lasting), Math.max(0, r.lasting)];
    const from = luckOf(r) > 0 ? lasting[1] : lasting[0];
    const luck = [Math.min(from, from + luckOf(r)), Math.max(from, from + luckOf(r))];
    const part = ([a, b], cls) => s("rect", { x: x(a), y: 1, width: Math.max(x(b) - x(a), 0), height: h - 2, class: cls });
    return s("svg", { width: w, height: h, viewBox: `0 0 ${w} ${h}`, role: "img", class: "split",
      "aria-label": `${signed(r.lasting)} likely to last, ${signed(luckOf(r))} likely luck` },
    part(luck, "luck"), part(lasting, "skill"), s("line", { x1: x(0), x2: x(0), y1: 0, y2: h, class: "axis" }));
  }

  const order = segmented($("#order"), [["hot", "Hottest first"], ["cold", "Coldest first"]], "hot", show);
  segmented($("#group"), Object.entries(views).map(([k, v]) => [k, v.label]), view, (k) => { view = k; show(); });
  $("#search").addEventListener("input", refresh);
  for (const id of ["#chicago", "#small"]) $(id).addEventListener("change", refresh);
  show();
})();
