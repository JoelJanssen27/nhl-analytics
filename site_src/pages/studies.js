(() => {
  const w = DATA.wins, t = DATA.trust;
  onResize($("#wins"), (box, width) => hbars(box, width, w.headline.effects.map((e) => ({
    name: width < 520 ? short(e.label) : e.label, value: e.effect * 100, text: signed(e.effect * 100, 1),
    tip: [e.label, `${signed(e.effect * 100, 1)} points of win chance`],
  })), "Change in win chance by stat", { left: width < 520 ? 132 : 270, row: 32 }));
  function short(label) {
    return { "5v5 expected-goal share": "5v5 xG share", "5v5 shots-on-goal share": "5v5 shot share", "Penalties drawn minus taken": "Penalty margin",
      "Power play expected goals": "Power play xG", "Penalty kill expected goals allowed": "Penalty kill xG" }[label] || label;
  }
  $("#wins-test").textContent = `Tested on ${fmt(w.headline.games)} games from ${seasonName(w.test_season)} that played no part in building it, `
    + `the model named the winner ${percent(w.headline.accuracy, 0)} of the time. Always picking the home team was right ${percent(w.headline.home_accuracy, 0)} of the time.`;
  $("#circular").textContent = `With them, the model names ${percent(w.with_finishing.accuracy, 0)} of winners. That sounds better, but it's circular: expected goals plus finishing plus goaltending is almost the final score itself. `
    + "The version above leaves them out, so it describes how a game was played and not just how it ended.";

  const rank = { trust: 0, careful: 1, noise: 2 };
  const range = (low, high) => `Likely between ${fmt(low, 2)} and ${fmt(high, 2)}`;
  sortableTable($("#trust"), [
    { key: "label", label: "Stat" },
    { key: "verdict", label: "Verdict", text: (r) => el("span", { class: `tag ${r.verdict}` }, capital(r.verdict)), sortBy: (r) => rank[r.verdict] * 10 - r.split_half },
    { key: "split_half", label: "Repeats", num: true, text: (r) => el("span", { title: range(r.split_low, r.split_high) }, two(r.split_half)) },
    { key: "next_half_points", label: "Later points", num: true, text: (r) => el("span", { title: range(r.points_low, r.points_high) }, two(r.next_half_points)) },
  ], list(t.stats), { sort: "verdict", label: "Which stats to trust" });
  function two(n) { return (n < 0 ? "−" : "") + fmt(Math.abs(n), 2); }

  const names = { hits: "Hits", takeaways: "Takeaways", giveaways: "Giveaways", blocks: "Blocked shots", shots: "Shots on goal" };
  const order = Object.keys(names);
  const rinks = list(t.rinks).filter((r) => names[r.stat]);
  sortableTable($("#rinks"), [
    { key: "stat", label: "Stat", text: (r) => names[r.stat], sortBy: (r) => order.indexOf(r.stat) * 10 + list(t.seasons).indexOf(r.season) },
    { key: "season", label: "Season", text: (r) => seasonName(r.season) },
    { key: "rink_gap", label: "Average gap", num: true, text: (r) => percent(r.rink_gap, 0) },
    { key: "chance_gap", label: "Expected by chance", num: true, text: (r) => percent(r.chance_gap, 0) },
    { key: "above_chance", label: "More than chance?", text: (r) => r.above_chance ? "Yes" : "No", sortBy: (r) => r.above_chance ? 0 : 1 },
  ], rinks, { sort: "stat", mark: (r) => r.above_chance, label: "Rink differences" });
  const latest = list(t.seasons).slice(-1)[0];
  const widest = [...rinks].sort((a, b) => b.rink_gap - a.rink_gap)[0];
  const still = rinks.filter((r) => r.season === latest && r.above_chance).map((r) => names[r.stat].toLowerCase());
  $("#rinks-note").textContent = `The widest gap was ${names[widest.stat].toLowerCase()} in ${seasonName(widest.season)}, at ${percent(widest.rink_gap, 0)}. `
    + (still.length ? `In ${seasonName(latest)}, only ${still.join(" and ")} still stood out, and the gap was small.` : `By ${seasonName(latest)}, nothing stood out from chance.`);
})();
