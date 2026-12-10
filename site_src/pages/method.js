(() => {
  const x = DATA.xg_report, c = DATA.official_checks;
  $("#size").textContent = `Three full seasons, ${fmt(x.games)} games and ${fmt(x.shots)} unblocked shot attempts, plus this season so far.`;
  $(".check-season").textContent = seasonName(c.season);
  sortableTable($("#checks"), [
    { key: "check", label: "Total" },
    { key: "worst_pct", label: "Biggest gap for any team", num: true, low: true, text: (r) => r.worst_pct === 0 ? "None" : `${fmt(r.worst_pct, 2)}%` },
  ], list(c.checks), { sort: "worst_pct", label: "Comparison with NHL totals" });

  const names = { "every shot the same": "Same chance for every shot", logistic: "Logistic regression", xgboost: "Gradient-boosted trees" };
  const rows = list(x.metrics).filter((m) => m.shots === "goalie in net");
  const best = rows.find((m) => m.model === x.chosen);
  $("#test-text").textContent = `I built two versions on two seasons, then tested them on ${fmt(x.test_shots)} shots from ${seasonName(x.test_season)} that they had never seen. `
    + `The site uses the ${names[x.chosen].toLowerCase()}.`;
  sortableTable($("#models"), [
    { key: "model", label: "Model", text: (r) => names[r.model], sortBy: (r) => names[r.model] },
    { key: "log_loss", label: "Log loss", num: true, low: true, text: (r) => fmt(r.log_loss, 4) },
    { key: "auc", label: "AUC", num: true, text: (r) => fmt(r.auc, 3) },
    { key: "ratio", label: "xG per goal", num: true, text: (r) => fmt(r.ratio, 2), title: "1.00 means expected goals added up to exactly the goals scored" },
  ], rows, { sort: "log_loss", mark: (r) => r.model === x.chosen, label: "Model test" });

  const bins = list(x.calibration);
  const top = bins[bins.length - 1];
  const off = Math.round((best.ratio - 1) * 100);
  $("#calibration-text").textContent = `The most dangerous tenth of shots was expected to score ${percent(top.xg_rate)} of the time and scored ${percent(top.goal_rate)}. `
    + (off === 0 ? "Overall, expected goals matched actual goals."
      : `Overall, the model expected about ${Math.abs(off)}% too ${off > 0 ? "many" : "few"} goals that season, which the yearly scaling corrects.`);
  onResize($("#calibration"), (box, width) => {
    const w = Math.min(width, 560), height = Math.round(Math.max(280, w * 0.66)), m = { top: 24, right: 20, bottom: 44, left: 46 };
    const most = Math.ceil(Math.max(...bins.map((b) => Math.max(b.xg_rate, b.goal_rate))) * 20 + 0.2) / 20;
    const px = scale([0, most], [m.left, w - m.right]), py = scale([0, most], [height - m.bottom, m.top]);
    const g = svg(w, height, "Expected against actual goal rates in ten groups of shots");
    ticks([0, most], 0.05).forEach((v) => g.append(
      s("line", { x1: px(v), x2: px(v), y1: m.top, y2: height - m.bottom, class: v ? "grid" : "axis" }),
      s("line", { x1: m.left, x2: w - m.right, y1: py(v), y2: py(v), class: v ? "grid" : "axis" }),
      s("text", { x: px(v), y: height - m.bottom + 16, class: "tick", "text-anchor": "middle" }, percent(v, 0)),
      s("text", { x: m.left - 8, y: py(v) + 4, class: "tick", "text-anchor": "end" }, percent(v, 0))));
    g.append(s("line", { x1: px(0), y1: py(0), x2: px(most), y2: py(most), class: "axis" }),
      s("text", { x: w - m.right, y: height - 8, class: "label", "text-anchor": "end" }, "Expected to score →"),
      s("text", { x: 2, y: 14, class: "label" }, "↑ Did score"));
    bins.forEach((b) => {
      const dot = s("g", { class: "hit", tabindex: "0", role: "img", "aria-label": `Expected ${percent(b.xg_rate)}, scored ${percent(b.goal_rate)}` },
        s("circle", { cx: px(b.xg_rate), cy: py(b.goal_rate), r: 13, class: "target" }),
        s("circle", { cx: px(b.xg_rate), cy: py(b.goal_rate), r: 5, class: "dot main" }));
      tooltip(dot, [`${fmt(b.n)} shots`, `Expected ${percent(b.xg_rate)}`, `Scored ${percent(b.goal_rate)}`]);
      g.append(dot);
    });
    box.replaceChildren(g);
  });

  const details = { distance: "Distance", angle: "Angle", shot_type_f: "Shot type", skater_diff: "Skaters on ice", rebound: "Rebound",
    rush: "Quick move up ice", score_state: "Score", own_empty: "Own goalie pulled", is_home: "Home or away" };
  const used = list(x.importance), most = Math.max(...used.map((i) => i.loss_added));
  onResize($("#importance"), (box, width) => hbars(box, width, used.filter((i) => i.loss_added > 0).map((i) => {
    const share = i.loss_added / most * 100;
    return { name: details[i.feature] || i.feature, value: share, text: share < 1 ? "Under 1" : fmt(share) };
  }), "What the model leans on", { left: 150, row: 30 }));
})();
