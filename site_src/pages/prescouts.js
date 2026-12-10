(() => {
  const d = DATA.prescout;
  const teams = Object.keys(d.opponents).sort((a, b) => teamName(a).localeCompare(teamName(b)));
  // The game day in Chicago, so the page moves to the next opponent on its own between weekly updates.
  const today = new Intl.DateTimeFormat("en-CA", { timeZone: "America/Chicago", year: "numeric", month: "2-digit", day: "2-digit" }).format(new Date());
  const coming = (team) => list(d.opponents[team].upcoming).filter((g) => g.date >= today).sort((a, b) => a.date.localeCompare(b.date));
  const next = teams.map((team) => ({ team, game: coming(team)[0] })).filter((t) => t.game)
    .sort((a, b) => a.game.date.localeCompare(b.game.date))[0];
  const day = (date, long) => new Date(`${date}T12:00:00Z`).toLocaleDateString("en-US", { timeZone: "UTC", month: long ? "long" : "short", day: "numeric", weekday: long ? "long" : undefined });
  const nth = (n) => n + (n % 100 >= 11 && n % 100 <= 13 ? "th" : { 1: "st", 2: "nd", 3: "rd" }[n % 10] || "th");

  const pick = $("#pick");
  pick.append(...teams.map((t) => el("option", { value: t }, teamName(t) + (next && t === next.team ? " (next)" : ""))));
  pick.addEventListener("change", () => { location.hash = pick.value; });
  $("#print").addEventListener("click", () => print());
  $("#early").hidden = d.enough_games;

  function rink(target, shares, league, label) {
    // Half a rink seen from above, net at the top. 1 unit is 1 foot; x runs from the blue line (25) to the boards (100).
    const X = (y) => 42.5 + y, Y = (x) => 100 - x;
    const areas = ["net front", "slot", "outside", "point"];
    const spot = { "net front": [0, 80], slot: [0, 62], outside: [-32, 74], point: [0, 38] };
    const tone = (a) => {
      const gap = shares[a] - league[a];
      if (percent(shares[a], 0) === percent(league[a], 0)) return { class: "same" };
      return { class: gap >= 0 ? "more" : "less", "fill-opacity": Math.min(Math.abs(gap) / Math.max(league[a], 0.05), 0.5) * 1.5 };
    };
    const c = s("svg", { viewBox: "0 0 85 76", role: "img", class: "rink",
      "aria-label": `${label}: ${areas.map((a) => `${a} ${percent(shares[a], 0)}, league ${percent(league[a], 0)}`).join("; ")}` });
    const clip = `clip-${target.id}`;
    c.append(
      s("defs", {}, s("clipPath", { id: clip }, s("path", { d: "M0,76V28A28,28 0 0 1 28,0H57A28,28 0 0 1 85,28V76Z" }))),
      s("g", { "clip-path": `url(#${clip})` },
        s("rect", { x: 0, y: 0, width: 85, height: 76, class: "ice" }),
        s("path", { d: `M0,0H85V${Y(54)}H0Z M${X(-22)},${Y(89)}H${X(22)}V${Y(54)}H${X(-22)}Z`, "fill-rule": "evenodd", ...tone("outside") }),
        s("rect", { x: 0, y: Y(54), width: 85, height: 29, ...tone("point") }),
        s("path", { d: `M${X(-22)},${Y(89)}H${X(-10)}A10,10 0 0 0 ${X(10)},${Y(89)}H${X(22)}V${Y(54)}H${X(-22)}Z`, ...tone("slot") }),
        s("circle", { cx: X(0), cy: Y(89), r: 10, ...tone("net front") })),
      s("path", { d: "M0,76V28A28,28 0 0 1 28,0H57A28,28 0 0 1 85,28V76", class: "boards" }),
      s("line", { x1: 0, x2: 85, y1: 75.5, y2: 75.5, class: "blue-line" }),
      s("line", { x1: 4, x2: 81, y1: 11, y2: 11, class: "goal-line" }),
      s("rect", { x: X(-3), y: 8, width: 6, height: 3, class: "net" }),
      s("path", { d: `M${X(-22)},11V46H${X(22)}V11`, class: "edge" }), s("line", { x1: 0, x2: 85, y1: 46, y2: 46, class: "edge" }));
    areas.forEach((a) => {
      const [y, x] = spot[a];
      c.append(s("text", { x: X(y), y: Y(x), class: "share", "text-anchor": "middle" }, percent(shares[a], 0)),
        s("text", { x: X(y), y: Y(x) + 3.6, class: "league", "text-anchor": "middle" }, percent(league[a], 0)));
    });
    target.replaceChildren(c);
  }

  function table(target, columns, rows, options) {
    if (!rows.length) target.replaceChildren(el("p", { class: "hint" }, "Nothing to show yet."));
    else sortableTable(target, columns, rows, options);
  }

  function show(event) {
    // "Skip to content" also changes the address; it must not change the team.
    if (event && location.hash === "#main") return;
    const asked = location.hash.slice(1).toUpperCase();
    const team = teams.includes(asked) ? asked : next ? next.team : teams[0];
    const o = d.opponents[team], name = teamName(team), home = teamName(DATA.home);
    const games = coming(team), game = games[0];
    pick.value = team;
    document.title = `${name} | Pre-Scouts | NHL Analytics`;
    $("#none").hidden = Boolean(game);
    $("#when").hidden = !game;
    if (game) $("#when").textContent = `${day(game.date, true)}, ${game.home ? "in Chicago" : `at ${name}`}`;
    $("#title").textContent = !game ? name : game.home ? `${name} at ${home}` : `${home} at ${name}`;

    const ratings = d.enough_games ? list(o.rating) : [];
    $("#sides").replaceChildren(...[[DATA.home, home], [team, name]].map(([code, label]) => {
      const r = ratings.find((v) => v.team === code);
      return el("div", {}, el("b", {}, label), r
        ? [el("span", { class: "big" }, signed(r.net, 2)), el("span", {}, `5v5 rating, ${nth(r.rank)} of ${teams.length + 1}`),
          el("small", {}, `Offense ${signed(r.off, 2)}, defense ${signed(r.def, 2)}`)]
        : el("span", {}, "Not rated yet"));
    }));

    const keys = d.enough_games ? list(o.keys) : [];
    $("#keys").replaceChildren(...(keys.length ? keys.map((k, i) => el("li", {},
      el("b", { class: k.firm ? k.kind : null }, k.firm ? (k.kind === "strength" ? "Their strength" : "Their weak spot")
        : ["Their best area", "Their lowest area", "Also worth knowing"][i]), k.text))
      : [el("li", {}, "Not enough games yet to pick out strengths and weak spots.")]));

    table($("#expected"), [
      { key: "where", label: "Game in", sortBy: (r) => r.order },
      { key: "chicago", label: home, num: true, text: (r) => fmt(r.chicago, 2) },
      { key: "opponent", label: name, num: true, text: (r) => fmt(r.opponent, 2) },
    ], d.enough_games && o.expected && o.expected.home ? [{ where: home, order: 0, ...o.expected.home }, { where: name, order: 1, ...o.expected.away }] : [], { label: "Expected goals" });

    const units = { power_play: "Power play, created", penalty_kill: "Penalty kill, allowed" };
    table($("#special"), [
      { key: "stat", label: "Unit", text: (r) => units[r.stat], sortBy: (r) => r.stat === "power_play" ? 0 : 1 },
      { key: "value", label: "xG per 60", num: true, text: (r) => fmt(r.value, 1) },
      { key: "rank", label: "Rank", num: true, low: true, text: (r) => !d.enough_games || missing(r.rank) ? "–" : nth(r.rank) },
    ], list(o.special), { label: "Special teams" });

    const share = (k) => Object.fromEntries(list(o.areas).map((a) => [a.area, a[k]]));
    $("#for-title").textContent = `Chances ${name} creates`;
    $("#against-title").textContent = `Chances ${name} allows`;
    const drawn = list(o.areas).every((a) => !missing(a.for_share) && !missing(a.against_share));
    for (const [id, k] of [["#rink-for", "for_share"], ["#rink-against", "against_share"]]) {
      if (drawn) rink($(id), share(k), share("league_share"), k === "for_share" ? "Chances created" : "Chances allowed");
      else $(id).replaceChildren(el("p", { class: "hint" }, "Nothing to show yet."));
    }

    table($("#shooters"), [
      { key: "name", label: "Name" },
      { key: "sxg", label: "xG", num: true, text: (r) => fmt(r.sxg, 1) },
      { key: "goals", label: "Goals", num: true },
      { key: "attempts", label: "Attempts", num: true },
      { key: "area", label: "Shoots most from", text: (r) => capital(r.area || "–") },
    ], list(o.shooters), { sort: "sxg", down: true, label: "Shooters" });

    table($("#goalies"), [
      { key: "name", label: "Name" },
      { key: "starts", label: "Starts", num: true },
      { key: "sv", label: "Save %", num: true, text: (r) => percent(r.sv) },
      { key: "gsax", label: "GSAx", num: true, text: (r) => signed(r.gsax, 1) },
      { key: "shots", label: "Shots faced", num: true },
    ], list(o.goalies).map((g) => ({ ...g, sv: g.shots ? 1 - g.goals / g.shots : null })), { sort: "starts", down: true, label: "Goalies" });
    const recent = list(o.recent_starters);
    $("#starters").textContent = recent.length ? recent.length === 1 ? `Last start: ${recent[0]}.` : `Last ${recent.length} starts, newest first: ${recent.join(", ")}.` : "";

    const f = o.form || {};
    $("#form").textContent = f.games
      ? `${f.wins}-${f.games - f.wins - f.overtime_losses}-${f.overtime_losses} in ${f.games === 1 ? "one game" : `the last ${f.games} games`}, with ${percent(f.xg_share, 0)} of the expected goals at 5v5.`
      : "No games played yet.";
    const played = list(o.meetings).map((m) => {
      const won = m.chicago > m.opponent, extra = m.last_period === "REG" ? "" : ` (${m.last_period})`;
      return `${day(m.date)}, ${m.home ? "home" : "away"}: Chicago ${won ? "won" : "lost"} ${Math.max(m.chicago, m.opponent)}-${Math.min(m.chicago, m.opponent)}${extra}`;
    });
    $("#meetings").replaceChildren(...[...played, ...games.map((g) => `${day(g.date)}, ${g.home ? "home" : "away"}: to play`)].map((t) => el("li", {}, t)));
    if (!played.length && !games.length) $("#meetings").append(el("li", {}, "None to show right now."));
  }
  addEventListener("hashchange", show);
  show();
})();
