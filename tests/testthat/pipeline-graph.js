// For test-pipeline-page.R, which runs this in the script of the page. `page`
// has the functions and sizes of that script.

// The parts of a line, and the room each takes: level, or a turn.
function parts(path) {
  var words = path.match(/[MHC]|-?[0-9.]+/g), x = 0, y = 0, out = [];
  function next() { return Number(words.shift()); }
  while (words.length) {
    var kind = words.shift();
    if (kind === 'M') { x = next(); y = next(); continue; }
    var xs = [x], from = [x, y];
    if (kind === 'H') { x = next(); }
    if (kind === 'C') { xs.push(next()); next(); xs.push(next()); next(); x = next(); y = next(); }
    xs.push(x);
    out.push({ level: kind === 'H', left: Math.min.apply(null, xs), right: Math.max.apply(null, xs), from: from, to: [x, y] });
  }
  return out;
}

// What is wrong with the way a graph is drawn, in words.
function faults(page, g) {
  var out = [], wide = page.BOXW;
  function middle(b, step) { return b.y + (b.type === 'file' ? b.h / 2 : page.HEAD + (b.steps.indexOf(step) + 0.5) * page.ROW); }
  var columns = {};
  g.boxes.forEach(function (b) { (columns[b.x] = columns[b.x] || []).push(b); });
  Object.keys(columns).map(Number).sort(function (a, b) { return a - b; }).forEach(function (x, k) {
    if (x !== 30 + k * (wide + page.COLGAP)) out.push('a column is left empty before ' + x);
    columns[x].sort(function (a, b) { return a.y - b.y; }).forEach(function (b, i, all) {
      if (i && b.y - all[i - 1].y - all[i - 1].h < 20) out.push(all[i - 1].id + ' is too near to ' + b.id);
    });
  });
  var levels = {};
  g.edges.forEach(function (e) {
    var a = g.byId[e.from], b = g.byId[e.to], line = parts(page.linePath(e)), name = 'the line from ' + a.id + ' to ' + b.id;
    var start = line[0].from, end = line[line.length - 1].to;
    if (start[0] !== a.x + a.w || start[1] !== middle(a, e.out)) out.push(name + ' starts in the wrong place');
    if (end[0] !== b.x || end[1] !== middle(b, e.step)) out.push(name + ' ends in the wrong place');
    line.forEach(function (p) {
      if (p.level) (levels[p.left] = levels[p.left] || []).push({ y: p.to[1], from: a.id + ' at ' + e.out });
      g.boxes.forEach(function (box) {
        // A line may turn only between two columns, and has to be clear of the
        // boxes in a column that it passes.
        if (p.right <= box.x || p.left >= box.x + (p.level ? box.w : wide)) return;
        if (!p.level) out.push(name + ' turns in the column of ' + box.id);
        else if (p.to[1] > box.y - 10 && p.to[1] < box.y + box.h + 10) out.push(name + ' runs into ' + box.id);
      });
    });
  });
  // Two links run on one line only if they leave from the same step.
  Object.keys(levels).forEach(function (x) {
    levels[x].forEach(function (p, i) {
      levels[x].slice(i + 1).forEach(function (q) {
        if (p.from !== q.from && Math.abs(p.y - q.y) < 10) out.push('the lines from ' + p.from + ' and ' + q.from + ' run together');
      });
    });
  });
  return out;
}

// How many times two lines cross.
function crossings(page, g) {
  var turns = {}, n = 0;
  g.edges.forEach(function (e) {
    parts(page.linePath(e)).forEach(function (p) {
      if (p.level || p.from[0] === p.to[0]) return;
      var ends = [p.from, p.to].sort(function (a, b) { return a[0] - b[0]; }), gap = turns[p.left] = turns[p.left] || {};
      gap[ends] = [ends[0][1], ends[1][1]];
    });
  });
  Object.keys(turns).forEach(function (x) {
    var gap = Object.keys(turns[x]).map(function (k) { return turns[x][k]; });
    gap.forEach(function (a, i) { gap.slice(i + 1).forEach(function (b) { if ((a[0] - b[0]) * (a[1] - b[1]) < 0) n++; }); });
  });
  return n;
}

// A graph of tables and files with random links, some of which make circles.
// The same number gives the same graph everywhere.
function randomGraph(page, seed) {
  var g = { boxes: [], edges: [], byId: {} };
  function draw(n) { seed = seed * 16807 % 2147483647; return seed % n; }
  function step(b) { return b.steps.length ? b.steps[draw(b.steps.length)] : null; }
  function link(a, b) { g.edges.push({ from: a.id, out: step(a), to: b.id, step: step(b), kind: ['flow', 'flow', 'side', 'ref'][draw(4)] }); }
  for (var k = 0, n = 2 + draw(40), near = 1 + draw(12); k < n; k++) {
    var file = draw(5) === 0, steps = [];
    for (var j = file ? 0 : 1 + draw(draw(5) ? 4 : 12); j > 0; j--) steps.push(k + '.' + j);
    var b = {
      id: 'b' + k, type: file ? 'file' : 'table', steps: steps, since: k,
      w: file ? page.BOXW - 40 : page.BOXW, h: file ? page.FILEH : page.HEAD + steps.length * page.ROW
    };
    g.boxes.push(b); g.byId[b.id] = b;
    for (var l = k ? draw(4) : 0; l > 0; l--) {
      link(g.boxes[draw(4) ? Math.max(0, k - 1 - draw(near)) : draw(k)], b);
      if (draw(20) === 0) link(b, g.boxes[draw(k + 1)]);
    }
  }
  page.layout(g.boxes, g.edges, g.byId);
  page.use(g);
  return g;
}
