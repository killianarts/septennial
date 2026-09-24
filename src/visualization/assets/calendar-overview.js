(function () {
  var data = JSON.parse(document.getElementById('calendar-overview-data').textContent);
  var NS = 'http://www.w3.org/2000/svg';
  var KINDS = ['seder', 'pair', 'festival', 'weekday'];
  var SLOTS = ['Tishri', 'Heshvan', 'Kislev', 'Tevet', 'Shevat', 'Adar · Adar I', 'Adar II',
               'Nisan', 'Iyyar', 'Sivan', 'Tammuz', 'Av', 'Elul'];
  var LABEL = 132, HEAD = 16;
  var stage = document.getElementById('stage');
  var zoom = document.getElementById('zoom'), zoomValue = document.getElementById('zoom-value');
  var chips = document.getElementById('cycles');
  var years = data.cycles.map(function (c) { return c.y; });
  data.cycles.forEach(function (c) {
    c.at = {};
    c.e.forEach(function (e) { c.at[e[0]] = e; });
  });
  var state = readHash();

  function readHash() {
    var h = new URLSearchParams(location.hash.slice(1));
    var shown = (h.get('cycles') || data.shown.join(',')).split(',').map(Number)
      .filter(function (y) { return years.indexOf(y) >= 0; });
    var z = parseInt(h.get('zoom'), 10);
    return { shown: shown, zoom: z >= 3 && z <= 24 ? z : 8,
             by: h.get('by') === 'year' ? 'year' : 'cycle' };
  }
  function writeHash() {
    history.replaceState(null, '', '#cycles=' + state.shown.join(',') + '&zoom=' + state.zoom +
                         '&by=' + state.by);
  }
  function svg(tag, attrs, parent) {
    var e = document.createElementNS(NS, tag);
    for (var k in attrs) e.setAttribute(k, attrs[k]);
    if (parent) parent.appendChild(e);
    return e;
  }
  function text(parent, x, y, cls, content, anchor) {
    var t = svg('text', { x: x, y: y, 'class': cls, 'text-anchor': anchor || 'start' }, parent);
    t.textContent = content;
    return t;
  }
  function el(tag, cls, content) {
    var e = document.createElement(tag);
    if (cls) e.className = cls;
    if (content != null) e.textContent = content;
    return e;
  }
  function describe(kind, what) {
    if (kind >= 2) {
      var table = kind === 3 ? data.weekdays : data.festivals;
      return what.split('|').map(function (name) {
        return name + (table[name] ? ': ' + table[name] : '') +
               (kind === 3 ? ' (weekday; no seder moved)' : '');
      }).join('\n');
    }
    return what.split(' ').map(function (n) { return 'Seder ' + n + ': ' + data.sedarim[n]; })
               .join('\n');
  }
  function geometry(c) {
    var gap = Math.max(6, Math.round(c * 0.8));
    return { c: c, gap: gap, month: 7 * c, width: LABEL + 13 * (7 * c + gap), height: 6 * c };
  }
  function header(g) {
    var root = svg('svg', { width: g.width, height: HEAD, 'aria-hidden': 'true' });
    SLOTS.forEach(function (name, slot) {
      var label = g.month < 60 && slot === 5 ? 'Adar' : name;
      if (g.month < 50) label = slot === 6 ? 'Ad.II' : label.slice(0, 3);
      text(root, LABEL + slot * (g.month + g.gap), 11, 'mname', label);
    });
    return root;
  }
  // One year of a cycle: thirteen month grids, Sunday to Shabbat.
  function row(cycle, year, g, title, sub) {
    var root = svg('svg', { width: g.width, height: g.height + 4, role: 'img',
                            'aria-label': title + ', ' + sub });
    text(root, 0, Math.min(14, g.height), 'rlabel', title);
    if (g.height >= 26) text(root, 0, 28, 'rsub', sub);
    var inset = g.c >= 6 ? 1 : 0.5;
    var slots = {};
    year.m.forEach(function (m) {
      var slot = m[0], first = m[2], x0 = LABEL + slot * (g.month + g.gap);
      slots[slot] = true;
      var lead = first % 7;
      for (var d = 0; d < m[3]; d++) {
        var day = first + d, i = lead + d, col = i % 7, r = Math.floor(i / 7);
        var e = cycle.at[day];
        var cls = 'd' + (col === 6 ? ' sat' : '');
        if (e) {
          cls += ' ' + KINDS[e[1]];
          if (e[1] < 2) cls += e[2].split(' ').map(function (n) { return ' n' + n; }).join('');
        }
        var sw = e && e[1] === 3 ? Math.max(1, g.c / 6) : 0;
        var rect = svg('rect', { x: x0 + col * g.c + sw / 2, y: r * g.c + sw / 2,
                                 width: Math.max(0.5, g.c - inset - sw),
                                 height: Math.max(0.5, g.c - inset - sw),
                                 'class': cls, 'data-day': day, 'data-y': cycle.y }, root);
        if (sw) rect.setAttribute('stroke-width', sw);
        var t = svg('title', {}, rect);
        t.textContent = e ? e[3] + '\n' + describe(e[1], e[2])
                          : (d + 1) + ' ' + m[1] + ' ' + year.y;
        if (e && e[1] < 2 && g.c >= 16) {
          var nums = e[2].split(' ');
          var label = nums.length > 1 ? nums[0] + '+' : nums[0];
          var size = Math.min(g.c * 0.42, (g.c - 2) / (label.length * 0.6));
          text(root, x0 + col * g.c + (g.c - inset) / 2, r * g.c + g.c / 2 + size * 0.36,
               'd-text', label, 'middle').setAttribute('font-size', size.toFixed(1));
        }
      }
    });
    if (!slots[6] && g.c >= 8)
      text(root, LABEL + 6 * (g.month + g.gap) + g.month / 2, g.height / 2, 'none', 'no Adar II', 'middle');
    return root;
  }
  function cycleTitle(cycle) {
    var h = el('h2');
    var name = cycle.y + '–' + (cycle.y + 6);
    if (cycle.page) {
      var a = el('a', null, name);
      a.href = cycle.page;
      h.appendChild(a);
    } else h.appendChild(document.createTextNode(name));
    h.appendChild(el('small', null, cycle.src === 'author' ? 'the author\u2019s chart'
                                                           : 'generated by the chart builder'));
    return h;
  }

  function draw() {
    stage.textContent = '';
    zoom.value = state.zoom;
    zoomValue.textContent = state.zoom + ' px a day';
    document.querySelectorAll('[data-by]').forEach(function (b) {
      b.setAttribute('aria-pressed', b.dataset.by === state.by);
    });
    var shown = years.filter(function (y) { return state.shown.indexOf(y) >= 0; })
                     .map(function (y) { return data.cycles[years.indexOf(y)]; });
    var g = geometry(state.zoom);
    if (!shown.length) stage.appendChild(el('p', 'empty', 'Choose one or more cycles above.'));
    if (state.by === 'cycle') {
      shown.forEach(function (cycle) {
        var group = el('section', 'group');
        group.appendChild(cycleTitle(cycle));
        group.appendChild(header(g));
        cycle.years.forEach(function (year, k) {
          var shemittah = year.label.indexOf('(shemittah)') >= 0;
          group.appendChild(row(cycle, year, g, year.y + (shemittah ? ' · shemittah' : ''),
                                year.label.replace(' (shemittah)', '')));
        });
        stage.appendChild(group);
      });
    } else if (shown.length) {
      for (var k = 0; k < 7; k++) {
        var group = el('section', 'group');
        var h = el('h2', null, 'Year ' + (k + 1) + ' of the cycle');
        if (k === 6) h.appendChild(el('small', null, 'shemittah'));
        group.appendChild(h);
        group.appendChild(header(g));
        shown.forEach(function (cycle) {
          var year = cycle.years[k];
          group.appendChild(row(cycle, year, g, String(year.y),
                                cycle.y + '–' + (cycle.y + 6) +
                                (cycle.src === 'author' ? ' · author' : '')));
        });
        stage.appendChild(group);
      }
    }
    Array.prototype.forEach.call(chips.children, function (chip) {
      chip.setAttribute('aria-pressed', state.shown.indexOf(+chip.dataset.year) >= 0);
    });
    writeHash();
  }

  years.forEach(function (y) {
    var chip = document.createElement('button');
    chip.type = 'button';
    chip.className = 'chip' + (data.cycles[years.indexOf(y)].src === 'author' ? ' author' : '');
    chip.dataset.year = y;
    chip.textContent = y + '–' + (y + 6);
    chip.addEventListener('click', function () {
      var i = state.shown.indexOf(y);
      if (i >= 0) state.shown.splice(i, 1); else state.shown.push(y);
      draw();
    });
    chips.appendChild(chip);
  });
  document.getElementById('show-all').addEventListener('click', function () {
    state.shown = years.slice(); draw();
  });
  document.getElementById('show-none').addEventListener('click', function () {
    state.shown = []; draw();
  });
  document.querySelectorAll('[data-by]').forEach(function (b) {
    b.addEventListener('click', function () { state.by = b.dataset.by; draw(); });
  });
  zoom.addEventListener('input', function () { state.zoom = +zoom.value; draw(); });
  document.getElementById('fit').addEventListener('click', function () {
    var room = stage.clientWidth - 32 - LABEL;
    // 13 months of 7 days, and the gaps between them, across the window.
    var c = 24;
    while (c > 3 && 13 * (7 * c + Math.max(6, Math.round(c * 0.8))) > room) c--;
    state.zoom = c;
    draw();
  });

  // Hovering a seder lights it in every cycle shown; clicking a day opens
  // it in that cycle's calendar.
  stage.addEventListener('mouseover', function (e) {
    var names = e.target.classList && e.target.classList.contains('d')
      ? Array.prototype.filter.call(e.target.classList, function (c) { return /^n\d+$/.test(c); })
      : [];
    stage.querySelectorAll('.hot').forEach(function (x) { x.classList.remove('hot'); });
    stage.classList.toggle('focus', names.length > 0);
    names.forEach(function (n) {
      stage.querySelectorAll('.' + n).forEach(function (x) { x.classList.add('hot'); });
    });
  });
  stage.addEventListener('mouseleave', function () {
    stage.classList.remove('focus');
    stage.querySelectorAll('.hot').forEach(function (x) { x.classList.remove('hot'); });
  });
  stage.addEventListener('click', function (e) {
    var day = e.target.dataset && e.target.dataset.day;
    if (!day) return;
    var cycle = data.cycles[years.indexOf(+e.target.dataset.y)];
    if (cycle.page) location.href = cycle.page + '#d' + day;
  });
  draw();
})();
