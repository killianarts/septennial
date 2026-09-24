(function () {
  // Open every reading for the seder card clicked, from the JSON above.
  var data = JSON.parse(document.getElementById('seder-readings').textContent);
  var fields = JSON.parse(document.getElementById('reading-fields').textContent);
  var festivals = JSON.parse(document.getElementById('festival-readings').textContent);
  var weekdays = JSON.parse(document.getElementById('weekday-readings').textContent);
  var dialog = document.getElementById('readings');
  var title = dialog.querySelector('h2'), when = dialog.querySelector('header p');
  var body = dialog.querySelector('.body');
  function el(tag, cls, text) {
    var e = document.createElement(tag);
    if (cls) e.className = cls;
    if (text != null) e.textContent = text;
    return e;
  }
  function outline(summary) {
    var list = el('ul');
    summary.split('·').forEach(function (part) {
      var pieces = part.trim().split(/\s+o\s+(?=[A-Z])/);
      if (!pieces[0]) return;
      var item = el('li', null, pieces[0]);
      if (pieces.length > 1) {
        var sub = el('ul');
        pieces.slice(1).forEach(function (p) { sub.appendChild(el('li', null, p)); });
        item.appendChild(sub);
      }
      list.appendChild(item);
    });
    return list;
  }
  function describe(li) {
    var tags = Array.prototype.map.call(li.querySelectorAll('.tags span'),
                                        function (t) { return t.textContent; });
    when.textContent = [li.dataset.date].concat(tags).join(' · ');
    body.textContent = '';
  }
  function term(dl, label, value) {
    if (!value || (Array.isArray(value) && !value.length)) return;
    dl.appendChild(el('dt', null, label));
    var dd = el('dd');
    (Array.isArray(value) ? value : [value]).forEach(function (line) {
      dd.appendChild(el('div', null, line));
    });
    dl.appendChild(dd);
  }
  function openFestivals(li, names, table, cls) {
    title.textContent = names.join(' · ');
    describe(li);
    names.forEach(function (name) {
      var section = el('section');
      var head = el('h3');
      head.appendChild(el('span', cls, name));
      section.appendChild(head);
      if (cls !== 'fest')
        section.appendChild(el('p', 'occasion', 'A weekday reading: the seder is still read on Shabbat.'));
      (table[name] || []).forEach(function (entry) {
        section.appendChild(el('p', 'occasion', 'Lectionary: ' + entry.occasion));
        var dl = el('dl');
        term(dl, 'Torah', entry.torah);
        term(dl, 'Maftir', entry.maftir);
        term(dl, 'Psalms', entry.psalms);
        term(dl, 'Haftarah', entry.haftarah);
        section.appendChild(dl);
        if (entry.aliyot.length) {
          section.appendChild(el('h4', null, 'Aliyot'));
          var list = el('ol');
          entry.aliyot.forEach(function (a) { list.appendChild(el('li', null, a)); });
          section.appendChild(list);
        }
      });
      body.appendChild(section);
    });
    dialog.showModal();
    dialog.scrollTop = 0;
  }
  function open(li) {
    if (li.dataset.weekday && document.body.classList.contains('no-weekdays')) return;
    if (li.dataset.festivals)
      return openFestivals(li, li.dataset.festivals.split('|'), festivals, 'fest');
    if (li.dataset.weekday)
      return openFestivals(li, li.dataset.weekday.split('|'), weekdays, 'fest weekday');
    var numbers = li.dataset.sedarim.split(' ');
    title.textContent = numbers.length > 1
      ? 'Sedarim ' + numbers.join(' and ') + ', read together'
      : 'Seder ' + numbers[0];
    var tags = Array.prototype.map.call(li.querySelectorAll('.tags span'),
                                        function (t) { return t.textContent; });
    when.textContent = [li.dataset.date].concat(tags).join(' · ');
    body.textContent = '';
    numbers.forEach(function (n) {
      var seder = data[n], section = el('section');
      var head = el('h3');
      head.appendChild(el('span', 'num', 'Seder ' + n));
      var he = el('span', 'he', seder.title);
      he.dir = 'rtl'; he.lang = 'he';
      head.appendChild(he);
      section.appendChild(head);
      var dl = el('dl');
      fields.forEach(function (field) {
        var value = seder[field[0]];
        if (!value) return;
        var dt = el('dt'); dt.innerHTML = field[1];
        dl.appendChild(dt);
        dl.appendChild(el('dd', null, value));
      });
      section.appendChild(dl);
      if (seder.summary) {
        section.appendChild(el('h4', null, 'Outline'));
        section.appendChild(outline(seder.summary));
      }
      body.appendChild(section);
    });
    dialog.showModal();
    dialog.scrollTop = 0;
  }
  document.querySelectorAll('.entry .card[role=button], .day[role=button]').forEach(function (card) {
    var li = card.closest('.entry') || card;
    card.addEventListener('click', function () { open(li); });
    card.addEventListener('keydown', function (e) {
      if (e.key === 'Enter' || e.key === ' ') { e.preventDefault(); open(li); }
    });
  });
  dialog.querySelector('.close').addEventListener('click', function () { dialog.close(); });
  // A click on the backdrop lands on the dialog itself, outside its box.
  dialog.addEventListener('click', function (e) {
    var r = dialog.getBoundingClientRect();
    if (e.clientX < r.left || e.clientX > r.right || e.clientY < r.top || e.clientY > r.bottom)
      dialog.close();
  });
})();
