(function () {
  // Join each seder's reading in round 1 to its reading in round 2.
  var main = document.querySelector('main.rounds');
  var svg = document.getElementById('links');
  var NS = 'http://www.w3.org/2000/svg';
  var DOT_Y = 17;  // .entry::before is 12px tall, 11px from the top.
  var at = [{}, {}];
  main.querySelectorAll('.cell .entry[data-sedarim]').forEach(function (li) {
    var round = li.closest('.cell').classList.contains('r1') ? 0 : 1;
    li.dataset.sedarim.split(' ').forEach(function (n) { at[round][n] = li; });
  });
  var links = [], seen = {};
  Object.keys(at[0]).forEach(function (n) {
    var a = at[0][n], b = at[1][n];
    if (!b || seen[a.id + b.id]) return;
    seen[a.id + b.id] = true;
    links.push([a, b]);
  });
  function draw() {
    while (svg.firstChild) svg.removeChild(svg.firstChild);
    if (getComputedStyle(svg).display === 'none') return;
    var box = main.getBoundingClientRect();
    var dot = parseFloat(getComputedStyle(main).getPropertyValue('--dot')) || 18;
    svg.setAttribute('width', box.width);
    svg.setAttribute('height', main.scrollHeight);
    links.forEach(function (link) {
      var ra = link[0].getBoundingClientRect(), rb = link[1].getBoundingClientRect();
      var x1 = ra.right - box.left - dot / 2, y1 = ra.top - box.top + DOT_Y;
      var x2 = rb.left - box.left + dot / 2, y2 = rb.top - box.top + DOT_Y;
      var mx = (x1 + x2) / 2;
      var path = document.createElementNS(NS, 'path');
      path.setAttribute('d', 'M' + x1 + ',' + y1 + ' C' + mx + ',' + y1 + ' ' +
                        mx + ',' + y2 + ' ' + x2 + ',' + y2);
      path.dataset.a = link[0].id;
      path.dataset.b = link[1].id;
      svg.appendChild(path);
    });
  }
  function light(id, on) {
    svg.querySelectorAll('path[data-a=' + id + '], path[data-b=' + id + ']')
       .forEach(function (path) { path.classList.toggle('hot', on); });
  }
  main.querySelectorAll('.cell .entry').forEach(function (li) {
    li.addEventListener('mouseenter', function () { light(li.id, true); });
    li.addEventListener('mouseleave', function () { light(li.id, false); });
  });
  var timer;
  window.addEventListener('resize', function () {
    clearTimeout(timer);
    timer = setTimeout(draw, 100);
  });
  if (document.fonts) document.fonts.ready.then(draw);
  draw();
})();
