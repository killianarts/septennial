(function () {
  // Show or hide the weekday festivals, and remember the choice.
  var box = document.getElementById('show-weekdays');
  function apply() {
    document.body.classList.toggle('no-weekdays', !box.checked);
    // The two-rounds curves follow the cards, so redraw them.
    window.dispatchEvent(new Event('resize'));
  }
  try { if (localStorage.getItem('show-weekdays') === 'no') box.checked = false; } catch (e) {}
  box.addEventListener('change', function () {
    try { localStorage.setItem('show-weekdays', box.checked ? 'yes' : 'no'); } catch (e) {}
    apply();
  });
  apply();
})();
