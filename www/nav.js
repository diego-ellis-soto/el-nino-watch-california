// nav.js - from a summary to the evidence behind it, and back again.
//   data-go="route" data-arg="id"   a link to another part of the app. R/nav.R says where it leads and which filters it needs
//   data-open="cluster-1"           opens the panel with the details of a cluster or a sighting
(function () {
  var from = null;       // where the visitor was on the first page
  var aim = null;        // the part of the page to keep in view while charts are still being drawn
  var opener = null;     // what opened the detail panel: it gets the focus back
  var coming = false;    // the details for the panel are still on their way
  var turn = 0;

  function el(id) { return document.getElementById(id); }
  function tab() { var a = document.querySelector('#tab .nav-link.active'); return a ? a.dataset.value : ''; }
  function leaflet(id) { var w = window.HTMLWidgets && el(id) && HTMLWidgets.find('#' + id); return w && w.getMap ? w.getMap() : null; }
  // Lists are drawn again when the data change, so a link is found again by what it says
  function same(b) { return '[data-go="' + CSS.escape(b.dataset.go) + '"]' + (b.dataset.arg ? '[data-arg="' + CSS.escape(b.dataset.arg) + '"]' : ''); }

  // ---- Keep one part of the page in place. There is no waiting time to guess: whenever something above it changes size it is
  // put back, until the visitor scrolls, taps or types.
  function keep() {
    if (!aim) return;
    var x = aim.find(), by = x && x.getClientRects().length ? x.getBoundingClientRect().top - aim.top : aim.y === undefined ? 0 : aim.y - window.scrollY;
    if (Math.abs(by) > 1) window.scrollBy({ top: by, behavior: 'instant' });
    if (x && aim.focus) { aim.focus(x); aim.focus = null; }
  }
  function release() { aim = null; document.querySelectorAll('.arrived').forEach(function (x) { x.classList.remove('arrived'); }); }
  ['wheel', 'touchstart', 'pointerdown', 'mousedown', 'keydown'].forEach(function (t) { document.addEventListener(t, release, { capture: true, passive: true }); });

  // ---- Leave the first page, and come back to the same spot
  function leave(b) {
    if (tab() !== 'now') return;
    var m = leaflet('map'), listed = !b.closest('#detail');
    from = { link: listed ? same(b) : null, top: listed ? b.getBoundingClientRect().top : 0, y: window.scrollY, place: el('region').value,
             view: m && { at: m.getCenter(), zoom: m.getZoom() } };
    history.pushState({ jump: ++turn }, '');                       // the browser's own Back button works too
  }
  function home() {
    var f = from, m; if (!f) return;
    from = null; hideBack(); release();
    bootstrap.Offcanvas.getOrCreateInstance(el('detail')).hide();
    bootstrap.Tab.getOrCreateInstance(document.querySelector('#tab [data-value="now"]')).show();
    m = leaflet('map'); if (m && f.view && f.place === el('region').value) { m.invalidateSize(false); m.setView(f.view.at, f.view.zoom, { animate: false }); }
    aim = { find: function () { return f.link && document.querySelector('#tiles ' + f.link + ', .tab-pane.active ' + f.link); }, top: f.top, y: f.y,
            focus: function (x) { x.focus({ preventScroll: true }); } };
    keep();
  }
  function hideBack() { var b = el('back'); b.hidden = true; el('main').prepend(b); }

  document.addEventListener('click', function (e) {
    var b = e.target.closest('[data-go], [data-open], #back, a.lang'); if (!b) return;
    if (b.dataset.go) { e.preventDefault(); if (b.dataset.go !== 'map') leave(b); Shiny.setInputValue('go', { to: b.dataset.go, arg: b.dataset.arg || null }, { priority: 'event' }); }
    else if (b.dataset.open) { e.preventDefault(); opener = b; Shiny.setInputValue('open', b.dataset.open, { priority: 'event' }); }
    else if (b.id === 'back') { if (history.state && history.state.jump) history.back(); else home(); }
    else {                                                          // the other language opens at the same place, period and tab
      var u = new URL(b.href); u.searchParams.set('place', el('region').value); u.searchParams.set('period', el('period').value); u.searchParams.set('tab', tab()); b.href = u;
    }
  });
  window.addEventListener('popstate', function () { if (from && tab() !== 'now') home(); });
  document.addEventListener('shown.bs.tab', function () { if (tab() === 'now') { from = null; hideBack(); } else if (!el('back').hidden && !el('back').getClientRects().length) el('main').prepend(el('back')); keep(); });

  document.addEventListener('DOMContentLoaded', function () {
    if (!window.Shiny) return;
    // R has set the filters and the tab: show that part of the page, and tell screen readers by moving the focus to its heading
    Shiny.addCustomMessageHandler('show', function (m) {
      if (m.close && window.innerWidth < 900) bootstrap.Offcanvas.getOrCreateInstance(el('detail')).hide();
      release();
      aim = { find: function () { return el(m.at); }, top: parseFloat(getComputedStyle(document.documentElement).scrollPaddingTop) || 12,
              focus: function (x) { var h = x.querySelector('h2') || x; if (h.tabIndex < 0) h.setAttribute('tabindex', '-1'); if (from) { h.after(el('back')); el('back').hidden = false; } x.classList.add('arrived'); h.focus({ preventScroll: true }); } };
      keep();
    });
    Shiny.addCustomMessageHandler('detail', function (open) {
      var d = bootstrap.Offcanvas.getOrCreateInstance(el('detail')); if (!open) return d.hide();
      if (!opener || !opener.isConnected) opener = document.activeElement;
      coming = open === 'new'; d.show();
    });
    // Details are read from their title, once the panel is open and its text has arrived, whichever comes last
    function read() { var d = el('detail'), h = el('detail_title'); if (!h || coming || !d.classList.contains('show')) return; h.focus({ preventScroll: true }); d.querySelector('.offcanvas-body').scrollTop = 0; }
    el('detail').addEventListener('shown.bs.offcanvas', read);
    $(document).on('shiny:value', function (e) { if (e.name === 'detail_body' && coming) { coming = false; requestAnimationFrame(read); } });
    document.addEventListener('keydown', function (e) { if (e.key === 'Escape' && el('detail').classList.contains('show')) bootstrap.Offcanvas.getOrCreateInstance(el('detail')).hide(); });
    el('detail').addEventListener('hidden.bs.offcanvas', function () { if (opener && opener.isConnected && !aim) opener.focus({ preventScroll: true }); opener = null; });
    new ResizeObserver(keep).observe(document.querySelector('.tab-content'));
    $(document).on('shiny:idle', keep);
  });
})();
