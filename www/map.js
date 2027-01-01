// map.js - sea colours for the coast map, and the player that runs through the days.
// The server sends one small picture for each day. It is stretched smoothly over the sea and
// cut off along the shoreline, so the edge stays sharp at every zoom.
(function () {
  var waiting = null, show = null;

  window.seaMap = function (map, d) {
    if (!map.getPane('sea')) map.createPane('sea').style.zIndex = 250;     // a map in a closed tab gets its parts later
    var flat = L.CRS.EPSG3857, img = null;
    function at(lat, lng) { return flat.latLngToPoint(L.latLng(lat, lng), 0); }
    var land = d.land.map(function (ring) { return ring.map(function (p) { return at(p[1], p[0]); }); });
    var nw, se;

    function paint(el, c) {
      var g = el.getContext('2d'), k = el.width, z = Math.pow(2, c.z) * k / 256;
      g.setTransform(1, 0, 0, 1, 0, 0); g.clearRect(0, 0, k, k);
      if (!img) return;
      g.setTransform(z, 0, 0, z, -c.x * k, -c.y * k);
      g.imageSmoothingEnabled = true; g.imageSmoothingQuality = 'high';
      g.globalCompositeOperation = 'source-over';
      g.drawImage(img, nw.x, nw.y, se.x - nw.x, se.y - nw.y);
      g.globalCompositeOperation = 'destination-out'; g.beginPath();
      land.forEach(function (ring) {
        ring.forEach(function (p, i) { if (i) g.lineTo(p.x, p.y); else g.moveTo(p.x, p.y); });
        g.closePath();
      });
      g.fill('evenodd');
    }

    var Sea = L.GridLayer.extend({
      createTile: function (c) {
        var el = document.createElement('canvas');
        el.width = el.height = 256 * Math.min(Math.ceil(window.devicePixelRatio || 1), 2);
        el._c = c; paint(el, c); return el;
      }
    });
    var sea = new Sea({ pane: 'sea', opacity: d.opacity, maxZoom: 16 }).addTo(map);

    show = function (m) {
      if (!m.src) { img = null; repaint(); return; }
      var next = new Image();
      next.onload = function () { img = next; nw = at(m.north, m.west); se = at(m.south, m.east); repaint(); drawn(); };
      next.src = m.src;
    };
    function repaint() {
      sea.getContainer().querySelectorAll('canvas').forEach(function (el) { paint(el, el._c); });
    }
    if (waiting !== null) { show(waiting); waiting = null; }

    trueSize(map);
  };

  // Dots grow a little as you zoom in, so they do not pile up along the whole coast.
  // A ring keeps its true size in kilometres, but never gets too small to see.
  window.trueSize = function (map) {
    function grow(l) {
      if (l instanceof L.CircleMarker && l.options.km) l.setRadius(Math.max(9, l.options.km * 1000 * Math.pow(2, map.getZoom() + 8) / (40075017 * Math.cos(l.getLatLng().lat * Math.PI / 180))));
      if (l instanceof L.CircleMarker && l.options.base) l.setRadius(l.options.base * Math.max(0.8, Math.min(1.7, 1 + (map.getZoom() - 7) * 0.15)));
    }
    map.on('layeradd', function (e) { grow(e.layer); });
    map.on('zoomend', function () { map.eachLayer(grow); });
    // A map in a closed tab has no size. It zooms to a place as soon as the tab is open.
    var box = map.getContainer(), fit = map.fitBounds, later = null;
    map.fitBounds = function (to, o) { later = box.offsetWidth ? null : [to, o]; if (later) return map; map.invalidateSize(); return fit.call(map, to, o); };
    new ResizeObserver(function () { if (later) map.fitBounds(later[0], later[1]); }).observe(box);
  };

  // ---- Player. It moves the day slider from its first to its last day. Each day waits until the
  // picture of the day before is on the map: a slow connection plays slowly but skips nothing.
  // The start and end day are the two ends of the slider itself.
  // Fast stays at 7 changes a second or fewer, so nothing can flash more than 3 times a second (WCAG 2.3.1).
  var DAY = 864e5, PACE = { slow: 1000, normal: 400, fast: 145 };        // milliseconds for each day
  var playing = null, timer = null, due = 0;
  function el(id) { return document.getElementById(id); }
  function slider() { return window.jQuery && jQuery('#day').data('ionRangeSlider'); }
  function iso(ms) { return new Date(ms).toISOString().slice(0, 10); }
  function move(s, to) { s.update(to); s.$cache.input.trigger('change'); }

  function stop() {
    var b = el('play'); clearTimeout(timer); playing = null;
    if (window.jQuery) jQuery('#day').removeData('animating');
    if (b) b.textContent = b.dataset.play;
  }
  function go(day) {
    due = Date.now() + PACE[el('speed').value];
    timer = setTimeout(next, 4000);                                       // in case no picture comes
    move(playing, { from: Math.min(day, playing.result.max) });
  }
  function next() {
    var s = playing, b = el('play');
    // The end, another layer, or another tab
    if (!s || s !== slider() || s.result.from >= s.result.max || !b.offsetParent) stop();
    else go(s.result.from + DAY);
  }
  function drawn() { if (playing) { clearTimeout(timer); timer = setTimeout(next, Math.max(0, due - Date.now())); } }
  function start() {
    playing = slider(); if (!playing) return;
    jQuery('#day').data('animating', true);                               // Shiny then sends every day at once
    el('play').textContent = el('play').dataset.pause;
    // From the last day, or from the day the map opened on, go back to the beginning
    var r = playing.result, over = r.from >= Math.min(r.max, Number(el('day').dataset.from)) && r.from > r.min;
    go(over ? r.min : r.from + DAY);
  }
  // Set the two ends of the slider, and the day to show
  function ends(from, to, day) {
    stop(); move(slider(), { min: from, max: to, from: day });
    var a = el('from_day'), b = el('to_day');
    if (a.value !== iso(from)) a.value = iso(from);
    if (b.value !== iso(to)) b.value = iso(to);
    a.max = iso(to - DAY); b.min = iso(from + DAY);
  }
  function isEnd(x) { return x.id === 'from_day' || x.id === 'to_day'; }
  document.addEventListener('click', function (e) {
    if (e.target.id === 'play') { if (playing) stop(); else start(); }
    if (e.target.id === 'all_days') {
      ends(Date.parse(el('from_day').defaultValue), Date.parse(el('to_day').defaultValue), Number(el('day').dataset.from));
      el('speed').value = 'normal';
    }
  });
  document.addEventListener('change', function (e) {
    if (!isEnd(e.target) || !e.target.value || !e.target.checkValidity()) return;
    var from = Date.parse(el('from_day').value), to = Date.parse(el('to_day').value);
    ends(from, to, e.target.id === 'from_day' ? from : Math.min(slider().result.from, to));
  });
  // A day that cannot be used goes back to the last good one
  document.addEventListener('focusout', function (e) {
    if (isEnd(e.target) && !(e.target.value && e.target.checkValidity())) e.target.value = iso(slider().result[e.target.id === 'from_day' ? 'min' : 'max']);
  });

  document.addEventListener('DOMContentLoaded', function () {
    if (window.Shiny) Shiny.addCustomMessageHandler('sea', function (m) { if (show) show(m); else waiting = m; });
  });
})();

// Data can arrive after their tab was left. A chart or map is then drawn without a size, and newer versions of Shiny do not always tell
// it the size when the tab is opened again. So each one that comes back into view and does not fit is told here.
(function () {
  var width = new WeakMap(), back = new ResizeObserver(function (list) {
    list.forEach(function (one) {
      var x = one.target, w = x.offsetWidth, b = $(x).data('shiny-output-binding'), svg = x.querySelector('.main-svg');
      if (w && width.get(x) === 0 && b && b.binding.resize && !(svg && Math.abs(svg.getBoundingClientRect().width - w) < 2)) b.binding.resize(x, w, x.offsetHeight);
      width.set(x, w);
    });
  });
  $(document).on('shiny:bound', function (e) { if (e.target.classList && e.target.classList.contains('html-widget-output')) back.observe(e.target); });
})();

// Drawings without words of their own: the symbols on the map (also listed below it and in the tabs) and plotly's off-screen ruler. Screen readers skip them.
$(document).on('shiny:idle', function () {
  setTimeout(function () { $('.leaflet-map-pane svg.leaflet-zoom-animated, #js-plotly-tester').attr('aria-hidden', 'true'); }, 300);
});
