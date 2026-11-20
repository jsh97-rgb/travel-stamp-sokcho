// 나의 도감 지도: 행정구역(시군구) 경계를 그리고, 다녀온 곳을 색칠합니다.
// 서버(app.R)가 'region_fill' 메시지로 색칠할 시군구 코드 목록을 보내고,
// 지역을 누르면 'region_click' 입력값({code})을 서버로 보냅니다.
(function () {
  var geo = null, layer = null, visited = {};

  function map() {
    var w = (window.HTMLWidgets && HTMLWidgets.find) ? HTMLWidgets.find('#map_dex') : null;
    var m = (w && w.getMap) ? w.getMap() : null;
    return (m && m.layerManager) ? m : null;   // 위젯 초기화가 끝난 뒤에만 사용
  }

  function styleOf(f) {
    var on = !!visited[f.properties.code];
    return {
      color: on ? '#0b7285' : '#adb5bd',
      weight: on ? 1.3 : 0.7,
      fillColor: on ? '#20c997' : '#e9ecef',
      fillOpacity: 0.95
    };
  }

  function fit(m) {
    m.invalidateSize();
    if (layer) m.fitBounds(layer.getBounds(), { padding: [6, 6] });
  }

  function draw(m) {
    layer = L.geoJSON(geo, {
      style: styleOf,
      onEachFeature: function (f, l) {
        l.bindTooltip(f.properties.full, { sticky: true });
        l.on('click', function () {
          Shiny.setInputValue('region_click', { code: f.properties.code, t: Date.now() }, { priority: 'event' });
        });
      }
    }).addTo(m);
    fit(m);
  }

  // 지도가 아직 없으면(탭이 숨겨져 있을 때 등) 잠깐씩 기다렸다가 그림
  function ensure(tries) {
    var m = map();
    if (!geo || !m) {
      if (tries > 0) setTimeout(function () { ensure(tries - 1); }, 200);
      return;
    }
    if (!layer) draw(m); else layer.setStyle(styleOf);
  }

  fetch('sigungu.geojson')
    .then(function (r) { return r.json(); })
    .then(function (j) { geo = j; ensure(50); });

  // Shiny 연결 뒤에 메시지 받기 (스크립트 로딩 순서와 상관없이 동작)
  $(document).on('shiny:connected', function () {
    Shiny.addCustomMessageHandler('region_fill', function (msg) {
      visited = {};
      (msg.codes || []).forEach(function (c) { visited[c] = true; });
      ensure(50);
    });
  });

  // 도감 탭을 열 때 지도 크기를 다시 맞추고 경계가 화면에 꽉 차게 함
  document.addEventListener('shown.bs.tab', function (e) {
    var t = e.target;
    if (t && t.getAttribute && t.getAttribute('data-value') === 'dex') {
      var m = map();
      if (m && layer) fit(m); else ensure(50);
    }
  });
})();
