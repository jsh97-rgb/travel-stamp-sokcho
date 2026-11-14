// 카카오맵으로 경로 지도 그리기. 서버(app.R)가 'kakao_route' 메시지로 지도 데이터를 보냅니다.
// 지도 영역은 <div id="k_<출력이름>" class="kakao-map"> 입니다.
(function () {
  var states = {};   // id -> {el, map, items, info, fit, pending}
  var failed = false;

  function sdkReady() { return !!(window.kakao && kakao.maps && kakao.maps.Map); }

  function showFail() {
    if (failed) return;
    failed = true;
    var msg = '카카오맵을 불러오지 못했어요. JavaScript 키와 ' +
              '<b>JavaScript SDK 도메인 등록</b>(예: http://localhost:3838)을 확인해 주세요.';
    document.querySelectorAll('.kakao-map').forEach(function (el) {
      el.innerHTML = '<div class="kakao-err">' + msg + '</div>';
    });
  }

  function whenReady(cb) {
    var tries = 0;
    (function tick() {
      if (sdkReady()) cb();
      else if (++tries > 40) showFail();   // 약 10초
      else setTimeout(tick, 250);
    })();
  }

  function ll(p) { return new kakao.maps.LatLng(p.lat, p.lon); }

  function dot(label, col, size, title) {
    var d = document.createElement('div');
    d.className = 'kmk';
    d.style.background = col;
    d.style.width = d.style.height = size + 'px';
    d.style.lineHeight = size + 'px';
    if (label) d.textContent = label;
    if (title) d.title = title;
    return d;
  }

  function applyFit(st) {
    if (!st.map || !st.fit) return;
    st.map.relayout();
    if (st.fit.single) {
      st.map.setCenter(st.fit.single);
      st.map.setLevel(3);
    } else if (st.fit.bounds) {
      st.map.setBounds(st.fit.bounds, 40, 40, 40, 40);
    }
  }

  function draw(st, data) {
    st.items.forEach(function (o) { o.setMap(null); });
    st.items = [];
    st.info.close();

    var pts = data.points || [];
    var hasStart = data.start && data.start.lat !== undefined;
    var bounds = new kakao.maps.LatLngBounds();
    var count = 0, last = null;
    function extend(p) { bounds.extend(ll(p)); count++; last = ll(p); }

    var prev = hasStart ? data.start : null;
    if (hasStart) extend(data.start);
    pts.forEach(function (p) {
      if (prev) {
        st.items.push(new kakao.maps.Polyline({
          map: st.map, path: [ll(prev), ll(p)],
          strokeWeight: 5, strokeColor: p.col, strokeOpacity: 0.8
        }));
      }
      prev = p;
      extend(p);
    });

    if (hasStart) {
      st.items.push(new kakao.maps.CustomOverlay({
        map: st.map, position: ll(data.start), content: dot('', '#495057', 14, '출발'), zIndex: 2
      }));
    }
    (data.skipped || []).forEach(function (p) {
      st.items.push(new kakao.maps.CustomOverlay({
        map: st.map, position: ll(p), content: dot('', '#adb5bd', 14, p.name + ' (못 간 곳)'), zIndex: 2
      }));
      extend(p);
    });
    pts.forEach(function (p) {
      var el = dot(p.label, p.col, 28, p.name);
      el.addEventListener('click', function () {
        st.info.setContent('<div class="kinfo">' + p.popup + '</div>');
        st.info.setPosition(ll(p));
        st.info.open(st.map);
      });
      st.items.push(new kakao.maps.CustomOverlay({
        map: st.map, position: ll(p), content: el, zIndex: 3, clickable: true
      }));
    });

    st.fit = count === 0 ? null : (count === 1 ? { single: last } : { bounds: bounds });
    applyFit(st);
  }

  function visible(el) { return el.offsetWidth > 0 && el.offsetHeight > 0; }

  function ensureState(id) {
    if (states[id]) return states[id];
    var el = document.getElementById('k_' + id);
    if (!el) return null;
    var st = { el: el, map: null, items: [], info: null, fit: null, pending: null };
    states[id] = st;
    function onSize() {
      if (!visible(st.el) || !sdkReady()) return;
      if (!st.map) {
        st.el.innerHTML = '';
        st.map = new kakao.maps.Map(st.el, { center: new kakao.maps.LatLng(38.2070, 128.5918), level: 7 });
        st.info = new kakao.maps.InfoWindow({ removable: true });
      }
      if (st.pending) { var d = st.pending; st.pending = null; draw(st, d); }
      else applyFit(st);
    }
    st.onSize = onSize;
    if (window.ResizeObserver) new ResizeObserver(onSize).observe(el);
    return st;
  }

  function handle(msg) {
    whenReady(function () {
      var st = ensureState(msg.id);
      if (!st) return;
      st.pending = msg.data;
      st.onSize();
    });
  }

  function register() {
    if (window.Shiny && Shiny.addCustomMessageHandler) {
      Shiny.addCustomMessageHandler('kakao_route', handle);
    } else {
      setTimeout(register, 20);
    }
  }
  register();

  // 탭을 바꿔서 지도가 다시 보일 때 크기를 다시 맞춤
  document.addEventListener('shown.bs.tab', function () {
    Object.keys(states).forEach(function (k) { states[k].onSize && states[k].onSize(); });
  });
  window.addEventListener('load', function () { if (!sdkReady()) setTimeout(function () { if (!sdkReady()) showFail(); }, 3000); });
})();
