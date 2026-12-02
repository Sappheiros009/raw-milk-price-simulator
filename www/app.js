/* =====================================================================
   원유가격 정책 시뮬레이터: 브라우저 동작
   1) 한/영 전환: data-ko / data-en 문구를 바꾼다 (입력값은 그대로)
   2) 상단 메뉴: 마우스를 올리면 탭 안의 구역 목록이 펼쳐지고, 누르면 그 구역으로 이동
   3) 파라미터 숫자 칸 ↔ 슬라이더 동기화
   4) 상단 아이콘·제목을 누르면 홈(시뮬레이터)으로
   5) 사이드바 여닫기 버튼 이름
   9) 다크 모드 (상단 달·해 단추)
   10) 언어 펼침 메뉴 (지구본 + 한국어 + 아래 화살표)
   11) 검색 창 (돋보기 단추, 단축키 / 또는 Ctrl+K)
   ===================================================================== */
(function () {
  var TITLE = { ko: 'Raw milk simulator', en: 'Raw milk simulator' };
  var SIDEBAR = { ko: ['설정 메뉴 닫기', '설정 메뉴 열기'], en: ['Close settings', 'Open settings'] };
  var TOOLS = {
    ko: { search: '검색', lang: '언어 선택', dark: '다크 모드로 전환', light: '라이트 모드로 전환', none: '찾는 항목이 없습니다', page: '페이지', term: '용어' },
    en: { search: 'Search', lang: 'Choose language', dark: 'Switch to dark mode', light: 'Switch to light mode', none: 'No matches', page: 'Page', term: 'Term' }
  };
  var LANG_NAME = { ko: '한국어', en: 'English' };
  var lang = 'ko';

  /* ---- 1) 언어 ---- */
  function applyLang(l) {
    var changed = (l === 'en' ? 'en' : 'ko') !== lang;
    lang = (l === 'en') ? 'en' : 'ko';
    if (changed) { document.body.classList.add('lang-swap'); setTimeout(function () { document.body.classList.remove('lang-swap'); }, 260); }
    document.documentElement.lang = lang;
    document.title = TITLE[lang];
    document.querySelectorAll('[data-en]').forEach(function (el) {
      var v = el.getAttribute('data-' + lang);
      if (v === null) return;
      if (el.hasAttribute('data-html')) el.innerHTML = v; else el.textContent = v;
    });
    labelToggle();
    labelTools();
  }

  /* ---- 상단 도구 단추 이름 (언어에 맞게) ---- */
  function labelTools() {
    var t = TOOLS[lang];
    var cur = document.querySelector('.lang-cur'); if (cur) cur.textContent = LANG_NAME[lang];
    document.querySelectorAll('.lang-opt').forEach(function (o) { o.setAttribute('aria-checked', o.getAttribute('data-lang') === lang ? 'true' : 'false'); });
    var s = document.getElementById('btn-search'); if (s) { s.setAttribute('aria-label', t.search); s.title = t.search + ' (/)'; }
    var lb = document.getElementById('btn-lang'); if (lb) lb.setAttribute('aria-label', t.lang);
    var q = document.querySelector('.sd-input'); if (q) q.placeholder = q.getAttribute('data-ph-' + lang) || q.placeholder;
    labelTheme();
  }

  /* ---- 9) 다크 모드 ----
     <html data-theme>와 Bootstrap의 data-bs-theme을 함께 바꾸고, 서버에는 그래프 색을 위해 theme_mode를 보낸다.
     첫 테마는 app.R의 THEME_BOOT가 화면을 그리기 전에 정한다. */
  function currentTheme() { return document.documentElement.getAttribute('data-theme') === 'dark' ? 'dark' : 'light'; }
  function labelTheme() {
    var b = document.getElementById('btn-theme'); if (!b) return;
    var dk = currentTheme() === 'dark', lab = TOOLS[lang][dk ? 'light' : 'dark'];
    b.setAttribute('aria-pressed', dk ? 'true' : 'false'); b.setAttribute('aria-label', lab); b.title = lab;
  }
  function sendTheme() { if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue('theme_mode', currentTheme()); }
  function applyTheme(t, persist) {
    t = (t === 'dark') ? 'dark' : 'light';
    var h = document.documentElement;
    h.setAttribute('data-theme', t); h.setAttribute('data-bs-theme', t);
    var m = document.querySelector('meta[name="theme-color"]'); if (m) m.setAttribute('content', t === 'dark' ? '#161D1A' : '#FFFFFF');
    if (persist) { try { localStorage.setItem('rms-theme', t); } catch (e) { /* 저장이 막힌 브라우저는 이번 화면에만 적용 */ } }
    labelTheme(); sendTheme();
  }
  function initTheme() {
    var b = document.getElementById('btn-theme'); if (!b) return;
    b.addEventListener('click', function () { applyTheme(currentTheme() === 'dark' ? 'light' : 'dark', true); });
    labelTheme();
  }

  /* ---- 10) 언어 펼침 메뉴 ----
     보이는 단추는 메뉴이고, 실제 값은 숨긴 Shiny 라디오 입력(lang)에 넣는다 (설정 링크 복원 유지) */
  function setLang(l) {
    var r = document.querySelector('input[name="lang"][value="' + l + '"]');
    if (r && !r.checked) { r.checked = true; if (window.jQuery) jQuery(r).trigger('change'); }
    applyLang(l);
  }
  function initLangMenu() {
    var btn = document.getElementById('btn-lang'), pop = document.querySelector('.lang-pop');
    if (!btn || !pop) return;
    var opts = function () { return [].slice.call(pop.querySelectorAll('.lang-opt')); };
    var close = function (focusBtn) { pop.hidden = true; btn.setAttribute('aria-expanded', 'false'); if (focusBtn) btn.focus(); };
    var open = function () {
      pop.hidden = false; btn.setAttribute('aria-expanded', 'true');
      var cur = pop.querySelector('.lang-opt[aria-checked="true"]') || opts()[0]; if (cur) cur.focus();
    };
    btn.addEventListener('click', function (e) { e.stopPropagation(); if (pop.hidden) open(); else close(false); });
    btn.addEventListener('keydown', function (e) { if (e.key === 'ArrowDown') { e.preventDefault(); open(); } });
    pop.addEventListener('click', function (e) {
      var o = e.target.closest('.lang-opt'); if (!o) return;
      setLang(o.getAttribute('data-lang')); close(true);
    });
    pop.addEventListener('keydown', function (e) {
      var list = opts(), i = list.indexOf(document.activeElement);
      if (e.key === 'ArrowDown') { e.preventDefault(); list[(i + 1) % list.length].focus(); }
      else if (e.key === 'ArrowUp') { e.preventDefault(); list[(i - 1 + list.length) % list.length].focus(); }
      else if (e.key === 'Escape') { e.preventDefault(); close(true); }
      else if (e.key === 'Tab') close(false);
    });
    document.addEventListener('click', function (e) { if (!pop.hidden && !e.target.closest('.lang-menu')) close(false); });
  }

  /* ---- 11) 검색 창 ----
     목록은 app.R이 만든 #search-index(JSON). 페이지 이름, 용어, 찾을 낱말을 공백 없이 소문자로 맞춰 비교한다. */
  function initSearch() {
    var dlg = document.getElementById('search-dlg'), btn = document.getElementById('btn-search');
    if (!dlg || !btn) return;
    var idx = [];
    try { idx = JSON.parse(document.getElementById('search-index').textContent); } catch (e) { idx = []; }
    var input = dlg.querySelector('.sd-input'), list = dlg.querySelector('.sd-list');
    var items = [], sel = 0, opener = null;
    var norm = function (s) { return String(s || '').toLowerCase().replace(/\s+/g, ''); };
    var pageName = function (sub) {
      for (var i = 0; i < idx.length; i++) if (idx[i].k === 'page' && idx[i].sub === sub) return idx[i][lang];
      return '';
    };
    var mark = function () {
      [].forEach.call(list.children, function (li, i) { li.setAttribute('aria-selected', i === sel ? 'true' : 'false'); });
      var cur = list.children[sel];
      if (cur && cur.id) { input.setAttribute('aria-activedescendant', cur.id); cur.scrollIntoView({ block: 'nearest' }); }
    };
    var render = function (q) {
      var nq = norm(q);
      if (!nq) items = idx.filter(function (x) { return x.k === 'page'; });
      else items = idx.map(function (x) {
        var hay = [x.ko, x.en, x.kw, x.tko, x.ten].map(norm).join('|');
        if (hay.indexOf(nq) < 0) return null;
        var own = norm(x[lang]);
        return { x: x, s: (own.indexOf(nq) === 0 ? 0 : own.indexOf(nq) > 0 ? 1 : 2) + (x.k === 'page' ? 0 : 0.5) };
      }).filter(Boolean).sort(function (a, b) { return a.s - b.s; }).map(function (o) { return o.x; }).slice(0, 12);
      list.textContent = '';
      if (!items.length) {
        var none = document.createElement('li'); none.className = 'sd-empty'; none.textContent = TOOLS[lang].none;
        list.appendChild(none); input.removeAttribute('aria-activedescendant'); return;
      }
      items.forEach(function (x, i) {
        var li = document.createElement('li');
        li.className = 'sd-item'; li.id = 'sd-opt-' + i; li.setAttribute('role', 'option');
        var kind = document.createElement('span'); kind.className = 'sd-kind ' + x.k; kind.textContent = TOOLS[lang][x.k];
        var title = document.createElement('span'); title.className = 'sd-title'; title.textContent = x[lang];
        var path = document.createElement('span'); path.className = 'sd-path';
        path.textContent = (lang === 'en' ? x.ten : x.tko) + (x.k === 'term' ? ' › ' + pageName(x.sub) : '');
        li.appendChild(kind); li.appendChild(title); li.appendChild(path);
        li.addEventListener('mousemove', function () { if (sel !== i) { sel = i; mark(); } });
        li.addEventListener('click', function () { go(x); });
        list.appendChild(li);
      });
      sel = 0; mark();
    };
    var openDlg = function () {
      opener = document.activeElement;
      dlg.hidden = false; document.body.classList.add('sd-open');
      input.value = ''; render(''); setTimeout(function () { input.focus(); }, 0);
    };
    var closeDlg = function () {
      dlg.hidden = true; document.body.classList.remove('sd-open');
      if (opener && opener.focus) opener.focus();
    };
    var go = function (x) { closeDlg(); goTab(x.tab, null, x.sub); };
    btn.addEventListener('click', openDlg);
    dlg.addEventListener('click', function (e) { if (e.target.getAttribute('data-close')) closeDlg(); });
    input.addEventListener('input', function () { render(input.value); });
    input.addEventListener('keydown', function (e) {
      if (e.key === 'ArrowDown') { e.preventDefault(); if (items.length) { sel = (sel + 1) % items.length; mark(); } }
      else if (e.key === 'ArrowUp') { e.preventDefault(); if (items.length) { sel = (sel - 1 + items.length) % items.length; mark(); } }
      else if (e.key === 'Enter') { e.preventDefault(); if (items[sel]) go(items[sel]); }
      else if (e.key === 'Escape') { e.preventDefault(); closeDlg(); }
      else if (e.key === 'Tab') { e.preventDefault(); }   // 창 안에 초점을 둔다
    });
    // 단축키: 입력 칸에 쓰는 중이 아니면 / 또는 Ctrl·Cmd + K
    document.addEventListener('keydown', function (e) {
      if (!dlg.hidden) return;
      var t = e.target, typing = t && (t.tagName === 'INPUT' || t.tagName === 'TEXTAREA' || t.isContentEditable);
      if ((e.key === '/' && !typing) || ((e.ctrlKey || e.metaKey) && (e.key === 'k' || e.key === 'K'))) { e.preventDefault(); openDlg(); }
    });
  }

  /* ---- 상단 탭 이름 옆 아래 화살표 (레퍼런스: 기능 ⌄ 기기 ⌄ 사용 가이드 ⌄) ---- */
  function addTabChevrons() {
    document.querySelectorAll('.navbar a.nav-link[data-value]').forEach(function (link) {
      if (link.querySelector('.nav-chev')) return;
      link.insertAdjacentHTML('beforeend', '<svg class="nav-chev" viewBox="0 0 16 16" aria-hidden="true" focusable="false">' +
        '<path d="M4 6l4 4 4-4" fill="none" stroke="currentColor" stroke-width="1.6" stroke-linecap="round" stroke-linejoin="round"/></svg>');
    });
  }

  /* ---- 5) 사이드바 버튼 이름 ---- */
  function labelToggle() {
    document.querySelectorAll('.bslib-sidebar-layout > .collapse-toggle').forEach(function (btn) {
      var t = SIDEBAR[lang][btn.getAttribute('aria-expanded') === 'true' ? 0 : 1];
      btn.setAttribute('title', t); btn.setAttribute('aria-label', t);
    });
  }

  /* ---- 2) 상단 메뉴 펼침 목록 ---- */
  // 서브 항목은 한 페이지에 이어 붙인 구간(#sec-탭-값)이다. "sub_탭:값"을 받아 그 구간으로 스크롤한다.
  var spyHold = 0, pendingSub = null;   // 누른 뒤 부드러운 스크롤 중에는 스크롤 위치 표시가 깜빡이지 않게 잠시 멈춘다
  function secOf(sub) { var p = sub.split(':'); return document.getElementById('sec-' + p[0].replace(/^sub_/, '') + '-' + p[1]); }
  function scrollMain() { return document.querySelector('.bslib-sidebar-layout > .main'); }
  function setLnbActive(sub) {
    var tab = sub.split(':')[0].replace(/^sub_/, '');
    document.querySelectorAll('.lnb-item[data-tab="' + tab + '"]').forEach(function (it) {
      var on = it.getAttribute('data-sub') === sub;
      it.classList.toggle('active', on);
      if (on) it.setAttribute('aria-current', 'location'); else it.removeAttribute('aria-current');
    });
  }
  function openSubtab(sub, smooth) {
    if (!sub) return;
    var el = secOf(sub); if (!el) return;
    setLnbActive(sub);
    spyHold = Date.now() + 900;
    // 흘러가는 스크롤 대신 곧바로 이동하고(이전 화면이 지나가 보이지 않게), 도착한 구간만 살짝 떠오르며 나타난다
    el.scrollIntoView({ behavior: 'auto', block: 'start' });
    el.classList.remove('arrive'); void el.offsetWidth; el.classList.add('arrive');
  }
  // 내용은 가운데 영역(.main) 안에서 스크롤되므로 그 영역과 창을 함께 맨 위로 올린다
  function toTop() {
    var m = scrollMain();
    if (m) m.scrollTo({ top: 0, behavior: 'smooth' });
    window.scrollTo({ top: 0, behavior: 'smooth' });
  }
  // 스크롤 위치 표시: 상단 바 바로 아래 기준선을 지난 마지막 구간을 현재 항목으로
  function syncLnb() {
    if (Date.now() < spyHold) return;
    var pane = document.querySelector('.bslib-page-navbar .tab-content > .tab-pane.active') || document;
    var secs = pane.querySelectorAll('.subpage-section'); if (!secs.length) return;
    var line = 140, cur = secs[0], m = scrollMain();
    secs.forEach(function (s) { if (s.getBoundingClientRect().top <= line) cur = s; });
    if (m && m.scrollTop + m.clientHeight >= m.scrollHeight - 4) cur = secs[secs.length - 1];   // 맨 아래에 닿으면 마지막 구간
    setLnbActive(cur.getAttribute('data-sub'));
  }
  function goTab(tab, target, sub) {
    var link = document.querySelector('.navbar a.nav-link[data-value="' + tab + '"]');
    if (!link) return;
    var go = function () {
      if (sub) { openSubtab(sub, false); setTimeout(function () { openSubtab(sub, false); }, 700); }   // 위쪽 그래프가 그려지며 높이가 바뀌면 한 번 더 맞춘다
      else toTop();
    };
    if (link.classList.contains('active')) { if (sub) openSubtab(sub); else toTop(); return; }
    pendingSub = sub || null;
    link.addEventListener('shown.bs.tab', function once() { link.removeEventListener('shown.bs.tab', once); setTimeout(function () { go(); pendingSub = null; }, 60); });
    bootstrap.Tab.getOrCreateInstance(link).show();
  }

  function buildNavDrops() {
    var mega = document.getElementById('nav-mega');
    var nav = document.querySelector('.bslib-page-navbar > .navbar');
    if (!mega || !nav) return;
    nav.appendChild(mega);
    mega.removeAttribute('hidden');
    // 탭마다 data-tab을 달아, 마우스를 올린 탭의 열을 강조한다
    document.querySelectorAll('.navbar a.nav-link[data-value]').forEach(function (link) {
      var li = link.closest('.nav-item'); if (li) { li.setAttribute('data-tab', link.getAttribute('data-value')); li.classList.add('has-mega'); }
      link.setAttribute('aria-haspopup', 'true');
    });
    // 각 열을 해당 탭의 왼쪽 끝에 맞춘다
    var place = function () {
      // 각 열의 왼쪽 끝과 폭을 해당 탭과 같게 한다 (탭 사이 간격도 열 사이 간격으로 옮긴다)
      var navRect = nav.getBoundingClientRect(), x = null;
      mega.querySelector('.mega-cols').style.setProperty('--mega-left', '0px');
      mega.querySelectorAll('.mega-col').forEach(function (col) {
        var li = document.querySelector('.navbar .nav-item[data-tab="' + col.getAttribute('data-tab') + '"]');
        if (!li) return;
        var r = li.getBoundingClientRect(), left = r.left - navRect.left;
        col.style.marginLeft = (x === null ? left : left - x) + 'px';
        col.style.width = r.width + 'px';
        x = left + r.width;
      });
    };
    place();
    window.addEventListener('resize', place);
    if (document.fonts && document.fonts.ready) document.fonts.ready.then(place);
    setTimeout(place, 500);
    // 메뉴를 닫고, 마우스가 상단 바를 벗어난 뒤에야 다시 열리게 한다
    // (탭을 누른 뒤 아래 왼쪽 메뉴로 내려가는 길에 넓은 메뉴가 다시 펼쳐져 가리지 않도록)
    var close = function () { nav.classList.add('mega-closed'); };
    nav.addEventListener('mouseleave', function () { nav.classList.remove('mega-closed'); });
    document.querySelectorAll('.navbar a.nav-link[data-value]').forEach(function (l) { l.addEventListener('click', close); });
    // 넓은 메뉴 항목, 바닥글 목록, 본문 안 '자세히 보기' 링크(.js-go)는 모두 같은 방식으로 서브 페이지를 연다
    document.addEventListener('click', function (e) {
      var a = e.target.closest('.nav-drop-item, .js-go');
      if (!a) return;
      e.preventDefault();
      goTab(a.getAttribute('data-tab'), a.getAttribute('data-target'), a.getAttribute('data-subtab'));
      a.blur(); close();
    });
  }

  /* ---- 6) 가로로 넘기는 카드 ----
     이름 단추, 좌우 화살표, 키보드 ← →로 넘긴다. 트랙패드 가로 쓸기와 Shift + 휠은 브라우저 기본 동작으로 된다.
     세로 휠은 페이지 스크롤에 그대로 두어, 카드 위에서 스크롤이 막히지 않게 한다. */
  function initCarousels() {
    document.querySelectorAll('.carousel-x').forEach(function (c) {
      var track = c.querySelector('.cx-track');
      var slides = track.children, n = slides.length;
      var dots = c.querySelectorAll('.cx-dot');
      var prev = c.querySelector('.cx-prev'), next = c.querySelector('.cx-next'), count = c.querySelector('.cx-count');
      var cur = 0;
      var idx = function () { var w = track.clientWidth; return w ? Math.round(track.scrollLeft / w) : cur; };
      var paint = function (i) {
        cur = i;
        dots.forEach(function (d, j) { d.classList.toggle('on', j === i); d.setAttribute('aria-selected', j === i ? 'true' : 'false'); });
        prev.disabled = (i === 0); next.disabled = (i === n - 1);
        count.textContent = (i + 1) + ' / ' + n;
      };
      var go = function (i, smooth) {
        i = Math.max(0, Math.min(n - 1, i));
        track.scrollTo({ left: i * track.clientWidth, behavior: smooth === false ? 'auto' : 'smooth' });
        paint(i);
      };
      prev.addEventListener('click', function () { go(cur - 1); });
      next.addEventListener('click', function () { go(cur + 1); });
      dots.forEach(function (d, j) { d.addEventListener('click', function () { go(j); }); });
      var t; track.addEventListener('scroll', function () { clearTimeout(t); t = setTimeout(function () { paint(idx()); }, 80); });
      track.addEventListener('keydown', function (e) {
        if (e.key === 'ArrowRight') { e.preventDefault(); go(cur + 1); }
        if (e.key === 'ArrowLeft')  { e.preventDefault(); go(cur - 1); }
      });
      // 폭이 바뀌면(사이드바 여닫기, 창 크기) 보던 장을 그대로 맞춘다
      if (window.ResizeObserver) new ResizeObserver(function () { if (track.clientWidth) track.scrollLeft = cur * track.clientWidth; }).observe(track);
      paint(0);
    });
  }

  /* ---- 4) 홈 ---- */
  function bindHome() {
    var brand = document.querySelector('.navbar .navbar-brand');
    if (!brand) return;
    brand.setAttribute('role', 'link'); brand.setAttribute('tabindex', '0');
    brand.style.cursor = 'pointer';
    var home = function (e) { e.preventDefault(); goTab('sim', null); };
    brand.addEventListener('click', home);
    brand.addEventListener('keydown', function (e) { if (e.key === 'Enter' || e.key === ' ') home(e); });
  }

  /* ---- 3) 숫자 칸 ↔ 슬라이더 ---- */
  function decimals(step) { var s = String(step); return s.indexOf('.') < 0 ? 0 : s.length - s.indexOf('.') - 1; }
  function syncNumFromSlider(id, value) {
    document.querySelectorAll('input.param-num[data-for="' + id + '"]').forEach(function (n) {
      if (document.activeElement === n) return;
      var v = (+value).toFixed(decimals(n.step || 1));
      if (n.value !== v) { n.value = v; n.classList.remove('flash'); void n.offsetWidth; n.classList.add('flash'); }
    });
  }
  function bindParams() {
    document.addEventListener('change', function (e) {
      var n = e.target;
      if (!n.classList || !n.classList.contains('param-num')) return;
      var id = n.getAttribute('data-for');
      var $s = window.jQuery && jQuery('#' + id);
      var s = $s && $s.data('ionRangeSlider');
      if (!s) return;
      var o = s.options, v = parseFloat(String(n.value).replace('−', '-'));
      if (isNaN(v)) { n.value = (+s.result.from).toFixed(decimals(o.step)); return; }
      v = Math.min(o.max, Math.max(o.min, v));                      // 범위를 벗어나면 끝값으로
      v = Math.round((v - o.min) / o.step) * o.step + o.min;          // 단위에 맞춤
      v = +v.toFixed(decimals(o.step));
      n.value = v.toFixed(decimals(o.step));
      s.update({ from: v });
      $s.trigger('change');
    });
    document.addEventListener('keydown', function (e) {
      if (e.key === 'Enter' && e.target.classList && e.target.classList.contains('param-num')) e.target.blur();
    });
  }

  function formatNums() {
    document.querySelectorAll('input.param-num').forEach(function (n) {
      if (n.value !== '') n.value = (+n.value).toFixed(decimals(n.step || 1));
    });
  }
  function bindLnb() {
    document.addEventListener('click', function (e) {
      var it = e.target.closest('.lnb-item');
      if (!it) return;
      e.preventDefault();
      openSubtab(it.getAttribute('data-sub'));
    });
    // 스크롤하면 왼쪽 목록의 현재 항목이 따라 바뀐다
    var m = scrollMain(), t;
    var onScroll = function () { if (t) return; t = requestAnimationFrame(function () { t = null; syncLnb(); }); };
    if (m) m.addEventListener('scroll', onScroll, { passive: true });
    window.addEventListener('scroll', onScroll, { passive: true });
    // 상단 탭을 바꾸면 새 탭은 맨 위에서 시작한다 (모든 탭이 같은 스크롤 영역을 쓰므로 위치가 이어지지 않게).
    // 특정 구간으로 가는 이동(goTab에 구간이 있을 때)은 그쪽에서 위치를 맞춘다.
    document.addEventListener('shown.bs.tab', function (e) {
      if (e.target && e.target.matches && e.target.matches('.navbar a.nav-link[data-value]') && !pendingSub) {
        var mm = scrollMain(); if (mm) mm.scrollTop = 0; window.scrollTo(0, 0);
      }
      spyHold = 0; syncLnb(); setBodyTab();
    });
    // 서버가 보내는 이동 요청 (예: '산출 근거는 방법론에서 확인' 단추)
    if (window.jQuery) jQuery(document).on('shiny:connected', function () {
      Shiny.addCustomMessageHandler('goSection', function (sub) { goTab(sub.split(':')[0].replace(/^sub_/, ''), null, sub); });
    });
  }
  // 현재 상단 탭을 body에 표시 (설정 단추를 시뮬레이션 탭에서만 보이게 하는 데 쓴다)
  function setBodyTab() {
    var a = document.querySelector('.navbar a.nav-link.active[data-value]');
    if (a) document.body.setAttribute('data-tab', a.getAttribute('data-value'));
  }
  // 검색·언어·다크 모드 단추 묶음을 상단 바 오른쪽 끝으로 옮긴다
  function placeTools() {
    var tools = document.getElementById('nav-tools');
    var bar = document.querySelector('.bslib-page-navbar > .navbar > .container-fluid');
    if (tools && bar) { bar.appendChild(tools); tools.classList.add('placed'); }
  }

  // 3) 스크롤을 내리면 상단 바에 scrolled 표시 (50% 투명, style.css)
  function bindBarScroll() {
    var bar = document.querySelector('.bslib-page-navbar > .navbar');
    var m = document.querySelector('.bslib-sidebar-layout > .main');
    if (!bar || !m) return;
    var on = function () { bar.classList.toggle('scrolled', m.scrollTop > 4 || window.scrollY > 4); };
    m.addEventListener('scroll', on, { passive: true }); window.addEventListener('scroll', on, { passive: true });
    document.addEventListener('shown.bs.tab', function () { setTimeout(on, 50); });
    on();
  }
  document.addEventListener('DOMContentLoaded', function () {
    bindBarScroll();
    placeTools();
    addTabChevrons();
    initTheme();
    initLangMenu();
    initSearch();
    bindLnb();
    setBodyTab();
    formatNums();
    buildNavDrops();
    initCarousels();
    bindHome();
    bindParams();
    document.querySelectorAll('.bslib-sidebar-layout > .collapse-toggle').forEach(function (btn) {
      new MutationObserver(labelToggle).observe(btn, { attributes: true, attributeFilter: ['aria-expanded'] });
    });
    var checked = document.querySelector('input[name="lang"]:checked');
    applyLang(checked ? checked.value : 'ko');
  });

  /* ---- 7) 값이 바뀌면 숫자가 이전 값에서 새 값으로 굴러간다 ---- */
  var REDUCED = window.matchMedia && window.matchMedia('(prefers-reduced-motion: reduce)').matches;
  function parseNum(t) {
    var m = String(t).match(/^([\s\S]*?)([+\u2212-]?)(\u20a9?)([\d,]+(?:\.\d+)?)([\s\S]*)$/);
    if (!m) return null;
    var n = m[4], d = n.indexOf('.') < 0 ? 0 : n.length - n.indexOf('.') - 1;
    return { pre: m[1], plus: m[2] === '+', cur: m[3], val: (m[2] === '\u2212' || m[2] === '-' ? -1 : 1) * parseFloat(n.replace(/,/g, '')), d: d, post: m[5] };
  }
  function fmtNum(v, tpl) {
    var a = Math.abs(v).toLocaleString('en-US', { minimumFractionDigits: tpl.d, maximumFractionDigits: tpl.d });
    var sign = v < 0 && +a.replace(/,/g, '') !== 0 ? '\u2212' : (tpl.plus && v > 0 ? '+' : '');
    return tpl.pre + sign + tpl.cur + a + tpl.post;
  }
  function tween(el, fromText, toText) {
    var a = parseNum(fromText), b = parseNum(toText);
    if (REDUCED || !a || !b || a.pre !== b.pre || a.post !== b.post || a.cur !== b.cur || a.val === b.val) return;
    el.textContent = fmtNum(a.val, b);   // 새 값이 한 프레임 먼저 보이지 않도록 이전 값에서 시작
    var t0 = performance.now(), dur = 420;
    var step = function (t) {
      var k = Math.min(1, (t - t0) / dur), e = 1 - Math.pow(1 - k, 3);
      el.textContent = fmtNum(a.val + (b.val - a.val) * e, b);
      if (k < 1) requestAnimationFrame(step); else el.textContent = toText;
    };
    requestAnimationFrame(step);
  }
  var KPI = /^vb_(ps|cs|g|dw)$/, HERO = /^(hero_title|welfare_title)$/;
  function bindTweens() {
    jQuery(document).on('shiny:value', function (e) {
      var el = document.getElementById(e.name);
      if (!el) return;
      if (KPI.test(e.name)) {
        var old = el.textContent;
        setTimeout(function () {
          if (old && old !== el.textContent) {
            tween(el, old, el.textContent);
            var card = el.closest('.kpi-card');
            if (card) { card.classList.remove('updated'); void card.offsetWidth; card.classList.add('updated'); }
          }
        }, 0);
      } else if (HERO.test(e.name)) {
        var olds = [].map.call(el.querySelectorAll('.hl-gov, .hl-dwl'), function (x) { return x.textContent; });
        setTimeout(function () {
          el.querySelectorAll('.hl-gov, .hl-dwl').forEach(function (x, i) { if (olds[i]) tween(x, olds[i], x.textContent); });
        }, 0);
      }
    });
  }

  /* ---- 8) 시작 화면: 첫 계산이 끝나면 걷어 낸다 ---- */
  function hideLoading() {
    var l = document.getElementById('app-loading');
    if (!l || l.classList.contains('done')) return;
    l.classList.add('done');
    setTimeout(function () { if (l.parentNode) l.parentNode.removeChild(l); }, 400);
  }
  setTimeout(hideLoading, 20000);   // 무슨 일이 있어도 20초 뒤에는 걷어 낸다

  if (window.jQuery) {
    bindTweens();
    jQuery(document).one('shiny:idle', function () { setTimeout(hideLoading, 150); });
    jQuery(document).on('shiny:inputchanged', function (e) {
      if (e.name === 'lang') applyLang(e.value);
      else if (document.querySelector('input.param-num[data-for="' + e.name + '"]')) syncNumFromSlider(e.name, e.value);
    });
    jQuery(document).on('shiny:connected', function () {
      var checked = document.querySelector('input[name="lang"]:checked');
      applyLang(checked ? checked.value : 'ko');
      sendTheme();   // 다크 모드로 시작했으면 그래프도 처음부터 어둡게 그린다
      var params = new URLSearchParams(window.location.search);
      try {
        if (!params.has('demo') && window.top !== window) {
          params = new URLSearchParams(window.top.location.search);
        }
      } catch (err) { /* Standalone or cross-origin embedding. */ }
      var demo = params.get('demo');
      if (['introduction', 'pre', 'increase', 'processor'].indexOf(demo) !== -1) {
        Shiny.setInputValue('demo_preset', demo, { priority: 'event' });
      }
    });
  }
})();
