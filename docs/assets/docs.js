// Marcel local docs — shared navigation + rendering helpers.
// Pure JS, no fetch (pages must work over file://). The NAV array below is the
// single source of truth for the sidebar, the mobile nav, and prev/next links:
// to add or rename a page, edit it here and nowhere else.
(function () {
  var NAV = [
    { file: 'index.html',             off: '0000', title: 'Overview' },
    { file: 'bookit-example.html',    off: '0001', title: 'BookIt, the example' },
    { file: 'data-model.html',        off: '0002', title: 'Modeling data' },
    { file: 'reads.html',             off: '0003', title: 'Reads: Db' },
    { file: 'commands.html',          off: '0004', title: 'Writes: commands' },
    { file: 'writer-rules.html',      off: '0005', title: 'Writer-enforced rules' },
    { file: 'authorization.html',     off: '0006', title: 'Authorization' },
    { file: 'effects.html',           off: '0007', title: 'The outside world' },
    { file: 'frontend.html',          off: '0008', title: 'Frontend' },
    { file: 'server-queries.html',    off: '0009', title: 'Server queries' },
    { file: 'i18n.html',              off: '0010', title: 'Language and formatting' },
    { file: 'agent-environment.html', off: '0011', title: "The agent's environment" },
    { file: 'file-map.html',          off: '0012', title: 'App file map' },
    { file: 'guarantees.html',        off: '0013', title: 'The guarantees' }
  ];

  var here = location.pathname.split('/').pop() || 'index.html';
  var idx = NAV.findIndex(function (n) { return n.file === here; });

  // ---- sidebar ----
  function navList(withSubs) {
    var ol = document.createElement('ol');
    NAV.forEach(function (n, i) {
      var li = document.createElement('li');
      var a = document.createElement('a');
      a.href = n.file;
      a.innerHTML = '<span class="noff">' + n.off + '</span>' + n.title;
      if (i === idx) a.className = 'active';
      li.appendChild(a);
      // "on this page" sub-links for the current page, from its h3[id] headings
      if (withSubs && i === idx) {
        var subs = document.querySelectorAll('main h3[id]');
        if (subs.length) {
          var sub = document.createElement('ol');
          Array.prototype.forEach.call(subs, function (h) {
            var sli = document.createElement('li');
            var sa = document.createElement('a');
            sa.href = '#' + h.id;
            sa.textContent = h.textContent.replace(/#$/, '').replace(/^[\d.]+\s*/, '');
            sli.appendChild(sa);
            sub.appendChild(sli);
          });
          li.appendChild(sub);
        }
      }
      ol.appendChild(li);
    });
    return ol;
  }

  var sidebar = document.getElementById('docs-nav');
  if (sidebar) {
    var brand = document.createElement('a');
    brand.className = 'brand';
    brand.href = 'index.html';
    brand.innerHTML = '<span class="b2">append-only docs</span><span class="b1">Marcel Framework</span>';
    sidebar.appendChild(brand);
    sidebar.appendChild(navList(true));
  }

  // ---- mobile nav (shown < 1160px via existing .toc-mobile CSS) ----
  var main = document.querySelector('main');
  if (main) {
    var det = document.createElement('details');
    det.className = 'toc-mobile';
    var sum = document.createElement('summary');
    sum.textContent = 'Marcel docs — navigation';
    det.appendChild(sum);
    det.appendChild(navList(false));
    main.insertBefore(det, main.firstChild);
  }

  // ---- prev / next ----
  if (main && idx !== -1) {
    var pn = document.createElement('div');
    pn.className = 'pagenav';
    if (idx > 0) {
      var p = NAV[idx - 1];
      pn.innerHTML += '<a class="prev" href="' + p.file + '"><span class="dir">← Previous</span>' + p.title + '</a>';
    }
    if (idx < NAV.length - 1) {
      var n = NAV[idx + 1];
      pn.innerHTML += '<a class="next" href="' + n.file + '"><span class="dir">Next →</span>' + n.title + '</a>';
    }
    main.appendChild(pn);
  }

  // ---- tiny Scala highlighter ----
  var re = new RegExp([
    '(\\/\\/[^\\n]*)',                    // 1 comment
    '(\\/\\*[\\s\\S]*?\\*\\/)',           // 2 block comment
    '("(?:\\\\.|[^"\\\\])*")',            // 3 string
    '(@[A-Za-z]\\w*)',                    // 4 annotation
    '\\b(package|import|case|class|object|trait|enum|extends|derives|def|val|var|given|using|override|match|if|then|else|for|yield|new|extension|inline|final|sealed|abstract|type|with|do|while|return|this|true|false|implicit|lazy|private|protected)\\b', // 5 keyword
    '(\\b[A-Z][A-Za-z0-9_]*\\b)',         // 6 type
    '(\\b\\d[\\d_]*(?:\\.\\d+)?[LlFfDd]?\\b)' // 7 number
  ].join('|'), 'g');
  function esc(s) { return s.replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/>/g, '&gt;'); }
  document.querySelectorAll('code.scala').forEach(function (el) {
    var src = el.textContent, out = '', last = 0, m;
    re.lastIndex = 0;
    while ((m = re.exec(src))) {
      out += esc(src.slice(last, m.index));
      var cls = m[1] || m[2] ? 'c' : m[3] ? 's' : m[4] ? 'an' : m[5] ? 'k' : m[6] ? 't' : 'n';
      out += '<span class="' + cls + '">' + esc(m[0]) + '</span>';
      last = m.index + m[0].length;
    }
    out += esc(src.slice(last));
    el.innerHTML = out;
  });

  // ---- heading anchors ----
  function addAnchor(h, id) {
    var a = document.createElement('a');
    a.className = 'hanchor';
    a.href = '#' + id;
    a.textContent = '#';
    a.setAttribute('aria-label', 'Link to this section');
    h.appendChild(a);
  }
  document.querySelectorAll('main section[id]').forEach(function (sec) {
    var h = sec.querySelector('h2');
    if (h) addAnchor(h, sec.id);
  });
  document.querySelectorAll('main h3[id]').forEach(function (h) { addAnchor(h, h.id); });
})();
