# Display language of the Web interface (English / Korean).
#
# Only the screen is translated, in the browser: labels, buttons, guidance and
# messages are looked up in web/ui/i18n_ko.json as they appear. Nothing the
# toolkit produces changes language: manuscripts, generated files, saved
# records, audit rationales and values sent to the server stay as they are.
# Manuscript text shown on screen is marked data-srma-no-i18n and is never
# translated. Text without a dictionary entry is shown in English. Lookup
# order: the whole text, a pattern, sentence by sentence, then known phrases.
#
# Dictionary (UTF-8 JSON):
#   exact     - whole text of an element, whitespace collapsed: English -> Korean
#   patterns  - [regex, template] for text with numbers or names; $1.. are the
#               captured parts, themselves translated when they are known text
#   fragments - phrases replaced inside longer text built from pieces
web_i18n_dictionary <- function(path = file.path(web_root, "web/ui/i18n_ko.json")) {
  d <- tryCatch(jsonlite::read_json(path, simplifyVector = FALSE), error = function(e) NULL)
  if (!is.list(d)) d <- list()
  list(exact = d$exact %||b2% structure(list(), names = character()),
    patterns = d$patterns %||b2% list(), fragments = d$fragments %||b2% structure(list(), names = character()))
}

web_i18n_head <- function(dictionary = web_i18n_dictionary()) {
  json <- as.character(jsonlite::toJSON(dictionary, auto_unbox = TRUE))
  # "</" cannot end the inline script early.
  json <- gsub("</", "<\\/", json, fixed = TRUE)
  shiny::tagList(
    shiny::tags$style(shiny::HTML("
      .srma-lang { display:inline-flex; gap:2px; margin-bottom:8px; border:1px solid #cbd5e1; border-radius:9px; padding:2px; background:#fff; }
      .srma-lang button { border:0; background:transparent; color:#1f5f8b; font-weight:600; font-size:14px; padding:4px 10px; border-radius:7px; cursor:pointer; }
      .srma-lang button.active { background:#2474a8; color:#fff; }
    ")),
    shiny::tags$script(shiny::HTML(paste0("window.SRMA_I18N_KO=", json, ";"))),
    shiny::tags$script(shiny::HTML(web_i18n_js())))
}

# The language switch. Its own labels are never translated.
web_i18n_switch <- function() {
  shiny::div(class = "srma-lang", role = "group", `aria-label` = "Display language", `data-srma-no-i18n` = "1",
    shiny::tags$button(type = "button", `data-lang` = "en", "English"),
    shiny::tags$button(type = "button", `data-lang` = "ko", "한국어"))
}

web_i18n_js <- function() "
(function(){
  if (window.srmaI18n) return;
  var D = window.SRMA_I18N_KO || {};
  var EXACT = D.exact || {};
  var PATTERNS = (D.patterns || []).map(function(p){ try { return [new RegExp('^' + p[0] + '$'), p[1]]; } catch(e) { return null; } }).filter(Boolean);
  var FRAG = Object.keys(D.fragments || {}).sort(function(a, b){ return b.length - a.length; });
  var SKIP = {SCRIPT:1, STYLE:1, TEXTAREA:1, PRE:1, CODE:1, NOSCRIPT:1, svg:1, SVG:1};
  var ATTRS = ['placeholder', 'title', 'aria-label'];
  var lang = 'en';
  try { lang = localStorage.getItem('srma.lang') === 'ko' ? 'ko' : 'en'; } catch(e) {}
  var texts = new Map();   // text node -> {en, ko}
  var attrs = new Map();   // element -> {attr: {en, ko}}

  function norm(s){ return s.replace(/\\s+/g, ' ').trim(); }
  function exact(t){ return Object.prototype.hasOwnProperty.call(EXACT, t) ? EXACT[t] : null; }
  function pattern(t){
    for (var i = 0; i < PATTERNS.length; i++) {
      var m = t.match(PATTERNS[i][0]);
      if (m) return PATTERNS[i][1].replace(/\\$(\\d)/g, function(x, k){ var v = m[+k] || ''; var e = exact(norm(v)); return e === null ? v : e; });
    }
    return null;
  }
  function fragments(t){
    var out = t, hit = false;
    for (var i = 0; i < FRAG.length; i++) {
      if (out.indexOf(FRAG[i]) >= 0) { out = out.split(FRAG[i]).join(D.fragments[FRAG[i]]); hit = true; }
    }
    return hit ? out : null;
  }
  function one(t){ var k = exact(t); return k === null ? pattern(t) : k; }
  // Text joined from several known sentences is translated sentence by sentence.
  function sentences(t){
    var parts = t.split(/(?<=[.!?:)])\\s+(?=[A-Z(])/);
    if (parts.length < 2) return null;
    var hit = false, out = parts.map(function(p){ var k = one(p); if (k !== null) { hit = true; return k; } return p; });
    return hit ? out.join(' ') : null;
  }
  function translate(s){
    var t = norm(s);
    if (!t || !/[A-Za-z]/.test(t)) return null;
    var k = one(t);
    if (k === null) k = sentences(t);
    if (k === null) k = fragments(t);
    if (k === null) return null;
    var lead = s.match(/^\\s*/)[0], tail = s.match(/\\s*$/)[0];
    return lead + k + tail;
  }
  window.srmaTranslate = function(s){ if (lang !== 'ko' || typeof s !== 'string') return s; var k = translate(s); return k === null ? s : k; };
  function skipped(el){
    for (; el && el.nodeType === 1; el = el.parentNode) {
      if (SKIP[el.tagName] || el.isContentEditable) return true;
      if (el.hasAttribute('data-srma-no-i18n') || (el.classList && el.classList.contains('srma-no-i18n'))) return true;
    }
    return false;
  }
  function doText(node){
    var rec = texts.get(node), v = node.nodeValue;
    if (rec && v === rec.ko) return;
    if (rec && v === rec.en && lang === 'en') return;
    if (lang !== 'ko') { if (rec) texts.delete(node); return; }
    if (skipped(node.parentNode)) return;
    var k = translate(v);
    if (k === null || k === v) { texts.delete(node); return; }
    texts.set(node, {en: v, ko: k});
    node.nodeValue = k;
  }
  function doAttrs(el){
    if (skipped(el)) return;
    var rec = attrs.get(el) || {};
    ATTRS.concat(el.tagName === 'INPUT' && /^(button|submit)$/i.test(el.type) ? ['value'] : []).forEach(function(a){
      if (!el.hasAttribute(a)) return;
      var v = el.getAttribute(a), r = rec[a];
      if (r && v === r.ko) return;
      var k = lang === 'ko' ? translate(v) : null;
      if (k !== null && k !== v) { rec[a] = {en: v, ko: k}; el.setAttribute(a, k); } else delete rec[a];
    });
    attrs.set(el, rec);
  }
  function walk(root){
    if (!root) return;
    if (root.nodeType === 3) { doText(root); return; }
    if (root.nodeType !== 1 || SKIP[root.tagName]) return;
    doAttrs(root);
    var w = document.createTreeWalker(root, NodeFilter.SHOW_TEXT | NodeFilter.SHOW_ELEMENT, {
      acceptNode: function(n){ return n.nodeType === 1 && SKIP[n.tagName] ? NodeFilter.FILTER_REJECT : NodeFilter.FILTER_ACCEPT; }});
    var n;
    while ((n = w.nextNode())) { if (n.nodeType === 3) doText(n); else doAttrs(n); }
  }
  function restore(){
    texts.forEach(function(r, node){ if (node.nodeValue === r.ko) node.nodeValue = r.en; });
    texts.clear();
    attrs.forEach(function(rec, el){ Object.keys(rec).forEach(function(a){ if (el.getAttribute(a) === rec[a].ko) el.setAttribute(a, rec[a].en); }); });
    attrs.clear();
  }
  var queue = [], scheduled = false;
  function flush(){ scheduled = false; var q = queue; queue = []; q.forEach(walk); }
  var observer = new MutationObserver(function(muts){
    if (lang !== 'ko') return;
    muts.forEach(function(m){
      if (m.type === 'characterData') queue.push(m.target);
      else if (m.type === 'attributes') queue.push(m.target);
      else for (var i = 0; i < m.addedNodes.length; i++) queue.push(m.addedNodes[i]);
    });
    if (!scheduled) { scheduled = true; (window.requestAnimationFrame || setTimeout)(flush); }
  });
  function mark(){
    document.documentElement.setAttribute('lang', lang);
    document.querySelectorAll('.srma-lang button').forEach(function(b){ b.classList.toggle('active', b.getAttribute('data-lang') === lang); });
    if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue('srma_ui_lang', lang);
  }
  function set(l){
    lang = l === 'ko' ? 'ko' : 'en';
    try { localStorage.setItem('srma.lang', lang); } catch(e) {}
    if (lang === 'ko') walk(document.body); else restore();
    mark();
  }
  // Browser dialogs raised by the page's own scripts follow the language too.
  var nativeConfirm = window.confirm, nativeAlert = window.alert;
  window.confirm = function(m){ return nativeConfirm.call(window, window.srmaTranslate(String(m))); };
  window.alert = function(m){ return nativeAlert.call(window, window.srmaTranslate(String(m))); };
  document.addEventListener('click', function(ev){
    var b = ev.target.closest && ev.target.closest('.srma-lang button');
    if (b) set(b.getAttribute('data-lang'));
  });
  function start(){
    observer.observe(document.body, {childList: true, subtree: true, characterData: true, attributes: true, attributeFilter: ATTRS.concat(['value'])});
    set(lang);
  }
  document.addEventListener('shiny:connected', mark);
  if (document.body) start(); else document.addEventListener('DOMContentLoaded', start);
  window.srmaI18n = {set: set, lang: function(){ return lang; }};
})();
"
