// Every page's scripts, loaded with `defer', hence run once the page is parsed.  See AlBasmala.org.

// tooltips.js shows a word's <template>; so we move there each `title', which the browser would show in a box of its own.
// We run before tooltips.js awakens, on DOMContentLoaded.
function useTooltipBox(word) {
  if (!word.querySelector(':scope > template')) {
    var tip = document.createElement('template');
    tip.innerHTML = word.title; // Not as text: holy-books' verses, by way of example, have <em> and <br>.
    word.append(tip);
  }
  // Screen readers name a link around a lone image by its title.
  if (!word.textContent.trim()) word.setAttribute('aria-label', word.title);
  word.removeAttribute('title');
  if (word.tabIndex < 0) word.tabIndex = 0; // So keyboards reach it, too.
}
document.querySelectorAll('.tooltip[title]').forEach(useTooltipBox);

// The filter box: shows only the cards that contain every word in it.
(function () {
  var box = document.getElementById('card-filter'), cards = Array.from(document.getElementsByClassName('card'));
  if (!box) return;
  function filter() {
    var words = box.value.toLowerCase().split(/\s+/).filter(Boolean), shown = 0;
    cards.forEach(function (card) {
      card.hidden = words.length ? !words.every(function (w) { return card.dataset.search.includes(w); })
                                 : 'tucked' in card.dataset;
      if (!card.hidden) shown++;
    });
    document.getElementById('card-filter-none').hidden = shown > 0;
  }
  box.addEventListener('input', filter);
  window.addEventListener('pageshow', filter); // The back button restores the box's text.
})();

// Packs a newspaper's cards like bricks, giving each as many 1px rows as it is tall; see __style.org.
(function () {
  var page = document.querySelector('.newspaper:not(.read-next *)'), gap = 26;
  if (!page || !window.ResizeObserver) return;
  page.classList.add('packed');
  var watch = new ResizeObserver(function (entries) {
    entries.forEach(function (e) { e.target.style.gridRowEnd = 'span ' + Math.ceil(e.target.offsetHeight + gap); });
  });
  Array.from(page.children).forEach(function (card) { watch.observe(card); });
})();

// The mark ending each page: a green ✓ when CI's last run passed, a red ✗ when it failed.
(function () {
  var mark = document.getElementById('site-status'), repo = 'alhassy/alhassy.github.io', key = 'site-status';
  if (!mark) return;
  function show(ok) {
    mark.className   = 'tooltip ' + (ok ? 'fresh' : 'stale');
    mark.textContent = ok ? '✓' : '✗';
    mark.title       = ok ? 'This page is up to date.'
                          : 'Oh no, this page is out of date, please contact me to fix it!';
    mark.href        = 'https://github.com/' + repo + (ok ? '/actions/workflows/ci.yml' : '/issues/new');
    mark.setAttribute('aria-label', mark.title);
    useTooltipBox(mark);
    mark.hidden      = false;
  }
  try {
    var last = JSON.parse(localStorage.getItem(key));
    if (last && Date.now() - last.at < 600000) { show(last.ok); return; }
  } catch (e) {}
  fetch('https://api.github.com/repos/' + repo + '/actions/workflows/ci.yml/runs?branch=master&status=completed&per_page=10')
    .then(function (reply) { return reply.ok ? reply.json() : Promise.reject(reply.status); })
    .then(function (json) {
      // Cancelled runs say nothing about the site.
      var run = json.workflow_runs.find(function (r) { return /^(success|failure|timed_out|startup_failure)$/.test(r.conclusion); });
      if (!run) return;
      var ok = run.conclusion === 'success';
      show(ok);
      try { localStorage.setItem(key, JSON.stringify({ok: ok, at: Date.now()})); } catch (e) {}
    })
    .catch(function () {});
})();

// Hovering over a reference to a line of code highlights that line; Org's exported links call these two.
/*
@licstart  The following is the entire license notice for the
JavaScript code in this tag.

Copyright (C) 2012-2020 Free Software Foundation, Inc.

The JavaScript code in this tag is free software: you can
redistribute it and/or modify it under the terms of the GNU
General Public License (GNU GPL) as published by the Free Software
Foundation, either version 3 of the License, or (at your option)
any later version.  The code is distributed WITHOUT ANY WARRANTY;
without even the implied warranty of MERCHANTABILITY or FITNESS
FOR A PARTICULAR PURPOSE.  See the GNU GPL for more details.

As additional permission under GNU GPL version 3 section 7, you
may distribute non-source (e.g., minimized or compacted) forms of
that code without the copy of the GNU GPL normally required by
section 4, provided you include this license notice and a URL
through which recipients can access the Corresponding Source.


@licend  The above is the entire license notice
for the JavaScript code in this tag.
*/
 function CodeHighlightOn(elem, id)
 {
   var target = document.getElementById(id);
   if(null != target) {
     elem.cacheClassElem = elem.className;
     elem.cacheClassTarget = target.className;
     target.className = "code-highlighted";
     elem.className   = "code-highlighted";
   }
 }
 function CodeHighlightOff(elem, id)
 {
   var target = document.getElementById(id);
   if(elem.cacheClassElem)
     elem.className = elem.cacheClassElem;
   if(elem.cacheClassTarget)
     target.className = elem.cacheClassTarget;
 }
