/* prelum.js --- the conveniences of manuals built by Prelum, in any theme.

   Copyright (C) 2026 Paul H. McClelland
   SPDX-License-Identifier: GPL-3.0-or-later

   Prelum is free software: it may be redistributed and modified under
   the terms of the GNU General Public License, version 3 or later, whose
   text is in the file LICENSE of Prelum's repository.

   A search of the manual's indices and headings; the section being read
   marked in the sidebar; Info's keys, n and p for the next and previous
   chapters, t for the first page, and i or / for the search; and a
   button that copies an example.  The pages are whole without it.  */

(function () {
  "use strict";

  var sidebar = document.getElementById("pr-sidebar");
  if (!sidebar) return;

  /* The current chapter in sight in the sidebar. */
  var current = sidebar.querySelector(".pr-current");
  if (current && current.offsetTop > sidebar.clientHeight * 0.6) {
    sidebar.scrollTop = current.offsetTop - sidebar.clientHeight * 0.25;
  }

  /* Search ---------------------------------------------------------- */

  var box = sidebar.querySelector(".pr-search");
  var input = document.getElementById("pr-search-input");
  var list = document.getElementById("pr-search-results");
  var entries = null, active = -1, shown = [];

  function load(then) {
    if (entries) { then(); return; }
    if (load.pending) { load.pending.push(then); return; }
    load.pending = [then];
    var script = document.createElement("script");
    script.src = "search-index.js";
    script.onload = function () {
      entries = (window.prelumIndex || []).map(function (e) {
        return { term: e[0], href: e[1], context: e[2], kind: e[3], key: e[0].toLowerCase() };
      });
      load.pending.forEach(function (f) { f(); });
      load.pending = null;
    };
    document.head.appendChild(script);
  }

  function rank(query) {
    var words = query.toLowerCase().split(/\s+/).filter(Boolean);
    if (!words.length) return [];
    var whole = words.join(" "), found = [];
    entries.forEach(function (e) {
      var score = 0;
      for (var i = 0; i < words.length; i++) {
        var at = e.key.indexOf(words[i]);
        if (at < 0) return;
        /* A word that begins the term, or a word of it, ranks first. */
        score += at === 0 ? 0 : /[^a-z0-9]/.test(e.key.charAt(at - 1)) ? 1 : 3;
      }
      if (e.key === whole) score -= 4;
      if (e.kind === "chapter" || e.kind === "section") score -= 0.5;
      found.push([score + e.key.length / 200, e]);
    });
    found.sort(function (a, b) { return a[0] - b[0]; });
    return found.slice(0, 24).map(function (f) { return f[1]; });
  }

  function text(tag, cls, content) {
    var el = document.createElement(tag);
    if (cls) el.className = cls;
    el.textContent = content;
    return el;
  }

  function render() {
    list.textContent = "";
    active = -1;
    if (!input.value.trim()) { shown = []; return; }
    shown = rank(input.value);
    if (!shown.length) {
      list.appendChild(text("li", "pr-search-none", "Nothing in the indexes matches."));
      return;
    }
    shown.forEach(function (e, i) {
      var li = document.createElement("li");
      li.setAttribute("role", "option");
      var a = document.createElement("a");
      a.href = e.href;
      a.appendChild(text("span", "pr-result-term", e.term));
      var context = text("span", "pr-result-context", e.context);
      context.insertBefore(text("span", "pr-result-kind", e.kind), context.firstChild);
      a.appendChild(context);
      a.addEventListener("mousemove", function () { select(i); });
      li.appendChild(a);
      list.appendChild(li);
    });
  }

  function select(i) {
    var items = list.querySelectorAll("li[role=option]");
    if (!items.length) return;
    if (active >= 0 && items[active]) items[active].classList.remove("pr-active");
    active = (i + items.length) % items.length;
    items[active].classList.add("pr-active");
    items[active].scrollIntoView({ block: "nearest" });
  }

  if (box && input && list) {
    box.hidden = false;
    input.addEventListener("focus", function () { load(render); });
    input.addEventListener("input", function () { load(render); });
    input.addEventListener("keydown", function (event) {
      if (event.key === "ArrowDown") { select(active + 1); event.preventDefault(); }
      else if (event.key === "ArrowUp") { select(active - 1); event.preventDefault(); }
      else if (event.key === "Enter") {
        var chosen = shown[active >= 0 ? active : 0];
        if (chosen) window.location.href = chosen.href;
        event.preventDefault();
      } else if (event.key === "Escape") {
        input.value = ""; render(); input.blur();
      }
    });
  }

  /* Keys ------------------------------------------------------------ */

  /* The keys are named at the foot of the sidebar, since they work only
     with this script. */
  var hint = document.createElement("p");
  hint.className = "pr-keys";
  /* Two keys to a line: those that turn the page, then those that
     leave it for the contents or the index. */
  [["n", "next"], ["p", "previous"], ["t", "contents"], ["i", "index"]].forEach(function (k, i) {
    if (i === 2) hint.appendChild(document.createElement("br"));
    else if (i) hint.appendChild(document.createTextNode(" \u00b7 "));
    hint.appendChild(text("kbd", "", k[0]));
    hint.appendChild(document.createTextNode(" " + k[1]));
  });
  sidebar.appendChild(hint);

  /* The menu of narrow screens, from the keyboard. */
  var menu = document.querySelector(".pr-menu");
  var toggle = document.getElementById("pr-nav-toggle");
  if (menu && toggle) {
    menu.setAttribute("role", "button");
    menu.setAttribute("tabindex", "0");
    menu.setAttribute("aria-controls", "pr-sidebar");
    var expanded = function () { menu.setAttribute("aria-expanded", toggle.checked ? "true" : "false"); };
    toggle.addEventListener("change", expanded);
    menu.addEventListener("keydown", function (event) {
      if (event.key === "Enter" || event.key === " ") {
        toggle.checked = !toggle.checked;
        toggle.dispatchEvent(new Event("change"));
        event.preventDefault();
      }
    });
    expanded();
  }

  document.addEventListener("keydown", function (event) {
    var target = event.target;
    if (event.altKey || event.ctrlKey || event.metaKey || event.defaultPrevented) return;
    if (target && (target.isContentEditable || /^(INPUT|TEXTAREA|SELECT)$/.test(target.tagName))) return;
    var link;
    switch (event.key) {
    case "/": case "i":
      if (input && box && !box.hidden) {
        if (toggle && window.getComputedStyle(sidebar).transform !== "none") {
          toggle.checked = true;
          toggle.dispatchEvent(new Event("change"));
        }
        input.focus(); input.select(); event.preventDefault();
      }
      break;
    case "n": link = document.querySelector(".pr-pager a[rel=next]"); break;
    case "p": link = document.querySelector(".pr-pager a[rel=prev]"); break;
    case "t": window.location.href = "index.html"; break;
    }
    if (link) window.location.href = link.href;
  });

  /* The section being read ------------------------------------------ */

  var links = Array.prototype.slice.call(sidebar.querySelectorAll(".pr-current .pr-toc-sections a"));
  var targets = links.map(function (a) {
    var hash = a.getAttribute("href").split("#")[1];
    return hash ? document.getElementById(decodeURIComponent(hash)) : null;
  });
  if (targets.some(Boolean)) {
    var queued = false;
    var mark = function () {
      queued = false;
      var index = -1;
      targets.forEach(function (t, i) {
        if (t && t.getBoundingClientRect().top < window.innerHeight * 0.3) index = i;
      });
      links.forEach(function (a, i) { a.parentNode.classList.toggle("pr-active", i === index); });
    };
    var queue = function () {
      if (!queued) { queued = true; window.requestAnimationFrame(mark); }
    };
    window.addEventListener("scroll", queue, { passive: true });
    window.addEventListener("resize", queue);
    mark();
  }

  /* On narrow screens, a link within the page closes the contents. */
  sidebar.addEventListener("click", function (event) {
    var a = event.target.closest && event.target.closest("a");
    if (a && toggle && a.hash && a.pathname === window.location.pathname) {
      toggle.checked = false;
      toggle.dispatchEvent(new Event("change"));
    }
  });

  /* Copying an example ---------------------------------------------- */

  if (navigator.clipboard && window.isSecureContext) {
    document.querySelectorAll("div.example > pre").forEach(function (pre) {
      var button = text("button", "pr-copy", "Copy");
      button.type = "button";
      button.addEventListener("click", function () {
        navigator.clipboard.writeText(pre.innerText).then(function () {
          button.textContent = "Copied";
          setTimeout(function () { button.textContent = "Copy"; }, 1400);
        });
      });
      pre.parentNode.appendChild(button);
    });
  }
})();
