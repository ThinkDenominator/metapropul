/* metapropul app: view behaviour (presentation only).
 *
 * Applies the host's display settings (profile, theme, top bar), and gives
 * every result card the D4.0 result header actions: the card's own
 * Customise, Export and Code, then Fit, Focus and View alone.
 * Nothing here talks to Shiny: no input is set, so no result, default or
 * exported file can depend on these choices. Preferences are remembered in
 * the browser (localStorage) when it allows; otherwise they last the session.
 */
(function () {
  "use strict";

  var root = document.documentElement;
  var store = {
    get: function (k) { try { return window.localStorage.getItem(k); } catch (e) { return null; } },
    set: function (k, v) { try { window.localStorage.setItem(k, v); } catch (e) { /* private mode */ } }
  };

  // ---- Host settings: URL first (?profile=ondru&theme=dark&topbar=0), then
  // the options read in R (window.mpHost), then the defaults.
  var host = window.mpHost || {};
  // Interface text comes from the app's strings table (R/gui-strings.R).
  var TEXT = Object.assign({
    focus_on: "Focus results", focus_off: "Show setup",
    focus_title_on: "Hide the setup panels and give the results the full width",
    focus_title_off: "Show the setup panels again", shortcut_focus: "Ctrl+Shift+F",
    alone_open: "View this result alone (Esc to return)", alone_close: "Return to the page (Esc)",
    alone_aria: "View this result alone", fit: "Fit", fit_title: "Fit the result to the space (screen only)",
    focus: "Focus", alone: "View alone"
  }, host.text || {});
  var query = new URLSearchParams(window.location.search);
  var PROFILES = ["standalone", "rstudio", "ondru"];
  var THEMES = ["system", "light", "dark"];
  var profile = String(query.get("profile") || host.profile || "standalone").toLowerCase();
  if (PROFILES.indexOf(profile) < 0) profile = "standalone";
  var theme = String(query.get("theme") || host.theme || "system").toLowerCase();
  if (THEMES.indexOf(theme) < 0) theme = "system";
  var topbar;
  if (query.has("topbar")) topbar = !/^(0|false|no|off)$/i.test(query.get("topbar"));
  else if (host.topbar === true || host.topbar === false) topbar = host.topbar;
  else topbar = profile !== "ondru";   // Ondru: one compact bar by default
  // "view alone": shown in the page, or handed to the host ("host").
  var alone = String(query.get("alone") || host.alone || "page").toLowerCase();
  if (alone !== "host") alone = "page";

  root.classList.add("mp-profile-" + profile);
  root.classList.toggle("mp-no-topbar", !topbar);

  var darkQuery = window.matchMedia ? window.matchMedia("(prefers-color-scheme: dark)") : null;
  function applyTheme() {
    var dark = theme === "dark" || (theme === "system" && darkQuery && darkQuery.matches);
    root.setAttribute("data-mp-theme", dark ? "dark" : "light");
  }
  applyTheme();
  if (darkQuery) {
    if (darkQuery.addEventListener) darkQuery.addEventListener("change", applyTheme);
    else if (darkQuery.addListener) darkQuery.addListener(applyTheme);
  }

  // Shiny measures plot outputs on resize; announce layout changes.
  function relayout() {
    window.requestAnimationFrame(function () {
      window.dispatchEvent(new Event("resize"));
      fitTables();
    });
  }

  // ---- Results focus mode: hides the setup panels; never changed by Run.
  function setFocus(on, persist) {
    on = !!on;
    root.classList.toggle("mp-focus", on);
    document.querySelectorAll(".gta-tb-focus").forEach(function (btn) {
      btn.setAttribute("aria-pressed", on ? "true" : "false");
      btn.title = (on ? TEXT.focus_title_off : TEXT.focus_title_on) + " (" + TEXT.shortcut_focus + ")";
    });
    if (persist !== false) store.set("metapropul.focus", on ? "1" : "0");
    relayout();
  }

  // ---- Screen zoom of the results: Fit width / 100 / 125 / 150 %. The Fit
  // button of the result header switches between "fit" and "100"; 125 and
  // 150 remain for hosts (metapropulView.setZoom, window message).
  var ZOOMS = ["fit", "100", "125", "150"];
  function setZoom(z, persist) {
    z = String(z);
    if (ZOOMS.indexOf(z) < 0) z = "fit";
    root.setAttribute("data-mp-zoom", z);
    document.querySelectorAll(".gta-tb-fit").forEach(function (b) {
      b.setAttribute("aria-pressed", z === "fit" ? "true" : "false");
    });
    if (persist !== false) store.set("metapropul.zoom", z);
    relayout();
  }

  // In "Fit width", a table wider than its card is scaled down to fit (plot
  // images scale with CSS max-width: 100%); at the fixed zoom levels both keep
  // their size and scroll inside their own container, never cropped.
  function fitTables() {
    var fit = root.getAttribute("data-mp-zoom") === "fit";
    document.querySelectorAll(".mp-results table, .mp-result-card table").forEach(function (t) {
      if (t.closest(".mp-code, .mp-inspect-table")) return;
      t.style.zoom = "";
      if (!fit) return;
      var box = t.parentElement;
      if (!box) return;
      var avail = box.clientWidth, need = t.scrollWidth;
      if (avail > 0 && need > avail + 1) t.style.zoom = String(Math.max(0.6, avail / need));
    });
  }

  // ---- Result header actions (D4.0): Customise, Export, Code | Fit, Focus,
  // View alone. The card's own Customise, Export and Code buttons are kept
  // (same ids and popovers); they are only ordered and given the D4.0 look.
  // Fit, Focus and View alone are plain buttons that never reach the R session.
  function viewButton(cls, icon, label, title) {
    var b = document.createElement("button");
    b.type = "button";
    b.className = "gta-tb " + cls;
    b.title = title;
    b.setAttribute("aria-label", label);
    b.innerHTML = '<i class="fa-solid ' + icon + '" aria-hidden="true"></i><span class="gta-tb-label">' + label + "</span>";
    return b;
  }
  var ICONS = { customise: "fa-sliders", export: "fa-download", code: "fa-code" };
  function actionKind(node) {
    var btn = node.matches && node.matches("button, a") ? node : node.querySelector && node.querySelector("button, a");
    if (!btn) return null;
    if (btn.classList.contains("mp-tb-customise")) return "customise";
    var key = ((btn.id || "") + " " + btn.textContent).toLowerCase();
    if (/(^|_)code_|\bcode\b/.test(key)) return "code";
    if (/export|download/.test(key)) return "export";
    return null;
  }
  var ORDER = { customise: 1, export: 2, code: 3 };
  function styleAction(node, kind) {
    var btn = node.matches("button, a") ? node : node.querySelector("button, a");
    node.style.order = String(ORDER[kind] || 2);
    if (!btn || btn.classList.contains("gta-tb")) return;
    btn.classList.add("gta-tb");
    if (!btn.querySelector("i, svg")) {
      var text = btn.textContent.trim();
      btn.textContent = "";
      btn.insertAdjacentHTML("beforeend", '<i class="fa-solid ' + ICONS[kind] + '" aria-hidden="true"></i>');
      var span = document.createElement("span");
      span.className = "gta-tb-label";
      span.textContent = text;
      btn.appendChild(span);
      if (kind === "export") btn.insertAdjacentHTML("beforeend", '<i class="fa-solid fa-caret-down gta-caret" aria-hidden="true"></i>');
      if (!btn.getAttribute("aria-label")) btn.setAttribute("aria-label", text);
    }
  }
  function decorateCards(scope) {
    (scope || document).querySelectorAll(".mp-results .card, .mp-result-card").forEach(function (card) {
      // Every tool group of the card (header, or above a tab's result).
      card.querySelectorAll(".mp-card-tools").forEach(function (group) {
        group.classList.add("gta-result-actions");
        Array.prototype.forEach.call(group.children, function (node) {
          if (node.classList.contains("mp-card-tools")) return;
          var kind = actionKind(node);
          if (kind) styleAction(node, kind);
        });
      });
      var header = card.querySelector(":scope > .card-header");
      if (!header || header.querySelector(".mp-expand")) return;
      var tools = header.querySelector(".mp-card-tools");
      if (!tools) {
        tools = document.createElement("div");
        tools.className = "mp-card-tools gta-result-actions";
        var row = header.querySelector(".mp-card-header-row");
        (row || header).appendChild(tools);
      }
      tools.setAttribute("role", "toolbar");
      var sep = document.createElement("span");
      sep.className = "gta-ra-sep";
      sep.setAttribute("aria-hidden", "true");
      var zoom = root.getAttribute("data-mp-zoom");
      var fit = viewButton("gta-tb-fit", "fa-left-right", TEXT.fit, TEXT.fit_title);
      fit.setAttribute("aria-pressed", zoom === "fit" ? "true" : "false");
      var focusOn = root.classList.contains("mp-focus");
      var focus = viewButton("gta-tb-focus", "fa-up-right-and-down-left-from-center", TEXT.focus,
        (focusOn ? TEXT.focus_title_off : TEXT.focus_title_on) + " (" + TEXT.shortcut_focus + ")");
      focus.setAttribute("aria-pressed", focusOn ? "true" : "false");
      var x = viewButton("mp-expand", "fa-expand", TEXT.alone, TEXT.alone_open);
      x.setAttribute("aria-label", TEXT.alone_aria);
      [sep, fit, focus, x].forEach(function (n) { n.style.order = "9"; tools.appendChild(n); });
    });
  }
  function setAlone(card, on) {
    document.querySelectorAll(".mp-card-alone").forEach(function (c) {
      if (c !== card) c.classList.remove("mp-card-alone");
    });
    if (card) card.classList.toggle("mp-card-alone", on);
    var any = !!document.querySelector(".mp-card-alone");
    root.classList.toggle("mp-has-alone", any);
    document.querySelectorAll(".mp-expand").forEach(function (b) {
      var c = b.closest(".card");
      var alone = c && c.classList.contains("mp-card-alone");
      var i = b.querySelector("i");
      if (i) i.className = "fa-solid " + (alone ? "fa-compress" : "fa-expand");
      b.setAttribute("aria-pressed", alone ? "true" : "false");
      b.title = alone ? TEXT.alone_close : TEXT.alone_open;
    });
    relayout();
  }

  // ---- Fold the top bar into the stage bar (host option or Ondru).
  function foldTopbar() {
    if (topbar) return;
    var row = document.querySelector(".mp-stagebar-row");
    if (!row || row.getAttribute("data-mp-folded")) return;
    var modes = document.getElementById("mode_switch");
    var actions = document.querySelector(".mp-topbar-actions");
    if (modes) { modes.classList.add("mp-folded-modes"); row.insertBefore(modes, row.firstChild); }
    if (actions) { actions.classList.add("mp-folded-actions"); row.appendChild(actions); }
    row.setAttribute("data-mp-folded", "1");
  }

  // Hand one result to the host so it can open it in a window of its own:
  // window.metapropulHost.openResult(payload) when the host injected it, and
  // a window message {metapropul: {event: "open-result", ...}} to a parent
  // frame. The HTML is self-contained (images are data URIs); `stylesheet`
  // is the app's own CSS. Presentation only.
  function sendToHost(card) {
    var header = card.querySelector(":scope > .card-header");
    var payload = {
      event: "open-result",
      title: header ? header.textContent.replace(/\s+/g, " ").trim() : "",
      html: card.outerHTML,
      stylesheet: new URL("metapropul.css", window.location.href).href
    };
    var handled = false;
    if (window.metapropulHost && typeof window.metapropulHost.openResult === "function") {
      try { window.metapropulHost.openResult(payload); handled = true; } catch (e) { handled = false; }
    }
    if (window.parent && window.parent !== window) {
      window.parent.postMessage({ metapropul: payload }, "*");
      handled = true;
    }
    window.dispatchEvent(new CustomEvent("metapropul:open-result", { detail: payload }));
    if (!handled) setAlone(card, true);   // no host listening: show it in the page
  }

  function init() {
    foldTopbar();
    setZoom(store.get("metapropul.zoom") || "fit", false);
    setFocus(store.get("metapropul.focus") === "1", false);
    decorateCards();

    document.addEventListener("click", function (e) {
      var t = e.target.closest ? e.target : null;
      if (!t) return;
      if (t.closest(".gta-tb-focus")) { setFocus(!root.classList.contains("mp-focus")); return; }
      if (t.closest(".gta-tb-fit")) { setZoom(root.getAttribute("data-mp-zoom") === "fit" ? "100" : "fit"); return; }
      var x = t.closest(".mp-expand");
      if (x) {
        var card = x.closest(".card");
        if (alone === "host" && !card.classList.contains("mp-card-alone")) { sendToHost(card); return; }
        setAlone(card, !card.classList.contains("mp-card-alone"));
      }
    });

    document.addEventListener("keydown", function (e) {
      if (e.ctrlKey && e.shiftKey && !e.altKey && !e.metaKey && (e.key === "F" || e.key === "f" || e.code === "KeyF")) {
        e.preventDefault();
        setFocus(!root.classList.contains("mp-focus"));
      } else if (e.key === "Escape" && !document.querySelector(".modal.show, .popover.show")) {
        // Esc leaves View alone first, then Focus (standard sections 7 and 11).
        if (document.querySelector(".mp-card-alone")) setAlone(null, false);
        else if (root.classList.contains("mp-focus")) setFocus(false);
      }
    });

    // Result cards are rendered by Shiny after the page loads.
    if (window.MutationObserver) {
      var pending = false;
      new MutationObserver(function () {
        if (pending) return;
        pending = true;
        window.requestAnimationFrame(function () { pending = false; decorateCards(); fitTables(); });
      }).observe(document.body, { childList: true, subtree: true });
    }
    window.addEventListener("resize", function () { fitTables(); });

    // A host page can set the theme or focus mode at run time:
    // iframe.contentWindow.postMessage({metapropul: {theme: "dark", focus: true}}, "*")
    window.addEventListener("message", function (e) {
      var m = e && e.data && e.data.metapropul;
      if (!m) return;
      if (typeof m.theme === "string" && THEMES.indexOf(m.theme) >= 0) { theme = m.theme; applyTheme(); }
      if (typeof m.focus === "boolean") setFocus(m.focus);
      if (typeof m.zoom === "string") setZoom(m.zoom);
    });
  }

  if (document.readyState === "loading") document.addEventListener("DOMContentLoaded", init);
  else init();

  // Exposed for tests and hosts; presentation only.
  window.metapropulView = { setFocus: setFocus, setZoom: setZoom, setAlone: setAlone, sendToHost: sendToHost,
    profile: function () { return profile; }, theme: function () { return root.getAttribute("data-mp-theme"); } };
})();
