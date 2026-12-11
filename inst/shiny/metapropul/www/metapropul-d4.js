/* metapropul: Think Denominator GUI standard D4.0 layout script.
 *
 * Adapted from the D4.0 reference kit 03-d4-layout.js (gtregression tag
 * td-gui-d4.0-reference, commit f6767b4): workspace-width breakpoints,
 * result-header compaction, the Customise panel in place with its count of
 * unapplied changes, and the Options badge. It only measures and toggles
 * classes on existing elements. Opening or closing a panel sets no Shiny
 * input; the panel's own Apply and Reset buttons are the module's existing
 * inputs, which redraw the stored result (nothing is refitted).
 */
(function () {
  "use strict";
  var root = document.documentElement;
  function all(sel, scope) { return Array.prototype.slice.call((scope || document).querySelectorAll(sel)); }

  // ---- Measurements: workspace width and result-header room ---------------
  function measure() {
    var main = document.querySelector(".gtw-main");
    if (main) {
      var w = main.clientWidth;
      var size = w >= 1100 ? "l" : w >= 900 ? "m" : w >= 640 ? "s" : "xs";
      main.setAttribute("data-td-w", size);
      if (root.getAttribute("data-td-w") !== size) root.setAttribute("data-td-w", size);
    }
    // Icons only when the labels would crowd the card title.
    all(".gta-result-actions").forEach(function (acts) {
      var row = acts.parentElement;
      if (!row || !acts.offsetParent) return;
      if (!acts.classList.contains("gta-ra-compact")) acts.__fullW = acts.scrollWidth;
      var title = row.firstElementChild && row.firstElementChild !== acts ? row.firstElementChild.scrollWidth : 0;
      acts.classList.toggle("gta-ra-compact", row.clientWidth < title + (acts.__fullW || 0) + 24);
    });
    var top = document.querySelector(".mp-main");
    if (top) root.style.setProperty("--mp-chrome-h", Math.round(top.getBoundingClientRect().top + 16) + "px");
  }
  var measureQueued = false;
  function schedule() {
    if (measureQueued) return;
    measureQueued = true;
    window.requestAnimationFrame(function () { measureQueued = false; measure(); });
  }
  if (window.ResizeObserver) {
    var ro = new ResizeObserver(schedule);
    var watch = function () {
      all(".gtw-main, .gta-result-actions").forEach(function (n) {
        if (!n.__tdObserved) { n.__tdObserved = true; ro.observe(n); }
      });
    };
  } else {
    var watch = function () {};
    window.addEventListener("resize", schedule);
  }

  // ---- Customise panel in place --------------------------------------------
  // The open state lives on the stage's .mp-results container, which is not
  // re-rendered, so the panel stays open across runs of the same stage.
  function panelFor(btn) { return document.getElementById(btn.getAttribute("data-mp-customise")); }
  function setPressed(results, on) {
    all(".mp-tb-customise", results).forEach(function (b) { b.setAttribute("aria-pressed", on ? "true" : "false"); });
  }
  var returnTo = null;
  function custSet(results, on, btn) {
    if (!results) return;
    results.classList.toggle("gta-cust-open", on);
    root.classList.toggle("gta-cust-docked", !!document.querySelector(".mp-results.gta-cust-open"));
    setPressed(results, on);
    var panel = results.querySelector("aside.gta-customise");
    if (panel) { figCount(panel); if (window.jQuery) jQuery(panel).trigger("shown"); }
    window.dispatchEvent(new Event("resize"));
    schedule();
    if (on) {
      returnTo = btn || null;
      setTimeout(function () { var f = panel && panel.querySelector("input, select, button"); if (f) f.focus(); }, 60);
    } else if (returnTo && document.body.contains(returnTo)) { returnTo.focus(); returnTo = null; }
  }

  // ---- Count of unapplied changes (standard section 8.6) -------------------
  // A label field counts when it is not blank (blank = keep) or is marked
  // "Use default"; an option counts when it differs from its applied value.
  function value(n) { return n.type === "checkbox" ? String(n.checked) : String(n.value == null ? "" : n.value); }
  function isText(n) { return n.type === "text" && !!n.closest(".gta-cust-row"); }
  function inputs(panel) {
    return all(".gta-cust-body input, .gta-cust-body select", panel).filter(function (n) {
      return n.id && !n.closest(".selectize-dropdown, .gta-cust-hidden") && !(n.type === "text" && !isText(n) && n.closest(".selectize-control"));
    });
  }
  function snapshotOptions(panel, from) {
    inputs(panel).forEach(function (n) {
      if (isText(n)) return;
      n.setAttribute("data-gta-applied", from ? (n.getAttribute(from) || "") : value(n));
    });
  }
  function pending(panel) {
    if (!panel) return 0;
    if (!panel.hasAttribute("data-gta-snap")) { snapshotOptions(panel); panel.setAttribute("data-gta-snap", "1"); }
    return inputs(panel).filter(function (x) {
      if (isText(x)) return x.value.trim() !== "" || x.closest(".gta-cust-row").classList.contains("gta-use-default");
      return value(x) !== x.getAttribute("data-gta-applied");
    }).length;
  }
  function figCount(panel) {
    if (!panel) return;
    var n = pending(panel);
    var pill = panel.querySelector(".gta-fig-count");
    if (!pill) return;
    var applied = panel.getAttribute("data-gta-has-applied") === "1";
    pill.textContent = n ? n + (n === 1 ? " unapplied change" : " unapplied changes") : (applied ? "All changes applied" : "No changes");
    pill.classList.toggle("gta-cust-count-none", !n);
  }
  // "Use default" marks the row; the list of marked rows goes to the server
  // through the panel's own hidden text input with the next Apply.
  function setUseDefault(panel, row, on) {
    row.classList.toggle("gta-use-default", on);
    var field = row.querySelector("input");
    if (on && field) { field.value = ""; field.setAttribute("data-gta-placeholder", field.placeholder); field.placeholder = "Default"; }
    if (!on && field && field.hasAttribute("data-gta-placeholder")) { field.placeholder = field.getAttribute("data-gta-placeholder"); field.removeAttribute("data-gta-placeholder"); }
    var keys = all(".gta-cust-row.gta-use-default .gta-cust-default", panel).map(function (b) { return b.getAttribute("data-gta-key"); });
    var hidden = panel.querySelector(".gta-cust-hidden input");
    if (hidden) {
      hidden.value = keys.join(",");
      if (window.jQuery) jQuery(hidden).trigger("change");
    }
    figCount(panel);
  }

  document.addEventListener("click", function (ev) {
    var t = ev.target.closest ? ev.target : null;
    if (!t) return;
    var b = t.closest(".mp-tb-customise");
    if (b) {
      var results = b.closest(".mp-results");
      custSet(results, !results.classList.contains("gta-cust-open"), b);
      return;
    }
    var x = t.closest(".gta-fig-close");
    if (x) { custSet(x.closest(".mp-results"), false); return; }
    var d = t.closest(".gta-cust-default");
    if (d) { setUseDefault(d.closest("aside.gta-customise"), d.closest(".gta-cust-row"), true); return; }
    var apply = t.closest(".gta-fig-apply");
    if (apply) {
      // The server empties the label fields and shows the applied text as
      // their placeholders; the options keep their values, now applied.
      var p = apply.closest("aside.gta-customise");
      if (pending(p) > 0) p.setAttribute("data-gta-has-applied", "1");
      snapshotOptions(p);
      all(".gta-cust-row.gta-use-default", p).forEach(function (r) { r.classList.remove("gta-use-default"); var f = r.querySelector("input"); if (f) f.removeAttribute("data-gta-placeholder"); });
      setTimeout(function () { figCount(p); }, 150);
      return;
    }
    var reset = t.closest(".gta-fig-reset");
    if (reset) {
      // Package defaults for everything; nothing is pending afterwards.
      var q = reset.closest("aside.gta-customise");
      q.setAttribute("data-gta-has-applied", "0");
      snapshotOptions(q, "data-gta-default");
      all(".gta-cust-row.gta-use-default", q).forEach(function (r) { r.classList.remove("gta-use-default"); });
      setTimeout(function () { figCount(q); }, 150);
    }
  });
  if (window.jQuery) {
    jQuery(document).on("input change", "aside.gta-customise", function (ev) {
      var row = ev.target.closest && ev.target.closest(".gta-cust-row.gta-use-default");
      if (row && ev.target.value && ev.target.value.trim() !== "") { setUseDefault(this, row, false); return; }
      figCount(this);
    });
    // Code shows the applied state; say when changes are still unapplied
    // (standard section 10).
    jQuery(document).on("shown.bs.popover", function (ev) {
      var trigger = ev.target;
      var results = trigger.closest && trigger.closest(".mp-results");
      var panel = results && results.querySelector("aside.gta-customise");
      var pop = document.getElementById(trigger.getAttribute("aria-describedby") || "");
      var code = pop && pop.querySelector(".mp-code-panel");
      if (!code || !panel || !trigger.closest(".card") || !trigger.closest(".card").querySelector(".mp-tb-customise")) return;
      var old = code.querySelector(".mp-code-unapplied");
      if (old) old.remove();
      var n = pending(panel);
      if (!n) return;
      var line = document.createElement("p");
      line.className = "mp-code-unapplied";
      line.setAttribute("role", "status");
      line.textContent = n + (n === 1 ? " unapplied change is" : " unapplied changes are") + " not in this code. Apply to include them.";
      code.insertBefore(line, code.firstChild);
    });
  }
  // Below 900 px the panel covers the result: Escape closes it.
  document.addEventListener("keydown", function (ev) {
    if (ev.key !== "Escape") return;
    var size = root.getAttribute("data-td-w");
    if (size !== "s" && size !== "xs") return;
    if (document.querySelector(".modal.show, .popover.show, .mp-card-alone")) return;
    var open = document.querySelector(".mp-results.gta-cust-open");
    if (open && open.offsetParent) { custSet(open, false); ev.stopPropagation(); }
  }, true);

  // ---- Options badge: the number of options changed from their defaults ----
  function initShiny() {
    if (!window.Shiny || !Shiny.addCustomMessageHandler) return;
    Shiny.addCustomMessageHandler("mp-opt-badge", function (m) {
      var btn = document.getElementById(m.id);
      var badge = btn && btn.querySelector(".gta-badge");
      if (!badge) return;
      badge.hidden = !m.n;
      badge.textContent = m.n ? String(m.n) : "";
      btn.setAttribute("aria-label", m.n ? "Options, " + m.n + " changed from default" : "Options");
    });
  }

  function init() {
    initShiny();
    watch(); schedule(); setTimeout(schedule, 400);
    if (window.jQuery) {
      jQuery(document).on("shiny:value", function () {
        setTimeout(function () {
          watch(); schedule();
          all(".mp-results.gta-cust-open").forEach(function (r) {
            setPressed(r, true);
            figCount(r.querySelector("aside.gta-customise"));
          });
        }, 30);
      });
    }
    if (window.MutationObserver) {
      new MutationObserver(function () { watch(); schedule(); })
        .observe(root, { subtree: true, attributes: true, attributeFilter: ["class", "hidden"] });
    }
  }
  if (document.readyState === "loading") document.addEventListener("DOMContentLoaded", init);
  else init();

  // Exposed for tests and hosts; presentation only.
  window.metapropulD4 = { measure: measure, customise: function (open) {
    var r = document.querySelector(".mp-results:not([hidden]) .mp-tb-customise");
    if (r) custSet(r.closest(".mp-results"), open !== false, r);
  } };
})();
