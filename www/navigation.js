/* Small, independent navigation improvement. No Shiny inputs or outputs are changed. */
(function () {
  "use strict";
  function init() {
    const back = document.getElementById("bp-back-top");
    if (!back) return;
    let scheduled = false;
    let positions = Object.create(null);

    function refresh() {
      scheduled = false;
      back.hidden = window.scrollY < 650;
      const rails = [".pca-rail", ".d1-rail", ".d2-rail", ".bp-sources-rail"];
      const sectionRail = rails.map(selector => document.querySelector(selector)).find(rail => rail && rail.offsetWidth > 0);
      if (sectionRail) {
        const links = Array.from(sectionRail.querySelectorAll("a[href^='#']"));
        let current = links[0];
        const nav = document.querySelector(".navbar-fixed-top");
        const navbarBottom = nav ? Math.max(0, nav.getBoundingClientRect().bottom) : 60;
        const limit = window.innerWidth <= 980 ? navbarBottom + sectionRail.offsetHeight + 24 : navbarBottom + 28;
        links.forEach(function (link) {
          const section = document.getElementById(link.hash.slice(1));
          if (section && section.getBoundingClientRect().top <= limit) current = link;
        });
        if (links.length && window.scrollY > 150 && window.scrollY + window.innerHeight >= document.documentElement.scrollHeight - 25) {
          current = links[links.length - 1];
        }
        links.forEach(function (link) {
          const active = link === current;
          link.classList.toggle("active", active);
          if (active) link.setAttribute("aria-current", "location");
          else link.removeAttribute("aria-current");
        });
      }
    }
    function queueRefresh() {
      if (!scheduled) {
        scheduled = true;
        window.requestAnimationFrame(refresh);
      }
    }
    window.addEventListener("scroll", queueRefresh, { passive: true });
    window.addEventListener("resize", queueRefresh);
    back.addEventListener("click", function () {
      const reduce = window.matchMedia("(prefers-reduced-motion: reduce)").matches;
      window.scrollTo({ top: 0, behavior: reduce ? "instant" : "smooth" });
    });
    refresh();

    // Restore the reading position per top-level tab, rather than losing your place.
    // Bootstrap 3 emits these events via jQuery, which is already provided by Shiny.
    if (window.jQuery) {
      const $ = window.jQuery;
      const navigation = "#main_nav a[data-toggle='tab']";
      $(document).on("shown.bs.tab", ".s6-analysis-tabs a[data-toggle='tab']", function () {
        window.requestAnimationFrame(function () {
          window.dispatchEvent(new Event("resize"));
        });
      });
      $(document).on("hide.bs.tab", navigation, function () {
        const key = this.getAttribute("data-value") || this.getAttribute("href");
        if (key) positions[key] = window.scrollY;
      });
      $(document).on("shown.bs.tab", navigation, function () {
        const key = this.getAttribute("data-value") || this.getAttribute("href");
        const target = Number(positions[key] || 0);
        window.requestAnimationFrame(function () {
          // Override smooth scrolling for the tab switch itself.
          const root = document.documentElement;
          const old = root.style.scrollBehavior;
          root.style.scrollBehavior = "auto";
          window.scrollTo(0, target);
          root.style.scrollBehavior = old;
          const $open = $(".navbar-collapse.in");
          if ($open.length) $open.collapse("hide");
          refresh();
        });
      });
    }
  }
  if (document.readyState === "loading") {
    document.addEventListener("DOMContentLoaded", init, { once: true });
  } else {
    init();
  }
})();
