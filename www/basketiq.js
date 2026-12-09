(() => {
  const root = document.documentElement;
  const systemTheme = window.matchMedia("(prefers-color-scheme: dark)");
  const mobile = window.matchMedia("(max-width: 800px)");
  const read = key => { try { return localStorage.getItem(key); } catch { return null; } };
  const save = (key, value) => { try { localStorage.setItem(key, value); } catch {} };
  let theme = read("basketiq-theme") || "light";
  let connected = false;
  let active = "overview";
  const byId = id => document.getElementById(id);
  const applyTheme = () => {
    const dark = theme === "dark" || (theme === "system" && systemTheme.matches);
    root.dataset.bsTheme = dark ? "dark" : "light";
    root.dataset.iqTheme = dark ? "dark" : "light";
    byId("iq-theme")?.setAttribute("aria-pressed", String(dark));
    if (connected) Shiny.setInputValue("iq_theme", dark ? "dark" : "light");
    if (window.Plotly && window.Plotly.Plots) {
      document.querySelectorAll(".js-plotly-plot").forEach(graph => {
        if (graph.offsetWidth) window.Plotly.Plots.resize(graph);
      });
    }
  };
  applyTheme();
  const setDrawer = (open, focus = true) => {
    root.classList.toggle("iq-drawer-open", open);
    byId("iq-menu")?.setAttribute("aria-expanded", String(open));
    byId("iq-sidebar").inert = mobile.matches && !open;
    document.querySelector(".iq-body").inert = mobile.matches && open;
    if (open && focus) document.querySelector(".iq-nav-link.active")?.focus();
  };
  const syncSidebar = () => {
    if (mobile.matches) setDrawer(false, false);
    else {
      root.classList.remove("iq-drawer-open");
      byId("iq-sidebar").inert = false;
      document.querySelector(".iq-body").inert = false;
      byId("iq-menu").setAttribute("aria-expanded", String(!root.classList.contains("iq-collapsed")));
    }
  };
  const selectPage = page => {
    const link = byId("nav_" + page);
    if (!link) return;
    active = page;
    document.querySelectorAll(".iq-nav-link").forEach(item => {
      const current = item === link;
      item.classList.toggle("active", current);
      if (current) item.setAttribute("aria-current", "page");
      else item.removeAttribute("aria-current");
    });
    byId("iq-group").textContent = link.dataset.group;
    byId("iq-current").textContent = link.getAttribute("aria-label");
    root.dataset.iqPage = page;
  };
  document.addEventListener("DOMContentLoaded", () => {
    if (read("basketiq-sidebar") === "collapsed") root.classList.add("iq-collapsed");
    syncSidebar();
    selectPage(active);
    applyTheme();
    systemTheme.addEventListener("change", applyTheme);
    mobile.addEventListener("change", syncSidebar);
    byId("iq-theme").addEventListener("click", () => {
      theme = root.dataset.iqTheme === "dark" ? "light" : "dark";
      save("basketiq-theme", theme);
      applyTheme();
    });
    byId("iq-menu").addEventListener("click", () => {
      if (mobile.matches) setDrawer(!root.classList.contains("iq-drawer-open"));
      else {
        const collapsed = root.classList.toggle("iq-collapsed");
        save("basketiq-sidebar", collapsed ? "collapsed" : "expanded");
        syncSidebar();
        setTimeout(() => window.dispatchEvent(new Event("resize")), 200);
      }
    });
    document.querySelector(".iq-scrim").addEventListener("click", () => { setDrawer(false); byId("iq-menu").focus(); });
    document.addEventListener("keydown", event => {
      if (event.key === "Escape" && root.classList.contains("iq-drawer-open")) {
        setDrawer(false);
        byId("iq-menu").focus();
      }
    });
    document.addEventListener("click", event => {
      const go = event.target.closest("button[data-iq-page]");
      if (go) {
        byId("nav_" + go.dataset.iqPage)?.click();
      }
      const nav = event.target.closest(".iq-nav-link");
      if (nav) {
        event.preventDefault();
        selectPage(nav.id.slice(4));
        if (mobile.matches) setDrawer(false);
        window.scrollTo(0, 0);
        byId("iq-main").focus({preventScroll: true});
      }
    });
    $(document).on("shiny:connected", () => { connected = true; applyTheme(); });
    $(document).on("shiny:disconnected", () => { connected = false; });
    Shiny.addCustomMessageHandler("iq-page", page => { selectPage(page); window.scrollTo(0, 0); });
  });
})();
