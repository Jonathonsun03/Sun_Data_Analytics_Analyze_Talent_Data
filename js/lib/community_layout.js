// Size dashboard charts only when their tab has a measurable content box.
(function (global) {
  "use strict";

  function watch(element, draw, once = false, previous = 0) {
    const observer = new ResizeObserver(() => {
      const width = element.clientWidth;
      if (!element.isConnected || (once && width)) observer.disconnect();
      if (!element.isConnected || !width || width === previous) return;
      previous = width;
      draw(width);
    });
    observer.observe(element);
  }

  function shape(render, element, data, options) {
    if (!element.closest(".community-analysis-section")) return render(element, data, options);
    watch(element, width => render(element, data, { ...options, width }));
  }

  // Shiny may insert a second output before the output carrying the JSON.
  let current;
  const waiting = new Map();

  function publish(id, source) {
    const data = JSON.parse(source.textContent);
    source.remove();
    current = { id, data };
    for (const start of waiting.get(id) || []) start(data);
    waiting.delete(id);
  }

  function explorer(render, element, id, options) {
    function start(data) {
      if (!element.isConnected) return;
      watch(element, width => {
        if (width < 600) {
          options.initialVideoCount = Math.min(options.initialVideoCount, 5);
          options.automaticUsers = Math.min(options.maxUsers, 10);
        }
        render(element, data, { ...options, responsive: true });
        const controls = element.querySelector(".sd-video-explorer__controls");
        const toggle = document.createElement("button");
        toggle.type = "button";
        toggle.className = "sd-chart-options";
        toggle.textContent = "Chart options";
        toggle.setAttribute("aria-expanded", "false");
        toggle.addEventListener("click", () => {
          const open = controls.classList.toggle("sd-options-open");
          toggle.setAttribute("aria-expanded", String(open));
        });
        controls.prepend(toggle);
      }, true);
    }
    if (current?.id === id) return start(current.data);
    if (!waiting.has(id)) waiting.set(id, []);
    waiting.get(id).push(start);
  }

  function redrawOnResize(element, draw) {
    watch(element, draw, false, element.clientWidth);
  }

  function fit(selection, pixels) {
    selection.each(function () {
      const label = this.textContent;
      if (this.getComputedTextLength() <= pixels) return;
      const chars = Array.from(label);
      let end = Math.floor(chars.length * pixels / this.getComputedTextLength());
      do {
        this.textContent = chars.slice(0, end).join("") + "…";
      } while (--end >= 0 && this.getComputedTextLength() > pixels);
    });
  }

  function details(element, selection, describe) {
    const output = document.createElement("div");
    output.className = "sd-chart-detail";
    output.setAttribute("role", "status");
    element.append(output);
    selection.on("click.detail", function (event, datum) {
      output.textContent = describe.call(this, datum);
    });
  }

  function heatmapSize(element, count) {
    const narrow = element.clientWidth < 600;
    const margin = { top: 128, right: narrow ? 24 : 52, bottom: 8, left: narrow ? 84 : 165 };
    const available = Math.min(780, element.clientWidth - 2) - margin.left - margin.right;
    return {
      margin,
      angle: narrow ? -78 : -55,
      cellWidth: Math.max(24, Math.min(56, available / count)),
      cellHeight: 26
    };
  }

  function legend(element, label, binary = false) {
    const key = document.createElement("div");
    key.className = binary ? "sd-chart-legend sd-chart-legend--binary" : "sd-chart-legend";
    key.textContent = label;
    element.append(key);
  }

  global.SunDataLayout = { redrawOnResize, shape, explorer, publish, fit, details, heatmapSize, legend };
})(window);
