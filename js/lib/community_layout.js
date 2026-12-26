// Size dashboard charts only when their tab has a measurable content box.
(function (global) {
  "use strict";

  function watch(element, draw, once = false) {
    let previous = 0;
    const observer = new ResizeObserver(([entry]) => {
      const width = Math.floor(entry.contentRect.width);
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
      }, true);
    }
    if (current?.id === id) return start(current.data);
    if (!waiting.has(id)) waiting.set(id, []);
    waiting.get(id).push(start);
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

  function legend(element, label) {
    const key = document.createElement("div");
    key.className = "sd-chart-legend";
    key.textContent = label;
    element.append(key);
  }

  global.SunDataLayout = { watch, shape, explorer, publish, fit, details, legend };
})(window);
