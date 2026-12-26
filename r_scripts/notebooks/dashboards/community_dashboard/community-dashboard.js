// Shiny keeps Bootstrap Datepicker under bsDatepicker to avoid conflicts.
// Datepicker 1.9 still calls the original name in its DOM-ready callback.
(function ($) {
  if ($ && !$.fn.datepicker && typeof $.fn.bsDatepicker === "function") {
    $.fn.datepicker = $.fn.bsDatepicker;
  }
})(window.jQuery);

window.jQuery(document).on("shiny:connected", function () {
  const frame = document.querySelector(".community-stage-frame");
  const stage = document.getElementById("community_stage");
  if (!frame || !stage || frame.dataset.observed) return;
  frame.dataset.observed = "true";
  function updateStage() {
    if (!frame.clientWidth) return;
    const narrow = frame.clientWidth < 840;
    frame.dataset.stage = stage.value === "auto" ? (narrow ? "layers" : "full") : stage.value;
    window.Shiny.setInputValue("community_narrow", narrow);
  }
  stage.addEventListener("change", updateStage);
  new ResizeObserver(updateStage).observe(frame);
});
