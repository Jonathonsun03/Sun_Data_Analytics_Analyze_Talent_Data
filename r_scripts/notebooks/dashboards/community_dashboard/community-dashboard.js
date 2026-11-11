// Shiny keeps Bootstrap Datepicker under bsDatepicker to avoid conflicts.
// Datepicker 1.9 still calls the original name in its DOM-ready callback.
(function ($) {
  if ($ && !$.fn.datepicker && typeof $.fn.bsDatepicker === "function") {
    $.fn.datepicker = $.fn.bsDatepicker;
  }
})(window.jQuery);
