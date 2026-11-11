var sariIsMobile = (function() {
  var ua = navigator.userAgent;
  var uaMobile = /((iPhone)|(iPod)|(iPad)|(Android)|(BlackBerry))|(Windows Phone)|(IEMobile)|(Opera Mini)|(Opera Mobi)|(WebOS)|(Tablet)|(Mobile)|(Lumia)|(PlayBook)|(BB10)/.test(ua);
  var iPadOS = /Macintosh/.test(ua) && navigator.maxTouchPoints > 1;
  var coarse = !!window.matchMedia && window.matchMedia("(pointer: coarse)").matches;
  return uaMobile || iPadOS || coarse;
})();

$(function() {
  if (!sariIsMobile) return;
  $("body").addClass("sari-mobile");
  if (!window.location.search) $("body").addClass("sari-menu-open");
  $(document).on("click", "#tab a[data-toggle='tab']", function() {
    $(".navbar-collapse.in").collapse("hide");
    $("body").removeClass("sari-menu-open");
  });
  $(document).on("shown.bs.tab", "#tab a[data-toggle='tab']", function(e) {
    $("body").toggleClass("sari-help", $(e.target).attr("data-value") == "6");
  });
  $(".popover-link").attr("data-placement", "auto bottom").each(function() {
    var p = $(this).data("bs.popover");
    if (p) p.options.placement = "auto bottom";
  });
  $(".popover-link").attr("data-trigger", "manual").off(".popover");
  $(window).on("load", function() { $(".popover-link").off(".popover"); });
  var sariOpenHelp = null;
  $(document).on("click", ".popover-link", function(e) {
    if (sariOpenHelp === this && $(this).attr("href")) {
      sariOpenHelp = null;
      $(this).popover("hide");
      return; // let the link open the help page
    }
    e.preventDefault();
    $(".popover-link").not(this).popover("hide");
	$(this).popover("show");
    $(this).off(".popover");
    sariOpenHelp = this;
  });
  $(document).on("touchstart click", function(e) {
    if ($(e.target).closest(".popover-link, .popover").length) return;
    $(".popover-link").popover("hide");
    sariOpenHelp = null;
  });
  $("#main_content").append('<div id="mobilePlotTools"><button type="button" id="mobileSelect" class="btn btn-default"><i class="fa fa-vector-square"></i> Select: off</button> <button type="button" id="mobileZoom" class="btn btn-default"><i class="fa fa-magnifying-glass"></i> Zoom</button></div>');
  $("#mobilePlotTools").append($("#mobileMenuToggle"));
  var brushable = ".shiny-plot-output[data-brush-id]";
  var sariTouchPlot = null; // plot being touched
  var sariLastPlot = null;  // last plot touched in select mode
  var sariStart = null;
  $("#mobileSelect").on("click", function() {
    var on = !$("body").hasClass("sari-select");
    $("body").toggleClass("sari-select", on);
    $(this).toggleClass("btn-danger", on).toggleClass("btn-default", !on).html('<i class="fa fa-vector-square"></i> Select: ' + (on ? "on" : "off"));
    // the touch listeners only exist while the select mode is on
    ["touchstart", "touchmove", "touchend", "touchcancel"].forEach(function(type, i) {
      var fn = [sariTouchStart, sariTouchMove, sariTouchEnd, sariTouchEnd][i];
      if (on) document.addEventListener(type, fn, {passive: false}); else document.removeEventListener(type, fn, {passive: false});
    });
  });
  $("#mobileZoom").on("click", function() {
    var $p = $(sariLastPlot).filter(":visible");
    if (!$p.length) $p = $(".shiny-plot-output[data-dblclick-id]:visible").first();
    if (!$p.length) return;
    Shiny.setInputValue($p.attr("data-dblclick-id"), {x: 0, y: 0, t: Date.now()}, {priority: "event"});
  });
  function sariMouse(type, touch, target) {
    target.dispatchEvent(new MouseEvent(type, {bubbles: true, cancelable: true, view: window, button: 0, buttons: type == "mouseup" || type == "click" ? 0 : 1,
      clientX: touch.clientX, clientY: touch.clientY, screenX: touch.screenX, screenY: touch.screenY}));
  }
  function sariTouchStart(e) {
    if (e.touches.length != 1) return;
    var plot = e.target.closest ? e.target.closest(brushable) : null;
    if (!plot) return;
    e.preventDefault(); // no scrolling and no emulated mouse events from the browser
    sariTouchPlot = sariLastPlot = plot;
    sariStart = {x: e.touches[0].clientX, y: e.touches[0].clientY, target: e.target, moved: false};
    sariMouse("mousedown", e.touches[0], e.target);
  }
  function sariTouchMove(e) {
    if (!sariTouchPlot) return;
    e.preventDefault();
    var t = e.touches[0];
    if (Math.hypot(t.clientX - sariStart.x, t.clientY - sariStart.y) > 3) sariStart.moved = true;
    sariMouse("mousemove", t, sariStart.target);
  }
  function sariTouchEnd(e) {
    if (!sariTouchPlot) return;
    e.preventDefault();
    var t = e.changedTouches[0];
    sariMouse("mouseup", t, sariStart.target);
    if (!sariStart.moved) sariMouse("click", t, sariStart.target); // a tap is still a click
    sariTouchPlot = null;
  }
});

var isMobileBinding = new Shiny.InputBinding();
$.extend(isMobileBinding, {
  find: function(scope) {
    return $(scope).find(".mobile-element");
    callback();
  },
  getValue: function(el) {
	return sariIsMobile;
  },
  setValue: function(el, value) {
  },
  subscribe: function(el, callback) {
  },
  unsubscribe: function(el) {
  }
});

Shiny.inputBindings.register(isMobileBinding);