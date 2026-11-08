// Figure controls that work in the browser.
//
// Image opacity: the slider names its figure (data-image-for, set by
// image_opacity_input() in R) and sets the opacity on the linked image at
// once, so moving it sends nothing again. When the figure is drawn again
// for another reason, R writes the server's value into the new drawing and
// the slider's value is put on it again here. If the image is inside the
// drawing (the fallback, a "data:" link), R applies the opacity instead.
//
// Crop to this view: only the browser knows the zoom. The button
// (data-crop-view, data-figure; crop_view_button() in R) sends which part
// of the image is in view, as fractions of the image as drawn, counted from
// its left and top edges. R turns them into image pixels (view_to_crop()).
//
// The zoom is kept when the figure is drawn again (see below).

function roiprotFigureImage(figureId) {
  var figure = document.getElementById(figureId);
  return figure && figure.querySelector("svg image");
}

function roiprotSliderValue(slider) {
  var ion = $(slider).data("ionRangeSlider");
  return ion ? ion.result.from : parseFloat(slider.value);
}

function roiprotSetImageOpacity(slider, value) {
  var image = roiprotFigureImage(slider.getAttribute("data-image-for"));
  if (!image) return;
  var href = image.getAttribute("xlink:href") || image.getAttribute("href") || "";
  if (href.indexOf("data:") === 0) return;
  if (value >= 1) image.removeAttribute("opacity");
  else image.setAttribute("opacity", value);
}

// the slider moved (every step while dragging)
$(document).on("change", "input[data-image-for]", function () {
  roiprotSetImageOpacity(this, roiprotSliderValue(this));
});

// the value was set another way (e.g. by a test or by R)
$(document).on("shiny:inputchanged", function (event) {
  var slider = document.getElementById(event.name);
  if (slider && slider.hasAttribute("data-image-for")) roiprotSetImageOpacity(slider, event.value);
});

// a new drawing: put the slider's value on its image (after it is drawn)
$(document).on("shiny:value", function (event) {
  var sliders = document.querySelectorAll("input[data-image-for='" + event.name + "']");
  if (sliders.length === 0) return;
  setTimeout(function () {
    sliders.forEach(function (slider) {
      roiprotSetImageOpacity(slider, roiprotSliderValue(slider));
    });
  }, 0);
});

// The part of the image in view, as fractions of the image as drawn
// (null if the figure is not drawn or not shown).
function roiprotViewFractions(figure) {
  var svg = figure && figure.querySelector("svg");
  var image = svg && svg.querySelector("image");
  if (!image) return null;
  var view = svg.getBoundingClientRect();
  var drawn = image.getBoundingClientRect();
  if (!(drawn.width > 0 && drawn.height > 0)) return null;
  return {
    left: (view.left - drawn.left) / drawn.width,
    right: (view.right - drawn.left) / drawn.width,
    top: (view.top - drawn.top) / drawn.height,
    bottom: (view.bottom - drawn.top) / drawn.height
  };
}

$(document).on("click", "[data-crop-view]", function () {
  var fractions = roiprotViewFractions(document.getElementById(this.getAttribute("data-figure")));
  if (!fractions) return;
  Shiny.setInputValue(this.getAttribute("data-crop-view"), fractions, { priority: "event" });
});

// ---- the zoom kept when the figure is drawn again ----
//
// A feature or style change draws a new figure, and a new ggiraph figure
// starts unzoomed, with zoom off. Just before the new figure replaces the
// old one, the part of the image in view and whether zoom is on are kept;
// once it is drawn, the same part of the image is put in view, and zoom is
// turned on again. The part is kept as fractions of the image, not as
// ggiraph's zoom numbers, so it stays right when the legend or the height
// moves the image a little. R sends which image and crop the figure shows
// (`view_area`); when they change, the zoom starts again from the whole
// image (zoom stays on if it was on).
//
// ggiraph zooms with d3-zoom: the zoom is a transform on the drawing's
// group "<id>_rootg", and d3 keeps the same transform on the svg element
// (`__zoom`), from which it goes on when the user zooms further.

var roiprotFigureAreas = {};

// Whether zoom is on, by figure. ggiraph 0.9.6 turns zoom on and off with
// the magnifier button, but its button fails before it changes its icon,
// so the icon cannot tell; the clicks are counted here instead, and the
// icon is set from the count. A new figure starts with zoom off.
var roiprotZoomOn = {};

function roiprotZoomButton(figure) {
  return figure.querySelector(".ggiraph-toolbar-icon-zoom_onoff");
}

function roiprotZoomIsOn(figure) {
  return !!roiprotZoomOn[figure.id];
}

$(document).on("click", ".ggiraph-toolbar-icon-zoom_onoff", function () {
  var figure = this.closest(".html-widget-output");
  if (!figure) return;
  roiprotZoomOn[figure.id] = !roiprotZoomOn[figure.id];
  roiprotShowZoomState(figure);
});

// The magnifier's two looks, as ggiraph 0.9.6 has them: plain while zoom
// is off (a click turns it on), crossed out while zoom is on.
var roiprotZoomIcons = {
  off: {
    tooltip: "activate pan/zoom", add: "neutral", remove: "drop",
    icon: "<svg xmlns='http://www.w3.org/2000/svg' role='img' viewBox='0 0 512 512'><g>" +
      "<ellipse ry='150' rx='150' cy='213' cx='203.5' stroke-width='50' fill='transparent'/>" +
      "<line y2='455.5' x2='416' y1='331.5' x1='301' stroke-width='50'/></g></svg>"
  },
  on: {
    tooltip: "deactivate pan/zoom", add: "drop", remove: "neutral",
    icon: "<svg xmlns='http://www.w3.org/2000/svg' role='img' viewBox='0 0 512 512'><g>" +
      "<ellipse ry='150' rx='150' cy='213' cx='203.5' stroke-width='50' fill='transparent'/>" +
      "<line y2='455.5' x2='416' y1='331.5' x1='301' stroke-width='50'/>" +
      "<line y2='455' x2='0' y1='0' x1='416' stroke-width='30'/></g></svg>"
  }
};

// Set the magnifier's look from the counted state (#23): ggiraph 0.9.6's
// own click handler fails before it does. Set from the state, not
// toggled, so a ggiraph that changes the icon itself gives the same look.
function roiprotShowZoomState(figure) {
  var button = roiprotZoomButton(figure);
  if (!button) return;
  var look = roiprotZoomIsOn(figure) ? roiprotZoomIcons.on : roiprotZoomIcons.off;
  button.setAttribute("title", look.tooltip);
  button.classList.add(look.add);
  button.classList.remove(look.remove);
  button.innerHTML = look.icon;
}

// Put `fractions` of the image in view. `like` is a d3 zoom transform of
// the old figure, so the new one is of the same kind; `limits` are the
// figure's zoom limits.
function roiprotShowFractions(figure, fractions, like, limits) {
  var svg = figure.querySelector("svg");
  var group = svg && svg.querySelector("g[id$='_rootg']");
  var image = group && group.querySelector("image");
  if (!image) return;
  group.removeAttribute("transform");
  var view = svg.getBoundingClientRect();
  var drawn = image.getBoundingClientRect();
  if (!(drawn.width > 0 && drawn.height > 0 && view.width > 0 && view.height > 0)) return;
  // the zoom that shows all of the kept part
  var k = Math.min(
    view.width / ((fractions.right - fractions.left) * drawn.width),
    view.height / ((fractions.bottom - fractions.top) * drawn.height)
  );
  k = Math.max(limits.min, Math.min(limits.max, k));
  if (!isFinite(k)) return;
  // the middle of the kept part goes to the middle of the view (in the
  // drawing's own units)
  var toDrawing = svg.getScreenCTM().inverse();
  var point = function (x, y) {
    var p = svg.createSVGPoint();
    p.x = x;
    p.y = y;
    return p.matrixTransform(toDrawing);
  };
  var middle = point(
    drawn.left + drawn.width * (fractions.left + fractions.right) / 2,
    drawn.top + drawn.height * (fractions.top + fractions.bottom) / 2
  );
  var target = point(view.left + view.width / 2, view.top + view.height / 2);
  var transform = Object.create(Object.getPrototypeOf(like));
  transform.k = k;
  transform.x = target.x - k * middle.x;
  transform.y = target.y - k * middle.y;
  svg.__zoom = transform;
  group.setAttribute("transform", "translate(" + transform.x + "," + transform.y + ") scale(" + k + ")");
}

// Run `done` once the new figure is drawn (its svg has another ID).
function roiprotWhenDrawn(figure, oldSvgId, done) {
  var tries = 0;
  (function check() {
    var svg = figure.querySelector("svg");
    if (svg && svg.id !== oldSvgId && svg.querySelector("g[id$='_rootg']")) return done();
    if (++tries < 100) setTimeout(check, 20);
  })();
}

$(document).on("shiny:value", function (event) {
  var x = event.value && event.value.x;
  if (!x || x.view_area === undefined) return;
  var figure = document.getElementById(event.name);
  if (!figure) return;
  var sameArea = roiprotFigureAreas[event.name] === x.view_area;
  roiprotFigureAreas[event.name] = x.view_area;

  // the old figure, still shown
  var svg = figure.querySelector("svg");
  var zoomOn = !!svg && roiprotZoomIsOn(figure);
  roiprotZoomOn[figure.id] = false;
  if (!svg) return;
  var old = svg.__zoom;
  var zoomed = sameArea && !!old && (old.k !== 1 || old.x !== 0 || old.y !== 0);
  var fractions = zoomed ? roiprotViewFractions(figure) : null;
  if (!zoomOn && !fractions) return;
  var zoom = x.settings && x.settings.zoom;
  var limits = { min: (zoom && zoom.min) || 1, max: (zoom && zoom.max) || Infinity };

  roiprotWhenDrawn(figure, svg.id, function () {
    if (fractions) roiprotShowFractions(figure, fractions, old, limits);
    var button = roiprotZoomButton(figure);
    if (zoomOn && button) {
      button.dispatchEvent(new MouseEvent("click", { bubbles: true }));
    }
  });
});

// ---- a feature name in an ROI's popup, and the back link (#27) ----
//
// The name is sent to the input in `data-feature-input` (see
// `feature_link()` in R/mod_figure.R); the app shows that feature.
$(document).on("click", "[data-feature-input]", function (event) {
  event.preventDefault();
  Shiny.setInputValue(this.getAttribute("data-feature-input"), this.getAttribute("data-feature"), { priority: "event" });
});
