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
// Only the image zooms, not the legend (#37), and the zoom is kept when the
// figure is drawn again (see below).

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
// (null if the figure is not drawn or not shown). The view is the image's
// area when only the image zooms, else the whole figure.
function roiprotViewFractions(figure) {
  var svg = figure && figure.querySelector("svg");
  var image = svg && svg.querySelector("image");
  if (!image) return null;
  var view = roiprotZoomArea(svg);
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

// ---- zoom only the image, not the legend (#37) ----
//
// ggiraph zooms the whole drawing: d3-zoom sets a transform on the group
// "<id>_rootg", which holds the legend too. Here the zoom goes to the
// image's part of the drawing instead: the group around the first picture
// (the image; the legend's color bar is a later picture). That group has
// a clip, the image's area, and holds the image, the ROIs, the labels and
// the scale bar (so its length stays right in um). Its content is put in
// an inner group, and each transform d3-zoom sets on "<id>_rootg" is moved
// to the inner group at once, before the browser shows it. So only the
// image zooms and pans, within its area; the legend keeps its place and
// size. Both groups use the drawing's own units, so the image lands where
// d3-zoom puts it, and d3-zoom's own record of the zoom (`__zoom` on the
// svg) is not touched, so scrolling and dragging go on from it. At zoom 1
// nothing moves, so the screen still matches the export.
//
// ggiraph's "zoom with rectangle" measures the drag and the drawing on
// "<id>_rootg" as if it were zoomed. So "<id>_rootg" gives the inner
// group's place on screen (getScreenCTM) and its own size unzoomed
// (getBBox), and the outline drawn while dragging goes into the inner
// group, where those measures put it.
//
// R's startup check says whether ggiraph draws the figure this way
// (`x.zoom_image`, see zoom_image_only()). If not, or if a figure is not
// drawn this way, the whole figure zooms, as before.

var roiprotZoomImage = {}; // by figure: whether R's check passed

// The clip rectangle of a group (null if it has none).
function roiprotClipRect(group) {
  var match = /url\(\s*["']?#([^"')\s]+)["']?\s*\)/.exec(group.getAttribute("clip-path") || "");
  var clip = match && document.getElementById(match[1]);
  var rect = clip && clip.querySelector("rect");
  return rect && rect.width.baseVal.value > 0 && rect.height.baseVal.value > 0 ? rect : null;
}

// Make the figure's zoom move only its image (once per drawing).
function roiprotPrepareZoom(figure) {
  var svg = figure.querySelector("svg");
  if (!svg || svg.__roiprotZoom !== undefined || !roiprotZoomImage[figure.id]) return;
  var root = svg.querySelector("g[id$='_rootg']");
  if (!root) return;
  svg.__roiprotZoom = null;
  var images = root.querySelectorAll("image");
  var panel = images.length > 0 ? images[0].parentNode : null;
  var clip = panel && roiprotClipRect(panel);
  if (!clip || panel.parentNode !== root || (images.length > 1 && panel.contains(images[1]))) return;

  var inner = document.createElementNS("http://www.w3.org/2000/svg", "g");
  inner.setAttribute("class", "roiprot-zoom-image");
  while (panel.firstChild) inner.appendChild(panel.firstChild);
  panel.appendChild(inner);
  var moved = root.getAttribute("transform");
  if (moved !== null) {
    root.removeAttribute("transform");
    inner.setAttribute("transform", moved);
  }

  new MutationObserver(function (records) {
    records.forEach(function (record) {
      if (record.type === "attributes") {
        var transform = root.getAttribute("transform");
        if (transform === null) return;
        root.removeAttribute("transform");
        inner.setAttribute("transform", transform);
      } else {
        record.addedNodes.forEach(function (node) {
          if (node.nodeType === 1 && node.classList.contains("dragrect")) inner.appendChild(node);
        });
      }
    });
  }).observe(root, { attributes: true, attributeFilter: ["transform"], childList: true });

  // for "zoom with rectangle" (see above)
  var ownBBox = root.getBBox;
  root.getScreenCTM = function () {
    return inner.getScreenCTM();
  };
  root.getBBox = function () {
    var transform = inner.getAttribute("transform");
    if (transform === null) return ownBBox.call(root);
    inner.removeAttribute("transform");
    try {
      return ownBBox.call(root);
    } finally {
      inner.setAttribute("transform", transform);
    }
  };

  svg.__roiprotZoom = { panel: panel, inner: inner, clip: clip };
}

// The group the zoom is on: the inner image group, or "<id>_rootg".
function roiprotZoomGroup(svg) {
  return svg.__roiprotZoom ? svg.__roiprotZoom.inner : svg.querySelector("g[id$='_rootg']");
}

// The part of the figure the zoom shows, on screen: the image's area when
// only the image zooms, else the whole figure.
function roiprotZoomArea(svg) {
  var parts = svg.__roiprotZoom;
  if (!parts) return svg.getBoundingClientRect();
  var m = parts.panel.getScreenCTM();
  var rect = parts.clip;
  var corner = function (x, y) {
    var p = svg.createSVGPoint();
    p.x = x;
    p.y = y;
    return p.matrixTransform(m);
  };
  var x = rect.x.baseVal.value;
  var y = rect.y.baseVal.value;
  var a = corner(x, y);
  var b = corner(x + rect.width.baseVal.value, y + rect.height.baseVal.value);
  var left = Math.min(a.x, b.x);
  var top = Math.min(a.y, b.y);
  var right = Math.max(a.x, b.x);
  var bottom = Math.max(a.y, b.y);
  return { left: left, top: top, right: right, bottom: bottom, width: right - left, height: bottom - top };
}

// Prepare each new drawing of the figure as soon as it is in the page,
// before the browser shows it.
var roiprotWatched = {};

function roiprotWatchFigure(figure) {
  if (roiprotWatched[figure.id] === figure) return;
  roiprotWatched[figure.id] = figure;
  new MutationObserver(function () {
    roiprotPrepareZoom(figure);
  }).observe(figure, { childList: true, subtree: true });
}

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
// group "<id>_rootg" (moved to the image's group, see "zoom only the
// image" above), and d3 keeps the same transform on the svg element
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
  var group = svg && roiprotZoomGroup(svg);
  var image = group && group.querySelector("image");
  if (!image) return;
  group.removeAttribute("transform");
  var view = roiprotZoomArea(svg);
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
  roiprotZoomImage[event.name] = x.zoom_image === true;
  roiprotWatchFigure(figure);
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
    roiprotPrepareZoom(figure);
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
