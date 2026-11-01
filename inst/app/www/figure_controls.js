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

$(document).on("click", "[data-crop-view]", function () {
  var figure = document.getElementById(this.getAttribute("data-figure"));
  var svg = figure && figure.querySelector("svg");
  var image = svg && svg.querySelector("image");
  if (!image) return;
  var view = svg.getBoundingClientRect();
  var drawn = image.getBoundingClientRect();
  Shiny.setInputValue(this.getAttribute("data-crop-view"), {
    left: (view.left - drawn.left) / drawn.width,
    right: (view.right - drawn.left) / drawn.width,
    top: (view.top - drawn.top) / drawn.height,
    bottom: (view.bottom - drawn.top) / drawn.height
  }, { priority: "event" });
});
