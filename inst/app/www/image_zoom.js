// Click a screenshot on the "Prepare your files" tab to see it big.
//
// The screenshots are shown at the width of the text, smaller than they
// are. A click (or Enter, when the image has the keyboard focus) opens it
// over the page, as large as the window allows, with its description
// under it. If it is still smaller than its own size there, a click on it
// shows it at full size, to scroll around; another click fits it again.
// A click outside it, the close button or Escape closes it.
//
// The page is part of the app's first HTML (help_page() in R): once it
// has loaded, each image gets the keyboard focus and a "Click to enlarge"
// tip. The clicks are caught on the document.

(function () {
  var selector = ".roiprot-help img";
  var opener = null;

  function prepare(img) {
    if (img.hasAttribute("tabindex")) return;
    img.setAttribute("tabindex", "0");
    img.setAttribute("role", "button");
    img.setAttribute("title", "Click to enlarge");
  }

  function close() {
    var box = document.querySelector(".roiprot-zoom");
    if (!box) return;
    box.remove();
    // back to the screenshot, without moving the page
    if (opener) opener.focus({ preventScroll: true });
    opener = null;
  }

  function open(img) {
    close();
    opener = img;

    var box = document.createElement("div");
    box.className = "roiprot-zoom";
    box.setAttribute("role", "dialog");
    box.setAttribute("aria-modal", "true");
    box.setAttribute("aria-label", img.alt || "Screenshot");

    var button = document.createElement("button");
    button.type = "button";
    button.className = "roiprot-zoom-close";
    button.setAttribute("aria-label", "Close");
    button.innerHTML =
      '<svg viewBox="0 0 16 16" aria-hidden="true"><path d="M3.5 3.5l9 9M12.5 3.5l-9 9" ' +
      'stroke="currentColor" stroke-width="1.8" stroke-linecap="round" fill="none"/></svg>';

    var frame = document.createElement("div");
    frame.className = "roiprot-zoom-frame";
    var big = document.createElement("img");
    big.src = img.currentSrc || img.src;
    big.alt = img.alt;
    frame.appendChild(big);

    var caption = document.createElement("p");
    caption.className = "roiprot-zoom-caption";
    caption.textContent = img.alt;

    box.appendChild(button);
    box.appendChild(frame);
    if (img.alt) box.appendChild(caption);
    document.body.appendChild(box);

    // The page behind stays where it was: no scroll lock on the page (that
    // hid its scroll bar and could move it), the wheel is just kept from
    // reaching it, unless the image is at full size and scrolls itself.
    box.addEventListener("wheel", function (event) {
      if (!box.classList.contains("roiprot-zoom-full")) event.preventDefault();
    }, { passive: false });

    // a click on the image toggles full size, but only when that is bigger
    function fitsAlready() {
      return big.naturalWidth <= big.clientWidth && big.naturalHeight <= big.clientHeight;
    }
    function updateCursor() {
      if (box.classList.contains("roiprot-zoom-full")) big.style.cursor = "zoom-out";
      else big.style.cursor = fitsAlready() ? "default" : "zoom-in";
    }
    big.addEventListener("load", updateCursor);
    if (big.complete) updateCursor();

    box.addEventListener("click", function (event) {
      if (event.target === big) {
        if (!box.classList.contains("roiprot-zoom-full") && fitsAlready()) return;
        box.classList.toggle("roiprot-zoom-full");
        updateCursor();
        return;
      }
      if (event.target === caption) return;
      close();
    });

    button.focus({ preventScroll: true });
  }

  function prepareAll() {
    document.querySelectorAll(selector).forEach(prepare);
  }
  if (document.readyState === "loading") document.addEventListener("DOMContentLoaded", prepareAll);
  else prepareAll();

  document.addEventListener("click", function (event) {
    if (event.target.matches && event.target.matches(selector)) {
      event.preventDefault();
      open(event.target);
    }
  });

  document.addEventListener("keydown", function (event) {
    if (event.key === "Escape") {
      close();
      return;
    }
    var target = event.target;
    if ((event.key === "Enter" || event.key === " ") && target.matches && target.matches(selector)) {
      event.preventDefault();
      open(target);
    }
  });
})();
