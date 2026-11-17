// The checklists on the help tabs (#30).
//
// "You'll need" ("How to use"): each line is a link to its upload field,
// and so is "Go to upload" under "Before you upload" ("Prepare your
// files"). Such a link has data-roiprot-upload="image", "rois", "project"
// or "table". A click asks the server to show the "Browse and make
// figures" tab (input "go_to_upload"); the server then sends
// "roiprot_show_upload" with the field's id. Once the tab is shown, the
// sidebar is opened if it is closed (as on a narrow screen); once the
// field has stopped moving, it is scrolled into view, outlined in purple
// for a moment, and gets the keyboard focus, so Enter or Space opens the
// file picker. The picker is not opened for the user.
//
// The server also says which files are in ("roiprot_files_in": true or
// false for each; a file with a problem is not in; see files_in() in R).
// The "You'll need" line of a file that is in is ticked (class
// "roiprot-done"), and says so to screen readers. It can't be ticked by
// hand: a click on it goes to the field.
//
// "Before you upload" has real checkboxes without an id, so Shiny leaves
// them alone; they need nothing here, and are empty again after a reload.

(function () {
  document.addEventListener("click", function (event) {
    var link = event.target.closest && event.target.closest("a[data-roiprot-upload]");
    if (!link) return;
    event.preventDefault();
    Shiny.setInputValue("go_to_upload", link.getAttribute("data-roiprot-upload"), { priority: "event" });
  });

  // calls done() once the element is shown and has kept its place for a
  // few frames, or after about 1.5 s
  function whenSettled(element, done) {
    var last = null;
    var still = 0;
    var frames = 0;
    (function check() {
      frames++;
      var box = element.getBoundingClientRect();
      var place = element.offsetParent !== null && box.width > 0 ? box.top + "," + box.left + "," + box.width : null;
      still = place !== null && place === last ? still + 1 : 0;
      last = place;
      if (still >= 4 || frames > 90) {
        done();
      } else {
        requestAnimationFrame(check);
      }
    })();
  }

  // the sidebar is closed on a narrow screen (and when the user closed
  // it): open it with its own button, once its tab is shown. Opening it
  // while the tab is still hidden (from the server, with the tab switch)
  // leaves it stuck half open: bslib waits for the end of a slide that
  // never runs.
  function openSidebar(field, done) {
    var layout = field.closest(".bslib-sidebar-layout");
    var frames = 0;
    (function check() {
      frames++;
      if (!layout || frames > 90) return done();
      if (layout.offsetParent === null) return requestAnimationFrame(check);
      var toggle = layout.querySelector(".collapse-toggle");
      if (layout.classList.contains("sidebar-collapsed") && toggle) toggle.click();
      done();
    })();
  }

  // the outline goes after its 2.2 s (custom.css); with a timer, not the
  // end of the animation, which never comes if the user leaves the tab
  // first (the outline would then show again on coming back)
  var flashTimer = null;
  function flash(field) {
    clearTimeout(flashTimer);
    document.querySelectorAll(".roiprot-flash").forEach(function (other) {
      other.classList.remove("roiprot-flash");
    });
    void field.offsetWidth; // so a second click on the same line outlines it again
    field.classList.add("roiprot-flash");
    flashTimer = setTimeout(function () {
      field.classList.remove("roiprot-flash");
    }, 2300);
  }

  Shiny.addCustomMessageHandler("roiprot_show_upload", function (id) {
    var input = document.getElementById(id);
    var field = input && input.closest(".roiprot-upload");
    if (!field) return;
    openSidebar(field, function () {
      whenSettled(field, function () {
        var still = window.matchMedia("(prefers-reduced-motion: reduce)").matches;
        field.scrollIntoView({ block: "center", behavior: still ? "auto" : "smooth" });
        flash(field);
        input.focus({ preventScroll: true });
      });
    });
  });

  Shiny.addCustomMessageHandler("roiprot_files_in", function (filesIn) {
    document.querySelectorAll(".roiprot-check a[data-roiprot-upload]").forEach(function (link) {
      var done = filesIn[link.getAttribute("data-roiprot-upload")] === true;
      var line = link.closest("li");
      line.classList.toggle("roiprot-done", done);
      var state = line.querySelector(".roiprot-file-state");
      if (!state) {
        state = document.createElement("span");
        state.className = "visually-hidden roiprot-file-state";
        line.appendChild(state);
      }
      state.textContent = done ? " (uploaded)" : " (not uploaded yet)";
    });
  });
})();
