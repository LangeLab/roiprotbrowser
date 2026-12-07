// The back link at the top right.
//
// Some links on the help tabs lead to another tab: the "You'll need" lines,
// "How to prepare your files", "Save your work" and "Continue saved work"
// on "How to use", "Go to upload" on "Prepare your files"
// (help_checklists.js). The user then loses where
// they were, so once the new tab is shown, a link "← Back to <tab>" shows
// at the top right of the top bar. A click on it shows that help tab
// again, scrolled to where it was, with the keyboard focus on the link
// that was clicked. One step back, like the Figure card's back link.
//
// A link with data-roiprot-section also opens that section of "Prepare
// your files" (the <details> whose heading has that id), scrolls to it,
// and puts the keyboard focus on its <summary>, e.g. "section 6 of How to
// prepare your files". Back still returns to where the user was. On
// "Prepare your files" itself, a link with data-roiprot-section and no tab
// ("see section 5") opens its section the same way, with no back link.
//
// It goes once clicked, or when the user opens another tab themselves.
// A second such link replaces the first one's place (e.g. "How to prepare
// your files", then "Go to upload": back to "Prepare your files").
//
// The link (back_link() in R) is put after the page; it is moved into the
// top bar here, outside the menu that folds away on a narrow screen, so
// it is always in sight. Tabs are switched by the server (input
// "go_to_tab"), like the other links.

(function () {
  var jump = null; // the last jump: { from, to, section, scroll, link }
  var returning = null; // the jump being undone, while its tab is shown

  function back() {
    return document.getElementById("roiprot-back");
  }

  function tabName(value) {
    var nav = document.querySelector('#page a[data-value="' + value + '"]');
    return nav ? nav.textContent.trim() : value;
  }

  function hide() {
    jump = null;
    var link = back();
    if (link) link.hidden = true;
  }

  $(function () {
    var link = back();
    var bar = document.querySelector("nav.navbar > .container-fluid");
    if (link && bar) bar.appendChild(link);
  });

  // a section on the same page
  document.addEventListener("click", function (event) {
    var target = event.target.closest && event.target.closest("a[data-roiprot-section]:not([data-roiprot-tab])");
    if (!target) return;
    event.preventDefault();
    openSection(target.getAttribute("data-roiprot-section"));
  });

  document.addEventListener("click", function (event) {
    var target = event.target.closest && event.target.closest("a[data-roiprot-upload], a[data-roiprot-tab], #roiprot-back");
    if (!target) return;

    if (target.id === "roiprot-back") {
      event.preventDefault();
      if (!jump) return;
      returning = jump;
      hide();
      Shiny.setInputValue("go_to_tab", returning.from, { priority: "event" });
      return;
    }

    var pane = target.closest(".tab-pane");
    if (!pane) return;
    var to = target.getAttribute("data-roiprot-tab");
    if (to) {
      event.preventDefault();
      Shiny.setInputValue("go_to_tab", to, { priority: "event" });
    }
    jump = {
      from: pane.getAttribute("data-value"), to: to || "figure",
      section: target.getAttribute("data-roiprot-section"), scroll: window.scrollY, link: target
    };
    returning = null;
  });

  // only the top bar's tabs: bslib's sidebar sends this event too when it
  // opens (as on a narrow screen, after a "You'll need" line)
  $(document).on("shown.bs.tab", function (event) {
    if (!event.target.closest("#page")) return;
    var value = event.target.getAttribute("data-value");

    if (returning) {
      var done = returning;
      returning = null;
      if (value !== done.from) return;
      // once the tab is laid out; "instant", since Bootstrap makes
      // scrolling smooth, and the user should land where they were
      requestAnimationFrame(function () {
        window.scrollTo({ top: done.scroll, behavior: "instant" });
        if (document.body.contains(done.link)) done.link.focus({ preventScroll: true });
      });
      return;
    }

    if (!jump) return;
    if (value !== jump.to) return hide();
    var link = back();
    if (!link) return;
    link.querySelector(".roiprot-back-tab").textContent = tabName(jump.from);
    link.hidden = false;
    if (jump.section) openSection(jump.section);
  });

  // once the tab is laid out, like the scroll back above
  function openSection(id) {
    var heading = document.getElementById(id);
    var section = heading && heading.closest("details");
    if (!section) return;
    section.open = true;
    requestAnimationFrame(function () {
      section.scrollIntoView({ block: "start", behavior: "instant" });
      var summary = section.querySelector("summary");
      if (summary) summary.focus({ preventScroll: true });
    });
  }
})();
