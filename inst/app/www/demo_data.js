// "Try it with demo data" and "See a finished figure" (#32).
//
// Shown only when the app runs with demo data (run_app(demo_data =
// "path")): the button and the link on "Home", and a link in the sidebar.
// Each is a link with data-roiprot-demo="files" (the four files) or
// "saved" (the example saved work). A click tells the server (input
// "demo-open", see mod_demo_server() in R), which shows "Browse and make
// figures" and loads the demo, after asking if files are already loaded.

(function () {
  document.addEventListener("click", function (event) {
    var link = event.target.closest && event.target.closest("a[data-roiprot-demo]");
    if (!link) return;
    event.preventDefault();
    Shiny.setInputValue("demo-open", link.getAttribute("data-roiprot-demo"), { priority: "event" });
  });
})();
