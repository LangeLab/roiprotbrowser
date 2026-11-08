// Show that a download is on its way, and stop a second click.
//
// A button made by download_button() in R has the words to show
// (data-busy-text) and a status line below it (id "<button id>_busy").
// On a click, the line shows the words with a spinner, and the button
// cannot be clicked again (class "roiprot-busy"). The server says when the
// file is made, also when it failed (a "roiprot_download_done" message with
// the button's id; see download_done() in R): the line goes and the button
// works again. Shiny has no event of its own for that.
//
// A button that Shiny has not made ready yet (class "disabled") is left as
// it is.

function roiprotDownloadBusy(link, busy) {
  link.classList.toggle("roiprot-busy", busy);
  if (busy) {
    link.setAttribute("aria-disabled", "true");
  } else {
    link.removeAttribute("aria-disabled");
  }
  var status = document.getElementById(link.id + "_busy");
  if (!status) return;
  status.classList.toggle("roiprot-on", busy);
  status.querySelector(".roiprot-download-busy-text").textContent =
    busy ? link.getAttribute("data-busy-text") : "";
}

// before Shiny's own handling and the browser's download (capture phase);
// a click with the keyboard (Enter) is a click too
document.addEventListener("click", function (event) {
  var link = event.target.closest && event.target.closest("a.shiny-download-link[data-busy-text]");
  if (!link || link.classList.contains("disabled")) return;
  if (link.classList.contains("roiprot-busy")) {
    event.preventDefault();
    event.stopImmediatePropagation();
    return;
  }
  roiprotDownloadBusy(link, true);
}, true);

Shiny.addCustomMessageHandler("roiprot_download_done", function (id) {
  var link = document.getElementById(id);
  if (link) roiprotDownloadBusy(link, false);
});

// once the connection is lost, no message will come
$(document).on("shiny:disconnected", function () {
  document.querySelectorAll("a.roiprot-busy").forEach(function (link) {
    roiprotDownloadBusy(link, false);
  });
});
