// Warn before the tab is closed while there is unsaved work.
//
// The server says when the work has changed since it was last saved (a
// "roiprot_unsaved_work" message with true or false; see mod_save_server()
// in R). The browser then shows its own warning when the tab is closed or
// reloaded; browsers do not allow a text of our own.
//
// window.roiprotUnsavedWork holds the server's last answer (the app tests
// read it). Once the connection is lost, the session and its work are gone
// anyway, so there is nothing left to warn about.

window.roiprotUnsavedWork = false;

Shiny.addCustomMessageHandler("roiprot_unsaved_work", function (unsaved) {
  window.roiprotUnsavedWork = unsaved === true;
});

$(document).on("shiny:disconnected", function () {
  window.roiprotUnsavedWork = false;
});

window.addEventListener("beforeunload", function (event) {
  if (!window.roiprotUnsavedWork) return;
  event.preventDefault();
  event.returnValue = "";
});
