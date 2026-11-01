// Stop a file that is over its size limit before it is sent.
//
// Each upload input has its limit in MB (data-max-mb, set by upload_input()
// in R). These listeners run before Shiny's own upload (they listen in the
// capture phase), so a too-large file is never sent. The server is told the
// size (input "<id>_too_large") and shows the message saying what to do.

function roiprotTooLarge(input, files) {
  var file = files && files[0];
  var limit = parseFloat(input.getAttribute("data-max-mb")) * 1024 * 1024;
  if (!file || file.size <= limit) return false;
  Shiny.setInputValue(input.id + "_too_large", { size: file.size }, { priority: "event" });
  return true;
}

// a file chosen with the button
document.addEventListener("change", function (event) {
  var input = event.target;
  if (!input.matches || !input.matches("input[type='file'][data-max-mb]")) return;
  if (!roiprotTooLarge(input, input.files)) return;
  event.stopImmediatePropagation();
  input.value = "";
}, true);

// a file dropped on the input (Shiny uploads it without a "change" event)
document.addEventListener("drop", function (event) {
  var zone = event.target.closest && event.target.closest(".input-group");
  var input = zone && zone.querySelector("input[type='file'][data-max-mb]");
  if (!input || !event.dataTransfer) return;
  if (!roiprotTooLarge(input, event.dataTransfer.files)) return;
  event.preventDefault();
  event.stopImmediatePropagation();
}, true);
