// Stop a file that is over its size limit before it is sent.
//
// Each upload input has its limit in MB (data-max-mb, set by upload_input()
// in R). This runs before Shiny's own upload (it listens in the capture
// phase), so a too-large file is never sent. The server is told the size
// (input "<id>_too_large") and shows the message saying what to do.
document.addEventListener("change", function (event) {
  var input = event.target;
  if (!input.matches || !input.matches("input[type='file'][data-max-mb]")) return;
  var file = input.files && input.files[0];
  var limit = parseFloat(input.getAttribute("data-max-mb")) * 1024 * 1024;
  if (!file || file.size <= limit) return;
  event.stopImmediatePropagation();
  input.value = "";
  Shiny.setInputValue(input.id + "_too_large", { size: file.size }, { priority: "event" });
}, true);
