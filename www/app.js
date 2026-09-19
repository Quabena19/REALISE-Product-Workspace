(function () {
  "use strict";

  function registerHandler() {
    if (typeof Shiny === "undefined") {
      return false;
    }
    Shiny.addCustomMessageHandler("screenShareMode", function (enabled) {
      document.body.classList.toggle("screen-share-mode", Boolean(enabled));
    });
    Shiny.addCustomMessageHandler("workspaceLock", function (locked) {
      document.body.classList.toggle("interview-final", Boolean(locked));
      document.querySelectorAll(".shiny-input-container input, .shiny-input-container textarea, .shiny-input-container select").forEach(function (element) {
        if (element.closest(".admin-controls, .mode-control")) return;
        element.disabled = Boolean(locked);
        if (element.selectize) {
          if (locked) element.selectize.disable(); else element.selectize.enable();
        }
      });
      ["add_product", "remove_product", "save_checkpoint", "finalize_interview"].forEach(function (id) {
        var button = document.getElementById(id);
        if (button) button.disabled = Boolean(locked);
      });
    });
    window.addEventListener("beforeunload", function (event) {
      event.preventDefault();
      event.returnValue = "Save the interview before leaving.";
    });
    return true;
  }

  if (!registerHandler() && typeof window.jQuery !== "undefined") {
    window.jQuery(document).one("shiny:connected", registerHandler);
  }
})();
