(function () {
  "use strict";

  function registerHandler() {
    if (typeof Shiny === "undefined") {
      return false;
    }
    Shiny.addCustomMessageHandler("screenShareMode", function (enabled) {
      document.body.classList.toggle("screen-share-mode", Boolean(enabled));
    });
    return true;
  }

  if (!registerHandler() && typeof window.jQuery !== "undefined") {
    window.jQuery(document).one("shiny:connected", registerHandler);
  }
})();
