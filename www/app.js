(function () {
  "use strict";

  function registerHandler() {
    if (typeof Shiny === "undefined") {
      return false;
    }
    var scenarioBinding = new Shiny.InputBinding();
    function paintSlider(el) {
      var range = el.querySelector(".scenario-slider-control");
      var answered = el.getAttribute("data-answered") === "true";
      var value = answered ? el.getAttribute("data-response-value") : "Unanswered";
      el.querySelector(".scenario-slider-number").textContent = value;
      range.setAttribute("aria-valuetext", answered && el.getAttribute("data-unit") === "percentage" ? value + " percent" : value);
      el.classList.toggle("is-unanswered", !answered);
    }
    function recordSlider(el) {
      var range = el.querySelector(".scenario-slider-control");
      var value = Math.round(Number(range.value) / 5) * 5;
      range.step = "5";
      range.value = value;
      el.setAttribute("data-answered", "true");
      el.setAttribute("data-response-value", value);
      paintSlider(el);
    }
    Object.assign(scenarioBinding, {
      find: function (scope) {
        return window.jQuery(scope).find(".scenario-slider-input");
      },
      initialize: paintSlider,
      getValue: function (el) {
        return el.getAttribute("data-answered") === "true" ?
          Number(el.getAttribute("data-response-value")) : null;
      },
      subscribe: function (el, callback) {
        var node = window.jQuery(el);
        node.on("input.realiseScenario change.realiseScenario pointerup.realiseScenario",
          ".scenario-slider-control", function () {
            recordSlider(el);
            callback(false);
          });
        node.on("keydown.realiseScenario", ".scenario-slider-control", function (event) {
          var range = el.querySelector(".scenario-slider-control");
          if (range.step !== "any") return;
          // Historical estimates retain their exact value until deliberately edited.
          var direction = { ArrowRight: 1, ArrowUp: 1, ArrowLeft: -1, ArrowDown: -1 }[event.key];
          if (!direction) return;
          event.preventDefault();
          var value = Number(range.value);
          var next = direction > 0 ? Math.floor(value / 5) * 5 + 5 : Math.ceil(value / 5) * 5 - 5;
          range.value = Math.max(0, Math.min(100, next));
          recordSlider(el);
          callback(false);
        });
        node.on("click.realiseScenario", ".scenario-slider-clear", function () {
          el.setAttribute("data-answered", "false");
          el.setAttribute("data-response-value", "");
          el.querySelector(".scenario-slider-control").step = "5";
          el.querySelector(".scenario-slider-control").value = "50";
          paintSlider(el);
          callback(false);
        });
        node.on("restored.realiseScenario", function () { callback(false); });
      },
      unsubscribe: function (el) { window.jQuery(el).off(".realiseScenario"); },
      receiveMessage: function (el, data) {
        var answered = data.value !== null && data.value !== undefined && data.value !== "";
        el.setAttribute("data-answered", answered ? "true" : "false");
        el.setAttribute("data-response-value", answered ? data.value : "");
        var range = el.querySelector(".scenario-slider-control");
        // A native step-5 range would otherwise silently round old step-1 answers.
        range.step = answered && Number(data.value) % 5 !== 0 ? "any" : "5";
        range.value = answered ? data.value : "50";
        paintSlider(el);
        window.jQuery(el).trigger("restored.realiseScenario");
      }
    });
    Shiny.inputBindings.register(scenarioBinding, "realise.scenarioSlider");
    Shiny.addCustomMessageHandler("screenShareMode", function (enabled) {
      document.body.classList.toggle("screen-share-mode", Boolean(enabled));
    });
    Shiny.addCustomMessageHandler("scrollToProduct", function (message) {
      // Allow the active-product output and conditional panels to update first.
      window.requestAnimationFrame(function () {
        window.requestAnimationFrame(function () {
          var editor = document.getElementById("product_editor_" + message.product_id);
          var strip = document.querySelector(".workspace-strip");
          if (!editor || !editor.getClientRects().length) return;
          var stripHeight = strip ? strip.getBoundingClientRect().height : 0;
          window.scrollTo({
            top: window.pageYOffset + editor.getBoundingClientRect().top - stripHeight - 16,
            behavior: "auto"
          });
        });
      });
    });
    return true;
  }

  if (!registerHandler() && typeof window.jQuery !== "undefined") {
    window.jQuery(document).one("shiny:connected", registerHandler);
  }
})();
