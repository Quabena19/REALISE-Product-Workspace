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
    var boundedBinding = new Shiny.InputBinding();
    function unansweredResponse() {
      return { type: "unanswered", value: null, category: null };
    }
    function boundedOptions(el) {
      return Array.prototype.slice.call(el.querySelectorAll(".bounded-scenario-option"));
    }
    function normalizeBoundedResponse(el, response) {
      if (!response || typeof response !== "object" || Array.isArray(response)) return unansweredResponse();
      var keys = Object.keys(response);
      if (keys.length !== 3 || ["type", "value", "category"].some(function (key) {
        return !Object.prototype.hasOwnProperty.call(response, key);
      })) return unansweredResponse();
      var range = el.querySelector(".bounded-scenario-control");
      if (response.type === "numeric" && response.category === null &&
          typeof response.value === "number" && Number.isFinite(response.value) && Number.isInteger(response.value)) {
        var permittedZero = response.value === 0 && boundedOptions(el).some(function (option) {
          return option.getAttribute("data-numeric-value") === "0";
        });
        if (permittedZero || response.value >= Number(range.min) && response.value <= Number(range.max)) {
          return { type: "numeric", value: response.value, category: null };
        }
      }
      if (response.type === "category" && response.value === null && typeof response.category === "string" &&
          boundedOptions(el).some(function (option) { return option.getAttribute("data-category") === response.category; })) {
        return { type: "category", value: null, category: response.category };
      }
      return unansweredResponse();
    }
    function boundedResponse(el) {
      var responseType = el.getAttribute("data-response-type");
      return normalizeBoundedResponse(el, {
        type: responseType,
        value: responseType === "numeric" ? Number(el.getAttribute("data-response-value")) : null,
        category: responseType === "category" ? el.getAttribute("data-response-category") : null
      });
    }
    function paintBoundedResponse(el) {
      var response = boundedResponse(el);
      var range = el.querySelector(".bounded-scenario-control");
      var label = "Unanswered";
      boundedOptions(el).forEach(function (option) {
        option.checked = response.type === "category" ? option.getAttribute("data-category") === response.category :
          response.type === "numeric" && option.getAttribute("data-numeric-value") === String(response.value);
        if (response.type === "category" && option.checked) label = option.getAttribute("data-label");
      });
      if (response.type === "numeric") {
        var unit = el.getAttribute("data-unit") || "";
        if (response.value === 1) unit = unit.replace(/s$/, "");
        label = (el.getAttribute("data-display-prefix") || "") + response.value + (unit ? " " + unit : "");
      }
      el.querySelector(".bounded-scenario-number").textContent = label;
      range.setAttribute("aria-valuetext", label);
      range.setAttribute("aria-describedby", el.id + "_response");
      el.querySelector(".bounded-scenario-number").id = el.id + "_response";
      el.classList.toggle("is-unanswered", response.type === "unanswered");
      el.classList.toggle("has-option-response", response.type === "category" || response.value === 0);
    }
    function setBoundedResponse(el, response) {
      response = normalizeBoundedResponse(el, response);
      el.setAttribute("data-response-type", response.type);
      el.setAttribute("data-response-value", response.type === "numeric" ? response.value : "");
      el.setAttribute("data-response-category", response.category || "");
      var range = el.querySelector(".bounded-scenario-control");
      range.value = response.type === "numeric" && response.value !== 0 ? response.value :
        Math.round((Number(range.min) + Number(range.max)) / 2);
      paintBoundedResponse(el);
    }
    Object.assign(boundedBinding, {
      find: function (scope) { return window.jQuery(scope).find(".bounded-scenario-input"); },
      initialize: paintBoundedResponse,
      getValue: boundedResponse,
      subscribe: function (el, callback) {
        var node = window.jQuery(el);
        node.on("input.realiseBounded change.realiseBounded pointerup.realiseBounded", ".bounded-scenario-control", function () {
          var range = el.querySelector(".bounded-scenario-control");
          var value = Math.max(Number(range.min), Math.min(Number(range.max), Math.round(Number(range.value))));
          setBoundedResponse(el, { type: "numeric", value: value, category: null });
          callback(false);
        });
        node.on("change.realiseBounded", ".bounded-scenario-option", function () {
          var category = this.getAttribute("data-category");
          setBoundedResponse(el, !this.checked ? unansweredResponse() : category ?
            { type: "category", value: null, category: category } :
            { type: "numeric", value: Number(this.getAttribute("data-numeric-value")), category: null });
          callback(false);
        });
        node.on("click.realiseBounded", ".bounded-scenario-clear", function () {
          setBoundedResponse(el, unansweredResponse());
          callback(false);
        });
        node.on("restored.realiseBounded", function () { callback(false); });
      },
      unsubscribe: function (el) { window.jQuery(el).off(".realiseBounded"); },
      receiveMessage: function (el, data) {
        setBoundedResponse(el, data.value);
        window.jQuery(el).trigger("restored.realiseBounded");
      }
    });
    Shiny.inputBindings.register(boundedBinding, "realise.boundedScenario");
    if (typeof document !== "undefined") {
      // Capture before Shiny reads the checkbox group so Uncertain never travels
      // with an eligible category, even on a rapid selection or keyboard edit.
      document.addEventListener("change", function (event) {
        var target = event.target;
        if (!target.matches('input[type="checkbox"]')) return;
        var group = target.closest(".eligibility-exclusive");
        if (!group || !target.checked) return;
        var choices = group.querySelectorAll('input[type="checkbox"]');
        choices.forEach(function (choice) {
          if (choice !== target && (target.value === "uncertain" || choice.value === "uncertain")) choice.checked = false;
        });
      }, true);
    }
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
