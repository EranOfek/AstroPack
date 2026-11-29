// ULTRASAT SNR Calculator - form handling and POST /snr_calc
(function () {
  "use strict";

  var form = document.getElementById("snrForm");
  var button = document.getElementById("calculate");
  var statusLine = document.getElementById("status");
  var results = document.querySelector(".results");
  var outSnr = document.getElementById("resultSnr");
  var outLim = document.getElementById("resultLim");
  var noteSnr = document.getElementById("noteSnr");
  var noteLim = document.getElementById("noteLim");
  var defaultNotes = [noteSnr.textContent, noteLim.textContent];
  var idleText = statusLine.textContent;
  var running = null;   // AbortController of the request in progress

  function selectedSource() {
    return form.elements.Source.value;
  }

  // Show only the spectrum list of the selected source type
  function showSource() {
    form.querySelectorAll("[data-source]").forEach(function (field) {
      field.hidden = field.getAttribute("data-source") !== selectedSource();
    });
  }

  // Draw the selected radial distance in the field-of-view sketch
  function drawFov() {
    var select = form.elements.R;
    var degrees = Number(select.options[select.selectedIndex].getAttribute("data-deg"));
    var maximum = Number(select.options[select.options.length - 1].getAttribute("data-deg"));
    var radius = maximum > 0 ? 46 * degrees / maximum : 0;
    var diagonal = radius * Math.SQRT1_2;
    document.getElementById("fovRing").setAttribute("r", radius);
    document.getElementById("fovDot").setAttribute("cx", 50 + diagonal);
    document.getElementById("fovDot").setAttribute("cy", 50 - diagonal);
  }

  function setStatus(text, kind) {
    statusLine.textContent = text;
    statusLine.className = "status" + (kind ? " " + kind : "");
  }

  function clearResults() {
    outSnr.textContent = "–";
    outLim.textContent = "–";
    noteSnr.textContent = defaultNotes[0];
    noteLim.textContent = defaultNotes[1];
    results.classList.remove("stale", "has-result");
  }

  function setBusy(busy) {
    button.disabled = busy;
    button.textContent = busy ? "Calculating…" : "Calculate";
    results.classList.toggle("busy", busy);
  }

  // Check the number fields, mark the first wrong one
  function validate() {
    var inputs = form.querySelectorAll("input[type=number]");
    var message = "";
    inputs.forEach(function (input) {
      var valid = input.value !== "" && input.checkValidity();
      input.setAttribute("aria-invalid", valid ? "false" : "true");
      if (!valid && !message) {
        var label = input.closest(".field").querySelector(".label").textContent;
        var whole = input.step === "1" ? "a whole number " : "";
        message = label + " must be " + whole + "between " + input.min + " and " + input.max + ".";
        input.focus();
      }
    });
    return message;
  }

  function buildRequest() {
    var source = selectedSource();
    var request = {
      action: "snr",
      ExpTime: Number(form.elements.ExpTime.value),
      NumImages: Number(form.elements.NumImages.value),
      R: Number(form.elements.R.value),
      Source: source,
      SnrMagnitude: Number(form.elements.SnrMagnitude.value),
      LimitingMagnitude: Number(form.elements.LimitingMagnitude.value)
    };
    var name = source === "BlackBody" ? "BlackBodyTemperature" : "PicklesModels";
    request[name] = form.elements[name].value;
    return request;
  }

  function formatResult(value) {
    return typeof value === "number" ? value.toFixed(2) : "n/a";
  }

  function showResult(reply, request) {
    outSnr.textContent = formatResult(reply.result_snr);
    outLim.textContent = formatResult(reply.result_limiting_magnitude);
    noteSnr.textContent = "at magnitude " + request.SnrMagnitude + " AB";
    noteLim.textContent = "at detection SNR " + request.LimitingMagnitude;
    results.classList.remove("stale");
    results.classList.add("has-result");
    var source = request.Source === "BlackBody"
      ? "black body " + request.BlackBodyTemperature + " K"
      : request.PicklesModels;
    var radius = form.elements.R.options[request.R - 1].getAttribute("data-deg");
    setStatus(request.NumImages + " × " + request.ExpTime + " s, " + radius + " deg, " + source, "ok");
  }

  function calculate() {
    var problem = validate();
    if (problem) {
      clearResults();
      setStatus(problem, "error");
      return;
    }
    var request = buildRequest();
    var controller = new AbortController();
    running = controller;
    setBusy(true);
    setStatus("Waiting for the calculation…");

    fetch("/snr_calc", {
      method: "POST",
      headers: { "Content-Type": "application/json", Accept: "application/json" },
      body: JSON.stringify(request),
      signal: controller.signal
    })
      .then(function (response) {
        return response.json().catch(function () {
          return { status: "error", message: "Server error " + response.status };
        });
      })
      .then(function (reply) {
        if (running !== controller) return;
        if (reply.status === "ok") {
          showResult(reply, request);
        } else {
          clearResults();
          setStatus(reply.message || "The calculation failed.", "error");
        }
      })
      .catch(function () {
        if (running !== controller) return;
        clearResults();
        setStatus("Cannot reach the server. Check the connection and try again.", "error");
      })
      .finally(function () {
        if (running !== controller) return;
        running = null;
        setBusy(false);
      });
  }

  function cancel() {
    if (running) running.abort();
    running = null;
    setBusy(false);
  }

  form.addEventListener("submit", function (event) {
    event.preventDefault();
    if (!running) calculate();
  });

  // A selected result no longer matches the inputs after a change
  form.addEventListener("input", function (event) {
    event.target.removeAttribute("aria-invalid");
    showSource();
    drawFov();
    cancel();
    if (results.classList.contains("has-result")) {
      results.classList.add("stale");
      setStatus("Inputs changed. Press Calculate to update the results.");
    }
  });

  form.addEventListener("reset", function () {
    // The values are restored after this event
    window.setTimeout(function () {
      cancel();
      showSource();
      drawFov();
      clearResults();
      form.querySelectorAll("[aria-invalid]").forEach(function (el) {
        el.removeAttribute("aria-invalid");
      });
      setStatus(idleText);
    }, 0);
  });

  // The Enter key submits from the number fields
  form.addEventListener("keydown", function (event) {
    if (event.key === "Enter" && event.target.tagName === "INPUT") {
      event.preventDefault();
      if (!running) calculate();
    }
  });

  showSource();
  drawFov();
})();
