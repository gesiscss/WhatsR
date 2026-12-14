document.addEventListener("click", function (event) {
  const button = event.target.closest("button[data-plot], button[data-sender]");
  if (!button || !window.Shiny) return;
  if (button.hasAttribute("data-plot")) {
    const history = button.dataset.history === "true";
    const measure = document.querySelector("#history_measure input:checked")?.value;
    const chart = history && measure ? (measure === "Tokens" ? "Tokens over time" : "Messages") : button.dataset.plot;
    Shiny.setInputValue("open_plot", {
      chart,
      raw: button.dataset.raw === "true",
      network_mode: button.dataset.networkMode,
      history
    }, {priority: "event"});
  } else {
    Shiny.setInputValue("focus_sender", button.dataset.sender, {priority: "event"});
    const filters = document.getElementById("filters");
    const senderField = filters.querySelector(".selectize-input input");
    if (senderField) senderField.focus({preventScroll: true});
    filters.scrollIntoView({block: "nearest"});
  }
});

document.addEventListener("DOMContentLoaded", function () {
  const button = document.querySelector(".expand-plot");
  if (button && document.fullscreenEnabled) {
    button.hidden = false;
    button.addEventListener("click", async function () {
      try {
        if (document.fullscreenElement) await document.exitFullscreen();
        else await button.closest(".plot-stage").requestFullscreen();
      } catch {
        button.hidden = true;
      }
    });
    document.addEventListener("fullscreenchange", function () {
      button.querySelector("span").textContent = document.fullscreenElement ? "Exit full screen" : "Expand chart";
      window.dispatchEvent(new Event("resize"));
    });
  }
  Shiny.addCustomMessageHandler("whatsr-focus-chart", function (value) {
    const tab = document.querySelector(`#section a[data-value="${value}"]`);
    if (tab) tab.focus({preventScroll: true});
    document.getElementById("workspace").scrollIntoView({block: "start"});
  });
  Shiny.addCustomMessageHandler("whatsr-page-buttons", function (state) {
    document.getElementById("previous").disabled = state.first;
    document.getElementById("next_page").disabled = state.last;
  });
});

document.addEventListener("keydown", function (event) {
  const column = event.target.closest(".history-column");
  if (!column || !["ArrowLeft", "ArrowRight", "Home", "End"].includes(event.key)) return;
  event.preventDefault();
  const bars = Array.from(column.parentElement.children);
  const position = bars.indexOf(column);
  const index = {Home: 0, End: bars.length - 1, ArrowLeft: Math.max(0, position - 1),
    ArrowRight: Math.min(bars.length - 1, position + 1)}[event.key];
  column.tabIndex = -1;
  bars[index].tabIndex = 0;
  bars[index].focus();
});
