document.addEventListener("click", function (event) {
  const button = event.target.closest("button[data-plot], button[data-sender]");
  if (!button || !window.Shiny) return;
  if (button.hasAttribute("data-plot")) {
    Shiny.setInputValue("open_plot", button.dataset.plot, {priority: "event"});
    requestAnimationFrame(() => document.querySelector("a[data-value='plots']").focus());
  } else {
    document.getElementById("filters").open = true;
    Shiny.setInputValue("focus_sender", button.dataset.sender, {priority: "event"});
    document.querySelector("#filters summary").focus();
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
  Shiny.addCustomMessageHandler("whatsr-page-buttons", function (state) {
    document.getElementById("previous").disabled = state.first;
    document.getElementById("next_page").disabled = state.last;
  });
});

document.addEventListener("keydown", function (event) {
  const hour = event.target.closest(".hour");
  if (!hour || !["ArrowLeft", "ArrowRight", "Home", "End"].includes(event.key)) return;
  event.preventDefault();
  const bars = Array.from(hour.parentElement.children);
  const position = bars.indexOf(hour);
  const index = {Home: 0, End: bars.length - 1, ArrowLeft: Math.max(0, position - 1),
    ArrowRight: Math.min(bars.length - 1, position + 1)}[event.key];
  hour.tabIndex = -1;
  bars[index].tabIndex = 0;
  bars[index].focus();
});
