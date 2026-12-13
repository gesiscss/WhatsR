function activityNetwork(el, x, data) {
  const network = this.network;
  const nodes = network.body.data.nodes;
  const edges = network.body.data.edges;
  const frame = el.querySelector(".vis-network");
  frame.style.boxShadow = "inset 0 0 0 1px #b5bec7";

  const labels = Array.isArray(data.labels) ? data.labels : [data.labels];
  const nodeDefinitions = HTMLWidgets.dataframeToD3(data.nodes);
  const edgeDefinitions = HTMLWidgets.dataframeToD3(data.edges);
  const updates = Array.from({length: labels.length + 1}, () => []);
  for (const update of HTMLWidgets.dataframeToD3(data.updates)) {
    updates[update.Step].push(update);
  }

  const graph = frame.parentElement.parentElement;
  el.style.cssText += ";display:flex;flex-direction:column;color:#263238;font:13px system-ui,sans-serif";
  graph.style.cssText += ";height:auto;min-height:0;flex:1";
  const toolbar = document.createElement("div");
  toolbar.style.cssText = "display:flex;align-items:center;gap:.4rem;flex-wrap:wrap;margin:.6rem 0;" +
    "padding:.55rem .65rem;background:#f5f7f8;border:1px solid #dce2e6;border-radius:6px";
  const button = label => {
    const control = document.createElement("button");
    control.type = "button";
    control.textContent = label;
    control.style.cssText = "font:inherit;color:inherit;background:white;border:1px solid #b5bec7;" +
      "border-radius:4px;padding:.3rem .55rem";
    toolbar.append(control);
    return control;
  };
  const back = button("Previous");
  const play = button("Play");
  const next = button("Next");
  const end = button("Go to end");
  const slider = document.createElement("input");
  slider.type = "range";
  slider.min = "1";
  slider.max = String(labels.length);
  slider.step = "1";
  slider.setAttribute("aria-label", "Timeline step");
  slider.style.cssText = "flex:1 1 12rem;accent-color:#397a88";
  toolbar.append(slider);
  const date = document.createElement("output");
  date.style.cssText = "font-variant-numeric:tabular-nums;color:#455a64";
  toolbar.append(date);
  graph.before(toolbar);

  const legend = document.createElement("div");
  legend.style.cssText = "display:flex;gap:.35rem 1rem;flex-wrap:wrap;padding:0 0 .55rem";
  for (const type of HTMLWidgets.dataframeToD3(data.legend)) {
    const item = document.createElement("span");
    const sample = document.createElement("span");
    sample.style.cssText = "display:inline-block;width:1em;margin-right:.35em;vertical-align:middle";
    sample.style.borderTop = "3px solid " + type.color;
    item.append(sample, document.createTextNode(type.label));
    legend.append(item);
  }
  if (legend.childElementCount) toolbar.after(legend);

  const totals = new Float64Array(edgeDefinitions.length + 1);
  let current = 0;
  let timer = null;
  let flashTimer = null;
  let flashes = new Set();
  let selectedNode = null;
  let selectedEdge = null;

  function clearFlashes() {
    clearTimeout(flashTimer);
    edges.update([...flashes].filter(id => edges.get(id)).map(id => ({
      id, label: totals[id].toLocaleString()
    })));
    flashes.clear();
  }

  function highlight() {
    const focusedNodes = new Set();
    const focusedEdges = new Set();
    if (selectedNode !== null && nodes.get(selectedNode)) {
      focusedNodes.add(selectedNode);
      for (const id of network.getConnectedEdges(selectedNode)) focusedEdges.add(id);
    } else if (selectedEdge !== null && edges.get(selectedEdge)) {
      focusedEdges.add(selectedEdge);
    } else {
      selectedNode = null;
      selectedEdge = null;
    }
    for (const id of focusedEdges) {
      const edge = edges.get(id);
      focusedNodes.add(edge.from);
      focusedNodes.add(edge.to);
    }
    const reset = focusedNodes.size === 0;
    nodes.update(nodes.getIds().map(id => {
      const visible = reset || focusedNodes.has(id);
      return {id, opacity: visible ? 1 : 0.14,
        font: {color: visible ? "#263238" : "rgba(38, 50, 56, 0.14)"}};
    }));
    edges.update(edges.getIds().map(id => {
      const visible = reset || focusedEdges.has(id);
      const edge = edges.get(id);
      return {id, color: {...edge.color, opacity: visible ? 1 : 0.08},
        font: {...edge.font, color: visible ? "#263238" : "rgba(38, 50, 56, 0.12)",
          strokeColor: visible ? "#ffffff" : "rgba(255, 255, 255, 0.12)"}};
    }));
  }

  network.on("click", selection => {
    selectedNode = selection.nodes[0] ?? null;
    selectedEdge = selection.edges[0] ?? null;
    highlight();
  });

  function stop() {
    clearInterval(timer);
    timer = null;
    play.textContent = "Play";
  }

  function show(target, animate = target === current + 1) {
    clearFlashes();
    const changes = new Set();
    while (current < target) {
      current++;
      for (const update of updates[current]) {
        totals[update.Edge] = update.Total;
        changes.add(update.Edge);
      }
    }
    while (current > target) {
      for (const update of updates[current]) {
        totals[update.Edge] = update.Total - update.Increase;
        changes.add(update.Edge);
      }
      current--;
    }

    const deltas = animate ? new Map(updates[current].map(update => [update.Edge, update.Increase])) : new Map();
    const entering = [];
    const leaving = [];
    for (const node of nodeDefinitions) {
      if (node.first <= current && !nodes.get(node.id)) entering.push(node);
      if (node.first > current && nodes.get(node.id)) leaving.push(node.id);
    }
    if (entering.length) nodes.add(entering);

    const removeEdges = [];
    const drawEdges = [];
    for (const id of changes) {
      if (totals[id] <= 0) {
        if (edges.get(id)) removeEdges.push(id);
        continue;
      }
      const edge = edgeDefinitions[id - 1];
      const delta = deltas.get(id);
      const total = totals[id].toLocaleString();
      if (delta) flashes.add(id);
      drawEdges.push({
        id,
        from: edge.from,
        to: edge.to,
        arrows: "to",
        color: {color: edge.color, highlight: edge.color, hover: edge.color, inherit: false},
        // Use the same fixed width scale for all edges throughout playback.
        width: 1 + 8 * Math.sqrt(totals[id] / edge.maximum),
        label: delta ? total + " (+" + delta.toLocaleString() + ")" : total,
        font: {align: "horizontal", size: 13, strokeWidth: 3, face: "sans-serif"},
        title: edge.label + ": " + total,
        smooth: {enabled: true, type: "curvedCW", roundness: edge.roundness},
        selfReference: {size: 26 + 4 * edge.curve, angle: edge.curve * Math.PI / 4}
      });
    }
    if (removeEdges.length) edges.remove(removeEdges);
    if (drawEdges.length) edges.update(drawEdges);
    if (leaving.length) nodes.remove(leaving);
    if (selectedNode !== null || selectedEdge !== null) highlight();
    if (flashes.size) flashTimer = setTimeout(clearFlashes, 500);

    slider.value = current;
    date.textContent = labels[current - 1] + " (" + current + "/" + labels.length + ")";
    back.disabled = current === 1;
    next.disabled = current === labels.length;
    end.disabled = next.disabled;
    for (const control of [back, play, next, end]) {
      control.style.opacity = control.disabled ? "0.5" : "1";
    }
    if (next.disabled) stop();
  }

  back.onclick = () => { stop(); show(Math.max(1, current - 1)); };
  next.onclick = () => { stop(); show(Math.min(labels.length, current + 1)); };
  end.onclick = () => { stop(); show(labels.length, false); };
  slider.oninput = () => { stop(); show(Number(slider.value), false); };
  play.disabled = labels.length < 2;
  slider.disabled = labels.length < 2;
  play.onclick = () => {
    if (timer !== null) {
      stop();
      return;
    }
    if (current === labels.length) show(1, false);
    play.textContent = "Pause";
    timer = setInterval(() => {
      if (el.isConnected) show(current + 1);
      else stop();
    }, 650);
  };

  show(1, false);
  network.moveTo({position: {x: 0, y: 0},
    scale: Math.min(1, frame.clientWidth / (2 * data.radius + 150),
      frame.clientHeight / (2 * data.radius + 110)), animation: false});
}
