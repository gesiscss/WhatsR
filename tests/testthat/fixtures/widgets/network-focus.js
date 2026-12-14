const assert = require("node:assert/strict");

// Exercise the widget's click handler with the vis-network methods it uses.
function dataSet(items) {
  const byId = new Map(items.map(item => [item.id, item]));
  return {
    getIds: () => [...byId.keys()],
    get: id => byId.get(id),
    update: changes => changes.forEach(change => Object.assign(byId.get(change.id), change))
  };
}

const nodes = dataSet([1, 2, 3, 4].map(id => ({id, color: "blue"})));
const edges = dataSet([
  {id: "AB", from: 1, to: 2},
  {id: "CA", from: 3, to: 1},
  {id: "BC", from: 2, to: 3},
  {id: "DD", from: 4, to: 4}
]);
const handlers = {};
const network = {
  body: {data: {nodes, edges}},
  getConnectedEdges: id => edges.getIds().filter(edgeId => {
    const edge = edges.get(edgeId);
    return edge.from === id || edge.to === id;
  }),
  on: (event, callback) => { handlers[event] = callback; },
  once: () => {}
};
render.call({network}, {querySelector: () => ({style: {}})});

function checkFocus(selection, visibleNodes, visibleEdges) {
  handlers.click(selection);
  for (const id of nodes.getIds()) {
    const node = nodes.get(id);
    assert.equal(node.color, "blue");
    assert.equal(node.opacity === 1, visibleNodes.includes(id), "node " + id);
    if (!visibleNodes.includes(id)) assert.ok(node.opacity >= 0 && node.opacity <= 0.25);
  }
  for (const id of edges.getIds()) {
    const {opacity} = edges.get(id).color;
    assert.equal(opacity === 1, visibleEdges.includes(id), "edge " + id);
    if (!visibleEdges.includes(id)) assert.ok(opacity >= 0 && opacity <= 0.25);
  }
}

checkFocus({nodes: [1], edges: []}, [1, 2, 3], ["AB", "CA"]);
checkFocus({nodes: [], edges: ["BC"]}, [2, 3], ["BC"]);
checkFocus({nodes: [], edges: ["DD"]}, [4], ["DD"]);
checkFocus({nodes: [], edges: []}, nodes.getIds(), edges.getIds());
