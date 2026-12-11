import { forceCollide, forceLink, forceManyBody, forceSimulation, forceX, forceY } from "d3-force";

const padding = 20;
const nodeHeight = 48;

const within = (room) => {
  let nodes = [];
  const force = () => {
    for (const node of nodes) {
      const reach = Math.max(0, (room - node.width) / 2);
      node.x = Math.max(-reach, Math.min(reach, node.x));
    }
  };
  force.initialize = (all) => {
    nodes = all;
  };
  return force;
};

export const place = (nodes) => (edges) => {
  const room = Math.max(290, (document.querySelector("main")?.clientWidth ?? innerWidth) - 2 * padding);
  const placed = nodes.map((node) => ({ ...node }));
  forceSimulation(placed)
    .force("link", forceLink(edges.map((edge) => ({ ...edge }))).distance(130))
    .force("charge", forceManyBody().strength(-420))
    .force("x", forceX().strength(0.06))
    .force("y", forceY().strength(0.12))
    .force("collide", forceCollide((node) => Math.min(node.width, room * 0.45) / 2 + 14))
    .force("within", within(room))
    .stop()
    .tick(300);

  const left = Math.min(0, ...placed.map((node) => node.x - node.width / 2)) - padding;
  const right = Math.max(0, ...placed.map((node) => node.x + node.width / 2)) + padding;
  const top = Math.min(0, ...placed.map((node) => node.y - nodeHeight / 2)) - padding;
  const bottom = Math.max(0, ...placed.map((node) => node.y + nodeHeight / 2)) + padding;

  return {
    nodes: placed.map(({ name, width, x, y }) => ({ name, width, x: x - left, y: y - top })),
    edges,
    width: right - left,
    height: bottom - top,
  };
};
