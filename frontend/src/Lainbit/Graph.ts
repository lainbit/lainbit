import { forceCollide, forceLink, forceManyBody, forceSimulation, forceX, forceY } from "d3-force";

type Node = { name: string; width: number };

type Placed = Node & { x: number; y: number };

type Edge = { source: number; target: number };

const within = (room: number) => {
  let held: Placed[] = [];

  const force = () => {
    for (const node of held) {
      const reach = Math.max(0, (room - node.width) / 2);
      node.x = Math.max(-reach, Math.min(reach, node.x));
    }
  };

  force.initialize = (nodes: Placed[]) => {
    held = nodes;
  };

  return force;
};

export const simulate = (room: number) => (nodes: Node[]) => (edges: Edge[]) => (): Placed[] => {
  const moving: Placed[] = nodes.map(({ name, width }) => ({ name, width, x: 0, y: 0 }));

  forceSimulation(moving)
    .force("link", forceLink(edges.map(({ source, target }) => ({ source, target }))).distance(130))
    .force("charge", forceManyBody().strength(-420))
    .force("x", forceX().strength(0.06))
    .force("y", forceY().strength(0.12))
    .force(
      "collide",
      forceCollide((node: Node) => Math.min(node.width, room * 0.45) / 2 + 14),
    )
    .force("within", within(room))
    .stop()
    .tick(300);

  return moving.map(({ name, width, x, y }) => ({ name, width, x, y }));
};
