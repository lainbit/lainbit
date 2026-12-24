type Three = any;

type Piece = {
  id: string;
  name: string;
  system: string;
  color: number;
  opacity: number;
  mesh: any;
};

type Mote = { mesh: any; system: string; curve: any; offset: number; lasts: number };

export type Micro = { pieces: Piece[]; motes: Mote[] };

export const micro = (three: Three): Micro => {
  const pieces: Piece[] = [];
  const motes: Mote[] = [];

  const at = (x: number, y: number, z: number) => new three.Vector3(x, y, z);

  const curve = (points: [number, number, number][]) =>
    new three.CatmullRomCurve3(
      points.map(([x, y, z]) => at(x, y, z)),
      false,
      "centripetal",
    );

  const tube = (points: [number, number, number][], radius: number) =>
    new three.TubeGeometry(curve(points), points.length * 24, radius, 14);

  const merged = (geometries: any[]) => {
    const positions: number[] = [];
    const indices: number[] = [];

    for (const geometry of geometries) {
      const base = positions.length / 3;
      positions.push(...geometry.attributes.position.array);
      indices.push(...Array.from(geometry.index.array as ArrayLike<number>, (i) => i + base));
      geometry.dispose();
    }

    const joined = new three.BufferGeometry();
    joined.setAttribute("position", new three.Float32BufferAttribute(positions, 3));
    joined.setIndex(indices);
    joined.computeVertexNormals();
    return joined;
  };

  const add = (
    system: string,
    id: string,
    name: string,
    color: number,
    opacity: number,
    geometries: any[],
  ): void => {
    const mesh = new three.Mesh(
      merged(geometries),
      new three.MeshStandardMaterial({ color, roughness: 0.5, side: three.DoubleSide }),
    );
    mesh.name = id;
    mesh.visible = false;
    pieces.push({ id, name, system, color, opacity, mesh });
  };

  const stream = (
    system: string,
    color: number,
    radius: number,
    count: number,
    lasts: number,
    points: [number, number, number][],
  ): void => {
    const path = curve(points);

    for (let index = 0; index < count; index++) {
      const mesh = new three.Mesh(
        new three.SphereGeometry(radius, 12, 10),
        new three.MeshBasicMaterial({ color }),
      );
      mesh.visible = false;
      motes.push({ mesh, system, curve: path, offset: index / count, lasts });
    }
  };

  const cells: any[] = [];
  const up = at(0, 1, 0);

  const cell = (rise: number, level: number, turn: number, width: number): void => {
    const out = at(
      Math.cos(rise) * Math.cos(turn),
      Math.sin(rise),
      Math.cos(rise) * Math.sin(turn),
    );
    const aim = new three.Quaternion().setFromUnitVectors(up, out);
    const along = new three.Quaternion().setFromAxisAngle(up, -turn);
    const facing = aim.clone().multiply(rise > 1.5 ? new three.Quaternion() : along);
    const place = (reach: number) =>
      out
        .clone()
        .multiplyScalar(reach)
        .add(at(0, level, 0));
    const body =
      rise === 0
        ? new three.BoxGeometry(26, 23, width).applyQuaternion(along)
        : new three.BoxGeometry(width, 26, width).applyQuaternion(facing);
    const spot = place(82);
    cells.push(body.translate(spot.x, spot.y, spot.z));

    const side = at(0, 1, 0).cross(out);

    if (side.lengthSq() < 0.001) {
      side.set(1, 0, 0);
    }

    side.normalize();
    const over = out.clone().cross(side).normalize();

    for (const across of [-7, 0, 7]) {
      for (const down of [-7, 0, 7]) {
        const hair = new three.CylinderGeometry(1.7, 1.7, 13, 5).applyQuaternion(aim);
        const root = place(101)
          .add(side.clone().multiplyScalar(across))
          .add(over.clone().multiplyScalar(down));
        cells.push(hair.translate(root.x, root.y, root.z));
      }
    }
  };

  for (let level = -172; level <= 84; level += 25.6) {
    for (let column = 0; column <= 9; column++) {
      cell(0, level, Math.PI + (column / 9) * Math.PI, 24);
    }
  }

  for (let ring = 1; ring <= 4; ring++) {
    const rise = (ring / 5) * (Math.PI / 2);
    const columns = Math.max(2, Math.round(9 * Math.cos(rise)));

    for (let column = 0; column <= columns; column++) {
      cell(rise, 90, Math.PI + (column / columns) * Math.PI, 23);
    }
  }

  cell(Math.PI / 2, 90, 0, 23);

  add("villus", "epithelium", "Epitélio com microvilosidades", 0xf4b59a, 1, cells);

  const net: [number, number, number][] = [];

  for (let step = 0; step <= 36; step++) {
    const climb = step <= 18 ? step / 18 : (36 - step) / 18;
    const angle = step * 0.62;
    net.push([Math.cos(angle) * 45, -185 + climb * 310, Math.sin(angle) * 45]);
  }

  add("villus", "capillary", "Capilares sanguíneos", 0xd9363e, 1, [tube(net, 7)]);
  add("villus", "lacteal", "Vaso quilífero", 0x7fbf3f, 1, [
    new three.CapsuleGeometry(16, 250, 6, 18).translate(0, -40, 0),
  ]);
  add("villus", "wall", "Parede do intestino", 0xb45f57, 1, [
    new three.BoxGeometry(340, 46, 220).translate(0, -208, 0),
  ]);

  stream("villus", 0xffc62e, 8, 6, 5200, [
    [185, 190, 60],
    [105, 90, 30],
    [45, 40, 10],
    [45, -120, 0],
    [36, -200, 0],
  ]);
  stream("villus", 0xfff6e0, 8, 5, 6800, [
    [-180, 220, 40],
    [-100, 120, 25],
    [0, 80, 18],
    [0, -110, 18],
    [0, -200, 18],
  ]);

  const sacs: [number, number, number, number][] = [
    [0, -40, 0, 92],
    [-112, 20, 0, 72],
    [112, 10, 10, 76],
    [-62, -130, 20, 70],
    [70, -132, -10, 72],
    [0, 45, -40, 64],
  ];

  add(
    "alveolus",
    "sac",
    "Alvéolos",
    0xe79ab0,
    0.34,
    sacs.map(([x, y, z, r]) => new three.SphereGeometry(r, 36, 28).translate(x, y, z)),
  );
  add("alveolus", "bronchiole", "Bronquíolo", 0x8fd0e8, 1, [
    tube(
      [
        [0, 230, 0],
        [0, 140, 0],
        [0, 45, 0],
      ],
      24,
    ),
  ]);
  add("alveolus", "arterial", "Capilar que chega, pobre em oxigênio", 0x4a78d6, 1, [
    tube(
      [
        [-250, 120, 20],
        [-180, 30, 60],
        [-120, -60, 82],
        [-40, -110, 96],
        [0, -118, 100],
      ],
      11,
    ),
  ]);
  add("alveolus", "venous", "Capilar que sai, rico em oxigênio", 0xd9363e, 1, [
    tube(
      [
        [0, -118, 100],
        [60, -105, 96],
        [130, -60, 82],
        [185, 30, 55],
        [255, 110, 20],
      ],
      11,
    ),
  ]);
  stream("alveolus", 0x7fe3ff, 8, 7, 4600, [
    [0, 230, 0],
    [0, 60, 0],
    [10, -40, 40],
    [30, -108, 98],
    [130, -60, 82],
    [255, 110, 20],
  ]);
  stream("alveolus", 0x9a93a8, 8, 7, 4600, [
    [-250, 120, 20],
    [-120, -60, 82],
    [-40, -90, 80],
    [-14, -30, 30],
    [-8, 80, 0],
    [-8, 230, 0],
  ]);

  const tangle: [number, number, number][] = [];

  for (let step = 0; step <= 60; step++) {
    const turn = step * 0.9;
    const lift = Math.sin(step * 0.41);
    tangle.push([
      -190 + Math.cos(turn) * 38 * Math.cos(lift),
      120 + Math.sin(lift) * 40,
      Math.sin(turn) * 38 * Math.cos(lift),
    ]);
  }

  add("nephron", "glomerulus", "Glomérulo", 0xd9363e, 1, [
    tube(tangle, 7),
    tube(
      [
        [-290, 165, 0],
        [-240, 140, 0],
        [-200, 130, 0],
      ],
      10,
    ),
  ]);
  add("nephron", "capsule", "Cápsula de Bowman", 0xf7d9a0, 0.3, [
    new three.SphereGeometry(70, 36, 28).translate(-190, 120, 0),
  ]);

  const proximal: [number, number, number][] = [
    [-125, 110, 0],
    [-80, 160, 25],
    [-40, 90, -25],
    [0, 150, 20],
    [30, 80, 0],
    [20, 20, 0],
  ];
  const loop: [number, number, number][] = [
    [20, 20, 0],
    [15, -80, 0],
    [30, -190, 0],
    [60, -215, 0],
    [90, -190, 0],
    [100, -60, 0],
    [95, 70, 0],
  ];
  const distal: [number, number, number][] = [
    [95, 70, 0],
    [70, 165, 20],
    [125, 190, -20],
    [160, 120, 15],
    [210, 150, 0],
  ];
  const collecting: [number, number, number][] = [
    [210, 150, 0],
    [235, 60, 0],
    [235, -80, 0],
    [235, -240, 0],
  ];

  add("nephron", "proximal", "Túbulo contorcido proximal", 0xf2a65a, 0.55, [tube(proximal, 20)]);
  add("nephron", "henle", "Alça de Henle", 0x8fd0e8, 0.55, [tube(loop, 14)]);
  add("nephron", "distal", "Túbulo contorcido distal", 0x9ccf4a, 0.55, [tube(distal, 18)]);
  add("nephron", "collecting", "Ducto coletor", 0xc97ba8, 0.55, [tube(collecting, 26)]);

  stream("nephron", 0xfff2a8, 7, 26, 14000, [
    [-190, 120, 0],
    ...proximal,
    ...loop.slice(1),
    ...distal.slice(1),
    ...collecting.slice(1),
  ]);
  stream("nephron", 0x7fe3ff, 6, 6, 3600, [
    [-40, 90, -25],
    [-60, 40, 0],
    [-90, -10, 20],
  ]);

  return { pieces, motes };
};

export const microImpl = micro;
