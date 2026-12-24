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

type Micro = (three: Three) => { pieces: Piece[]; motes: Mote[] };

type Part = {
  id: string;
  kind: string;
  name: string;
  quiz: boolean;
  low: [number, number, number];
  step: [number, number, number];
  positions: number;
  vertices: number;
  indices: number;
  triangles: number;
  zones?: number;
  names?: string[];
};

type Manifest = Record<string, Part[]>;

type Listed = { id: string; kind: string; name: string; quiz: boolean; system: string };

type Organ = {
  id: string;
  kind: string;
  name: string;
  system: string;
  mesh: any;
  points: Float32Array;
  center: any;
  opacity: number;
};

type Trip = { curve: any; started: number; lasts: number };

export type Viewer = {
  hide: (ids: string[]) => void;
  isolate: (ids: string[]) => void;
  name: (id: string) => (label: string) => void;
  map: (on: boolean) => (selected: string) => void;
  mark: (ids: string[]) => void;
  face: (back: boolean) => void;
  parts: Listed[];
  hints: (on: boolean) => void;
  judge: (right: string[]) => (wrong: string[]) => void;
  show: (systems: string[]) => void;
  select: (organ: string) => void;
  travel: (stage: number) => void;
  dispose: () => void;
};

const colors: Record<string, number> = {
  mouth: 0xf28b9b,
  esophagus: 0xf2a65a,
  stomach: 0xf2c14e,
  liver: 0xb4533c,
  gallbladder: 0x7ac74f,
  pancreas: 0xf7d9a0,
  small_intestine: 0xef8f7a,
  large_intestine: 0xc97ba8,
  heart: 0xe2414f,
  arteries: 0xd9363e,
  veins: 0x4a78d6,
  airways: 0x8fd0e8,
  right_lung: 0xe79ab0,
  left_lung: 0xe79ab0,
  diaphragm: 0xb9705f,
  bone: 0xe9e2cf,
  muscle: 0xb5483f,
  frontal_lobe: 0xef8f7a,
  motor_cortex: 0xd9363e,
  sensory_cortex: 0x4a78d6,
  parietal_lobe: 0xf2c14e,
  temporal_lobe: 0x7ac74f,
  occipital_lobe: 0xc97ba8,
  cerebellum: 0xf2a65a,
  midbrain: 0x8fd0e8,
  pons: 0xf7d9a0,
  medulla: 0xb9705f,
  hypothalamus: 0x9ccf4a,
  hippocampus: 0x7b6fd6,
  pituitary: 0xe2414f,
  pineal: 0x4ab8a0,
  thymus: 0xf7d9a0,
  adrenals: 0xf2c14e,
  testes: 0xe79ab0,
  epididymis: 0xc97ba8,
  deferent: 0x8fd0e8,
  seminal: 0x9ccf4a,
  prostate: 0xf2a65a,
  right_kidney: 0xa8503f,
  left_kidney: 0xa8503f,
  bladder: 0xf0cf6a,
  ureters: 0xf0cf6a,
  skin: 0xd8b4a0,
};

const verdicts = { right: 0x1f9d57, wrong: 0xe0393f };

const route = ["mouth", "esophagus", "stomach", "small_intestine", "large_intestine"];

const home = { target: [0, 1100, 100], distance: 1150 };
const tiny = ["villus", "alveolus", "nephron"];
const squeezing = ["esophagus", "small_intestine", "large_intestine"];

export const mountImpl =
  (element: HTMLElement) =>
  (pick: (organ: string) => () => void) =>
  (micro: Micro) =>
  async (): Promise<Viewer> => {
    const [three, controlling]: [Three, Three] = await Promise.all([
      import("three"),
      import("three/addons/controls/OrbitControls.js"),
    ]);
    const manifest: Manifest = await fetch("anatomy/manifest.json").then((found) => found.json());

    const renderer = new three.WebGLRenderer({ antialias: true, alpha: true });
    renderer.setPixelRatio(Math.min(window.devicePixelRatio, 2));
    renderer.toneMapping = three.NeutralToneMapping;
    element.appendChild(renderer.domElement);

    const scene = new three.Scene();
    scene.add(new three.HemisphereLight(0xffffff, 0x3a2f45, 2.1));
    const sun = new three.DirectionalLight(0xffffff, 1.5);
    sun.position.set(500, 600, 900);
    scene.add(sun);
    const rim = new three.DirectionalLight(0xbcd2ff, 1.3);
    rim.position.set(-700, 200, -800);
    scene.add(rim);

    const camera = new three.PerspectiveCamera(32, 1, 10, 8000);
    const controls = new controlling.OrbitControls(camera, renderer.domElement);
    controls.enableDamping = true;
    controls.enablePan = false;
    controls.minDistance = 180;
    controls.maxDistance = 4000;
    controls.target.set(...home.target);
    camera.position.set(home.target[0], home.target[1], home.target[2]! + home.distance);

    const food = new three.Mesh(
      new three.SphereGeometry(9, 20, 16),
      new three.MeshBasicMaterial({ color: 0xfff2a8, depthTest: false, transparent: true }),
    );
    food.renderOrder = 10;
    food.visible = false;
    scene.add(food);

    const organs = new Map<string, Organ>();
    const loading = new Map<string, Promise<void>>();
    let shown = new Set<string>();
    let selected = "";
    let stage = -1;
    let trip: Trip | null = null;
    let aim: { target: any; distance: number } | null = null;
    let turn: number | null = null;
    let mapping = false;
    let chosen = "";
    let marked = new Set<string>();
    let hidden = new Set<string>();
    let only = new Set<string>();
    let right = new Set<string>();
    let wrong = new Set<string>();
    let zoning: { of: Uint8Array; names: string[] } | null = null;
    const labels = new Map<string, string>();
    let gone = false;
    let waiting = 0;

    const build = (system: string, part: Part, buffer: ArrayBuffer): void => {
      const packed = new Uint16Array(buffer, part.positions, part.vertices * 3);
      const points = new Float32Array(part.vertices * 3);

      for (let index = 0; index < part.vertices; index++) {
        const x = part.low[0] + packed[index * 3]! * part.step[0];
        const y = part.low[1] + packed[index * 3 + 1]! * part.step[1];
        const z = part.low[2] + packed[index * 3 + 2]! * part.step[2];
        points.set([x, z, -y], index * 3);
      }

      const geometry = new three.BufferGeometry();
      geometry.setAttribute("position", new three.BufferAttribute(points.slice(), 3));
      geometry.setIndex(
        new three.BufferAttribute(new Uint32Array(buffer, part.indices, part.triangles * 3), 1),
      );
      geometry.computeVertexNormals();
      geometry.computeBoundingBox();
      const center = geometry.boundingBox.getCenter(new three.Vector3());
      geometry.translate(-center.x, -center.y, -center.z);
      geometry.computeBoundingSphere();

      const material = new three.MeshStandardMaterial({
        color: colors[part.kind],
        roughness: 0.48,
        side: three.DoubleSide,
      });
      const base = part.id.endsWith("_lung") ? 0.45 : part.id === "skin" ? 0.1 : 1;
      material.transparent = base < 1;
      material.opacity = base;
      material.depthWrite = base >= 1;
      const mesh = new three.Mesh(geometry, material);
      mesh.position.copy(center);
      mesh.name = part.id;
      scene.add(mesh);
      if (part.zones !== undefined && part.names) {
        zoning = { of: new Uint8Array(buffer, part.zones, part.vertices), names: part.names };
        geometry.setAttribute(
          "color",
          new three.BufferAttribute(new Float32Array(part.vertices * 3), 3),
        );
      }

      organs.set(part.id, {
        id: part.id,
        kind: part.kind,
        name: part.name,
        system,
        mesh,
        points,
        center,
        opacity: base,
      });
    };

    const made = micro(three);

    for (const piece of made.pieces) {
      piece.mesh.geometry.computeBoundingBox();
      const center = piece.mesh.geometry.boundingBox.getCenter(new three.Vector3());
      piece.mesh.geometry.translate(-center.x, -center.y, -center.z);
      piece.mesh.geometry.computeBoundingSphere();
      piece.mesh.position.copy(center);
      colors[piece.id] = piece.color;
      scene.add(piece.mesh);
      organs.set(piece.id, {
        id: piece.id,
        kind: piece.id,
        name: piece.name,
        system: piece.system,
        mesh: piece.mesh,
        points: new Float32Array(),
        center,
        opacity: piece.opacity,
      });
    }

    made.motes.forEach((mote) => scene.add(mote.mesh));

    const load = (system: string): Promise<void> => {
      if (tiny.includes(system)) {
        return Promise.resolve();
      }

      let found = loading.get(system);

      if (!found) {
        found = fetch(`anatomy/${system}.bin`)
          .then((response) => {
            if (!response.ok) {
              throw new Error(system);
            }

            return response.arrayBuffer();
          })
          .then((buffer) => {
            if (!gone) {
              manifest[system]?.forEach((part) => build(system, part, buffer));
              paint();

              if (selected === "" && stage < 0) {
                frame();
              }
            }
          })
          .catch(() => {
            loading.delete(system);
          })
          .finally(() => {
            waiting--;
            element.classList.toggle("is-loading", waiting > 0);
          });
        waiting++;
        element.classList.add("is-loading");
        loading.set(system, found);
      }

      return found;
    };

    const tints = [0xe8c3a8, 0xdcae92, 0xf0d2b8, 0xd3a48c];

    const verdict = (id: string): number | undefined =>
      right.has(id) ? verdicts.right : wrong.has(id) ? verdicts.wrong : undefined;

    const colorZones = (): void => {
      const skin = organs.get("skin");

      if (!skin || !zoning) {
        return;
      }

      const colors = skin.mesh.geometry.attributes.color;
      const shade = new three.Color();

      zoning.of.forEach((zone, index) => {
        const area = zoning!.names[zone]!;
        const lit = right.size === 0 && area === chosen;
        shade.set(verdict(area) ?? (lit ? 0xf0602a : tints[zone % tints.length]!));
        colors.setXYZ(index, shade.r, shade.g, shade.b);
      });
      colors.needsUpdate = true;
    };

    const paint = (): void => {
      const focused = stage >= 0 ? route[stage]! : selected;

      for (const organ of organs.values()) {
        const material = organ.mesh.material;
        const judged = !mapping && right.size > 0;
        const answer = judged ? verdict(organ.id) : undefined;
        const lit =
          only.size === 0 &&
          (judged ? answer !== undefined : marked.has(organ.id) || organ.id === focused);
        const faded = only.size === 0 && (judged || marked.size > 0 || focused !== "") && !lit;
        const opacity = faded
          ? Math.min(0.09, organ.opacity)
          : answer !== undefined
            ? Math.max(0.85, organ.opacity)
            : organ.opacity * (stage >= 0 ? 0.55 : 1);
        material.color.set(answer ?? colors[organ.kind]);
        const solid = mapping && organ.id === "skin" && marked.size === 0;

        organ.mesh.visible =
          only.size > 0 ? only.has(organ.id) : shown.has(organ.system) && !hidden.has(organ.id);
        material.opacity = solid ? 1 : opacity;
        material.transparent = material.opacity < 1;
        material.depthWrite = material.opacity >= 1;

        if (organ.id === "skin") {
          material.vertexColors = solid;
          material.color.set(solid ? 0xffffff : colors.skin);
        }
        material.emissive.set(
          answer !== undefined
            ? answer
            : lit
              ? organ.kind === "bone" || organ.kind === "muscle"
                ? 0xf0602a
                : colors[organ.kind]
              : 0x000000,
        );
        material.emissiveIntensity =
          lit && (organ.kind === "bone" || organ.kind === "muscle") ? 0.55 : 0.28;
        material.needsUpdate = true;
      }

      colorZones();

      for (const mote of made.motes) {
        mote.mesh.visible = shown.has(mote.system);
      }
    };

    const average = (organ: Organ, near: (x: number, y: number) => boolean, fallback: any) => {
      const sum = new three.Vector3();
      let count = 0;

      for (let index = 0; index < organ.points.length; index += 3) {
        if (near(organ.points[index]!, organ.points[index + 1]!)) {
          sum.x += organ.points[index]!;
          sum.y += organ.points[index + 1]!;
          sum.z += organ.points[index + 2]!;
          count++;
        }
      }

      return count > 0 ? sum.divideScalar(count) : fallback;
    };

    const along = (organ: Organ, spots: [number, number][]) =>
      spots.map(([x, y]) =>
        average(
          organ,
          (px, py) => Math.hypot(px - x, py - y) < 28,
          new three.Vector3(x, y, organ.center.z),
        ),
      );

    const path = (at: number) => {
      const organ = organs.get(route[at]!)!;

      if (organ.id === "mouth") {
        return [new three.Vector3(0, 1455, 178), organ.center];
      }

      if (organ.id === "esophagus") {
        return [1385, 1340, 1290, 1240, 1190, 1130].map((level) =>
          average(organ, (_, y) => Math.abs(y - level) < 14, organ.center),
        );
      }

      if (organ.id === "stomach") {
        return along(organ, [
          [25, 1135],
          [60, 1110],
          [55, 1070],
          [5, 1060],
        ]);
      }

      if (organ.id === "small_intestine") {
        return along(organ, [
          [-35, 1050],
          [-40, 1000],
          [40, 990],
          [55, 955],
          [-40, 950],
          [-45, 915],
          [50, 905],
          [45, 870],
          [-45, 865],
          [-70, 850],
        ]);
      }

      return along(organ, [
        [-85, 850],
        [-95, 930],
        [-90, 1010],
        [-40, 1020],
        [30, 1025],
        [90, 1045],
        [95, 970],
        [90, 880],
        [45, 840],
        [5, 800],
        [0, 770],
      ]);
    };

    const relax = (): void => {
      for (const organ of organs.values()) {
        if (squeezing.includes(organ.id)) {
          const position = organ.mesh.geometry.attributes.position;

          for (let index = 0; index < organ.points.length; index += 3) {
            position.array[index] = organ.points[index]! - organ.center.x;
            position.array[index + 1] = organ.points[index + 1]! - organ.center.y;
            position.array[index + 2] = organ.points[index + 2]! - organ.center.z;
          }

          position.needsUpdate = true;
          organ.mesh.geometry.computeVertexNormals();
        }
      }
    };

    const squeeze = (organ: Organ, ahead: any, behind: any): void => {
      const position = organ.mesh.geometry.attributes.position;
      const reach = organ.id === "esophagus" ? 28 : 34;

      for (let index = 0; index < organ.points.length; index += 3) {
        let x = organ.points[index]!;
        let y = organ.points[index + 1]!;
        let z = organ.points[index + 2]!;

        for (const [spot, pull] of [
          [ahead, -0.55],
          [behind, 0.6],
        ] as const) {
          const near = Math.hypot(x - spot.x, y - spot.y, z - spot.z) / reach;

          if (near < 1) {
            const force = pull * (1 - near * near) ** 2;
            x += (spot.x - x) * force;
            y += (spot.y - y) * force;
            z += (spot.z - z) * force;
          }
        }

        position.array[index] = x - organ.center.x;
        position.array[index + 1] = y - organ.center.y;
        position.array[index + 2] = z - organ.center.z;
      }

      position.needsUpdate = true;
      organ.mesh.geometry.computeVertexNormals();
    };

    const flyTo = (target: any, distance: number): void => {
      aim = { target: target.clone(), distance };
    };

    const frame = (): void => {
      if (only.size > 0) {
        const alone = new three.Box3();
        [...organs.values()]
          .filter((organ) => only.has(organ.id))
          .forEach((organ) => alone.expandByObject(organ.mesh));

        if (!alone.isEmpty()) {
          const size = alone.getSize(new three.Vector3());
          const tall = Math.max(size.y, size.x / camera.aspect) / 0.46;
          flyTo(
            alone.getCenter(new three.Vector3()),
            Math.min(3900, Math.max(260, tall + size.z / 2)),
          );
        }

        return;
      }

      const seen = [...organs.values()].filter((organ) => shown.has(organ.system));
      const picked = seen.filter((organ) => marked.has(organ.id));
      const solid =
        picked.length > 0 ? picked : mapping ? [] : seen.filter((organ) => organ.id !== "skin");
      const box = new three.Box3();
      (solid.length > 0 ? solid : seen).forEach((organ) => box.expandByObject(organ.mesh));

      if (box.isEmpty()) {
        return;
      }

      const size = box.getSize(new three.Vector3());
      const tall = Math.max(size.y, size.x / camera.aspect) / 0.54;
      const distance = Math.min(3900, Math.max(330, tall + size.z / 2));
      flyTo(box.getCenter(new three.Vector3()), distance);
    };

    const select = (organ: string): void => {
      selected = organ;
      const found = organs.get(organ);

      if (stage < 0 && only.size === 0) {
        if (found) {
          const radius = found.mesh.geometry.boundingSphere.radius;
          flyTo(found.center, Math.min(2600, Math.max(480, radius * 7)));
        } else {
          frame();
        }
      }

      paint();
    };

    const travel = (next: number): void => {
      if (next !== stage) {
        relax();
      }

      stage = next;

      if (next < 0) {
        trip = null;
        food.visible = false;
        select(selected);
        return;
      }

      void load("digestive").then(() => {
        if (gone || stage !== next || !organs.has(route[next]!)) {
          return;
        }

        const curve = new three.CatmullRomCurve3(path(next), false, "centripetal");
        trip = { curve, started: performance.now(), lasts: 4600 };
        food.visible = true;
        flyTo(organs.get(route[next]!)!.center, next === 1 ? 850 : 620);
        paint();
      });
    };

    const show = (systems: string[]): void => {
      shown = new Set(systems);
      systems.forEach((system) => void load(system));
      paint();
    };

    const still = window.matchMedia("(prefers-reduced-motion: reduce)").matches;

    const animate = (time: number): void => {
      if (!still) {
        const beat = Math.pow(Math.max(0, Math.sin((time / 1000) * Math.PI * 2.3)), 6);
        const breath = (1 - Math.cos((time / 4200) * Math.PI * 2)) / 2;
        organs.get("heart")?.mesh.scale.setScalar(1 + beat * 0.06);

        for (const lung of ["right_lung", "left_lung"]) {
          organs.get(lung)?.mesh.scale.setScalar(1 + breath * 0.05);
        }

        const diaphragm = organs.get("diaphragm");

        if (diaphragm) {
          diaphragm.mesh.position.y = diaphragm.center.y - breath * 16;
        }
      }

      if (trip) {
        const passed = ((time - trip.started) % trip.lasts) / trip.lasts;
        food.position.copy(trip.curve.getPointAt(passed));
        food.scale.setScalar(1 - stage * 0.12);
        const organ = organs.get(route[stage]!);

        if (organ && !still && squeezing.includes(organ.id)) {
          squeeze(organ, food.position, trip.curve.getPointAt(Math.max(0, passed - 0.1)));
        }

        if (organ?.id === "stomach" && !still) {
          organ.mesh.scale.setScalar(1 + Math.sin(time / 260) * 0.045);
        }
      } else {
        organs.get("stomach")?.mesh.scale.setScalar(1);
      }

      for (const mote of made.motes) {
        if (mote.mesh.visible) {
          mote.mesh.position.copy(mote.curve.getPointAt((time / mote.lasts + mote.offset) % 1));
        }
      }

      if (aim) {
        const offset = camera.position.clone().sub(controls.target);
        const distance = offset.length();
        controls.target.lerp(aim.target, 0.09);
        offset.setLength(distance + (aim.distance - distance) * 0.09);
        camera.position.copy(controls.target).add(offset);

        if (
          controls.target.distanceTo(aim.target) < 1 &&
          Math.abs(offset.length() - aim.distance) < 2
        ) {
          aim = null;
        }
      }

      if (turn !== null) {
        const offset = camera.position.clone().sub(controls.target);
        const round = new three.Spherical().setFromVector3(offset);
        const gap = Math.atan2(Math.sin(turn - round.theta), Math.cos(turn - round.theta));
        round.theta += gap * 0.12;
        round.phi += (Math.PI / 2 - round.phi) * 0.12;
        camera.position.copy(controls.target).add(offset.setFromSpherical(round));

        if (Math.abs(gap) < 0.01) {
          turn = null;
        }
      }

      controls.update();
      renderer.render(scene, camera);
    };

    const sizes = new ResizeObserver(() => {
      const { clientWidth, clientHeight } = element;

      if (clientWidth > 0 && clientHeight > 0) {
        renderer.setSize(clientWidth, clientHeight, false);
        camera.aspect = clientWidth / clientHeight;
        camera.updateProjectionMatrix();
      }
    });
    sizes.observe(element);

    const ray = new three.Raycaster();
    const within = new Set(made.pieces.map((piece) => piece.id));
    let pressed: [number, number] | null = null;

    renderer.domElement.addEventListener("pointerdown", (event: PointerEvent) => {
      pressed = [event.clientX, event.clientY];
      aim = null;
      turn = null;
    });

    renderer.domElement.addEventListener("pointerup", (event: PointerEvent) => {
      if (!pressed || Math.hypot(event.clientX - pressed[0], event.clientY - pressed[1]) > 6) {
        return;
      }

      pick(under(event)?.id ?? "")();
    });

    const tip = document.createElement("span");
    tip.className = "anatomy-tip";
    tip.hidden = true;
    element.appendChild(tip);
    let hinting = true;

    const under = (event: PointerEvent): Organ | undefined => {
      const box = renderer.domElement.getBoundingClientRect();
      const point = new three.Vector2(
        ((event.clientX - box.left) / box.width) * 2 - 1,
        1 - ((event.clientY - box.top) / box.height) * 2,
      );
      ray.setFromCamera(point, camera);
      const meshes = [...organs.values()]
        .filter((organ) => (mapping || organ.id !== "skin") && organ.mesh.visible)
        .map((organ) => organ.mesh);
      const hits = ray.intersectObjects(meshes, false);
      const behind = hits.find(
        (next: any) => within.has(next.object.name) && organs.get(next.object.name)!.opacity >= 0.5,
      );
      const hit = behind ?? hits[0];
      const found = hit ? organs.get(hit.object.name) : undefined;

      if (found?.id === "skin" && zoning) {
        const zone = zoning.names[zoning.of[hit.face.a]!]!;
        const side = hit.point.x < 0 ? " (lado direito)" : " (lado esquerdo)";
        return marked.size > 0
          ? undefined
          : { ...found, id: `zone:${zone}`, name: (labels.get(zone) ?? zone) + side };
      }

      return found;
    };

    renderer.domElement.addEventListener("pointermove", (event: PointerEvent) => {
      const found = hinting && event.pointerType === "mouse" && !event.buttons && under(event);
      tip.hidden = !found;

      if (found) {
        const box = element.getBoundingClientRect();
        tip.textContent = found.name;
        const x = event.clientX - box.left;
        const left = x + 14 + tip.offsetWidth > box.width ? x - 14 - tip.offsetWidth : x + 14;
        tip.style.translate = `${Math.max(4, left)}px ${event.clientY - box.top + 14}px`;
      }
    });

    renderer.domElement.addEventListener("pointerleave", () => {
      tip.hidden = true;
    });

    const hints = (on: boolean): void => {
      hinting = on;
      tip.hidden = true;
    };

    const map =
      (on: boolean) =>
      (next: string): void => {
        mapping = on;
        chosen = next;
        paint();
      };

    const hide = (ids: string[]): void => {
      hidden = new Set(ids);
      paint();
    };

    const isolate = (ids: string[]): void => {
      const changed = ids.length !== only.size || ids.some((id) => !only.has(id));
      only = new Set(ids);
      paint();

      if (changed) {
        frame();
      }
    };

    const mark = (ids: string[]): void => {
      const changed = ids.length !== marked.size || ids.some((id) => !marked.has(id));
      marked = new Set(ids);
      paint();

      if (changed && selected === "" && stage < 0) {
        frame();
      }
    };

    const judge =
      (correct: string[]) =>
      (mistaken: string[]): void => {
        right = new Set(correct);
        wrong = new Set(mistaken);
        paint();
      };

    const face = (back: boolean): void => {
      turn = back ? Math.PI : 0;
    };

    const name =
      (id: string) =>
      (label: string): void => {
        labels.set(id, label);
      };

    const parts: Listed[] = [
      ...Object.entries(manifest).flatMap(([system, listed]) =>
        listed.map(({ id, kind, name, quiz }) => ({ id, kind, name, quiz, system })),
      ),
      ...made.pieces.map(({ id, name, system }) => ({ id, kind: id, name, quiz: true, system })),
    ];

    renderer.setAnimationLoop(animate);

    const dispose = (): void => {
      gone = true;
      renderer.setAnimationLoop(null);
      sizes.disconnect();
      controls.dispose();

      for (const organ of organs.values()) {
        organ.mesh.geometry.dispose();
        organ.mesh.material.dispose();
      }

      for (const mote of made.motes) {
        mote.mesh.geometry.dispose();
        mote.mesh.material.dispose();
      }

      food.geometry.dispose();
      food.material.dispose();
      renderer.dispose();
      renderer.forceContextLoss();
      renderer.domElement.remove();
      tip.remove();
    };

    return {
      hide,
      isolate,
      name,
      map,
      mark,
      face,
      parts,
      hints,
      judge,
      show,
      select,
      travel,
      dispose,
    };
  };

export const showImpl = (viewer: Viewer) => (systems: string[]) => (): void => viewer.show(systems);

export const judgeImpl = (viewer: Viewer) => (right: string[]) => (wrong: string[]) => (): void =>
  viewer.judge(right)(wrong);

export const selectImpl = (viewer: Viewer) => (organ: string) => (): void => viewer.select(organ);

export const travelImpl = (viewer: Viewer) => (stage: number) => (): void => viewer.travel(stage);

export const mapImpl = (viewer: Viewer) => (on: boolean) => (selected: string) => (): void =>
  viewer.map(on)(selected);

export const markImpl = (viewer: Viewer) => (ids: string[]) => (): void => viewer.mark(ids);

export const faceImpl = (viewer: Viewer) => (back: boolean) => (): void => viewer.face(back);

export const hideImpl = (viewer: Viewer) => (ids: string[]) => (): void => viewer.hide(ids);

export const isolateImpl = (viewer: Viewer) => (ids: string[]) => (): void => viewer.isolate(ids);

export const nameImpl = (viewer: Viewer) => (id: string) => (name: string) => (): void =>
  viewer.name(id)(name);

export const partsImpl = (viewer: Viewer): Listed[] => viewer.parts;

export const hintsImpl = (viewer: Viewer) => (on: boolean) => (): void => viewer.hints(on);

export const disposeImpl = (viewer: Viewer) => (): void => viewer.dispose();
