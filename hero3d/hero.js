// Animated 3D hero for the home page.
// Riding Mountain National Park in winter (snow, hillshade, trees as dense as the lidar canopy cover), a
// stylized fixed-wing survey drone flying north-south transects (blue), sweeping its
// camera across the strip and circling each moose it finds (half a turn to two
// turns). Moose appear as the drone reaches them and stay for the rest of the round.
// Data: hero3d/scene.json, height.bin, terrain.jpg (built by _tools/hero/build_hero_data.R).
// The drone and moose are drawn far larger than real size, so they stay visible.

import * as THREE from './vendor/three.module.min.js';

const container = document.getElementById('hero3d');

function webglAvailable() {
  try {
    const c = document.createElement('canvas');
    return !!(c.getContext('webgl2') || c.getContext('webgl'));
  } catch (e) {
    return false;
  }
}

if (container && webglAvailable()) {
  init().catch((err) => console.warn('hero3d:', err));
}

async function init() {
  const base = new URL('./', import.meta.url);
  const V = new URL(import.meta.url).search; // same version tag as hero.js?v=..., so updates aren't cached
  const [scn, buf, tex] = await Promise.all([
    fetch(new URL('scene.json' + V, base)).then((r) => r.json()),
    fetch(new URL('height.bin' + V, base)).then((r) => r.arrayBuffer()),
    new THREE.TextureLoader().loadAsync(new URL('terrain.jpg' + V, base).href),
  ]);

  // ---------------------------------------------------------------- this visit
  // Every visit is different: the survey starts on a random line, and the moose
  // (2 per line, from candidate spots along it, set 100-700 m off the line) are
  // drawn afresh. ?line=N and ?t=seconds fix the start for checking.
  const q = new URLSearchParams(location.search);
  const nL = scn.flight.length;
  const startLine = q.has('line') ? (((Number(q.get('line')) - 1) % nL) + nL) % nL : Math.floor(Math.random() * nL);
  for (const f of scn.flight) {
    // spot: [x, y] on the line; room: [west, east], how far (km) it may move and
    // stay inside the park and on the canopy layer
    const spots = f.spots.map((s, i) => [s[0], s[1], f.room[i][0], f.room[i][1]]);
    for (let i = spots.length - 1; i > 0; i--) { // shuffle
      const j = Math.floor(Math.random() * (i + 1));
      [spots[i], spots[j]] = [spots[j], spots[i]];
    }
    const picked = [];
    for (const s of spots) if (picked.length < 2 && picked.every((o) => Math.abs(o[1] - s[1]) > 6)) picked.push(s);
    f.moose = picked.map(([x, y, west, east]) => {
      const sides = [[-1, west], [1, east]].filter(([, r]) => r >= 0.1);
      if (!sides.length) return [x, y];
      const [sgn, r] = sides[Math.floor(Math.random() * sides.length)];
      return [x + sgn * (0.1 + (r - 0.1) * Math.random()), y];
    });
  }

  // ---------------------------------------------------------------- terrain
  const VEX = 5;           // vertical exaggeration
  const MOOSE_SCALE = 1.05;               // moose model scale
  const MOOSE_H = 0.64 * MOOSE_SCALE;     // moose height, to the antlers (km, exaggerated)
  const CLEAR = 2 * MOOSE_H;              // drone height above ground: twice the moose
  const REVEAL_LEAD = 1.0;                // a moose appears this many seconds before the drone leaves the line for it
  const g = scn.grid;
  const nc = g.ncol, nr = g.nrow, res = g.res_km;
  const W = (nc - 1) * res, H = (nr - 1) * res;
  const raw = new Uint16Array(buf);
  const hmin = scn.heights.min_m;
  const hgt = new Float32Array(nc * nr);
  for (let i = 0; i < hgt.length; i++) hgt[i] = ((raw[i] * scn.heights.scale_m - hmin) / 1000) * VEX;

  // scene.json coordinates are km east and south of the north-west corner of the grid
  const wx = (x) => x - res / 2 - W / 2;
  const wz = (y) => y - res / 2 - H / 2;

  function heightAt(x, z) {
    const c = Math.min(Math.max(((x + W / 2) / W) * (nc - 1), 0), nc - 1.001);
    const r = Math.min(Math.max(((z + H / 2) / H) * (nr - 1), 0), nr - 1.001);
    const c0 = Math.floor(c), r0 = Math.floor(r), fc = c - c0, fr = r - r0;
    const i = r0 * nc + c0;
    return (hgt[i] * (1 - fc) + hgt[i + 1] * fc) * (1 - fr) + (hgt[i + nc] * (1 - fc) + hgt[i + nc + 1] * fc) * fr;
  }

  const scene = new THREE.Scene();
  const BG = 0xffffff;
  scene.background = new THREE.Color(BG);
  scene.fog = new THREE.Fog(BG, 16, 40);

  const geo = new THREE.PlaneGeometry(W, H, nc - 1, nr - 1);
  geo.rotateX(-Math.PI / 2);
  const pos = geo.attributes.position;
  for (let i = 0; i < pos.count; i++) pos.setY(i, hgt[i]);
  geo.computeVertexNormals();
  tex.colorSpace = THREE.SRGBColorSpace;
  const renderer = new THREE.WebGLRenderer({ antialias: true, alpha: false });
  tex.anisotropy = renderer.capabilities.getMaxAnisotropy();
  const terrain = new THREE.Mesh(geo, new THREE.MeshBasicMaterial({ map: tex }));
  scene.add(terrain);

  scene.add(new THREE.AmbientLight(0xffffff, 1.6));
  const sun = new THREE.DirectionalLight(0xffffff, 2.2);
  sun.position.set(-30, 40, -20);
  scene.add(sun);

  // ---------------------------------------------------------------- moose
  const mooseList = [];
  const brown = new THREE.MeshLambertMaterial({ color: 0x3b2a1e });
  const antlerMat = new THREE.MeshLambertMaterial({ color: 0xc9b28a });
  function makeMoose() {
    const m = new THREE.Group();
    const box = (w, h, d, mat, x, y, z, rx = 0) => {
      const b = new THREE.Mesh(new THREE.BoxGeometry(w, h, d), mat);
      b.position.set(x, y, z);
      b.rotation.x = rx;
      m.add(b);
      return b;
    };
    box(0.2, 0.22, 0.48, brown, 0, 0.36, 0);                 // body
    for (const [x, z] of [[-0.07, 0.18], [0.07, 0.18], [-0.07, -0.18], [0.07, -0.18]]) box(0.05, 0.26, 0.05, brown, x, 0.13, z);
    box(0.09, 0.18, 0.1, brown, 0, 0.5, 0.26, -0.5);          // neck
    const head = box(0.09, 0.09, 0.2, brown, 0, 0.56, 0.36);   // head
    for (const s of [-1, 1]) {
      const a = box(0.18, 0.015, 0.1, antlerMat, s * 0.11, 0.64, 0.3);
      a.rotation.z = s * 0.35;
    }
    m.userData.head = head;
    return m;
  }
  const placeMoose = (mx, my, show) => {
    const x = wx(mx), z = wz(my);
    const m = makeMoose();
    m.position.set(x, heightAt(x, z), z);
    m.rotation.y = Math.random() * Math.PI * 2;
    m.scale.setScalar(show ? MOOSE_SCALE : 0.001);
    m.visible = show;
    scene.add(m);
    return m;
  };
  // moose the survey finds: hidden until the drone gets close, then they stay
  const ringGeo = new THREE.RingGeometry(0.32, 0.38, 48);
  ringGeo.rotateX(-Math.PI / 2);
  scn.flight.forEach((f, k) => {
    for (const [mx, my] of f.moose) {
      const model = placeMoose(mx, my, false);
      const p = model.position;
      const ring = new THREE.Mesh(ringGeo, new THREE.MeshBasicMaterial({ color: 0xff8a00, transparent: true, opacity: 0, depthWrite: false }));
      ring.position.set(p.x, p.y + 0.05, p.z);
      scene.add(ring);
      mooseList.push({ pos: p.clone(), ring, model, glow: 0, show: 0, revealU: 0, line: k + 1 });
    }
  });

  // ---------------------------------------------------------------- transects (blue)
  function drapedLine(pts2, step, lift) {
    const out = [];
    for (let k = 0; k < pts2.length - 1; k++) {
      const [x1, y1] = pts2[k], [x2, y2] = pts2[k + 1];
      const n = Math.max(1, Math.ceil(Math.hypot(x2 - x1, y2 - y1) / step));
      for (let j = 0; j <= n; j++) {
        if (k > 0 && j === 0) continue;
        const x = wx(x1 + ((x2 - x1) * j) / n), z = wz(y1 + ((y2 - y1) * j) / n);
        out.push(new THREE.Vector3(x, heightAt(x, z) + lift, z));
      }
    }
    return new THREE.BufferGeometry().setFromPoints(out);
  }
  const transectMat = new THREE.LineBasicMaterial({ color: 0x2f6fb5, transparent: true, opacity: 0.7 });
  for (const t of scn.transects) scene.add(new THREE.Line(drapedLine(t, 0.25, 0.03), transectMat));

  // ---------------------------------------------------------------- flight path
  // Waypoints first (transects, circles round the moose, turns between lines),
  // then resampled every 100 m and smoothed, so every turn is a gentle curve.
  const R = 1.0; // loiter radius before smoothing (km)
  let seed = 1 + Math.floor(Math.random() * 2147483645); // new loiter lengths on every visit
  const rnd = () => (seed = (seed * 16807) % 2147483647) / 2147483647; // repeatable random numbers
  const way = [];
  const tags = []; // per waypoint: [line number, flight mode] for the on-screen display
  let curLine = 0;
  const add = (x, y, mode = "SURVEY") => { way.push([x, y]); tags.push([curLine, mode]); };
  const stopsAll = []; // per moose: where the drone leaves the line for it, or passes it
  let mi = 0;
  const flightWay = []; // first waypoint of each line
  scn.flight.forEach((f, k) => {
    curLine = k + 1;
    flightWay[k] = way.length;
    const [a, b] = f.line;
    const len = Math.hypot(b[0] - a[0], b[1] - a[1]);
    const d = [(b[0] - a[0]) / len, (b[1] - a[1]) / len];
    const lat = [-d[1], d[0]];
    const stops = f.moose
      .map((m, j) => ({ m, idx: mi + j, t: (m[0] - a[0]) * d[0] + (m[1] - a[1]) * d[1] }))
      .sort((p, q) => p.t - q.t);
    mi += f.moose.length;
    let t = 0;
    const at = (s) => [a[0] + d[0] * s, a[1] + d[1] * s];
    const lineTo = (tEnd) => {
      for (; t < tEnd; t += 0.8) add(...at(t));
      t = Math.max(t, tEnd);
    };
    // smooth curve (cubic Bezier) from p0 heading along v0 to p1 heading along v1
    const bez = (p0, v0, p1, v1, h) => {
      const c0 = [p0[0] + v0[0] * h, p0[1] + v0[1] * h], c1 = [p1[0] - v1[0] * h, p1[1] - v1[1] * h];
      for (let j = 1; j <= 12; j++) {
        const u = j / 12, w = 1 - u, A = w * w * w, B = 3 * w * w * u, C = 3 * w * u * u, D = u * u * u;
        add(A * p0[0] + B * c0[0] + C * c1[0] + D * p1[0], A * p0[1] + B * c0[1] + C * c1[1] + D * p1[1], "LOITER");
      }
    };
    const LEAD = 2.6; // km of line used to swing out to the circle, and to come back
    let lastLoiter = -Infinity;
    for (const s of stops) {
      const loiter = s.t - lastLoiter > 2 * LEAD + 1 && s.t > LEAD + 0.2 && s.t < len - LEAD - 0.2;
      if (!loiter) { // too close to the last one: seen in passing
        stopsAll.push({ idx: s.idx, loiter: false, pass: at(s.t - R) });
        continue;
      }
      const [mx, my] = s.m;
      // join the circle at its point nearest the line, already flying along the line,
      // so the drone swings out gently and curves round the moose
      const side = (mx - a[0]) * lat[0] + (my - a[1]) * lat[1] >= 0 ? 1 : -1;
      const pt = [mx - side * R * lat[0], my - side * R * lat[1]];
      const angT = Math.atan2(pt[1] - my, pt[0] - mx);
      const dir = -Math.sin(angT) * d[0] + Math.cos(angT) * d[1] >= 0 ? 1 : -1;
      lineTo(s.t - LEAD);
      const a0 = at(s.t - LEAD);
      add(...a0, "LOITER");
      bez(a0, d, pt, d, 1.0);
      stopsAll.push({ idx: s.idx, loiter: true, wi: way.length - 1, a, lat });
      // circle between half a turn and two turns
      const n = Math.max(12, Math.round(24 * (0.5 + 1.5 * rnd())));
      for (let j = 1; j <= n; j++) {
        const ang = angT + (dir * 2 * Math.PI * j) / 24;
        add(mx + R * Math.cos(ang), my + R * Math.sin(ang), "LOITER");
      }
      // leave the circle in the direction it is flying and curve back onto the line
      const angE = angT + (dir * 2 * Math.PI * n) / 24;
      const e = [mx + R * Math.cos(angE), my + R * Math.sin(angE)];
      const te = [-Math.sin(angE) * dir, Math.cos(angE) * dir];
      bez(e, te, at(s.t + LEAD), d, 1.6);
      t = s.t + LEAD + 0.8; // carry on along the line
      lastLoiter = s.t;
    }
    lineTo(len);
    // turn onto the next line, overshooting the end a little; after the last line
    // (east edge of the park), a straight transit back to line 1
    const next = scn.flight[(k + 1) % scn.flight.length].line[0];
    const transit = k === scn.flight.length - 1;
    add(b[0], b[1], transit ? "TRANSIT" : "TURN");
    if (!transit) add((b[0] + next[0]) / 2 + d[0] * 1.4, (b[1] + next[1]) / 2 + d[1] * 1.4, "TURN");
  });

  // resample every 100 m, then smooth (closed loop)
  const STEP = 0.1;
  const dense = [], vmap = [], dtag = [];
  for (let k = 0; k < way.length; k++) {
    const [x1, y1] = way[k], [x2, y2] = way[(k + 1) % way.length];
    vmap[k] = dense.length;
    const n = Math.ceil(Math.hypot(x2 - x1, y2 - y1) / STEP);
    for (let j = 0; j < n; j++) { dense.push([x1 + ((x2 - x1) * j) / n, y1 + ((y2 - y1) * j) / n]); dtag.push(tags[k]); }
  }
  const N = dense.length;
  function smoothLoop(vals, w, passes) {
    let cur = vals;
    for (let p = 0; p < passes; p++) {
      const out = new Array(N);
      for (let i = 0; i < N; i++) {
        const acc = cur[i].map(() => 0);
        for (let j = -w; j <= w; j++) {
          const v = cur[(i + j + N) % N];
          for (let c = 0; c < acc.length; c++) acc[c] += v[c];
        }
        out[i] = acc.map((s) => s / (2 * w + 1));
      }
      cur = out;
    }
    return cur;
  }
  const sm = smoothLoop(dense, 5, 3); // about +-1.5 km of rounding at sharp corners
  // height: follow the terrain smoothly, never lower than CLEAR above it
  const ground = sm.map(([x, y]) => [heightAt(wx(x), wz(y))]);
  const gSm = smoothLoop(ground, 5, 2);
  const alt = smoothLoop(gSm.map((g, i) => [Math.max(g[0], ground[i][0]) + CLEAR]), 3, 1);
  const path3 = sm.map(([x, y], i) => new THREE.Vector3(wx(x), alt[i][0], wz(y)));
  const curve = new THREE.CatmullRomCurve3(path3, true, 'centripetal');
  // arc length sampled finely (two samples per 100 m point) before measuring L:
  // a coarse sampling cuts the corners of the loiter circles and underestimates it
  curve.arcLengthDivisions = N * 2;
  curve.updateArcLengths();
  const L = curve.getLength();

  // when each moose appears: REVEAL_LEAD seconds before the drone leaves the
  // transect to circle it (or before it passes, if it doesn't circle)
  const SPEED = 1.5; // km per second along the path
  {
    const lengths = curve.getLengths(), div = lengths.length - 1;
    const uOf = (i) => lengths[Math.round((i / N) * div)] / L;
    for (const s of stopsAll) {
      let i;
      if (s.loiter) {
        i = vmap[s.wi];
        for (let k = 0; k < 80; k++) { // step back to where the path leaves the line
          const [x, y] = sm[(i - 1 + N) % N];
          if (Math.abs((x - s.a[0]) * s.lat[0] + (y - s.a[1]) * s.lat[1]) < 0.02) break;
          i = (i - 1 + N) % N;
        }
      } else {
        let best = Infinity;
        sm.forEach(([x, y], j) => {
          const dd = Math.hypot(x - s.pass[0], y - s.pass[1]);
          if (dd < best) { best = dd; i = j; }
        });
      }
      mooseList[s.idx].revealU = uOf(i) - (REVEAL_LEAD * SPEED) / L;
    }
  }

  // A survey this size takes more than one flight. The first flight starts on the
  // start line (uStart) and runs to the last line; the view fades out shortly before
  // it ends (uTs). The transit back to line 1 is not shown: the second flight fades
  // in on line 1 (uTe) and runs up to the start line, where the survey is complete.
  let uTs = 2, uTe = 2, uStart = 0;
  {
    const lens = curve.getLengths(), dv = lens.length - 1;
    const uAt = (i) => lens[Math.round((i / N) * dv)] / L;
    let i0 = -1, i1 = -1;
    for (let i = 0; i < N; i++) if (dtag[i][1] === "TRANSIT") { if (i0 < 0) i0 = i; i1 = i; }
    if (i0 >= 0) { uTs = uAt(i0) - 1.2 / L; uTe = uAt((i1 + 1) % N) + 1.8 / L; }
    uStart = uAt(vmap[flightWay[startLine]]) + 1.95 / L; // just past the turn onto the line
  }

  // flight line on the ground: the path flown so far, growing behind the drone
  const FSTEP = 0.1; // km between points
  const NF = Math.ceil(L / FSTEP);
  const flown = curve.getSpacedPoints(NF).map((q) => new THREE.Vector3(q.x, heightAt(q.x, q.z) + 0.05, q.z));
  const flightGeo = new THREE.BufferGeometry().setFromPoints(flown);
  flightGeo.setDrawRange(0, 0);
  const flightMat = new THREE.LineBasicMaterial({ color: 0x00452c, transparent: true, opacity: 0.9 });
  const flightLine = new THREE.Line(flightGeo, flightMat);
  flightLine.frustumCulled = false;
  scene.add(flightLine);
  const flightGeo2 = flightGeo.clone(); // second piece, after the transit
  flightGeo2.setDrawRange(0, 0);
  const flightLine2 = new THREE.Line(flightGeo2, flightMat);
  flightLine2.frustumCulled = false;
  scene.add(flightLine2);

  // ---------------------------------------------------------------- drone
  const drone = new THREE.Group();
  {
    const white = new THREE.MeshLambertMaterial({ color: 0xf4f4f2 });
    const solar = new THREE.MeshLambertMaterial({ color: 0x1f2836 });
    const red = new THREE.MeshLambertMaterial({ color: 0xb3261e });
    const part = (geom, mat, x, y, z) => {
      const p = new THREE.Mesh(geom, mat);
      p.position.set(x, y, z);
      drone.add(p);
      return p;
    };
    const fus = part(new THREE.CylinderGeometry(0.03, 0.018, 0.8, 10), white, 0, 0, 0);
    fus.rotation.x = Math.PI / 2;                                       // nose towards +z
    part(new THREE.BoxGeometry(1.5, 0.018, 0.13), solar, 0, 0.02, 0.08); // wing
    part(new THREE.BoxGeometry(1.5, 0.02, 0.02), white, 0, 0.02, 0.15);  // leading edge
    part(new THREE.BoxGeometry(0.07, 0.05, 0.22), red, 0, -0.035, 0.18); // payload pod
    part(new THREE.SphereGeometry(0.035, 12, 8), new THREE.MeshLambertMaterial({ color: 0x222222 }), 0, -0.06, 0.3); // gimbal
    part(new THREE.BoxGeometry(0.36, 0.014, 0.08), white, 0, 0.01, -0.38); // tailplane
    part(new THREE.BoxGeometry(0.014, 0.13, 0.09), white, 0, 0.07, -0.38); // fin
  }
  drone.scale.setScalar(1.3);
  scene.add(drone);

  // camera view: translucent cone from the gimbal to the ground, and its footprint
  const coneMat = new THREE.MeshBasicMaterial({ color: 0xffa630, transparent: true, opacity: 0.16, depthWrite: false, side: THREE.DoubleSide });
  const cone = new THREE.Mesh(new THREE.CylinderGeometry(0.0, 0.28, 1, 24, 1, true), coneMat);
  scene.add(cone);
  const footGeo = new THREE.CircleGeometry(0.3, 32);
  footGeo.rotateX(-Math.PI / 2);
  const foot = new THREE.Mesh(footGeo, new THREE.MeshBasicMaterial({ color: 0xffa630, transparent: true, opacity: 0.35, depthWrite: false }));
  scene.add(foot);

  // ---------------------------------------------------------------- camera and renderer
  const camera = new THREE.PerspectiveCamera(30, 2.4, 0.1, 200);
  renderer.setPixelRatio(Math.min(window.devicePixelRatio || 1, 2));
  const canvas = renderer.domElement;
  canvas.setAttribute('role', 'img');
  canvas.setAttribute('aria-label', container.dataset.label || '');
  container.appendChild(canvas);
  const fadeEl = document.createElement("div"); // fades the view between flights
  fadeEl.className = "hero-fade";
  canvas.after(fadeEl);

  // on-screen display along the top, a simplified version of the drone's video overlay
  const osd = document.createElement('div');
  osd.className = 'hero-osd';
  osd.setAttribute('aria-hidden', 'true');
  osd.innerHTML =
    '<div class="osd-l"><span class="osd-rec">● REC</span><span data-k="mode"></span></div>' +
    '<div class="osd-r"><span data-k="line"></span><span data-k="agl"></span><span data-k="bat"></span><span data-k="moose"></span></div>';
  container.appendChild(osd);
  const osdF = Object.fromEntries([...osd.querySelectorAll('[data-k]')].map((e) => [e.dataset.k, e]));
  const pad2 = (n) => String(n).padStart(2, '0');

  let dirty = true;
  function resize() {
    const w = container.clientWidth, h = container.clientHeight;
    if (!w || !h) return;
    renderer.setSize(w, h, false);
    camera.aspect = w / h;
    camera.updateProjectionMatrix();
    dirty = true; // resizing clears the canvas: draw again even when paused
  }
  new ResizeObserver(resize).observe(container);
  resize();

  // ---------------------------------------------------------------- RGB / thermal
  // In the site's dark mode the scene switches to the thermal camera's view: cold
  // snow dark, tree crowns warm and bright, moose white-hot.
  const isDark = () => document.body.classList.contains('quarto-dark');
  let thermal = null, thermalTex = null;
  async function setMode() {
    const want = isDark();
    if (want === thermal) return;
    if (want && !thermalTex) {
      try {
        const t = await new THREE.TextureLoader().loadAsync(new URL('terrain_thermal.jpg' + V, base).href);
        t.colorSpace = THREE.SRGBColorSpace;
        t.anisotropy = renderer.capabilities.getMaxAnisotropy();
        thermalTex = t;
      } catch (err) {
        console.warn('hero3d: thermal view not available', err);
        return; // stay in the RGB view
      }
      if (isDark() !== want) return; // switched back while loading
    }
    thermal = want;
    terrain.material.map = want ? thermalTex : tex;
    terrain.material.needsUpdate = true;
    const bg = want ? 0x141816 : 0xffffff;
    scene.background.set(bg);
    scene.fog.color.set(bg);
    brown.color.set(want ? 0xffffff : 0x3b2a1e);
    brown.emissive.set(want ? 0xe8e8e8 : 0x000000);
    antlerMat.color.set(want ? 0xbdbdbd : 0xc9b28a);
    antlerMat.emissive.set(want ? 0x777777 : 0x000000);
    transectMat.color.set(want ? 0x6fa8e8 : 0x2f6fb5);
    flightMat.color.set(want ? 0x7fd0a4 : 0x00452c);
    coneMat.color.set(want ? 0x3ddc6a : 0xffa630); // sensor view: green in thermal
    foot.material.color.set(want ? 0x3ddc6a : 0xffa630);
    dirty = true;
  }
  await setMode(); // before the first frame, so dark mode opens in the thermal view
  new MutationObserver(() => { setMode(); }).observe(document.body, { attributes: true, attributeFilter: ['class'] });

  // ---------------------------------------------------------------- click to enlarge
  // Like the figures (lightbox): click the animation or the Enlarge button; click
  // again, the backdrop, x or Esc to close. Buttons sit in one group, bottom right.
  const controls = document.createElement('div');
  controls.className = 'hero-controls';
  container.appendChild(controls);
  const zoomBtn = document.createElement('button');
  zoomBtn.type = 'button';
  zoomBtn.className = 'hero-btn';
  controls.appendChild(zoomBtn);
  const placeholder = document.createElement('div');
  const backdrop = document.createElement('div');
  backdrop.className = 'hero-backdrop';
  const closeBtn = document.createElement('button'); // in the page corner while enlarged
  closeBtn.type = 'button';
  closeBtn.className = 'hero-close';
  closeBtn.setAttribute('aria-label', 'Close enlarged view');
  closeBtn.textContent = '×';
  container.title = 'Click to enlarge';
  let zoomed = false;
  const setZoomLabel = () => {
    zoomBtn.textContent = zoomed ? 'Shrink' : 'Enlarge';
    zoomBtn.setAttribute('aria-expanded', String(zoomed));
  };
  setZoomLabel();
  function setZoom(on) {
    if (on === zoomed) return;
    zoomed = on;
    if (on) {
      placeholder.style.height = container.offsetHeight + 'px'; // keep the page from jumping
      container.before(placeholder);
      document.body.append(backdrop, closeBtn);
    } else {
      placeholder.remove();
      backdrop.remove();
      closeBtn.remove();
    }
    container.classList.toggle('zoomed', on);
    document.body.classList.toggle('hero-zoomed', on);
    container.title = on ? '' : 'Click to enlarge';
    setZoomLabel();
    resize();
  }
  container.addEventListener('click', (e) => { if (!e.target.closest('button')) setZoom(!zoomed); });
  zoomBtn.addEventListener('click', () => setZoom(!zoomed));
  closeBtn.addEventListener('click', () => { setZoom(false); zoomBtn.focus(); });
  backdrop.addEventListener('click', () => setZoom(false));
  document.addEventListener('keydown', (e) => { if (e.key === 'Escape') setZoom(false); });

  // ---------------------------------------------------------------- animation
  // ?t=seconds starts the flight later (for checking the animation)
  // ?t=seconds starts that far into the first flight (for checking)
  const t0 = q.has('t') ? Number(q.get('t')) : 0;
  let u = (uStart + (SPEED * t0) / L) % 1, heading = 0, time = t0;
  const focus = curve.getPointAt(0).clone();
  const aimTarget = new THREE.Vector3();
  const tmp = new THREE.Vector3(), tan = new THREE.Vector3(), up = new THREE.Vector3(0, 1, 0);
  let first = true, osdLast = -1, snap = false, fade = 0, fadeClock = 0, fadeAction = '';
  let phase = 1, flightStart = u; // phase 1: first flight, 2: second flight
  // a moose on the start line whose reveal point lies just before the start is
  // already found when a survey begins
  const foundAtStart = (m) => m.line === startLine + 1 && m.revealU < uStart && m.revealU > uStart - 5 / L;
  function newSurvey() {
    for (const m of mooseList) { m.found = foundAtStart(m); m.circled = m.done = false; }
    phase = 1;
    flightStart = u;
  }

  function frame(dt) {
    time += dt;
    const uPrev = u;
    // fade out at the end of the first flight (then jump past the transit to line 1,
    // fresh battery) and at the end of the survey (then a new survey starts)
    if (fade !== 1) u = (u + (SPEED * dt) / L) % 1;
    if (fade === 0) {
      if (phase === 1 && uPrev < uTs && u >= uTs) fadeAction = 'flight';
      else if (phase === 2 && uPrev < uStart && u >= uStart) fadeAction = 'survey';
      else fadeAction = '';
      if (fadeAction) { fade = 1; fadeClock = 0; fadeEl.classList.add('on'); }
    } else {
      fadeClock += dt;
      if (fade === 1 && fadeClock > 0.7) {
        if (fadeAction === 'flight') {
          u = uTe; snap = true;
          if (u >= uStart - 0.5 / L) newSurvey(); // started on line 1: survey complete
          else { phase = 2; flightStart = u; }
        } else newSurvey();
        fade = 2; fadeClock = 0; fadeEl.classList.remove('on');
      } else if (fade === 2 && fadeClock > 0.7) fade = 0;
    }
    const curTag = dtag[Math.floor(curve.getUtoTmapping(u) * N) % N]; // [line, flight mode] here
    const p = curve.getPointAt(u);
    curve.getTangentAt(u, tan);
    tan.y = 0;
    tan.normalize();
    drone.position.copy(p);
    drone.lookAt(tmp.copy(p).add(tan)); // level: no bank, no pitch

    // moose appear once the drone reaches them and stay for the rest of the round
    for (const m of mooseList) {
      // shown once found, and always when the drone is close: it never circles an empty spot
      // found once the drone reaches it (or comes close), then stays until the next round
      const passed = first ? (m.revealU >= uStart && m.revealU <= u) || foundAtStart(m) : uPrev < m.revealU && m.revealU <= u;
      m.found = m.found || passed || (m.line === curTag[0] && Math.hypot(m.pos.x - p.x, m.pos.z - p.z) < 2.0);
      m.seen = m.found;
      if (!m.seen) m.circled = m.done = false;
      m.show += ((m.seen ? 1 : 0) - m.show) * (first ? 1 : 1 - Math.exp(-dt * 12));
      m.model.visible = m.show > 0.01;
      m.model.scale.setScalar(MOOSE_SCALE * Math.max(m.show, 0.001));
    }

    // sensor: scans an arc ahead of the drone (never back onto the line already
    // flown). Once a moose is found it stays on it until the drone has circled it.
    const [line] = curTag;
    let target = null, td = Infinity;
    for (const m of mooseList) {
      // only moose on the line being flown, and not ones already behind the drone
      if (!m.seen || m.done || m.line !== line) continue;
      const d = Math.hypot(m.pos.x - p.x, m.pos.z - p.z);
      if (d < R * 1.35) m.circled = true;
      else if (!m.circled && (m.pos.x - p.x) * tan.x + (m.pos.z - p.z) * tan.z < 0) { m.done = true; continue; } // passed before the animation started
      else if (m.circled && d > R * 1.6) { m.done = true; continue; }
      if (d < td && d < 5) { td = d; target = m; }
    }
    let desired;
    if (target) {
      desired = target.pos.clone();
    } else {
      // in turns between lines (near the park edge) it looks straight down, so it
      // never looks outside the park
      const turning = curTag[1] === 'TURN' || curTag[1] === 'TRANSIT';
      const ang = turning ? 0 : Math.sin(time * 1.1) * 0.95; // +-55 degrees either side of the nose
      // lines end 0.5 km from the park boundary: near the end, look less far ahead
      const end = scn.flight[line - 1].line[1];
      const toEnd = (wx(end[0]) - p.x) * tan.x + (wz(end[1]) - p.z) * tan.z;
      const D = turning ? 0.2 : Math.min(1.5, Math.max(0.2, toEnd + 0.1));
      const c = Math.cos(ang), s = Math.sin(ang);
      desired = new THREE.Vector3(p.x + D * (tan.x * c + tan.z * s), 0, p.z + D * (tan.z * c - tan.x * s));
      desired.y = heightAt(desired.x, desired.z);
    }
    if (first || snap) aimTarget.copy(desired);
    aimTarget.lerp(desired, 1 - Math.exp(-dt * 4));
    const gimbal = new THREE.Vector3(0, -0.06, 0.3).applyMatrix4(drone.matrixWorld);
    const v = new THREE.Vector3().subVectors(gimbal, aimTarget);
    const len = v.length();
    cone.position.copy(aimTarget).addScaledVector(v, 0.5);
    cone.scale.set(1, len, 1);
    cone.quaternion.setFromUnitVectors(up, v.normalize());
    foot.position.set(aimTarget.x, aimTarget.y + 0.04, aimTarget.z);

    for (const m of mooseList) {
      m.glow += ((m === target ? 1 : 0) - m.glow) * (1 - Math.exp(-dt * 3));
      m.ring.material.opacity = m.glow * (0.55 + 0.35 * Math.sin(time * 5));
      m.model.userData.head.rotation.x = Math.sin(time * 0.8 + m.pos.x) * 0.15;
    }

    // on-screen display, five updates a second
    if (first || time - osdLast > 0.2) {
      osdLast = time;
      osdF.mode.textContent = `MODE: ${thermal ? 'THERMAL' : 'RGB'}`;
      osdF.line.textContent = `LINE: ${pad2(line)}/${scn.flight.length}`;
      osdF.agl.textContent = `AGL: ${120 + Math.round(Math.sin(time * 0.4) * 3)} m`;
      osdF.bat.textContent = `BAT: ${Math.round(98 - 70 * ((((u - flightStart) % 1) + 1) % 1))}%`;
      osdF.moose.textContent = `MOOSE: ${pad2(mooseList.filter((m) => m.seen).length)}`;
    }

    // flight line: everything flown in this survey. First flight: start line to here;
    // second flight: the whole first flight, and line 1 to here (the transit is not drawn)
    const iS = Math.floor(uStart * NF), iU = Math.floor(u * NF);
    if (phase === 1) {
      flightGeo.setDrawRange(iS, Math.max(0, iU - iS + 1));
      flightGeo2.setDrawRange(0, 0);
    } else {
      const iT = Math.floor(uTs * NF), iE = Math.floor(uTe * NF);
      flightGeo.setDrawRange(iS, Math.max(0, iT - iS + 1));
      flightGeo2.setDrawRange(iE, Math.max(0, iU - iE + 1));
    }

    // chase camera: behind and above the drone, looking along the line it flies.
    // The heading comes from a few km of path either side, so loiter circles
    // don't spin the view; turns onto the next line swing it round smoothly.
    const ahead = curve.getPointAt((u + 4 / L) % 1), behind = curve.getPointAt((u - 4 / L + 1) % 1);
    const want = Math.atan2(ahead.x - behind.x, ahead.z - behind.z);
    if (first || snap) heading = want;
    let dh = want - heading;
    dh = Math.atan2(Math.sin(dh), Math.cos(dh));
    heading += dh * (1 - Math.exp(-dt * 0.9));
    if (first || snap) focus.copy(p);
    focus.lerp(p, 1 - Math.exp(-dt * 2));
    const narrow = camera.aspect < 1.6 ? 1.35 : 1;
    const dist = 7.5 * narrow, el = 0.62;
    const hx = Math.sin(heading), hz = Math.cos(heading);
    camera.position.set(
      focus.x - hx * Math.cos(el) * dist,
      focus.y + Math.sin(el) * dist,
      focus.z - hz * Math.cos(el) * dist,
    );
    // aim at the drone, then tilt down so the drone sits a third of the way from
    // the top and the ground beneath and around it fills the rest of the view
    camera.lookAt(focus);
    camera.rotateX(-Math.atan(Math.tan(THREE.MathUtils.degToRad(camera.fov / 2)) / 3));

    renderer.render(scene, camera);
    snap = false;
    if (first) {
      first = false;
      container.classList.add('ready');
      const img = container.querySelector('.hero-fallback');
      if (img) setTimeout(() => { img.hidden = true; }, 900);
    }
  }

  // ---------------------------------------------------------------- play, pause, visibility
  // Starts on its own; the Pause button stops it
  let running = true, visible = true, last = null;
  const btn = document.createElement('button');
  btn.type = 'button';
  btn.className = 'hero-btn';
  const setLabel = () => {
    btn.textContent = running ? 'Pause' : 'Play';
    btn.setAttribute('aria-label', running ? 'Pause animation' : 'Play animation');
  };
  btn.addEventListener('click', () => { running = !running; setLabel(); });
  setLabel();
  controls.appendChild(btn);

  new IntersectionObserver((entries) => { visible = entries[0].isIntersecting; }).observe(container);

  function loop(ts) {
    requestAnimationFrame(loop);
    const dt = last === null ? 0 : Math.min((ts - last) / 1000, 0.05);
    last = ts;
    if ((running && visible && !document.hidden) || first) {
      frame(first ? 0.016 : dt);
      dirty = false;
    } else if (dirty) {
      renderer.render(scene, camera);
      dirty = false;
    }
  }
  requestAnimationFrame(loop);
}
