// NES check: will this house work in the game? For LibreSprite 1.3 (File > Scripts > nes-check).
//
// It cuts the drawing into 16x16 blocks exactly where `clojure -T:build pictures` will
// (asset-tools.pictures: this is the same steps), and shows them, with
//   red boxes     round blocks that can't work: too many colors, or a color the NES hasn't got
//   yellow boxes  round blocks that need a second palette of the house's own: there's room for one
// Then it says which palettes the house needs, and how many tiles it takes.
//
// "Next problem" selects a problem block in the drawing. The grid (Shift+G) is moved to where
// the blocks are cut. No pixel is ever changed. It only checks what shows: hidden layers don't count.

// GENERATED from palettes.edn and tiles.edn by `clojure -T:build palettes`, up to the end mark.
// backdrop: the ground. always: palettes every street has, free for a house to use too.
// house: palettes that are only for houses (and the road), one to a screen.
const GAME = {
  backdrop: "49aa10",
  always: {
    "grass": ["71f341", "386d00", "ebd320"],
    "trees": ["386d00", "306141", "794100"],
    "wood": ["ffa200", "c37100", "000000"]
  },
  house: {
    "asphalt": ["797979", "ffffff", "000000"],
    "cedar": ["797979", "c37100", "794100"]
  }
};
// END GENERATED

const TILES = 180;    // about how many 8x8 tiles there's room for (256, less the text's and a street's scenery)
const BLOCK = 16;

// The NES's colors, as the editor's NES palette has them: what to call each in palettes.edn
const COLORS = {
  "000000": ":black", "ffffff": ":white", "ebebeb": "0x20", "797979": "0x2D", "b2b2b2": ":gray", "a2a2a2": ":light-gray",
  "2000b2": ":dark-azure", "2800ba": ":dark-blue", "6110a2": ":dark-violet", "9a2079": ":dark-magenta",
  "b21030": ":dark-rose", "a23000": ":dark-red", "794100": ":dark-brown", "495900": ":dark-yellow",
  "386900": ":dark-chartreuse", "386d00": ":dark-green", "306141": ":dark-spring", "305182": ":dark-cyan",
  "4161fb": ":azure", "4141ff": ":blue", "9241f3": ":violet", "db41c3": ":magenta",
  "db4161": ":rose", "e35100": ":red", "c37100": ":brown", "8a8a00": ":yellow",
  "51a200": ":chartreuse", "49aa10": ":green", "49a269": ":spring", "4192c3": ":cyan",
  "61a2ff": ":light-azure", "5182ff": ":light-blue", "a271ff": ":light-violet", "f361ff": ":light-magenta",
  "ff61b2": ":light-rose", "ff7930": ":light-red", "ffa200": ":light-orange", "ebd320": ":light-yellow",
  "9aeb00": ":light-chartreuse", "71f341": ":light-green", "71e392": ":light-spring", "61d3e3": ":light-cyan",
  "92d3ff": ":pale-azure", "a2baff": ":pale-blue", "c3b2ff": ":pale-violet", "e3b2ff": ":pale-magenta",
  "ffbaeb": ":pale-rose", "ffcbba": ":pale-red", "ffdba2": ":pale-orange", "fff392": ":pale-yellow",
  "cbf382": ":pale-chartreuse", "a2f3a2": ":pale-green", "a2ffcb": ":pale-spring", "a2fff3": ":pale-cyan"
};

const hex = c => [c & 255, (c >>> 8) & 255, (c >>> 16) & 255].map(n => n.toString(16).padStart(2, "0")).join("");
const nameOf = h => COLORS[h] || "#" + h;
// A block's colors in words, short enough for a line of the window
const list = colors => colors.slice(0, 4).map(nameOf).join(" ") + (colors.length > 4 ? " + " + (colors.length - 4) + " more" : "");
const plural = (n, word) => n + " " + word + (n === 1 ? "" : "s");

// What shows on the canvas: a number a pixel, 0 for see-through, else 0xAABBGGRR
function flatten() {
  const w = sprite.width, h = sprite.height, out = new Uint32Array(w * h);
  const mode = sprite.colorMode, palette = sprite.palette, frame = app.activeFrameNumber;
  for (let i = 0; i < sprite.layerCount; i++) {
    const layer = sprite.layer(i);
    if (!layer || !layer.isVisible || !layer.isImage) continue;
    const cel = layer.cel(frame), image = cel && cel.image;
    if (!image) continue;
    const cw = image.width, ch = image.height, cx = cel.x, cy = cel.y;
    for (let y = 0; y < ch; y++) for (let x = 0; x < cw; x++) {
      const px = x + cx, py = y + cy;
      if (px < 0 || py < 0 || px >= w || py >= h) continue;
      let c = image.getPixel(x, y);
      if (mode === 2) {                          // indexed: color 0 is see-through, but for the background
        if (c === 0 && !layer.isBackground) continue;
        c = palette.get(c);
      } else if (mode === 1) {                   // grays
        const v = c & 255, a = (c >>> 8) & 255;
        c = v | v << 8 | v << 16 | a << 24;
      }
      c = c >>> 0;
      if (c >>> 24) out[py * w + px] = c;
    }
  }
  return { w, h, pixels: out };
}

// The things on the canvas, biggest first, each a list of places: whatever can't be
// reached from the edge over see-through pixels or the color of the top left corner
function things({ w, h, pixels }) {
  const ground = pixels[0], seen = new Uint8Array(w * h);
  const empty = i => pixels[i] === 0 || pixels[i] === ground;
  let todo = [];
  const visit = i => { if (!seen[i] && empty(i)) { seen[i] = 1; todo.push(i); } };
  for (let x = 0; x < w; x++) { visit(x); visit((h - 1) * w + x); }
  for (let y = 0; y < h; y++) { visit(y * w); visit(y * w + w - 1); }
  while (todo.length) {
    const i = todo.pop(), x = i % w;
    if (x > 0) visit(i - 1);
    if (x < w - 1) visit(i + 1);
    if (i >= w) visit(i - w);
    if (i < (h - 1) * w) visit(i + w);
  }
  const found = [];
  for (let start = 0; start < w * h; start++) {
    if (seen[start] || pixels[start] === 0) continue;
    const thing = [start];
    seen[start] = 1;
    for (let k = 0; k < thing.length; k++) {
      const x = thing[k] % w, y = (thing[k] - x) / w;
      for (let ny = Math.max(0, y - 1); ny <= Math.min(h - 1, y + 1); ny++)
        for (let nx = Math.max(0, x - 1); nx <= Math.min(w - 1, x + 1); nx++) {
          const n = ny * w + nx;
          if (!seen[n] && pixels[n] !== 0) { seen[n] = 1; thing.push(n); }
        }
    }
    found.push(thing);
  }
  return found.sort((a, b) => b.length - a.length);
}

// Where the importer puts the blocks: the fewest that cover it, slid (up to 7
// pixels) to where the fewest different tiles do
function place(canvas, thing) {
  let x0 = Infinity, y0 = Infinity, x1 = 0, y1 = 0;
  for (const i of thing) {
    const x = i % canvas.w, y = (i - x) / canvas.w;
    x0 = Math.min(x0, x); y0 = Math.min(y0, y); x1 = Math.max(x1, x + 1); y1 = Math.max(y1, y + 1);
  }
  const cols = Math.ceil((x1 - x0) / BLOCK), rows = Math.ceil((y1 - y0) / BLOCK);
  const W = cols * BLOCK, H = rows * BLOCK;
  const colors = new Map();                       // each color as one character, to compare tiles as text
  const at = dx => dy => {
    const grid = new Uint32Array(W * H);
    for (const i of thing) {
      const x = i % canvas.w, y = (i - x) / canvas.w;
      grid[(y - y0 + dy) * W + (x - x0 + dx)] = canvas.pixels[i];
    }
    return grid;
  };
  const tilesOf = grid => {
    const letters = new Array(grid.length);
    for (let i = 0; i < grid.length; i++) {
      let ch = colors.get(grid[i]);
      if (!ch) { ch = String.fromCharCode(33 + colors.size); colors.set(grid[i], ch); }
      letters[i] = ch;
    }
    const rowsOf = letters.join(""), different = new Set();
    for (let ty = 0; ty < H; ty += 8) for (let tx = 0; tx < W; tx += 8) {
      let tile = "";
      for (let y = 0; y < 8; y++) tile += rowsOf.substr((ty + y) * W + tx, 8);
      different.add(tile);
    }
    return different.size;
  };
  let best = null;
  for (let dy = 0; dy <= Math.min(7, H - (y1 - y0)); dy++)
    for (let dx = 0; dx <= Math.min(7, W - (x1 - x0)); dx++) {
      const grid = at(dx)(dy), tiles = tilesOf(grid);
      if (!best || tiles < best.tiles) best = { grid, tiles, x: x0 - dx, y: y0 - dy };
    }
  return { ...best, cols, rows, W, H };
}

const within = (colors, palette) => colors.every(c => palette.includes(c));
const join = (a, b) => [...new Set([...a, ...b])];

// Sets of colors packed into as few palettes of three as will do (or null, if it's hopeless)
function pack(sets) {
  sets = sets.filter((s, i) => !sets.some((t, j) => within(s, t) && (t.length > s.length || j < i)))
             .sort((a, b) => b.length - a.length);
  let steps = 0, best = null;
  const go = (i, palettes) => {
    if (++steps > 20000 || (best && palettes.length >= best.length)) return;
    if (i === sets.length) { best = palettes; return; }
    palettes.forEach((p, k) => {
      const both = join(p, sets[i]);
      if (both.length <= 3) go(i + 1, palettes.map((q, n) => n === k ? both : q));
    });
    go(i + 1, [...palettes, sets[i]]);
  };
  go(0, []);
  return best || [];
}

function check(canvas, thing) {
  const cut = place(canvas, thing);
  const blocks = [];
  for (let r = 0; r < cut.rows; r++) for (let c = 0; c < cut.cols; c++) {
    const used = new Set();
    let faint = false, drawn = false;
    for (let y = 0; y < BLOCK; y++) for (let x = 0; x < BLOCK; x++) {
      const p = cut.grid[(r * BLOCK + y) * cut.W + c * BLOCK + x];
      if (!p) continue;
      drawn = true;
      if (p >>> 24 !== 255) faint = true;
      const h = hex(p);
      if (h !== GAME.backdrop) used.add(h);
    }
    if (!drawn) continue;
    const colors = [...used], odd = colors.filter(h => !COLORS[h]);
    const block = { c, r, colors };
    if (faint) block.red = "has half see-through pixels";
    else if (odd.length) block.red = "has a color the NES hasn't got: " + nameOf(odd[0]);
    else if (colors.length > 3) block.red = "has " + colors.length + " colors, not 3 and the green";
    else {
      block.always = Object.keys(GAME.always).filter(n => within(colors, GAME.always[n]));
    }
    blocks.push(block);
  }
  // The blocks that no palette of the street's will do for need one that's the house's own
  const own = blocks.filter(b => !b.red && !b.always.length);
  const packs = pack(own.map(b => b.colors));
  const covers = p => own.filter(b => within(b.colors, p)).length;
  let main = packs.slice().sort((a, b) => covers(b) - covers(a))[0] || null;
  let known = null;
  if (main) {
    known = Object.keys(GAME.house).find(n => within(main, GAME.house[n])) || null;
    if (known) main = GAME.house[known];
    for (const b of own) if (!within(b.colors, main))
      b.yellow = "needs a second palette";
  }
  // of the street's palettes, the ones that are really needed (what fits the house's own uses that)
  const extra = [];
  for (const b of blocks.filter(b => b.always && b.always.length && !(main && within(b.colors, main))))
    if (!b.always.some(n => extra.includes(n))) extra.push(b.always[0]);
  return { ...cut, blocks, problems: blocks.filter(b => b.red || b.yellow), main, known, extra };
}

// What to say about it: always the same number of lines, so the window can be refilled
function report(result, which, count) {
  const { cols, rows, tiles, problems, main, known, extra } = result;
  const red = problems.filter(b => b.red).length, yellow = problems.length - red;
  const names = [...(main ? [known ? ":" + known : ":new-palette"] : []), ...extra.map(n => ":" + n)];
  return [
    problems.length ? plural(problems.length, "block") + " to fix (" + red + " red, " + yellow + " yellow)"
                    : "All the colors work!",
    cols + " by " + rows + " blocks. " + tiles + " different tiles" +
      (tiles > TILES ? ": TOO MANY, there's room for about " + TILES : ", of about " + TILES),
    "In tiles.edn:  :palettes [" + names.join(" ") + "]",
    main && !known ? "In palettes.edn:  :new-palette [" + main.map(nameOf).join(" ") + "]" + (main.length < 3 ? "  (room for " + (3 - main.length) + " more)" : "")
                   : "No new palette needed.",
    count > 1 ? "Drawing " + (which + 1) + " of " + count + " on this canvas."
              : state.small ? "(This is small for a house: is it what you meant to check?)" : ""
  ];
}

const describe = b => ["Column " + b.c + ", row " + b.r + " " + (b.red || b.yellow), "   " + list(b.colors)];

// The blocks with boxes round the problems, as bytes for the window
function preview({ grid, cols, rows, W, H, problems }, current) {
  const scale = W <= 200 && H <= 130 ? 2 : 1;
  const w = W * scale + 1, h = H * scale + 1, out = new Uint8Array(w * h * 4);
  const put = (x, y, rgb) => {
    if (x < 0 || y < 0 || x >= w || y >= h) return;
    const i = (y * w + x) * 4;
    out[i] = rgb >> 16; out[i + 1] = (rgb >> 8) & 255; out[i + 2] = rgb & 255; out[i + 3] = 255;
  };
  const ground = parseInt(GAME.backdrop, 16), size = BLOCK * scale;
  for (let y = 0; y < h; y++) for (let x = 0; x < w; x++) {
    const p = x < W * scale && y < H * scale ? grid[((y / scale) | 0) * W + ((x / scale) | 0)] : 0;
    put(x, y, x % size === 0 || y % size === 0 ? 0x4141ff : p ? parseInt(hex(p), 16) : ground);
  }
  for (const b of problems)
    for (let t = 0; t < (b === current ? 4 : 2); t++) for (let k = t; k <= size - t; k++) {
      const x = b.c * size, y = b.r * size, rgb = b.red ? 0xff0000 : 0xffe000;
      put(x + k, y + t, rgb); put(x + k, y + size - t, rgb);
      put(x + t, y + k, rgb); put(x + size - t, y + k, rgb);
    }
  return { out, w, h };
}

const state = { which: 0, problem: -1 };
const LINES = 5;

function look() {
  const canvas = flatten();
  // specks and the player aren't houses: a thing counts if it's as big as three blocks
  const all = things(canvas), big = all.filter(t => t.length >= 3 * BLOCK * BLOCK);
  state.things = big.length ? big : all.slice(0, 1);
  state.small = !big.length;
  state.which = state.things.length ? state.which % state.things.length : 0;
  state.problem = -1;
  state.result = state.things.length ? check(canvas, state.things[state.which]) : null;
  return state.result;
}

function select(c, r) {
  const { x, y } = state.result;
  sprite.selection.select(x + c * BLOCK, y + r * BLOCK, BLOCK, BLOCK);
}

function alignGrid() {
  const { x, y } = state.result, on = n => ((n % BLOCK) + BLOCK) % BLOCK;
  sprite.selection.select(on(x), on(y), BLOCK, BLOCK);
  command.SelectionAsGrid();
  sprite.selection.deselect();
}

function show(dialog) {
  const current = state.result.problems[state.problem];
  report(state.result, state.which, state.things.length)
    .forEach((line, i) => { dialog.get("line" + i).text = line; });
  const [what, colors] = current ? describe(current) : [state.result.problems.length ? "\"Next problem\" goes to each one." : "", ""];
  dialog.get("problem").text = what;
  dialog.get("colors").text = colors;
  const { out, w, h } = preview(state.result, current);
  dialog.get("picture").putImageData(out, w, h);
}

function start() {
  if (!app.activeSprite) { console.log("NES check: open a drawing first."); return; }
  if (!look()) { console.log("NES check: there's nothing drawn on this canvas yet."); return; }
  const dialog = app.createDialog();
  if (!dialog) {                                  // no windows (libresprite --batch): just say it
    report(state.result, state.which, state.things.length).filter(l => l).forEach(l => console.log(l));
    state.result.problems.forEach(b => console.log(describe(b).join(":")));
    return;
  }
  if (globalThis.nesCheck) globalThis.nesCheck.close();
  globalThis.nesCheck = dialog;
  dialog.title = "NES check";
  dialog.addImageView("picture");
  dialog.addBreak();
  for (let i = 0; i < LINES; i++) { dialog.addLabel("", "line" + i); dialog.addBreak(); }
  // (this one never changes, and is the longest: the window's as wide as what's in it when it opens)
  dialog.addLabel("Red: can't work. Yellow: needs a second palette of the house's own.", "legend");
  dialog.addBreak();
  dialog.addLabel("", "problem");
  dialog.addBreak();
  dialog.addLabel("", "colors");
  dialog.addBreak();
  dialog.addButton("Next problem", "next");
  dialog.addButton("Check again", "again");
  dialog.addButton("Other drawing", "other");
  alignGrid();
  show(dialog);
}

function onEvent(event) {
  const dialog = globalThis.nesCheck;
  if (event === "init") { start(); return; }
  if (!dialog || !app.activeSprite || !state.result) return;
  if (event === "next_click") {
    const { problems } = state.result;
    if (!problems.length) return;
    state.problem = (state.problem + 1) % problems.length;
    select(problems[state.problem].c, problems[state.problem].r);
  } else if (event === "again_click" || event === "other_click") {
    if (event === "other_click") state.which++;
    if (!look()) return;
    alignGrid();
  } else return;
  show(dialog);
  app.redraw();
}
