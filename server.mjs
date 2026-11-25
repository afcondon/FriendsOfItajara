// The Friend's server: the static page, and the two things a browser cannot
// do for itself — write a take's notes to disk, and run `msm harvest`.
//
// Zero dependencies and one file on purpose. The daemon must not spawn a
// process (audio thread, and shaping is msm's job); the page cannot; so this
// is the seam, and it is deliberately as small as a seam can be. Node 18+.
//
//   node server.mjs            serves ./static on :3029
//   PORT=3030 MSM=/path/msm    override the port and the msm binary
//
//   GET  /api/takes                the takes under ~/.itajara/takes, newest first
//   GET  /api/sources              what the owner calls each of the daemon's inputs
//   PUT  /api/sources              { labels: { wireName: label } }, merged
//   GET  /api/takes/:name/notes    the take's notes.json, or {}
//   PUT  /api/takes/:name/notes    write it
//   GET  /api/sticks               mounted volumes that look like an Arbhar stick
//   GET  /api/library              every library's shelves and scenes, names only
//   GET  /api/scene?lib=&path=     one scene: its audio with headers, its texts
//   GET  /api/audio?lib=&path=     one file, with byte ranges, for auditioning
//   POST /api/harvest              { take, module, stick, bank, scene, card, slot,
//                                    as, overwrite, allLayers, dryRun }
//   GET  /api/card/preview?dest=   what a write to that mounted card would do:
//                                  every slot created, replaced or left alone
//                                  → runs msm harvest,
//                                    answers { ok, output }
//   POST /api/arbhar/set           { set, stick?, dryRun } → a set onto the stick,
//                                  at the first free bank and scene
//   GET  /api/qd                   the staged QuadDrum card: folders, files, limits
//   POST /api/qd/add               { set, fold, random } → one folder on it
//   POST /api/qd/drop              { folder }
//   POST /api/qd/write             { dest, replace } → copy it onto a mounted card
//   POST /api/card/place           { set, bank, letter, kit, voice, append,
//                                    layerMode, layers } — `layers` is the
//                                    arrangement: how many alternatives the
//                                    module picks between. Absent means the
//                                    sweep's own extent decides.
//                                  → put a set ALREADY ON DISK onto a voice
//   POST /api/set/save             { take, set, kind, regions, spec, … } → cut
//                                  the kept regions into a set and describe it;
//                                  never places it (Quadrat's one write)
//   GET  /api/sets                 every stored sample set, newest first
//   GET  /api/sets/:name           one set whole: spec, schedule, measurements,
//                                  and what each sample meant
//   POST /api/cv                   { set: [{bus, level}], esx: [{slot, level}] }
//                                  | { pulse: {bus, level, ms} }
//                                  | { pulseAt: {bus, level, ms, delayMs} }
//                                  | { es5pulse: {bit, ms} }
//                                  → OSC to es9-daemon. See the note above it:
//                                    this reports what was SENT, never what
//                                    arrived.

import http from "node:http";
import fs from "node:fs";
import path from "node:path";
import os from "node:os";
import dgram from "node:dgram";
import net from "node:net";
import { spawn, spawnSync } from "node:child_process";

const PORT = Number(process.env.PORT || 3029);
const MSM = process.env.MSM || "msm";
// The looper binary, for the pre-flight only — never to start anything.
// Beside us by the same sibling-repo convention the client packages use.
const ITAJARA = process.env.ITAJARA
  || path.resolve(process.cwd(), "../itajara/daemon/target/release/itajara");
const STATIC = path.join(path.dirname(new URL(import.meta.url).pathname), "static");
const TAKES = path.join(os.homedir(), ".itajara", "takes");

const TYPES = { ".html": "text/html; charset=utf-8", ".js": "text/javascript", ".css": "text/css", ".json": "application/json", ".svg": "image/svg+xml" };

// A take name that cannot leave the takes directory: the same rule the daemon
// applies, so the name the page sends is the folder the daemon made.
const safe = (s) => String(s).replace(/[^A-Za-z0-9_-]/g, "_") || "take";

function json(res, status, body) {
  res.writeHead(status, { "content-type": "application/json" });
  res.end(JSON.stringify(body));
}

function readBody(req) {
  return new Promise((resolve, reject) => {
    let data = "";
    req.on("data", (c) => (data += c));
    req.on("end", () => {
      try { resolve(data ? JSON.parse(data) : {}); } catch (e) { reject(e); }
    });
    req.on("error", reject);
  });
}

function takes() {
  if (!fs.existsSync(TAKES)) return [];
  return fs.readdirSync(TAKES)
    .filter((n) => fs.existsSync(path.join(TAKES, n, "export.json")))
    .map((n) => {
      const st = fs.statSync(path.join(TAKES, n, "export.json"));
      let loops = 0, kind = "";
      try {
        const m = JSON.parse(fs.readFileSync(path.join(TAKES, n, "export.json"), "utf8"));
        loops = m.loops.length;
        kind = m.kind;
      } catch {}
      return { name: n, kind, savedAt: st.mtimeMs, loops, harvested: fs.existsSync(path.join(TAKES, n, "datasheet.json")) };
    })
    // Only what a harvest can read: a flat `ex` set has no layers.
    .filter((t) => t.kind === "layers")
    .sort((a, b) => b.savedAt - a.savedAt);
}

function sticks() {
  const vols = "/Volumes";
  if (!fs.existsSync(vols)) return [];
  return fs.readdirSync(vols)
    .map((n) => path.join(vols, n))
    .filter((p) => { try { return fs.statSync(path.join(p, "_arbhar_library")).isDirectory(); } catch { return false; } });
}

// ===========================================================================
// The virtual card.
//
// **A card is compiled, never edited in place.** What Quadrat holds is a
// description — which sample sets are on which voices of which kits — and
// `msm kit build` turns that into a card. So nothing reaches the SD card that
// you could not have read first, and the three rules the module fails silently
// on (twelve layers, byte-sort order, a kit with no voice 1) stay enforced in
// exactly one place.
//
// The description is JSON here because this is Node, and the manifest TOML
// that `kit build` reads is GENERATED from it at write time. The TOML is still
// the thing the compiler consumes and the thing you can keep; it is simply not
// the thing a web form edits.
// **Quadrat's own corner of the daemon's directory.** Named `workshop` until
// 2026-09-10, when the page it serves got a name of its own — a quadrat is the
// square frame a field survey lays down and records everything inside, which
// is what a sweep does to a module, and the two destinations it targets have
// four voices each.
const SHOP = path.join(os.homedir(), ".itajara", "quadrat");
const CARD_JSON = path.join(SHOP, "card.json");
const CARD_TOML = path.join(SHOP, "card.toml");
const SAMPLES = path.join(SHOP, "samples");

const emptyCard = () => ({ name: "Quadrat", banks: [] });

function readCard() {
  try {
    return JSON.parse(fs.readFileSync(CARD_JSON, "utf8"));
  } catch {
    return emptyCard();
  }
}

function writeCard(card) {
  fs.mkdirSync(SHOP, { recursive: true });
  fs.writeFileSync(CARD_JSON, JSON.stringify(card, null, 2) + "\n");
  fs.writeFileSync(CARD_TOML, cardToml(card));
  return card;
}

// TOML by hand, and quoted rather than escaped: these are names, and a name
// with a quote in it is a name to fix.
const q = (v) => `"${String(v).replace(/["\\\n]/g, " ").trim()}"`;

// **A voice is a stack of layers, and each layer may itself be sliced.**
//
// The module has two axes and they are not interchangeable. The layer selector
// picks between alternatives and can be driven by the module itself — by
// velocity, at random, cyclically — while the start point indexes positions
// and only ever does what it is told. A sampled instrument is both at once:
// four velocity layers, each a file of twelve notes.
//
// The first version of this card could hold one set per voice and so could
// reach one axis at a time. `layers` is the second.
function asStack(v) {
  if (!v) return null;
  if (Array.isArray(v.layers)) return v;
  // The one-set shape this replaced, read forward so an existing card still
  // opens. Written back in the new shape the next time it is touched.
  return {
    layers: [{ set: v.set }],
    kind: v.kind || "",
    stereo: !!v.stereo,
    sliced: !!v.joined,
    slots: v.slicer || 0,
    slotSecs: 0,
  };
}

// What a layer's files are, as the manifest wants them.
//
// **A layer is usually a whole set, and on a grid it is a slice of one.** Four
// velocity layers of twelve notes each are ONE recording: the outer axis picks
// the layer, the inner becomes the slices inside it, and both live in the same
// directory because that is what a transect is. So a layer may name its own
// files rather than globbing the set — and carry its own slot length, because
// the four decays of a 4 x 12 are four different lengths and SLICER divides
// each file by proportion. What has to agree across a voice is the slot COUNT,
// which is the global setting, and that is checked where banks are.
function layerSource(st, l) {
  const glob = `samples/${l.set}/*.wav`;
  const srcs = (l.files && l.files.length)
    ? l.files.map((f) => q(`samples/${l.set}/${f}`))
    : [q(glob)];
  if (!st.sliced) {
    // **An unsliced layer used to be a bare path, and a path says nothing.**
    //
    // The meaning fields below were only ever reachable through the `concat`
    // form, so a stack of twelve WHOLE chord samples — the shape a chord set
    // takes, and the one that was written to Q0 — recorded which file sat on
    // which layer and never which chord it was. The index could then say how
    // to SELECT layer 7 and not what layer 7 sounds, which is half an
    // instrument: enough to play the card, not enough to play FROM it.
    //
    // `msm`'s `file` form is the same single file with room to say so. Still a
    // bare path when there is nothing to say, because a manifest is read by
    // people too and `{ file = "x.wav" }` is worse than `"x.wav"`.
    if (srcs.length !== 1 || (!l.notes && l.velocity == null)) {
      return srcs.length === 1 ? srcs[0] : `[${srcs.join(", ")}]`;
    }
    const bits = [`file = ${srcs[0]}`];
    if (l.notes && l.notes.length) bits.push(`notes = [${l.notes.join(", ")}]`);
    if (l.velocity != null) bits.push(`velocity = ${l.velocity}`);
    if (l.name) bits.push(`name = ${q(l.name)}`);
    return `{ ${bits.join(", ")} }`;
  }
  const slot = l.slotSecs != null ? l.slotSecs : st.slotSecs;
  const bits = [`concat = [${srcs.join(", ")}]`, `slot = ${Number(slot).toFixed(4)}`];
  if (st.slots) bits.push(`slots = ${st.slots}`);
  bits.push(`name = ${q(l.name || l.set)}`);
  // What the slots and the layer MEAN. The card records where a sample sits
  // and never what it is, so without these a file of twelve slices is
  // indistinguishable from a field recording by any amount of analysis.
  if (l.velocity != null) bits.push(`velocity = ${l.velocity}`);
  if (l.pitch != null) bits.push(`pitch = ${l.pitch}`);
  // A join whose slots are chords: one array per slot, in slot order. The
  // other way a chord set lands, and not expressible as `pitches`, which is
  // one name per slot and so cannot hold four notes.
  if (l.slotNotes && l.slotNotes.length) {
    bits.push(`slot_notes = [${l.slotNotes.map((ns) => `[${ns.join(", ")}]`).join(", ")}]`);
  }
  return `{ ${bits.join(", ")} }`;
}

function cardToml(card) {
  let t = "# Generated by Quadrat. `msm kit build` reads this.\n";
  t += "# Editing it by hand is fine; the page will overwrite it next time.\n\n";
  t += `name = ${q(card.name || "Quadrat")}\n\n`;
  for (const b of card.banks || []) {
    t += "[[bank]]\n";
    if (b.letter) t += `letter = ${q(b.letter)}\n`;
    t += `name = ${q(b.name)}\n`;
    if (b.kind) t += `kind = ${q(b.kind)}\n`;
    if (b.slicer) t += `slicer = ${b.slicer}\n`;
    t += "\n";
    for (const k of b.kits || []) {
      t += "[[bank.kit]]\n";
      t += `name = ${q(k.name)}\n`;
      if (k.layers) t += `layers = ${q(k.layers)}\n`;
      for (const [v, val] of Object.entries(k.voices || {})) {
        const st = asStack(val);
        const srcs = st.layers.map((l) => layerSource(st, l));
        // One layer is written bare; several become the array form, which is
        // what makes a two-axis instrument expressible at all.
        t += srcs.length === 1
          ? `voice${v} = ${srcs[0]}\n`
          : `voice${v} = [\n${srcs.map((x) => "  " + x).join(",\n")}\n]\n`;
      }
      t += "\n";
    }
  }
  return t;
}

// Mounted Rample cards: the firmware, or at least one kit folder. Same rule
// `msm` uses, so the page and the compiler agree about what a card is.
// **A take's envelope, drawn from the file rather than from the daemon.**
//
// The Bench draws bands over the capture the daemon is holding, which means a
// set can be recorded, measured, saved — and then never looked at again, and
// any stray capture leaves the bands describing one recording and the picture
// another. Reading the envelope off disk makes a stored set re-openable, which
// is the whole of what `set.json` was for.
//
// Min and max per bucket, not rms: a waveform is an outline and the thing you
// are looking for in it is the attack, which an rms would smooth away. The
// shape matches `Socket.Peaks` so the page draws it with the same code.
function takePeaks(name, buckets) {
  const dir = path.join(TAKES, safe(name));
  if (!name || !fs.existsSync(dir)) return { ok: false, output: `no take called ${name || "(none)"}` };
  const wav = firstWav(dir);
  if (!wav) return { ok: false, output: `${name} holds no audio` };

  const buf = fs.readFileSync(wav);
  let off = 12, rate = 0, ch = 0, bits = 0, tag = 0, dOff = 0, dLen = 0;
  while (off + 8 <= buf.length) {
    const id = buf.slice(off, off + 4).toString();
    const size = buf.readUInt32LE(off + 4);
    if (id === "fmt ") {
      tag = buf.readUInt16LE(off + 8); ch = buf.readUInt16LE(off + 10);
      rate = buf.readUInt32LE(off + 12); bits = buf.readUInt16LE(off + 22);
    } else if (id === "data") { dOff = off + 8; dLen = size; break; }
    off += 8 + size + (size & 1);
  }
  if (!rate || !ch || !dLen) return { ok: false, output: `${name}: unreadable header` };
  const wide = bits / 8;
  const frames = Math.floor(dLen / (ch * wide));
  const n = Math.max(1, Math.min(8000, buckets | 0 || 2000));
  const per = Math.max(1, Math.floor(frames / n));
  // The daemon's own peaks are 16-bit ints and the page scales by 32768, so
  // match that rather than teaching the drawing code a second unit.
  const read = (i) => {
    const at = dOff + i * ch * wide;
    if (tag === 3 && bits === 32) return buf.readFloatLE(at);
    if (tag === 1 && bits === 16) return buf.readInt16LE(at) / 32768;
    if (tag === 1 && bits === 24) return ((buf[at] | (buf[at+1] << 8) | (buf[at+2] << 16) << 8 >> 8)) / 8388608;
    if (tag === 1 && bits === 32) return buf.readInt32LE(at) / 2147483648;
    return 0;
  };
  const lo = [], hi = [];
  for (let b = 0; b < n; b++) {
    let mn = 0, mx = 0;
    const from = b * per, to = Math.min(frames, from + per);
    for (let i = from; i < to; i++) {
      const v = read(i);
      if (v < mn) mn = v;
      if (v > mx) mx = v;
    }
    lo.push(Math.round(mn * 32768));
    hi.push(Math.round(mx * 32768));
  }
  return { ok: true, secs: frames / rate, frames, buckets: n, lo, hi };
}


// ---------------------------------------------------------------------------
// The audio pre-flight
// ---------------------------------------------------------------------------

// **What the daemon was actually started with.**
//
// Read off the running process rather than configured here, because the whole
// fault this diagnoses is a map that was right when the daemon started and is
// not right now. A second copy of the arguments could only ever agree with
// what we WISH was running.
function daemonArgs() {
  return new Promise((resolve) => {
    let out = "";
    let child;
    try { child = spawn("ps", ["-ax", "-o", "pid=,command="]); }
    catch { return resolve(null); }
    child.stdout.on("data", (c) => (out += c));
    child.on("error", () => resolve(null));
    child.on("close", () => {
      const line = out.split("\n").find((l) => /itajara\s+loop\b/.test(l));
      if (!line) return resolve(null);
      const pid = Number(line.trim().split(/\s+/)[0]);
      // `--device` takes a name with spaces in it ("ES9 then A4C"), so the
      // arguments cannot be split on whitespace. Walk them instead: a value
      // runs until the next token that begins `--`.
      const toks = line.slice(line.indexOf("itajara")).trim().split(/\s+/).slice(1);
      let device = "", sources = [], i = 0;
      while (i < toks.length) {
        const t = toks[i];
        if (t === "--device" || t === "--source") {
          const val = [];
          i += 1;
          while (i < toks.length && !toks[i].startsWith("--")) val.push(toks[i++]);
          if (t === "--device") device = val.join(" ");
          else if (val.length) sources.push(val.join(" "));
        } else i += 1;
      }
      resolve(device ? { pid, device, sources } : null);
    });
  });
}

// **Where every source lands, right now**, against the device as it currently
// stands — `itajara sources` opens nothing, starts no stream and changes no
// sample rate, which is what makes it safe to run from a web request beside a
// session in progress.
//
// The text is returned as the tool prints it rather than parsed into fields.
// It already reads as English — "ES-9 is not switched on", "NOT THERE" — and a
// parser over somebody else's layout is a second thing to keep in step for no
// gain. The one machine-readable judgement below is a substring test, which is
// honest about being one.
function audioCheck() {
  return new Promise(async (resolve) => {
    const d = await daemonArgs();
    if (!d) {
      return resolve({ ok: false, running: false, output:
        "the looper daemon is not running, so there is nothing to check its "
        + "inputs against — start a session and try again" });
    }
    const args = ["sources", "--device", d.device];
    for (const s of d.sources) args.push("--source", s);
    let out = "", err = "", child;
    try { child = spawn(ITAJARA, args); }
    catch (e) {
      return resolve({ ok: false, running: true, device: d.device,
        output: `could not run the pre-flight (${ITAJARA}): ${e.message}` });
    }
    child.stdout.on("data", (c) => (out += c));
    child.stderr.on("data", (c) => (err += c));
    child.on("error", (e) => resolve({ ok: false, running: true, device: d.device,
      output: `could not run the pre-flight: ${e.message}` }));
    child.on("close", () => {
      const text = (out + err).trim();
      // A member of the aggregate that CoreAudio cannot see today. This is the
      // whole of the automatic judgement — the rest is for a person to read.
      // Kept WHOLE. A member reads as a CoreAudio UID
      // ("AppleUSBAudioEngine:Expert Sleepers Ltd:ES-9:1100000:2,3") and every
      // rule for trimming one to a friendly name is wrong for some device —
      // splitting on the last colon yields "3". The page leads with the
      // per-source sentences below, which are already English; this list only
      // has to answer "is something missing", and it does.
      const gone = text.split("\n")
        .filter((l) => l.includes("NOT THERE"))
        .map((l) => l.replace("NOT THERE", "").trim().replace(/^[—\-\s]+/, "").trim())
        .filter(Boolean);
      // A source the tool says is unreachable. Named so the page can hold them
      // against what the DAEMON believes it is holding: a source the daemon
      // still calls available while this says it is gone is a stale map, and
      // that is a restart rather than a patching problem.
      const unreachable = [];
      for (const line of text.split("\n")) {
        const m = line.trim().match(/^(\w[\w-]*)\s+\((.+)\)$/);
        if (m && !/^in\s/.test(m[2])) unreachable.push({ source: m[1], says: m[2] });
      }
      resolve({ ok: true, running: true, pid: d.pid, device: d.device,
                gone, unreachable, text });
    });
  });
}

// **Throw sets away.** The one destructive thing this server does to work you
// made, so it says exactly what it removed and refuses anything that is not a
// set directory under `samples/`.
//
// The take is left alone. A set is a cut of a take and the take may have others
// cut from it, or be worth cutting again — deleting the derived thing should
// not reach back to the thing it was derived from.
function dropSets(names) {
  const gone = [], kept = [];
  for (const raw of names ?? []) {
    const name = safe(String(raw || ""));
    const dir = path.join(SAMPLES, name);
    if (!name || !fs.existsSync(dir) || !fs.statSync(dir).isDirectory()) {
      kept.push(`${raw}: no such set`);
      continue;
    }
    try {
      fs.rmSync(dir, { recursive: true, force: true });
      gone.push(name);
    } catch (e) {
      kept.push(`${name}: ${e.message}`);
    }
  }
  return {
    ok: kept.length === 0,
    output: (gone.length ? `deleted ${gone.length}: ${gone.join(", ")}` : "nothing deleted")
      + (kept.length ? ` — ${kept.join("; ")}` : ""),
    sets: sets(),
  };
}

// ===========================================================================
// The Morphagene reel.
//
// **A reel is the TAKE, marked — not the samples, glued.**
//
// A Rample kit is made of the cut files, because a Rample plays files. A
// Morphagene plays one continuous recording and divides it by cue points
// inside the audio, so the right source is the capture Quadrat already has
// and the right operation is to annotate it. Re-concatenating the cut samples
// would work and would be wrong twice: it would butt-join at every boundary
// (the gaps between progressions ARE the material on a reel) and it would
// re-encode audio that is already exactly what the module wants.
//
// Which it is, measured: `capture-00.wav` is 48 kHz, 32-bit float, stereo,
// format tag 3 — the Morphagene reel format, with nothing to convert. The
// whole placement is therefore a copy plus a `cue ` chunk, and `msm splice`
// is already that command.
//
// **Where the markers go.** One at each region's start, the first included.
// N markers make N+1 splices, so splice 1 is the lead-in before the first
// progression and splice k+1 is progression k. Said plainly on the page
// rather than tidied away, because trimming the head would mean re-encoding
// the audio to save one splice out of ninety-nine.
// **The ceiling is a buffer, not a duration** — measured 2026-09-19.
//
// A reel's `data` chunk may be at most 2^26 bytes, and the bound is INCLUSIVE:
// tested on hardware with a reel of exactly 67108864 bytes beside a control
// 292864 bytes under it, and the module read both. The manual's "2.9 minutes"
// is that number divided by 48000 * 2 * 4 and nothing more.
//
// Every reel here is already 48 kHz stereo float32 (`reelFits` refuses
// anything else), so seconds are a faithful restatement — but they must be
// the *derived* seconds, not a rounded 174. Rounding the limit down while
// rounding a file's duration up is exactly how a perfectly good reel got
// recorded as dead: 174.763 s read as "175 s over a 174 s ceiling".
const REEL_MAX_BYTES = 64 * 1024 * 1024;
const REEL_FRAME_BYTES = 2 * 4;            // stereo, 32-bit float
const REEL_MAX_SECS = REEL_MAX_BYTES / (REEL_FRAME_BYTES * 48000);   // 174.7626…

// **A reel's name is its slot.** `mg1.wav`..`mg9.wav`, then `mga.wav`..
// `mgw.wav` — 32 of them, in the root, and the module reads NOTHING else.
// Straight from the manual's File Naming Convention, and the reason the first
// build of this was wrong: it wrote `<set>.wav`, which is a perfectly good
// WAV that the Morphagene would never have shown.
//
// So a reel is placed at a POSITION, the way an Arbhar stick is, and the set
// name cannot travel with it. That is a fact about the module, not a gap here:
// see `a-reel-is-the-take-marked`.
const REEL_SLOTS = 32;

function reelName(slot) {
  const n = Math.max(1, Math.min(REEL_SLOTS, Number(slot) || 1));
  return "mg" + (n <= 9 ? String(n) : String.fromCharCode(97 + n - 10)) + ".wav";
}

// **What the module will and will not load**, checked against the file rather
// than assumed from the profile.
//
// The manual is explicit and it is not a soft limit: *"each file must be 2.9
// minutes or less and stereo in order for the Morphagene to recognize and
// load the files"*. An over-long reel is not truncated, it is INVISIBLE —
// which is the worst failure available, because the card write succeeds, the
// module boots, and the reel simply is not there.
function reelFits(f, secs) {
  const why = [];
  // Compared at full precision and reported at it: a reel 0.2 s over is over,
  // and saying so as "175s is over the 174s ceiling" reads as a rounding
  // argument rather than a refusal.
  if (secs > REEL_MAX_SECS)
    why.push(`${secs.toFixed(3)}s is over the ${REEL_MAX_SECS.toFixed(3)}s ceiling `
      + `(2^26 bytes of audio); a reel exactly on the line is fine, this one is not`);
  if (f) {
    if (f.ch !== 2) why.push(`${f.ch === 1 ? "mono" : f.ch + " channels"}, and a reel must be stereo`);
    if (f.rate !== 48000) why.push(`${f.rate} Hz, and a reel must be 48000`);
    if (f.bits !== 32 || f.tag !== 3) why.push(`${f.bits}-bit tag ${f.tag}, and a reel must be 32-bit float`);
  }
  return why;
}

// **Where the reel ends**, which is not where the take ends.
//
// Two reasons to trim, and they are different. The take runs on past the last
// region — a hand-stopped one always does, and the region the divider gave the
// rest of the file to carries that dead air inside it. And the ceiling is
// hard: a reel over 2.9 minutes is not shortened by the module, it is not
// RECOGNISED, so a take 1.3 s over would land on the card and never appear.
//
// So the reel ends at the last region's end, capped at the ceiling. The trim
// is lossless (samples are dropped, nothing is re-encoded) and the page says
// how much went, because a trim nobody was told about is the same fault as a
// write nobody was told about.
//
// **And the head is trimmed too, which used not to be true.** The take opens
// with silence before the first region, and leaving it on cost a splice AND an
// explanation: N markers made N+1 splices, so region k was splice k+1 and the
// page had to say so. The reason given for leaving it was that trimming the
// head "would mean re-encoding the audio" — which was simply wrong. Dropping
// leading frames is the same lossless slice as dropping trailing ones; the
// only extra work is subtracting the same number from every marker, which
// `msm splice --start` now does.
//
// It pays for itself twice over. A take 0.5 s past the ceiling was silently
// losing its tail; trimming a second of opening silence lets the whole thing
// fit, so the trim at the *end* disappears as well.
function reelHead(starts) {
  return starts.length ? Math.max(0, starts[0]) : 0;
}

function reelEnd(starts, ends, takeSecs, head) {
  const last = Math.max(0, ends.length ? ends[ends.length - 1] : 0,
                        starts.length ? starts[starts.length - 1] : 0);
  // The ceiling applies to what LANDS on the card, which now begins at `head`.
  return Math.min(takeSecs, last > 0 ? last : takeSecs, head + REEL_MAX_SECS);
}

function reelOf(name) {
  const got = storedSet(name);
  if (!got.ok) return { ok: false, output: got.output };
  const set = got.set;
  const takeDir = path.join(TAKES, safe(set.take || name));
  const wav = fs.existsSync(takeDir) ? firstWav(takeDir) : null;
  const starts = (set.samples ?? []).map((x) => Number(x.start) || 0);
  const ends = (set.samples ?? []).map((x) => Number(x.end) || 0);
  const f = wav ? wavFacts(wav) : null;
  const takeSecs = f ? f.secs : 0;
  // The reel's own length — what lands on the card, and so what every number
  // shown and every rule checked has to be about.
  const head = reelHead(starts);
  const endAt = wav ? reelEnd(starts, ends, takeSecs, head) : 0;
  // What lands on the card: the span between the trims, not a point in the take.
  const secs = Math.max(0, endAt - head);
  const why = wav ? reelFits(f, secs) : [];
  return {
    ok: !!wav && starts.length > 0,
    take: set.take || "",
    secs,
    takeSecs,
    // How much of the take does not reach the card, and why. Zero is the
    // ordinary case and says nothing.
    trimmed: Math.max(0, takeSecs - secs),
    trimWhy: takeSecs - secs <= 0.001 ? ""
      : [head > 0.001 ? `${head.toFixed(2)}s of silence before the first region` : "",
         takeSecs - endAt > 0.001
           ? (endAt >= head + REEL_MAX_SECS - 0.001
              ? `the ${REEL_MAX_SECS.toFixed(3)}s ceiling`
              : "everything after the last region, which no splice reaches")
           : ""].filter(Boolean).join(" and "),
    // Where the reel starts in the take, and so how far every marker moves.
    head,
    endAt,
    starts,
    // **One splice per region**, now that the head is gone. It used to be
    // starts.length + 1, the extra one being the silence at the front.
    splices: starts.length,
    // The format, as read off the file. Said even when it is right, because
    // "48 kHz · 32-bit float · stereo" is the whole reason no conversion step
    // exists here and a reader should be able to check that claim.
    format: f ? `${f.rate / 1000} kHz \u00b7 ${f.bits}-bit ${f.tag === 3 ? "float" : "int"} \u00b7 `
                + (f.ch === 2 ? "stereo" : f.ch === 1 ? "mono" : f.ch + " ch") : "",
    // Empty when the module will load it. Every reason it will not, otherwise.
    refuses: why,
    max: REEL_MAX_SECS,
    slots: REEL_SLOTS,
    output: !wav ? `no take audio for ${name} \u2014 the capture it was cut from is gone`
          : !starts.length ? `${name} has no regions to mark`
          : "",
  };
}

// **Every mounted volume, and no claim about which is a Morphagene card.**
//
// There is nothing to sniff for. A Rample card announces itself with
// `rample.bin` or a bank folder; a Morphagene card is a FAT32 volume with
// `mg*.wav` in its root — but so is a card that simply has not been written
// yet, and so is a stick of samples. So the page offers the volumes and the
// person says which.
//
// **The contents of a volume are never read IN THIS PROCESS.** See the note
// above `cards()`: a `readdirSync` of a removable volume blocks the event loop
// forever when Bosun spawns this server. Reading `/Volumes` itself is fine;
// reading inside one is not, so `reelsOn` shells out — which is the route that
// note said to establish rather than assume.
function volumes() {
  const vols = "/Volumes";
  if (!fs.existsSync(vols)) return [];
  return fs.readdirSync(vols)
    // Two names in `/Volumes` are never a card: `Data`, the firmlink to the
    // boot volume's writable half, and the bare UUID macOS mounts a recovery
    // or update snapshot under. Both are always present and neither can be
    // chosen for anything, so leaving them in would mean the list is mostly
    // wrong on a machine with no card in it — which is most of the time.
    .filter((n) => !n.startsWith(".") && n !== "Data"
                   && !/^[0-9A-F]{8}(-[0-9A-F]{4}){3}-[0-9A-F]{12}$/i.test(n))
    .map((n) => path.join(vols, n))
    .filter((p) => { try { return fs.lstatSync(p).isDirectory() && !fs.lstatSync(p).isSymbolicLink(); } catch { return false; } });
}

// **Which reel slots a card already holds** — the blast radius, which is the
// question a write has to answer before it is pressed. `a-card-write-deletes-
// by-slot` is the same lesson from the Rample: a position decides what is
// destroyed, so the positions have to be visible.
//
// A subprocess, not `fs.readdirSync`, for the reason above. Timed out, because
// an unresponsive card must not take the page with it.
function reelsOn(dest) {
  return new Promise((resolve) => {
    if (!volumes().includes(dest)) return resolve({ ok: false, reels: [], output: `${dest} is not a mounted volume` });
    let out = "";
    const child = spawn("/bin/ls", ["-1", dest]);
    const done = setTimeout(() => { try { child.kill(); } catch {} resolve({ ok: false, reels: [], output: `${dest} did not answer` }); }, 5000);
    child.stdout.on("data", (c) => (out += c));
    child.on("error", (e) => { clearTimeout(done); resolve({ ok: false, reels: [], output: e.message }); });
    child.on("close", () => {
      clearTimeout(done);
      const here = new Set(out.split("\n").map((x) => x.trim().toLowerCase()));
      const reels = [];
      for (let i = 1; i <= REEL_SLOTS; i++) if (here.has(reelName(i))) reels.push(i);
      resolve({ ok: true, reels, output: "" });
    });
  });
}

// **The card, written whole and in order.**
//
// One reel at a time is what the module undoes: it compacts on load, keeping
// one contiguous run `mg1..mgN` and closing any gap, so a slot chosen in
// advance is renumbered underneath you (measured 2026-09-19: slot 9 onto a
// card holding 1-5 came back as mg6, rewritten and byte-identical). A card
// written in one pass is the only arrangement it leaves alone — and the only
// one whose names can be promised, because they are derived from position at
// the moment of writing rather than chosen before it.
//
// What this deliberately does NOT do yet is tell strangers apart. Two kinds of
// reel can be on a card that this library knows nothing about: recordings made
// on the module itself, and reels from somewhere else. Both are simply
// replaced. Rather than pretend otherwise, the reply says how many were there
// and how many are there now, so the loss is reported even though it is not
// yet prevented.
async function writeReelCard(body) {
  const dest = String(body.dest || "");
  const names = Array.isArray(body.sets) ? body.sets.map((x) => safe(String(x))) : [];
  if (!volumes().includes(dest)) return { ok: false, output: `${dest} is not a mounted volume` };
  if (!names.length) return { ok: false, output: "nothing to write \u2014 the card plan is empty" };
  if (names.length > REEL_SLOTS)
    return { ok: false, output: `${names.length} reels, and a card holds ${REEL_SLOTS}` };

  // Refuse the whole card if any one reel will not load. A card written with a
  // hole in it is worse than one not written: the module would compact around
  // the missing reel and every position after it would shift.
  const plan = [];
  for (const name of names) {
    const r = reelOf(name);
    if (!r.ok) return { ok: false, output: `${name}: ${r.output || "nothing to write"}` };
    if (r.refuses.length) return { ok: false, output: `${name}: ${r.refuses.join("; ")}` };
    plan.push({ name, r });
  }

  const before = existingReels(dest);
  const written = [];
  for (let i = 0; i < plan.length; i++) {
    const { name, r } = plan[i];
    const file = reelName(i + 1);
    const takeDir = path.join(TAKES, safe(r.take || name));
    const src = firstWav(takeDir);
    const done = await run(["splice", src, "--times", r.starts.map((t) => t.toFixed(3)).join(","),
                            "--end", r.endAt.toFixed(3),
                            "--start", r.head.toFixed(3),
                            "--output", path.join(dest, file)]);
    // Stop at the first failure rather than carrying on: the reels after this
    // one would land at the wrong positions, and a card that is half right is
    // the hardest kind to notice.
    if (!done.ok)
      return { ok: false,
               output: `wrote ${written.length} of ${plan.length}, then ${file} failed: `
                       + (done.output || "").trim().split("\n").pop() };
    written.push({ file, name, splices: r.splices });
  }

  // Anything past the end of the plan is left behind by the write and would be
  // compacted up into the run, so it is removed deliberately and counted.
  let removed = 0;
  for (let i = plan.length; i < REEL_SLOTS; i++) {
    const f = path.join(dest, reelName(i + 1));
    try { if (fs.existsSync(f)) { fs.unlinkSync(f); removed++; } } catch {}
  }

  return {
    ok: true,
    output: `wrote ${written.length} reels to ${dest} \u00b7 `
      + written.map((w) => `${w.file} ${w.name} (${w.splices})`).join(", ")
      + (removed ? ` \u00b7 removed ${removed} reel${removed === 1 ? "" : "s"} past the end`
                 : "")
      + (before > plan.length + removed
         ? ` \u2014 note ${before} reels were on this card before`
         : ""),
  };
}

// How many `mgN.wav` a card holds right now. Counted rather than listed
// because the only use is "how much was here before we replaced it".
function existingReels(dest) {
  let n = 0;
  for (let i = 1; i <= REEL_SLOTS; i++) {
    try { if (fs.existsSync(path.join(dest, reelName(i)))) n++; } catch {}
  }
  return n;
}

function cards() {
  const vols = "/Volumes";
  if (!fs.existsSync(vols)) return [];
  return fs.readdirSync(vols)
    .map((n) => path.join(vols, n))
    .filter((p) => {
      try {
        if (fs.existsSync(path.join(p, "rample.bin"))) return true;
        return fs.readdirSync(p).some((e) => /^[A-Z]([0-9]|[0-9][0-9])$/.test(e));
      } catch { return false; }
    });
}

// **Which letters a mounted card already holds is NOT read here.** Measured
// 2026-09-12, and it cost an hour: a `fs.readdirSync` of `/Volumes/FACTORY`
// **blocks forever** in this process when Bosun spawns it, while the identical
// code answers in 10 ms from a hand-started one — same Node, same PATH, same
// cwd, even with `env -i`. The whole event loop stops, so every later request
// on the socket gets no bytes at all and the page simply dies.
//
// `cards()` above never hit it because it short-circuits on `rample.bin` with
// `existsSync` and so never enumerates the card. Listing the free letters was
// the first thing here ever to read a removable volume's contents, and it
// wedged the server on the first call.
//
// The letters are still worth showing — the letter is the blast radius — but
// they have to come from somewhere that is allowed to look. `msm` reads the
// card happily from a terminal, so a subprocess is the likely route; that is a
// thing to establish before writing it again, not to assume twice.

// What each sample set holds, so the page can say "11 samples" without
// guessing from the name.
// **The key centre a set was played in** — DECLARED, never inferred.
//
// A chord set is a bag of absolute MIDI and knows nothing about what it is
// "in". Two things want that knowledge and neither can recover it:
//
//   * **Transposition.** A set only becomes a transposable bank — the
//     `Key -> chords` shape Vetula's palettes have — once there is a root to
//     measure its intervals from. That needs the ROOT ALONE; major or minor
//     does not enter into shifting a set of intervals.
//   * **Reading how far out a chord is.** That needs the intended tonality,
//     and only as context: against an intended MINOR, a major I is further
//     out than a minor chord of the same complexity. It is a fact about what
//     you meant, so it cannot be measured from what came back.
//
// Why declared. For a capture off a generator like Progressions the key and
// the major/minor switch are SETTINGS SOMEBODY CHOSE. Recovering "D minor"
// from the audio would be handing back an input, badly; being told it is
// exact. And an inferred centre that is wrong is worse than none, because
// everything downstream transposes from it silently.
//
// `root` is a pitch class 0..11 — register is not part of a key centre — and
// -1 means undeclared, which is the honest state for every set recorded
// before this existed. `tonality` is "", "major" or "minor"; "" is a set
// whose root is known and whose intent is not, which is a real position and
// not a half-filled form.
function readCentre(raw) {
  const r = Number(raw?.root);
  const root = Number.isInteger(r) && r >= 0 && r <= 11 ? r : -1;
  const t = String(raw?.tonality ?? "");
  return { root, tonality: t === "major" || t === "minor" ? t : "" };
}

// **Clearing and failing must not look alike.**
//
// `readCentre` is lenient because it also reads sets off disk, where an absent
// or ancient field has to degrade to "not said". A WRITE cannot be lenient in
// the same way: a caller sending root 99 has a bug, and quietly storing "not
// said" for it would erase a declaration that everything downstream transposes
// from — the exact silent failure this field exists to prevent.
//
// So: absent or -1 clears, on purpose. 0..11 sets. Anything else is refused
// with the value in the sentence, because the number that was wrong is the
// only thing worth telling the caller.
function checkCentre(raw) {
  const hasRoot = raw?.root !== undefined && raw?.root !== null;
  const r = Number(raw?.root);
  if (hasRoot && !(Number.isInteger(r) && r >= -1 && r <= 11)) {
    return { bad: `a key centre's root is a pitch class 0..11, or -1 for none — not ${JSON.stringify(raw.root)}` };
  }
  const t = raw?.tonality === undefined || raw?.tonality === null ? "" : String(raw.tonality);
  if (t !== "" && t !== "major" && t !== "minor") {
    return { bad: `a key centre's tonality is "major", "minor", or "" for not said — not ${JSON.stringify(raw.tonality)}` };
  }
  return { centre: { root: hasRoot ? r : -1, tonality: t } };
}

// Write the centre onto a stored set, in place. Only this field is touched:
// a declaration made months after the recording must not rewrite anything the
// recording measured.
// Open a stored set, let `amend` change the fields it owns, write it back.
// Only what `amend` touches is touched: a declaration made months after the
// recording must not rewrite anything the recording measured.
function amendSet(name, amend) {
  const nm = safe(String(name ?? ""));
  const f = path.join(SAMPLES, nm, SET_JSON);
  if (!nm || !fs.existsSync(f)) return { ok: false, output: `no set called ${nm}` };
  try {
    const set = JSON.parse(fs.readFileSync(f, "utf8"));
    const refused = amend(set);
    if (refused) return { ok: false, output: refused };
    fs.writeFileSync(f, JSON.stringify(set, null, 2) + "\n");
    return { ok: true, centre: readCentre(set.centre), arpeggiated: !!set.arpeggiated };
  } catch (e) {
    return { ok: false, output: `could not write to ${nm}: ${e.message}` };
  }
}

function setCentre(body) {
  return amendSet(body?.name, (set) => {
    const checked = checkCentre(body?.centre);
    if (checked.bad) return checked.bad;
    set.centre = checked.centre;
    return null;
  });
}

// **How the chords were played** — as blocks, or arpeggiated. See `voicingsOf`:
// it decides which of the two readings already on disk is the true one.
function setArpeggiated(body) {
  return amendSet(body?.name, (set) => {
    if (typeof body?.arpeggiated !== "boolean") {
      return `how a set was played is true or false, not ${JSON.stringify(body?.arpeggiated)}`;
    }
    set.arpeggiated = body.arpeggiated;
    return null;
  });
}

// **The chords a set was played as**, one entry per sample and in file order.
//
// `struck` keeps two chords played into one region as TWO, which is the whole
// reason it exists: flattened, that pair is an eleven-note voicing, a different
// musical object from the two that were played. A set stored before strikes
// were separated has the flat `notes` list only and is read as one chord.
//
// The rule lives here and only here. It used to live in the client as well,
// and two copies of a rule that decides an IDENTITY is two pictures for one
// chord as soon as they drift.
function voicingsOf(set) {
  // **An arpeggio is one chord, and only the player can say so.**
  //
  // `struck` groups notes that arrive within 50 ms — right for a block chord,
  // where a hand lands its notes 3 to 10 ms apart, and wrong for an arpeggio,
  // where every note is its own strike. Measured on a real take (0913-211849):
  // nine voicings of five and six notes came out as SIXTY-FOUR "chords" of one
  // and two.
  //
  // Both readings are already on disk and neither is lost: `notes` is the
  // region's union, which for an arpeggio IS the voicing. So this is only a
  // question of which to believe, and it stays answerable after the fact.
  //
  // Declared rather than inferred, and the take above is why. "Every strike is
  // a single note" looks like a reliable tell for an arpeggio and would have
  // fired on NONE of those nine samples, because Progressions strikes the bass
  // together with the first arpeggio note — so every region opens with a pair.
  // It would also merge a melodic line, and merge two arpeggiated chords that
  // landed in one region, which is the very case `struck` exists to keep apart.
  const arp = !!set?.arpeggiated;
  return (set?.samples ?? []).map((s) => {
    const flat = Array.isArray(s.notes) ? s.notes : [];
    if (arp) return flat.length ? [flat] : [];
    const struck = (Array.isArray(s.struck) ? s.struck : [])
      .filter((c) => Array.isArray(c) && c.length);
    if (struck.length) return struck;
    return flat.length ? [flat] : [];
  });
}

function sets() {
  if (!fs.existsSync(SAMPLES)) return {};
  const out = {};
  for (const d of fs.readdirSync(SAMPLES, { withFileTypes: true })) {
    if (!d.isDirectory()) continue;
    const files = fs.readdirSync(path.join(SAMPLES, d.name)).filter((f) => f.toLowerCase().endsWith(".wav"));
    out[d.name] = files.length;
  }
  return out;
}

// ── Send to · tape ───────────────────────────────────────────────────────────
//
// **A kept take played whole, not cut**: the Conspicillum tape projection.
// Keeping a set never decides where it goes; this is one more place it can go,
// beside the card and the reel, and like the reel it is made from the TAKE
// rather than the cuts. The projector is triggerfish's `project-tape.py`
// (measurements, hit scores, the tape's meaning — the tempo written beside a
// bars take when it was kept), found beside this repo or named by
// QUADRAT_TAPE_PROJECTOR. Missing is reported, not hidden: the Friends are an
// open-source app and a machine without the grain engine is a real machine.
//
// Then the corpora are rebuilt so Conspicillum lists it, and SuperDirt is told
// to load the one new bank (`/quadrat/load`, superdirt-daemon.scd) so it is
// playable now rather than after a restart.
const TAPE_PROJECTOR = process.env.QUADRAT_TAPE_PROJECTOR
  || path.join(path.dirname(new URL(import.meta.url).pathname), "..", "live-coding",
               "triggerfish", "audio", "project-tape.py");
const DIRT_HOST = "127.0.0.1";
const DIRT_PORT = Number(process.env.SUPERDIRT_PORT || 57120);

// The projector needs numpy, and "python3" is whichever PATH finds first —
// under Bosun that is Homebrew's, which has none (measured 2026-09-25). So the
// first interpreter that can actually import it, probed once: QUADRAT_PYTHON,
// then the Nix profile's, then the system's, then whatever PATH says.
let PYTHON = null;
function pythonBin() {
  if (PYTHON) return PYTHON;
  const cands = [process.env.QUADRAT_PYTHON,
                 path.join(os.homedir(), ".nix-profile", "bin", "python3"),
                 "/usr/bin/python3", "python3"].filter(Boolean);
  PYTHON = cands.find((p) => {
    try { return spawnSync(p, ["-c", "import numpy"]).status === 0; } catch { return false; }
  }) || "python3";
  return PYTHON;
}

function python(args) {
  return new Promise((resolve) => {
    let out = "";
    const child = spawn(pythonBin(), args);
    child.stdout.on("data", (c) => (out += c));
    child.stderr.on("data", (c) => (out += c));
    child.on("error", (e) => resolve({ ok: false, output: e.message }));
    child.on("close", (code) => resolve({ ok: code === 0, output: out.trim() }));
  });
}

function oscString(address, str) {
  const pad = (b) => Buffer.concat([b, Buffer.alloc(4 - (b.length % 4))]);
  return Buffer.concat([pad(Buffer.from(address)), pad(Buffer.from(",s")), pad(Buffer.from(str))]);
}

// What Continuo is hosting: each instrument and the MIDI channel it listens
// on (0 = every channel). Continuo answers only on its control socket, which
// a page cannot open, so the dashboard's routing matrix asks here. `up` is
// false when the socket does not answer: Continuo is not running.
// One line to Continuo's control socket and its one-line answer; null when
// the socket does not answer.
function continuoSay(line) {
  const sock = path.join(os.homedir(), ".continuo", "control.sock");
  return new Promise((resolve) => {
    let text = "", done = false;
    const finish = (answer) => { if (!done) { done = true; c.destroy(); resolve(answer); } };
    const c = net.createConnection(sock, () => c.write(line + "\n"));
    c.on("data", (d) => { text += d; if (text.includes("\n")) finish(text.trim()); });
    c.on("end", () => finish(text.trim() || null));
    c.on("error", () => finish(null));
    c.setTimeout(800, () => finish(null));
  });
}

async function continuoLayers() {
  try {
    const status = JSON.parse(await continuoSay("status"));
    const layers = (status.audio?.layers ?? []).map((l) => ({
      name: String(l.name), channel: l.channel | 0, levelDb: Number(l.levelDb ?? 0), pan: Number(l.pan ?? 0),
    }));
    // the output it opened: null when it took the Mac's default at start
    return { up: true, layers, device: typeof status.device === "string" ? status.device : null };
  } catch { return { up: false, layers: [], device: null }; }
}

// An instrument's place in Continuo's mix: `layer` is its number (1 is the
// first), with a level in dB, a pan from -1 (left) to 1 (right), or both.
// Answers with the layers as they now are.
async function continuoMix(body) {
  const layer = Number(body?.layer) | 0;
  if (layer < 1) return { error: "which layer?" };
  for (const [verb, v] of [["level", body?.levelDb], ["pan", body?.pan]]) {
    if (typeof v !== "number" || !Number.isFinite(v)) continue;
    const said = await continuoSay(`${verb} ${layer} ${v}`);
    if (said !== "ok") return { error: said ?? "Continuo is not answering" };
  }
  return continuoLayers();
}

async function projectTape(set) {
  if (!set) return { ok: false, output: "which set?" };
  const name = safe(set);
  let take = name;
  try {
    const sj = JSON.parse(fs.readFileSync(path.join(SAMPLES, name, "set.json"), "utf8"));
    take = sj.take || name;
  } catch { /* a set without a description is still named after its take */ }
  if (!fs.existsSync(path.join(TAKES, take, "take.json")))
    return { ok: false, output: `the take ${take} is not kept, so there is no tape to make` };
  if (!fs.existsSync(TAPE_PROJECTOR))
    return { ok: false, output: `no tape projector at ${TAPE_PROJECTOR} (set QUADRAT_TAPE_PROJECTOR)` };
  const p = await python([TAPE_PROJECTOR, take]);
  if (!p.ok) return p;
  const corpora = path.join(path.dirname(TAPE_PROJECTOR), "build-corpora.py");
  if (fs.existsSync(corpora)) await python([corpora]);
  const dir = path.join(os.homedir(), ".itajara", "quadrat", "tapes", `${take}-tape`);
  const s = dgram.createSocket("udp4");
  s.send(oscString("/quadrat/load", dir), DIRT_PORT, DIRT_HOST, () => s.close());
  const line = p.output.split("\n").find((l) => l.includes("-tape:")) || p.output;
  return { ok: true, output: `${line.trim()} \u2014 s "${take}-tape" in SuperDirt and Conspicillum` };
}

// ===========================================================================
// Send to · Arbhar and Send to · QuadDrum. Both are `msm harvest` with a SET
// as its input (msm finds a set by its set.json), so the rules each module
// fails on silently stay in msm, the one compiler between a name and a
// position. What lives here is only the choosing: which stick, which bank.

// **The first bank and scene with nothing in them.** A set takes one of each
// per six samples, and msm refuses a taken slot rather than overwrite it — so
// starting at 1_1 every time would be a harvest that stands down on the second
// set. A slot is taken when its folder holds audio; AppleDouble is not audio.
function arbharFree(stick) {
  const audioIn = (d) => {
    try { return fs.readdirSync(d).some((f) => /\.wav$/i.test(f) && !f.startsWith("._")); }
    catch { return false; }
  };
  let bank = 0;
  for (let b = 1; b <= 6 && !bank; b++) {
    const slots = [1, 2, 3, 4, 5, 6].map((l) => path.join(stick, "_arbhar_library", `${b}_${l}_sample`));
    if (!slots.some(audioIn)) bank = b;
  }
  let scene = "";
  for (let b = 1; b <= 6 && !scene; b++)
    for (let c = 1; c <= 6 && !scene; c++)
      if (!audioIn(path.join(stick, "_arbhar_scenes", `${b}_${c}_scene`))) scene = `${b}_${c}`;
  return { bank, scene };
}

async function setToArbhar(body) {
  const name = safe(body?.set || "");
  if (!name || !fs.existsSync(path.join(SAMPLES, name, "set.json")))
    return { ok: false, output: "which set?" };
  const found = sticks();
  const stick = body.stick ? String(body.stick) : (found.length === 1 ? found[0] : "");
  if (!stick) return { ok: false, output: found.length
    ? `more than one Arbhar stick is mounted (${found.join(", ")}) — say which`
    : "no Arbhar stick is mounted (a volume with _arbhar_library)" };
  const free = arbharFree(stick);
  const args = ["harvest", path.join(SAMPLES, name), "--module", "arbhar", "--stick", stick];
  if (free.bank) args.push("--bank", String(free.bank)); else args.push("--scenes-only");
  if (free.scene) args.push("--scene", free.scene); else if (free.bank) args.push("--library-only");
  if (!free.bank && !free.scene) return { ok: false, output: `${stick}: every bank and scene holds audio` };
  if (body.dryRun) args.push("--dry-run");
  const r = await run(args);
  return { ...r, stick, bank: free.bank, scene: free.scene };
}

// **The QuadDrum card is built here first, then copied whole.** The module
// wants a card erased and filled in one operation (fragmentation costs
// playback), and cannot say what is on it, so the card is compiled like the
// Rample's: a directory we own is the truth, and a write copies it across.
const QD_CARD = path.join(SHOP, "quaddrum");
const QD_LIMITS = { folders: 48, files: 1536, perFolder: 128 };

function qdUsage(root) {
  const folders = [];
  try {
    for (const n of fs.readdirSync(root).sort()) {
      const p = path.join(root, n);
      if (n.startsWith(".") || !fs.statSync(p).isDirectory()) continue;
      const files = fs.readdirSync(p).filter((f) => /\.wav$/i.test(f) && !f.startsWith("._")).length;
      folders.push({ name: n, files, random: /RANDOM/.test(n) });
    }
  } catch { /* no card yet is an empty card */ }
  return { root, folders, files: folders.reduce((a, f) => a + f.files, 0), limits: QD_LIMITS };
}

async function setToQuadDrum(body) {
  const name = safe(body?.set || "");
  if (!name || !fs.existsSync(path.join(SAMPLES, name, "set.json")))
    return { ok: false, output: "which set?" };
  fs.mkdirSync(QD_CARD, { recursive: true });
  const fold = ["sum", "left", "right"].includes(body.fold) ? body.fold : "sum";
  const args = ["harvest", path.join(SAMPLES, name), "--module", "qd", "--card", QD_CARD, "--fold", fold];
  if (body.random) args.push("--random");
  if (body.overwrite !== false) args.push("--overwrite");
  const r = await run(args);
  return { ...r, card: qdUsage(QD_CARD) };
}

function qdDrop(body) {
  const f = String(body?.folder || "");
  if (!f || f.includes("/") || f.startsWith(".")) return { ok: false, output: "which folder?" };
  fs.rmSync(path.join(QD_CARD, f), { recursive: true, force: true });
  return { ok: true, output: `${f} taken off the card`, card: qdUsage(QD_CARD) };
}

// **Copy the staged card onto a mounted one.** Not an erase: what is already
// on the card stays, and a folder of ours that is already there by name is
// refused unless `replace` — a card write deletes by name, and the name here
// is the set. The totals are checked against the card as it will be.
// AppleDouble files are cleaned afterwards, because a `._x.wav` read as a
// sample shifts an axis by one and sounds exactly like a sort bug.
function qdWrite(body) {
  const dest = String(body?.dest || "");
  if (!volumes().includes(dest)) return { ok: false, output: `${dest || "(none)"} is not a mounted volume` };
  const ours = qdUsage(QD_CARD).folders;
  if (!ours.length) return { ok: false, output: "the QuadDrum card is empty — send some sets to it first" };
  const there = qdUsage(dest).folders;
  const id = (n) => n.replace(/^\d+_/, "").replace(/_RANDOM$/, "");
  const clash = ours.filter((o) => there.some((t) => id(t.name) === id(o.name)));
  if (clash.length && !body.replace)
    return { ok: false, output: `already on ${dest}: ${clash.map((c) => c.name).join(", ")} — replace to overwrite them` };
  const keep = there.filter((t) => !ours.some((o) => id(o.name) === id(t.name)));
  const folders = keep.length + ours.length;
  const files = keep.reduce((a, f) => a + f.files, 0) + ours.reduce((a, f) => a + f.files, 0);
  if (folders > QD_LIMITS.folders || files > QD_LIMITS.files)
    return { ok: false, output: `${dest} would hold ${folders} folders and ${files} files; the module reads ${QD_LIMITS.folders} and ${QD_LIMITS.files}` };
  // Our numbers go after the card's own, so vpme's folders keep their order.
  let next = Math.max(0, ...keep.map((t) => parseInt(t.name, 10) || 0)) + 1;
  const lines = [];
  const written = [];
  for (const o of ours) {
    for (const t of there.filter((t) => id(t.name) === id(o.name)))
      fs.rmSync(path.join(dest, t.name), { recursive: true, force: true });
    const named = `${String(next++).padStart(2, "0")}_${o.name.replace(/^\d+_/, "")}`;
    fs.cpSync(path.join(QD_CARD, o.name), path.join(dest, named), { recursive: true });
    written.push(named);
    lines.push(`${o.name} → ${named} (${o.files})`);
  }
  // `dot_clean -m` is no use here: on FAT it merges the sidecar back into
  // the only place FAT can keep extended attributes, which is a new sidecar.
  // Measured on a FAT image: every file still had its `._` twin afterwards.
  // So they are deleted, in our folders and beside them, and nowhere else.
  let swept = 0;
  const sweep = (f) => { try { fs.unlinkSync(f); swept++; } catch { /* gone is fine */ } };
  for (const w of written) {
    sweep(path.join(dest, `._${w}`));
    for (const f of fs.readdirSync(path.join(dest, w))) if (f.startsWith("._")) sweep(path.join(dest, w, f));
  }
  const left = written.reduce((a, w) =>
    a + fs.readdirSync(path.join(dest, w)).filter((f) => f.startsWith("._")).length, 0);
  if (left) lines.push(`${left} macOS sidecar files came back \u2014 run dot_clean before ejecting`);
  return { ok: true, output: `${lines.join(", ")} — ${folders} of ${QD_LIMITS.folders} folders, ${files} of ${QD_LIMITS.files} files. Power the module down before you take the card out.`, card: qdUsage(QD_CARD) };
}

function run(args) {
  return new Promise((resolve) => {
    let out = "", err = "";
    let child;
    try { child = spawn(MSM, args); }
    catch (e) { return resolve({ ok: false, output: `could not start ${MSM}: ${e.message}` }); }
    child.stdout.on("data", (c) => (out += c));
    child.stderr.on("data", (c) => (err += c));
    child.on("error", (e) => resolve({ ok: false, output: e.message }));
    child.on("close", (code) => resolve({ ok: code === 0, output: (out + err).trim() }));
  });
}

// The same, keeping the two streams apart.
//
// `run` joins them because for prose that is what a person wants to read. A
// document cannot be read that way: `msm --json` puts the report on stdout
// and everything else on stderr precisely so that a parser sees one and a
// watching person sees the other, and merging them here would undo that.
//
// A non-zero exit is NOT a failure to parse. `kit build --json` prints the
// report and *then* refuses, because the problems are the thing being asked
// for — so the document is read first and the exit code recorded beside it.
function runJson(args) {
  return new Promise((resolve) => {
    let out = "", err = "";
    let child;
    try { child = spawn(MSM, args); }
    catch (e) { return resolve({ ok: false, report: null, output: `could not start ${MSM}: ${e.message}` }); }
    child.stdout.on("data", (c) => (out += c));
    child.stderr.on("data", (c) => (err += c));
    child.on("error", (e) => resolve({ ok: false, report: null, output: e.message }));
    child.on("close", (code) => {
      let report = null;
      try { report = JSON.parse(out); }
      catch (e) { return resolve({ ok: false, report: null, output: (err + out).trim() || e.message }); }
      resolve({ ok: code === 0, report, output: err.trim() });
    });
  });
}

// ===========================================================================
// **A sample set is a stored object**, not a folder of WAVs.
//
// `Triggerfish.Clips` already holds the pattern one level down: a `MidiClip`
// stores full-fidelity events and bakes in no tempo, key or quantisation, so
// every lossy projection happens at playback. A sample set is that argument
// applied to audio — keep the samples and **the spec that made them**, and
// flatten to whatever the destination can address only at the end.
//
// So `set.json` sits IN the sample directory, not beside it. The set is the
// directory: copy it and you have copied the whole thing, description
// included, and there is no way to end up holding audio whose meaning lived
// somewhere else. `msm cut --overwrite` empties that directory first, which
// is why this is written after the cut and never before.
//
// Four things, and the plan's own list:
//
//   the samples      at capture fidelity, never normalised — `cut` writes them
//   the spec         curves, ranges, routing, schedule; reproducible at a
//                    DIFFERENT resolution, which is the whole point of storing
//                    it rather than the values it happened to produce
//   the measurements peak, rms, zcr, tilt — what says whether the set is any
//                    good, and the only thing an unattended run can be judged by
//   the meanings     what the instrument was DOING, in its own terms
//
// Samples are output: regenerable, discardable, improvable. The spec is what
// you keep.
const SET_JSON = "set.json";

// **How many volts a level of 1.0 is worth**, stated once for the whole set
// rather than multiplied into every sample.
//
// Measured on the ES-9 2026-09-10, closed loop out-to-in: the round trip is
// linear and unity (`measured = 0.9928 x sent - 0.0008`, worst residual
// 0.00001), and the rig documents the panel as +/-10 V. It is a fact about the
// interface, not about the music, so a set recorded through something else
// would carry a different number here and its labels would still read right.
const VOLTS_PER_LEVEL = 10;

function writeSet(dir, meta) {
  // **The files on disk, in the order the module will read them** — read back
  // rather than predicted. `cut` names them `<set>-01.wav` and skips a region
  // that came out empty, so a predicted list can silently be one longer than
  // the real one and every meaning after the gap would describe the wrong
  // audio. Byte order is also exactly how the Rample stacks a voice.
  let files = [];
  try {
    files = fs.readdirSync(dir).filter((f) => f.toLowerCase().endsWith(".wav")).sort();
  } catch { /* the cut failed; there is nothing to describe */ }

  const given = Array.isArray(meta.samples) ? meta.samples : [];
  const samples = files.map((file, i) => ({ file, ...(given[i] || {}) }));

  // What the set said about itself before this write, for the fields a
  // re-write must not silently drop. Absent is the normal case.
  let was = null;
  try { was = JSON.parse(fs.readFileSync(path.join(dir, SET_JSON), "utf8")); }
  catch { /* no description yet, or not readable — nothing to preserve */ }

  const set = {
    version: 1,
    name: meta.name,
    take: meta.take,
    made: new Date().toISOString(),
    kind: meta.kind || "",
    stereo: !!meta.stereo,
    sliced: !!meta.sliced,
    slots: meta.slots || 0,
    slotSecs: meta.slotSecs || 0,
    voltsPerLevel: VOLTS_PER_LEVEL,
    // Null for a take played by hand. The samples and their measurements are
    // still worth keeping; what is missing is the ability to run it again.
    spec: meta.spec ?? null,
    // **What it was listening to, spec or no spec.**
    //
    // Which MIDI port and channel the notes were taken from, and which audio
    // input the sound came back on, are facts about the RECORDING — true of a
    // hand-played take as much as a swept one. They used to live inside the
    // spec, which is null for a played take, so they were discarded for
    // exactly the takes whose notes go wrong. The three chord sets of
    // 2026-09-12 hold regions of 20 to 42 notes spanning 0 to 124 against
    // real voicings of five to seven, and nothing stored with them can say
    // which port or channel let that in.
    listened: {
      notesFrom: meta.listened?.notesFrom ?? "",
      notesChan: Number(meta.listened?.notesChan ?? 0),
      source: meta.listened?.source ?? "",
      // **What PLAYED it**, which no set has ever recorded.
      //
      // `source` is the cable the audio came back on and this is the
      // instrument at the far end of it — the same question only by accident,
      // since "ipad" names a jack and what is worth knowing a year later is
      // what was open on it. Free text, because a list would have to enumerate
      // every synth this rig has never heard of, which is exactly the set of
      // sounds worth recording.
      //
      // It is also what makes a library queryable: "every chord set from that
      // patch, in G minor" is unanswerable today, and no amount of indexing
      // fixes a field that was never captured.
      voice: meta.listened?.voice ?? "",
    },
    // **The key centre, declared with the set rather than onto it afterwards.**
    //
    // See `readCentre`. An undeclared centre leaves whatever is already on
    // disk alone: the Library can declare one long after the cut, and a
    // re-cut arriving with root -1 must not silently discard it. (`msm cut
    // --overwrite` empties the directory first, so there is usually nothing
    // to preserve — this is correct rather than load-bearing, and stays
    // correct if that ever changes.)
    centre: (() => {
      const asked = readCentre(meta.centre);
      if (asked.root >= 0) return asked;
      return readCentre(was?.centre);
    })(),
    schedule: Array.isArray(meta.schedule) ? meta.schedule : [],
    samples,
  };
  try {
    fs.writeFileSync(path.join(dir, SET_JSON), JSON.stringify(set, null, 2) + "\n");
  } catch (e) {
    return `the samples are written but their description is not: ${e.message}`;
  }
  return files.length === given.length || !given.length
    ? null
    : `${files.length} files written and ${given.length} described — the description is `
      + `keyed to the files on disk, so check the set before sending it anywhere`;
}

// Every stored set, newest first, with just enough to choose one by.
function storedSets() {
  if (!fs.existsSync(SAMPLES)) return [];
  const out = [];
  for (const d of fs.readdirSync(SAMPLES, { withFileTypes: true })) {
    if (!d.isDirectory()) continue;
    const dir = path.join(SAMPLES, d.name);
    let set = null;
    try { set = JSON.parse(fs.readFileSync(path.join(dir, SET_JSON), "utf8")); } catch {}
    const files = fs.readdirSync(dir).filter((f) => f.toLowerCase().endsWith(".wav"));
    out.push({
      name: d.name,
      count: files.length,
      // A set written before this existed, or one cut from a hand-played
      // take. Listed either way — what is on disk is what is on disk — and
      // the page says which is which, because they are not the same thing:
      // one has no description, the other has one and no spec inside it.
      described: !!set,
      made: set?.made ?? "",
      take: set?.take ?? "",
      runnable: !!set?.spec,
      // Whether it goes to a card as stereo, which decides how many voices it
      // occupies — a stereo sample plays its right channel on the voice after
      // it, so it needs a pair and cannot start on voice 4. The Library places
      // stored sets, so the Library has to know.
      stereo: !!set?.stereo,
      // The parameters that were moved, by name, so a list of sets reads as a
      // list of experiments rather than a list of folders.
      moved: (set?.spec?.params ?? []).map((q) => q.name),
      extent: set?.spec?.extent ?? [],
      encoding: set?.spec?.encoding ?? "",
      // **The pitch of each sample, in file order**, or -1 where a sample
      // stands for no note. Cheap — it is already in `set.json`, one number
      // per sample — and it is what lets the library DRAW a set rather than
      // describe it: a chromatic run reads as a run, and the same run
      // repeated four times reads as a repeat, which is the whole difference
      // between an arrangement that can reach a pitch and one that cannot.
      notes: (set?.samples ?? []).map((s) =>
        (s.means ?? []).reduce((n, m) => (n >= 0 ? n : Number(m.note)), -1)),
      // **How long each sample is**, in file order. The decay axis of a sweep
      // IS a duration axis — 0.40 / 0.92 / 1.03 / 1.85 down the four rows of
      // the drum grid — and nothing on the page has ever shown it. It is also
      // what decides the slot each layer gets, so it is the same number the
      // manifest writes as `slot`.
      // A set cut before sets were stored has no `samples`, so the lengths
      // come off the files themselves. **Worth the header reads**: those are
      // exactly the sets nobody can tell anything about, and an absent length
      // drawn as a default width is not "unknown", it is a WRONG number that
      // reads as a real one. The two longform sets came out looking like
      // half-second hits when they are 166 and 124 seconds.
      secs: (set?.samples ?? []).length
        ? set.samples.map((s) => Math.max(0, Number(s.end ?? 0) - Number(s.start ?? 0)))
        : fileSecs(dir),
      // What the take WAS, declared when it was recorded. The one reliable
      // statement that a sample is a chord: `samples[].notes` cannot be used
      // for it — a chord-hits set records 36 to 42 "notes" per sample spanning
      // 0 to 123, including 0,1,2,3,4,5,6, and a sibling set recorded the same
      // morning has none at all. Something other than note-ons is reaching it.
      kind: set?.kind ?? "",
      // **The voicings, on the listing** — per sample, the chords struck into
      // it, in playing order.
      //
      // Here rather than only on the set's own page because the CHORD SET'S
      // IDENTITY IS MADE OF THEM: a chord set wears the rebus of its chords,
      // which is how the same progression gets the same picture in Quadrat and
      // in Vetula, and the library list is exactly where that picture has to
      // be drawn. Read from `set.json`, which is already parsed for every row.
      //
      // Only for a set DECLARED a chord take. A sweep's `samples[].notes` are
      // single pitches and would make every sweep look like a progression of
      // one-note chords — and worse, would give it a content identity that
      // means nothing, which is the one thing an identity must not do.
      voicings: (set?.kind ?? "") === "chord-hits" ? voicingsOf(set) : [],
      // The declared key centre, or root -1 for "nobody has said". See
      // `readCentre` — on the listing because it is what makes a set
      // transposable, and that is a property you want to see before opening it.
      centre: readCentre(set?.centre),
      // Declared: an arpeggiated take is one chord per region. See `voicingsOf`.
      arpeggiated: !!set?.arpeggiated,
      // What it was listening to. Empty for every set written before this was
      // recorded, which is an honest "not known" rather than "nothing".
      notesFrom: set?.listened?.notesFrom ?? "",
      notesChan: Number(set?.listened?.notesChan ?? 0),
      // What played it. On the listing because it is the field a library is
      // assembled ON — "every chord set from that patch" is a question about
      // the list, not about one set.
      voice: set?.listened?.voice ?? "",
    });
  }
  return out.sort((a, b) => String(b.made).localeCompare(String(a.made)));
}

function storedSet(name) {
  const dir = path.join(SAMPLES, safe(name));
  try {
    const set = JSON.parse(fs.readFileSync(path.join(dir, SET_JSON), "utf8"));
    // **What the files ARE**, read from the first one's header.
    //
    // Not in `set.json`, because the recorder knew it and never wrote it down
    // — and it is the one fact about a sample that decides whether a module
    // will play it at all. One header read, and only when a set is opened: on
    // the list it would be one per set per refresh, for a number nobody reads
    // while scanning.
    return { ok: true, set, audio: wavShape(dir, set) };
  } catch (e) {
    return { ok: false, output: `${name} has no ${SET_JSON} — it was cut before sets were stored` };
  }
}

// Every WAV in a directory, by length, in the order the module would sort
// them. Capped, because this runs per set on every list refresh and a
// directory of a thousand would cost a thousand opens for a picture that
// cannot show a thousand boxes anyway.
function fileSecs(dir) {
  try {
    return fs.readdirSync(dir)
      .filter((f) => f.toLowerCase().endsWith(".wav") && !f.startsWith("."))
      .sort()
      .slice(0, 256)
      .map((f) => wavSecs(path.join(dir, f)) ?? 0);
  } catch { return []; }
}

function wavShape(dir, set) {
  const first = (set.samples ?? [])[0]?.file
    ?? fs.readdirSync(dir).find((f) => f.toLowerCase().endsWith(".wav"));
  if (!first) return null;
  try {
    const fd = fs.openSync(path.join(dir, first), "r");
    const head = Buffer.alloc(4096);
    const n = fs.readSync(fd, head, 0, 4096, 0);
    fs.closeSync(fd);
    if (head.slice(0, 4).toString() !== "RIFF") return null;
    let off = 12, out = null;
    while (off + 8 <= n) {
      const id = head.slice(off, off + 4).toString();
      const size = head.readUInt32LE(off + 4);
      if (id === "fmt ") {
        out = {
          channels: head.readUInt16LE(off + 10),
          rate: head.readUInt32LE(off + 12),
          bits: head.readUInt16LE(off + 22),
          // 1 is PCM, 0xFFFE is EXTENSIBLE — which the Arbhar refuses
          // silently. `msm` canonicalises on the way out; this says what is
          // on disk. See `hardware-wants-canonical-pcm`.
          tag: head.readUInt16LE(off + 8),
        };
        break;
      }
      off += 8 + size + (size & 1);
    }
    return out;
  } catch { return null; }
}

// ===========================================================================
// **Put a set on a voice.** The card half, and nothing else.
//
// Split out of `addToCard` when SuperDirt arrived. Until then a set was cut
// and placed in one act, because a set had exactly one destination and the
// fusion cost nothing. It costs something now: **the card is a projection of
// the library**, so putting a set on a card has to be possible for a set that
// already exists, without going back to the take it came from. Re-cutting
// would be re-deriving, and a projection that re-derives is not one.
//
// `shape` is what the voice has to agree about — the module's rules, all of
// which it enforces silently on its own.
function placeOnCard({ set, bank: bankIn, letter: letterIn, kit: kitIn, voice: voiceIn,
                       append, layerMode, kind, shape, grid }) {
  // `slots` is reassignable: a set smaller than the bank's division adopts it
  // rather than being refused over silence. See the check below.
  const { sliced, slotSecs } = shape;
  let { slots } = shape;
  const card = readCard();
  const bankName = String(bankIn || "WORKSHOP").toUpperCase().replace(/[^A-Z0-9 ]/g, "").trim() || "WORKSHOP";
  const kitName = String(kitIn || set);
  const voice = Math.min(4, Math.max(1, Number(voiceIn) || 1));
  // **The letter is the blast radius.** `msm kit build --write` deletes each
  // kit slot's whole directory before writing it, so the letter decides what a
  // write destroys. Without one the compiler picks — it chose `A` on
  // 2026-09-12, over a bank of Squarp's own content, while the page believed
  // it had said `L`. It says which, or nothing happens.
  const letter = String(letterIn || "").toUpperCase().replace(/[^A-Z]/g, "").slice(0, 1);
  if (!letter) {
    return { ok: false, output:
      "no bank letter. A write deletes the slot it lands on, so the letter is " +
      "the one thing that cannot be left to a default — say A to Z." };
  }

  let bank = (card.banks ||= []).find((b) => b.letter === letter);
  if (!bank) { bank = { letter, name: bankName, kits: [] }; card.banks.push(bank); }
  else bank.name = bankName;
  let kit = (bank.kits ||= []).find((k) => k.name === kitName);
  if (!kit) { kit = { name: kitName, voices: {} }; bank.kits.push(kit); }
  // Velocity for a stack of hits, manual for anything chosen deliberately.
  const at = String(voice);
  const there = asStack(kit.voices[at]);
  // `shape` came in; `there` is what is already on the voice.

  // **A smaller set adopts the bank's division rather than being refused.**
  //
  // The divisions are a fixed ladder — 8, 12, 16, 24, 32, 48, 64, 128 — and a
  // set takes the smallest rung that holds it. Seven chords want 8 and twelve
  // want 12, which is a clash over nothing: the slots past the last piece are
  // silent by construction, so seven pieces sit perfectly well in twelve slots
  // and the bank keeps one division. Only a set that genuinely does not FIT
  // the bank's division is refused, and then it is refused for a real reason.
  if (slots && bank.slicer && bank.slicer > slots) {
    slots = bank.slicer;
    if (shape) shape.slots = slots;
  }
  if (slots && bank.slicer && bank.slicer !== slots) {
    return { ok: false, output:
      `bank ${bankName} is cut into ${bank.slicer} and this is ${slots}. SLICER is one ` +
      `global setting, so they cannot share a bank — put this in another one.` };
  }

  if (append && there) {
    // **A layer has to be the same shape as the ones beside it.**
    //
    // SLICER divides whatever is playing, so every layer on a voice is cut by
    // the same division — two layers wanting different ones cannot both be
    // right, and the module would not say which was wrong. Same for stereo,
    // which claims the next voice as well.
    const differs =
      there.kind !== shape.kind ||
      !!there.stereo !== shape.stereo ||
      !!there.sliced !== shape.sliced ||
      (there.slots || 0) !== shape.slots;
    if (differs) {
      return { ok: false, output:
        `voice ${voice} holds ${there.kind || "material"} in ${there.slots || 0} slots` +
        `${there.stereo ? ", stereo" : ""} — a layer beside it has to match, because ` +
        `SLICER divides whatever is playing and one voice cannot have two divisions.` };
    }
    if (there.layers.length >= 12 && !there.layers.some((l) => l.set === set)) {
      return { ok: false, output:
        "twelve layers is the module's ceiling, and it drops the rest without saying so." };
    }
    // Re-sending a set already here is a recut, not a thirteenth layer.
    const known = there.layers.findIndex((l) => l.set === set);
    if (known >= 0) there.layers[known] = { ...there.layers[known], set };
    else there.layers.push({ set });
    // The slot has to hold the longest piece of ANY layer.
    there.slotSecs = Math.max(there.slotSecs || 0, slotSecs);
    kit.voices[at] = there;
  } else if (grid) {
    // A grid is the whole voice by construction: every layer of it comes from
    // this one set, and a fifth from somewhere else would have to agree with
    // all four. Appending to one is possible and is not offered until someone
    // wants it.
    kit.voices[at] = { layers: grid.layers, ...shape };
  } else {
    // One layer that is the whole set. When it is SLICED its slots are the
    // set's own samples in order, so the same chords belong on it — by the
    // same rule as a grid's rows, and absent unless every one is known.
    const one = { set };
    if (sliced) {
      // Read here rather than taken from a caller: three callers reach this
      // and only some of them have the set open, and a field that arrives on
      // two paths out of three is a field you cannot trust at the far end.
      const sm = (storedSet(set) || {}).samples || [];
      if (sm.length && sm.every((x) => x.notes && x.notes.length)) {
        one.slotNotes = sm.map((x) => x.notes.slice());
      }
    }
    kit.voices[at] = { layers: [ one ], ...shape };
  }

  // **Softest first, spread across the range.**
  //
  // With layer mode VELOCITY the module picks by how hard you played, and a
  // layer that does not say which dynamic it stands for cannot be picked
  // deliberately. Assigned by position because position is what the recording
  // order already means — the same convention the byte order carries.
  const stack = asStack(kit.voices[at]);
  const n = stack.layers.length;
  if (n > 1) {
    stack.layers.forEach((l, i) => {
      if (l.velocity == null) l.velocity = Math.round(((i + 1) / n) * 127);
    });
  } else {
    delete stack.layers[0].velocity;
  }

  // The layer mode is the kit's, and a stack of alternatives wants the module
  // to choose between them. Hits are velocity by their nature; anything else
  // stays manual until asked.
  if (layerMode) kit.layers = String(layerMode);
  else if (!kit.layers) kit.layers = kind === "drum-hits" ? "velocity" : "manual";

  // **One bank, one division.**
  //
  // SLICER is a single global setting, so every sliced file in a bank is cut
  // by the same number. A bank silently adopting whatever came last is how
  // `WORKSHOP` ended up asking for /12 with sixteen-slice files in it — each
  // file fine, and only their neighbours making them wrong. Refused here
  // rather than left for the compiler, because by then the samples are cut and
  // the card row written.
  if (slots) bank.slicer = slots;
  writeCard(card);

  // The division it SETTLED on, which is not always the one it was asked for:
  // a set smaller than the bank's adopts the bank's. Returned so the caller
  // reports what was written rather than what it proposed.
  return { ok: true, slots };
}

// **A two-axis set, as the module has to hold it.**
//
// The outer axis becomes LAYERS — alternatives the module picks between, by
// velocity or at random — and the inner becomes SLICES inside each layer's
// file, which only the start point can reach. That asymmetry is the whole
// reason a transect has two axes (see `Quadrat.Encoding`), and it is why a
// grid cannot be placed the way a line is: 48 files globbed onto one voice is
// 48 layers, of which the module plays twelve and drops the rest in silence.
// Measured 2026-09-12, on a 4 x 12 that reported exactly that.
//
// Each layer gets its OWN slot length, because the four decays of a decay
// sweep are four different lengths and SLICER divides each file by proportion.
// What must agree is the slot COUNT, which is the one global setting, and
// `placeOnCard` already refuses a bank whose divisions disagree.
//
// **`rows` may be asked for rather than inferred.** The sweep's own extent is
// the natural arrangement and stays the default, but it is not the only legal
// one: the same 48 files are 4 layers of 12, or 2 of 24, or one file of 48,
// and which of those you want is a fact about the MODULE you are playing, not
// about the recording. Until the page could ask, the extent decided — and the
// `as` control that claimed to choose was never consulted for any set with two
// axes, which is every set worth arranging.
//
// A grouping that is not the sweep's own loses the layer NAMES, and says so:
// a layer stands for a value of the outer parameter, and four rows regrouped
// into two stand for nothing anybody can name.

// **`n` samples over `v` voices, as even as it goes.** The remainder is spread
// one each across the first voices rather than piled on the last, and the
// evenness is musical rather than tidy: in RANDOM layer mode each voice picks
// uniformly among its OWN layers, so twelve-and-six would make each of the six
// twice as likely to sound as each of the twelve.
function splitOver(v, n) {
  const base = Math.floor(n / v), extra = n % v;
  return Array.from({ length: v }, (_, i) => base + (i < extra ? 1 : 0));
}

// **Which voices a set can begin on.** A stereo sample plays its right channel
// on the next voice, so it consumes a PAIR — two places to start, not four.
function voicesFrom(first, count, stereo) {
  const step = stereo ? 2 : 1;
  const out = [];
  for (let i = 0; i < count; i++) out.push(first + i * step);
  return out;
}

// **A stack of plain layers over one run of a set's samples**, shaped like a
// grid's layers so `placeOnCard` needs to know nothing new: one layer per
// sample, each naming its own file.
//
// This is what makes a set of more than twelve placeable at all. Eighteen
// stereo chords have no single-voice answer — over the ceiling, and no
// division the module offers divides them — so before this they could not go
// on a card by any route.
function stackOf(set, dir, samples, from, howMany) {
  const run = samples.slice(from, from + howMany);
  const layers = [];
  for (let i = 0; i < run.length; i++) {
    const c = run[i];
    const secs = wavSecs(path.join(dir, c.file));
    if (secs == null) return null;
    layers.push({
      set,
      files: [ c.file ],
      name: `l${from + i + 1}`,
      slotSecs: Math.ceil(secs * 100) / 100,
      velocity: Math.round(((i + 1) / run.length) * 127),
      // **What this layer IS, carried from the set.** The sample already
      // records the chord that made it — declared by whatever played it, not
      // guessed from the audio — and this is the one step where that either
      // travels onto the card or is lost. Absolute MIDI, no name: naming is
      // a theory question and belongs to whoever reads the index.
      notes: (c.notes && c.notes.length) ? c.notes.slice() : undefined,
    });
  }
  return layers.length ? layers : null;
}

function gridLayers(set, d, dir, askRows) {
  const ext = (d.spec && d.spec.extent) || [];
  const sm = d.samples || [];
  const n = sm.length;

  // Asked for: any even grouping of the ordered files, within the module's
  // twelve-layer ceiling. The order is the sweep's, which is the only order
  // these files have.
  // How the sweep itself grouped them, or zero for a set that was not swept
  // on two axes. Two things turn on it and they are NOT the same thing, which
  // is worth separating here because conflating them broke the 1-D case: a
  // grouping that is the sweep's own can be VERIFIED against the recorded
  // cell coordinates and its layers carry parameter values; every other
  // grouping can do neither. A set with no extent has no sweep grouping at
  // all — so it cannot be verified either, and it was never "regrouped",
  // because it was never grouped.
  const swept = ext.length === 2 && ext[0] >= 2 && ext[1] >= 2 && n === ext[0] * ext[1]
    ? ext[0] : 0;

  if (askRows) {
    if (askRows < 1 || askRows > MAX_LAYERS || n === 0 || n % askRows !== 0) return null;
    return gridOf(set, d, dir, askRows, n / askRows, swept);
  }

  if (!swept) return null;
  return gridOf(set, d, dir, swept, n / swept, swept);
}

const MAX_LAYERS = 12;

function gridOf(set, d, dir, rows, cols, swept) {
  const sm = d.samples || [];
  // The sweep's own grouping: verifiable, and its layers stand for values.
  const own = swept > 0 && rows === swept;

  const layers = [];
  for (let r = 0; r < rows; r++) {
    const cells = sm.slice(r * cols, (r + 1) * cols);
    // `Encoding.cells` varies the inner axis fastest, so a row of the file
    // order IS a row of the grid — but say so rather than assume it, because a
    // set written by some later encoding would be silently transposed.
    // `Encoding.cells` varies the inner axis fastest, so a row of the file
    // order IS a row of the grid — checked rather than assumed, because a set
    // written by some later encoding would be silently transposed. Only for
    // the sweep's own grouping: a regrouping is deliberately across the cells
    // and cannot satisfy it.
    if (own && !cells.every((c, i) => Array.isArray(c.cell) && c.cell[0] === r && c.cell[1] === i)) return null;
    let longest = 0;
    for (const c of cells) {
      const secs = wavSecs(path.join(dir, c.file));
      if (secs == null) return null;
      longest = Math.max(longest, secs);
    }
    // What this layer STANDS for: the value of whatever moves along the outer
    // axis. A card records where a sample sits and never what it is, so the
    // name is the only thing carrying the meaning out of here.
    // **One parameter names the layer, not all of them.** Joining every knob
    // that moves along the outer axis gave `decay-33-attack-22-harm-`, cut off
    // mid-word by the length the module can show — three facts, none of them
    // readable. The first parameter is the one you chose the axis for; a `+2`
    // says the others came with it, and the file beside it in `set.json` still
    // holds all of them exactly.
    const mine = own ? (cells[0].means || []).filter((m) => m.note < 0) : [];
    const head = mine[0];
    // Letters, digits and hyphens only: anything else comes back as a space in
    // the filename, and `decay-0 2.wav` reads as a mistake rather than as a
    // note. What else moved along this axis is in `set.json` and in the card's
    // own index, which are the places that can hold it.
    const label = head
      ? `${head.name}-${Math.round(head.at * 100)}`.replace(/[^A-Za-z0-9-]/g, "")
      : `layer-${r + 1}`;
    layers.push({
      set,
      files: cells.map((c) => c.file),
      name: label.slice(0, 20),
      slotSecs: Math.ceil(longest * 100) / 100,
      velocity: Math.round(((r + 1) / rows) * 127),
      // **What each slot of this join sounds.** Only when every cell knows —
      // a half-filled array would be worse than none, since a consumer
      // indexing by slot has no way to tell a missing entry from an empty
      // chord. Absent for a swept set, whose slots are parameter values and
      // whose pitches, if any, are in `means`.
      slotNotes: cells.every((c) => c.notes && c.notes.length)
        ? cells.map((c) => c.notes.slice())
        : undefined,
    });
  }
  // Distinct, because the name is most of the filename and two layers sharing
  // one would be a silent overwrite.
  const seen = new Set();
  for (let i = 0; i < layers.length; i++) {
    let nm = layers[i].name;
    if (seen.has(nm)) nm = `${nm.slice(0, 16)}-${i + 1}`;
    seen.add(nm);
    layers[i].name = nm;
  }
  // The division the module must be set to. `cols` is how many pieces each
  // layer holds; SLICER offers only the eight, so a layer of six sits in eight
  // with two silent — which is how a smaller set adopts a bank's division
  // rather than being refused over silence.
  const slots = SLICE_DIVISIONS.find((x) => x >= cols) || 0;
  // `regrouped` only where there WAS a grouping to depart from.
  return { layers, slots, regrouped: swept > 0 && !own };
}

const SLICE_DIVISIONS = [8, 12, 16, 24, 32, 48, 64, 128];

// Seconds of a WAV, from its header alone. Enough to size a slot, and it does
// not read the audio to do it.
// The header, as facts rather than as a duration. `wavSecs` is this with
// everything but the length thrown away; a reel has to be checked against
// three of the other fields, so they are kept.
function wavFacts(file) {
  try {
    const fd = fs.openSync(file, "r");
    const head = Buffer.alloc(4096);
    const n = fs.readSync(fd, head, 0, 4096, 0);
    fs.closeSync(fd);
    if (head.slice(0, 4).toString() !== "RIFF") return null;
    let off = 12, rate = 0, ch = 0, bits = 0, bytes = 0, tag = 0;
    while (off + 8 <= n) {
      const id = head.slice(off, off + 4).toString();
      const size = head.readUInt32LE(off + 4);
      if (id === "fmt ") {
        tag = head.readUInt16LE(off + 8);
        ch = head.readUInt16LE(off + 10);
        rate = head.readUInt32LE(off + 12);
        bits = head.readUInt16LE(off + 22);
      } else if (id === "data") { bytes = size; break; }
      off += 8 + size + (size & 1);
    }
    if (!rate || !ch || !bits || !bytes) return null;
    return { rate, ch, bits, tag, secs: bytes / (rate * ch * (bits / 8)) };
  } catch { return null; }
}

function wavSecs(file) {
  try {
    const fd = fs.openSync(file, "r");
    const head = Buffer.alloc(4096);
    const n = fs.readSync(fd, head, 0, 4096, 0);
    fs.closeSync(fd);
    if (head.slice(0, 4).toString() !== "RIFF") return null;
    let off = 12, rate = 0, ch = 0, bits = 0, bytes = 0;
    while (off + 8 <= n) {
      const id = head.slice(off, off + 4).toString();
      const size = head.readUInt32LE(off + 4);
      if (id === "fmt ") {
        ch = head.readUInt16LE(off + 10);
        rate = head.readUInt32LE(off + 12);
        bits = head.readUInt16LE(off + 22);
      } else if (id === "data") { bytes = size; break; }
      off += 8 + size + (size & 1);
    }
    if (!rate || !ch || !bits || !bytes) return null;
    return bytes / (rate * ch * (bits / 8));
  } catch { return null; }
}

// **A set already on disk, onto a voice.** No take, no cut, no measuring.
//
// The other half of the second encoding. SuperDirt needs no projection at all
// — a set as stored IS a bank — so the Rample projection had to become
// something that acts on a SET rather than on a take, or "the same set reaches
// both" would have meant "the same take was cut twice".
//
// Everything the card needs about the shape is in `set.json`, which is exactly
// what it is for.
function placeStoredSet(body) {
  const set = safe(body.set || "");
  const dir = path.join(SAMPLES, set);
  if (!set || !fs.existsSync(dir)) return { ok: false, output: `no set called ${set || "(none)"}` };

  const got = storedSet(set);
  if (!got.ok) {
    return { ok: false, output:
      `${set} has no description, so nothing here knows whether it is sliced, ` +
      `stereo, or into how many. Cut it again from its take.` };
  }
  const d = got.set;
  const files = fs.readdirSync(dir).filter((f) => f.toLowerCase().endsWith(".wav"));
  if (!files.length) return { ok: false, output: `${set} holds no audio` };

  // **Sliced or stacked is a PLACEMENT decision, not a property of the cut.**
  //
  // The audio on disk is the same either way — twelve files — and what changes
  // is whether the manifest concatenates them into one file the start point
  // addresses, or lists them as twelve layers the layer CV addresses. So a set
  // can be tried both ways without going back to its take, which is the whole
  // reason to ask: twelve stereo layers occupy a voice pair and a whole bank's
  // worth of a kit, and one sliced file occupies the same pair with eleven
  // more kits left over.
  //
  // `set.json`'s own `sliced` stays the default, so nothing that worked before
  // changes; naming it here overrides for this placement only.
  const askSliced = body.sliced == null ? null : !!body.sliced;
  // **The arrangement, asked for.** `layers` is how many alternatives the
  // module picks between; the slices follow from it, since each layer holds
  // what is left. One layer is "one sliced file"; as many layers as there are
  // samples is "plain layers" and has no slices at all.
  const askLayers = Number(body.layers) || 0;
  const SLICES = [8, 12, 16, 24, 32, 48, 64, 128];
  const spans = (d.samples || []).map((x) => Number(x.end) - Number(x.start)).filter((n) => n > 0);
  const ownSlots = SLICES.find((n) => n >= (spans.length || files.length)) || 0;
  const ownSlotSecs = spans.length ? Math.max(...spans) : 0;

  // A grid holds its own shape: layers from the outer axis, slices from the
  // inner. `set.json` says so and nothing else has to be told.
  // Plain layers is the one arrangement that is not a grid: every sample its
  // own layer, and no division at all. Asking for it is asking for no grid.
  const plainLayers = askLayers > 0 && askLayers === (d.samples || files).length;

  // **Across more than one voice.**
  //
  // The module holds twelve layers a voice and four voices — two, for stereo,
  // since a stereo sample claims the next one. A set larger than twelve has no
  // single-voice answer, so it spreads: one kit, one bank, a run of the set on
  // each voice, plain layers throughout.
  //
  // Each voice is written by its own `placeOnCard`, because a voice is what
  // that function places and a kit slot is what it writes. They share the kit,
  // so what comes back is one kit with two stacks in it.
  const askVoices = Math.max(0, Number(body.voices) || 0);
  if (askVoices > 1) {
    const sm = d.samples || [];
    if (!sm.length) {
      return { ok: false, output: `${set} has no described samples to spread` };
    }
    const per = splitOver(askVoices, sm.length);
    const firstVoice = Math.min(4, Math.max(1, Number(body.voice) || 1));
    const seats = voicesFrom(firstVoice, askVoices, !!d.stereo);
    const last = seats[seats.length - 1] + (d.stereo ? 1 : 0);
    if (last > 4) {
      return { ok: false, output:
        `${set} wants ${askVoices}${d.stereo ? " stereo" : ""} voices from voice `
        + `${firstVoice}, which runs past voice 4. Start it at voice 1.` };
    }
    let at = 0, wrote = [];
    for (let i = 0; i < seats.length; i++) {
      const layers = stackOf(set, dir, sm, at, per[i]);
      if (!layers) return { ok: false, output:
        `could not measure ${set}'s samples, so they cannot be laid out` };
      const longest = Math.max(...layers.map((l) => l.slotSecs));
      const one = placeOnCard({
        set, grid: { layers, slots: 0 },
        bank: body.bank, letter: body.letter, kit: body.kit, voice: seats[i],
        append: false, layerMode: body.layerMode, kind: d.kind,
        shape: { kind: d.kind || "", stereo: !!d.stereo, sliced: false,
                 slots: 0, slotSecs: longest },
      });
      // A refusal part-way leaves the earlier voices written. Said plainly:
      // the card is a real thing and half of an arrangement is on it.
      if (!one.ok) {
        return { ok: false, output: one.output
          + (wrote.length ? ` — voice ${wrote.join(" and ")} ${wrote.length > 1 ? "were" : "was"} already written` : "") };
      }
      wrote.push(seats[i]);
      at += per[i];
    }
    const even = per.every((x) => x === per[0]);
    return {
      ok: true,
      output: `${set} (${sm.length} samples) across ${wrote.length}`
        + `${d.stereo ? " stereo" : ""} voices — `
        + (even ? `${per[0]} layers each on voice ${wrote.join(" and ")}`
                : per.map((x, i) => `${x} on voice ${wrote[i]}`).join(", ")),
      card: readCard(),
      sets: sets(),
    };
  }

  const grid = plainLayers ? null : gridLayers(set, d, dir, askLayers || undefined);
  const placed = placeOnCard({
    set, grid,
    bank: body.bank, letter: body.letter, kit: body.kit, voice: body.voice,
    append: body.append, layerMode: body.layerMode, kind: d.kind,
    shape: grid
      ? { kind: d.kind || "", stereo: !!d.stereo, sliced: true,
          slots: grid.slots, slotSecs: Math.max(...grid.layers.map((l) => l.slotSecs)) }
      : plainLayers
        ? { kind: d.kind || "", stereo: !!d.stereo, sliced: false, slots: 0, slotSecs: 0 }
      : askSliced === null
        ? { kind: d.kind || "",
            stereo: !!d.stereo,
            sliced: !!d.sliced,
            slots: d.slots || 0,
            slotSecs: d.slotSecs || 0,
          }
        : { kind: d.kind || "",
            stereo: !!d.stereo,
            sliced: askSliced,
            slots: askSliced ? ownSlots : 0,
            slotSecs: askSliced ? ownSlotSecs : 0,
          },
  });
  if (!placed.ok) return placed;
  return {
    ok: true,
    output: grid
      // **The division it SETTLED on, not the one it proposed.** `placeOnCard`
      // already returns that for exactly this reason — a set smaller than its
      // bank's division adopts the bank's — and this said the proposal
      // anyway: placing a 7-sample set into a bank cut into 12 reported "one
      // file of 8 slices" while writing 12. The reply is the only account
      // anyone gets of what happened, so it has to be an account of what
      // happened.
      ? `${set} on voice ${Math.min(4, Math.max(1, Number(body.voice) || 1))} — `
          + (grid.layers.length === 1
              ? `one file of ${placed.slots || grid.slots} slices`
              : `${grid.layers.length} layers of ${placed.slots || grid.slots} slices`)
          + (grid.regrouped ? ", regrouped — the layers carry positions, not values" : "")
      : askSliced
        ? `${set} on voice ${Math.min(4, Math.max(1, Number(body.voice) || 1))} — `
            + `one file of ${placed.slots || ownSlots} slices, `
            + `${ownSlotSecs.toFixed(2)}s each. SLICER ${placed.slots || ownSlots}.`
        : `${set} (${files.length} samples) on voice ${Math.min(4, Math.max(1, Number(body.voice) || 1))}`,
    card: readCard(),
    sets: sets(),
  };
}

// Cut the kept regions into a set, and put that set on a voice.
async function addToCard(body) {
  const take = safe(body.take || "");
  const dir = path.join(TAKES, take);
  if (!take || !fs.existsSync(dir)) return { ok: false, output: `no take called ${take || "(none)"}` };
  const wav = firstWav(dir);
  if (!wav) return { ok: false, output: `${take} holds no audio` };

  const set = safe(body.set || take);
  // Default true: every caller before SuperDirt meant "and put it on a voice".
  const place = body.place !== false;
  const regions = Array.isArray(body.regions) ? body.regions : [];
  if (!regions.length) return { ok: false, output: "nothing kept, so there is nothing to send" };

  fs.mkdirSync(SHOP, { recursive: true });
  const rjson = path.join(SHOP, ".regions.json");
  fs.writeFileSync(rjson, JSON.stringify(regions));

  // **A phrase is one file with slices, never a stack of layers.**
  //
  // The module plays twelve layers and silently drops the rest, so a bar cut
  // into sixteen cannot be sixteen layers — and layers are picked by the layer
  // selector, which cannot be sequenced per note. Joined, every piece sits
  // under the start point `CC(voice x 10 + 4)` and can be triggered in any
  // order, which is the whole reason to slice a phrase.
  // **Cut writes pieces; the manifest joins them.**
  //
  // It could join here — `cut --join` does — but a pre-joined file is a file,
  // and a file cannot say which velocity it stands for or which note its first
  // slot is. Left as pieces and joined by `kit build`, every layer carries that
  // with it, which is the difference between a card the module can play and an
  // instrument something can play from.
  const sliced = !!body.join;
  const args = ["cut", wav, "--regions", rjson, "--out", path.join(SAMPLES, set),
                "--name", set, "--module", "rample", "--overwrite"];
  // **A bars take is a loop, and only the recording knows it.**
  //
  // It was armed on a bar count and the daemon closed it itself at exactly
  // that length, so the file is one cycle — which means the tail its last
  // slice is missing is the same material as the head it started with. Said
  // here rather than guessed in `cut`, because for every other kind the head
  // is a pre-roll and joining it to the end would splice two unrelated
  // moments together.
  if (sliced && body.kind === "bars") args.push("--cyclic");
  args.push(body.stereo ? "--stereo" : "--mono");
  const cut = await run(args);
  if (!cut.ok) return cut;
  // The division `cut` settled on, straight from its own report rather than
  // recomputed here — SLICER is global on the module and the card cannot carry
  // it, so it has to reach the datasheet as a written instruction.
  // The geometry of a sliced voice, from the regions we just cut: the slot is
  // the longest piece and the division is the next one SLICER offers. Both are
  // needed by the manifest, and the division has to reach the datasheet as an
  // instruction because SLICER is global and no card can carry it.
  const SLICES = [8, 12, 16, 24, 32, 48, 64, 128];
  const slotSecs = sliced
    ? Math.max(...regions.map((r) => Number(r.end) - Number(r.start)))
    : 0;
  const slots = sliced ? SLICES.find((n) => n >= regions.length) || 0 : 0;
  if (sliced && !slots) {
    return { ok: false, output:
      `${regions.length} pieces, and the biggest division SLICER offers is 128. ` +
      `Keep fewer, or put them on more than one voice.` };
  }

  // **The description, written with the audio and into the same directory.**
  //
  // Here rather than in a second call from the page, so that a set cannot
  // exist without it: an interruption between "cut" and "describe" would
  // leave exactly the folder of anonymous WAVs this is meant to abolish.
  // **A bars take is a tape, and only now can anyone say at what tempo.**
  // Written beside the take rather than into the set, because the tape is a
  // projection of the TAKE (triggerfish audio/project-tape.py reads it): the
  // set is one way to cut it, the tape another, and both hang off the take.
  if (body.tape && body.kind === "bars") {
    try {
      const tdir = path.join(TAKES, take);
      const tj = JSON.parse(fs.readFileSync(path.join(tdir, "take.json"), "utf8"));
      fs.writeFileSync(path.join(tdir, "tape.json"), JSON.stringify({
        version: 1, bpm: Number(body.tape.bpm), bpmFrom: "link",
        beats: Number(body.tape.beats) || 4, bars: Number(body.tape.bars) || 1,
        swing: 0.5, secs: Number(tj.loopSecs) || null,
      }, null, 1));
    } catch (e) {
      console.error(`tape.json for ${take}: ${e.message}`);
    }
  }

  const described = writeSet(path.join(SAMPLES, set), {
    name: set,
    take,
    kind: body.kind,
    stereo: !!body.stereo,
    sliced, slots, slotSecs,
    spec: body.spec ?? null,
    listened: body.listened ?? null,
    // Declared in the sentence before the take. `writeSet` keeps whatever is
    // already on disk when this says nothing.
    centre: body.centre ?? null,
    schedule: body.schedule ?? [],
    samples: body.samples ?? [],
  });

  // **Cutting a set and placing it on a card are two acts.**
  //
  // They were one until SuperDirt arrived, because until then every set had
  // exactly one destination and the fusion cost nothing. SuperDirt has no
  // voices, no kits and no banks to be placed in — the set as stored IS the
  // bank — so a set has to be able to exist without a place on a card. Which
  // was always true and had simply never been asked.
  if (!place) {
    return {
      ok: true,
      output: described ? `${cut.output}\n${described}` : cut.output,
      card: readCard(),
      sets: sets(),
    };
  }

  const placed = placeOnCard({
    set,
    bank: body.bank, letter: body.letter, kit: body.kit, voice: body.voice,
    append: body.append, layerMode: body.layerMode, kind: body.kind,
    shape: { kind: body.kind || "", stereo: !!body.stereo, sliced, slots, slotSecs },
  });
  if (!placed.ok) return placed;

  return {
    ok: true,
    output: described ? `${cut.output}\n${described}` : cut.output,
    card,
    sets: sets(),
  };
}

// **Where the detector thinks things begin, over a take the daemon just wrote.**
//
// Quadrat records one take with as many hits in it as you felt like
// playing, and then has to show you what it caught — because a capture you
// cannot see is a capture you have to trust, and the first two attempts at
// this proved how badly that goes. `msm onset --json` proposes the divisions;
// the page draws them over the waveform and a person keeps the ones they meant.
// **A take has had two shapes**, and both are on disk. `exl` writes
// `loop-<n>/layer-<nn>.wav`; the older `w` wrote the layers straight into the
// take. Looking only in the subdirectories found nothing in a flat take and
// said "holds no audio", which is true of the place it looked and false of
// the take. Search both, subdirectories first, and take the first file in
// order — for a Quadrat capture that is the only file.
// ---------------------------------------------------------------------------
// CV, for the sweep. OSC to es9-daemon, which holds the ES-9 open.
//
// The browser cannot open a UDP socket, so this is the seam — and it is the
// only place the page can reach a voltage. Hand-rolled OSC because the whole
// encoding is three rules (pad every string and blob to four bytes, big-endian
// throughout, a comma-led type tag) and a dependency for that would be the
// tail wagging the dog.
//
// **Nothing here can tell you the module moved.** UDP is fire-and-forget, and
// es9-daemon does not answer. `ok` means the datagram left this process. The
// confirmation of a sweep is the audio it produced: twelve tiles that differ.
const ES9 = (process.env.ES9_DAEMON_ADDR || "127.0.0.1:57130").split(":");
const ES9_HOST = ES9[0] || "127.0.0.1";
const ES9_PORT = Number(ES9[1] || 57130);

// N.B. `/cv` is the DIRECT bus path and, unlike `/tidal/cv`, es9-daemon does
// NOT apply its SAFETY_SCALE to it — 1.0 is the ES-9's full output. Clamped to
// ±1 here so a bad number is a quiet limit rather than a loud surprise, but the
// range still belongs to whoever sets it.
const oscStr = (s) => {
  const b = Buffer.from(String(s) + "\0", "ascii");
  return Buffer.concat([b, Buffer.alloc((4 - (b.length % 4)) % 4)]);
};

const oscMsg = (addr, args) => {
  const parts = [oscStr(addr), oscStr("," + args.map((a) => a.t).join(""))];
  for (const a of args) {
    const b = Buffer.alloc(4);
    if (a.t === "i") b.writeInt32BE(a.v | 0, 0);
    else b.writeFloatBE(a.v, 0);
    parts.push(b);
  }
  return Buffer.concat(parts);
};

const bus = (n) => Math.max(0, Math.min(15, Number(n) | 0));
const level = (n) => Math.max(-1, Math.min(1, Number(n) || 0));

let sock = null;
function osc(msgs) {
  if (!sock) {
    sock = dgram.createSocket("udp4");
    sock.on("error", () => {});
    sock.unref();
  }
  for (const m of msgs) sock.send(m, ES9_PORT, ES9_HOST);
}

// **The ES-5's own gates and the ESX-8CV's eight channels.**
//
// Both ride the same Silent Way lane on `ES5_L_BUS` (bus 4) and es9-daemon
// auto-enables the encoding on first use — so the only cost of reaching them
// is that bus 4 stops being raw CV. Buses 8-15, the ES-9's panel jacks, are
// untouched. Eight more CVs and eight more gates for one expander bus.
//
// **The ESX is 12-bit** where the panel jacks are the audio DAC's full
// resolution: `val * 2048`, so about 4.9 mV a step over +/-10 V. Ample for a
// morph; coarse for a V/oct, where it is about a sixteenth of a semitone.
const slot = (n) => Math.max(0, Math.min(7, Number(n) | 0));

// **What the rig's dashboard cannot learn from Bosun.** Bosun knows whether a
// daemon's process runs. It does not know whether the daemon answers on its
// control socket, whether es9-daemon's audio stream is reaching the ES-9, or
// whether the looper's latency figure was measured with the audio programs
// that are running now. A page cannot open a socket or list processes, so it
// asks here. (DeepStar's `/doctor` answered these until it was retired,
// 2026-11-14.)
//
// Each check is { name, status, detail }: status is `ok`, `down` (it is
// wrong) or `unknown` (it could not be asked). The names are fixed, because
// the dashboard looks them up: `es9-daemon`, `fh2-daemon`, `ES-9 present`,
// `looper latency`.
function socketSay(file, line) {
  return new Promise((resolve) => {
    let text = "", done = false;
    const finish = (answer) => { if (!done) { done = true; c.destroy(); resolve(answer); } };
    const c = net.createConnection(file, () => c.write(line + "\n"));
    c.on("data", (d) => { text += d; if (text.includes("\n")) finish(text.trim()); });
    c.on("end", () => finish(text.trim() || null));
    c.on("error", () => finish(null));
    c.setTimeout(800, () => finish(null));
  });
}

// The latency judgement lives with the looper (itajara/daemon/scripts), beside
// us by the same sibling-repo convention as ITAJARA above.
const latencyModule = import(path.resolve(path.dirname(ITAJARA), "../../scripts/latency.mjs")).catch(() => null);
// The check of the device the engine has open, against what the engine says
// it is using: a record the engine ignored is not a calibration.
const latencyCheck = latencyModule.then((m) => (m ? async () => m.check(undefined, await m.engineNow()) : null));

// ---------------------------------------------------------------------------
// Latency: every audio device, what is on record for each, and measuring one
// ---------------------------------------------------------------------------
//
// The Calibration page's latency tab. Nothing here names an interface: the
// devices are whatever the system offers (`itajara devices --json`), the
// engine says which one it has open, and a record belongs to the device it
// was measured on.
//
// One measurement at a time, held here so that a page reloaded half way
// through finds it again. It takes about half a minute and clicks on the
// chosen output.
let latencyRun = null;

async function latencyState() {
  const m = await latencyModule;
  if (!m) return { ok: false, error: "the latency script is not beside the looper (itajara/daemon/scripts/latency.mjs)" };
  const engine = await m.engineNow();
  let found = [], kept = [], trouble = "";
  try { found = m.devices(ITAJARA); } catch (error) { trouble = `the devices could not be listed: ${error.message}`; }
  try { kept = await m.records(); } catch (error) { trouble = trouble || `the store did not answer, so no record could be read: ${error.message}`; }
  const clientsNow = (() => { try { return m.clientsNow(); } catch { return []; } })();
  const sockets = (device, isInput) =>
    Array.from({ length: isInput ? device.in : device.out }, (_, channel) => m.socket(device, isInput, channel));
  // The interfaces a device is: its members if it is an aggregate, itself if
  // it is not. What a person plugs a cable into.
  const interfaces = (device) =>
    (device.members.length ? device.members : [{ ...device, absent: false, clock: false, resampled: null }]).map((member) => ({
      name: String(member.name).trim(), maker: String(member.maker ?? "").trim(), transport: member.transport ?? "",
      inputs: member.in, outputs: member.out, absent: !!member.absent,
      clock: !!member.clock, resampled: member.resampled === true, alone: !device.members.length,
      reported: (member.reportedIn ?? 0) + (member.reportedOut ?? 0),
    }));
  // A record's path as it was written down when kept, or, for a record older
  // than that, as the channel numbers read against the device as it is now.
  const pathSaid = (l, device) => {
    const path = l.path ?? m.pathOf(l, device);
    const name = (end, isInput) => `${end.interface} ${isInput ? "in" : "out"} ${end.number}`;
    return path ? { out: name(path.out, false), in: name(path.in, true) } : { out: m.socket(device, false, l.out_ch ?? 0).label, in: "" };
  };
  const devices = found.map((device) => ({
    name: device.name, in: device.in, out: device.out, transport: device.transport ?? "",
    engine: engine?.device === device.name,
    interfaces: interfaces(device), outs: sockets(device, false), ins: sockets(device, true),
    // Newest first: the first is the one in force for this device.
    records: kept.filter((l) => String(l.device).toLowerCase() === device.name.toLowerCase()).reverse().map((l) => ({
      hash: l.hash, measuredAt: l.measured_at ?? "", residualSamples: l.residual_samples, residualMs: l.residual_ms,
      slopeBuffers: l.slope_buffers, ...pathSaid(l, device), clients: l.clients ?? [],
      sameClients: m.compare(l.clients ?? [], clientsNow).same,
    })),
  }));
  const run = latencyRun && {
    device: latencyRun.device, out: latencyRun.outLabel, in: latencyRun.inLabel,
    running: latencyRun.running,
    // A click that came back on another input is said in the sockets' names.
    steps: latencyRun.steps.map((step) => ({
      ...step, on: latencyRun.heardOn(step.channel),
      why: Number.isInteger(step.elsewhere) ? `nothing on ${latencyRun.inLabel}; the click came back on ${latencyRun.heardOn(step.elsewhere)}` : step.why,
    })),
    result: latencyRun.result && {
      residualSamples: latencyRun.result.residual_samples, residualMs: latencyRun.result.residual_ms,
      slopeBuffers: latencyRun.result.slope_buffers, sampleRate: latencyRun.result.sample_rate,
    },
    problems: latencyRun.problems, error: latencyRun.error, kept: latencyRun.kept, said: latencyRun.said,
  };
  return {
    ok: true, trouble, clientsNow, devices, run,
    engine: engine && { device: engine.device, samples: engine.samples, from: engine.from },
    check: engine ? (await m.check(undefined, engine)).says : "the looper is not running, so no residual is in force",
  };
}

// `out` and `in` are channels of the device, counted from zero. Without `in`
// every input is listened to and the loudest is taken.
async function latencyMeasure(body) {
  const m = await latencyModule;
  if (!m) return { ok: false, error: "the latency script is not beside the looper" };
  if (latencyRun?.running) return { ok: false, error: `already measuring ${latencyRun.device}` };
  const name = String(body.device ?? ""), out = Number(body.out ?? -1);
  const input = body.in === undefined || body.in === null ? null : Number(body.in);
  let device;
  try { device = m.devices(ITAJARA).find((candidate) => candidate.name === name); } catch (error) { return { ok: false, error: `the devices could not be listed: ${error.message}` }; }
  if (!device) return { ok: false, error: `${name || "that device"} is not here` };
  if (!Number.isInteger(out) || out < 0 || out >= device.out) return { ok: false, error: "choose the output the cable is in" };
  if (input !== null && (!Number.isInteger(input) || input < 0 || input >= device.in)) return { ok: false, error: "that input is not on the device" };
  const run = {
    device: name, out, running: true, steps: [], result: null, problems: [], error: "", kept: "", said: "", stop: () => {},
    outLabel: m.socket(device, false, out).label,
    inLabel: input === null ? "" : m.socket(device, true, input).label,
    heardOn: (channel) => (Number.isInteger(channel) ? m.socket(device, true, channel).label : ""),
  };
  latencyRun = run;
  const live = m.measureLive(ITAJARA, name, out, (step) => run.steps.push(step), input);
  run.stop = live.stop;
  live.record.then(
    // The path is written into the record in words, as the device stood when
    // it was measured: an aggregate rebuilt in another order moves the
    // channel numbers, and the record should still say which sockets it was.
    (record) => { run.result = { ...record, path: m.pathOf(record, device) ?? undefined }; run.problems = m.problems(record); run.running = false; },
    (error) => { run.error = error.message === "stopped" ? "stopped before it finished" : error.message; run.running = false; },
  );
  return { ok: true };
}

async function latencyKeep() {
  const m = await latencyModule;
  const run = latencyRun;
  if (!m || !run?.result) return { ok: false, error: "there is no measurement to keep" };
  if (run.problems.length) return { ok: false, error: `not kept: ${run.problems[0]}` };
  if (run.kept) return { ok: true, hash: run.kept };
  try {
    const hash = await m.keep(run.result);
    const engine = await m.engineNow();
    const forEngine = engine && engine.device.toLowerCase() === String(run.result.device).toLowerCase();
    if (forEngine) m.give(run.result, hash);
    run.kept = hash;
    run.said = forEngine
      ? "Kept, and given to the looper. It takes the figure when it next starts."
      : `Kept. The looper has ${engine ? engine.device : "no device"} open, not ${run.result.device}, so nothing changes for it.`;
    return { ok: true, hash };
  } catch (error) {
    return { ok: false, error: error.message };
  }
}

// ---------------------------------------------------------------------------
// Outputs: a control-voltage output, measured by patching it into an input
// ---------------------------------------------------------------------------
//
// The Calibration page's outputs tab. The outputs are the ones es9-daemon
// drives (the ES-9's eight jacks, the ESX-8CV's eight); the inputs are those
// of whichever device is chosen, read by `itajara levels --json`. The sweep
// and its judgement are `itajara/daemon/scripts/volts.mjs`.
//
// One sweep at a time, held here so a reloaded page finds it. It takes about
// ten seconds and swings the output across its whole range.
const voltsModule = import(path.resolve(path.dirname(ITAJARA), "../../scripts/volts.mjs")).catch(() => null);
const CV_OUTPUTS = [
  ...Array.from({ length: 8 }, (_, index) => ({ family: "es9", number: index + 1, label: `ES-9 out ${index + 1}`, on: "ES-9" })),
  ...Array.from({ length: 8 }, (_, index) => ({ family: "esx", number: index + 1, label: `ESX-8CV out ${index + 1}`, on: "ESX-8CV" })),
];
// ES-9 buses 8 to 15 are panel jacks 1 to 8; ESX slots count from zero.
const sendTo = (output) => async (value) => {
  osc([output.family === "esx"
    ? oscMsg("/esx", [{ t: "i", v: output.number - 1 }, { t: "f", v: level(value) }])
    : oscMsg("/cv", [{ t: "i", v: bus(output.number + 7) }, { t: "f", v: level(value) }])]);
};
let voltsRun = null;

async function voltsState() {
  const m = await latencyModule, v = await voltsModule;
  if (!m || !v) return { ok: false, error: "the scripts are not beside the looper (itajara/daemon/scripts)" };
  const engine = await m.engineNow();
  let found = [], kept = [], trouble = "";
  try { found = m.devices(ITAJARA); } catch (error) { trouble = `the devices could not be listed: ${error.message}`; }
  try { kept = await v.records(); } catch (error) { trouble = trouble || `the store did not answer, so no record could be read: ${error.message}`; }
  const es9 = await socketSay(path.join(os.homedir(), ".es9", "control.sock"), "status").catch(() => null);
  const devices = found.filter((device) => device.in > 0).map((device) => ({
    name: device.name, transport: device.transport ?? "", engine: engine?.device === device.name,
    ins: Array.from({ length: device.in }, (_, channel) => m.socket(device, true, channel)),
  }));
  // Newest first, so the first of an output is the one that stands.
  const records = kept.reverse().map((record) => ({
    hash: record.hash, measuredAt: record.measured_at ?? "", out: record.output?.label ?? "", in: record.input?.label ?? "",
    gain: record.gain, offsetVolts: record.offset_volts, worstVolts: record.worst_volts,
  }));
  const run = voltsRun && {
    out: voltsRun.output.label, in: voltsRun.inLabel(), running: voltsRun.running,
    steps: voltsRun.steps.map((step) => ({
      askedVolts: step.sent * v.VOLTS_PER_LEVEL, measuredVolts: step.measured * v.VOLTS_PER_LEVEL,
      spreadVolts: step.spread * v.VOLTS_PER_LEVEL, clipped: step.clipped,
      // How far the step sits from the fitted line, once there is one.
      offVolts: voltsRun.result ? step.measured * v.VOLTS_PER_LEVEL - (voltsRun.result.gain * step.sent * v.VOLTS_PER_LEVEL + voltsRun.result.offset_volts) : 0,
    })),
    result: voltsRun.result && { gain: voltsRun.result.gain, offsetVolts: voltsRun.result.offset_volts, worstVolts: voltsRun.result.worst_volts, restVolts: voltsRun.result.rest_volts },
    problems: voltsRun.problems, error: voltsRun.error, kept: voltsRun.kept,
  };
  return {
    ok: true, trouble, devices, records, run,
    outputs: CV_OUTPUTS.map(({ family, number, label, on }) => ({ family, number, label, on })),
    sender: es9 === null ? "es9-daemon does not answer, so no voltage can be sent" : es9.startsWith("OK live") ? "" : `es9-daemon says: ${es9}`,
  };
}

// `{ family, number, device, in? }`: `in` is a channel of the device from
// zero; without it the input is whichever moves when the output does.
async function voltsMeasure(body) {
  const m = await latencyModule, v = await voltsModule;
  if (!m || !v) return { ok: false, error: "the scripts are not beside the looper" };
  if (voltsRun?.running) return { ok: false, error: `already measuring ${voltsRun.output.label}` };
  const output = CV_OUTPUTS.find((one) => one.family === body.family && one.number === Number(body.number));
  if (!output) return { ok: false, error: "choose the output the cable is in" };
  const input = body.in === undefined || body.in === null ? null : Number(body.in);
  let device;
  try { device = m.devices(ITAJARA).find((candidate) => candidate.name === String(body.device ?? "")); } catch (error) { return { ok: false, error: `the devices could not be listed: ${error.message}` }; }
  if (!device) return { ok: false, error: `${body.device || "that device"} is not here` };
  if (input !== null && (!Number.isInteger(input) || input < 0 || input >= device.in)) return { ok: false, error: "that input is not on the device" };
  const named = (channel) => m.socket(device, true, channel);
  const run = {
    output, running: true, stopping: false, steps: [], result: null, problems: [], error: "", kept: "",
    chosen: input, inLabel: () => (run.result ? named(run.result.in_ch).label : input === null ? "" : named(input).label),
  };
  voltsRun = run;
  const meter = v.meter(ITAJARA, device.name);
  v.sweep({ send: sendTo(output), read: meter.read, input, onStep: (step) => run.steps.push(step), stopped: () => run.stopping }).then(
    (found) => {
      const { interface: on, number, own } = named(found.in_ch);
      run.result = { ...found, kind: v.KIND, output: { family: output.family, number: output.number, label: output.label },
        input: { interface: on, number, own, label: named(found.in_ch).label }, through: device.name,
        measured_at: new Date().toISOString().replace(/\.\d+Z$/, "Z"), measured_by: "quadrat outputs" };
      run.problems = v.problems(run.result);
    },
    (error) => {
      run.error = Number.isInteger(error.elsewhere)
        ? `nothing moved on ${named(input).label}; the voltage arrived on ${named(error.elsewhere).label}`
        : error.message;
    },
  ).finally(() => { run.running = false; meter.stop(); });
  return { ok: true };
}

async function voltsKeep() {
  const v = await voltsModule;
  const run = voltsRun;
  if (!v || !run?.result) return { ok: false, error: "there is no measurement to keep" };
  if (run.problems.length) return { ok: false, error: `not kept: ${run.problems[0]}` };
  if (run.kept) return { ok: true, hash: run.kept };
  try {
    run.kept = await v.keep(run.result);
    return { ok: true, hash: run.kept };
  } catch (error) {
    return { ok: false, error: error.message };
  }
}

// Stop the looper and start it again, through Bosun, which owns it. Its loops
// go: the page says so on the button.
async function restartLooper() {
  const bosun = process.env.BOSUN_SERVE || "http://127.0.0.1:3997";
  try {
    await fetch(`${bosun}/control/stop?port=3028`, { method: "POST", signal: AbortSignal.timeout(8000) });
    const started = await (await fetch(`${bosun}/control/spawn?port=3028`, { method: "POST", signal: AbortSignal.timeout(15000) })).json();
    return started.up ? { ok: true } : { ok: false, error: started.detail || "Bosun did not start the looper" };
  } catch (error) {
    return { ok: false, error: `Bosun (${bosun}) did not answer: ${error.message}` };
  }
}

async function rigChecks() {
  const es9 = path.join(os.homedir(), ".es9", "control.sock");
  const fh2 = path.join(os.homedir(), ".fh2", "control.sock");
  const [es9Ping, es9Status, fh2Ping, latency] = await Promise.all([
    socketSay(es9, "ping"), socketSay(es9, "status"), socketSay(fh2, "ping"),
    latencyCheck.then((check) => (check ? check() : null)).catch(() => null),
  ]);
  const answers = (name, said) => ({
    name, status: said?.startsWith("OK") ? "ok" : "down",
    detail: said ?? "its control socket does not answer",
  });
  // es9-daemon's own word: `OK live device ES-9 …` while its stream runs, and
  // `OK lost …` while it looks for the interface. It reopens by itself.
  const present = es9Status === null
    ? { name: "ES-9 present", status: "unknown", detail: "es9-daemon does not answer, so nothing can say" }
    : { name: "ES-9 present", status: es9Status.startsWith("OK live") ? "ok" : "down", detail: es9Status };
  const looper = latency === null
    ? { name: "looper latency", status: "unknown", detail: "the latency check could not be run" }
    : { name: "looper latency", status: latency.ok ? "ok" : latency.measured === undefined ? "unknown" : "down", detail: latency.says };
  return { ok: true, checks: [answers("es9-daemon", es9Ping), answers("fh2-daemon", fh2Ping), present, looper] };
}

function cv(body) {
  const msgs = [];
  const said = [];
  for (const s of body?.set ?? []) {
    msgs.push(oscMsg("/cv", [{ t: "i", v: bus(s.bus) }, { t: "f", v: level(s.level) }]));
    said.push(`${bus(s.bus)}=${level(s.level).toFixed(3)}`);
  }
  for (const e of body?.esx ?? []) {
    msgs.push(oscMsg("/esx", [{ t: "i", v: slot(e.slot) }, { t: "f", v: level(e.level) }]));
    said.push(`esx${slot(e.slot)}=${level(e.level).toFixed(3)}`);
  }
  const p = body?.pulse;
  if (p) {
    const ms = Math.max(1, Math.min(10000, Number(p.ms) || 10));
    msgs.push(oscMsg("/cv/trig", [
      { t: "i", v: bus(p.bus) },
      { t: "f", v: level(p.level) },
      { t: "f", v: ms },
    ]));
    said.push(`trig ${bus(p.bus)}=${level(p.level).toFixed(3)} for ${ms}ms`);
  }
  // **A gate placed on the daemon's clock, not on the page's.**
  //
  // `/cv/trig` fires when the message lands, so every millisecond the browser
  // is late goes straight into the audio. `/cv/trig/at` carries a delay and the
  // daemon applies the gate in its audio callback at `current_frame() + delay`
  // — the same frame counter the capture is written from. So the page says
  // WHEN instead of NOW, and can subtract its own lateness from the delay it
  // asks for: waking 200 ms late costs nothing if it asks for 200 ms less.
  //
  // Measured 2026-09-11. Twelve gates paced from the browser carried a 120 ms
  // step at the sixth, in the same place at 3000 ms and at 5000 ms spacing; the
  // identical sequence paced from node, through these same endpoints and buses,
  // carried none — twice, to 9 and 17 ms over 36 s. The page was the only
  // difference. See docs/kb/research/quadrat-slice-drift.md.
  const pa = body?.pulseAt;
  if (pa) {
    const ms = Math.max(1, Math.min(10000, Number(pa.ms) || 10));
    const delayMs = Math.max(0, Math.min(60000, Number(pa.delayMs) || 0));
    msgs.push(oscMsg("/cv/trig/at", [
      { t: "i", v: bus(pa.bus) },
      { t: "f", v: level(pa.level) },
      { t: "f", v: ms },
      { t: "f", v: delayMs },
    ]));
    said.push(`trig ${bus(pa.bus)}=${level(pa.level).toFixed(3)} for ${ms}ms at +${delayMs.toFixed(0)}ms`);
  }
  // **An ES-5 gate has no duration of its own**, so a pulse is on, wait, off —
  // and the waiting happens HERE rather than in the browser, because two HTTP
  // round trips with the hold between them would put the page's latency inside
  // the gate. It is fire-and-forget either way; see the note above `cv`.
  const g = body?.es5pulse;
  if (g) {
    const bit = slot(g.bit);
    const ms = Math.max(1, Math.min(10000, Number(g.ms) || 10));
    msgs.push(oscMsg("/esx5gate", [{ t: "i", v: bit }, { t: "i", v: 1 }]));
    said.push(`es5 gate ${bit} for ${ms}ms`);
    setTimeout(() => {
      try { osc([oscMsg("/esx5gate", [{ t: "i", v: bit }, { t: "i", v: 0 }])]); } catch {}
    }, ms);
  }
  if (!msgs.length) return { ok: false, output: "nothing to send" };
  try {
    osc(msgs);
  } catch (e) {
    return { ok: false, output: String(e.message ?? e) };
  }
  return { ok: true, output: `sent ${said.join(", ")} to ${ES9_HOST}:${ES9_PORT}` };
}

function firstWav(dir) {
  const inSubdirs = fs.readdirSync(dir, { withFileTypes: true })
    .filter((e) => e.isDirectory() && /^loop-\d+$/.test(e.name))
    .sort((a, b) => a.name.localeCompare(b.name))
    .flatMap((e) =>
      fs.readdirSync(path.join(dir, e.name))
        .filter((f) => f.toLowerCase().endsWith(".wav"))
        .sort()
        .map((f) => path.join(dir, e.name, f)));
  if (inSubdirs.length) return inSubdirs[0];
  const flat = fs.readdirSync(dir)
    .filter((f) => f.toLowerCase().endsWith(".wav"))
    .sort();
  return flat.length ? path.join(dir, flat[0]) : null;
}

function onsets(body) {
  const take = safe(body.take || "");
  const dir = path.join(TAKES, take);
  if (!take || !fs.existsSync(dir)) {
    return Promise.resolve({ ok: false, output: `no take called ${take || "(none)"}` });
  }
  // The take Quadrat writes has one capture in it. Find the
  // first audio file rather than assuming a name: the daemon numbers loops by
  // which one recorded, and the scratch loop is the last one.
  const wav = firstWav(dir);
  if (!wav) return Promise.resolve({ ok: false, output: `${take} holds no audio` });

  // **The schedule divides, where there is one.**
  //
  // A swept run knows every trigger time, so it hands the boundaries over and
  // `msm` measures them instead of looking for them. Same JSON back either
  // way, so the page draws one thing and neither it nor the card path needs
  // to know which happened. Detection stays for takes played by hand, which
  // is every take nothing scheduled.
  const declared = Array.isArray(body.regions) ? body.regions : null;
  if (declared && declared.length) {
    const clean = declared
      .map((r) => ({ start: Number(r.start), end: Number(r.end) }))
      .filter((r) => isFinite(r.start) && isFinite(r.end) && r.end > r.start);
    if (!clean.length) {
      return Promise.resolve({ ok: false, output: "the schedule named no regions with anything in them" });
    }
    // **Pitch, only where it is asked for.** A calibration sweep wants the
    // pitch of each step, read several times so a median can survive one wild
    // reading; no other run mentions pitch. `pitch` is how many readings.
    const readings = Math.floor(Number(body.pitch));
    const pitch = readings >= 1 && readings <= 9 ? ["--pitch", String(readings)] : [];
    return msmJson(["onset", wav, "--json", "--regions", "-", ...pitch], JSON.stringify(clean));
  }

  const args = ["onset", wav, "--as", String(body.as || "hits").replace(/[^a-z]/g, ""), "--json"];
  // **How close two sounds can be and still be two.**
  //
  // The knob that does not discriminate by loudness, which matters because a
  // velocity stack is played softest first: culling by level takes the quiet
  // end, and the quiet end is the reason the stack exists. Bounded here so a
  // slider cannot ask for something meaningless.
  if (body.minGap != null && isFinite(Number(body.minGap))) {
    args.push("--min-gap", String(Math.min(2000, Math.max(5, Number(body.minGap)))));
  }
  // **Which question to ask of the audio.**
  //
  // Not a refinement of one algorithm — a different one. Attacks finds where
  // the signal changes fastest, which is exactly right for anything struck and
  // meaningless for a pad that swells over two seconds. Gaps finds where the
  // envelope comes back down, which is how six pad chords separate. The page
  // offers both by name because no setting of either becomes the other.
  if (body.by) args.push("--by", String(body.by).replace(/[^a-z0-9:]/g, ""));
  if (body.gapDepth != null && isFinite(Number(body.gapDepth))) {
    args.push("--gap-depth", String(Math.min(40, Math.max(4, Number(body.gapDepth)))));
  }
  return msmJson(args, null);
}

// Run msm and expect one JSON object on stdout. `stdin` is written and the
// pipe closed where it is given — which is how a schedule reaches `--regions -`
// without a temporary file for something that exists for one call.
function msmJson(args, stdin) {
  return new Promise((resolve) => {
    let out = "", err = "";
    let child;
    try {
      child = spawn(MSM, args);
    } catch (e) {
      return resolve({ ok: false, output: `could not start ${MSM}: ${e.message}` });
    }
    child.stdout.on("data", (c) => (out += c));
    child.stderr.on("data", (c) => (err += c));
    child.on("error", (e) => resolve({ ok: false, output: e.message }));
    if (stdin != null) {
      child.stdin.on("error", () => {});
      child.stdin.end(stdin);
    }
    child.on("close", (code) => {
      if (code !== 0) return resolve({ ok: false, output: err || out || `msm exited ${code}` });
      try {
        resolve({ ok: true, ...JSON.parse(out) });
      } catch (e) {
        resolve({ ok: false, output: `msm said something that is not JSON: ${out.slice(0, 200)}` });
      }
    });
  });
}

function harvest(body) {
  const args = ["harvest", safe(body.take), "--module", body.module || "arbhar"];
  if (body.stick) args.push("--stick", String(body.stick));
  // The Rample addresses by KIT, not by bank and scene: a card path and a slot
  // like G0, plus what the layers mean, which is what sets the layer mode.
  if (body.card) args.push("--card", String(body.card));
  if (body.slot) args.push("--slot", String(body.slot).toUpperCase().replace(/[^A-Z0-9]/g, ""));
  if (body.as) args.push("--as", String(body.as).replace(/[^a-z-]/g, ""));
  if (body.bank) args.push("--bank", String(Number(body.bank)));
  if (body.scene) args.push("--scene", String(body.scene).replace(/[^0-9_]/g, ""));
  if (body.overwrite) args.push("--overwrite");
  if (body.allLayers) args.push("--all-layers");
  if (body.dryRun) args.push("--dry-run");
  return new Promise((resolve) => {
    let out = "";
    let child;
    try {
      child = spawn(MSM, args);
    } catch (e) {
      return resolve({ ok: false, output: `could not start ${MSM}: ${e.message}` });
    }
    child.stdout.on("data", (c) => (out += c));
    child.stderr.on("data", (c) => (out += c));
    child.on("error", (e) => resolve({ ok: false, output: `could not run ${MSM}: ${e.message}. Is msm built and on the PATH (cargo install --path SamplesProject/msm)?` }));
    child.on("close", (code) => resolve({ ok: code === 0, output: `$ ${MSM} ${args.join(" ")}\n${out}` }));
  });
}

// ------------------------------------------------------------ source labels
//
// **What the user calls the thing on the other end of the cable.**
//
// The daemon's source names are wire names: `--source board=AUDIO4c:1,2` says
// which jacks, and it has to, because a source that cannot be resolved against
// the interface is a session recorded off the wrong input. But a wire name is
// a poor thing to pick from under pressure — `board` and `hits` sit next to
// each other in a list and read alike, and on 2026-09-11 a whole 4 x 12 was
// recorded from the wrong one of them and came back silent.
//
// A rename in the launch args would fix that pair and no others, because the
// right name is not a fact about this rig: it is "Jupiter 8", or "the Neumann",
// or whatever the person actually has plugged in. So the wire name stays as
// the identity and a *label* sits on top of it, chosen once by whoever owns
// the rig and read everywhere afterwards.
//
// Keyed by the wire name deliberately. The spec of a stored set records the
// source it was recorded from BY WIRE NAME, so a set stays readable when a
// label is changed, and `sourceLost` in the page still fires on the one thing
// that genuinely breaks it — a source that is no longer plugged in at all.
// Labels are cosmetic by construction; nothing routes on them.

const SOURCES = path.join(os.homedir(), ".itajara", "sources.json");

function sourceLabels() {
  try {
    const conf = JSON.parse(fs.readFileSync(SOURCES, "utf8"));
    if (!conf || typeof conf !== "object" || Array.isArray(conf)) return {};
    const out = {};
    for (const [k, v] of Object.entries(conf)) {
      const label = String(v ?? "").trim();
      if (k && label) out[k] = label.slice(0, 40);
    }
    return out;
  } catch {
    return {};
  }
}

// A merge rather than a replace, and an empty label deletes rather than
// storing "". A page that knows about three sources should not be able to
// forget the label on a fourth just by not having seen it.
function setSourceLabels(body) {
  const want = body && typeof body.labels === "object" && !Array.isArray(body.labels)
    ? body.labels : null;
  if (!want) return { ok: false, output: "expected { labels: { wireName: label } }" };
  const now = sourceLabels();
  for (const [k, v] of Object.entries(want)) {
    const label = String(v ?? "").trim().slice(0, 40);
    if (label) now[String(k)] = label;
    else delete now[String(k)];
  }
  try {
    fs.mkdirSync(path.dirname(SOURCES), { recursive: true });
    fs.writeFileSync(SOURCES, JSON.stringify(now, null, 2) + "\n");
  } catch (e) {
    return { ok: false, output: String(e.message || e) };
  }
  return { ok: true, labels: now };
}

// ---------------------------------------------------------------- libraries
//
// A *library* is a directory of scenes; a *scene* is any directory whose
// children include audio. That one rule reads all of them with no
// per-library configuration: the takes directory (`take/loop-3/layer-00.wav`),
// Instruo's v2 stick image (`_arbhar_scenes/1_1_scene/2_Buzzfade.wav`, and the
// single-sample banks, `_arbhar_library_4/3_2_sample/`), and a plain folder of
// samples such as Lubadh's `01 Drums A`.
//
// Note what is deliberately absent: the module's own namespace. A stick
// addresses *positionally* — six banks of thirty-six, and thirty-six scenes —
// while a library addresses *by name*. `msm harvest` is the compiler between
// the two; this browser only ever knows the naming side, and shows the stick's
// directory names raw rather than prettified, because recognising them is half
// of what the browser is for.

const LIBRARIES = path.join(os.homedir(), ".itajara", "libraries.json");

// Written out on first run so there is a file to edit rather than a setting to
// discover. A root that is not mounted stays in the file and simply does not
// list, so unplugging the disk is not a reason to lose the entry.
const DEFAULT_LIBRARIES = [
  { name: "Takes", path: TAKES },
  { name: "Instruo — Arbhar 2.0", path: "/Volumes/Crucial4TB/Books/Manuals/Music/Instruo/Instruo samples/Arbhar 2.0" },
];

const AUDIO = /\.(wav|aif|aiff|flac)$/i;
const AUDIO_TYPES = { ".wav": "audio/wav", ".aif": "audio/aiff", ".aiff": "audio/aiff", ".flac": "audio/flac" };
const slug = (s) => s.toLowerCase().replace(/[^a-z0-9]+/g, "-").replace(/^-|-$/g, "");

// Dotfiles, and with them macOS's `._` AppleDouble sidecars — which are not
// samples but do end in .wav, and which bit the harvest once already.
const visible = (n) => !n.startsWith(".");

// Numbers inside a name sort as numbers, so `2_1_scene` follows `1_6_scene`
// and `layer-10` follows `layer-9`. Lexical order puts 10 before 2, which
// makes a scene list read wrong in exactly the place it matters.
const sortKey = (s) => s.replace(/\d+/g, (d) => d.padStart(12, "0"));
const natural = (a, b) => (sortKey(a) < sortKey(b) ? -1 : sortKey(a) > sortKey(b) ? 1 : 0);

function libraries() {
  let conf;
  try {
    conf = JSON.parse(fs.readFileSync(LIBRARIES, "utf8"));
  } catch {
    conf = DEFAULT_LIBRARIES;
    try {
      fs.mkdirSync(path.dirname(LIBRARIES), { recursive: true });
      fs.writeFileSync(LIBRARIES, JSON.stringify(conf, null, 2) + "\n");
    } catch {}
  }
  return (Array.isArray(conf) ? conf : [])
    .filter((l) => l && l.name && l.path)
    .map((l) => ({ id: slug(l.name), name: l.name, path: path.resolve(String(l.path).replace(/^~/, os.homedir())) }))
    .filter((l) => { try { return fs.statSync(l.path).isDirectory(); } catch { return false; } });
}

// A path inside one library, or null. The whole of this module's safety: a
// relative path that climbs out of its root resolves outside it and is refused.
function resolveIn(libId, rel) {
  const l = libraries().find((x) => x.id === libId);
  if (!l) return null;
  const p = path.resolve(l.path, rel || "");
  return p === l.path || p.startsWith(l.path + path.sep) ? p : null;
}

// Every directory at or under `root` that holds audio, with the audio in it.
// A directory can be both a scene and a shelf — a flat take has wavs of its
// own beside its loop folders — so this pushes and recurses, never either/or.
function scenesUnder(root, rel = "", depth = 4, out = []) {
  let entries;
  try { entries = fs.readdirSync(path.join(root, rel), { withFileTypes: true }); } catch { return out; }
  const here = entries.filter((e) => e.isFile() && visible(e.name) && AUDIO.test(e.name)).map((e) => e.name).sort(natural);
  if (here.length) {
    const dir = rel === "" ? "" : path.dirname(rel);
    out.push({ path: rel, name: rel === "" ? "(root)" : path.basename(rel), group: dir === "." ? "" : dir, layers: here });
  }
  if (depth > 0)
    for (const e of entries.filter((e) => e.isDirectory() && visible(e.name)).sort((a, b) => natural(a.name, b.name)))
      scenesUnder(root, rel ? path.join(rel, e.name) : e.name, depth - 1, out);
  return out;
}

// The whole tree, names only: readdir is cheap and WAV headers are not, so the
// shape of every library arrives in one call and a scene's durations are read
// when a scene is actually opened.
function shelves() {
  return libraries().flatMap((l) => {
    const by = new Map();
    for (const s of scenesUnder(l.path)) {
      if (!by.has(s.group)) by.set(s.group, []);
      by.get(s.group).push({ path: s.path, name: s.name, layers: s.layers });
    }
    return [...by.entries()]
      .sort((a, b) => natural(a[0], b[0]))
      .map(([group, ss]) => ({ id: l.id + " " + group, lib: l.id, libName: l.name, group, name: group || l.name, scenes: ss }));
  });
}

// What a WAV says about itself, from its header alone: walk the chunks for
// `fmt ` and `data`. A `data` size that overruns the file (or the streaming
// 0xffffffff) is not believed — the file's own length is.
function wavInfo(p) {
  let fd;
  try { fd = fs.openSync(p, "r"); } catch { return {}; }
  try {
    const size = fs.fstatSync(fd).size;
    const head = Buffer.alloc(Math.min(size, 8192));
    const n = fs.readSync(fd, head, 0, head.length, 0);
    if (n < 12 || head.toString("ascii", 0, 4) !== "RIFF") return { bytes: size };
    let off = 12, f = null;
    while (off + 8 <= n) {
      const id = head.toString("ascii", off, off + 4);
      const sz = head.readUInt32LE(off + 4);
      if (id === "fmt " && off + 24 <= n) {
        f = { channels: head.readUInt16LE(off + 10), rate: head.readUInt32LE(off + 12), bits: head.readUInt16LE(off + 22) };
      } else if (id === "data") {
        const bytes = sz === 0xffffffff || off + 8 + sz > size ? size - (off + 8) : sz;
        const frame = f ? (f.bits / 8) * f.channels : 0;
        return { bytes: size, ...(f || {}), secs: frame && f.rate ? bytes / frame / f.rate : null };
      }
      off += 8 + sz + (sz & 1);
    }
    return { bytes: size, ...(f || {}) };
  } catch {
    return {};
  } finally {
    try { fs.closeSync(fd); } catch {}
  }
}

// One scene: its audio with headers read, and its text files with their
// contents — an Arbhar scene's preset is a .txt whose *name* is the preset's
// ("arbharClassic.txt"), so both halves are worth showing.
function sceneInfo(dir) {
  let entries;
  try { entries = fs.readdirSync(dir, { withFileTypes: true }); } catch { return { layers: [], texts: [] }; }
  const files = entries.filter((e) => e.isFile() && visible(e.name)).map((e) => e.name);
  return {
    layers: files.filter((n) => AUDIO.test(n)).sort(natural).map((n) => ({ name: n, ...wavInfo(path.join(dir, n)) })),
    texts: files.filter((n) => /\.txt$/i.test(n)).sort(natural).map((n) => {
      let content = "";
      try { content = fs.readFileSync(path.join(dir, n), "utf8").slice(0, 2000); } catch {}
      return { name: n, content };
    }),
  };
}

// Audio, with byte ranges: Safari will not play a media element from a server
// that answers 200 to a Range request, so this is not optional politeness.
function sendAudio(req, res, file) {
  const size = fs.statSync(file).size;
  const type = AUDIO_TYPES[path.extname(file).toLowerCase()] || "application/octet-stream";
  const m = /^bytes=(\d*)-(\d*)$/.exec(req.headers.range || "");
  if (m && (m[1] !== "" || m[2] !== "")) {
    let start, end;
    if (m[1] === "") { start = Math.max(0, size - Number(m[2])); end = size - 1; }
    else { start = Number(m[1]); end = m[2] === "" ? size - 1 : Math.min(Number(m[2]), size - 1); }
    if (start > end || start >= size) {
      res.writeHead(416, { "content-range": `bytes */${size}` });
      return res.end();
    }
    res.writeHead(206, { "content-type": type, "accept-ranges": "bytes", "content-range": `bytes ${start}-${end}/${size}`, "content-length": end - start + 1 });
    return fs.createReadStream(file, { start, end }).pipe(res);
  }
  res.writeHead(200, { "content-type": type, "accept-ranges": "bytes", "content-length": size });
  fs.createReadStream(file).pipe(res);
}

const server = http.createServer(async (req, res) => {
  const url = new URL(req.url, "http://x");
  const m = url.pathname.match(/^\/api\/takes\/([^/]+)\/notes$/);
  try {
    if (url.pathname === "/api/takes" && req.method === "GET") return json(res, 200, takes());
    if (url.pathname === "/api/sticks" && req.method === "GET") return json(res, 200, sticks());
    if (m && req.method === "GET") {
      const p = path.join(TAKES, safe(m[1]), "notes.json");
      return json(res, 200, fs.existsSync(p) ? JSON.parse(fs.readFileSync(p, "utf8")) : {});
    }
    if (m && req.method === "PUT") {
      const dir = path.join(TAKES, safe(m[1]));
      fs.mkdirSync(dir, { recursive: true });
      const body = await readBody(req);
      fs.writeFileSync(path.join(dir, "notes.json"), JSON.stringify(body, null, 2) + "\n");
      return json(res, 200, { ok: true, path: path.join(dir, "notes.json") });
    }
    if (url.pathname === "/api/card" && req.method === "GET") {
      // The plan as well as the description: `kit build` without --write says
      // everything wrong with it, and saying that here means the page shows
      // the compiler's own objections rather than a second opinion.
      const card = readCard();
      let plan = { ok: true, output: "" };
      if ((card.banks || []).some((b) => (b.kits || []).length)) {
        writeCard(card);
        plan = await run(["kit", "build", CARD_TOML, path.join(SHOP, "preview")]);
      }
      return json(res, 200, { card, sets: sets(), cards: cards(), plan: plan.output, ok: plan.ok });
    }
    // **What a write to THIS card would do**, before doing it.
    //
    // `/api/card` dry-runs into a scratch directory, which answers "is the
    // manifest buildable" and nothing about the card in the slot. The question
    // in front of the Write button is the other one — *what happens to what is
    // already there* — and until this existed the only thing that answered it
    // was the write, by refusing, atomically, in one line at the end of a log.
    //
    // Occupancy is read by `msm` rather than here **on purpose**. Enumerating
    // a mounted Rample volume from this process wedges the event loop dead —
    // measured 2026-09-12, every later request gets zero bytes — while the
    // same walk in a subprocess is fine. See the note above `cards()`.
    if (url.pathname === "/api/card/preview" && req.method === "GET") {
      const dest = String(url.searchParams.get("dest") || "");
      if (!cards().includes(dest)) return json(res, 200, { ok: false, report: null, output: `${dest} is not a mounted card` });
      writeCard(readCard());
      const r = await runJson(["kit", "build", CARD_TOML, dest, "--json"]);
      return json(res, 200, r);
    }
    // **Save a set, and only save it.** Quadrat's one write: placing a set on
    // a card is Pinakes' (2026-11-09), so this route cannot place whatever
    // the body says.
    if (url.pathname === "/api/set/save" && req.method === "POST") {
      return json(res, 200, await addToCard({ ...(await readBody(req)), place: false }));
    }
    if (url.pathname === "/api/card/write" && req.method === "POST") {
      const body = await readBody(req);
      const dest = String(body.dest || "");
      if (!cards().includes(dest)) return json(res, 200, { ok: false, output: `${dest} is not a mounted card` });
      writeCard(readCard());
      // **Never `--overwrite` a card without being asked to.**
      //
      // `execute` removes each kit slot's whole directory before writing it,
      // so an unconditional --overwrite turns "write my nine kits" into
      // "delete whatever nine kits happen to share those letters". On the
      // FACTORY card, whose banks A, B and C hold Squarp's artist content,
      // that would have been nine of theirs. The flag that exists to stop this
      // was being passed every time, so the guard never fired once.
      const args = ["kit", "build", CARD_TOML, dest, "--write"];
      if (body.replace) args.push("--overwrite");
      const r = await run(args);
      return json(res, 200, r);
    }
    if (url.pathname === "/api/volumes" && req.method === "GET") {
      return json(res, 200, { ok: true, volumes: volumes() });
    }
    if (url.pathname === "/api/reel" && req.method === "GET") {
      return json(res, 200, reelOf(safe(url.searchParams.get("set") || "")));
    }
    if (url.pathname === "/api/reel/on" && req.method === "GET") {
      return json(res, 200, await reelsOn(String(url.searchParams.get("dest") || "")));
    }
    if (url.pathname === "/api/reel/card" && req.method === "POST") {
      return json(res, 200, await writeReelCard(await readBody(req)));
    }
    if (url.pathname === "/api/onsets" && req.method === "POST") {
      const body = await readBody(req);
      return json(res, 200, await onsets(body));
    }
    if (url.pathname === "/api/cv" && req.method === "POST") {
      const body = await readBody(req);
      return json(res, 200, cv(body));
    }
    if (url.pathname === "/api/harvest" && req.method === "POST") {
      const body = await readBody(req);
      return json(res, 200, await harvest(body));
    }
    // The stored sets: the list, and one whole. See `writeSet` — the object
    // is what makes a set re-runnable at a resolution nobody chose at the time.
    if (url.pathname === "/api/sets/delete" && req.method === "POST") {
      const body = await readBody(req);
      return json(res, 200, dropSets(body?.names));
    }
    // Send to · Arbhar, · QuadDrum. See `setToArbhar`, `setToQuadDrum`.
    if (url.pathname === "/api/arbhar/set" && req.method === "POST")
      return json(res, 200, await setToArbhar(await readBody(req)));
    if (url.pathname === "/api/qd" && req.method === "GET")
      return json(res, 200, { ok: true, card: qdUsage(QD_CARD) });
    if (url.pathname === "/api/qd/add" && req.method === "POST")
      return json(res, 200, await setToQuadDrum(await readBody(req)));
    if (url.pathname === "/api/qd/drop" && req.method === "POST")
      return json(res, 200, qdDrop(await readBody(req)));
    if (url.pathname === "/api/qd/write" && req.method === "POST")
      return json(res, 200, qdWrite(await readBody(req)));
    if (url.pathname === "/api/continuo" && req.method === "GET") return json(res, 200, await continuoLayers());
    if (url.pathname === "/api/continuo/mix" && req.method === "POST") return json(res, 200, await continuoMix(await readBody(req)));
    // Every note off in every instrument: the cure for a stuck note.
    if (url.pathname === "/api/continuo/panic" && req.method === "POST") return json(res, 200, { ok: (await continuoSay("panic")) === "ok" });
    // Send to · tape. See `projectTape`.
    if (url.pathname === "/api/tape" && req.method === "POST") {
      const body = await readBody(req);
      return json(res, 200, await projectTape(body?.set));
    }
    if (url.pathname === "/api/card/place" && req.method === "POST") {
      const body = await readBody(req);
      return json(res, 200, placeStoredSet(body));
    }
    // What the owner calls each input. See `sourceLabels`.
    if (url.pathname === "/api/sources" && req.method === "GET") {
      return json(res, 200, { ok: true, labels: sourceLabels() });
    }
    if (url.pathname === "/api/sources" && req.method === "PUT") {
      return json(res, 200, setSourceLabels(await readBody(req)));
    }
    // Declare (or clear) a set's key centre. See `setCentre`.
    if (url.pathname === "/api/sets/centre" && req.method === "POST") {
      return json(res, 200, setCentre(await readBody(req)));
    }
    // The audio pre-flight. See `audioCheck` — reads, opens nothing.
    if (url.pathname === "/api/audio/check" && req.method === "GET") {
      return json(res, 200, await audioCheck());
    }
    if (url.pathname === "/api/sets/arpeggiated" && req.method === "POST") {
      return json(res, 200, setArpeggiated(await readBody(req)));
    }
    if (url.pathname === "/api/sets" && req.method === "GET") {
      return json(res, 200, { ok: true, sets: storedSets() });
    }
    if (url.pathname.startsWith("/api/sets/") && req.method === "GET") {
      return json(res, 200, storedSet(decodeURIComponent(url.pathname.slice("/api/sets/".length))));
    }
    if (url.pathname === "/api/rig/checks" && req.method === "GET") {
      return json(res, 200, await rigChecks());
    }
    if (url.pathname === "/api/latency" && req.method === "GET") return json(res, 200, await latencyState());
    if (url.pathname === "/api/latency/measure" && req.method === "POST") {
      return json(res, 200, await latencyMeasure(await readBody(req)));
    }
    if (url.pathname === "/api/latency/stop" && req.method === "POST") {
      latencyRun?.stop();
      return json(res, 200, { ok: true });
    }
    if (url.pathname === "/api/latency/keep" && req.method === "POST") return json(res, 200, await latencyKeep());
    if (url.pathname === "/api/latency/restart-looper" && req.method === "POST") return json(res, 200, await restartLooper());
    if (url.pathname === "/api/volts" && req.method === "GET") return json(res, 200, await voltsState());
    if (url.pathname === "/api/volts/measure" && req.method === "POST") return json(res, 200, await voltsMeasure(await readBody(req)));
    if (url.pathname === "/api/volts/stop" && req.method === "POST") {
      if (voltsRun) voltsRun.stopping = true;
      return json(res, 200, { ok: true });
    }
    if (url.pathname === "/api/volts/keep" && req.method === "POST") return json(res, 200, await voltsKeep());
    if (url.pathname === "/api/library" && req.method === "GET") return json(res, 200, shelves());
    if (url.pathname === "/api/scene" && req.method === "GET") {
      const dir = resolveIn(url.searchParams.get("lib"), url.searchParams.get("path"));
      if (!dir) return json(res, 404, { error: "no such library" });
      return json(res, 200, sceneInfo(dir));
    }
    // The take Quadrat just recorded, as audio the page can scrub.
    // Previewing a sub-sample is a range of ONE file rather than a file each:
    // cutting them on the server would mean writing dozens of wavs to answer a
    // hover, and the browser can already start and stop inside a file.
    if (url.pathname === "/api/take-peaks" && req.method === "GET") {
      return json(res, 200, takePeaks(url.searchParams.get("take") || "",
                                      Number(url.searchParams.get("buckets")) || 2000));
    }
    if (url.pathname === "/api/take-audio" && req.method === "GET") {
      const take = safe(url.searchParams.get("take") || "");
      const dir = path.join(TAKES, take);
      if (!take || !fs.existsSync(dir)) return json(res, 404, { error: "no such take" });
      const wav = firstWav(dir);
      if (!wav) return json(res, 404, { error: "no audio in that take" });
      return sendAudio(req, res, wav);
    }
    // **One sample of a stored set, to hear.** Named by set and index rather
    // than by path, because the caller knows a set and a position and has no
    // business assembling filenames — and because a route that takes a path is
    // a route to get the path rule wrong in a second place.
    if (url.pathname === "/api/set-audio" && req.method === "GET") {
      const set = safe(url.searchParams.get("set") || "");
      const dir = path.join(SAMPLES, set);
      if (!set || !fs.existsSync(dir)) return json(res, 404, { error: "no such set" });
      const wavs = fs.readdirSync(dir).filter((f) => f.toLowerCase().endsWith(".wav")).sort(natural);
      const i = Math.max(0, Math.min(wavs.length - 1, Number(url.searchParams.get("i")) || 0));
      if (!wavs.length) return json(res, 404, { error: "that set holds no audio" });
      return sendAudio(req, res, path.join(dir, wavs[i]));
    }
    if (url.pathname === "/api/audio" && req.method === "GET") {
      const file = resolveIn(url.searchParams.get("lib"), url.searchParams.get("path"));
      if (!file || !fs.existsSync(file) || fs.statSync(file).isDirectory()) return json(res, 404, { error: "no such file" });
      return sendAudio(req, res, file);
    }
    if (url.pathname.startsWith("/api/")) return json(res, 404, { error: "no such route" });

    // Static, rooted, no traversal. The root is Quadrat: the Friend, whose
    // page it was, is retired (2026-11-13).
    let file = path.normalize(path.join(STATIC, url.pathname === "/" ? "quadrat.html" : url.pathname));
    if (!file.startsWith(STATIC)) return json(res, 403, { error: "outside static" });
    if (!fs.existsSync(file) || fs.statSync(file).isDirectory()) file = path.join(STATIC, "quadrat.html");
    res.writeHead(200, { "content-type": TYPES[path.extname(file)] || "application/octet-stream", "cache-control": "no-cache" });
    fs.createReadStream(file).pipe(res);
  } catch (e) {
    json(res, 500, { error: e.message });
  }
});

server.listen(PORT, "127.0.0.1", () => {
  console.log(`the Friends on http://localhost:${PORT}/  (takes in ${TAKES}, msm = ${MSM})`);
});

// Drain on a signal: stop accepting, let a harvest in flight finish its
// reply, then go. A supervisor that sends TERM and waits gets a clean exit
// rather than a socket dropped mid-answer.
for (const sig of ["SIGTERM", "SIGINT"]) {
  process.on(sig, () => {
    server.close(() => process.exit(0));
    setTimeout(() => process.exit(0), 5000).unref();
  });
}
