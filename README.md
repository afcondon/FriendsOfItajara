# Friends of Itajara

> **The Friend is retired (2026-11-13).** The looper page this repository was
> named for is no longer built or served. Recording a loop is now Quadrat's
> looper (`/quadrat.html`), and writing an Arbhar stick is Pinakes
> (`/pinakes.html`); both live here, on the same server. Two things the Friend
> did were not carried over: its fixed-length record (13 s for the Arbhar) and
> its per-take notes panel. Its code remains in `src/Friend/`, and what follows
> describes it as it was.

A looper for people with a sample-playing eurorack module, a sound source
and a Mac: the [Itajara](https://github.com/afcondon/itajara) daemon with a
page on it. **One app, a face per module.** Arbhar's Friend is the first;
Morphagene's, Rample's and QD's are rows of the same table.

Record and overdub into loops, hear the layers, switch any of them out,
trim and rotate a loop while it plays, and then **harvest**: each loop's
layers go onto the module's stick in the module's own layout — for the
Arbhar, a loop is a library bank *and* a scene, each file ten seconds plus
the three that follow it — with a datasheet beside them that says what is
there and where it went. Notes you add (key, timbre, what it is for) ride
along.

Every control is a button on the page. No pedalboard, no MIDI controller
required.

## Running it

```
git clone https://github.com/afcondon/itajara
git clone https://github.com/afcondon/FriendsOfItajara friends-of-itajara
cd itajara/daemon && cargo build --release
./target/release/itajara loop --device <your interface> --layers 6 --yes
cd ../../friends-of-itajara && make serve
open http://localhost:3029/?face=arbhar
```

The two repositories sit side by side: this one reaches the daemon's
`client` and `surface` packages by path. Harvesting needs `msm` on the path
(`cargo install --path SamplesProject/msm`). Node 18+ for `server.mjs`;
PureScript's `spago` for the page.

## The library

**Library** in the header browses samples by name: shelf, scene, layer, click
to hear it. The rule is one rule — *a library is a directory of scenes, and a
scene is any directory holding audio* — so the same three columns read the
takes you recorded (`take/loop-3/layer-00.wav`), Instruo's v2 stick image
(`_arbhar_scenes/1_2_scene/`, and the single-sample banks), and any plain
folder of samples, without any of them being a special case.

Roots come from `~/.itajara/libraries.json`, written on first run:

```json
[ { "name": "Takes", "path": "~/.itajara/takes" } ]
```

A root that is not mounted stays in the file and simply does not list.

What a library is *not* is the stick. A library addresses by name and holds as
many scenes as it likes; a module addresses positionally and holds exactly what
it holds. `msm harvest` is the compiler from the one to the other, and the
browser never speaks in slots.

Needs a foreground tab: Chrome does not load media in a background one.

## Reading it

- `docs/DESIGN.md` — what a face is and is not, where the pieces live, the
  page, saving and harvesting, and what is not built yet.
- `src/Friend/Face.purs` — the table. A new module is one row.
- `server.mjs` — the seam: the page cannot write a file or run a process,
  the daemon must not, so this one zero-dependency file does both.

The face is not the skin: how the page *looks* is `static/friend.css`, the
plain one, and a skin is a second stylesheet in `static/skins/` that replaces
it and leaves the class names alone — `?skin=river` is the Arbhar one: an architectural
drawing, a cousin of Fallingwater — each loop a slab cantilevered from a
hatched core, the water running beneath, a drafting hand for the few words
there are, every button a glyph, the data in a title block. Not a copy of
anyone's panel.

MIT.
