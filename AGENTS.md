# DEFREIGN

Romance of the Three Kingdoms meets Civilization II in authentic low-poly PS1 3D for Generix.

## Architecture Invariants
- **`defreign/core`** (`src/data.lisp`, `src/world.lisp`, `src/battle.lisp`, `src/sim.lisp`) has **zero** UI/GLisp dependencies and is 100% deterministic. Watching an auto-battle and skipping it must produce bit-identical outcomes.
- **`defreign/render`** (`src/raster.lisp`, `src/scene.lisp`) renders true-PS1 `480x270` low-poly 3D with 15-bit 4x4 Bayer dithering, subtle toggleable per-vertex snapping, celadon-parchment depth fog, 3D hex terrain, 3D battle arenas, and procedural 3D officer busts (ready to migrate onto `DEFMESH` + GLisp in Pass 03).
- **`defreign/generix`** (`client/pad.lisp`, `client/window.lisp`) provides zero-C evdev gamepad input, a readable mid-retro Ink/Jade/Lacquer HUD, live side-drawers, `LT` radial wheel, `RT` lenses, `Y` Dual Tech & Court ledger, and `X` S-expression Lisp inspection—with 0 B idle discipline when no animation is running.
- Never bundle `defreign` into the core Generix image; use `./play-live` to hot-load into the running desktop.

## Checks
- `./check` runs the full headless rules, determinism, save/load, and 3D PS1 render test suite.
- `./play-live` compiles via the running Generix desktop worker and opens/reloads DEFREIGN live.
