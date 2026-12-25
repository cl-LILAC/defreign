# DEFREIGN

**Romance of the Three Kingdoms × Civilization II** in crisp early-PS2 / PS1 low-poly 3D (*Ink, Jade & Lacquer* aesthetic), built in Common Lisp on GLisp EGL GPU for Generix.

## Highlights
- **GLisp GPU `800×450` Early-PS2 3D Engine (`0.0–3.0 ms/frame`):** 13 procedural GLSL ES 3.10 material shaders (craggy ink-wash mountain strata, curved ceramic tile roofs, pine foliage, animated jade water, winter river ice, seamless battle grass), viewport frustum culling, 4×4 Bayer ordered dithering, subtle toggleable PS1 vertex snap, drifting mountain valley mist, and automatic CPU software rasterizer fallback for headless testing.
- **Smooth Decoupled 3D Camera & Hybrid Controls:** Continuous orbit-aligned pan with inertia, 360° orbit, pitch, zoom, magnetic hex reticle, smooth `LB`/`RB` glides, zero-C Linux evdev gamepad support, full keyboard parity, plus optional click-on-minimap glide, wheel zoom, and right-drag orbit.
- **48×32 Procedural Hex Continent & Living Logistics:** Inland seas, 4 rivers, strategic deposits (Iron, Horses, Salt/Silk, Ley-Stone), 8 unexcavated Ancient Monoliths, Civ-style **3D Faction Territory Border Ribbons**, **Classic Lone Settler Turn 1 Start**, Direct Commandery Tile Placement (glowing 3D jade rings), **Winter frozen crossable rivers**, **Port Embarkation** river/sea war-junks, and visible **3D Grain Supply Caravans** (wooden ox-carts with lanterns on roads, grain skiffs on rivers, smoking overturned carts when supply lines are cut).
- **WeGo 4 Seasonal Turns / Year & Expanding Cultural Rival AI:** 5 procedural cultural rival houses (*River Bureaucrats*, *Steppe Horse-Lords*, *Mountain Iron-Smiths*, *Marsh Star-Seers*) that settle frontier cities, fortify, build ports, wage continental wars, relieve sieges, and contest Grand Wonders across a balanced 90–160 turn 4-Era arc.
- **Dual Tech Trees & Immortal Throne / Mortal Court:** 56 fixed **Imperial Canon** techs (4 eras × 4 lanes) + 9 procedural **Lost Archives** + 6 trade-off Relics; mortal officers with 4 Core Stats (`CMD/VAL/GUI/STW`), 10 mechanically wired Traits, sculpted procedural **3D Officer Busts** (Court Crown / Iron Helmet / Scholar Cap), Governor Mandates with revolt rumors & defections, captive resolution, and **Dynasty Chronicle + 48×32 Era Map Replay**.
- **Prep-Only 3D Auto-Battler & Emergent 1v1 Officer Duels:** Pre-Battle **War Council Prep Screen** (dual opposing 3D Busts, live Formation Counter-Triangle, Ritual picker), 4 sculpted 3D arenas (*Stone Ford Bridge*, *Walled Citadel Siege*, *Twin War-Junk Naval Boarding*, *Open Field*), hit-flashes, gatehouse rubble FX, deterministic Valor-driven **1v1 Officer Duels** with dynamic camera zoom & sparks, and 100% **bit-identical Watch vs Instant Skip**.
- **Sandboxed Live-Editable Lisp Doctrines & Procedural PipeWire SFX:** Press `X` anywhere for multi-page syntax-highlighted S-expressions, export & hot-reload custom `defmandate` and `defformation` rules (`*read-eval* NIL`, stat-budget clamped), plus zero-asset procedural PCM PipeWire SFX (`[M]` mute) and strict **`0 B` steady-state idle allocation**.

## Running & Testing
```sh
./check                                  # Run 44-check rules, determinism, Lisp doctrine & 3D render suite
./play-live                              # Hot-compile and open DEFREIGN live in Generix desktop
./tools/playtest --balance --turns 160   # Run multi-seed 160-turn automated playtest & balance telemetry
```

## Controls (Gamepad / Keyboard / Mouse)
| Action | Gamepad | Keyboard / Mouse |
|---|---|---|
| Glide 3D camera freely | Left Stick / D-Pad | `W A S D` / Arrow keys · Click Mini-Map |
| Orbit / tilt / zoom 3D camera | Right Stick | `[` `]` orbit · `-` `=` tilt · `Z`/`C` or Wheel zoom · Right-drag |
| Cycle actionable queue | `LB` / `RB` | `Q` / `E` |
| Circular 6-Wedge Command Wheel | `LT` | `L` |
| Cycle 5 Tactical Lenses (`Clean/Supply/Loyalty/Yields/Fog`) | `RT` | `R` |
| Confirm / Found City / Watch Battle | `A` | `Space` / `J` |
| Back / Cancel / Close | `B` | `Esc` / `K` |
| Multi-Page Lisp `Inspect (X)` / Instant Skip | `X` | `X` (`[A]` export template, `[R]` hot-reload) |
| 6-Tab Empire Ledger (`Canon/Archives/Court/Diplomacy/Victory/Chronicle`) | `Y` | `Y` / `Tab` |
| End Turn (Simultaneous WeGo Resolution) | `Start` | `Enter` |
| Field Manual / Audio Mute / Vertex Snap / Save / Load | `Select` (snap) | `H` or `?` · `M` · `V` · `F5` · `F9` |
