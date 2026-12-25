# DEFREIGN

**Romance of the Three Kingdoms × Civilization II** in crisp early-PS2 / PS1 low-poly 3D (*Ink, Jade & Lacquer* aesthetic), built in Common Lisp on GLisp EGL GPU for Generix.

## Highlights
- **GLisp GPU `800×450` Early-PS2 3D Engine (`0.0–2.0 ms/frame`):** 13 procedural GLSL ES 3.10 material shaders (craggy ink-wash mountain strata, glazed scalloped ceramic tile roofs, coastal shoreline foam, golden-hour valley fog, animated celadon water, frozen winter river ice, seamless battle grass), viewport frustum culling + exact geometric backface culling (`1,530–2,100` visible tris), 4×4 Bayer ordered dithering, subtle toggleable PS1 vertex snap, and automatic CPU software rasterizer fallback.
- **Smooth Decoupled 3D Camera & Hybrid Controls:** Continuous orbit-aligned pan with inertia, 360° orbit, pitch, zoom, magnetic hex reticle, smooth `LB`/`RB` glides, zero-C Linux evdev gamepad support, full keyboard parity, plus click-on-minimap glide, left-click 3D hex picking, clickable modals/tabs/research pill, wheel zoom, and right-drag orbit.
- **48×32 Procedural Hex Continent & Living Logistics:** 4 playable Antiquity Cultures (*River Bureaucrats*, *Steppe Horse-Lords*, *Mountain Iron-Smiths*, *Marsh Star-Seers*) with `[N]` **Imperial Dynasty Setup** + live 48×32 continent map preview, **Classic Lone Settler Turn 1 Start**, sculpted Commandery miniatures & Direct Tile Placement, **parabolic WeGo March Arcs + live Ghost Preview**, **Winter frozen crossable rivers**, **Port Embarkation** war-junks, and visible **3D Grain Supply Caravans** (ox-carts, river skiffs, smoking cut carts).
- **WeGo 4 Seasonal Turns / Year & Expanding Cultural Rival AI:** 5 procedural cultural rival houses that settle frontier cities, fortify, build ports, rally shaken armies, wage continental wars, send dynamic Peace/Vassalage tribute overtures, and contest 12-season Mandate Grand Wonders across a 15-seed verified 4-Era arc hitting all 4 victory paths.
- **Dual Tech Trees, Mortal Court & Interactive Economy:** 56 fixed **Imperial Canon** techs + 9 procedural **Lost Archives** + 6 Relics; live per-season net income forecast (`+G/+S/+C/+L`) & Active Research Pill; 10-item **City Build Queue Picker** with **Civ II Coin Rush-Buy (`[R]`)**; Mortal Court with live **3D Officer Bust Dossier Card**, Governor Reassignment (`[G]`), Banner Lieutenant slots (`[L]`, `+1/6` stats), 10 mechanically wired Officer Traits, Seasonal **Imperial Court Decrees**, **Rival Warlord 3D Diplomacy Dossier** (Silk Gifts & Demand Vassalage), and **Dynasty Chronicle + Animated 48×32 Era Map History Replay**.
- **Prep-Only 3D Auto-Battler & Emergent 1v1 Officer Duels:** Pre-Battle **War Council Prep Screen** (dual opposing 3D Busts, live Formation Counter-Triangle, Ritual picker), 4 seasonal 3D arenas (*Stone Ford Bridge*, *Walled Citadel Siege*, *Twin War-Junk Naval Boarding*, *Open Field*) with live spectator orbit/zoom, parabolic arrow/siege arcs, hit-flashes, squad HP slivers, deterministic **1v1 Officer Duels**, gilded **Post-Battle After-Action Summary Card**, and 100% **bit-identical Watch vs Instant Skip**.
- **Sandboxed Live-Editable Lisp Doctrines, v2 S-Expr Saves & 10-Cue PipeWire SFX:** Press `X` anywhere for multi-page syntax-highlighted S-expressions, export & hot-reload custom `defmandate` and `defformation` rules (`*read-eval* NIL`, stat-budget clamped), complete v2 S-expr save/load (`F5`/`F9`), 10 zero-asset procedural antiquity PCM SFX cues (`[M]` mute), and strict **`0 B` steady-state idle allocation**.

## Running & Testing
```sh
./check                                  # Run 57-check rules, determinism, save/load, Lisp doctrine & 3D suite
./play-live                              # Hot-compile and open DEFREIGN live in Generix desktop
./tools/playtest --balance --turns 160   # Run multi-seed 160-turn automated playtest & balance telemetry
```

## Controls (Gamepad / Keyboard / Mouse)
| Action | Gamepad | Keyboard / Mouse |
|---|---|---|
| Glide 3D camera freely | Left Stick / D-Pad | `W A S D` / Arrow keys · Click Mini-Map or 3D Hex |
| Orbit / tilt / zoom 3D camera (Overland & Live Battles) | Right Stick | `[` `]` orbit · `-` `=` tilt · `Z`/`C` or Wheel zoom · Right-drag |
| Cycle actionable queue | `LB` / `RB` | `Q` / `E` |
| Circular 6-Wedge Command Wheel / Assign Lt / Vassal | `LT` | `L` |
| Cycle 6 Tactical Lenses (`Clean/Supply/Loyalty/Yields/Diplomacy/Fog`) / Rush-Buy | `RT` | `R` |
| Confirm / Found City / Watch Battle / Auto-Play Replay | `A` | `Space` / `J` / Click UI |
| Back / Cancel / Close | `B` | `Esc` / `K` |
| Multi-Page Lisp `Inspect (X)` / Instant Skip | `X` | `X` (`[A]` export template, `[R]` hot-reload) |
| 6-Tab Empire Ledger (`Canon/Archives/Court/Diplomacy/Victory/Chronicle`) | `Y` | `Y` / `Tab` (`[G]` Appoint Gov / Silk Gift) |
| End Turn (Simultaneous WeGo Resolution) | `Start` | `Enter` |
| New Campaign Setup / Field Manual / Mute / Vertex Snap / Save / Load | `Select` (snap) | `N` · `H` or `?` · `M` · `V` · `F5` · `F9` |
