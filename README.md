# DEFREIGN

**Romance of the Three Kingdoms × Civilization II** in authentic low-poly PS1 3D (*Ink, Jade & Lacquer* aesthetic), built in Common Lisp for Generix.

## Features (Pass 02 Playable Vertical Slice)
- **48×32 Procedural Hex Continent** with river valleys, inland seas, forests, strategic deposits (Iron, Horses, Salt/Silk, Ley-Stone), and unexcavated Ancient Monoliths.
- **Classic Lone Settler Turn 1 Start** — pick your valley, found your Capital, recruit your mortal officer court, and expand with Settler Expeditions + direct Commandery tile builds.
- **WeGo 4 Seasonal Turns / Year** — simultaneous animated marches, Spring mud, Autumn harvests, Winter frozen rivers, and Port Embarkation river/sea barges.
- **Broad Dual Tech Trees** — Fixed 4-Era **Imperial Canon** (56 techs across Martial, Civic, Statecraft, Omen/Lore) + procedural **Lost Archives** revealed by excavating ancient ruins.
- **Immortal Throne + Mortal Officer Court** — 4 Core Stats (`CMD / VAL / GUI / STW`), traits, procedural aging **3D PS1 Officer Busts**, per-city **Governor Mandates** with real loyalty/ambition revolt risk, and lean Civ II treaties.
- **Prep-Only 3D Auto-Battler** — Banner Armies (1–3 Officers + 3–6 Squads across 5 Core Arms × 4 Eras), 6 Iconic Formations, Ritualist battle charges, Stone Ford / Walled City Storm / River-Sea Barge arenas, 1×/2×/4× speed, and bit-identical Instant Skip.
- **Pad-First Ergonomics & Optional Lisp Discovery** — Zero-C Linux evdev controller support + keyboard equivalents; press `X` anywhere to inspect live S-expression definitions for Governor Mandates, Formations, Relics, and Omens.

## Running
```sh
./check       # Run headless rules, determinism, save/reload & 3D raster smoke tests
./play-live   # Hot-compile and open DEFREIGN inside your running Generix desktop
```

## Controls (Gamepad / Keyboard)
| Action | Gamepad | Keyboard |
|---|---|---|
| Move hex cursor (magnetic snap) | D-Pad / Left Stick | Arrow keys / `W A S D` |
| Orbit / tilt 3D diorama camera | Right Stick | `[` `]` (orbit) · `-` `=` (tilt) |
| Cycle actionable queue | `LB` / `RB` | `Q` / `E` |
| Command Radial Wheel | `LT` | `L` |
| Tactical Map Lenses (Supply, Loyalty, Yields, Fog) | `RT` | `R` |
| Confirm / Found City / Watch Battle | `A` | `Space` / `J` |
| Back / Close Drawer | `B` | `Esc` / `K` |
| Inspect S-Expr Lisp Doctrine / Instant Skip | `X` | `X` |
| Fullscreen Dual Tech & Mortal Court Ledger | `Y` | `Y` / `Tab` |
| End Turn (WeGo Resolution) | `Start` | `Enter` |
| Toggle PS1 Vertex Snap / Save Game | `Select` | `V` (snap) · `F5` (save) |
