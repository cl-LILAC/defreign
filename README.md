# DEFREIGN

**Romance of the Three Kingdoms × Civilization II** in crisp early-PS2 / PS1 low-poly 3D (*Ink, Jade & Lacquer* aesthetic), built in Common Lisp on GLisp EGL GPU for Generix.

## Highlights
- **0 B/Frame Zero-GC GLisp GPU `800×450` Early-PS2 3D Engine (`1.0–2.0 ms/frame`):** 13 procedural GLSL ES 3.10 shaders (craggy ink-wash strata rock, glazed scalloped ceramic tile roofs, coastal shoreline foam, turquoise coastal shallows vs deep open-sea bathymetry, golden-hour valley fog, animated celadon water, frozen winter river ice, seamless battle grass), viewport frustum culling + exact geometric backface culling (`1,530–2,100` visible tris), 4×4 Bayer ordered dithering, subtle toggleable PS1 vertex snap, **`0 B/frame`** active 3D consing (overland & battle), **`0 B`** steady-state idle allocation, and automatic CPU software rasterizer fallback.
- **4 Distinct Regional City Architectures & Living Seasonal World:** *River Bureaucrats* (tiered jade pagodas), *Steppe Horse-Lords* (timber palisades & golden Grand Khan yurts), *Mountain Iron-Smiths* (basalt ziggurats & glowing foundry chimneys), and *Marsh Star-Seers* (celadon observatory spires & floating astrolabe crystals) — plus waterfront Harbor Piers & glowing Stone Lighthouse Beacons on Port Cities, soaring valley crane flocks, Spring peach-blossom petals, Autumn harvest lanterns, Winter hearth chimney smoke, 3D Celestial Omen sky phenomena (Amber Comet, Blood Eclipse, Pale Aurora), and ink-wash scroll Fog-of-War shrouds.
- **Smooth Decoupled 3D Camera & Hybrid Controls:** Continuous orbit-aligned pan with inertia, 360° orbit, pitch, zoom, `[1-4]` Commandery City & `[0]` Capital camera quick-jump hotkeys, zero-C Linux evdev gamepad support, full keyboard parity, plus click-on-minimap glide, left-click 3D hex picking, clickable modals/tabs/pills/footer shortcuts, wheel zoom, and right-drag orbit.
- **48×32 Procedural Continent, Living Logistics & Supply Raiding:** `[N]` **Imperial Dynasty Setup** with 4 playable cultures & live 48×32 continent preview, **Classic Lone Settler Turn 1 Start** with jade 3D **Settler City-Site Advisor Rings**, sculpted Commandery miniatures & Direct Tile Placement, parabolic **WeGo March Arcs + Ghost Preview**, **Winter frozen crossable rivers**, **Port Embarkation** war-junks, visible **3D Grain Supply Caravans**, and active **Enemy Supply-Caravan Raiding (`+35 Grain`, `-10 Morale`)**.
- **WeGo 4 Seasonal Turns / Year & Continental AI:** 5 procedural cultural rival houses that settle frontier cities, fortify, build ports, discipline Lv.2–3 siege assaults, wage continental wars, send dynamic Peace/Vassalage tribute overtures, and form **Continental Anti-Wonder Coalitions** when any house raises a Mandate Grand Wonder — verified across **32 full 160-turn cross-culture campaigns (3,742 turns, 0 errors)** hitting all 4 victory paths (*Hegemony*, *Mandate*, *Ascendancy*, *Score*) plus clean *Dynastic Fall* detection.
- **Dual Tech Trees, Mortal Court & Officer Legacies:** 56 fixed **Imperial Canon** techs + 9 procedural **Lost Archives** + 6 Relics; live per-season net income forecast (`+G/+S/+C/+L`) & clickable `TECH`/`Q(N)` pills; 10-item **City Build Queue Picker** with **Civ II Coin Rush-Buy (`[R]`)** & **Governor Next-Build Preview**; Mortal Court with **3-stage aging 3D Officer Busts** (youth → silver veteran → gilded pauldrons & Relic aura), persistent **Officer Career Honors (Wins/Duels/Sieges)**, seamless **Veteran Protégé Inheritance**, Governor Reassignment (`[G]`), Banner General Promotion (`[C]`), Lieutenant slots (`[L]`), Squad Merge, 10 wired Officer Traits, Seasonal **Imperial Court Decrees**, **Rival Warlord 3D Diplomacy Dossier**, persistent S-expr **Imperial Hall of Fame**, and **Dynasty Chronicle + Animated 48×32 Era Map History Replay**.
- **Prep-Only 3D Auto-Battler, Era 1–4 Unit Evolution & 1v1 Officer Duels:** Pre-Battle **War Council** (dual opposing 3D Busts, live 2D Formation Blueprint, Counter-Triangle, Arena Tactical Intel & Ritual picker), 4 seasonal 3D arenas (*Stone Ford Bridge*, *Walled Citadel Siege* with live **Gatehouse HP HUD**, *Twin War-Junk Naval Boarding*, *Open Field*), distinct **Era 1–4 3D unit silhouettes** (gilded lamellar Bastion Pikemen, Arch-Diviner celestial halos, Cast-Bronze Bombards & Fire-Lancers firing black-powder bursts & smoke plumes), **Cinematic Freeze-Frame Pause & Orbit (`[Space]`)**, PS2 impact camera shake, deterministic **1v1 Officer Duels**, gilded **Post-Battle After-Action Summary Card**, and 100% **bit-identical Watch vs Instant Skip**.
- **Sandboxed Live-Editable Lisp Doctrines, 5-Slot Save Archive & 10-Cue PipeWire SFX:** Press `X` anywhere for multi-page syntax-highlighted S-expressions with live `CUSTOM DOCTRINES` badge, `[A]` 3-file starter kit export (`01-custom-mandate.lisp`, `02-custom-formation.lisp`, `03-doctrines-guide.txt`), `[R]` hot-reload (`*read-eval* NIL`, stat-budget clamped), `[Y]` stock revert, `F5`/`F9` Quick-Save & `F6` **5-Slot Imperial Archive Manager**, and 10 zero-asset procedural antiquity PCM SFX cues (`[M]` mute).

## Running & Testing
```sh
./check                                  # Run 74-check rules, determinism, zero-GC 3D, save/load & doctrine suite
./play-live                              # Hot-compile and open DEFREIGN live in Generix desktop
./tools/playtest --balance --turns 160   # Run multi-seed 160-turn automated playtest & balance telemetry
```

## Controls (Gamepad / Keyboard / Mouse)
| Action | Gamepad | Keyboard / Mouse |
|---|---|---|
| Glide 3D camera freely | Left Stick / D-Pad | `W A S D` / Arrows · `1–4` Jump City · `0` Capital · Click Mini-Map/Hex |
| Orbit / tilt / zoom 3D camera (Overland & Live Battles) | Right Stick | `[` `]` orbit · `-` `=` tilt · `Z`/`C` or Wheel zoom · Right-drag |
| Cycle actionable queue / Battle Speed | `LB` / `RB` | `Q` / `E` |
| Circular 6-Wedge Command Wheel / Assign Lt / Vassal | `LT` | `L` / Click Footer |
| Cycle 6 Tactical Lenses (`Clean/Supply/Loyalty/Yields/Diplomacy/Fog`) / Rush-Buy | `RT` | `R` / Click Footer |
| Confirm / Found City / Battle Freeze-Frame Pause / Auto-Play Replay | `A` | `Space` / `J` / Click UI |
| Back / Cancel / Close | `B` | `Esc` / `K` |
| Multi-Page Lisp `Inspect (X)` / Instant Skip | `X` | `X` (`[A]` 3-file kit, `[R]` hot-reload, `[Y]` revert) |
| 6-Tab Empire Ledger (`Canon/Archives/Court/Diplomacy/Victory/Chronicle`) | `Y` | `Y` / `Tab` (`[C]` Gen · `[G]` Gov/Gift · `[L]` Lt/Vassal) |
| End Turn (Simultaneous WeGo Resolution) | `Start` | `Enter` / Click Footer |
| New Campaign / Field Manual / Mute / Vertex Snap / Quick-Save / 5-Slot Archive / Load | `Select` (snap) | `N` · `H`/`?` · `M` · `V` · `F5` · `F6` · `F9` |
