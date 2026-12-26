# DEFREIGN

**Romance of the Three Kingdoms × Civilization II** in early-PS2 / PS1 low-poly 3D (*Ink, Jade & Lacquer* aesthetic), built in Common Lisp on GLisp EGL GPU for [Generix](https://github.com/cl-LILAC/generix). Part of [LILAC](https://github.com/cl-LILAC).

Found a dynasty on a procedural 48×32 hex continent, govern commanderies through four living seasons, recruit and promote mortal officers, edit battle doctrines in live Lisp, and watch prep-only 3D auto-battles resolve simultaneously across the realm.

![Winter overland hex map with frozen river, snow-dusted pines, and an Amber Comet omen](docs/screenshots/overland-winter.webp)

## Four Cultures & a Living Seasonal World

Choose from four asymmetric regional cultures, each with its own starting passive, sculpted 3D city architecture, ceremonial gateways, and Grand Wonder:

- **River Bureaucrats** — Tiered jade pagodas, ceremonial *pailou* archways, Jade Celestial Pagoda Wonder (`+1` supply range, `+10%` Grain).
- **Steppe Horse-Lords** — Timber palisades, Grand Khan yurts, twin golden *tug* standards, Golden Sun-Wheel Sanctuary (`+50G / +20C` raid loot).
- **Mountain Iron-Smiths** — Basalt ziggurats, glowing foundry chimneys, Obsidian Forge Obelisk (`+15%` Stone).
- **Marsh Star-Seers** — Celadon observatory spires, floating astrolabe rings (`+15%` Lore, Turn-1 Omen forecast).

Every year cycles through **Spring, Summer, Autumn, and Winter**. Rivers freeze solid in Winter and during Early Frost omens so banners can march straight across; Spring cherry blossoms, Autumn harvest lanterns, mountain rapids, coastal sea-stacks, river barges, road networks, frontier forts, watchtower signal fires, and bandit encampments populate the continent. Five 3D celestial omens (*Amber Comet*, *Blood Eclipse*, *Pale Aurora*, *Early Frost*, *Jade Spring Rain*) alter strategy and battle rules and can be forecast one turn ahead with the Bronze Astrolabe.

![48×32 procedural Ink, Jade & Lacquer cartographic continent scroll](docs/screenshots/continent-scroll.webp)

## Simultaneous WeGo Strategy & Rival AI

Turns resolve simultaneously (**WeGo**, 4 seasonal turns per year) against five rival cultural houses driven by deterministic warlord personalities (*Warlord Conqueror*, *Iron Warden*, *Court Schemer*, *Silk Magnate*).

- **Commandery growth & logistics:** Develop terraced farms, watchtowers, frontier forts (forward supply depots with `+15%` defensive HP aura), iron mines, river ports, moon bridges, and stone highways (`+1` free redeployment step). Supply lines run visibly across terrain and can be raided by enemy banners or shared through sworn allies.
- **Diplomacy & intrigue:** Negotiate trade pacts, mutual-defense alliances, royal marriages, vassalage, peaceful vassal integration, reparations peace accords, prisoner ransoms, and clandestine governor subversion.
- **Six 3D tactical lenses:** Switch seamlessly between Clean, Supply, Loyalty, Yields, Diplomacy, and Fog views, all rendered in 3D at `0 B/frame`.
- **Three victory paths:** Construct and defend an Imperial Mandate Grand Wonder, win by territorial Hegemony, or complete the Ascendancy archive path.

## Mortal Court, Dual Tech Trees & Relics

- **Dual research trees:** 56 fixed **Imperial Canon** technologies across five lanes plus 9 procedural **Lost Archives** unearthed from ancient monoliths and scholar interrogations, alongside 6 equippable **Relics** that can be reforged into Masterworks.
- **Mortal officers:** Generals, governors, lieutenants, and court scholars age across three portrait stages, rendered as procedural 4-culture 3D busts in bronze alcoves. Officers earn Veteran tiers (`VET I/II`), evolve mastery traits (*Peerless Duelist*, *Siege Breaker*, *Grand Steward*), receive Court Rank promotions, forge Sworn Brotherhood oaths, mentor younger officers, or sit in dungeons as prisoners of war.
- **Imperial edicts & dilemmas:** Manage the realm from the mouse- and controller-friendly 6-tab **Empire Ledger** (Canon, Archives, Court, Diplomacy, Census & Edicts, Chronicle & Replay), seasonal rice/coin exchange, court banquets, *Keju* palace exams, Grand Canal corvées, and 44 systemic court dilemmas.

## Prep-Only 3D Auto-Battles & Mounted Duels

When banners clash, you plan in the **War Council** — choosing formations (`Q`/`E` or strategist auto-counter), battle rituals (`R`), and reading terrain, season, omen, and honor modifiers — then watch the battle unfold or skip straight to the result. **Watching and skipping are bit-identical.**

![Lantern-lit stone ford 3D auto-battle with mounted generals, ritual sigil, and arrow volleys](docs/screenshots/battle-ford.webp)

Four seasonal 3D arenas (*Lantern-Lit Stone Ford*, *Walled Citadel Siege*, *Twin War-Junk Naval Boarding*, and *Open Valley War-Camps*) host Era I–IV combined-arms squads, battering rams, trebuchets, black-powder bombards, ritual sigil rings, mounted 1v1 hero duels, and freeze-frame camera orbit (`Space`).

## Live-Editable Lisp Doctrines

Press `X` anywhere to open the sandboxed multi-page S-expression doctrine editor (`*read-eval* nil`) with syntax highlighting, live validation diagnostics, and hot-reload. Custom doctrines drive tactical counter-formations and AI priorities, and persist alongside full state in hardened v2 S-expression saves (`F5`/`F9` quick-save, `F6` 5-slot archive). Fifty-four procedural zero-asset PCM cues provide antiquity audio via PipeWire (`M` to mute).

## Architecture

| System | Responsibility |
|---|---|
| `defreign/core` | Deterministic 48×32 WeGo simulation, rival AI, dual tech trees, mortal court, doctrines, and auto-battler (`src/data`, `doctrines`, `world`, `battle`, `sim`). Zero UI or GPU dependencies. |
| `defreign/render` | Early-PS2 / PS1 low-poly 3D rasterizer, 4×4 Bayer dithering, optional vertex snap, overland/battle/bust builders, and headless visual harness (`src/raster`, `scene`, `harness`). |
| `defreign/generix` | GLisp EGL GPU 3D backend (13 GLSL ES 3.10 shaders, `800×450`, automatic CPU fallback), historical serif scroll HUD, PipeWire procedural SFX, and Linux evdev gamepad client (`src/gpu`, `client/`). |

Active 3D rendering and steady-state idle polling are verified at **`0 B/frame`** allocation, with zero SBCL compiler notes across core and render. For the exhaustive breakdown of mechanics, UI chrome, visual landmarks, and simulation telemetry, see [docs/FEATURES.md](docs/FEATURES.md).

## Running & Testing

```sh
./play-live                                             # Hot-compile and open DEFREIGN live in Generix desktop
./check                                                 # Headless rules, 0 B/frame 3D visual gate, determinism & save/load suite
./tools/compile-check                                   # Headless Generix worker compile-check + 54 procedural WAV cues
./tools/playtest --benchmark                            # Active 3D Overland/Battle ms & B/frame + WeGo sim telemetry
./tools/playtest --balance --culture all --count 50     # 200-campaign 4-culture 160-turn Monte Carlo balance matrix
./tools/playtest --export-scroll map.webp --turns 56    # Export 48×32 Ink/Jade/Lacquer cartographic continent scroll
```

## Controls

| Action | Gamepad | Keyboard / Mouse |
|---|---|---|
| Pan 3D camera / jump cities | Left Stick / D-Pad | `W A S D` / Arrows · `1–4` Cities · `0` Capital · Click Mini-Map/Hex |
| Orbit / tilt / zoom 3D camera | Right Stick | `[` `]` orbit · `-` `=` tilt · `Z`/`C` or Wheel zoom · Right-drag |
| Cycle actionable queue / battle speed | `LB` / `RB` | `Q` / `E` |
| Circular 6-wedge Command Wheel / Lt / Vassal | `LT` | `L` / Click Footer |
| Cycle 6 Tactical Lenses / Rush-Buy | `RT` | `R` / Click Footer |
| Confirm / Found City / Battle Pause / Replay | `A` | `Space` / `J` / Click UI (`F` Toggle Garrisoned Banner/City) |
| Back / Cancel / Close | `B` | `Esc` / `K` |
| Lisp Doctrine `Inspect (X)` / Instant Skip | `X` | `X` (`A` 3-file kit, `R` hot-reload, `Y` revert) |
| 6-Tab Empire Ledger | `Y` | `Y` / `Tab` (`C` Gen · `G` Gov/Gift · `U` Rank · `L` Lt/Vassal) |
| End Turn (WeGo Resolution) | `Start` | `Enter` / Click Footer |
| City & Banner Tactics | `LT` Radial | `G` Mandate/Entrench · `U` Forced March · `B` Granary/Rations · `P` Refit · `T` Tribute/Pave |
| Campaign / Help / Audio / Snap / Saves | `Select` (snap) | `N` New · `H`/`?` Manual · `M` Mute · `V` Snap · `F5`/`F6`/`F9` Saves |
