# DEFREIGN — Complete Features & Systems Reference

Detailed systems, visual craft, and performance inventory for **DEFREIGN**. For the high-level overview and quick start, see [README.md](../README.md).

## Historical Serif Typography & Bronze-Lacquer Scroll UI

- **Zero-alloc HiDPI FreeType serif engine:** `DejaVu Serif` Bold / Regular / Italic / Condensed Bold with aligned tabular numerals across all screens.
- **Ornate antique-bronze lacquer frames:** L-shaped gilded corner filigree clasps, brass diamond dividers (`◆`), double-bronze `rotk-bust-alcove` 3D portrait frames, glossy beveled progress troughs, smoked-vellum header ribbons, treasury cartouche, shadowed serif 3D world-space nameplates, and zero-alloc gilded pointer hover-highlight rims.
- **Carved vermilion & jade *hankō* seals:** Season (`SPR/SUM/AUT/WIN`), clickable `ERA I–IV` Imperial Era Medallion, 298 px top-left tactical HUD pills (`CANON/ARCH` research with live `[Z] CONCLAVE`, `URG N/Q(N)` actionable queue, `OMEN/WARN` Astrolabe next-omen, dynamic active Imperial Edicts pill `CANAL/SWEEP/RMNT <N>T`, crimson `WND` rival mandate threat pill), dynastic titles (`LORD/DUKE/KING/EMPEROR`), city prosperity (`MTR/PRF`), supply (`ALLY CONVOY`), combat modifiers (`SCORCH -15%`, `REMOUNT +8%`), contextual hex inspector seals (`RAID/RUIN/FORT/BCN/PORT/HWY/DEPO/HEX`), and War Council honor medallions (`GUARD +6%`, `HONOR +4%`, `NEMESIS +8%`, `BEACON +8%`, `AMBUSH +10%`, `DUELIST +5%`, `BREAKER +8%`, `MARSHAL II`, `VANGUARD I`, `VET I/II`, `OATH +10%`, `ENTRENCH +20%`).
- **Elevated 6-tab Empire Ledger & modals:**
  - **Tab 0 — Imperial Canon:** 5 lane filter pills, Era I–IV jump strip, `[Z]` Scholar Conclave, bidirectional `REQUIRES` / `LEADS TO` tech scholar card.
  - **Tab 1 — Lost Archives & Relic Vault:** `MW+4/EQP/VLT` seals, Ascendancy scholar card, `[G]` Monolith Radar glide, `[P]` Masterwork Relic reforging, `[Z]` Scholar Conclave.
  - **Tab 2 — Mortal Court:** 7 sort pills (`ROLE/CMD/VAL/GUI/STW/LOY/VET`), 25 px officer plaques (`POW/GEN/GOV/LT/CRT`), right-aligned honor badges (`NEM/MST/OATH/V1/V2/I/II/RLC`), `[B]` Imperial Banquet, `[Z]` *Keju* Palace Exam, `[T]` Peach-Garden Sworn Oath Banquet, `[R]` Elder Officer Mentorship, `[U]` Court Rank promotions.
  - **Tab 3 — Diplomacy:** 50 px warlord plaques (`WAR/ALLY/TRDE/VASS/PEAC` + `CONQ/WARD/SCHM/MAGN` + `KIN` + `W N/24`), symmetrical 4×2 action grid (`[P]` Royal Marriage / Reparations Peace, `[C]` Call-to-Arms, `[L]` Vassal Integration, `[R]` Tribute, `[T]` Spy Subversion, `[G]` Silk Gift), `[Z]` Imperial Censorate Counter-Intelligence Sweep.
  - **Tab 4 — Imperial Census:** Victory paths, 25 px commandery plaques (`MTR/PRF/TWN/OUT` + `SIEGE/FEST/SPY/TW/PRT/NET`), 2×2 Imperial Edicts grid (`[G]` Grand Census, `[F]` Tax Jubilee, `[Z]` Foundry Mobilization, `[U]` War-Horse Remounts), Rice & Coin Exchange (`[B]`/`[R]`), `[T]` Grand Canal Corvée.
  - **Tab 5 — Dynasty Chronicle:** 5 filter pills (`ALL/WAR/CITY/DIPLO/EDICT`), 6 mini-seals, animated `48×32` Era Map History Replay with clickable transport controls, empire expansion sparkline, and `[R]` Imperial Annals export.
- **Full input parity:** 100% mouse, keyboard, and Linux evdev gamepad parity across HUD, side-drawers, circular `LT/L` Command Wheel, 3-page `[H/?]` Field Manual, War Council, Trophy Card, City Build Queue, Court Dispatch, 5-Slot Save Manager, Dynasty Setup, and Lisp Doctrine Inspector.

## 0 B/Frame GLisp GPU 3D Engine

- **Performance:** `800×450` early-PS2 / PS1 low-poly 3D engine (`~0.10 ms` overland collector / `~0.05 ms` battle collector, `1.0–2.0 ms` GPU), with automatic CPU software rasterizer fallback.
- **Shaders & atmosphere:** 13 procedural GLSL ES 3.10 shaders with seasonal dynamic ambient color grading, specular sun/frost glints on water, ice, and glazed roofs, animated silk banner sheen, shoreline foam and bathymetry, drifting cloud shadows, sumi-ink vignette, adaptive horizon fog, 4×4 Bayer ordered dithering, and toggleable PS1 vertex snap (`V`).
- **Zero-allocation pipeline:** Pre-allocated GPU uniform/clear buffers, O(N) zero-alloc 16-bit LSB radix sort, cached per-frame camera/projection/fog/z-bias constants, direct-NDC GPU VBO fast-paths across boxes, cones, hex columns, streaks, and sprites, 6-bit deduplicated cliff projection, O(1) occupancy bitsets, exact geometric backface culling, and frustum culling.
- **Verified gates:** `0 B/frame` active 3D consing across all 24 Season×Lens combinations, 4 Era IV arenas, and 4 cultural busts; `0 B` steady-state idle allocation over 500 polls; zero SBCL compiler notes across core and render.

## Regional Architectures & Living World

- **Four regional city styles:**
  - *River Bureaucrats:* Tiered jade pagodas, Lv.2+ vermilion-gold-jade *pailou* archways, Jade Celestial Pagoda Wonder.
  - *Steppe Horse-Lords:* Timber palisades, Grand Khan yurts, twin golden horse-tail *tug* standards, rotating Golden Sun-Wheel Sanctuary Wonder.
  - *Mountain Iron-Smiths:* Basalt ziggurats, glowing foundry chimneys, basalt gate buttresses with braziers, Obsidian Forge Obelisk Wonder.
  - *Marsh Star-Seers:* Celadon observatory spires, floating astrolabe crystals, twin floating astrolabe pillars, counter-tilted Floating Star-Astrolabe Ring Wonder.
- **City evolution & landmarks:** Dusk-reactive keep windows, Winter snow-dusted walls and watchtowers, Pop ≥ 9 Imperial Metropolis bell-towers and *paifang* archways, seasonal Kongming sky-lantern festivals, outer city sprawl, Court Academies, Granaries, arched stone/lacquer Moon Bridges, frontier *Guan* pass gates, harbor piers with cranes, cargo barges, sluice gates, lighthouses with sweeping beams, moored merchant junks, Winter harbor pack-ice, blast-furnace iron mines, coastal sea-stack crags, spinning waterwheel mills, valley butterflies, drifting river lotus lanterns, siege encampments, frontier bandit camps, watchtower wolf-dung signal fires, highway lantern posts, embarked war-junk fleets, entrenched camps, monolith scholar shrines, and battle/duel memorial steles.
- **Seasonal & celestial atmosphere:** Snow-crested mountains, Spring peach/cherry blossoms, Summer fireflies and fishing skiffs, Autumn amber leaves, wheat sheaves, persimmon orchards, migrating geese, mountain eagles, valley cranes, highland river rapids, five wired 3D celestial omens (*Amber Comet*, *Blood Eclipse*, *Pale Aurora*, *Early Frost*, *Jade Spring Rain*) with coupled 3D particle signatures, and ink-wash scroll fog of war.

## Strategy Simulation, Economy & Rival AI

- **WeGo core:** 4 seasonal turns/year (`0.05–0.10 ms/turn`, 120-campaign sim under 0.83 s). Uses even/odd generation BFS, L1 passability/owner/improvement byte tables, O(1) treaty/officer/house lookup tables, static 48×32 neighbor/axial tables, single-pass supply bucketing, and zero-alloc economy passes.
- **Rival personalities & diplomacy:** 5 rival houses with deterministic archetypes (`CONQ`, `WARD`, `SCHM`, `MAGN`), emergent AI-vs-AI wars/alliances/trade/peace, single-hop mutual-defense pacts, royal marriages (`[KIN]`), vassalage and integration, war reparations peace accords, governor subversion and defection, war indemnity plunder, fallen dynasty relic absorption, anti-Wonder coalitions, and Great Power Wonder races with 24-season countdown stakes.
- **City & army tactics:** City prosperity tiers (`Outpost → Commandery Town → Grand Prefecture → Imperial Metropolis`), strategic deposit mastery (`:iron` `+8%` HP, `:horses` `+8%` ATK, `:ley-stone` `+5` Ritual Shock, `:salt-silk` `+10%` Coin), maritime trade winds, counter-espionage shields, seasonal Rice & Coin Exchange, per-city tribute stances (`:light`, `:standard`, `:heavy`), Granary Relief, Grand Census, Tax Jubilees, Arsenal & Foundry Mobilization, War-Horse Remounts, Red Cliffs Fire-Ship ambushes, Guard & Dragon-Banner honors (`3W`/`6W`), allied relief convoys, tactical siege breaching saps, veteran armory refits, entrenched field camps, forced march stance, and field ration requisition.
- **Balance verification:** Tested across 200 full 160-turn cross-culture campaigns (`14,588` turns, `14,465` battles, 0 stalemates, 0 errors, 100% deterministic) with balanced three-way victories (Mandate / Hegemony / Ascendancy) and 86%–92% cross-culture parity.

## Auto-Battler, Arenas & Officer Portraits

- **Deterministic War Council & arenas:** Pre-battle War Council with dual 3D busts, combat power tug-of-war bar, clickable formation hot-swap (`Q`/`E`), strategist auto-counter (`G`), ritual picker (`R`), arms counter-triangle (`Inf > Cav > Rng > Inf · Siege > Gate`), and live 3-preset battle camera (`1`/`2`/`3`). Watch vs. Instant Skip is 100% bit-identical across all seasonal/omen states, terrains, and ambushes.
- **Four 3D arenas:** *Lantern-Lit Stone Ford* (freezes in Winter), *Walled Citadel Siege* (progressive gatehouse cracks/breach embers, scaling ladders, battering rams, counterweight trebuchets, gatehouse HP HUD), *Twin War-Junk Naval Boarding* (synchronized oars, Red Cliffs fire-rafts, grappling ropes), and *Open Valley War-Camps* (command daises, mounted hero generals, pine forest and basalt escarpment bonuses).
- **Combat VFX & duels:** Bombard cannonballs and black-powder smoke, flaming siege arcs, fanned 3-arrow volleys, melee steel sparks, cavalry charge streaks, shaken-morale banner dip, fallen banners and shields, war-drummer wave rings, rotating 3D ritual sigil rings, victory sky-lanterns, mounted 1v1 hero duels with gilded spotlight rings and flaming braziers, and post-battle MVP honor medal cards.
- **3D officer busts & court drama:** 4-culture procedural 3D busts featuring 3-stage aging, winged *futou* astrologer caps, hero scars, court rank collars/plumes/halos, sovereign *mianguan* crowns, censorate cloaks, canal sashes, iron chains of office, sworn-brotherhood sashes, equipped/masterwork relic gems, nemesis scars, and dungeon bars for prisoners of war. Includes 44 systemic court dilemmas (88 paths).

## Sandboxed Lisp Doctrines, Saves & Audio

- **Doctrine editor (`X`):** Multi-page syntax-highlighted S-expression editor with `*read-eval* nil`, live `CUSTOM` status badge, validation & sandbox diagnostics tray, hot-reload (`R`), 3-file starter kit (`A`), and revert (`Y`).
- **v2 S-expression saves:** Hardened `*read-eval* nil` persistence covering all campaign edicts, cooldowns, banner honors, nemesis links, kinships, masterwork relics, court ranks, mastery traits, forts, bridges, bandit camps, forced march, oaths, dispatches, and bit-exact continuation (`F5`/`F9` quick-save, `F6` 5-slot archive).
- **Procedural audio:** 54 zero-asset procedural antiquity PCM SFX cues played over PipeWire (`M` to mute).
