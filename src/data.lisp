;;;; S-expression world data for DEFREIGN: Imperial Canon (56 techs),
;;;; procedural Lost Archives, 5 Core Arms x 4 Eras, 6 Iconic Formations,
;;;; 4 Regional Cultures, Governor Mandates, Omens, Rituals, and Relics.
(defpackage :defreign.data
  (:use :cl)
  (:export
   ;; Deterministic PRNG
   :rng :make-rng* :rng-state :next-u32 :rng-range :rng-pick :rng-chance
   ;; Structs & lookups
   :tech-def :tech-id :tech-name :tech-tree :tech-era :tech-lane :tech-cost :tech-prereqs :tech-unlocks :tech-summary
   :*canon-techs* :*archive-techs* :find-tech :canon-techs-by-lane
   :unit-def :unit-id :unit-name :unit-arm :unit-era :unit-hp :unit-atk :unit-def :unit-range :unit-speed :unit-cost-stone :unit-cost-coin :unit-tech :unit-deposit
   :*unit-defs* :find-unit :best-unit-for-arm
   :formation-def :formation-id :formation-name :formation-counters :formation-atk :formation-def-mult :formation-flank :formation-bridge :formation-slots :formation-summary :formation-sexpr
   :*formations* :find-formation
   :culture-def :culture-id :culture-name :culture-color :culture-trim :culture-terrain :culture-formation :culture-doctrine-sexpr :culture-summary
   :*cultures* :find-culture
   :mandate-def :mandate-id :mandate-name :mandate-tribute :mandate-summary :mandate-sexpr
   :*mandates* :find-mandate
   :omen-def :omen-id :omen-name :omen-seasons :omen-ritual-mod :omen-loyalty-mod :omen-ruin-mod :omen-dispatch :omen-sexpr
   :*omens* :find-omen
   :ritual-def :ritual-id :ritual-name :ritual-summary :ritual-sexpr
   :*rituals* :find-ritual
   :relic-def :relic-id :relic-name :relic-cmd :relic-val :relic-gui :relic-stw :relic-scout :relic-ambition-drift :relic-lore :relic-sexpr
   :*relics* :find-relic
   :build-def :build-id :build-name :build-kind :build-cost :build-tech :build-summary
   :*build-defs* :find-build
   :*seasons* :next-season :season-label
   :*officer-surnames* :*officer-given-names* :*officer-traits* :*city-names*
   :format-sexpr-pretty))
(in-package :defreign.data)

;;; ==================== DETERMINISTIC PRNG ====================
(defstruct (rng (:constructor %make-rng))
  (state 1 :type (unsigned-byte 32)))

(defun make-rng* (seed)
  (let ((s (logand #xffffffff (if (zerop (logand #xffffffff seed)) #x9e3779b9 seed))))
    (%make-rng :state s)))

(defun next-u32 (r)
  (declare (type rng r))
  (let ((x (rng-state r)))
    (declare (type (unsigned-byte 32) x))
    (setf x (logand #xffffffff (logxor x (ash x 13))))
    (setf x (logand #xffffffff (logxor x (ash x -17))))
    (setf x (logand #xffffffff (logxor x (ash x 5))))
    (setf (rng-state r) (if (zerop x) 1 x))
    x))

(defun rng-range (r lo hi)
  "Uniform integer in [LO, HI)."
  (if (<= hi lo) lo (+ lo (mod (next-u32 r) (- hi lo)))))

(defun rng-pick (r seq)
  (let ((n (length seq)))
    (when (plusp n) (elt seq (rng-range r 0 n)))))

(defun rng-chance (r pct)
  (< (rng-range r 0 100) pct))

;;; ==================== SEASONS ====================
(defparameter *seasons* #(:spring :summer :autumn :winter))

(defun next-season (s)
  (ecase s (:spring :summer) (:summer :autumn) (:autumn :winter) (:winter :spring)))

(defun season-label (s)
  (ecase s (:spring "Spring") (:summer "Summer") (:autumn "Autumn") (:winter "Winter")))

;;; ==================== IMPERIAL CANON (56 TECHS: 4 ERAS x 4 LANES) ====================
(defstruct (tech-def (:conc-name tech-))
  id name tree era lane cost prereqs unlocks summary)

(defun mk-tech (id name tree era lane cost prereqs unlocks summary)
  (make-tech-def :id id :name name :tree tree :era era :lane lane :cost cost
                 :prereqs prereqs :unlocks unlocks :summary summary))

(defparameter *canon-techs*
  (list
   ;; ---- MARTIAL LANE (14 techs) ----
   (mk-tech :bronze-phalanx "Bronze Phalanx" :canon 1 :martial 20 nil '(:bronze-spear :tortoise-shell) "Locks bronze spear shields and Tortoise formation.")
   (mk-tech :composite-bows "Composite Bows" :canon 1 :martial 24 '(:bronze-phalanx) '(:composite-bow) "Laminated horn bows with longer bridge volleys.")
   (mk-tech :spoke-chariots "Spoked Chariots" :canon 1 :martial 28 '(:bronze-phalanx) '(:bronze-chariot :iron-wedge) "Bronze war-chariots and Iron Wedge shock charge.")
   (mk-tech :timber-rams "Timber Siege Rams" :canon 1 :martial 32 '(:bronze-phalanx) '(:timber-ram) "Covered battering rams for storming palisade gates.")
   (mk-tech :iron-forging "Iron Forging" :canon 2 :martial 45 '(:spoke-chariots) '(:iron-halberd) "Iron halberds cut cavalry charges; requires Iron.")
   (mk-tech :repeating-crossbows "Repeating Crossbows" :canon 2 :martial 52 '(:composite-bows :iron-forging) '(:repeating-crossbow) "+25% wall and ford volley cadence.")
   (mk-tech :stirrups-barding "Stirrups & Barding" :canon 2 :martial 56 '(:iron-forging) '(:heavy-lancer :crane-wing) "Heavy armored lancers and Crane Wing counters.")
   (mk-tech :counterweight-siege "Counterweight Siege" :canon 3 :martial 78 '(:timber-rams :iron-forging) '(:trebuchet) "Trebuchets shatter Lv.2-3 stone walls before assault.")
   (mk-tech :imperial-drills "Imperial Drills" :canon 3 :martial 84 '(:stirrups-barding) '(:imperial-guard :fish-scale) "Disciplined Guard infantry and +15% army morale.")
   (mk-tech :steppe-archery "Mounted Archery" :canon 3 :martial 86 '(:stirrups-barding :repeating-crossbows) '(:horse-archer :crescent-net) "Skirmishing horse-archers and Crescent Net envelopment.")
   (mk-tech :siege-towers "Mobile Siege Towers" :canon 3 :martial 92 '(:counterweight-siege) '(:siege-tower) "Bypasses wall defenses during city storms.")
   (mk-tech :black-powder-tubes "Fire-Lance Tubes" :canon 4 :martial 120 '(:repeating-crossbows :imperial-drills) '(:fire-lancer) "Early black powder fire-lances shock cavalry morale.")
   (mk-tech :bronze-bombards "Bronze Bombards" :canon 4 :martial 132 '(:siege-towers :black-powder-tubes) '(:bombard) "Heavy gunpowder cannons demolish stone gates.")
   (mk-tech :bastion-doctrine "Bastion Pike & Shot" :canon 4 :martial 145 '(:black-powder-tubes :imperial-drills) '(:bastion-pike :dragoon) "Combined-arms Era IV doctrine across all 5 arms.")

   ;; ---- CIVIC & INFRASTRUCTURE LANE (14 techs) ----
   (mk-tech :terraced-granaries "Terraced Granaries" :canon 1 :civic 18 nil '(:terraced-farm :granary) "+2 Grain on farms; extends Supply Tether +1 hex.")
   (mk-tech :quarry-masonry "Quarry Masonry" :canon 1 :civic 24 '(:terraced-granaries) '(:iron-mine :citadel-walls) "Unlocks mines and stone city ramparts.")
   (mk-tech :river-barges "River Barges" :canon 1 :civic 28 '(:terraced-granaries) '(:river-port :embark-river) "Port cities auto-embark Banner Armies onto rivers.")
   (mk-tech :timber-bridges "Timber Bridges" :canon 1 :civic 30 '(:quarry-masonry) '(:stone-road) "Roads span rivers year-round without waiting for Winter ice.")
   (mk-tech :stone-causeways "Stone Causeways" :canon 2 :civic 46 '(:timber-bridges) '(:mud-immunity) "Halves Spring Mud movement penalties along roads.")
   (mk-tech :war-junks "Coastal War-Junks" :canon 2 :civic 52 '(:river-barges) '(:embark-sea) "Enables Port Embarkation across inland seas.")
   (mk-tech :crop-rotation "Four-Season Rotation" :canon 2 :civic 54 '(:terraced-granaries :stone-causeways) '(:harvest-boost) "+25% Autumn Granary harvest refill.")
   (mk-tech :signal-watchtowers "Signal Watchtowers" :canon 2 :civic 58 '(:quarry-masonry) '(:watchtower :frontier-fort) "Expands scouting vision and anchors frontier supply.")
   (mk-tech :grand-canals "Grand Canal Works" :canon 3 :civic 82 '(:stone-causeways :war-junks) '(:supply-plus-2) "Extends Grain Supply Tether range by +2 hexes.")
   (mk-tech :iron-plows "Cast-Iron Plows" :canon 3 :civic 86 '(:crop-rotation :iron-forging) '(:pop-growth-boost) "+1 Grain and +1 Stone on all worked commandery farms.")
   (mk-tech :star-fortifications "Bastion Citadel Walls" :canon 3 :civic 94 '(:signal-watchtowers) '(:wall-lv3) "Reinforces cities to Lv.3 stone walls (+45% Gate HP).")
   (mk-tech :imperial-foundry "Imperial Foundry" :canon 4 :civic 122 '(:grand-canals :iron-plows) '(:grand-wonder) "Unlocks construction of the Mandate of Heaven Grand Wonder.")
   (mk-tech :deep-water-fleets "Deep-Sea Fleet Yards" :canon 4 :civic 128 '(:war-junks :grand-canals) '(:naval-speed) "+1 water movement and stronger deck auto-battles.")
   (mk-tech :dynastic-highways "Dynastic Post Roads" :canon 4 :civic 140 '(:imperial-foundry :stone-causeways) '(:supply-plus-3) "Empire-wide rapid marches and unbroken grain logistics.")

   ;; ---- STATECRAFT & COURT LANE (14 techs) ----
   (mk-tech :commandery-seals "Commandery Seals" :canon 1 :statecraft 20 nil '(:governor-mandates) "Appoint Governors to run frontier queues and defense.")
   (mk-tech :coin-minting "Standard Coinage" :canon 1 :statecraft 24 '(:commandery-seals) '(:tax-boost) "+20% Coin revenue for officer stipends and treaties.")
   (mk-tech :regional-academies "Regional Academies" :canon 1 :statecraft 28 '(:commandery-seals) '(:academy) "Surfaces higher-stat officers and protégés.")
   (mk-tech :diplomatic-envoys "Bamboo-Slip Envoys" :canon 1 :statecraft 32 '(:coin-minting) '(:treaty-alliance) "Unlocks formal Alliances and Trade compacts.")
   (mk-tech :circuit-inspectors "Circuit Inspectors" :canon 2 :statecraft 48 '(:commandery-seals :regional-academies) '(:reveal-ambition) "Reveals hidden Ambition and warns 2 turns before revolts.")
   (mk-tech :salt-monopoly "Salt & Silk Monopoly" :canon 2 :statecraft 52 '(:coin-minting) '(:deposit-coin) "+12 Coin per worked Salt/Silk deposit.")
   (mk-tech :officer-stipends "Hereditary Stipends" :canon 2 :statecraft 56 '(:circuit-inspectors) '(:loyalty-stabilize) "Slows Loyalty decay and improves prisoner persuasion.")
   (mk-tech :merit-exams "Imperial Examinations" :canon 3 :statecraft 80 '(:regional-academies :circuit-inspectors) '(:lore-boost) "+25% Lore generation across cities with Academies.")
   (mk-tech :imperial-bureaucracy "Imperial Bureaucracy" :canon 3 :statecraft 86 '(:officer-stipends) '(:gov-bureaucracy) "Government Reform: +20% Coin, -25% Governor revolt drift.")
   (mk-tech :vassal-oaths "Fealty & Vassal Oaths" :canon 3 :statecraft 92 '(:diplomatic-envoys :imperial-bureaucracy) '(:vassal-treaty) "Weakened rival houses can swear vassalage toward Hegemony.")
   (mk-tech :war-commissariat "War Commissariat" :canon 3 :statecraft 96 '(:imperial-bureaucracy :grand-canals) '(:upkeep-cut) "-25% Coin upkeep on standing Banner Armies.")
   (mk-tech :mandate-charter "Mandate Charter" :canon 4 :statecraft 124 '(:vassal-oaths) '(:hegemony-discount) "Reduces Hegemony victory threshold by 10%.")
   (mk-tech :grand-chancellery "Grand Chancellery" :canon 4 :statecraft 134 '(:merit-exams :imperial-bureaucracy) '(:extra-mandate) "Governors yield +15% tribute with zero Loyalty penalty.")
   (mk-tech :celestial-accord "Celestial Accord" :canon 4 :statecraft 146 '(:mandate-charter :grand-chancellery) '(:score-multiplier) "Doubles Dynastic Score from Wonders, Relics, and Peace.")

   ;; ---- OMEN & LORE LANE (14 techs) ----
   (mk-tech :bronze-astrolabe "Bronze Astrolabe" :canon 1 :omen 22 nil '(:omen-forecast :war-drummer) "Forecasts next season's Celestial Omen 1 turn early.")
   (mk-tech :incense-braziers "Incense & Divination" :canon 1 :omen 26 '(:bronze-astrolabe) '(:ritual-charge-1) "Generates Omen charge for Ritualist Lieutenants.")
   (mk-tech :ruin-surveying "Antiquarian Surveys" :canon 1 :omen 30 '(:bronze-astrolabe) '(:ruin-bonus) "Speeds excavation of Ancient Monoliths into Lost Archives.")
   (mk-tech :river-ambush-lore "Mist & Reed Stratagems" :canon 1 :omen 34 '(:incense-braziers) '(:river-ambush) "Unlocks River Ambush formation and forest Guile bonus.")
   (mk-tech :wind-calling "Wind-Calling Rites" :canon 2 :omen 50 '(:incense-braziers) '(:wind-fire :battle-fog :astrologer) "Unlocks Astrologers and Wind-Fire / Battle-Fog battle rituals.")
   (mk-tech :frost-invocations "Winter Ford Rites" :canon 2 :omen 54 '(:wind-calling) '(:freeze-ford) "Unlocks Freeze Ford ritual and cuts Winter attrition in half.")
   (mk-tech :ley-quarrying "Ley-Stone Quarrying" :canon 2 :omen 58 '(:ruin-surveying :quarry-masonry) '(:ley-yield) "Harvests +6 Lore and +1 Ritual charge from Ley-Stone hexes.")
   (mk-tech :relic-sanctuaries "Relic Sanctuaries" :canon 3 :omen 82 '(:ley-quarrying :wind-calling) '(:city-relic-slot) "Allows cities to socket Ancient Relics for commandery auras.")
   (mk-tech :star-cartography "Star-Charting" :canon 3 :omen 88 '(:bronze-astrolabe :ruin-surveying) '(:star-seer) "Upgrades Astrologers to Star-Seers (+15% ritual impact).")
   (mk-tech :soothing-chants "Chants of Calm Iron" :canon 3 :omen 92 '(:wind-calling :officer-stipends) '(:soothe-panic) "Unlocks Soothe Panic ritual; rallies wavering banners.")
   (mk-tech :scholar-interrogation "Cipher Translation" :canon 3 :omen 98 '(:ruin-surveying :merit-exams) '(:captive-archive) "Captured rival officers can reveal Lost Archive nodes.")
   (mk-tech :omen-warding "Imperial Omen Wards" :canon 4 :omen 126 '(:relic-sanctuaries :star-cartography) '(:omen-shield) "Shields your court from negative Omen Loyalty penalties.")
   (mk-tech :arch-divination "Arch-Divination" :canon 4 :omen 136 '(:star-cartography :omen-warding) '(:arch-diviner) "Era IV Arch-Diviners channel amplified battle rituals.")
   (mk-tech :archive-synthesis "Archive Synthesis" :canon 4 :omen 150 '(:arch-divination :scholar-interrogation) '(:ascendancy-bridge) "Bridges Imperial Canon with Lost Archives for Ascendancy Victory.")))

(defparameter *archive-techs*
  (list
   (mk-tech :mirror-optics "Mirror-Glass Optics" :archive 1 :omen 40 nil '(:scout-plus-2) "Excavated Monolith: +2 hex scouting & reveals Ambush zones.")
   (mk-tech :sunken-pilings "Sunken Ice-Pilings" :archive 1 :civic 44 nil '(:deep-bridges) "Excavated Monolith: build permanent bridges across deep rivers.")
   (mk-tech :salt-iron-chariots "Salt-Iron Chariots" :archive 2 :martial 68 nil '(:salt-iron-chariot) "Excavated Ruin: armored anti-cavalry chariots immune to mud.")
   (mk-tech :ashen-wind-sails "Ashen Wind Sails" :archive 2 :omen 72 nil '(:wind-double) "Coastal Ruin: +1 barge movement and stronger Wind-Fire volleys.")
   (mk-tech :whispering-granaries "Whispering Granaries" :archive 2 :civic 64 nil '(:grain-preserve) "Monolith Vault: halves grain loss under siege or cut supply.")
   (mk-tech :river-dragon-marines "River-Dragon Barges" :archive 3 :martial 90 nil '(:river-dragon-marine) "Sunken Port: elite amphibious marine squads for ford & sea battles.")
   (mk-tech :blood-bronze-plates "Blood-Bronze Lamellar" :archive 3 :martial 96 nil '(:armor-plus-15) "Ancient Kiln: +15% squad HP across all Infantry and Cavalry.")
   (mk-tech :eclipsed-banners "Eclipsed Banner Rites" :archive 3 :omen 94 nil '(:ritual-morale-shock) "Star Ruin: Battle Rituals inflict extra enemy morale shock.")
   (mk-tech :crown-of-silent-star "Crown of the Silent Star" :archive 4 :omen 160 '(:archive-synthesis) '(:ascendancy-victory) "Capstone Breakthrough: Unites 3 Lost Archives + Canon for Ascendancy Victory.")))

(defparameter *tech-def-ht*
  (let ((ht (make-hash-table :test 'eq :size 96)))
    (dolist (td *canon-techs*)   (setf (gethash (tech-id td) ht) td))
    (dolist (td *archive-techs*) (setf (gethash (tech-id td) ht) td))
    ht))

(defun find-tech (id)
  (declare (optimize (speed 3) (safety 1)))
  (gethash id *tech-def-ht*))

(defun canon-techs-by-lane (lane)
  (remove-if-not (lambda (td) (eq (tech-lane td) lane)) *canon-techs*))

;;; ==================== 5 CORE ARMS x 4 ERAS + LOST ARCHIVE SPECIALS ====================
(defstruct (unit-def (:conc-name unit-))
  id name arm
  (era 1 :type fixnum)
  (hp 100 :type fixnum)
  (atk 16 :type fixnum)
  (def 16 :type fixnum)
  (range 1 :type fixnum)
  (speed 2 :type fixnum)
  (cost-stone 0 :type fixnum)
  (cost-coin 0 :type fixnum)
  tech deposit)

(defparameter *unit-defs*
  (list
   ;; Infantry
   (make-unit-def :id :bronze-spear :name "Bronze Spearmen" :arm :infantry :era 1 :hp 100 :atk 16 :def 18 :range 1 :speed 2 :cost-stone 28 :cost-coin 15 :tech nil :deposit nil)
   (make-unit-def :id :iron-halberd :name "Iron Halberdiers" :arm :infantry :era 2 :hp 130 :atk 23 :def 24 :range 1 :speed 2 :cost-stone 40 :cost-coin 24 :tech :iron-forging :deposit :iron)
   (make-unit-def :id :imperial-guard :name "Imperial Guard" :arm :infantry :era 3 :hp 165 :atk 30 :def 32 :range 1 :speed 2 :cost-stone 56 :cost-coin 36 :tech :imperial-drills :deposit :iron)
   (make-unit-def :id :bastion-pike :name "Bastion Pikemen" :arm :infantry :era 4 :hp 195 :atk 36 :def 40 :range 1 :speed 2 :cost-stone 70 :cost-coin 48 :tech :bastion-doctrine :deposit :iron)
   ;; Ranged
   (make-unit-def :id :composite-bow :name "Composite Bowmen" :arm :ranged :era 1 :hp 80 :atk 18 :def 10 :range 5 :speed 2 :cost-stone 26 :cost-coin 16 :tech nil :deposit nil)
   (make-unit-def :id :repeating-crossbow :name "Repeating Crossbows" :arm :ranged :era 2 :hp 95 :atk 27 :def 14 :range 5 :speed 2 :cost-stone 38 :cost-coin 26 :tech :repeating-crossbows :deposit nil)
   (make-unit-def :id :fire-lancer :name "Fire-Lancers" :arm :ranged :era 4 :hp 125 :atk 42 :def 20 :range 4 :speed 2 :cost-stone 64 :cost-coin 46 :tech :black-powder-tubes :deposit :iron)
   ;; Cavalry
   (make-unit-def :id :bronze-chariot :name "Bronze Chariots" :arm :cavalry :era 1 :hp 110 :atk 24 :def 14 :range 1 :speed 4 :cost-stone 36 :cost-coin 22 :tech :spoke-chariots :deposit :horses)
   (make-unit-def :id :heavy-lancer :name "Heavy Lancers" :arm :cavalry :era 2 :hp 145 :atk 34 :def 22 :range 1 :speed 4 :cost-stone 50 :cost-coin 34 :tech :stirrups-barding :deposit :horses)
   (make-unit-def :id :horse-archer :name "Steppe Horse-Archers" :arm :cavalry :era 3 :hp 135 :atk 36 :def 20 :range 4 :speed 4 :cost-stone 58 :cost-coin 40 :tech :steppe-archery :deposit :horses)
   (make-unit-def :id :dragoon :name "Imperial Dragoons" :arm :cavalry :era 4 :hp 165 :atk 46 :def 28 :range 3 :speed 4 :cost-stone 72 :cost-coin 54 :tech :bastion-doctrine :deposit :horses)
   ;; Siege
   (make-unit-def :id :timber-ram :name "Timber Ram" :arm :siege :era 1 :hp 135 :atk 22 :def 22 :range 1 :speed 1 :cost-stone 38 :cost-coin 18 :tech :timber-rams :deposit nil)
   (make-unit-def :id :trebuchet :name "Trebuchet" :arm :siege :era 3 :hp 120 :atk 40 :def 14 :range 7 :speed 1 :cost-stone 62 :cost-coin 36 :tech :counterweight-siege :deposit nil)
   (make-unit-def :id :bombard :name "Bronze Bombard" :arm :siege :era 4 :hp 140 :atk 58 :def 18 :range 7 :speed 1 :cost-stone 82 :cost-coin 56 :tech :bronze-bombards :deposit :iron)
   ;; Support / Ritualist
   (make-unit-def :id :war-drummer :name "War Drummers" :arm :ritualist :era 1 :hp 85 :atk 10 :def 12 :range 3 :speed 2 :cost-stone 24 :cost-coin 18 :tech nil :deposit nil)
   (make-unit-def :id :astrologer :name "Court Astrologers" :arm :ritualist :era 2 :hp 95 :atk 16 :def 14 :range 5 :speed 2 :cost-stone 36 :cost-coin 32 :tech :wind-calling :deposit nil)
   (make-unit-def :id :star-seer :name "Star-Seers" :arm :ritualist :era 3 :hp 110 :atk 24 :def 18 :range 6 :speed 2 :cost-stone 52 :cost-coin 44 :tech :star-cartography :deposit :ley-stone)
   (make-unit-def :id :arch-diviner :name "Arch-Diviners" :arm :ritualist :era 4 :hp 130 :atk 32 :def 22 :range 6 :speed 2 :cost-stone 68 :cost-coin 58 :tech :arch-divination :deposit :ley-stone)
   ;; Lost Archive Specials
   (make-unit-def :id :salt-iron-chariot :name "Salt-Iron Chariots" :arm :cavalry :era 2 :hp 165 :atk 38 :def 28 :range 1 :speed 4 :cost-stone 55 :cost-coin 38 :tech :salt-iron-chariots :deposit nil)
   (make-unit-def :id :river-dragon-marine :name "River-Dragon Marines" :arm :infantry :era 3 :hp 170 :atk 34 :def 30 :range 2 :speed 3 :cost-stone 58 :cost-coin 40 :tech :river-dragon-marines :deposit nil)))

(defparameter *unit-def-ht*
  (let ((ht (make-hash-table :test 'eq :size 32)))
    (dolist (u *unit-defs*) (setf (gethash (unit-id u) ht) u))
    ht))

(defun find-unit (id)
  (declare (optimize (speed 3) (safety 1)))
  (gethash id *unit-def-ht*))

(defparameter *units-infantry-desc*
  (sort (remove-if-not (lambda (u) (eq (unit-arm u) :infantry)) *unit-defs*) #'> :key #'unit-era))
(defparameter *units-cavalry-desc*
  (sort (remove-if-not (lambda (u) (eq (unit-arm u) :cavalry)) *unit-defs*) #'> :key #'unit-era))
(defparameter *units-ranged-desc*
  (sort (remove-if-not (lambda (u) (eq (unit-arm u) :ranged)) *unit-defs*) #'> :key #'unit-era))
(defparameter *units-siege-desc*
  (sort (remove-if-not (lambda (u) (eq (unit-arm u) :siege)) *unit-defs*) #'> :key #'unit-era))
(defparameter *units-ritualist-desc*
  (sort (remove-if-not (lambda (u) (eq (unit-arm u) :ritualist)) *unit-defs*) #'> :key #'unit-era))

(defun best-unit-for-arm (arm known-techs)
  (declare (optimize (speed 3) (safety 1)))
  (let ((bucket (case arm
                  (:infantry  *units-infantry-desc*)
                  (:cavalry   *units-cavalry-desc*)
                  (:ranged    *units-ranged-desc*)
                  (:siege     *units-siege-desc*)
                  (:ritualist *units-ritualist-desc*)
                  (t nil))))
    (dolist (u bucket nil)
      (let ((ut (unit-tech u)))
        (when (or (null ut)
                  (dolist (kt known-techs nil)
                    (when (eq kt ut) (return t))))
          (return u))))))

;;; ==================== 6 ICONIC FORMATIONS ====================
(defstruct (formation-def (:conc-name formation-))
  id name counters
  (atk 1f0 :type single-float)
  (def-mult 1f0 :type single-float)
  (flank 1f0 :type single-float)
  (bridge 1f0 :type single-float)
  slots summary sexpr)

(defparameter *formations*
  (list
   (make-formation-def
    :id :crane-wing :name "Crane Wing" :counters :iron-wedge
    :atk 1.02f0 :def-mult 1.24f0 :flank 1.15f0 :bridge 1.15f0
    :slots '((-110 . -90) (-80 . 0) (-110 . 90) (-200 . -65) (-200 . 65) (-255 . 0))
    :summary "+24% Flank Defense · Counters Iron Wedge · Strong on bridges."
    :sexpr "(defformation crane-wing
  (:counters :iron-wedge)
  (:modifiers (:flank-def +0.24 :bridge-hold +0.15))
  (:slots (:front-left :spear) (:front-core :spear) (:front-right :cav)
          (:rear-left :bow) (:rear-right :siege) (:command :ritualist))
  (:auto-doctrine
    (when (and (enemy-formation? foe :iron-wedge) (ritual-ready? army))
      (channel-ritual-at (clash-center) :trigger-morale 0.75))))")
   (make-formation-def
    :id :iron-wedge :name "Iron Wedge" :counters :fish-scale
    :atk 1.28f0 :def-mult 0.90f0 :flank 0.95f0 :bridge 0.95f0
    :slots '((-55 . 0) (-105 . -55) (-105 . 55) (-165 . -95) (-165 . 95) (-230 . 0))
    :summary "+28% Shock Charge · Counters Fish Scale · Breaks thin lines."
    :sexpr "(defformation iron-wedge
  (:counters :fish-scale)
  (:modifiers (:shock-atk +0.28 :def -0.10))
  (:auto-doctrine
    (when (enemy-line-thin? foe)
      (commit-cavalry-spearhead army))))")
   (make-formation-def
    :id :tortoise-shell :name "Tortoise Shell" :counters :crescent-net
    :atk 0.90f0 :def-mult 1.38f0 :flank 0.90f0 :bridge 1.20f0
    :slots '((-115 . -45) (-115 . 0) (-115 . 45) (-175 . -35) (-175 . 35) (-235 . 0))
    :summary "-38% Ranged & Siege Damage · Counters Crescent Net · Ideal for storms."
    :sexpr "(defformation tortoise-shell
  (:counters :crescent-net)
  (:modifiers (:shield-def +0.38 :arrow-resist +0.45))
  (:auto-doctrine
    (hold-shields-until (gate-breached? arena))))")
   (make-formation-def
    :id :fish-scale :name "Fish Scale" :counters :tortoise-shell
    :atk 1.14f0 :def-mult 1.12f0 :flank 1.05f0 :bridge 1.05f0
    :slots '((-85 . -55) (-85 . 55) (-145 . 0) (-200 . -80) (-200 . 80) (-255 . 0))
    :summary "Balanced Core · +14% Atk & +12% Def · Counters Tortoise Shell."
    :sexpr "(defformation fish-scale
  (:counters :tortoise-shell)
  (:modifiers (:atk +0.14 :def +0.12 :morale-hold +0.15))
  (:auto-doctrine (rotate-fresh-frontline army)))")
   (make-formation-def
    :id :crescent-net :name "Crescent Net" :counters :river-ambush
    :atk 1.18f0 :def-mult 0.98f0 :flank 1.26f0 :bridge 1.00f0
    :slots '((-80 . -115) (-135 . 0) (-80 . 115) (-190 . -70) (-190 . 70) (-250 . 0))
    :summary "Enveloping Wings · +26% Volley & Flank · Counters River Ambush."
    :sexpr "(defformation crescent-net
  (:counters :river-ambush)
  (:modifiers (:flank +0.26 :volley +0.22))
  (:auto-doctrine (envelop-exposed-wings army foe)))")
   (make-formation-def
    :id :river-ambush :name "River Ambush" :counters :crane-wing
    :atk 1.24f0 :def-mult 0.94f0 :flank 1.32f0 :bridge 1.25f0
    :slots '((-65 . -120) (-65 . 120) (-145 . 0) (-200 . -95) (-200 . 95) (-255 . 0))
    :summary "Guile First-Strike · Counters Crane Wing · Lethal at fords & woods."
    :sexpr "(defformation river-ambush
  (:counters :crane-wing)
  (:modifiers (:first-strike +0.32 :ford-bonus +0.25))
  (:auto-doctrine
    (when (or (terrain-ford? arena) (terrain-forest? arena))
      (spring-flank-ambush army))))")))

(defun find-formation (id)
  (declare (optimize (speed 3) (safety 1)))
  (dolist (f *formations* (first *formations*))
    (when (eq (formation-id f) id) (return f))))

;;; ==================== 4 PROCEDURAL REGIONAL CULTURES ====================
(defstruct (culture-def (:conc-name culture-))
  id name color trim terrain formation summary doctrine-sexpr)

(defparameter *cultures*
  (list
   (make-culture-def
    :id :river-bureaucrats :name "River Bureaucrats" :color '(200 68 50) :trim '(235 198 112)
    :terrain :plain :formation :crane-wing
    :summary "Granary logistics, disciplined Crane Wing bridges, high Stewardship."
    :doctrine-sexpr "(defculture river-bureaucrats
  (:preferred-formation :crane-wing)
  (:policy (prioritize :terraced-farm :river-port :granary))
  (:war-rule (when (enemy-unsupplied? foe) (engage-at-ford))))")
   (make-culture-def
    :id :steppe-horselords :name "Steppe Horse-Lords" :color '(65 102 162) :trim '(214 224 240)
    :terrain :plain :formation :iron-wedge
    :summary "Swift cavalry raids, Iron Wedge shock, thrives on Horse deposits."
    :doctrine-sexpr "(defculture steppe-horselords
  (:preferred-formation :iron-wedge)
  (:policy (prioritize :horses :cavalry-levy :frontier-raid))
  (:war-rule (when (winter-river-frozen? season) (cross-and-raid))))")
   (make-culture-def
    :id :mountain-smiths :name "Mountain Iron-Smiths" :color '(156 96 52) :trim '(226 196 130)
    :terrain :hill :formation :tortoise-shell
    :summary "Stone ramparts, heavy iron halberds, formidable siege defense."
    :doctrine-sexpr "(defculture mountain-smiths
  (:preferred-formation :tortoise-shell)
  (:policy (prioritize :iron-mine :citadel-walls :trebuchet))
  (:war-rule (hold-passes-until (wall-level >= 2))))")
   (make-culture-def
    :id :marsh-starseers :name "Marsh Star-Seers" :color '(76 138 124) :trim '(224 218 176)
    :terrain :forest :formation :river-ambush
    :summary "High Guile astrologers, Ancient Monolith seekers, Battle-Fog ambushes."
    :doctrine-sexpr "(defculture marsh-starseers
  (:preferred-formation :river-ambush)
  (:policy (prioritize :ruin-excavation :ley-stone :astrologer))
  (:war-rule (ambush-with-ritual :battle-fog)))")))

(defun find-culture (id)
  (declare (optimize (speed 3) (safety 1)))
  (dolist (c *cultures* (first *cultures*))
    (when (eq (culture-id c) id) (return c))))

;;; ==================== GOVERNOR MANDATES (EDITABLE LISP HOOKS) ====================
(defstruct (mandate-def (:conc-name mandate-)) id name tribute summary sexpr)

(defparameter *mandates*
  (list
   (make-mandate-def
    :id :grow :name "Reclaim & Grow" :tribute 0.20f0
    :summary "Prioritizes Terraced Farms, Granaries, Academies, and population growth."
    :sexpr "(defmandate reclaim-and-grow
  (:tribute-grain 0.20)
  (:priority-queue
    (cond ((grain-low? city :below 180) (queue-tile-build city :terraced-farm))
          ((not (has-building? city :granary)) (queue-building city :granary))
          ((not (has-building? city :academy)) (queue-building city :academy))
          (t (queue-tile-build city :stone-road)))))")
   (make-mandate-def
    :id :fortify :name "Frontier Fortress" :tribute 0.25f0
    :summary "Builds stone walls, river watchtowers before winter ice, and garrison spearmen."
    :sexpr "(defmandate frontier-fortress
  (:tribute-grain 0.25)
  (:priority-queue
    (cond ((grain-low? city :below 140) (queue-tile-build city :terraced-farm))
          ((and (winter-next? season) (not (has-structure? city :watchtower)))
           (queue-tile-build city :watchtower :at (nearest-ford city)))
          ((enemy-within? city 4) (levy-squad city :infantry))
          (t (upgrade-walls city)))))")
   (make-mandate-def
    :id :supply-hub :name "Supply Hub" :tribute 0.35f0
    :summary "Maximizes Grain tethers, Stone Roads, and River Ports for frontline armies."
    :sexpr "(defmandate supply-hub
  (:tribute-grain 0.35)
  (:priority-queue
    (cond ((not (has-structure? city :river-port)) (queue-tile-build city :river-port))
          ((not (has-building? city :granary)) (queue-building city :granary))
          (t (queue-tile-build city :terraced-farm)))))")
   (make-mandate-def
    :id :frontier-war :name "Frontier War" :tribute 0.15f0
    :summary "Levies aggressive squads and siege engines—high garrison amplifies revolt risk!"
    :sexpr "(defmandate frontier-war
  (:tribute-grain 0.15)
  (:priority-queue
    (cond ((< (city-garrison-count city) 4) (levy-squad city :cavalry))
          (t (levy-squad city :siege))))
  (:revolt-watch
    (when (and (< (officer-loyalty gov) 50) (> (garrison-strength city) 3))
      (emit-court-rumor :ambitious-garrison city gov))))")))

(defun find-mandate (id) (or (find id *mandates* :key #'mandate-id) (first *mandates*)))

;;; ==================== SEASONAL OMENS, BATTLE RITUALS, RELICS ====================
(defstruct (omen-def (:conc-name omen-)) id name seasons ritual-mod loyalty-mod ruin-mod dispatch sexpr)

(defparameter *omens*
  (list
   (make-omen-def :id :clear-heavens :name "Clear Heavens" :seasons '(:spring :summer :autumn :winter)
                  :ritual-mod 0 :loyalty-mod 1 :ruin-mod 0
                  :dispatch "Steady skies bless the granaries; court loyalties hold firm."
                  :sexpr "(defomen clear-heavens (:loyalty +1) (:ritual-charge 0))")
   (make-omen-def :id :amber-comet :name "Amber Comet" :seasons '(:autumn :winter)
                  :ritual-mod 15 :loyalty-mod -4 :ruin-mod 25
                  :dispatch "An amber tail splits the dusk; ambitious governors whisper of changing heavens."
                  :sexpr "(defomen amber-comet (:ritual +15%) (:high-ambition-loyalty -4) (:ruin-discovery +25%))")
   (make-omen-def :id :blood-eclipse :name "Blood Eclipse" :seasons '(:summer :autumn)
                  :ritual-mod 25 :loyalty-mod -6 :ruin-mod 15
                  :dispatch "A copper shadow swallows noon; astrologers double their incense offerings."
                  :sexpr "(defomen blood-eclipse (:ritual +25%) (:loyalty -6))")
   (make-omen-def :id :early-frost :name "Early Frost" :seasons '(:autumn :winter)
                  :ritual-mod 10 :loyalty-mod -2 :ruin-mod 0
                  :dispatch "Hoarfrost rims the reeds early; northern rivers harden ahead of schedule."
                  :sexpr "(defomen early-frost (:river-ice-early t) (:unsupplied-attrition +4))")
   (make-omen-def :id :jade-rain :name "Jade Spring Rain" :seasons '(:spring :summer)
                  :ritual-mod 5 :loyalty-mod 2 :ruin-mod 10
                  :dispatch "Warm rains swell the terraces; autumn granaries promise abundance."
                  :sexpr "(defomen jade-rain (:harvest +15%) (:loyalty +2))")
   (make-omen-def :id :pale-aurora :name "Pale Northern Mist" :seasons '(:winter :spring)
                  :ritual-mod 20 :loyalty-mod 0 :ruin-mod 30
                  :dispatch "Pale ribbons shimmer above ancient monoliths; Lost Archives stir."
                  :sexpr "(defomen pale-aurora (:ruin-discovery +30%) (:ritual +20%))")))

(defun find-omen (id) (or (find id *omens* :key #'omen-id) (first *omens*)))

(defstruct (ritual-def (:conc-name ritual-)) id name summary sexpr)

(defparameter *rituals*
  (list
   (make-ritual-def :id :wind-fire :name "Wind-Fire Volley"
                    :summary "Turns friendly arrow volleys into wind-driven firestorms (-16 enemy morale)."
                    :sexpr "(defritual wind-fire (:charge 1) (:effect (ignite-volleys :morale-shock 16)))")
   (make-ritual-def :id :battle-fog :name "Summon Battle-Fog"
                    :summary "Shrouds the clash in ink-mist (-35% enemy ranged accuracy, +20% flank dmg)."
                    :sexpr "(defritual battle-fog (:charge 1) (:effect (shroud-arena :enemy-ranged -0.35 :flank +0.20)))")
   (make-ritual-def :id :freeze-ford :name "Freeze Ford"
                    :summary "Hardens muddy/river crossings into slick ice (-25% enemy cavalry shock)."
                    :sexpr "(defritual freeze-ford (:charge 1) (:effect (ice-bridge :enemy-cav-shock -0.25)))")
   (make-ritual-def :id :soothe-panic :name "Chant of Calm Iron"
                    :summary "Steadies wavering formations (+20 friendly morale, resists rout)."
                    :sexpr "(defritual soothe-panic (:charge 1) (:effect (restore-morale army +20)))")))

(defun find-ritual (id) (or (find id *rituals* :key #'ritual-id) (first *rituals*)))

(defstruct (relic-def (:conc-name relic-)) id name cmd val gui stw scout ambition-drift lore sexpr)

(defparameter *relics*
  (list
   (make-relic-def :id :mirror-still-water :name "Mirror of Still Water" :cmd 0 :val 0 :gui 9 :stw 0 :scout 2 :ambition-drift 2
                   :lore "Cast in pale tin-bronze before the First Flood; reflects armies a day before arrival."
                   :sexpr "(defrelic mirror-of-still-water (:gui +9 :scout +2) (:cost (:ambition-drift +2)))")
   (make-relic-def :id :jade-tiger-tally :name "Jade Tiger Tally" :cmd 10 :val 4 :gui 0 :stw 0 :scout 0 :ambition-drift 1
                   :lore "Split bronze-and-jade seal commanding absolute obedience from frontier levies."
                   :sexpr "(defrelic jade-tiger-tally (:cmd +10 :val +4) (:cost (:ambition-drift +1)))")
   (make-relic-def :id :ashen-censer :name "Censer of Pale Ash" :cmd 0 :val 0 :gui 12 :stw 3 :scout 1 :ambition-drift 0
                   :lore "Burns cedar smoke that bends toward approaching storms and enemy banners."
                   :sexpr "(defrelic censer-of-pale-ash (:gui +12 :stw +3) (:ritual-power +20%))")
   (make-relic-def :id :cinnabar-halberd :name "Cinnabar Halberd" :cmd 2 :val 15 :gui 0 :stw -4 :scout 0 :ambition-drift 3
                   :lore "A crimson-lacquered bronze blade that makes its bearer fearless—and proud."
                   :sexpr "(defrelic cinnabar-halberd (:val +15) (:cost (:stw -4 :ambition-drift +3)))")
   (make-relic-def :id :granary-seal :name "Seal of Nine Harvests" :cmd 0 :val 0 :gui 2 :stw 14 :scout 0 :ambition-drift 0
                   :lore "Carved steatite tablet guaranteeing full measures in lean winters."
                   :sexpr "(defrelic seal-of-nine-harvests (:stw +14) (:city-grain +25%))")
   (make-relic-def :id :star-compass :name "Lodestone Star-Bowl" :cmd 4 :val 0 :gui 8 :stw 4 :scout 2 :ambition-drift 1
                   :lore "Points toward buried monoliths and safe channels through winter ice."
                   :sexpr "(defrelic lodestone-star-bowl (:gui +8 :scout +2 :naval-speed +1))")))

(defun find-relic (id) (find id *relics* :key #'relic-id))

;;; ==================== CITY QUEUE & DIRECT COMMANDERY TILE BUILDS ====================
(defstruct (build-def (:conc-name build-)) id name kind cost tech summary)

(defparameter *build-defs*
  (list
   (make-build-def :id :terraced-farm :name "Terraced Farm" :kind :tile :cost 30 :tech nil :summary "+3 Grain/turn in commandery.")
   (make-build-def :id :iron-mine :name "Quarry / Mine" :kind :tile :cost 36 :tech nil :summary "+3 Stone/turn; extracts deposits.")
   (make-build-def :id :stone-road :name "Stone Road & Bridge" :kind :tile :cost 24 :tech nil :summary "Speeds marches & anchors Supply Tether.")
   (make-build-def :id :river-port :name "River / Sea Port" :kind :tile :cost 44 :tech :river-barges :summary "Enables automatic Port Embarkation onto water.")
   (make-build-def :id :watchtower :name "River Watchtower" :kind :tile :cost 32 :tech nil :summary "+3 Scouting vision over passes & fords.")
   (make-build-def :id :frontier-fort :name "Frontier Fort" :kind :tile :cost 50 :tech :signal-watchtowers :summary "Defends border hexes and extends Grain supply.")
   (make-build-def :id :granary :name "Grand Granary" :kind :building :cost 45 :tech nil :summary "+6 Grain/turn & +1 Supply Tether reach.")
   (make-build-def :id :academy :name "Court Academy" :kind :building :cost 52 :tech nil :summary "+5 Lore/turn & draws skilled officers.")
   (make-build-def :id :citadel-walls :name "Upgrade Citadel Walls" :kind :building :cost 60 :tech nil :summary "Raises Wall Lv (+1) and Gate HP for sieges.")
   (make-build-def :id :settler-expedition :name "Settler Expedition" :kind :unit :cost 48 :tech nil :summary "Escorted expedition that founds a new Commandery City.")
   (make-build-def :id :levy-infantry :name "Levy Infantry Squad" :kind :squad :cost 32 :tech nil :summary "Adds best era Infantry squad to garrison/banner.")
   (make-build-def :id :levy-ranged :name "Levy Ranged Squad" :kind :squad :cost 32 :tech nil :summary "Adds best era Ranged squad.")
   (make-build-def :id :levy-cavalry :name "Levy Cavalry Squad" :kind :squad :cost 42 :tech nil :summary "Adds best era Cavalry squad.")
   (make-build-def :id :levy-siege :name "Build Siege Engine" :kind :squad :cost 48 :tech nil :summary "Adds best era Siege squad for storming walls.")
   (make-build-def :id :levy-ritualist :name "Appoint Ritualist" :kind :squad :cost 38 :tech nil :summary "Adds Ritualist/Support squad for battle rituals.")
   (make-build-def :id :grand-wonder :name "Mandate Grand Wonder" :kind :wonder :cost 300 :tech :imperial-foundry :summary "Hold 12 seasons for Mandate of Heaven Victory!")))

(defparameter *build-def-ht*
  (let ((ht (make-hash-table :test 'eq :size 32)))
    (dolist (b *build-defs*) (setf (gethash (build-id b) ht) b))
    ht))

(defun find-build (id)
  (declare (optimize (speed 3) (safety 1)))
  (gethash id *build-def-ht*))

;;; ==================== PROCEDURAL NAMES & TRAITS ====================
(defparameter *officer-surnames*
  #("Lin" "Shen" "Xu" "Wei" "Han" "Qiao" "Gao" "Deng" "Zhou" "Ma" "Sun" "Zhao" "Lu" "Yan" "Cheng" "Song"))
(defparameter *officer-given-names*
  #("Zhao" "Liang" "Mei" "Yue" "Bo" "Yan" "Chong" "Huan" "Ren" "Ke" "Xiu" "Ming" "Feng" "De" "Zhen" "Qi"))
(defparameter *officer-traits*
  #(:ford-warden :wind-caller :master-builder :shock-rider :river-rat :iron-wall :silver-tongue :omen-reader :disciplined :proud))
(defparameter *city-names*
  #("Jade Ford" "Iron Pass" "Celadon Gate" "Reed Watch" "Ochre Terrace" "Amber Wharf"
    "Misty Ford" "Lacquer Keep" "Pine Bastion" "Salt Basin" "Star Terrace" "Bronze Bridge"
    "Cinnabar Hold" "Willow Port" "Cloud Ridge" "Ashen Market" "Stone Ferry" "Crane Reach"
    "Frost Haven" "Sunken Weir" "Tiger Pass" "Lantern Bend" "Granary Rise" "Quiet Ford"
    "River Crown" "East Bastion" "West Watch" "Moon Wharf" "Plum Valley" "Grey Citadel"
    "North Ford" "South Gate" "Deep Weir" "Gold Terrace" "Silk Crossing" "Hearth Keep"))

(defun format-sexpr-pretty (text)
  "Split multi-line S-expr text into lines for the Inspect (X) viewer."
  (loop with start = 0
        for pos = (position #\Newline text :start start)
        collect (subseq text start (or pos (length text)))
        while pos
        do (setf start (1+ pos))))
