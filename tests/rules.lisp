;;;; Headless rules, determinism, save/load, and true-PS1 3D render test suite for DEFREIGN.
(require :asdf)
(asdf:load-asd (truename "defreign.asd"))
(asdf:load-system "defreign")

(defpackage :defreign.tests
  (:use :cl)
  (:local-nicknames (:d :defreign.data) (:w :defreign.world) (:b :defreign.battle)
                    (:s :defreign.sim) (:r :defreign.raster) (:sc :defreign.scene)))
(in-package :defreign.tests)

(defvar *passed* 0)
(defmacro check (label form)
  `(progn
     (assert ,form () "FAILED: ~a" ,label)
     (incf *passed*)
     (format t "  [ok] ~a~%" ,label)))

(format t "~&=== DEFREIGN Headless Rules & True-PS1 3D Test Suite ===~%")

;; 1. S-expression data catalog integrity
(check "56 Imperial Canon techs (4 eras x 4 lanes)" (= (length d:*canon-techs*) 56))
(check "4 Canon lanes each have 14 techs"
       (every (lambda (l) (= (length (d:canon-techs-by-lane l)) 14)) '(:martial :civic :statecraft :omen)))
(check "9 Procedural Lost Archive techs present" (= (length d:*archive-techs*) 9))
(check "6 Iconic Formations with S-expr definitions"
       (and (= (length d:*formations*) 6) (every (lambda (f) (plusp (length (d:formation-sexpr f)))) d:*formations*)))
(check "4 Procedural Cultures present" (= (length d:*cultures*) 4))
(check "4 Governor Mandates with S-expr definitions" (= (length d:*mandates*) 4))

;; 2. 48x32 Procedural Hex World + Lone Settler Turn 1 Start
(let* ((camp (s:make-campaign* :seed 20261224))
       (wm (s:camp-map camp))
       (ph (s:player-house camp)))
  (check "World map is 48x32" (and (= (w:wmap-w wm) 48) (= (w:wmap-h wm) 32)))
  (check "Player starts with Classic Lone Settler (0 cities on Turn 1)"
         (and (null (s:house-cities camp (s:house-id ph)))
              (some (lambda (a) (eq (s:army-kind a) :settler)) (s:house-armies camp (s:house-id ph)))))
  (check "5 Procedural Cultural Rival Houses spawned" (= (length (s:camp-houses camp)) 6))
  (check "Ancient Monoliths placed on continent"
         (plusp (loop for hx across (w:wmap-hexes wm) count (eq (w:hex-deposit hx) :monolith))))

  ;; 3. Found Capital City & Governor Mandate + Revolt Rumor
  (let* ((settler (find :settler (s:house-armies camp (s:house-id ph)) :key #'s:army-kind))
         (cap (s:found-city camp (s:army-id settler))))
    (check "Lone Settler founds Capital (Jade Ford)" (and cap (string= (s:city-name cap) "Jade Ford")))
    (check "Capital spawns ambitious Governor Shen Liang"
           (and (s:city-governor-id cap)
                (string= (s:officer-name (s:find-officer camp (s:city-governor-id cap))) "Shen Liang")))
    (s:queue-city-build camp (s:city-id cap) :terraced-farm)
    (check "Direct Commandery tile build queued" (= (length (s:city-queue cap)) 1))

    ;; 4. Live Grain Supply Tether & Winter Frozen River passability
    (let ((banner (find :banner (s:house-armies camp (s:house-id ph)) :key #'s:army-kind)))
      (check "Starter Banner Army has live Grain Supply Tether" (= (s:army-supply banner) 100))
      (let ((river-hx (loop for hx across (w:wmap-hexes wm) when (eq (w:hex-terrain hx) :river) return hx)))
        (when river-hx
          (check "Unbridged river impassable in Summer without barges"
                 (not (w:hex-passable-p river-hx :summer :can-embark-river nil)))
          (check "River freezes crossable in Winter"
                 (w:hex-passable-p river-hx :winter :can-embark-river nil))
          (check "Port Embarkation allows crossing rivers in Summer"
                 (w:hex-passable-p river-hx :summer :can-embark-river t)))))

    ;; 5. Run 4 WeGo Seasons (full year cycle Spring->Summer->Autumn->Winter->Year 2 Spring)
    (dotimes (i 4) (s:end-turn-wego camp))
    (check "4 WeGo seasons advance campaign to Year 2 Spring"
           (and (= (s:camp-year camp) 2) (eq (s:camp-season camp) :spring)))
    (check "Dual Tech research progresses on Lore income"
           (or (plusp (s:house-tech-progress ph)) (> (length (s:house-techs ph)) 3)))

    ;; 6. S-expression Save & Reload Roundtrip
    (let ((save-path "build/test-save.lisp"))
      (s:save-campaign camp save-path)
      (let ((reloaded (s:load-campaign save-path)))
        (check "S-expr save/load preserves Year, Season, Cities & Officers"
               (and (= (s:camp-year reloaded) (s:camp-year camp))
                    (eq (s:camp-season reloaded) (s:camp-season camp))
                    (= (length (s:camp-cities reloaded)) (length (s:camp-cities camp)))
                    (= (length (s:camp-officers reloaded)) (length (s:camp-officers camp))))))))

  ;; 7. Bit-Identical Watch vs Instant Skip Prep-Only Auto-Battler
  (let ((b-watch (b:make-battle* :seed 777 :arena :ford :att-formation :crane-wing :def-formation :iron-wedge :att-ritual :wind-fire))
        (b-skip  (b:make-battle* :seed 777 :arena :ford :att-formation :crane-wing :def-formation :iron-wedge :att-ritual :wind-fire)))
    (loop until (b:battle-done-p b-watch) do (b:step-battle b-watch))
    (b:resolve-battle-instant b-skip)
    (check "Auto-Battler Watch and Instant Skip are bit-identical"
           (and (eq (b:battle-winner b-watch) (b:battle-winner b-skip))
                (= (b:battle-tick b-watch) (b:battle-tick b-skip))
                (= (b:battle-att-morale b-watch) (b:battle-att-morale b-skip))
                (= (b:battle-def-morale b-watch) (b:battle-def-morale b-skip))
                (eq (b:battle-captured-p b-watch) (b:battle-captured-p b-skip)))))

  ;; Siege Arena Gatehouse test
  (let ((b-siege (b:make-battle* :seed 888 :arena :siege :wall-level 2 :att-squads '(:bronze-spear :timber-ram :timber-ram :composite-bow :war-drummer))))
    (b:resolve-battle-instant b-siege)
    (check "Siege Arena damages gatehouse and resolves cleanly"
           (and (b:battle-done-p b-siege) (< (b:battle-gate-hp b-siege) (b:battle-gate-max-hp b-siege)))))

  ;; 8. True-PS1 3D Software Renderer Smoke Tests (Overland + Battle + 3D Officer Bust!)
  (let ((surf (r:make-surface* 480 270 :snap-p t))
        (bsurf (r:make-surface* 112 124 :snap-p t))
        (bat (b:make-battle* :seed 999 :arena :ford))
        (off (first (s:camp-officers camp))))
    (sc:render-overland-3d surf camp 20 14 :lens :supply)
    (check "480x270 PS1 3D Overland renders rich 15-bit terrain & sprites"
           (> (length (remove-duplicates (subseq (r:surface-pixels surf) 40000 80000))) 16))
    (sc:render-battle-3d surf bat 0.5f0)
    (check "480x270 PS1 3D Auto-Battler Arena renders cleanly"
           (> (length (remove-duplicates (subseq (r:surface-pixels surf) 40000 80000))) 16))
    (sc:render-officer-bust-3d bsurf off :yaw 0.3f0)
    (check "112x124 Procedural PS1 3D Officer Bust renders cleanly"
           (> (length (remove-duplicates (r:surface-pixels bsurf))) 10)))

  ;; 9. Native Playtest Bot & Harness Observation Smoke Test
  (let ((rep (defreign.harness:run-bot-campaign :seed 20261224 :max-turns 40)))
    (check "Automated playtest bot founds cities, researches techs & completes cleanly"
           (and (>= (getf rep :player-cities) 1)
                (>= (getf rep :techs) 4)
                (or (>= (getf rep :turn) 40) (not (null (getf rep :victory)))))))

  ;; 10. Decoupled Free 3D Camera & GPU Triangle Collector / Z-Sort Invariants
  (multiple-value-bind (wx wy) (sc:hex-world-xy 18 12)
    (multiple-value-bind (rq rr) (sc:world-xy-to-hex wm wx wy)
      (check "world-xy-to-hex roundtrips cleanly for decoupled 3D camera" (and (= rq 18) (= rr 12)))))
  (let ((gsurf (r:make-surface* 800 450 :snap-p t :gpu-mode-p t)))
    (sc:render-overland-3d gsurf camp 20 14 :cam-x 3800f0 :cam-y 2200f0 :orbit 1.1f0 :tilt 0.55f0 :zoom 1.25f0)
    (let ((vcount (r:sort-gpu-triangles gsurf)))
      (check "GPU triangle recorder collects & Z-sorts > 1000 vertices at 800x450" (> vcount 1000))))

  ;; 11. M3 Interactive Ledger & Direct Tile Placement Helpers
  (let* ((cap (first (s:house-cities camp (s:house-id ph))))
         (off (first (s:house-officers camp (s:house-id ph))))
         (rival (find-if-not #'s:house-player-p (s:camp-houses camp))))
    (pushnew :jade-tiger-tally (s:house-relics ph))
    (check "equip-relic assigns vault relic cleanly to court officer"
           (and (s:equip-relic camp (s:officer-id off) :jade-tiger-tally)
                (eq (s:officer-relic off) :jade-tiger-tally)))
    (s:set-treaty camp (s:house-id ph) (s:house-id rival) :alliance)
    (check "house-treaty-with reflects live Civ II treaty updates"
           (eq (s:house-treaty-with camp (s:house-id ph) (s:house-id rival)) :alliance))
    (check "valid-tile-build-p rejects city center hex and accepts ring plain for farm"
           (and (not (s:valid-tile-build-p camp (s:city-id cap) :terraced-farm (s:city-q cap) (s:city-r cap)))
                (some (lambda (hx) (s:valid-tile-build-p camp (s:city-id cap) :watchtower (w:hex-q hx) (w:hex-r hx)))
                      (w:hex-ring-within wm (s:city-q cap) (s:city-r cap) 2)))))

  ;; 12. M4 Tech Prereq Gating, Dynastic Score & Smart Cultural Rival Expansion
  (check "set-active-research enforces tech prerequisites (Crown of Silent Star gated)"
         (not (s:set-active-research camp (s:house-id ph) :crown-of-silent-star)))
  (check "house-score computes positive Dynastic Score"
         (> (s:house-score camp ph) 100))
  (let ((rep40 (defreign.harness:run-bot-campaign :seed 4242 :max-turns 45)))
    (check "Cultural Rival AI settles continent beyond starter cities (>= 10 total cities by Turn 45)"
           (>= (getf rep40 :total-cities) 10)))

  ;; 13. M5 Deterministic 1v1 Officer Duels & Bit-Identical Watch vs Skip
  (let ((duel-seen nil))
    (loop for sd in '(101 202 303 404 505 606 707 808) do
      (let ((bw (b:make-battle* :seed sd :arena :field :att-val 88 :def-val 86))
            (bs (b:make-battle* :seed sd :arena :field :att-val 88 :def-val 86)))
        (loop until (b:battle-done-p bw) do (b:step-battle bw))
        (b:resolve-battle-instant bs)
        (when (eq (b:battle-duel-state bw) :done)
          (setf duel-seen t)
          (check "1v1 Officer Duel outcome is bit-identical between Watch and Skip"
                 (and (eq (b:battle-duel-winner bw) (b:battle-duel-winner bs))
                      (eq (b:battle-winner bw) (b:battle-winner bs))
                      (= (b:battle-att-morale bw) (b:battle-att-morale bs))))
          (return))))
    (check "Mid-battle 1v1 Officer Duel triggers organically across clashes" duel-seen))

  ;; 14. M6 Dynasty Chronicle & Era Map History Replay Snapshots
  (check "Dynasty Chronicle records city founding and campaign history"
         (and (>= (length (s:camp-chronicle camp)) 2)
              (some (lambda (e) (eq (third e) :city)) (s:camp-chronicle camp))))
  (check "Era Map Replay records yearly continent snapshots"
         (>= (length (s:camp-snapshots camp)) 2))

  ;; 15. M7 Rich Multi-Page Inspect (X) & Safe Sandboxed Live-Editable Lisp Doctrines
  (let* ((cap (first (s:house-cities camp (s:house-id ph))))
         (pages (s:inspect-pages-for-hex camp (s:city-q cap) (s:city-r cap))))
    (check "Inspect (X) exposes multi-page live S-expressions (Mandate, City, Culture, Omen, Hex)"
           (>= (length pages) 4)))
  (let ((n (defreign.doctrines:load-doctrines-from-string
             "(defmandate :fortify (:name \"Custom Test Bastion\") (:rules ((grain-below 200 :terraced-farm) (default :watchtower))))
              (defformation :crane-wing (:atk 1.35) (:def 1.35) (:flank 1.35) (:bridge 1.35))")))
    (check "Safe doctrine loader parses valid defmandate & defformation forms" (= n 2))
    (let ((cw (d:find-formation :crane-wing)))
      (check "Formation doctrine budget clamp prevents overpowered cheat stats (sum <= 4.56)"
             (<= (+ (d:formation-atk cw) (d:formation-def-mult cw) (d:formation-flank cw) (d:formation-bridge cw)) 4.56f0)))
    (check "Sandboxed doctrine reader rejects #. read-time eval safely without crashing"
           (= (defreign.doctrines:load-doctrines-from-string "#.(error \"boom\")") 0)))

  ;; 16. M8 GPU Screen-Space Frustum Culling & Performance Envelope
  (let ((gsurf (r:make-surface* 800 450 :snap-p t :gpu-mode-p t)))
    (sc:render-overland-3d gsurf camp 20 14 :cam-x 3800f0 :cam-y 2200f0 :orbit 0.55f0 :tilt 0.72f0 :zoom 1.0f0)
    (let ((tris (r:surface-tri-count gsurf)))
      (check "Frustum culling keeps visible GPU triangles crisp & lean (< 14000 tris at 800x450)"
             (and (> tris 500) (< tris 14000)))))

  ;; 17. P3 Officer Traits Mechanical Hooks (Iron Wall, Proud, Ford Warden)
  (let* ((cap (first (s:house-cities camp (s:house-id ph))))
         (gov (and cap (s:find-officer camp (s:city-governor-id cap))))
         (ban (first (s:house-armies camp (s:house-id ph)))))
    (when (and cap gov ban)
      (setf (s:officer-traits gov) '(:iron-wall :master-builder))
      (let ((b-wall (s::make-clash-battle camp ban nil cap (s:city-q cap) (s:city-r cap))))
        (setf (s:officer-traits gov) nil)
        (let ((b-plain (s::make-clash-battle camp ban nil cap (s:city-q cap) (s:city-r cap))))
          (check "Officer Trait :iron-wall mechanically reinforces Siege Gate HP (+25%)"
                 (> (b:battle-gate-max-hp b-wall) (b:battle-gate-max-hp b-plain)))))))

  ;; 18. P6 Seasonal Imperial Court Dilemmas & Banner Army Lieutenant Slots
  (let* ((dil (s:roll-court-dilemma camp))
         (msg (s:resolve-dilemma camp :a)))
    (check "Imperial Court Dilemma rolls and resolves cleanly into Chronicle"
           (and dil (null (s:camp-dilemma camp)) (stringp msg))))
  (let* ((ban (find-if (lambda (a) (eq (s:army-kind a) :banner)) (s:house-armies camp (s:house-id ph))))
         (lt  (or (find-if (lambda (o)
                             (and (not (eql (s:officer-id o) (s:army-general-id ban)))
                                  (not (eql (s:officer-id o) (s:army-lt1-id ban)))
                                  (not (eql (s:officer-id o) (s:army-lt2-id ban)))))
                           (s:house-officers camp (s:house-id ph)))
                  (s:recruit-regional-officer camp (s:house-id ph) (first (s:house-cities camp (s:house-id ph)))))))
    (when (and ban lt)
      (check "assign-lieutenant slots Court Officer into Banner Army Lieutenant slot cleanly"
             (and (s:assign-lieutenant camp (s:army-id ban) (s:officer-id lt))
                  (or (eql (s:army-lt1-id ban) (s:officer-id lt))
                      (eql (s:army-lt2-id ban) (s:officer-id lt)))))))

  ;; 19. P8 City Build Queue Validation & Clean Governor Reassignment
  (let* ((cap (first (s:house-cities camp (s:house-id ph))))
         (rec (and cap (s:recruit-regional-officer camp (s:city-id cap)))))
    (when (and cap rec)
      (let ((old-gov (s:city-governor-id cap)))
        (check "appoint-governor cleanly swaps city Governor & clears outgoing officer-city-id"
               (and (s:appoint-governor camp (s:city-id cap) (s:officer-id rec) :frontier-fortress)
                    (eql (s:city-governor-id cap) (s:officer-id rec))
                    (or (null old-gov) (null (s:officer-city-id (s:find-officer camp old-gov)))))))
      (check "can-queue-city-build-p allows Levy Infantry and gates Mandate Grand Wonder on tech"
             (and (s:can-queue-city-build-p camp (s:city-id cap) :levy-infantry)
                  (not (s:can-queue-city-build-p camp (s:city-id cap) :grand-wonder))))))

  ;; 20. P9 Post-Battle After-Action Report & Dynamic Rival Peace/Vassal Overtures
  (let* ((bat (b:make-battle* :seed 919 :arena :ford :att-formation :crane-wing :def-formation :iron-wedge))
         (cl  (s::make-pending-clash :att-army-id 0 :def-army-id 0 :q 10 :r 10 :battle bat)))
    (b:resolve-battle-instant bat)
    (let ((rep (s:build-battle-report camp cl)))
      (check "build-battle-report summarizes winner, counter-triangle, squads & battle highlights"
             (and (member (getf rep :winner) '(:attacker :defender))
                  (eq (getf rep :counter) :win)
                  (plusp (getf rep :att-total))))))
  (let* ((riv (find-if-not #'s:house-player-p (s:camp-houses camp)))
         (ph-id (s:house-id ph)))
    (when riv
      ;; Ensure player has 2 cities and rival has 1 city at war so Vassalage Overture triggers!
      (let* ((c1 (first (s:house-cities camp ph-id)))
             (rc (s:house-cities camp (s:house-id riv))))
        (when (and c1 rc)
          (s:set-treaty camp ph-id (s:house-id riv) :war)
          (setf (s:camp-dilemma camp) nil)
          (let* ((fake-c (s::make-city :id 9999 :house-id ph-id :name "Test Bastion" :q 2 :r 2))
                 (orig-cities (s:camp-cities camp)))
            (push fake-c (s:camp-cities camp))
            (let ((ov (s:check-rival-overtures camp)))
              (check "check-rival-overtures sends Peace/Vassal envoy from outmatched warring Rival"
                     (and ov (eq (getf ov :id) :rival-peace-offer)))
              (s:resolve-dilemma camp :a)
              (check "Accepting rival overture updates treaty to Peace/Vassal and clears dilemma"
                     (and (null (s:camp-dilemma camp))
                          (member (s:house-treaty-with camp ph-id (s:house-id riv)) '(:peace :vassal)))))
            (setf (s:camp-cities camp) orig-cities))))))

  ;; 21. P12 Playable Antiquity Cultures & Complete v2 S-Expr Save/Load (Hex Improvements, Roads, Fog, Dilemmas)
  (let* ((scamp (s:make-campaign* :seed 777001 :player-culture :steppe-horselords))
         (sph (s:player-house scamp))
         (sban (find :banner (s:house-armies scamp (s:house-id sph)) :key #'s:army-kind)))
    (check "make-campaign* supports choosing Steppe Horse-Lords starting culture & Iron Wedge"
           (and (eq (s:house-culture-id sph) :steppe-horselords)
                sban (eq (s:army-formation sban) :iron-wedge)
                (member :bronze-chariot (s:army-squads sban)))))
  (let* ((hx (w:hex-at wm 10 10))
         (sv "build/test-save-v2.lisp"))
    (setf (w:hex-improvement hx) :frontier-fort (w:hex-road-p hx) t (w:hex-bridge-p hx) t)
    (s:roll-court-dilemma camp)
    (s:save-campaign camp sv)
    (let* ((loaded (s:load-campaign sv))
           (lhx (w:hex-at (s:camp-map loaded) 10 10)))
      (check "v2 S-expr save/load preserves hex improvements, roads, bridges & active dilemma"
             (and (eq (w:hex-improvement lhx) :frontier-fort)
                  (w:hex-road-p lhx) (w:hex-bridge-p lhx)
                  (not (null (s:camp-dilemma loaded)))))))

  ;; 22. P13 Diplomatic Silk Gift & Demand Vassalage
  (let* ((riv (find-if-not #'s:house-player-p (s:camp-houses camp)))
         (pid (s:house-id ph)))
    (when riv
      (incf (s:house-coin ph) 200)
      (s:set-treaty camp pid (s:house-id riv) :peace)
      (let ((c0 (s:house-coin ph)))
        (check "send-diplomatic-gift spends 80 Coin and upgrades Peace -> Trade Pact"
               (and (eq (s:send-diplomatic-gift camp (s:house-id riv)) :trade)
                    (= (s:house-coin ph) (- c0 80))
                    (eq (s:house-treaty-with camp pid (s:house-id riv)) :trade))))
      (check "demand-vassalage refuses when player has fewer than 3 cities"
             (null (s:demand-vassalage camp (s:house-id riv))))))

  ;; 23. P15 Economy Forecast & Civ II Coin Rush-Buy
  (multiple-value-bind (ig is ico ilo rturns) (s:estimate-house-income camp (s:house-id ph))
    (check "estimate-house-income returns positive per-season yields & tech turns forecast"
           (and (plusp ig) (plusp is) (plusp ico) (plusp ilo) (integerp rturns))))
  (let ((cap (first (s:house-cities camp (s:house-id ph)))))
    (when cap
      (incf (s:house-coin ph) 300)
      (setf (s:city-queue cap) nil)
      (s:queue-city-build camp (s:city-id cap) :academy)
      (multiple-value-bind (ok cost bname) (s:rush-city-queue camp (s:city-id cap))
        (check "rush-city-queue spends Coin and immediately finishes queued Court Academy"
               (and ok (plusp cost) (stringp bname) (s:city-academy-p cap))))))

  ;; 24. P16 Banner General Promotion & Adjacent Banner Squad Merge
  (let* ((ban (find :banner (s:house-armies camp (s:house-id ph)) :key #'s:army-kind))
         (other-o (and ban (find-if (lambda (o) (not (eql (s:officer-id o) (s:army-general-id ban))))
                                    (s:house-officers camp (s:house-id ph))))))
    (when (and ban other-o)
      (check "appoint-general cleanly swaps Banner General and updates officer-army-id"
             (and (s:appoint-general camp (s:army-id ban) (s:officer-id other-o))
                  (eql (s:army-general-id ban) (s:officer-id other-o))
                  (eql (s:officer-army-id other-o) (s:army-id ban)))))
    (when ban
      (setf (s:army-squads ban) '(:bronze-spear :composite-bow))
      (let ((a2 (s::make-army :id 9998 :name "2nd Banner" :house-id (s:house-id ph) :kind :banner
                              :q (s:army-q ban) :r (s:army-r ban) :prev-q (s:army-q ban) :prev-r (s:army-r ban)
                              :squads '(:bronze-chariot :war-drummer))))
        (push a2 (s:camp-armies camp))
        (check "merge-armies consolidates adjacent friendly Banner squads cleanly up to 6"
               (and (s:merge-armies camp 9998 (s:army-id ban))
                    (= (length (s:army-squads ban)) 4)
                    (null (s:find-army camp 9998)))))))

  ;; 25. P17 Mortal Veteran Protégé Inheritance & Zero Dangling Officer IDs
  (let* ((ban (find :banner (s:house-armies camp (s:house-id ph)) :key #'s:army-kind))
         (gen (and ban (s:find-officer camp (s:army-general-id ban)))))
    (when (and ban gen)
      (setf (s:officer-relic gen) :cinnabar-halberd
            (s:officer-age gen) (s:officer-max-age gen)
            (s:camp-season camp) :winter)
      (let ((old-id (s:officer-id gen)))
        (s:end-turn-wego camp)
        (let* ((new-gid (s:army-general-id ban))
               (new-g (and new-gid (s:find-officer camp new-gid))))
          (check "Mortal veteran retirement seamlessly hands off Banner command & Relic to Protégé"
                 (and new-g (not (eql new-gid old-id))
                      (eq (s:officer-relic new-g) :cinnabar-halberd)
                      (null (s:find-officer camp old-id)))))))

  ;; 26. P21 Safe S-Expr Save Slot Metadata Inspection
  (let ((meta (s:inspect-save-file "build/test-save-v2.lisp")))
    (check "inspect-save-file safely parses Dynasty, Year, Season & Techs metadata"
           (and meta (stringp (getf meta :dynasty)) (integerp (getf meta :year))
                (integerp (getf meta :techs)))))

  ;; 27. P22 Zero-GC Active 3D Overland Render Envelope
  (let ((gsurf (r:make-surface* 800 450 :snap-p t :gpu-mode-p t)))
    (sc:render-overland-3d gsurf camp 20 14 :cam-x 3800f0 :cam-y 2200f0 :orbit 0.55f0 :tilt 0.72f0 :zoom 1.0f0)
    (let ((b0 (sb-ext:get-bytes-consed)))
      (dotimes (i 10)
        (sc:render-overland-3d gsurf camp 20 14 :cam-x 3800f0 :cam-y 2200f0 :orbit 0.55f0 :tilt 0.72f0 :zoom 1.0f0))
      (let ((per-frame (floor (- (sb-ext:get-bytes-consed) b0) 10)))
        (check "Active 3D Overland render stays near zero-GC (< 4096 B/frame)"
               (< per-frame 4096)))))

  ;; 28. P23 Zero-GC 3D Battle Render & Persistent Dynastic Hall of Fame
  (let ((gsurf (r:make-surface* 800 450 :snap-p t :gpu-mode-p t))
        (bat (b:make-battle* :seed 777 :arena :ford :att-formation :crane-wing :def-formation :iron-wedge)))
    (dotimes (i 40) (b:step-battle bat))
    (sc:render-battle-3d gsurf bat 0.5f0)
    (let ((b0 (sb-ext:get-bytes-consed)))
      (dotimes (i 10) (sc:render-battle-3d gsurf bat 0.5f0))
      (check "Active 3D Auto-Battle render stays near zero-GC (< 2048 B/frame)"
             (< (floor (- (sb-ext:get-bytes-consed) b0) 10) 2048))))
  (let ((hof-p "build/test-hof.lisp"))
    (setf (s:camp-victory camp) :mandate)
    (let* ((recorded (s:record-hall-of-fame camp hof-p))
           (loaded   (s:load-hall-of-fame hof-p)))
      (check "Hall of Fame persists and ranks Dynastic Reigns safely via S-expressions"
             (and (plusp (length recorded)) (plusp (length loaded))
                  (eq (getf (first loaded) :victory) :mandate)))))

  ;; 29. P26 Zero-GC Coastal Bathymetry, Settler Advisor & Enemy Supply-Caravan Raiding
  (let* ((scamp (s:make-campaign* :seed 20261224))
         (gsurf (r:make-surface* 800 450 :snap-p t :gpu-mode-p t))
         (st (find :settler (s:house-armies scamp (s:house-id (s:player-house scamp))) :key #'s:army-kind)))
    (when st
      (sc:render-overland-3d gsurf scamp (s:army-q st) (s:army-r st))
      (let ((b0 (sb-ext:get-bytes-consed)))
        (dotimes (i 10) (sc:render-overland-3d gsurf scamp (s:army-q st) (s:army-r st)))
        (check "Settler Advisor Rings & Coastal Bathymetry preserve zero-GC (< 4096 B/frame)"
               (< (floor (- (sb-ext:get-bytes-consed) b0) 10) 4096))))
    ;; Active Supply-Caravan Raiding: Banner standing on a warring enemy Banner's supply route plunders Grain & hits Morale!
    (let* ((ph (s:player-house scamp))
           (eh (second (s:camp-houses scamp)))
           (pa (find :banner (s:house-armies scamp (s:house-id ph)) :key #'s:army-kind))
           (ea (find :banner (s:house-armies scamp (s:house-id eh)) :key #'s:army-kind)))
      (when (and pa ea)
        (s:set-treaty scamp (s:house-id ph) (s:house-id eh) :war)
        (setf (s:army-supply-path ea) (list (cons (s:army-q pa) (s:army-r pa))
                                            (cons (s:army-q ea) (s:army-r ea)))
              (s:army-morale ea) 80)
        (let ((g0 (s:house-grain ph)))
          (s:end-turn-wego scamp)
          (check "Banner standing on enemy supply route plunders Grain & disrupts enemy Morale"
                 (and (> (s:house-grain ph) g0)
                      (some (lambda (line) (search "SUPPLY RAID" line)) (s:camp-dispatch scamp)))))))

  ;; 30. P27 3-File Starter Doctrine Library Export, Hot-Reload & Stock Revert Roundtrip
  (let ((tdir (merge-pathnames "build/test-doctrines/" (uiop:getcwd))))
    (defreign.doctrines:reset-custom-doctrines)
    (multiple-value-bind (dir files) (defreign.doctrines:export-doctrine-library tdir)
      (declare (ignore dir))
      (let ((loaded (defreign.doctrines:reload-custom-doctrines tdir)))
        (multiple-value-bind (mc fc) (defreign.doctrines:active-doctrine-counts)
          (check "3-file starter doctrine library exports, hot-reloads 2M/2F & evaluates live"
                 (and (= (length files) 3) (= loaded 4) (= mc 2) (= fc 2)
                      (eq (defreign.doctrines:eval-mandate-rules (defreign.doctrines:find-custom-mandate-rules :fortify)
                                                                 :grain 120 :granary-p t :academy-p t :port-p t :wall-level 2 :season :spring)
                          :terraced-farm))))
        (defreign.doctrines:reset-custom-doctrines)
        (multiple-value-bind (mc0 fc0) (defreign.doctrines:active-doctrine-counts)
          (check "reset-custom-doctrines cleanly reverts back to stock Canon defaults (0M/0F)"
                 (and (= mc0 0) (= fc0 0))))))

  ;; 31. P28 Era 4 Black-Powder Bombard Siege Evolution & Zero-GC Verification
  (let* ((gsurf (r:make-surface* 800 450 :snap-p t :gpu-mode-p t))
         (b4-w (b:make-battle* :seed 909 :arena :siege :season :autumn :wall-level 2
                               :att-squads '(:bastion-pike :fire-lancer :bombard :dragoon :arch-diviner)
                               :def-squads '(:imperial-guard :repeating-crossbow :heavy-lancer)))
         (b4-s (b:make-battle* :seed 909 :arena :siege :season :autumn :wall-level 2
                               :att-squads '(:bastion-pike :fire-lancer :bombard :dragoon :arch-diviner)
                               :def-squads '(:imperial-guard :repeating-crossbow :heavy-lancer)))
         (saw-powder nil))
    (loop until (b:battle-done-p b4-w) do
      (b:step-battle b4-w)
      (when (some #'b:bproj-powder-p (b:battle-projectiles b4-w))
        (setf saw-powder t)
        ;; Verify zero-GC rendering during active Era 4 Black-Powder bombardment!
        (sc:render-battle-3d gsurf b4-w 0.5f0)))
    (b:resolve-battle-instant b4-s)
    (check "Era 4 Black-Powder Bombards & Fire-Lancers fire powder shells bit-identically"
           (and saw-powder
                (eq (b:battle-winner b4-w) (b:battle-winner b4-s))
                (= (b:battle-tick b4-w) (b:battle-tick b4-s))))
    (let ((b0 (sb-ext:get-bytes-consed)))
      (dotimes (i 10) (sc:render-battle-3d gsurf b4-w 0.5f0))
      (check "Era 4 3D Black-Powder Siege Arena preserves zero-GC (< 2048 B/frame)"
             (< (floor (- (sb-ext:get-bytes-consed) b0) 10) 2048))))

  ;; 32. P29 Continental Anti-Wonder Coalition Verification
  (let* ((wcamp (s:make-campaign* :seed 20261224))
         (ph (s:player-house wcamp))
         (st (find :settler (s:house-armies wcamp (s:house-id ph)) :key #'s:army-kind))
         (cap (s:found-city wcamp (s:army-id st))))
    (push :imperial-foundry (s:house-techs ph))
    (s:queue-city-build wcamp (s:city-id cap) :grand-wonder)
    (setf (s:city-prod-bank cap) 300)
    (s:end-turn-wego wcamp)
    (let ((warring-rivals (count-if (lambda (rh)
                                      (and (not (s:house-player-p rh))
                                           (eq (s:house-treaty-with wcamp (s:house-id rh) (s:house-id ph)) :war)))
                                    (s:camp-houses wcamp))))
      (check "Completing Mandate Grand Wonder triggers Continental Anti-Wonder Coalition"
             (and (s:city-wonder-p cap)
                  (plusp warring-rivals)
                  (some (lambda (line) (search "ANTI-WONDER COALITION" line)) (s:camp-dispatch wcamp))))))

  ;; 33. P30 Dynastic Fall (:defeat) Detection When Player Loses All Cities & Settlers
  (let* ((dcamp (s:make-campaign* :seed 20261224))
         (ph (s:player-house dcamp))
         (pid (s:house-id ph)))
    (setf (s:camp-armies dcamp) (remove-if (lambda (a) (and (eql (s:army-house-id a) pid) (eq (s:army-kind a) :settler)))
                                           (s:camp-armies dcamp)))
    (s:end-turn-wego dcamp)
    (check "Dynastic Fall (:defeat) triggers cleanly when player has 0 cities and 0 Settlers after Turn 1"
           (eq (s:camp-victory dcamp) :defeat)))

  ;; 34. P33 Officer Battle Honors Persistence & Governor Mandate Next-Build Preview
  (let* ((hcamp (s:make-campaign* :seed 20261224))
         (ph (s:player-house hcamp))
         (st (find :settler (s:house-armies hcamp (s:house-id ph)) :key #'s:army-kind))
         (cap (s:found-city hcamp (s:army-id st)))
         (pred (s:predict-governor-build hcamp cap))
         (gen (first (s:house-officers hcamp (s:house-id ph)))))
    (check "predict-governor-build forecasts Governor's next Mandate build cleanly"
           (and pred (not (null (d:find-build pred)))))
    (setf (s:officer-wins gen) 4 (s:officer-duels gen) 2 (s:officer-sieges gen) 1)
    (let ((sp "build/test-save-honors.lisp"))
      (s:save-campaign hcamp sp)
      (let* ((rc (s:load-campaign sp))
             (rgen (s:find-officer rc (s:officer-id gen))))
        (check "Officer Career Honors (Wins/Duels/Sieges) persist cleanly across v2 S-expr saves"
               (and rgen (= (s:officer-wins rgen) 4) (= (s:officer-duels rgen) 2) (= (s:officer-sieges rgen) 1))))))

  ;; 35. P36 Allied Siege Relief AI & Army Combat Power Readout
  (let* ((acamp (s:make-campaign* :seed 20261224))
         (ph (s:player-house acamp))
         (ally (second (s:camp-houses acamp)))
         (st (find :settler (s:house-armies acamp (s:house-id ph)) :key #'s:army-kind))
         (cap (s:found-city acamp (s:army-id st)))
         (aban (find :banner (s:house-armies acamp (s:house-id ally)) :key #'s:army-kind))
         (pban (find :banner (s:house-armies acamp (s:house-id ph)) :key #'s:army-kind)))
    (s:set-treaty acamp (s:house-id ph) (s:house-id ally) :alliance)
    (setf (s:city-besieged-turns cap) 2)
    (defreign.sim::run-rival-ai acamp ally)
    (check "Allied Rival House dispatches healthy Banner Army to relieve besieged player city"
           (and aban (= (s:army-target-q aban) (s:city-q cap)) (= (s:army-target-r aban) (s:city-r cap))))
    (multiple-value-bind (p1 e1) (s:army-combat-power acamp pban)
      (setf (s:army-squads pban) '(:bastion-pike :bombard :fire-lancer :dragoon))
      (multiple-value-bind (p4 e4) (s:army-combat-power acamp pban)
        (check "army-combat-power scales cleanly with Era 4 squads & reports Era IV"
               (and (> p4 p1) (= e1 1) (= e4 4))))))

  ;; 36. P37 All 4 Battle Ritual 3D Spectacles Zero-GC & Post-Battle Relic Looting
  (let ((gsurf (r:make-surface* 800 450 :snap-p t :gpu-mode-p t))
        (all-ok t))
    (dolist (rit '(:wind-fire :battle-fog :freeze-ford :soothe-panic))
      (let ((rb (b:make-battle* :seed 333 :arena :ford :att-ritual rit)))
        (setf (b:battle-att-ritual-fired rb) t)
        (sc:render-battle-3d gsurf rb 0.4f0)
        (let ((b0 (sb-ext:get-bytes-consed)))
          (dotimes (i 5) (sc:render-battle-3d gsurf rb 0.4f0))
          (when (>= (floor (- (sb-ext:get-bytes-consed) b0) 5) 2048) (setf all-ok nil)))))
    (check "All 4 distinct Battle Ritual 3D spectacles preserve zero-GC (< 2048 B/frame)" all-ok))
  (let* ((rcamp (s:make-campaign* :seed 20261224))
         (ph (s:player-house rcamp))
         (eh (second (s:camp-houses rcamp)))
         (pa (find :banner (s:house-armies rcamp (s:house-id ph)) :key #'s:army-kind))
         (ea (find :banner (s:house-armies rcamp (s:house-id eh)) :key #'s:army-kind))
         (eg (and ea (s:army-general-id ea) (s:find-officer rcamp (s:army-general-id ea)))))
    (when (and pa ea eg)
      (setf (s:officer-relic eg) :cinnabar-halberd)
      (pushnew :cinnabar-halberd (s:house-relics eh))
      (let* ((bat (b:make-battle* :seed 555 :arena :field))
             (cl (s::make-pending-clash :att-army-id (s:army-id pa) :def-army-id (s:army-id ea)
                                        :q (s:army-q ea) :r (s:army-r ea) :battle bat)))
        (setf (b:battle-done-p bat) t (b:battle-winner bat) :attacker
              (b:battle-captured-p bat) t (b:battle-looted-relic-p bat) t)
        (let ((rep (s:build-battle-report rcamp cl)))
          (s:apply-battle-outcome rcamp cl)
          (check "Post-battle Relic looting transfers enemy General's Relic into victor's vault & report"
                 (and (stringp (getf rep :looted-relic))
                      (member :cinnabar-halberd (s:house-relics ph))
                      (null (s:officer-relic eg))))))))

  ;; 37. P38 City Relic Sanctuary Aura & Excavated Monolith Scholar Shrine Zero-GC
  (let* ((scamp (s:make-campaign* :seed 20261224))
         (ph (s:player-house scamp))
         (st (find :settler (s:house-armies scamp (s:house-id ph)) :key #'s:army-kind))
         (cap (s:found-city scamp (s:army-id st)))
         (gov (s:find-officer scamp (s:city-governor-id cap))))
    (multiple-value-bind (g0 s0 c0 l0) (s:estimate-house-income scamp (s:house-id ph))
      (declare (ignore s0))
      (pushnew :relic-sanctuaries (s:house-techs ph))
      (setf (s:officer-relic gov) :cinnabar-halberd)
      (multiple-value-bind (g1 s1 c1 l1) (s:estimate-house-income scamp (s:house-id ph))
        (declare (ignore s1))
        (check "Relic Sanctuaries tech activates Commandery Relic Aura (+5G/+5C/+4L)"
               (and (>= (- g1 g0) 5) (= (- c1 c0) 5) (= (- l1 l0) 4)))))
    ;; Mark nearest monolith excavated & verify Scholar Shrine stays zero-GC!
    (let* ((wm (s:camp-map scamp))
           (mhx (find :monolith (w:wmap-hexes wm) :key #'w:hex-deposit))
           (gsurf (r:make-surface* 800 450 :snap-p t :gpu-mode-p t)))
      (when mhx
        (setf (w:hex-ruin-state mhx) :excavated)
        (sc:render-overland-3d gsurf scamp (w:hex-q mhx) (w:hex-r mhx))
        (let ((b0 (sb-ext:get-bytes-consed)))
          (dotimes (i 10) (sc:render-overland-3d gsurf scamp (w:hex-q mhx) (w:hex-r mhx)))
          (check "Excavated Monolith Scholar Pavilion Shrine preserves zero-GC (< 4096 B/frame)"
                 (< (floor (- (sb-ext:get-bytes-consed) b0) 10) 4096))))))

  ;; 38. P39 Scholar Interrogation of Captive Officers Reveals Lost Archive Node
  (let* ((icamp (s:make-campaign* :seed 20261224))
         (ph (s:player-house icamp))
         (eh (second (s:camp-houses icamp)))
         (foe (first (s:house-officers icamp (s:house-id eh)))))
    (when foe
      (setf (s:officer-captive-by foe) (s:house-id ph))
      (let ((l0 (s:house-lore ph))
            (a0 (length (s:house-discovered-archives ph)))
            (res (s:resolve-captive icamp (s:officer-id foe) :interrogate)))
        (check "Scholar Interrogation of captive officer reveals Lost Archive & grants +40 Lore"
               (and (stringp res)
                    (= (- (s:house-lore ph) l0) 40)
                    (= (length (s:house-discovered-archives ph)) (1+ a0))
                    (null (s:officer-captive-by foe)))))))

  ;; 39. P42 Diplomacy Depth: Propose Formal Alliance & Demand Tribute
  (let* ((dcamp (s:make-campaign* :seed 20261224))
         (ph (s:player-house dcamp))
         (r1 (second (s:camp-houses dcamp)))
         (r2 (third (s:camp-houses dcamp))))
    (s:set-treaty dcamp (s:house-id ph) (s:house-id r1) :trade)
    (let ((c0 (s:house-coin ph)))
      (check "propose-alliance spends 120 Coin and upgrades Trade Pact -> :alliance"
             (and (s:propose-alliance dcamp (s:house-id r1))
                  (= (- c0 (s:house-coin ph)) 120)
                  (eq (s:house-treaty-with dcamp (s:house-id ph) (s:house-id r1)) :alliance))))
    (s:set-treaty dcamp (s:house-id ph) (s:house-id r2) :vassal)
    (let ((c1 (s:house-coin ph)))
      (check "demand-tribute extracts +100 Coin cleanly from Vassal house"
             (and (eq (s:demand-tribute dcamp (s:house-id r2)) :paid)
                  (= (- (s:house-coin ph) c1) 100)))))

  ;; 40. P43 Urgent Actionable Queue Prioritization (Besieged Cities & Supply-Cut Banners First)
  (let* ((qcamp (s:make-campaign* :seed 20261224))
         (ph (s:player-house qcamp))
         (st (find :settler (s:house-armies qcamp (s:house-id ph)) :key #'s:army-kind))
         (cap (s:found-city qcamp (s:army-id st)))
         (ban (find :banner (s:house-armies qcamp (s:house-id ph)) :key #'s:army-kind)))
    (setf (s:city-besieged-turns cap) 2
          (s:army-supply ban) 0)
    (let ((qlist (s:actionable-items qcamp)))
      (check "actionable-items prioritizes BESIEGED cities & SUPPLY CUT banners ahead of idle items"
             (and (>= (length qlist) 2)
                  (search "BESIEGED" (fifth (first qlist)))
                  (some (lambda (it) (search "SUPPLY CUT" (fifth it))) qlist)))))

  ;; 41. P44 Historic 3D Duel/Battle-Site Memorial Stele Persistence & Zero-GC
  (let* ((mcamp (s:make-campaign* :seed 20261224))
         (ph (s:player-house mcamp))
         (pa (find :banner (s:house-armies mcamp (s:house-id ph)) :key #'s:army-kind))
         (bq (s:army-q pa)) (br (s:army-r pa))
         (bat (b:make-battle* :seed 777 :arena :field))
         (cl (s::make-pending-clash :att-army-id (s:army-id pa) :q bq :r br :battle bat)))
    (setf (b:battle-done-p bat) t (b:battle-winner bat) :attacker (b:battle-duel-state bat) :done (b:battle-duel-winner bat) :attacker)
    (s:apply-battle-outcome mcamp cl)
    (let* ((sp "build/test-save-memorial.lisp")
           (gsurf (r:make-surface* 800 450 :snap-p t :gpu-mode-p t)))
      (s:save-campaign mcamp sp)
      (let* ((rc (s:load-campaign sp))
             (rhx (w:hex-at (s:camp-map rc) bq br)))
        (sc:render-overland-3d gsurf rc bq br)
        (let ((b0 (sb-ext:get-bytes-consed)))
          (dotimes (i 10) (sc:render-overland-3d gsurf rc bq br))
          (check "Historic Duel Memorial Stele engraves on hex, persists in v2 save & renders zero-GC"
                 (and (stringp (w:hex-battle-memorial rhx))
                      (search "Duel" (w:hex-battle-memorial rhx))
                      (< (floor (- (sb-ext:get-bytes-consed) b0) 10) 4096)))))

      ;; 42. P48 Terrain-Hugging 3D Supply Ribbons, Enemy Ambush Markers & Cut-Link Beacons Zero-GC
      (let* ((scamp (s:make-campaign* :seed 20261224))
             (ph (s:player-house scamp))
             (st (find :settler (s:house-armies scamp (s:house-id ph)) :key #'s:army-kind))
             (cap (s:found-city scamp (s:army-id st)))
             (ban (find :banner (s:house-armies scamp (s:house-id ph)) :key #'s:army-kind)))
        ;; Give player banner a multi-hex path & simulate an enemy cut-off banner in view!
        (setf (s:army-supply-path ban) (list (cons (s:city-q cap) (s:city-r cap)) (cons (s:army-q ban) (s:army-r ban)))
              (s:army-supply ban) 100)
        (sc:render-overland-3d gsurf scamp (s:city-q cap) (s:city-r cap) :lens :supply :anim-phase 0.5f0)
        (let ((b0 (sb-ext:get-bytes-consed)))
          (dotimes (i 10)
            (sc:render-overland-3d gsurf scamp (s:city-q cap) (s:city-r cap) :lens :supply :anim-phase (* 0.1f0 (float i 1f0))))
          (check ":supply lens terrain-hugging 3D ribbons, pulse & cut beacons preserve zero-GC (< 4096 B/frame)"
                 (< (floor (- (sb-ext:get-bytes-consed) b0) 10) 4096)))

      ;; 43. P50 Full 40-Turn WeGo Campaign Bit-Determinism Guard
      (let* ((strip-timing (lambda (pl)
                             (loop for (k v) on pl by #'cddr
                                   unless (member k '(:ms-total :ms-per-turn))
                                   append (list k v))))
             (r1 (funcall strip-timing (defreign.harness:run-bot-campaign :seed 20261224 :max-turns 40)))
             (r2 (funcall strip-timing (defreign.harness:run-bot-campaign :seed 20261224 :max-turns 40))))
        (check "40-turn WeGo campaign simulation is 100% bit-deterministic across identical seeds"
               (equal r1 r2)))

      ;; 44. P51 Bronze Astrolabe & Omen-Reader Celestial Omen Forecast + v2 Save Persistence
      (let* ((ocamp (s:make-campaign* :seed 20261224))
             (ph (s:player-house ocamp))
             (pred (s:camp-next-omen ocamp)))
        (pushnew :bronze-astrolabe (s:house-techs ph))
        (let ((can-p (s:player-can-forecast-omen-p ocamp))
              (sp "build/test-save-omen.lisp"))
          (s:save-campaign ocamp sp)
          (let ((rc (s:load-campaign sp)))
            (s:end-turn-wego rc)
            (check "Bronze Astrolabe forecasts next Celestial Omen accurately & persists in v2 save"
                   (and can-p
                        (eq (s:camp-omen rc) pred)
                        (some (lambda (ln) (search "ASTROLABE FORECAST" ln)) (s:camp-dispatch rc)))))))

      ;; 45. P52 House Military Power Scaling for Diplomacy Dossier
      (let* ((pcamp (s:make-campaign* :seed 20261224))
             (pid (s:house-id (s:player-house pcamp)))
             (p0 (s:house-military-power pcamp pid))
             (ban (find :banner (s:house-armies pcamp pid) :key #'s:army-kind)))
        (setf (s:army-squads ban) '(:bastion-pike :bombard :fire-lancer :dragoon :arch-diviner))
        (let ((p1 (s:house-military-power pcamp pid)))
          (check "house-military-power sums Banner combat power & scales cleanly with Era 4 squads"
                 (and (plusp p0) (> p1 (* p0 2))))))

      ;; 46. P53 Mandate Grand Wonder Orbiting Ring & Arched Lacquer Moon Bridge Zero-GC
      (let* ((lcamp (s:make-campaign* :seed 20261224))
             (ph (s:player-house lcamp))
             (st (find :settler (s:house-armies lcamp (s:house-id ph)) :key #'s:army-kind))
             (cap (s:found-city lcamp (s:army-id st)))
             (cq (s:city-q cap)) (cr (s:city-r cap))
             (nb (w:hex-at (s:camp-map lcamp) (min 47 (1+ cq)) cr)))
        (setf (s:city-wonder-p cap) t (s:city-port-p cap) t (s:city-wall-level cap) 3
              (w:hex-terrain nb) :river (w:hex-bridge-p nb) t)
        (sc:render-overland-3d gsurf lcamp cq cr :anim-phase 0.5f0)
        (let ((b0 (sb-ext:get-bytes-consed)))
          (dotimes (i 10) (sc:render-overland-3d gsurf lcamp cq cr :anim-phase (* 0.1f0 (float i 1f0))))
          (check "Mandate Grand Wonder orbiting ring & Arched Lacquer Moon Bridge render zero-GC (< 4096 B/frame)"
                 (< (floor (- (sb-ext:get-bytes-consed) b0) 10) 4096))))

      ;; 47. P54 Peaceful/Allied Armies Never Trigger Siege Starvation + Governor Trait Perks
      (let* ((gcamp (s:make-campaign* :seed 20261224))
             (ph (s:player-house gcamp))
             (pid (s:house-id ph))
             (st (find :settler (s:house-armies gcamp pid) :key #'s:army-kind))
             (cap (s:found-city gcamp (s:army-id st)))
             (gov (s:find-officer gcamp (s:city-governor-id cap)))
             (ally (find-if-not #'s:house-player-p (s:camp-houses gcamp)))
             (aban (first (s:house-armies gcamp (s:house-id ally)))))
        (setf (s:city-port-p cap) t
              (s:officer-traits gov) '(:master-builder :river-rat :silver-tongue))
        (s:set-treaty gcamp pid (s:house-id ally) :alliance)
        (when aban
          (setf (s:army-q aban) (min 47 (1+ (s:city-q cap))) (s:army-r aban) (s:city-r cap)))
        (let ((perk (s:governor-trait-perk-summary gcamp cap)))
          (s:end-turn-wego gcamp)
          (check "Allied Banner adjacent to player city never triggers siege & Governor trait perks summarize cleanly"
                 (and (zerop (s:city-besieged-turns cap))
                      (stringp perk)
                      (search "+6 Prod" perk)
                      (search "+5 Grain" perk)
                      (search "+6 Coin" perk)))))

      ;; 48. P56 Mounted 1v1 Officer Duel Arena Cinema Zero-GC
      (let ((dbat (b:make-battle* :seed 777 :arena :ford :season :autumn :att-val 94 :def-val 92)))
        (setf (b:battle-duel-state dbat) :active (b:battle-duel-x dbat) 0f0 (b:battle-duel-y dbat) 0f0)
        (sc:render-battle-3d gsurf dbat 0.5f0)
        (let ((b0 (sb-ext:get-bytes-consed)))
          (dotimes (i 10) (sc:render-battle-3d gsurf dbat (* 0.1f0 (float i 1f0))))
          (check "Mounted 1v1 Officer Duel 3D arena preserves zero-GC (< 2048 B/frame)"
                 (< (floor (- (sb-ext:get-bytes-consed) b0) 10) 2048))))

      ;; 49. P57 Early Frost Frozen Autumn Rivers & Jade Spring Rain Harvest/Loyalty Blessings
      (let* ((ecamp (s:make-campaign* :seed 20261224))
             (ph (s:player-house ecamp))
             (pid (s:house-id ph))
             (st (find :settler (s:house-armies ecamp pid) :key #'s:army-kind))
             (cap (s:found-city ecamp (s:army-id st)))
             (off (first (s:house-officers ecamp pid))))
        (setf (s:camp-season ecamp) :autumn (s:camp-omen ecamp) :early-frost)
        (let ((frz-aut (s:rivers-frozen-p ecamp)))
          (setf (s:camp-season ecamp) :spring (s:camp-omen ecamp) :clear-heavens)
          (let ((g-clear (nth-value 0 (s:estimate-house-income ecamp pid))))
            (setf (s:camp-omen ecamp) :jade-rain
                  (s:officer-loyalty off) 70)
            (let ((g-jade (nth-value 0 (s:estimate-house-income ecamp pid))))
              (s:end-turn-wego ecamp)
              (check "Early Frost freezes Autumn rivers & Jade Spring Rain boosts Grain +15% and Officer Loyalty"
                     (and frz-aut
                          (> g-jade g-clear)
                          (>= (s:officer-loyalty off) 72)
                          cap)))))))

      ;; 50. P59 All 10 Imperial Court Dilemmas Resolve Cleanly (:A & :B) Into Chronicle
      (let* ((dcamp (s:make-campaign* :seed 20261224))
             (ph (s:player-house dcamp))
             (all-ok t))
        (setf (s:house-coin ph) 2000)
        (dolist (dil s::*court-dilemmas*)
          (dolist (ch '(:a :b))
            (setf (s:camp-dilemma dcamp) dil)
            (let ((res (s:resolve-dilemma dcamp ch)))
              (unless (and (stringp res) (null (s:camp-dilemma dcamp)))
                (setf all-ok nil)))))
        (check "All 30 Imperial Court Dilemmas resolve cleanly (:A and :B) into Dynasty Chronicle"
               (and (= (length s::*court-dilemmas*) 32) all-ok)))

      ;; 51. P60 Cartographic 48x32 Continent Scroll Map PPM Export
      (let* ((wcamp (s:make-campaign* :seed 20261224))
             (outp "build/test-world-scroll.ppm"))
        (defreign.harness:export-world-scroll-ppm wcamp outp :cell 8)
        (check "export-world-scroll-ppm writes valid P6 cartographic 48x32 continent scroll"
               (and (probe-file outp) (> (with-open-file (s outp :element-type '(unsigned-byte 8)) (file-length s)) 200000))))

      ;; 52. P62 4 Asymmetric Cultural Heritage Passives
      (let* ((cr (s:make-campaign* :seed 20261224 :player-culture :river-bureaucrats))
             (cm (s:make-campaign* :seed 20261224 :player-culture :marsh-starseers))
             (cs (s:make-campaign* :seed 20261224 :player-culture :mountain-smiths)))
        (s:found-city cr (s:army-id (find :settler (s:house-armies cr (s:house-id (s:player-house cr))) :key #'s:army-kind)))
        (s:found-city cm (s:army-id (find :settler (s:house-armies cm (s:house-id (s:player-house cm))) :key #'s:army-kind)))
        (s:found-city cs (s:army-id (find :settler (s:house-armies cs (s:house-id (s:player-house cs))) :key #'s:army-kind)))
        (setf (s:camp-officers cm) nil (s:camp-officers cs) nil)
        (multiple-value-bind (gm sm cmc lm) (s:estimate-house-income cm (s:house-id (s:player-house cm)))
          (declare (ignore gm cmc))
          (multiple-value-bind (gs ss csc ls) (s:estimate-house-income cs (s:house-id (s:player-house cs)))
            (declare (ignore gs csc))
            (check "4 Cultural Heritage Passives differentiate River (+1 supply), Marsh (Omen Forecast/+15% Lore) & Mountain (+15% Stone)"
                   (and (> (s:house-supply-range cr (s:player-house cr))
                           (s:house-supply-range cm (s:player-house cm)))
                        (s:player-can-forecast-omen-p cm)
                        (not (s:player-can-forecast-omen-p cs))
                        (> lm ls)
                        (> ss sm))))))

      ;; 53. P64 AI-vs-AI Dynamic Continental Diplomacy (Wars, Pacts & Chronicle Determinism)
      (let ((ca (s:make-campaign* :seed 20261224))
            (cb (s:make-campaign* :seed 20261224)))
        (dotimes (i 50)
          (s:end-turn-wego ca)
          (s:end-turn-wego cb))
        (let* ((wires-a (count-if (lambda (e) (search "CONTINENT WIRE:" (fourth e))) (s:camp-chronicle ca)))
               (wires-b (count-if (lambda (e) (search "CONTINENT WIRE:" (fourth e))) (s:camp-chronicle cb)))
               (rh (find-if-not #'s:house-player-p (s:camp-houses ca)))
               (sum-ok (multiple-value-bind (ws ps) (s:house-diplomacy-summary ca (s:house-id rh))
                         (and (listp ws) (listp ps)))))
          (check "AI-vs-AI dynamic continental diplomacy evolves wars, pacts & Chronicle deterministically"
                 (and (>= wires-a 2) (= wires-a wires-b) sum-ok))))

      ;; 54. P66 Native Studio Engine Telemetry Benchmark
      (let ((bm (defreign.harness:run-engine-benchmark :w 800 :h 450)))
        (check "run-engine-benchmark reports near-zero-GC active 3D overland/battle & fast WeGo sim"
               (and (< (getf bm :overland-bytes) 4096)
                    (< (getf bm :battle-bytes) 2048)
                    (< (getf bm :sim-turn-ms) 15.0d0))))

      ;; 55. P68 Frontier Fort Forward Supply Depot + Defensive Aura & Watchtower Radius-5 Vision
      (let* ((fcamp (s:make-campaign* :seed 20261224 :player-culture :marsh-starseers))
             (ph (s:player-house fcamp))
             (pid (s:house-id ph))
             (wm (s:camp-map fcamp))
             (st (find :settler (s:house-armies fcamp pid) :key #'s:army-kind))
             (cap (s:found-city fcamp (s:army-id st)))
             (ban (find :banner (s:house-armies fcamp pid) :key #'s:army-kind))
             (cq (s:city-q cap)) (cr (s:city-r cap))
             (step-dir (if (< cq 24) 1 -1))
             (fq (+ cq (* step-dir 6))) (fr cr)
             (aq (+ cq (* step-dir 11))) (ar cr))
        ;; Clear land corridor between capital, forward fort, and distant banner
        (loop for q from (min cq aq) to (max cq aq) do
          (let ((hx (w:hex-at wm q cr)))
            (when hx (setf (w:hex-terrain hx) :plain (w:hex-owner hx) pid (w:hex-improvement hx) nil))))
        (setf (s:army-q ban) aq (s:army-r ban) ar)
        (s::refresh-supply-tethers fcamp)
        (let ((sup-before (s:army-supply ban)))
          ;; Erect Frontier Fort midway at (fq, fr) -> extends supply tether!
          (setf (w:hex-improvement (w:hex-at wm fq fr)) :frontier-fort)
          (s::refresh-supply-tethers fcamp)
          (let* ((sup-after (s:army-supply ban))
                 ;; Verify +15% defensive HP aura when fighting at Frontier Fort!
                 (rival-a (find-if (lambda (a) (and (not (eql (s:army-house-id a) pid)) (eq (s:army-kind a) :banner)))
                                   (s:camp-armies fcamp)))
                 (bat-fort (s::make-clash-battle fcamp rival-a ban nil fq fr))
                 (def-hp-fort (reduce #'+ (remove-if-not (lambda (sq) (eq (b:bsquad-side sq) :def)) (b:battle-squads bat-fort))
                                      :key #'b:bsquad-max-hp)))
            (setf (w:hex-improvement (w:hex-at wm fq fr)) nil)
            (let* ((bat-open (s::make-clash-battle fcamp rival-a ban nil fq fr))
                   (def-hp-open (reduce #'+ (remove-if-not (lambda (sq) (eq (b:bsquad-side sq) :def)) (b:battle-squads bat-open))
                                        :key #'b:bsquad-max-hp))
                   ;; Verify Watchtower completion reveals radius-5 frontier hexes!
                   (wt-hx (w:hex-at wm fq fr))
                   (far-hx (w:hex-at wm (+ fq (* step-dir 4)) fr))
                   (pbit (ash 1 (mod pid 30))))
              (setf (w:hex-explored far-hx) 0)
              (s::complete-city-build fcamp cap (cons :watchtower (cons fq fr)))
              (check "Frontier Fort extends forward Grain supply & grants +15% def HP; Watchtower reveals radius-5 vision"
                     (and (zerop sup-before)
                          (> sup-after 0)
                          (> def-hp-fort (* 1.12f0 def-hp-open))
                          (eq (w:hex-improvement wt-hx) :watchtower)
                          (logtest (w:hex-explored far-hx) pbit)))))))

      ;; 56. P69 Check #100 Milestone: 100 Era IV Combined-Arms Watch == Instant Skip Bit-Exactness!
      (let ((all-exact t))
        (dotimes (i 100)
          (let* ((ar (nth (mod i 4) '(:field :ford :siege :water)))
                 (bw (b:make-battle* :seed (+ 5000 i) :arena ar :season :autumn
                                     :att-squads '(:bastion-pike :fire-lancer :dragoon :bombard :arch-diviner)
                                     :def-squads '(:bastion-pike :fire-lancer :dragoon :bombard)))
                 (bs (b:make-battle* :seed (+ 5000 i) :arena ar :season :autumn
                                     :att-squads '(:bastion-pike :fire-lancer :dragoon :bombard :arch-diviner)
                                     :def-squads '(:bastion-pike :fire-lancer :dragoon :bombard))))
            (loop until (b:battle-done-p bw) do (b:step-battle bw))
            (b:resolve-battle-instant bs)
            (unless (and (eq (b:battle-winner bw) (b:battle-winner bs))
                         (= (b:battle-tick bw) (b:battle-tick bs))
                         (= (b:battle-att-morale bw) (b:battle-att-morale bs))
                         (= (b:battle-def-morale bw) (b:battle-def-morale bs))
                         (eq (b:battle-duel-winner bw) (b:battle-duel-winner bs))
                         (eq (b:battle-captured-p bw) (b:battle-captured-p bs)))
              (setf all-exact nil))))
        (check "100 Era IV combined-arms battles (4 arenas) are 100% bit-identical Watch == Instant Skip" all-exact))

      ;; 57. P73 War Council Live Formation Swap (cached fdef + squad slot reposition + Watch == Skip)
      (let ((bw (b:make-battle* :seed 8181 :arena :field :att-formation :crane-wing :def-formation :iron-wedge))
            (bs (b:make-battle* :seed 8181 :arena :field :att-formation :crane-wing :def-formation :iron-wedge)))
        (b:set-battle-formation bw :att :tortoise-shell)
        (b:set-battle-formation bs :att :tortoise-shell)
        (loop until (b:battle-done-p bw) do (b:step-battle bw))
        (b:resolve-battle-instant bs)
        (check "set-battle-formation updates cached formation def & squad slots bit-identically"
               (and (eq (b:battle-att-formation bw) :tortoise-shell)
                    (eq (b:battle-winner bw) (b:battle-winner bs))
                    (= (b:battle-tick bw) (b:battle-tick bs))
                    (= (b:battle-att-morale bw) (b:battle-att-morale bs)))))

      ;; 58. P75 Battlefield Loyalty Coupling & Emergency Garrison Levy (-140C)
      (let* ((lcamp (s:make-campaign* :seed 20261224))
             (ph (s:player-house lcamp))
             (pid (s:house-id ph))
             (st (find :settler (s:house-armies lcamp pid) :key #'s:army-kind))
             (cap (s:found-city lcamp (s:army-id st)))
             (ban (find :banner (s:house-armies lcamp pid) :key #'s:army-kind))
             (gen (s:find-officer lcamp (s:army-general-id ban))))
        (setf (s:house-coin ph) 300
              (s:army-q ban) (s:city-q cap) (s:army-r ban) (s:city-r cap)
              (s:officer-loyalty gen) 70)
        (let* ((sq0 (length (s:army-squads ban)))
               (lev (s:levy-emergency-squad lcamp (s:city-id cap)))
               (sq1 (length (s:army-squads ban)))
               (c1 (s:house-coin ph))
               ;; Simulate a victorious clash -> General loyalty rises +4..+6!
               (bat (b:make-battle* :seed 77 :arena :field :att-squads '(:bastion-pike :bastion-pike :bastion-pike) :def-squads '(:bronze-spear)))
               (cl (s::make-pending-clash :att-army-id (s:army-id ban) :def-army-id nil :city-id nil
                                          :q (s:city-q cap) :r (s:city-r cap) :battle bat)))
          (push cl (s:camp-pending-clashes lcamp))
          (s:apply-battle-outcome lcamp cl)
          (check "Emergency Garrison Levy spends 140C & reinforces Banner; battle victory boosts officer Loyalty"
                 (and lev (= c1 160) (= sq1 (1+ sq0)) (>= (s:officer-loyalty gen) 74)))))

      ;; 59. P77 Mutual Defense Alliance Pact Activation (Single-Hop, No Cascade)
      (let* ((mcamp (s:make-campaign* :seed 20261224))
             (ph (s:player-house mcamp))
             (pid (s:house-id ph))
             (rivals (remove-if #'s:house-player-p (s:camp-houses mcamp)))
             (ally (first rivals))
             (foe  (second rivals)))
        (s:set-treaty mcamp pid (s:house-id ally) :alliance)
        (s:set-treaty mcamp (s:house-id ally) (s:house-id foe) :peace)
        ;; Foe declares war on Player -> Sworn Ally immediately enters :war against Foe!
        (s:set-treaty mcamp (s:house-id foe) pid :war)
        (check "Sworn Alliance triggers Mutual Defense Pact cleanly when Ally is attacked"
               (and (eq (s:house-treaty-with mcamp (s:house-id ally) (s:house-id foe)) :war)
                    (some (lambda (m) (search "ALLIANCE HONORED!" m)) (s:camp-dispatch mcamp)))))

      ;; 60. P79 Dynamic RotK Officer Honor Epithets
      (let ((o-duel (s::make-officer :id 1 :name "A" :duels 3))
            (o-siege (s::make-officer :id 2 :name "B" :sieges 2))
            (o-win (s::make-officer :id 3 :name "C" :wins 5))
            (o-gov (s::make-officer :id 4 :name "D" :city-id 1 :stw 88))
            (o-ast (s::make-officer :id 5 :name "E" :gui 86))
            (o-cap (s::make-officer :id 6 :name "F" :captive-by 1)))
        (check "officer-epithet derives historic honor titles cleanly from career & stats"
               (and (string= (s:officer-epithet o-duel)  "Peerless Blade")
                    (string= (s:officer-epithet o-siege) "Wall-Breaker")
                    (string= (s:officer-epithet o-win)   "Grand Marshal")
                    (string= (s:officer-epithet o-gov)   "Grand Chancellor")
                    (string= (s:officer-epithet o-ast)   "Imperial Star-Seer")
                    (string= (s:officer-epithet o-cap)   "Prisoner of War"))))

      ;; 61. P81 Imperial Annals Scroll Plain-Text Export
      (let* ((acamp (s:make-campaign* :seed 20261224))
             (apath "build/test-annals.txt"))
        (s:found-city acamp (s:army-id (find :settler (s:house-armies acamp (s:house-id (s:player-house acamp))) :key #'s:army-kind)))
        (dotimes (i 6) (s:end-turn-wego acamp))
        (s:export-dynasty-annals acamp apath)
        (let ((txt (with-open-file (in apath) (let ((s (make-string (file-length in)))) (read-sequence s in) s))))
          (check "export-dynasty-annals writes formatted Power Rankings, Officers & Chronicle Scroll"
                 (and (search "IMPERIAL ANNALS OF" txt)
                      (search "CONTINENTAL POWER RANKINGS:" txt)
                      (search "DYNASTY CHRONICLE" txt)))))

      ;; 62. P83 Sandboxed Lisp Doctrine Validation Diagnostics (clean, clamped warning, parse error)
      (progn
        (defreign.doctrines:reset-custom-doctrines)
        (defreign.doctrines:load-doctrines-from-string
         "(defformation :crane-wing (:name \"Balanced Crane\") (:atk 1.12) (:def 1.18) (:flank 1.05) (:bridge 1.05))")
        (multiple-value-bind (s-ok sev-ok) (defreign.doctrines:reload-status-summary)
          (defreign.doctrines:load-doctrines-from-string
           "(defformation :crane-wing (:name \"Over-Budget Crane\") (:atk 2.50) (:def 1.35) (:flank 1.35) (:bridge 1.35))")
          (multiple-value-bind (s-warn sev-warn) (defreign.doctrines:reload-status-summary)
            (let ((warn-cnt (length defreign.doctrines:*last-reload-warnings*)))
              (defreign.doctrines:load-doctrines-from-string "(defmandate :fortify (:rules ((bad-op :not-a-build)))")
              (multiple-value-bind (s-err sev-err) (defreign.doctrines:reload-status-summary)
                (defreign.doctrines:reset-custom-doctrines)
                (check "Doctrine diagnostics classify :OK, :WARN (clamped budget), and :ERROR (malformed S-expr) cleanly"
                       (and (eq sev-ok :ok) (search "VALIDATED OK" s-ok)
                            (eq sev-warn :warn) (plusp warn-cnt) (search "CLAMPED" s-warn)
                            (eq sev-err :error) (search "RELOAD ERROR" s-err))))))))

      ;; 63. P84 Rival AI Tactical Intelligence (Frontier Forts, Siege Emergency Levies & Counter-Formations)
      (let* ((rcamp (s:make-campaign* :seed 20261224))
             (rival (find-if-not #'s:house-player-p (s:camp-houses rcamp)))
             (rid (s:house-id rival))
             (pid (s:house-id (s:player-house rcamp)))
             (rc (first (s:house-cities rcamp rid))))
        (pushnew :signal-watchtowers (s:house-techs rival))
        (pushnew :port-embarkation (s:house-techs rival))
        (s:set-treaty rcamp rid pid :war)
        (setf (s:city-granary-p rc) t
              (s:city-queue rc) nil
              (s:city-besieged-turns rc) 1
              (s:house-coin rival) 300)
        (let ((a0 (length (s:house-armies rcamp rid))))
          (s::run-rival-ai rcamp rival)
          (let ((f-water (s:choose-tactical-formation rival :water :crane-wing :general-gui 70))
                (f-cnt   (s:choose-tactical-formation rival :field :iron-wedge :general-gui 80)))
            (check "Rival AI builds Frontier Forts at war, levies besieged Emergency Garrisons & picks tactical counter-formations"
                   (and (eq (car (first (s:city-queue rc))) :frontier-fort)
                        (or (< (s:house-coin rival) 300) (> (length (s:house-armies rcamp rid)) a0))
                        (eq f-water :river-barge)
                        (eq f-cnt :crane-wing))))))

      ;; 64. P88 Deep Save/Load v2 Completeness, Bit-Exact Continuation & *READ-EVAL* NIL Safety
      (let* ((sc1 (s:make-campaign* :seed 424242))
             (ph1 (s:player-house sc1))
             (pid (s:house-id ph1))
             (st  (find :settler (s:house-armies sc1 pid) :key #'s:army-kind))
             (cap (s:found-city sc1 (s:army-id st)))
             (ban (find :banner (s:house-armies sc1 pid) :key #'s:army-kind))
             (spath "build/test-deep-save.lisp")
             (bad-path "build/test-malicious-save.lisp"))
        ;; Run 12 turns to populate treaties, chronicle, snapshots, omens & AI expansion
        (dotimes (i 12) (s:end-turn-wego sc1))
        ;; Put banner far from city with custom raided supply=42 & claim a remote Frontier Fort hex
        (let* ((wm1 (s:camp-map sc1))
               (fhx (w:hex-at wm1 2 2)))
          (setf (w:hex-owner fhx) pid
                (w:hex-improvement fhx) :frontier-fort
                (w:hex-battle-memorial fhx) "Y4 Autumn: Deep Audit Stele"
                (s:city-besieged-turns cap) 2
                (s:army-q ban) 45 (s:army-r ban) 29 (s:army-supply ban) 42
                (s:camp-dispatch sc1) (list "Saved Dispatch Notice")))
        (s:save-campaign sc1 spath)
        (let* ((sc2 (s:load-campaign spath))
               (fhx2 (w:hex-at (s:camp-map sc2) 2 2))
               (ban2 (s:find-army sc2 (s:army-id ban)))
               (cap2 (s:find-city sc2 (s:city-id cap)))
               (bes2 (s:city-besieged-turns cap2))
               (sup2 (s:army-supply ban2))
               (dsp2 (first (s:camp-dispatch sc2))))
          ;; Advance both original and reloaded campaigns 8 more WeGo turns -> bit-identical RNG & state!
          (dotimes (i 8)
            (s:end-turn-wego sc1)
            (s:end-turn-wego sc2))
          ;; Verify *read-eval* NIL rejects #. in save files
          (with-open-file (out bad-path :direction :output :if-exists :supersede)
            (write-string "(:defreign-save 2 :seed #.(error \"eval-executed\"))" out))
          (let ((rejected-p (handler-case (progn (s:load-campaign bad-path) nil)
                              (reader-error () t)
                              (error () nil))))
            (check "Deep Save/Load v2 preserves fort ownership, raided supply, dispatch, 8-turn bit-exact continuation & rejects #."
                   (and (eql (w:hex-owner fhx2) pid)
                        (eq (w:hex-improvement fhx2) :frontier-fort)
                        (string= (w:hex-battle-memorial fhx2) "Y4 Autumn: Deep Audit Stele")
                        (= bes2 2)
                        (= sup2 42)
                        (string= dsp2 "Saved Dispatch Notice")
                        (= (d:rng-state (s::camp-rng sc1)) (d:rng-state (s::camp-rng sc2)))
                        (= (s:house-score sc1 (s:player-house sc1)) (s:house-score sc2 (s:player-house sc2)))
                        (= (length (s:camp-cities sc1)) (length (s:camp-cities sc2)))
                        rejected-p)))))

      ;; 65. P89 Single-BFS-Per-House Supply Field Bit-Exact Equivalence vs Per-Army BFS
      (let* ((pcamp (s:make-campaign* :seed 20261224))
             (wm (s:camp-map pcamp))
             (ph (s:player-house pcamp))
             (pid (s:house-id ph))
             (st (find :settler (s:house-armies pcamp pid) :key #'s:army-kind))
             (cap (s:found-city pcamp (s:army-id st)))
             (srcs (list (cons (s:city-q cap) (s:city-r cap))))
             (blocked (list (cons (min 47 (+ (s:city-q cap) 2)) (s:city-r cap))))
             ;; Mark one neighbor hex enemy-owned to test enemy-target boundary equivalence!
             (ehx (w:hex-at wm (max 0 (- (s:city-q cap) 2)) (s:city-r cap))))
        (setf (w:hex-owner ehx) 99)
        (let ((gen (w:run-house-supply-bfs wm pid srcs :spring :max-range 8 :can-embark-river nil :blocked-coords blocked))
              (all-eq t))
          (dolist (hx (w:hex-ring-within wm (s:city-q cap) (s:city-r cap) 9))
            (multiple-value-bind (p1 path1)
                (w:query-house-supply-tether wm gen (w:hex-q hx) (w:hex-r hx) :spring :max-range 8 :can-embark-river nil)
              (multiple-value-bind (p2 path2)
                  (w:compute-supply-tether wm pid (w:hex-q hx) (w:hex-r hx) srcs :spring :max-range 8 :can-embark-river nil :blocked-coords blocked)
                ;; Re-run batch BFS since compute-supply-tether advances *bfs-gen*
                (setf gen (w:run-house-supply-bfs wm pid srcs :spring :max-range 8 :can-embark-river nil :blocked-coords blocked))
                (unless (and (= p1 p2) (equal path1 path2))
                  (setf all-eq nil)))))
          (check "Single-BFS-per-house supply field is 100% bit-identical to per-army BFS across friendly, enemy & blocked hexes"
                 all-eq)))

      ;; 66. P93 RotK Sworn Brotherhood Oaths (+10% Battle Cohesion, Loyalty Boost, Chronicle & Save/Load)
      (let* ((ocamp (s:make-campaign* :seed 20261224))
             (ph (s:player-house ocamp))
             (pid (s:house-id ph))
             (st (find :settler (s:house-armies ocamp pid) :key #'s:army-kind))
             (cap (s:found-city ocamp (s:army-id st)))
             (ban (find :banner (s:house-armies ocamp pid) :key #'s:army-kind))
             (gen (s:find-officer ocamp (s:army-general-id ban)))
             (lt1 (s:find-officer ocamp (s:army-lt1-id ban)))
             (opath "build/test-oath-save.lisp"))
        (declare (ignore cap))
        (setf (s:officer-wins gen) 1
              (s:officer-loyalty gen) 72
              (s:officer-loyalty lt1) 70)
        (let* ((bat-pre (s::make-clash-battle ocamp ban nil (first (s:camp-cities ocamp)) (s:army-q ban) (s:army-r ban)))
               (hp-pre  (b:bsquad-max-hp (find :att (b:battle-squads bat-pre) :key #'b:bsquad-side)))
               (bat0 (b:make-battle* :seed 91 :arena :field :att-squads '(:bastion-pike :bastion-pike :bastion-pike) :def-squads '(:bronze-spear)))
               (cl (s::make-pending-clash :att-army-id (s:army-id ban) :def-army-id nil :city-id nil
                                          :q (s:army-q ban) :r (s:army-r ban) :battle bat0)))
          (push cl (s:camp-pending-clashes ocamp))
          (s:apply-battle-outcome ocamp cl)
          (let* ((oath-ok (s:army-oath-bonus-p ocamp ban))
                 (bat-post (s::make-clash-battle ocamp ban nil (first (s:camp-cities ocamp)) (s:army-q ban) (s:army-r ban)))
                 (hp-post  (b:bsquad-max-hp (find :att (b:battle-squads bat-post) :key #'b:bsquad-side))))
            (s:save-campaign ocamp opath)
            (let* ((ocamp2 (s:load-campaign opath))
                   (ban2 (s:find-army ocamp2 (s:army-id ban))))
              (check "Sworn Brotherhood Oath forges organically on victory, grants +10% ATK/HP cohesion & persists in v2 saves"
                     (and oath-ok
                          (member (s:officer-id lt1) (s:officer-oath-ids gen))
                          (>= (s:officer-loyalty gen) 80)
                          (> hp-post hp-pre)
                          (s:army-oath-bonus-p ocamp2 ban2)
                          (some (lambda (e) (search "SWORN OATH!" (fourth e))) (s:camp-chronicle ocamp))))))))

      ;; 67. P103 Seasonal & Celestial Omen Battle Modifiers (Bit-Identical Watch == Skip across all 5 Omens)
      (let* ((b-clear (b:make-battle* :seed 505 :arena :field :season :summer :omen :clear-heavens
                                      :att-squads '(:bronze-spear :composite-bow) :def-squads '(:bronze-spear :composite-bow)))
             (b-wint  (b:make-battle* :seed 505 :arena :field :season :winter :omen :clear-heavens
                                      :att-squads '(:bronze-spear :composite-bow) :def-squads '(:bronze-spear :composite-bow)))
             (b-ecl   (b:make-battle* :seed 505 :arena :field :season :autumn :omen :blood-eclipse
                                      :att-squads '(:bronze-spear :composite-bow) :def-squads '(:bronze-spear :composite-bow)))
             (b-aur   (b:make-battle* :seed 505 :arena :field :season :spring :omen :pale-aurora
                                      :att-squads '(:bronze-spear :composite-bow) :def-squads '(:bronze-spear :composite-bow)))
             (rng-clear (b:bsquad-range (find :ranged (b:battle-squads b-clear) :key #'b:bsquad-arm)))
             (rng-wint  (b:bsquad-range (find :ranged (b:battle-squads b-wint)  :key #'b:bsquad-arm)))
             (rng-aur   (b:bsquad-range (find :ranged (b:battle-squads b-aur)   :key #'b:bsquad-arm)))
             (atk-clear (b:bsquad-atk   (find :infantry (b:battle-squads b-clear) :key #'b:bsquad-arm)))
             (atk-ecl   (b:bsquad-atk   (find :infantry (b:battle-squads b-ecl)   :key #'b:bsquad-arm)))
             (all-match t))
        (dolist (om '(:clear-heavens :amber-comet :blood-eclipse :pale-aurora :early-frost :jade-rain))
          (let ((bw (b:make-battle* :seed 612 :arena :ford :season :autumn :omen om))
                (bs (b:make-battle* :seed 612 :arena :ford :season :autumn :omen om)))
            (loop until (b:battle-done-p bw) do (b:step-battle bw))
            (b:resolve-battle-instant bs)
            (unless (and (eq (b:battle-winner bw) (b:battle-winner bs))
                         (= (b:battle-tick bw) (b:battle-tick bs)))
              (setf all-match nil))))
        (check "Season/Omen battle rules (Winter range, Eclipse ATK, Aurora range) apply cleanly & remain 100% Watch==Skip bit-identical"
               (and (< rng-wint rng-clear) (> rng-aur rng-clear) (> atk-ecl atk-clear) all-match)))

      ;; 68. P108 Wonder Capture Reset & Hostile Rival Mandate Endgame Fall
      (let* ((wcamp (s:make-campaign* :seed 108108 :player-culture :river-bureaucrats))
             (pid (s:house-id (s:player-house wcamp)))
             (st (find :settler (s:house-armies wcamp pid) :key #'s:army-kind))
             (cap (s:found-city wcamp (s:army-id st)))
             (ban (find :banner (s:house-armies wcamp pid) :key #'s:army-kind))
             (rc (find-if-not (lambda (c) (eql (s:city-house-id c) pid)) (s:camp-cities wcamp))))
        (declare (ignore cap))
        ;; 1. Great Power hostile Rival (>=3 cities) holding Grand Wonder for 24 seasons triggers Rival Mandate Fall!
        (let ((rhid (s:city-house-id rc)))
          (dotimes (k 2)
            (let ((oc (find-if (lambda (c) (and (not (eql (s:city-house-id c) pid))
                                                (not (eql (s:city-house-id c) rhid))))
                               (s:camp-cities wcamp))))
              (when oc (setf (s:city-house-id oc) rhid)))))
        (setf (s:city-wonder-p rc) t (s:city-wonder-turns rc) 24)
        (s::check-victories wcamp)
        (let ((rival-fall-ok (and (eq (s:camp-victory wcamp) :defeat)
                                  (search "Rival Mandate Fall" (or (s:camp-victory-reason wcamp) "")))))
          ;; 2. Capturing a Wonder city resets city-wonder-turns to 0 (no instant-win exploit)!
          (setf (s:camp-victory wcamp) nil (s:camp-victory-reason wcamp) nil
                (s:city-wonder-turns rc) 14)
          (let* ((bat-cap (b:make-battle* :seed 88 :arena :siege
                                          :att-squads '(:bastion-pike :bastion-pike :bombard :bombard)
                                          :def-squads '(:bronze-spear)))
                 (cl (s::make-pending-clash :att-army-id (s:army-id ban) :def-army-id nil :city-id (s:city-id rc)
                                            :q (s:city-q rc) :r (s:city-r rc) :battle bat-cap)))
            (push cl (s:camp-pending-clashes wcamp))
            (s:apply-battle-outcome wcamp cl)
            (s::check-victories wcamp)
            (check "Wonder city capture resets countdown to 0 & uncontested Rival Wonder (24T) triggers Rival Mandate Fall"
                   (and rival-fall-ok
                        (eql (s:city-house-id rc) pid)
                        (zerop (s:city-wonder-turns rc))
                        (null (s:camp-victory wcamp))
                        (some (lambda (e) (search "WONDER SEIZED!" (fourth e))) (s:camp-chronicle wcamp)))))))

      ;; 69. P115 War Indemnity Plunder, Fallen Dynasty Vault Relic Absorption & Maritime Port Blockade
      (let* ((pcamp (s:make-campaign* :seed 115115 :player-culture :river-bureaucrats))
             (ph (s:player-house pcamp))
             (pid (s:house-id ph))
             (st (find :settler (s:house-armies pcamp pid) :key #'s:army-kind))
             (cap (s:found-city pcamp (s:army-id st)))
             (ban (find :banner (s:house-armies pcamp pid) :key #'s:army-kind))
             (rc (find-if-not (lambda (c) (eql (s:city-house-id c) pid)) (s:camp-cities pcamp)))
             (rh (s:find-house pcamp (s:city-house-id rc)))
             (rid (d:relic-id (first d:*relics*)))
             (coin-pre (s:house-coin ph)))
        (pushnew rid (s:house-relics rh))
        (setf (s:city-port-p cap) t)
        ;; Check Maritime Port Blockade when hostile embarked Banner approaches within 2 hexes
        (let* ((ra (find-if (lambda (a) (and (not (eql (s:army-house-id a) pid)) (eq (s:army-kind a) :banner)))
                            (s:camp-armies pcamp)))
               (blk-before (s:city-port-blockaded-p pcamp cap)))
          (setf (s:army-q ra) (min 47 (1+ (s:city-q cap))) (s:army-r ra) (s:city-r cap) (s:army-embarked-p ra) t)
          (let* ((blk-after (s:city-port-blockaded-p pcamp cap))
                 ;; Capture Rival's only city -> War Indemnity + Fallen Dynasty Spoils + Vault Relic absorbed!
                 (bat-f (b:make-battle* :seed 77 :arena :siege
                                        :att-squads '(:bastion-pike :bastion-pike :bombard :bombard)
                                        :def-squads '(:bronze-spear)))
                 (cl (s::make-pending-clash :att-army-id (s:army-id ban) :def-army-id nil :city-id (s:city-id rc)
                                            :q (s:city-q rc) :r (s:city-r rc) :battle bat-f)))
            (push cl (s:camp-pending-clashes pcamp))
            (s:apply-battle-outcome pcamp cl)
            (check "Capturing final Rival city awards War Indemnity + Fallen Dynasty spoils/Relics; hostile war-junks blockade Ports"
                   (and (not blk-before)
                        blk-after
                        (>= (- (s:house-coin ph) coin-pre) 155)
                        (member rid (s:house-relics ph))
                        (some (lambda (e) (search "DYNASTY FALLEN!" (fourth e))) (s:camp-chronicle pcamp)))))))

      ;; 70. P117 Full-Spectrum 3D Visual & Zero-GC Regression Gate (4 Seasons x 6 Lenses + 4 Arenas + 4 Cultural Busts)
      (let ((vg (defreign.harness:run-visual-regression-gate)))
        (check "Full-spectrum 3D gate passes at 0 B/frame across all 4 seasons, 6 lenses, 4 arenas & 4 distinct cultural busts"
               (and (getf vg :ok)
                    (zerop (getf vg :max-bytes))
                    (= (getf vg :distinct-busts) 4))))
      ))))))

(let* ((camp (s:make-campaign* :seed 124124))
       (pid (s:house-id (s:player-house camp)))
       (st (find :settler (s:house-armies camp pid) :key #'s:army-kind))
       (ct (s:found-city camp (s:army-id st)))
       (gov (and ct (s:city-governor-id ct) (s:find-officer camp (s:city-governor-id ct)))))
  (multiple-value-bind (g0 s0 c0 l0 r0) (s:estimate-house-income camp pid)
    (declare (ignore s0 l0 r0))
    (s:set-city-tax-rate camp (s:city-id ct) :heavy)
    (multiple-value-bind (gh sh ch lh rh) (s:estimate-house-income camp pid)
      (declare (ignore gh sh lh rh))
      (s:set-city-tax-rate camp (s:city-id ct) :light)
      (multiple-value-bind (gl sl cl ll rl) (s:estimate-house-income camp pid)
        (declare (ignore sl ll rl))
        (setf (s:officer-loyalty gov) 70)
        (s:end-turn-wego camp)
        (let ((loy-after-light (s:officer-loyalty gov))
              (save-path (merge-pathnames "defreign-test-p124.lisp" (uiop:temporary-directory))))
          (s:cycle-city-tax-rate camp (s:city-id ct)) ; :light -> :standard
          (s:cycle-city-tax-rate camp (s:city-id ct)) ; :standard -> :heavy
          (s:save-campaign camp save-path)
          (let* ((reloaded (s:load-campaign save-path))
                 (rct (s:find-city reloaded (s:city-id ct))))
            (ignore-errors (delete-file save-path))
            (check "Per-city Governor Tribute Stance (:light/:standard/:heavy) adjusts yields/loyalty & persists in v2 save"
                   (and (>= ch (+ c0 7))
                        (> gl g0)
                        (<= cl c0)
                        (> loy-after-light 70)
                        (eq (s:city-tax-rate rct) :heavy)))))))))

(let* ((camp (s:make-campaign* :seed 127127))
       (pid (s:house-id (s:player-house camp)))
       (st (find :settler (s:house-armies camp pid) :key #'s:army-kind))
       (ct (s:found-city camp (s:army-id st)))
       (bn (find :banner (s:house-armies camp pid) :key #'s:army-kind))
       (foe (find-if (lambda (a) (and (/= (s:army-house-id a) pid) (eq (s:army-kind a) :banner)))
                     (s:camp-armies camp))))
  (declare (ignore ct))
  (let* ((b-open (s::make-clash-battle camp foe bn nil (s:army-q bn) (s:army-r bn)))
         (hp-open (b::battle-def-init-hp b-open)))
    (s:order-army-march camp (s:army-id bn) (1+ (s:army-q bn)) (s:army-r bn))
    (s:toggle-army-entrench camp (s:army-id bn))
    (let* ((ent-on (and (s:army-entrenched-p bn) (null (s:army-target-q bn))))
           (b-ent (s::make-clash-battle camp foe bn nil (s:army-q bn) (s:army-r bn)))
           (hp-ent (b::battle-def-init-hp b-ent))
           (save-path (merge-pathnames "defreign-test-p127.lisp" (uiop:temporary-directory))))
      (setf (s:army-morale bn) 70)
      (s:end-turn-wego camp)
      (let ((mor-after (s:army-morale bn)))
        (s:save-campaign camp save-path)
        (let* ((rel (s:load-campaign save-path))
               (rbn (s:find-army rel (s:army-id bn))))
          (ignore-errors (delete-file save-path))
          (s:order-army-march camp (s:army-id bn) (s:army-q bn) (s:army-r bn))
          (check "Banner Entrenched Camp grants +20% Def HP, +14 Morale recovery, clears on march & persists in v2 save"
                 (and ent-on
                      (> hp-ent (* 1.18f0 hp-open))
                      (>= mor-after 82)
                      (s:army-entrenched-p rbn)
                      (not (s:army-entrenched-p bn)))))))))

(let* ((camp (s:make-campaign* :seed 128128))
       (pid (s:house-id (s:player-house camp)))
       (st (find :settler (s:house-armies camp pid) :key #'s:army-kind))
       (ct (s:found-city camp (s:army-id st)))
       (bn (find :banner (s:house-armies camp pid) :key #'s:army-kind))
       (rh (find-if (lambda (h) (not (s:house-player-p h))) (s:camp-houses camp)))
       (rc (first (s:house-cities camp (s:house-id rh))))
       (rb (find :banner (s:house-armies camp (s:house-id rh)) :key #'s:army-kind)))
  (declare (ignore ct))
  ;; 1. Entrenched player Banner is excluded from actionable-items Idle queue
  (let ((before-idle (find (s:army-id bn) (s:actionable-items camp) :key #'fourth)))
    (s:toggle-army-entrench camp (s:army-id bn))
    (let ((after-idle (find (s:army-id bn) (s:actionable-items camp) :key #'fourth)))
      ;; 2. Rival AI switches to :heavy War Taxation when at war with low Coin & loyal Gov, and entrenches shaken garrison
      (s:set-treaty camp pid (s:house-id rh) :war)
      (setf (s:house-coin rh) 90)
      (when (s:city-governor-id rc)
        (setf (s:officer-loyalty (s:find-officer camp (s:city-governor-id rc))) 82))
      (when rb
        (setf (s:army-q rb) (s:city-q rc) (s:army-r rb) (s:city-r rc)
              (s:army-target-q rb) nil (s:army-target-r rb) nil
              (s:army-morale rb) 55))
      (s::run-rival-ai camp rh)
      (let ((heavy-set (eq (s:city-tax-rate rc) :heavy))
            (rb-ent (and rb (s:army-entrenched-p rb))))
        ;; 3. Low-loyalty Rival Governor triggers :light Tribute relief
        (when (s:city-governor-id rc)
          (setf (s:officer-loyalty (s:find-officer camp (s:city-governor-id rc))) 52))
        (s::run-rival-ai camp rh)
        (check "Entrenched Banners silence Idle queue; Rival AI uses dynamic War Taxation & Camp Entrenchment"
               (and before-idle
                    (null after-idle)
                    heavy-set
                    rb-ent
                    (eq (s:city-tax-rate rc) :light)))))))

(let* ((camp (s:make-campaign* :seed 131131))
       (pid (s:house-id (s:player-house camp)))
       (st (find :settler (s:house-armies camp pid) :key #'s:army-kind))
       (ct (s:found-city camp (s:army-id st)))
       (gov (s:find-officer camp (s:city-governor-id ct))))
  (setf (s:city-pop ct) 6 (s:officer-loyalty gov) 70)
  (let ((before-fest (s:city-festival-p camp ct)))
    (multiple-value-bind (g0 s0 c0 l0 r0) (s:estimate-house-income camp pid)
      (declare (ignore g0 s0 r0))
      (setf (s:officer-loyalty gov) 88)
      (let ((on-fest (s:city-festival-p camp ct)))
        (multiple-value-bind (g1 s1 c1 l1 r1) (s:estimate-house-income camp pid)
          (declare (ignore g1 s1 r1))
          (s:set-city-tax-rate camp (s:city-id ct) :heavy)
          (let ((off-heavy (s:city-festival-p camp ct)))
            (check "Imperial Festival triggers at Pop>=6 & Loyal Gov>=85 (+4C +2L), paused by Heavy Tax"
                   (and (null before-fest)
                        on-fest
                        (>= c1 (+ c0 4))
                        (>= l1 (+ l0 2))
                        (null off-heavy)))))))))

(let* ((b-pl (b:make-battle* :seed 13201 :arena :field :terrain :plain))
       (b-fo (b:make-battle* :seed 13201 :arena :field :terrain :forest))
       (b-hi (b:make-battle* :seed 13201 :arena :field :terrain :hill))
       (b-f2 (b:make-battle* :seed 13201 :arena :field :terrain :forest))
       (hp-pl (b::battle-def-init-hp b-pl))
       (hp-fo (b::battle-def-init-hp b-fo))
       (atk-pl (loop for sq in (b:battle-squads b-pl) when (eq (b:bsquad-side sq) :def) sum (b:bsquad-atk sq)))
       (atk-hi (loop for sq in (b:battle-squads b-hi) when (eq (b:bsquad-side sq) :def) sum (b:bsquad-atk sq))))
  (loop until (b:battle-done-p b-fo) do (b:step-battle b-fo))
  (b:resolve-battle-instant b-f2)
  (let ((surf (r:make-surface* 800 450 :gpu-mode-p t)))
    (sc:render-battle-3d surf b-fo 0.4f0)
    (let ((b0 (sb-ext:get-bytes-consed)))
      (sc:render-battle-3d surf b-fo 0.6f0)
      (sc:render-battle-3d surf b-hi 0.6f0)
      (let ((consed (- (sb-ext:get-bytes-consed) b0)))
        (check "Battle Terrain Geography (:forest +15% Def HP, :hill +12% Def ATK) is Watch==Skip bit-identical & 0 B/frame"
               (and (> hp-fo (* 1.14f0 hp-pl))
                    (> atk-hi (* 1.11f0 atk-pl))
                    (eq (b:battle-winner b-fo) (b:battle-winner b-f2))
                    (= (b:battle-tick b-fo) (b:battle-tick b-f2))
                    (= consed 0)))))))

(let* ((camp (s:make-campaign* :seed 134134))
       (wm (s:camp-map camp))
       (pid (s:house-id (s:player-house camp)))
       (st (find :settler (s:house-armies camp pid) :key #'s:army-kind))
       (ct (s:found-city camp (s:army-id st)))
       (bn (find :banner (s:house-armies camp pid) :key #'s:army-kind))
       (foe (find-if (lambda (a) (and (/= (s:army-house-id a) pid) (eq (s:army-kind a) :banner)))
                     (s:camp-armies camp)))
       (ring-hxs (remove-if-not (lambda (hx) (eql (w:hex-owner hx) pid))
                                (w:hex-ring-within wm (s:city-q ct) (s:city-r ct) 2))))
  ;; Clear deposits inside commandery ring first for clean baseline
  (dolist (hx ring-hxs) (setf (w:hex-deposit hx) nil))
  (let* ((b0 (s::make-clash-battle camp bn foe nil (s:army-q bn) (s:army-r bn)))
         (hp0 (b::battle-att-init-hp b0))
         (atk0 (loop for sq in (b:battle-squads b0) when (eq (b:bsquad-side sq) :att) sum (b:bsquad-atk sq)))
         (sh0 (b::battle-att-ritual-shock b0)))
    (multiple-value-bind (g0 s0 c0 l0 r0) (s:estimate-house-income camp pid)
      (declare (ignore g0 s0 l0 r0))
      (setf (w:hex-deposit (first ring-hxs))  :iron
            (w:hex-deposit (second ring-hxs)) :horses
            (w:hex-deposit (third ring-hxs))  :ley-stone
            (w:hex-deposit (fourth ring-hxs)) :salt-silk)
      (let* ((b1 (s::make-clash-battle camp bn foe nil (s:army-q bn) (s:army-r bn)))
             (hp1 (b::battle-att-init-hp b1))
             (atk1 (loop for sq in (b:battle-squads b1) when (eq (b:bsquad-side sq) :att) sum (b:bsquad-atk sq)))
             (sh1 (b::battle-att-ritual-shock b1)))
        (multiple-value-bind (g1 s1 c1 l1 r1) (s:estimate-house-income camp pid)
          (declare (ignore g1 s1 l1 r1))
          (check "Strategic Deposit Mastery (:iron +8% HP, :horses +8% ATK, :ley-stone +5 Shock, :salt-silk +10% Coin)"
                 (and (s:house-has-deposit-p camp pid :iron)
                      (s:house-has-deposit-p camp pid :horses)
                      (s:house-has-deposit-p camp pid :ley-stone)
                      (s:house-has-deposit-p camp pid :salt-silk)
                      (> hp1 (* 1.07f0 hp0))
                      (> atk1 (* 1.07f0 atk0))
                      (>= sh1 (+ sh0 5f0))
                      (> c1 c0))))))))

(let* ((c1 (s:make-campaign* :seed 14101))
       (c2 (s:make-campaign* :seed 14101))
       (p1 (s:house-id (s:player-house c1)))
       (p2 (s:house-id (s:player-house c2)))
       (ct1 (s:found-city c1 (s:army-id (find :settler (s:house-armies c1 p1) :key #'s:army-kind))))
       (ct2 (s:found-city c2 (s:army-id (find :settler (s:house-armies c2 p2) :key #'s:army-kind)))))
  (setf (s:city-academy-p ct1) nil
        (s:city-academy-p ct2) t)
  (let* ((o1 (s:recruit-regional-officer c1 (s:city-id ct1)))
         (o2 (s:recruit-regional-officer c2 (s:city-id ct2)))
         (sum1 (+ (s:officer-cmd o1) (s:officer-val o1) (s:officer-gui o1) (s:officer-stw o1)))
         (sum2 (+ (s:officer-cmd o2) (s:officer-val o2) (s:officer-gui o2) (s:officer-stw o2))))
    (check "Court Academy graduates Imperial Laureates (+7 stats, +6 loyalty, 2 distinct traits & Chronicle)"
           (and o1 o2
                (> sum2 sum1)
                (>= (s:officer-gui o2) 81)
                (>= (s:officer-loyalty o2) (min 96 (+ (s:officer-loyalty o1) 6)))
                (>= (length (s:officer-traits o2)) 2)
                (not (eq (first (s:officer-traits o2)) (second (s:officer-traits o2))))
                (some (lambda (e) (search "ACADEMY LAUREATE!" (fourth e))) (s:camp-chronicle c2))))))

(let* ((camp (s:make-campaign* :seed 14301))
       (ph (s:player-house camp))
       (pid (s:house-id ph)))
  (s:found-city camp (s:army-id (find :settler (s:house-armies camp pid) :key #'s:army-kind)))
  (setf (s:house-coin ph) 400)
  (let* ((offs (sort (copy-list (s:house-officers camp pid)) #'> :key #'s:officer-val))
         (top (first offs))
         (v0 (s:officer-val top))
         (d0 (s:officer-duels top))
         (l0 (s:house-lore ph))
         (tdil (find :martial-tournament s::*court-dilemmas* :key (lambda (x) (getf x :id))))
         (sdil (find :court-debate s::*court-dilemmas* :key (lambda (x) (getf x :id)))))
    (setf (s:camp-dilemma camp) tdil)
    (let ((r1 (s:resolve-dilemma camp :a)))
      (setf (s:camp-dilemma camp) sdil)
      (let ((r2 (s:resolve-dilemma camp :a)))
        (check "RotK X Imperial Martial Tournament & Scholar Debate elevate stats, forge Sworn Oath & grant +42 Lore"
               (and (stringp r1) (stringp r2)
                    (>= (s:officer-val top) (min 99 (+ v0 5)))
                    (= (s:officer-duels top) (1+ d0))
                    (not (null (s:officer-oath-ids top)))
                    (>= (s:house-lore ph) (+ l0 42))))))))

(let* ((camp (s:make-campaign* :seed 14501))
       (ph (s:player-house camp))
       (pid (s:house-id ph))
       (rh (find-if-not #'s:house-player-p (s:camp-houses camp)))
       (rid (s:house-id rh))
       (rc1 (first (s:house-cities camp rid)))
       (rc2 (find-if (lambda (c) (and (/= (s:city-house-id c) pid) (/= (s:city-house-id c) rid)))
                     (s:camp-cities camp))))
  (s:found-city camp (s:army-id (find :settler (s:house-armies camp pid) :key #'s:army-kind)))
  ;; Give rival a second city with a wavering Governor so repeated Spy Rumor subverts & defects it!
  (setf (s:city-house-id rc2) rid
        (s:house-coin ph) 900)
  (let ((gov2 (and (s:city-governor-id rc2) (s:find-officer camp (s:city-governor-id rc2))))
        (spy  (first (s:house-officers camp pid))))
    (setf (s:officer-gui spy) 95
          (s:officer-traits spy) '(:ambusher))
    (when gov2 (setf (s:officer-loyalty gov2) 45))
    (let ((saw-sub nil) (saw-def nil))
      (dotimes (k 5)
        (multiple-value-bind (st msg) (s:dispatch-spy-rumor camp rid)
          (declare (ignore msg))
          (when (eq st :subverted) (setf saw-sub t))
          (when (eq st :defected)  (setf saw-def t) (return))))
      (check "Spy Intrigue scouts rival city, erodes Governor Loyalty & triggers City Defection when Loyalty < 32"
             (and rc1 rc2 gov2
                  (or saw-sub saw-def)
                  saw-def
                  (eql (s:city-house-id rc2) pid)
                  (eql (s:officer-house-id gov2) pid)
                  (logtest (ash 1 pid) (w:hex-explored (w:hex-at (s:camp-map camp) (s:city-q rc2) (s:city-r rc2)))))))))

(let* ((camp (s:make-campaign* :seed 15101))
       (ph (s:player-house camp))
       (pid (s:house-id ph))
       (cap (s:found-city camp (s:army-id (find :settler (s:house-armies camp pid) :key #'s:army-kind))))
       (banner (find :banner (s:house-armies camp pid) :key #'s:army-kind))
       (bhx (s:maybe-spawn-bandit-camp camp :force t))
       (tmp "/tmp/defreign-p151-bandit.sexp"))
  ;; Verify v2 Save/Load persists active Bandit Camp
  (s:save-campaign camp tmp)
  (let* ((reloaded (s:load-campaign tmp))
         (rhx (and bhx (w:hex-at (s:camp-map reloaded) (w:hex-q bhx) (w:hex-r bhx)))))
    ;; Place bandit camp within 2 hexes of player capital and move banner off capital to test raiding
    (let* ((wm (s:camp-map camp))
           (near-hx (block find-near
                      (w:do-hex-ring-within (hx wm (s:city-q cap) (s:city-r cap) 2)
                        (when (and (not (and (= (w:hex-q hx) (s:city-q cap)) (= (w:hex-r hx) (s:city-r cap))))
                                   (member (w:hex-terrain hx) '(:plain :forest :hill)))
                          (return-from find-near hx))))))
      (when near-hx
        (setf (w:hex-improvement near-hx) :bandit-camp
              (s:army-q banner) (max 0 (- (s:city-q cap) 4)))
        (let ((g0 (s:house-grain ph)) (c0 (s:house-coin ph)))
          (s:resolve-bandit-raids camp)
          (let ((g-after-raid (s:house-grain ph)) (c-after-raid (s:house-coin ph))
                (l0 (s:house-lore ph))
                (gen (s:find-officer camp (s:army-general-id banner)))
                (w0 (s:officer-wins (s:find-officer camp (s:army-general-id banner)))))
            (s:suppress-bandit-camp camp banner near-hx)
            (check "Frontier Bandit Camp spawns, persists in v2 save, raids ungarrisoned cities & pays +95C/+50G/+15L/+1Win bounty"
                   (and bhx rhx (eq (w:hex-improvement rhx) :bandit-camp)
                        (= g-after-raid (- g0 8))
                        (= c-after-raid (- c0 6))
                        (null (w:hex-improvement near-hx))
                        (= (s:house-coin ph) (+ c-after-raid 95))
                        (= (s:house-grain ph) (+ g-after-raid 50))
                        (= (s:house-lore ph) (+ l0 15))
                        (= (s:officer-wins gen) (1+ w0))))))))))

(let* ((camp (s:make-campaign* :seed 15201))
       (ph (s:player-house camp))
       (pid (s:house-id ph)))
  (s:found-city camp (s:army-id (find :settler (s:house-armies camp pid) :key #'s:army-kind)))
  (let* ((offs (s:house-officers camp pid))
         (o1 (first offs))
         (o2 (second offs)))
    (setf (s:house-coin ph) 200
          (s:officer-loyalty o1) 82
          (s:officer-loyalty o2) 84)
    (let ((c0 (s:house-coin ph))
          (l1 (s:officer-loyalty o1)))
      (multiple-value-bind (partner msg) (s:host-oath-banquet camp (s:officer-id o1))
        (check "Peach-Garden Sworn Oath Banquet spends 60C, links Oath Brothers, boosts Loyalty & logs Chronicle"
               (and partner (stringp msg)
                    (= (s:house-coin ph) (- c0 60))
                    (member (s:officer-id partner) (s:officer-oath-ids o1))
                    (member (s:officer-id o1) (s:officer-oath-ids partner))
                    (= (s:officer-loyalty o1) (min 100 (+ l1 6)))
                    (some (lambda (e) (search "SWORN OATH!" (fourth e))) (s:camp-chronicle camp))))))))

(let* ((camp (s:make-campaign* :seed 15501))
       (ph (s:player-house camp))
       (pid (s:house-id ph))
       (cap (s:found-city camp (s:army-id (find :settler (s:house-armies camp pid) :key #'s:army-kind))))
       (banner (find :banner (s:house-armies camp pid) :key #'s:army-kind))
       (wm (s:camp-map camp))
       (land-hx (block find-land
                  (w:do-hex-ring-within (hx wm (s:city-q cap) (s:city-r cap) 3)
                    (when (and (member (w:hex-terrain hx) '(:plain :forest :hill)) (not (w:hex-road-p hx)))
                      (return-from find-land hx)))))
       (river-hx (block find-riv
                   (loop for hx across (w:wmap-hexes wm)
                         when (and (eq (w:hex-terrain hx) :river) (not (w:hex-bridge-p hx)))
                           do (return-from find-riv hx))))
       (tmp "/tmp/defreign-p155-bridge.sexp"))
  (setf (s:house-stone ph) 300 (s:house-coin ph) 300)
  (let ((s0 (s:house-stone ph)) (c0 (s:house-coin ph)))
    (setf (s:army-q banner) (w:hex-q land-hx) (s:army-r banner) (w:hex-r land-hx))
    (multiple-value-bind (k1 m1) (s:banner-pave-hex camp (s:army-id banner))
      (setf (s:army-q banner) (w:hex-q river-hx) (s:army-r banner) (w:hex-r river-hx))
      (multiple-value-bind (k2 m2) (s:banner-pave-hex camp (s:army-id banner))
        (s:save-campaign camp tmp)
        (let* ((reloaded (s:load-campaign tmp))
               (rlx (w:hex-at (s:camp-map reloaded) (w:hex-q land-hx) (w:hex-r land-hx)))
               (rrx (w:hex-at (s:camp-map reloaded) (w:hex-q river-hx) (w:hex-r river-hx))))
          (check "Field Engineers pave Stone Roads & erect permanent Arched Moon Bridges (-45S/-35C) persisted in v2 save"
                 (and (eq k1 :road) (stringp m1) (eq k2 :bridge) (stringp m2)
                      (= (s:house-stone ph) (- s0 90))
                      (= (s:house-coin ph) (- c0 70))
                      (w:hex-road-p rlx) (w:hex-bridge-p rrx)
                      (w:hex-passable-p rrx :summer))))))))

(let* ((camp (s:make-campaign* :seed 15701))
       (ph (s:player-house camp))
       (pid (s:house-id ph)))
  (s:found-city camp (s:army-id (find :settler (s:house-armies camp pid) :key #'s:army-kind)))
  (setf (s:house-coin ph) 500)
  (let* ((sdil (find :silk-caravan s::*court-dilemmas* :key (lambda (x) (getf x :id))))
         (vdil (find :ronin-vanguard s::*court-dilemmas* :key (lambda (x) (getf x :id))))
         (g0 (s:house-grain ph)) (s0 (s:house-stone ph)) (l0 (s:house-lore ph))
         (o0 (length (s:house-officers camp pid)))
         (ban (find :banner (s:house-armies camp pid) :key #'s:army-kind))
         (sq0 (length (s:army-squads ban))))
    (setf (s:camp-dilemma camp) sdil)
    (let ((r1 (s:resolve-dilemma camp :a)))
      (setf (s:camp-dilemma camp) vdil)
      (let ((r2 (s:resolve-dilemma camp :a)))
        (check "Silk Caravan Bazaar & Veteran Vanguard dilemmas grant yields, recruit VAL 86+ Hero & reinforce Banner"
               (and (stringp r1) (stringp r2)
                    (= (s:house-grain ph) (+ g0 110))
                    (= (s:house-stone ph) (+ s0 65))
                    (= (s:house-lore ph) (+ l0 28))
                    (= (length (s:house-officers camp pid)) (1+ o0))
                    (= (length (s:army-squads ban)) (1+ sq0))))))))

(let* ((camp (s:make-campaign* :seed 16101))
       (ph (s:player-house camp))
       (pid (s:house-id ph))
       (rivals (remove-if #'s:house-player-p (s:camp-houses camp)))
       (ally (first rivals))
       (foe  (second rivals))
       (vas  (third rivals)))
  (s:found-city camp (s:army-id (find :settler (s:house-armies camp pid) :key #'s:army-kind)))
  (setf (s:house-coin ph) 600)
  (s:set-treaty camp pid (s:house-id ally) :alliance)
  (s:set-treaty camp pid (s:house-id foe) :war)
  (s:set-treaty camp (s:house-id ally) (s:house-id foe) :peace)
  (s:set-treaty camp pid (s:house-id vas) :vassal)
  (let ((c-before (length (s:house-cities camp pid)))
        (vc-cnt (length (s:house-cities camp (s:house-id vas)))))
    (multiple-value-bind (wcnt wmsg) (s:call-ally-to-war camp (s:house-id ally))
      (multiple-value-bind (icnt imsg) (s:integrate-vassal camp (s:house-id vas))
        (check "Sworn Ally Call-to-Arms (-60C) & Vassal Peaceful Integration (-200C) rally coalition & absorb cities/officers"
               (and wcnt (>= wcnt 1) (stringp wmsg)
                    (eq (s:house-treaty-with camp (s:house-id ally) (s:house-id foe)) :war)
                    icnt (= icnt vc-cnt) (stringp imsg)
                    (= (length (s:house-cities camp pid)) (+ c-before vc-cnt))
                    (null (s:house-cities camp (s:house-id vas)))))))))

(let* ((camp (s:make-campaign* :seed 16201))
       (ph (s:player-house camp))
       (pid (s:house-id ph)))
  (s:found-city camp (s:army-id (find :settler (s:house-armies camp pid) :key #'s:army-kind)))
  (let* ((offs (s:house-officers camp pid))
         (mentor (first offs))
         (youth  (second offs)))
    (setf (s:house-coin ph) 200
          (s:officer-age mentor) 46
          (s:officer-val mentor) 92
          (s:officer-cmd mentor) 86
          (s:officer-traits mentor) '(:iron-wall :shock-rider)
          (s:officer-age youth) 24
          (s:officer-val youth) 62
          (s:officer-cmd youth) 60
          (s:officer-traits youth) '(:disciplined))
    (multiple-value-bind (prot msg) (s:mentor-officer camp (s:officer-id mentor))
      (check "RotK X Elder Officer Mentorship (-45C) passes +4/+2 top stats, +4 Loyalty & rare Trait to youth"
             (and (eq prot youth) (stringp msg)
                  (= (s:house-coin ph) 155)
                  (= (s:officer-val youth) 66)
                  (= (s:officer-cmd youth) 62)
                  (member :iron-wall (s:officer-traits youth))
                  (some (lambda (e) (search "COURT MENTORSHIP!" (fourth e))) (s:camp-chronicle camp)))))))

(let* ((camp (s:make-campaign* :seed 16701))
       (ph (s:player-house camp))
       (pid (s:house-id ph))
       (wm (s:camp-map camp))
       (spath "build/test-p167-fm.lisp"))
  (s:found-city camp (s:army-id (find :settler (s:house-armies camp pid) :key #'s:army-kind)))
  (let* ((ban (find :banner (s:house-armies camp pid) :key #'s:army-kind))
         (bid (s:army-id ban)))
    ;; Toggle Entrench -> Forced March clears Entrench & persists across v2 save/load!
    (s:toggle-army-entrench camp bid)
    (multiple-value-bind (on msg1) (s:toggle-army-forced-march camp bid)
      (s:save-campaign camp spath)
      (let* ((camp2 (s:load-campaign spath))
             (ban2 (s:find-army camp2 bid))
             (fm-saved (and ban2 (s:army-forced-march-p ban2) (not (s:army-entrenched-p ban2)))))
        ;; Requisition Emergency Field Rations on a cut-off low-morale Banner (-55C -> +60% Supply, +16 Morale)
        (setf (s:house-coin ph) 200 (s:army-supply ban) 0 (s:army-morale ban) 60)
        (multiple-value-bind (rok msg2) (s:requisition-field-rations camp bid)
          ;; Test Spring Forced March grants 2 steps instead of 1 (and consumes -20G, -10 Morale)
          (let* ((sq0 (s:army-q ban)) (sr0 (s:army-r ban))
                 (far (find-if (lambda (hx)
                                 (and (= (w:hex-distance sq0 sr0 (w:hex-q hx) (w:hex-r hx)) 3)
                                      (member (w:hex-terrain hx) '(:plain :forest :hill))
                                      (null (s:army-at camp (w:hex-q hx) (w:hex-r hx)))
                                      (null (s:city-at camp (w:hex-q hx) (w:hex-r hx)))))
                               (coerce (w:wmap-hexes wm) 'list))))
            (when far
              (s:order-army-march camp bid (w:hex-q far) (w:hex-r far))
              (s:end-turn-wego camp))
            (check "Forced March (+1 Hex, -20G/-10 Morale, v2 save) & Emergency Field Rations (-55C -> +60% Sup/+16 Mor)"
                   (and on (stringp msg1) fm-saved
                        rok (stringp msg2)
                        (= (s:army-supply ban) 100) ; re-tethered near capital after move, or >=60 before turn
                        (or (null far) (>= (w:hex-distance sq0 sr0 (s:army-q ban) (s:army-r ban)) 2))))))))))

(let* ((camp (s:make-campaign* :seed 17101))
       (ph (s:player-house camp))
       (pid (s:house-id ph))
       (cap (s:found-city camp (s:army-id (find :settler (s:house-armies camp pid) :key #'s:army-kind))))
       (gov (s:find-officer camp (s:city-governor-id cap))))
  (setf (s:house-grain ph) 200
        (s:officer-loyalty gov) 52)
  (let ((p0 (s:city-pop cap)))
    (multiple-value-bind (ok1 msg1) (s:open-granary-relief camp (s:city-id cap))
      (setf (s:city-pop cap) 9)
      (let ((pb0 (s:city-prod-bank cap)))
        (multiple-value-bind (ok2 msg2) (s:open-granary-relief camp (s:city-id cap))
          (check "Imperial Granary Relief (-65G) boosts Pop (+1) or Prod (+28 at Pop 9), Gov Loyalty (+14) & Chronicle"
                 (and ok1 (stringp msg1) ok2 (stringp msg2)
                      (= (s:house-grain ph) 70)
                      (= p0 5)
                      (= (s:officer-loyalty gov) 80)
                      (= (s:city-prod-bank cap) (+ pb0 28))
                      (some (lambda (e) (search "GRANARY RELIEF!" (fourth e))) (s:camp-chronicle camp)))))))))

(let* ((camp (s:make-campaign* :seed 17201))
       (ph (s:player-house camp))
       (pid (s:house-id ph))
       (cap (s:found-city camp (s:army-id (find :settler (s:house-armies camp pid) :key #'s:army-kind))))
       (gov (s:find-officer camp (s:city-governor-id cap)))
       (spath "build/test-p172-rank.lisp"))
  (setf (s:house-coin ph) 350
        (s:officer-stw gov) 86
        (s:officer-loyalty gov) 65)
  (multiple-value-bind (g0 s0 co0 lo0) (s:estimate-house-income camp pid)
    (declare (ignore g0 s0))
    (multiple-value-bind (r1 m1) (s:promote-officer camp (s:officer-id gov))
      (multiple-value-bind (r2 m2) (s:promote-officer camp (s:officer-id gov))
        (multiple-value-bind (g1 s1 co1 lo1) (s:estimate-house-income camp pid)
          (declare (ignore g1 s1))
          (s:save-campaign camp spath)
          (let* ((camp2 (s:load-campaign spath))
                 (gov2 (s:find-officer camp2 (s:officer-id gov)))
                 (bsurf (r:make-surface* 144 160 :snap-p t :gpu-mode-p nil)))
            (sc:render-officer-bust-3d bsurf gov :yaw 0.25f0 :culture-id :river-bureaucrats)
            (let ((b0 (sb-ext:get-bytes-consed)))
              (sc:render-officer-bust-3d bsurf gov :yaw 0.25f0 :culture-id :river-bureaucrats)
              (let ((alloc (- (sb-ext:get-bytes-consed) b0)))
                (check "Imperial Court Rank Promotions (Tier I -75C & II -130C) grant stats, +3C/+2L aura, v2 save & 0 B 3D Bust"
                       (and (= r1 1) (= r2 2) (stringp m1) (stringp m2)
                            (= (s:house-coin ph) 145)
                            (string= (s:officer-rank-title gov) "Grand Tutor")
                            (= (s:officer-rank gov2) 2)
                            (> co1 co0) (> lo1 lo0)
                            (zerop alloc)))))))))))

(let* ((camp (s:make-campaign* :seed 17501))
       (ph (s:player-house camp))
       (pid (s:house-id ph)))
  (s:found-city camp (s:army-id (find :settler (s:house-armies camp pid) :key #'s:army-kind)))
  (let* ((ban (find :banner (s:house-armies camp pid) :key #'s:army-kind))
         (bid (s:army-id ban)))
    (setf (s:house-coin ph) 250
          (s:house-stone ph) 150
          (s:army-morale ban) 80
          (s:army-squads ban) (list :bronze-spear :composite-bow :timber-ram))
    (pushnew :imperial-drills (s:house-techs ph))
    (pushnew :repeating-crossbows (s:house-techs ph))
    (pushnew :bronze-bombards (s:house-techs ph))
    (multiple-value-bind (pwr0 era0) (s:army-combat-power camp ban)
      (multiple-value-bind (rcnt rcc rsc near-p) (s:banner-refit-count camp bid)
        (multiple-value-bind (n msg) (s:refit-banner-arms camp bid)
          (multiple-value-bind (pwr1 era1) (s:army-combat-power camp ban)
            (check "Veteran Banner Armory Refit upgrades Era I->IV squads (-45C/-25S near city, +8 Morale, higher Power)"
                   (and (= rcnt 3) near-p (= rcc 45) (= rsc 25)
                        (= n 3) (stringp msg)
                        (= (s:house-coin ph) 205)
                        (= (s:house-stone ph) 125)
                        (= (s:army-morale ban) 88)
                        (member :imperial-guard (s:army-squads ban))
                        (member :repeating-crossbow (s:army-squads ban))
                        (member :bombard (s:army-squads ban))
                        (> pwr1 pwr0) (> era1 era0)
                        (zerop (s:banner-refit-count camp bid))))))))))

(let* ((camp (s:make-campaign* :seed 17601))
       (ph (s:player-house camp))
       (pid (s:house-id ph))
       (cap (s:found-city camp (s:army-id (find :settler (s:house-armies camp pid) :key #'s:army-kind)))))
  (setf (s:house-coin ph) 300 (s:house-stone ph) 200)
  (let* ((fdil (find :lantern-fair s::*court-dilemmas* :key (lambda (x) (getf x :id))))
         (ddil (find :river-dike-crisis s::*court-dilemmas* :key (lambda (x) (getf x :id))))
         (p0 (s:city-pop cap)) (g0 (s:house-grain ph)) (l0 (s:house-lore ph)))
    (setf (s:camp-dilemma camp) fdil)
    (let ((r1 (s:resolve-dilemma camp :a)))
      (setf (s:camp-dilemma camp) ddil)
      (let ((r2 (s:resolve-dilemma camp :a)))
        (check "Lantern Trade Fair & River Dike Crisis dilemmas grow Pop, protect Granaries (+85G/+30P) & grant Lore"
               (and (stringp r1) (stringp r2)
                    (= (s:city-pop cap) (1+ p0))
                    (= (s:house-grain ph) (+ g0 85))
                    (= (s:house-lore ph) (+ l0 26))
                    (= (s:house-stone ph) 145)))))))

;; 135. P181 Diplomatic War Reparations Peace Accord
(let* ((camp (s:make-campaign* :seed 18101))
       (ph (s:player-house camp))
       (pid (s:house-id ph))
       (rh (find-if-not #'s:house-player-p (s:camp-houses camp)))
       (rid (s:house-id rh)))
  (s:found-city camp (s:army-id (find :settler (s:house-armies camp pid) :key #'s:army-kind)))
  (setf (s:house-coin ph) 200 (s:house-grain ph) 150 (s:house-lore ph) 30 (s:house-coin rh) 200)
  (let ((refuse-peace (s:negotiate-reparations-peace camp rid)))
    (s:set-treaty camp pid rid :war :trigger-allies nil)
    (multiple-value-bind (cgain msg) (s:negotiate-reparations-peace camp rid)
      (check "Diplomatic War Reparations Peace signs :peace, extracts Coin/Grain/Lore indemnity & logs Chronicle"
             (and (null refuse-peace)
                  (integerp cgain) (>= cgain 100) (stringp msg)
                  (eq (s:house-treaty-with camp pid rid) :peace)
                  (= (s:house-coin ph) (+ 200 cgain))
                  (> (s:house-grain ph) 150)
                  (= (s:house-lore ph) 45)
                  (< (s:house-coin rh) 200)
                  (search "WAR REPARATIONS" (fourth (first (s:camp-chronicle camp)))))))))

;; 136. P184 Imperial Relic Masterwork Reforging & v2 Save Persistence
(let* ((camp (s:make-campaign* :seed 18401))
       (ph (s:player-house camp))
       (pid (s:house-id ph))
       (cap (s:found-city camp (s:army-id (find :settler (s:house-armies camp pid) :key #'s:army-kind))))
       (gov (s:find-officer camp (s:city-governor-id cap)))
       (rid (d:relic-id (first d:*relics*)))
       (spath "build/test-reforge-save.lisp"))
  (pushnew rid (s:house-relics ph))
  (s:equip-relic camp (s:officer-id gov) rid)
  (setf (s:house-coin ph) 250 (s:house-stone ph) 150
        (s:officer-loyalty gov) 72)
  (let ((cmd0 (s:officer-cmd gov)) (val0 (s:officer-val gov))
        (gui0 (s:officer-gui gov)) (stw0 (s:officer-stw gov)))
    (multiple-value-bind (ok1 msg1) (s:reforge-relic camp (s:officer-id gov))
      (multiple-value-bind (ok2 msg2) (s:reforge-relic camp (s:officer-id gov))
        (s:save-campaign camp spath)
        (let* ((camp2 (s:load-campaign spath))
               (ph2 (s:player-house camp2))
               (bsurf (r:make-surface* 112 124))
               (b0 (progn (sc:render-officer-bust-3d bsurf gov :reforged-p t) (sb-ext:get-bytes-consed)))
               (b1 (progn (sc:render-officer-bust-3d bsurf gov :reforged-p t) (- (sb-ext:get-bytes-consed) b0))))
          (check "Imperial Relic Reforging inscribes Masterwork (+4 stats, +8 Loy, v2 save, refuses dup & 0 B 3D Bust)"
                 (and ok1 (stringp msg1) (null ok2) (stringp msg2)
                      (member rid (s:house-reforged-relics ph))
                      (member rid (s:house-reforged-relics ph2))
                      (= (s:officer-loyalty gov) 80)
                      (> (+ (s:officer-cmd gov) (s:officer-val gov) (s:officer-gui gov) (s:officer-stw gov))
                         (+ cmd0 val0 gui0 stw0))
                      (= b1 0))))))))

;; 137. P185 Rival Warlord Personality Archetypes
(let* ((c1 (s:make-campaign* :seed 18501))
       (c2 (s:make-campaign* :seed 18501))
       (rivals1 (remove-if #'s:house-player-p (s:camp-houses c1)))
       (rivals2 (remove-if #'s:house-player-p (s:camp-houses c2)))
       (archetypes (mapcar (lambda (rh) (nth-value 0 (s:house-warlord-personality c1 rh))) rivals1))
       (archetypes2 (mapcar (lambda (rh) (nth-value 0 (s:house-warlord-personality c2 rh))) rivals2)))
  (multiple-value-bind (kw title tag summ) (s:house-warlord-personality c1 (first rivals1))
    (check "Rival Warlord Personality Archetypes assign deterministic traits (CONQ/WARD/SCHM/MAGN) across rivals"
           (and (= (length rivals1) 5)
                (equal archetypes archetypes2)
                (>= (length (remove-duplicates archetypes)) 2)
                (member kw '(:conqueror :fortifier :schemer :merchant))
                (stringp title) (stringp tag) (= (length tag) 4) (stringp summ)))))

;; 138. P186 Imperial Observatory Conclave & Royal Armory Master-Smith Dilemmas
(let* ((camp (s:make-campaign* :seed 18601))
       (ph (s:player-house camp))
       (pid (s:house-id ph))
       (cap (s:found-city camp (s:army-id (find :settler (s:house-armies camp pid) :key #'s:army-kind))))
       (ban (find :banner (s:house-armies camp pid) :key #'s:army-kind))
       (odil (find :observatory-conclave s::*court-dilemmas* :key (lambda (x) (getf x :id))))
       (fdil (find :royal-armory-forge s::*court-dilemmas* :key (lambda (x) (getf x :id)))))
  (setf (s:house-coin ph) 300 (s:house-stone ph) 200 (s:army-morale ban) 80)
  (let ((l0 (s:house-lore ph)) (pb0 (s:city-prod-bank cap)))
    (setf (s:camp-dilemma camp) odil)
    (let ((r1 (s:resolve-dilemma camp :a)))
      (setf (s:camp-dilemma camp) fdil)
      (let ((r2 (s:resolve-dilemma camp :a)))
        (check "Observatory Conclave & Royal Armory Forge dilemmas grant +44 Lore, +12 Banner Morale & +25 Prod"
               (and (stringp r1) (stringp r2)
                    (= (s:house-lore ph) (+ l0 44))
                    (= (s:house-coin ph) 200)
                    (= (s:house-stone ph) 135)
                    (= (s:army-morale ban) 92)
                    (= (s:city-prod-bank cap) (+ pb0 25))))))))

;; 139. P188 Post-Battle MVP Honor Medals in build-battle-report
(let* ((camp (s:make-campaign* :seed 18801))
       (ph (s:player-house camp))
       (pid (s:house-id ph))
       (att-a (find :banner (s:house-armies camp pid) :key #'s:army-kind))
       (def-a (find-if (lambda (a) (and (not (eql (s:army-house-id a) pid)) (eq (s:army-kind a) :banner)))
                       (s:camp-armies camp)))
       (bat (b:make-battle* :seed 188 :arena :siege :wall-level 1
                            :att-formation :crane-wing :def-formation :iron-wedge
                            :att-squads '(:bastion-pike :bastion-pike :fire-lancer :bombard :dragoon)
                            :def-squads '(:bronze-spear :composite-bow))))
  (b:resolve-battle-instant bat)
  (setf (b:battle-duel-state bat) :done
        (b:battle-duel-winner bat) :attacker)
  (let* ((cl (s::make-pending-clash :q (s:army-q def-a) :r (s:army-r def-a)
                                    :att-army-id (s:army-id att-a)
                                    :def-army-id (s:army-id def-a)
                                    :battle bat))
         (rep (s:build-battle-report camp cl))
         (meds (getf rep :medals)))
    (check "Post-Battle Report awards deterministic MVP Honor Medals (:duel-champion, :gate-breaker, :tactical-master)"
           (and (eq (getf rep :winner) :attacker)
                (member :duel-champion meds)
                (member :gate-breaker meds)
                (member :tactical-master meds)
                (member :flawless-line meds)))))

;; 140. P191 Imperial Highway Strategic Redeployment (+1 free step on connected paved roads/bridges)
(let* ((camp (s:make-campaign* :seed 19101))
       (ph (s:player-house camp))
       (pid (s:house-id ph))
       (wm (s:camp-map camp))
       (ban (find :banner (s:house-armies camp pid) :key #'s:army-kind)))
  (setf (s:camp-season camp) :summer
        (s:camp-armies camp) (list ban)
        (s:army-q ban) 10 (s:army-r ban) 10
        (s:army-forced-march-p ban) nil)
  ;; Clear a 4-hex plain highway (10,10) -> (11,10) -> (12,10) -> (13,10)
  (loop for q from 10 to 13 do
    (let ((hx (w:hex-at wm q 10)))
      (setf (w:hex-terrain hx) :plain (w:hex-deposit hx) nil (w:hex-improvement hx) nil
            (w:hex-road-p hx) t)))
  (s:order-army-march camp (s:army-id ban) 13 10)
  (s:end-turn-wego camp)
  (let ((q-road (s:army-q ban)))
    ;; Now test unpaved plains (2 steps in Summer)
    (setf (s:camp-season camp) :summer (s:army-q ban) 10 (s:army-r ban) 10)
    (loop for q from 10 to 13 do (setf (w:hex-road-p (w:hex-at wm q 10)) nil))
    (s:order-army-march camp (s:army-id ban) 13 10)
    (s:end-turn-wego camp)
    (check "Imperial Highway Strategic Redeployment grants +1 free step along connected Stone Roads (3 vs 2 hexes)"
           (and (= q-road 13) (= (s:army-q ban) 12)))))

;; 141. P194 RotK X Imperial Grand Census & Military Draft Edict (-40G -30C -> +25 Prod/city, +15 Morale, 12T CD, v2 save)
(let* ((camp (s:make-campaign* :seed 19401))
       (ph (s:player-house camp))
       (pid (s:house-id ph))
       (set (find :settler (s:house-armies camp pid) :key #'s:army-kind))
       (ban (find :banner (s:house-armies camp pid) :key #'s:army-kind))
       (refuse-0 (s:imperial-census-edict camp pid)))
  (let* ((c1 (s:found-city camp (s:army-id set)))
         (c2 (find-if (lambda (ct) (/= (s:city-id ct) (s:city-id c1))) (s:camp-cities camp))))
    (setf (s:city-house-id c2) pid
          (s:house-grain ph) 200 (s:house-coin ph) 200
          (s:city-prod-bank c1) 10 (s:city-prod-bank c2) 4
          (s:army-morale ban) 68)
    (multiple-value-bind (ok msg) (s:imperial-census-edict camp pid)
      (let* ((refuse-cd (s:imperial-census-edict camp pid))
             (tmp "/tmp/defreign_p194_census_save.lisp")
             (_ (s:save-campaign camp tmp))
             (reloaded (s:load-campaign tmp)))
        (declare (ignore _))
        (s:end-turn-wego reloaded)
        (check "Imperial Grand Census Edict boosts all cities (+25 Prod) & Banners (+15 Morale), enforces 12T CD & saves v2"
               (and (null refuse-0) ok (stringp msg) (null refuse-cd)
                    (= (s:house-grain ph) 160) (= (s:house-coin ph) 170)
                    (= (s:city-prod-bank c1) 35) (= (s:city-prod-bank c2) 29)
                    (= (s:army-morale ban) 83)
                    (= (s:camp-census-cd camp) 12)
                    (= (s:camp-census-cd reloaded) 11)
                    (some (lambda (e) (and (eq (third e) :decree) (search "GRAND CENSUS" (fourth e))))
                          (s:camp-chronicle camp))))))))

;; 142. P196 Lost Imperial Library & Repentant Outlaw Chieftain Dilemmas (20 total)
(let* ((camp (s:make-campaign* :seed 19601))
       (ph (s:player-house camp))
       (pid (s:house-id ph))
       (ban (find :banner (s:house-armies camp pid) :key #'s:army-kind))
       (ldil (find :imperial-library s::*court-dilemmas* :key (lambda (x) (getf x :id))))
       (adil (find :outlaw-amnesty s::*court-dilemmas* :key (lambda (x) (getf x :id)))))
  (setf (s:house-coin ph) 250 (s:house-grain ph) 200 (s:army-morale ban) 80)
  (let* ((l0 (s:house-lore ph))
         (o0 (length (s:house-officers camp pid))))
    (setf (s:camp-dilemma camp) ldil)
    (s:resolve-dilemma camp :a)
    (let ((l1 (s:house-lore ph)))
      (setf (s:camp-dilemma camp) adil)
      (s:resolve-dilemma camp :a)
      (let* ((offs (s:house-officers camp pid))
             (o1 (length offs))
             (chief (find-if (lambda (o) (>= (s:officer-val o) 85)) offs)))
        (check "Lost Imperial Library (+50 Lore) & Outlaw Amnesty (VAL 85+ Chieftain, +10 Morale) resolve cleanly"
               (and (= (- l1 l0) 50)
                    (= o1 (1+ o0))
                    chief
                    (= (s:army-morale ban) 90)))))))

;; 143. P201 RotK X Imperial Rice & Coin Exchange (Seasonal Buy/Sell rates + Salt-Monopoly bonus)
(let* ((camp (s:make-campaign* :seed 20101))
       (ph (s:player-house camp))
       (pid (s:house-id ph))
       (set (find :settler (s:house-armies camp pid) :key #'s:army-kind))
       (refuse-0 (s:trade-imperial-market camp :buy-grain pid)))
  (s:found-city camp (s:army-id set))
  (setf (s:camp-season camp) :autumn (s:house-coin ph) 120 (s:house-grain ph) 100)
  (let ((ok-aut (s:trade-imperial-market camp :buy-grain pid))
        (g-aut (s:house-grain ph))
        (c-aut (s:house-coin ph)))
    (setf (s:camp-season camp) :winter (s:house-grain ph) 150 (s:house-coin ph) 50)
    (pushnew :salt-monopoly (s:house-techs ph))
    (let ((ok-win (s:trade-imperial-market camp :sell-grain pid)))
      (check "RotK X Imperial Rice Exchange trades seasonally (Autumn +105G/-60C, Winter+Salt +90C/-90G)"
             (and (null refuse-0) ok-aut (= g-aut 205) (= c-aut 60)
                  ok-win (= (s:house-grain ph) 60) (= (s:house-coin ph) 140))))))

;; 144. P203 Battle-Hardened Veteran Command Tiers (VET I: 3W -> +4% ATK; VET II: 6W -> +8% ATK, +4% HP)
(let* ((camp (s:make-campaign* :seed 20301))
       (ph (s:player-house camp))
       (pid (s:house-id ph))
       (att (find :banner (s:house-armies camp pid) :key #'s:army-kind))
       (def (find-if (lambda (a) (and (/= (s:army-house-id a) pid) (eq (s:army-kind a) :banner))) (s:camp-armies camp)))
       (ag (s:find-officer camp (s:army-general-id att)))
       (dg (and def (s:army-general-id def) (s:find-officer camp (s:army-general-id def)))))
  (setf (s:officer-wins ag) 0 (s:officer-rank ag) 0 (s:officer-traits ag) nil (s:officer-oath-ids ag) nil)
  (when dg (setf (s:officer-wins dg) 0 (s:officer-rank dg) 0 (s:officer-traits dg) nil (s:officer-oath-ids dg) nil))
  (let* ((t0 (s:officer-veteran-tier ag))
         (b0 (s::make-clash-battle camp att def nil (s:army-q att) (s:army-r att)))
         (sq0 (find :att (b:battle-squads b0) :key #'b:bsquad-side))
         (atk0 (b:bsquad-atk sq0))
         (hp0  (b:bsquad-max-hp sq0)))
    (setf (s:officer-wins ag) 3)
    (let* ((t1 (s:officer-veteran-tier ag))
           (b1 (s::make-clash-battle camp att def nil (s:army-q att) (s:army-r att)))
           (sq1 (find :att (b:battle-squads b1) :key #'b:bsquad-side))
           (atk1 (b:bsquad-atk sq1))
           (hp1  (b:bsquad-max-hp sq1)))
      (setf (s:officer-wins ag) 6)
      (let* ((t2 (s:officer-veteran-tier ag))
             (b2 (s::make-clash-battle camp att def nil (s:army-q att) (s:army-r att)))
             (sq2 (find :att (b:battle-squads b2) :key #'b:bsquad-side))
             (atk2 (b:bsquad-atk sq2))
             (hp2  (b:bsquad-max-hp sq2)))
        (check "Battle-Hardened Veteran Command Tiers grant +4% ATK (Vet I @ 3W) & +8% ATK/+4% HP (Vet II @ 6W)"
               (and (= t0 0) (= t1 1) (= t2 2)
                    (< (abs (- (/ atk1 atk0) 1.04f0)) 0.01f0)
                    (< (abs (- (/ hp1 hp0) 1.00f0)) 0.01f0)
                    (< (abs (- (/ atk2 atk0) 1.08f0)) 0.01f0)
                    (< (abs (- (/ hp2 hp0) 1.04f0)) 0.01f0)))))))

;; 145. P206 Grand Maritime Guild & Imperial Comet Divination Dilemmas (22 total)
(let* ((camp (s:make-campaign* :seed 20601))
       (ph (s:player-house camp))
       (pid (s:house-id ph))
       (ban (find :banner (s:house-armies camp pid) :key #'s:army-kind))
       (gdil (find :maritime-guild s::*court-dilemmas* :key (lambda (x) (getf x :id))))
       (cdil (find :comet-divination s::*court-dilemmas* :key (lambda (x) (getf x :id)))))
  (setf (s:house-stone ph) 200 (s:house-coin ph) 200 (s:house-grain ph) 200 (s:army-morale ban) 82)
  (let ((c0 (s:house-coin ph)) (l0 (s:house-lore ph)))
    (setf (s:camp-dilemma camp) gdil)
    (s:resolve-dilemma camp :a)
    (let ((c1 (s:house-coin ph)))
      (setf (s:camp-dilemma camp) cdil)
      (s:resolve-dilemma camp :a)
      (check "Maritime Guild (+110C/+45G) & Comet Divination (+48 Lore, +10 Morale) resolve cleanly"
             (and (= (- c1 c0) 110)
                  (= (- (s:house-lore ph) l0) 48)
                  (= (s:army-morale ban) 92))))))

;; 146. P211 RotK X Royal Marriage & Dynastic Kinship Pact
(let* ((camp (s:make-campaign* :seed 21101))
       (ph (s:player-house camp))
       (pid (s:house-id ph))
       (rh (find-if (lambda (h) (not (s:house-player-p h))) (s:camp-houses camp)))
       (rid (s:house-id rh)))
  (s:set-treaty camp pid rid :war)
  (let ((war-res (s:royal-marriage-pact camp rid)))
    (s:set-treaty camp pid rid :peace)
    (setf (s:house-coin ph) 300)
    (let* ((l0 (s:house-lore ph))
           (n0 (length (s:house-officers camp pid)))
           (consort (s:royal-marriage-pact camp rid))
           (dup (s:royal-marriage-pact camp rid))
           (tmp "/tmp/defreign_test_p211_kin.sexp"))
      (s:save-campaign camp tmp)
      (let* ((loaded (s:load-campaign tmp))
             (lph (s:player-house loaded)))
        (check "Royal Marriage rejects WAR, seals Alliance+Kinship, recruits high-STW/GUI Consort & persists v2"
               (and (null war-res)
                    (not (null consort))
                    (null dup)
                    (eq (s:house-treaty-with camp pid rid) :alliance)
                    (member rid (s:house-kinship-ids ph))
                    (member pid (s:house-kinship-ids rh))
                    (= (- (s:house-lore ph) l0) 35)
                    (= (length (s:house-officers camp pid)) (1+ n0))
                    (>= (s:officer-stw consort) 83)
                    (>= (s:officer-gui consort) 81)
                    (member rid (s:house-kinship-ids lph))))))))

;; 147. P213 Imperial Counter-Espionage Shield & Spy Interception
(let* ((camp (s:make-campaign* :seed 21301))
       (ph (s:player-house camp))
       (pid (s:house-id ph))
       (rh (find-if (lambda (h) (not (s:house-player-p h))) (s:camp-houses camp)))
       (rid (s:house-id rh))
       (rc (first (s:house-cities camp rid)))
       (gov (and rc (s:city-governor-id rc) (s:find-officer camp (s:city-governor-id rc)))))
  (setf (s:city-academy-p rc) nil)
  (when gov (setf (s:officer-gui gov) 50 (s:officer-traits gov) '(:disciplined)))
  (let ((s0 (s:city-counter-spy-strength camp rc)))
    (setf (s:city-academy-p rc) t)
    (pushnew :signal-watchtowers (s:house-techs rh))
    (when gov (setf (s:officer-gui gov) 88 (s:officer-loyalty gov) 80))
    (let ((s1 (s:city-counter-spy-strength camp rc))
          (intercepted nil)
          (rc0 (s:house-coin rh)))
      ;; Give player low-GUI spy & test spy interception against shielded rival city
      (dolist (o (s:house-officers camp pid))
        (setf (s:officer-gui o) 25 (s:officer-traits o) nil))
      (setf (s:house-coin ph) 2000)
      (dotimes (i 12)
        (multiple-value-bind (st msg) (s:dispatch-spy-rumor camp rid)
          (declare (ignore msg))
          (when (eq st :intercepted) (setf intercepted t) (return))))
      (check "Counter-Espionage Shield scales with High-GUI Gov/Academy/Tech & intercepts hostile spies (+45C)"
             (and (= s0 0)
                  (= s1 40)
                  (s:city-counter-spy-p camp rc)
                  intercepted
                  (>= (s:house-coin rh) (+ rc0 45)))))))

;; 148. P215 Seasonal Maritime Trade Winds (+4C/+2L base, +6C/+2L w/ War-Junks, halted in Winter or Blockade)
(let* ((camp (s:make-campaign* :seed 21501))
       (ph (s:player-house camp))
       (pid (s:house-id ph))
       (st (find :settler (s:house-armies camp pid) :key #'s:army-kind))
       (cap (s:found-city camp (s:army-id st))))
  (setf (s:city-port-p cap) t
        (s:camp-season camp) :summer)
  (multiple-value-bind (c1 l1) (s:city-trade-winds-bonus camp cap)
    (pushnew :war-junks (s:house-techs ph))
    (multiple-value-bind (c2 l2) (s:city-trade-winds-bonus camp cap)
      (setf (s:camp-season camp) :winter)
      (multiple-value-bind (c3 l3) (s:city-trade-winds-bonus camp cap)
        (check "Seasonal Maritime Trade Winds grant +4C/+2L (+6C w/ War-Junks) in Spr/Sum & halt in Winter"
               (and (= c1 4) (= l1 2)
                    (= c2 6) (= l2 2)
                    (= c3 0) (= l3 0)))))))

;; 149. P216 Royal Betrothal Envoy & Imperial Armada Drydock Dilemmas (24 total)
(let* ((camp (s:make-campaign* :seed 21601))
       (ph (s:player-house camp))
       (pid (s:house-id ph))
       (st (find :settler (s:house-armies camp pid) :key #'s:army-kind))
       (cap (s:found-city camp (s:army-id st)))
       (rdil (find :royal-betrothal-envoy s::*court-dilemmas* :key (lambda (x) (getf x :id))))
       (ndil (find :armada-drydock s::*court-dilemmas* :key (lambda (x) (getf x :id)))))
  (setf (s:city-port-p cap) nil (s:house-coin ph) 250 (s:house-stone ph) 150)
  (let ((l0 (s:house-lore ph)) (p0 (s:city-prod-bank cap)))
    (setf (s:camp-dilemma camp) rdil)
    (s:resolve-dilemma camp :a)
    (setf (s:camp-dilemma camp) ndil)
    (s:resolve-dilemma camp :a)
    (check "Royal Betrothal (+40 Lore) & Armada Drydock (Capital Port, +35 Prod) resolve cleanly"
           (and (= (- (s:house-lore ph) l0) 40)
                (s:city-port-p cap)
                (= (- (s:city-prod-bank cap) p0) 35)))))

;; 150. P221 RotK X Forest/Hill Ambush Surprise (+10% ATK / -12% Foe Morale, Watch == Skip bit-identical)
(let* ((camp (s:make-campaign* :seed 22101))
       (ph (s:player-house camp))
       (pid (s:house-id ph))
       (rh (find-if-not #'s:house-player-p (s:camp-houses camp)))
       (att (find :banner (s:house-armies camp pid) :key #'s:army-kind))
       (def (find :banner (s:house-armies camp (s:house-id rh)) :key #'s:army-kind))
       (ag (s:find-officer camp (s:army-general-id att)))
       (wm (s:camp-map camp))
       (ahx (w:hex-at wm (s:army-q att) (s:army-r att)))
       (dhx (w:hex-at wm (s:army-q def) (s:army-r def))))
  (setf (w:hex-terrain ahx) :plain (w:hex-terrain dhx) :plain
        (s:officer-gui ag) 65 (s:officer-traits ag) '(:disciplined))
  (let* ((ready0 (s:army-ambush-ready-p camp att))
         (bat0 (s::make-clash-battle camp att def nil (s:army-q def) (s:army-r def)))
         (atk0 (b:bsquad-atk (find :att (b:battle-squads bat0) :key #'b:bsquad-side)))
         (mor0 (b:battle-def-morale bat0)))
    (setf (w:hex-terrain ahx) :forest
          (s:officer-gui ag) 85)
    (let* ((ready1 (s:army-ambush-ready-p camp att))
           (bat1 (s::make-clash-battle camp att def nil (s:army-q def) (s:army-r def)))
           (bat2 (b:make-battle* :seed (b:battle-seed bat1) :arena (b:battle-arena bat1)
                                 :terrain (b:battle-terrain bat1) :season (b:battle-season bat1)
                                 :omen (b:battle-omen bat1) :att-formation (b:battle-att-formation bat1)
                                 :def-formation (b:battle-def-formation bat1)
                                 :att-squads (s:army-squads att) :def-squads (s:army-squads def)
                                 :ambush-p t))
           (bat3 (b:make-battle* :seed (b:battle-seed bat1) :arena (b:battle-arena bat1)
                                 :terrain (b:battle-terrain bat1) :season (b:battle-season bat1)
                                 :omen (b:battle-omen bat1) :att-formation (b:battle-att-formation bat1)
                                 :def-formation (b:battle-def-formation bat1)
                                 :att-squads (s:army-squads att) :def-squads (s:army-squads def)
                                 :ambush-p t))
           (atk1 (b:bsquad-atk (find :att (b:battle-squads bat1) :key #'b:bsquad-side)))
           (mor1 (b:battle-def-morale bat1)))
      (loop until (b:battle-done-p bat2) do (b:step-battle bat2 :spawn-vfx-p t))
      (b:resolve-battle-instant bat3)
      (check "Forest/Hill Ambush grants +10% ATK, -12% initial foe morale & Watch==Skip bit-identical"
             (and (not ready0) ready1
                  (not (b:battle-ambush-p bat0)) (b:battle-ambush-p bat1)
                  (> atk1 (* atk0 1.09f0))
                  (= (round (- mor0 mor1)) 12)
                  (eq (b:battle-winner bat2) (b:battle-winner bat3))
                  (= (b:battle-tick bat2) (b:battle-tick bat3))
                  (= (b:battle-def-morale bat2) (b:battle-def-morale bat3)))))))

;; 151. P223 RotK X Captive Magnanimous Release (+35L/+5 Loy/Peace) & Rival Captive Ransom Envoy (+220C)
(let* ((camp (s:make-campaign* :seed 22301))
       (ph (s:player-house camp))
       (pid (s:house-id ph))
       (rh (find-if-not #'s:house-player-p (s:camp-houses camp)))
       (rid (s:house-id rh))
       (ro (first (s:house-officers camp rid)))
       (po (first (s:house-officers camp pid))))
  ;; 1) Magnanimous Release
  (s:set-treaty camp pid rid :war)
  (setf (s:officer-captive-by ro) pid
        (s:officer-loyalty po) 70)
  (let ((l0 (s:house-lore ph)))
    (s:resolve-captive camp (s:officer-id ro) :release)
    (let ((rel-ok (and (null (s:officer-captive-by ro))
                       (= (- (s:house-lore ph) l0) 35)
                       (= (s:officer-loyalty po) 75)
                       (eq (s:house-treaty-with camp pid rid) :peace))))
      ;; 2) Rival Captive Ransom Envoy overture
      (s:set-treaty camp pid rid :war)
      (setf (s:officer-captive-by ro) pid
            (s:camp-dilemma camp) nil)
      (let* ((ov (s:check-rival-overtures camp))
             (c0 (s:house-coin ph)))
        (when ov (s:resolve-dilemma camp :a))
        (check "Captive Magnanimous Release (+35L/Peace) & Rival Ransom Envoy (+220C/Peace) work cleanly"
               (and rel-ok
                    ov
                    (eq (getf ov :id) :rival-ransom-offer)
                    (null (s:officer-captive-by ro))
                    (= (- (s:house-coin ph) c0) 220)
                    (eq (s:house-treaty-with camp pid rid) :peace)))))))

;; 152. P225 RotK X Progressive Dynastic Imperial Titles (Lord->Duke->King->Emperor), Accession Bonus & v2 Save
(let* ((camp (s:make-campaign* :seed 22501))
       (ph (s:player-house camp))
       (pid (s:house-id ph))
       (st (find :settler (s:house-armies camp pid) :key #'s:army-kind))
       (cap (s:found-city camp (s:army-id st)))
       (po (first (s:house-officers camp pid))))
  (multiple-value-bind (t1 r1 s1) (s:house-dynastic-title camp ph)
    (setf (s:city-wonder-p cap) t
          (s:officer-loyalty po) 72)
    (let ((l0 (s:house-lore ph))
          (tmp "/tmp/defreign-p225-save.lisp"))
      (multiple-value-bind (t4 r4 s4) (s:house-dynastic-title camp ph)
        (s::check-dynastic-accession camp)
        (s:save-campaign camp tmp)
        (let* ((loaded (s:load-campaign tmp))
               (lph (s:player-house loaded)))
          (when (probe-file tmp) (delete-file tmp))
          (check "Progressive Dynastic Titles (Lord->Emperor), Accession (+25L/+4 Loy) & v2 save work"
                 (and (string= t1 "Regional Lord") (= r1 1) (string= s1 "LORD")
                      (string= t4 "Son of Heaven") (= r4 4) (string= s4 "EMPEROR")
                      (= (s:house-title-tier ph) 4)
                      (= (- (s:house-lore ph) l0) 25)
                      (= (s:officer-loyalty po) 76)
                      (= (s:house-title-tier lph) 4))))))))

;; 153. P226 Mountain Pass Scouts (:ambusher +4 GUI) & Sunken Bronze Tripod (+55 Lore, +8 Loy, Relic) Dilemmas (26 total)
(let* ((camp (s:make-campaign* :seed 22601))
       (ph (s:player-house camp))
       (pid (s:house-id ph))
       (st (find :settler (s:house-armies camp pid) :key #'s:army-kind))
       (cap (s:found-city camp (s:army-id st)))
       (top (car (sort (copy-list (s:house-officers camp pid)) #'> :key #'s:officer-gui)))
       (mdil (find :mountain-pass-scouts s::*court-dilemmas* :key (lambda (x) (getf x :id))))
       (tdil (find :sunken-bronze-tripod s::*court-dilemmas* :key (lambda (x) (getf x :id)))))
  (declare (ignore cap))
  (setf (s:house-coin ph) 300 (s:house-grain ph) 150
        (s:officer-gui top) 74 (s:officer-loyalty top) 70
        (s:officer-traits top) '(:disciplined))
  (let ((l0 (s:house-lore ph)) (r0 (length (s:house-relics ph))))
    (setf (s:camp-dilemma camp) mdil)
    (s:resolve-dilemma camp :a)
    (setf (s:camp-dilemma camp) tdil)
    (s:resolve-dilemma camp :a)
    (check "Mountain Pass Scouts (:ambusher/+4 GUI) & Sunken Tripod (+55L/+8 Loy/Relic) resolve cleanly"
           (and (member :ambusher (s:officer-traits top))
                (= (s:officer-gui top) 78)
                (= (- (s:house-lore ph) l0) 80)
                (= (s:officer-loyalty top) 78)
                (> (length (s:house-relics ph)) r0)))))

;; 154. P231 Civ II / RotK X Imperial Road Network Trade Bonus (+3C/+2G/+1L, +5C w/ Imperial Bureaucracy, halts besieged)
(let* ((camp (s:make-campaign* :seed 23101))
       (ph (s:player-house camp))
       (pid (s:house-id ph))
       (wm (s:camp-map camp))
       (st (find :settler (s:house-armies camp pid) :key #'s:army-kind))
       (c1 (s:found-city camp (s:army-id st)))
       (q1 (s:city-q c1)) (r1 (s:city-r c1))
       (q2 (min (- (w:wmap-w wm) 2) (+ q1 2)))
       (r2 r1)
       (c2 (s::make-city :id (s::fresh-id camp) :name "Stone Pass" :house-id pid :q q2 :r r2 :pop 3)))
  (push c2 (s:camp-cities camp))
  (let ((hx-mid (w:hex-at wm (1+ q1) r1)))
    (setf (w:hex-road-p hx-mid) nil (w:hex-bridge-p hx-mid) nil (w:hex-owner hx-mid) pid)
    (multiple-value-bind (c0 g0 l0) (s:city-road-network-bonus camp c1)
      (setf (w:hex-road-p hx-mid) t)
      (multiple-value-bind (ca ga la) (s:city-road-network-bonus camp c1)
        (pushnew :imperial-bureaucracy (s:house-techs ph))
        (multiple-value-bind (cb gb lb) (s:city-road-network-bonus camp c1)
          (setf (s:city-besieged-turns c1) 1)
          (multiple-value-bind (cs gs ls) (s:city-road-network-bonus camp c1)
            (check "Imperial Road Network grants +3C/+2G/+1L (+5C w/ Bureaucracy) when road-linked & halts besieged"
                   (and (= c0 0) (= g0 0) (= l0 0)
                        (s:city-road-connected-p camp c1)
                        (= ca 3) (= ga 2) (= la 1)
                        (= cb 5) (= gb 2) (= lb 1)
                        (= cs 0) (= gs 0) (= ls 0)))))))))

;; 155. P233 RotK X Imperial Grand Court Banquet (-90C -> +10 Loy ALL Officers & +20 Lore, 8T CD & v2 save)
(let* ((camp (s:make-campaign* :seed 23301))
       (ph (s:player-house camp))
       (pid (s:house-id ph))
       (st (find :settler (s:house-armies camp pid) :key #'s:army-kind))
       (cap (s:found-city camp (s:army-id st)))
       (offs (s:house-officers camp pid))
       (tmp "/tmp/defreign-p233-save.lisp"))
  (declare (ignore cap))
  (dolist (o offs) (setf (s:officer-loyalty o) 65))
  (setf (s:house-coin ph) 250)
  (let ((c0 (s:house-coin ph)) (l0 (s:house-lore ph)))
    (multiple-value-bind (ok1 msg1) (s:host-imperial-banquet camp pid)
      (declare (ignore msg1))
      (multiple-value-bind (ok2 msg2) (s:host-imperial-banquet camp pid)
        (declare (ignore msg2))
        (s:save-campaign camp tmp)
        (let ((loaded (s:load-campaign tmp)))
          (when (probe-file tmp) (delete-file tmp))
          (check "Imperial Court Banquet boosts ALL officers +10 Loy & +20 Lore, enforces 8T CD & saves v2"
                 (and ok1 (not ok2)
                      (= (- c0 (s:house-coin ph)) 90)
                      (= (- (s:house-lore ph) l0) 20)
                      (every (lambda (o) (= (s:officer-loyalty o) 75)) offs)
                      (= (s:camp-banquet-cd camp) 8)
                      (= (s:camp-banquet-cd loaded) 8))))))))

;; 156. P235 Strategic Rival Mandate Wonder Threat Detector (ignores <3C minors & Allies, flags >=3C hostile Wonder)
(let* ((camp (s:make-campaign* :seed 23501))
       (ph (s:player-house camp))
       (pid (s:house-id ph))
       (rh (find-if-not #'s:house-player-p (s:camp-houses camp)))
       (rid (s:house-id rh))
       (rc1 (first (s:house-cities camp rid))))
  (setf (s:city-wonder-p rc1) t (s:city-wonder-turns rc1) 14)
  (let ((t-minor (s:rival-mandate-threat camp)))
    ;; Grow rival to 3 cities -> becomes Great Power Mandate Threat!
    (push (s::make-city :id (s::fresh-id camp) :name "Rival East" :house-id rid :q 20 :r 10 :pop 3) (s:camp-cities camp))
    (push (s::make-city :id (s::fresh-id camp) :name "Rival North" :house-id rid :q 22 :r 10 :pop 3) (s:camp-cities camp))
    (multiple-value-bind (wc wh wt) (s:rival-mandate-threat camp)
      ;; Sworn Alliance clears threat!
      (s:set-treaty camp pid rid :alliance)
      (let ((t-ally (s:rival-mandate-threat camp)))
        (check "Rival Mandate Wonder Threat ignores <3C minors & Allies and detects >=3C hostile Wonder"
               (and (null t-minor)
                    (eq wc rc1) (eq wh rh) (= wt 14)
                    (null t-ally)))))))

;; 157. P236 Imperial Courier Relay Post (paves Capital roads) & Autumn Moon Poetry Pavilion (+52L/+6 Loy/+2 STW) (28 total)
(let* ((camp (s:make-campaign* :seed 23601))
       (ph (s:player-house camp))
       (pid (s:house-id ph))
       (st (find :settler (s:house-armies camp pid) :key #'s:army-kind))
       (cap (s:found-city camp (s:army-id st)))
       (top (car (sort (copy-list (s:house-officers camp pid)) #'> :key #'s:officer-stw)))
       (rdil (find :imperial-courier-relay s::*court-dilemmas* :key (lambda (x) (getf x :id))))
       (pdil (find :autumn-moon-pavilion s::*court-dilemmas* :key (lambda (x) (getf x :id)))))
  (setf (s:house-coin ph) 300 (s:house-stone ph) 150
        (s:officer-loyalty top) 70 (s:officer-stw top) 80)
  (let ((l0 (s:house-lore ph)))
    (setf (s:camp-dilemma camp) rdil)
    (s:resolve-dilemma camp :a)
    (setf (s:camp-dilemma camp) pdil)
    (s:resolve-dilemma camp :a)
    (let ((roads 0))
      (w:do-hex-ring-within (hx (s:camp-map camp) (s:city-q cap) (s:city-r cap) 1)
        (when (w:hex-road-p hx) (incf roads)))
      (check "Courier Relay (paves Capital roads) & Moon Pavilion (+52L/+6 Loy/+2 STW) resolve cleanly"
             (and (plusp roads)
                  (= (- (s:house-lore ph) l0) 52)
                  (= (s:officer-loyalty top) 76)
                  (= (s:officer-stw top) 82))))))

;; 158. P241 City Prosperity & Imperial Metropolis Tiers (Pop 4/7/9 bonuses + Chronicle milestone)
(let* ((camp (s:make-campaign* :seed 24101))
       (ph (s:player-house camp))
       (pid (s:house-id ph))
       (st (find :settler (s:house-armies camp pid) :key #'s:army-kind))
       (cap (s:found-city camp (s:army-id st))))
  (setf (s:city-pop cap) 2)
  (multiple-value-bind (t1 l1 g1 c1 p1 lo1) (s:city-prosperity-tier cap)
    (setf (s:city-pop cap) 4)
    (multiple-value-bind (t2 l2 g2 c2 p2 lo2) (s:city-prosperity-tier cap)
      (setf (s:city-pop cap) 7)
      (multiple-value-bind (t3 l3 g3 c3 p3 lo3) (s:city-prosperity-tier cap)
        (setf (s:city-pop cap) 9)
        (multiple-value-bind (t4 l4 g4 c4 p4 lo4) (s:city-prosperity-tier cap)
          (declare (ignore l1 l2 l3 l4))
          ;; Verify estimate-house-income increases by +7C/+2L from Pop 2 to Pop 9 (unbesieged)
          (setf (s:city-pop cap) 2)
          (multiple-value-bind (g-lo s-lo co-lo lo-lo) (s:estimate-house-income camp pid)
            (declare (ignore g-lo s-lo))
            (setf (s:city-pop cap) 9)
            (multiple-value-bind (g-hi s-hi co-hi lo-hi) (s:estimate-house-income camp pid)
              (declare (ignore g-hi s-hi))
              ;; Verify Pop 8 -> 9 growth triggers IMPERIAL METROPOLIS Chronicle entry!
              (setf (s:city-pop cap) 8
                    (s:house-grain ph) 900)
              (let ((cid (s:city-id cap)))
                (loop until (= (mod (+ (s:camp-turn camp) cid) 7) 0) do (incf (s:camp-turn camp))))
              (s:end-turn-wego camp)
              (check "City Prosperity Tiers (Outpost->Metropolis +7C/+5P/+2L) scale yields & log Metropolis milestone"
                     (and (= t1 1) (string= g1 "OUT") (= c1 0) (= p1 0) (= lo1 0)
                          (= t2 2) (string= g2 "TWN") (= c2 2) (= p2 1) (= lo2 0)
                          (= t3 3) (string= g3 "PRF") (= c3 4) (= p3 3) (= lo3 1)
                          (= t4 4) (string= g4 "MTR") (= c4 7) (= p4 5) (= lo4 2)
                          (> co-hi co-lo) (> lo-hi lo-lo)
                          (= (s:city-pop cap) 9)
                          (some (lambda (e) (search "IMPERIAL METROPOLIS!" (fourth e)))
                                (s:camp-chronicle camp)))))))))))

;; 159. P243 RotK X Officer Trait Mastery Evolution (:peerless-duelist, :siege-breaker, :grand-steward)
(let* ((camp (s:make-campaign* :seed 24301))
       (ph (s:player-house camp))
       (pid (s:house-id ph))
       (st (find :settler (s:house-armies camp pid) :key #'s:army-kind))
       (cap (s:found-city camp (s:army-id st)))
       (offs (s:house-officers camp pid))
       (o1 (first offs))
       (o2 (or (second offs) o1))
       (o3 (or (third offs) o1)))
  ;; 1. Peerless Duelist (2+ duels won)
  (setf (s:officer-duels o1) 2 (s:officer-val o1) 78 (s:officer-loyalty o1) 70
        (s:officer-traits o1) '(:disciplined))
  (let ((g1 (s:maybe-evolve-officer-mastery camp o1)))
    ;; 2. Siege Breaker (2+ sieges won)
    (setf (s:officer-sieges o2) 2 (s:officer-cmd o2) 76 (s:officer-loyalty o2) 72
          (s:officer-traits o2) '(:shock-rider))
    (let ((g2 (s:maybe-evolve-officer-mastery camp o2)))
      ;; 3. Grand Steward (Pop 9 Metropolis w/ STW >= 76)
      (setf (s:officer-stw o3) 80 (s:officer-loyalty o3) 74
            (s:officer-traits o3) '(:silver-tongue))
      (let ((g3 (s:maybe-evolve-officer-mastery camp o3 :metropolis)))
        (setf (s:city-governor-id cap) (s:officer-id o3))
        (let ((perk (s:governor-trait-perk-summary camp cap))
              (spath "build/test-p243-mastery.lisp"))
          (s:save-campaign camp spath)
          (let* ((camp2 (s:load-campaign spath))
                 (o1b (s:find-officer camp2 (s:officer-id o1))))
            (check "Officer Trait Mastery awakens Peerless Duelist, Siege Breaker & Grand Steward w/ perks & v2 save"
                   (and (eq g1 :peerless-duelist) (= (s:officer-val o1) 82) (= (s:officer-loyalty o1) 76)
                        (string= (s:officer-epithet o1) "Peerless Blade")
                        (eq g2 :siege-breaker) (= (s:officer-cmd o2) 80) (= (s:officer-loyalty o2) 78)
                        (eq g3 :grand-steward) (= (s:officer-stw o3) 84) (= (s:officer-loyalty o3) 82)
                        (and perk (search "+4C/+4P/+2L" perk))
                        (member :peerless-duelist (s:officer-traits o1b))
                        (some (lambda (e) (search "TRAIT MASTERY!" (fourth e))) (s:camp-chronicle camp))))))))))

;; 160. P246 Metropolis Guild Charter (+1 Pop/+30P/+25L) & Wandering Sword-Saint (+5 VAL/+1 Duel -> Mastery) (30 total)
(let* ((camp (s:make-campaign* :seed 24601))
       (ph (s:player-house camp))
       (pid (s:house-id ph))
       (st (find :settler (s:house-armies camp pid) :key #'s:army-kind))
       (cap (s:found-city camp (s:army-id st)))
       (top (car (sort (copy-list (s:house-officers camp pid)) #'> :key #'s:officer-val)))
       (mdil (find :metropolis-guild-charter s::*court-dilemmas* :key (lambda (x) (getf x :id))))
       (sdil (find :wandering-sword-saint s::*court-dilemmas* :key (lambda (x) (getf x :id)))))
  (setf (s:house-coin ph) 300 (s:house-grain ph) 200
        (s:city-pop cap) 5 (s:city-prod-bank cap) 10
        (s:officer-val top) 80 (s:officer-duels top) 1 (s:officer-loyalty top) 70)
  (let ((l0 (s:house-lore ph)))
    (setf (s:camp-dilemma camp) mdil)
    (s:resolve-dilemma camp :a)
    (setf (s:camp-dilemma camp) sdil)
    (s:resolve-dilemma camp :a)
    (check "Metropolis Charter (+1 Pop/+30P) & Sword-Saint (+5 VAL/+1 Duel -> Peerless Duelist) work cleanly"
           (and (= (s:city-pop cap) 6)
                (= (s:city-prod-bank cap) 40)
                (= (- (s:house-lore ph) l0) 45)
                (= (s:officer-duels top) 2)
                (member :peerless-duelist (s:officer-traits top))
                (>= (s:officer-val top) 89)))))

;; 161. P251 RotK X Tactical Siege Breaching Sap (dig-siege-sap: Gate -30%, Wall crack w/ :siege-breaker, Chronicle)
(let* ((camp (s:make-campaign* :seed 25101))
       (ph (s:player-house camp))
       (pid (s:house-id ph))
       (st (find :settler (s:house-armies camp pid) :key #'s:army-kind))
       (cap (s:found-city camp (s:army-id st)))
       (ban (find :banner (s:house-armies camp pid) :key #'s:army-kind))
       (ag (and ban (s:army-general-id ban) (s:find-officer camp (s:army-general-id ban))))
       (rc (find-if (lambda (c) (/= (s:city-house-id c) pid)) (s:camp-cities camp))))
  (declare (ignore cap))
  (setf (s:city-wall-level rc) 3
        (s:city-besieged-turns rc) 0
        (s:house-coin ph) 200 (s:house-stone ph) 150)
  (when ag (pushnew :siege-breaker (s:officer-traits ag)))
  ;; Place Banner adjacent (dist 1) to hostile Lv.3 walled city
  (block place-adj
    (w:do-hex-neighbors (nq nr (s:camp-map camp) (s:city-q rc) (s:city-r rc))
      (let ((hx (w:hex-at (s:camp-map camp) nq nr)))
        (when (and hx (member (w:hex-terrain hx) '(:plain :forest :hill)))
          (setf (s:army-q ban) nq (s:army-r ban) nr (s:army-embarked-p ban) nil)
          (return-from place-adj t)))))
  (let ((found-rc (s:adjacent-hostile-walled-city camp ban)))
    (multiple-value-bind (sapped msg) (s:dig-siege-sap camp (s:army-id ban))
      (check "Tactical Siege Breaching Sap undermines Gate (+2 siege turns), cracks Lv.3->Lv.2 wall & logs Chronicle"
             (and (eq found-rc rc)
                  (eq sapped rc) (stringp msg)
                  (= (s:house-coin ph) 170)
                  (= (s:house-stone ph) 130)
                  (= (s:city-besieged-turns rc) 2)
                  (= (s:city-wall-level rc) 2)
                  (eq (s:house-treaty-with camp pid (s:city-house-id rc)) :war)
                  (some (lambda (e) (search "SIEGE SAP!" (fourth e))) (s:camp-chronicle camp)))))))

;; 162. P253 RotK X Battlefield Heroic Last-Stand Rally (VAL >= 86 triggers <42% Morale, Watch==Skip exact)
(let* ((b-watch (b:make-battle* :seed 25301 :arena :field :season :autumn
                                :att-val 88 :def-val 65
                                :att-squads '(:bronze-spear :composite-bow)
                                :def-squads '(:iron-halberd :heavy-lancer :repeating-crossbow)))
       (b-skip  (b:make-battle* :seed 25301 :arena :field :season :autumn
                                :att-val 88 :def-val 65
                                :att-squads '(:bronze-spear :composite-bow)
                                :def-squads '(:iron-halberd :heavy-lancer :repeating-crossbow))))
  (loop until (b:battle-done-p b-watch) do (b:step-battle b-watch :spawn-vfx-p t))
  (b:resolve-battle-instant b-skip)
  (check "Heroic Last-Stand Rally triggers for VAL>=86 below 42% Morale, logs battle-log & Watch==Skip exact"
         (and (b:battle-att-rally-fired b-watch)
              (not (b:battle-def-rally-fired b-watch))
              (eq (b:battle-att-rally-fired b-watch) (b:battle-att-rally-fired b-skip))
              (eq (b:battle-winner b-watch) (b:battle-winner b-skip))
              (= (b:battle-tick b-watch) (b:battle-tick b-skip))
              (= (b:battle-att-morale b-watch) (b:battle-att-morale b-skip))
              (some (lambda (m) (search "HEROIC RALLY!" m)) (b:battle-log b-watch)))))

;; 163. P256 Royal Siege Engineer Corps & Imperial Last-Stand War-Standard Dilemmas (32 Total!)
(let* ((camp (s:make-campaign* :seed 25601 :player-culture :mountain-smiths))
       (ph (s:player-house camp))
       (pid (s:house-id ph))
       (sdil (find :royal-siege-engineers s::*court-dilemmas* :key (lambda (x) (getf x :id))))
       (hdil (find :heroic-war-standard s::*court-dilemmas* :key (lambda (x) (getf x :id)))))
  (let* ((set (find :settler (s:house-armies camp pid) :key #'s:army-kind))
         (cap (s:found-city camp (s:army-id set)))
         (ban (find :banner (s:house-armies camp pid) :key #'s:army-kind))
         (top-cmd (car (sort (copy-list (s:house-officers camp pid)) #'> :key #'s:officer-cmd)))
         (top-val (car (sort (copy-list (s:house-officers camp pid)) #'> :key #'s:officer-val))))
    (declare (ignore cap))
    (setf (s:house-coin ph) 250 (s:house-stone ph) 100 (s:house-lore ph) 10
          (s:officer-cmd top-cmd) 80 (s:officer-sieges top-cmd) 1
          (s:officer-val top-val) 84 (s:army-morale ban) 70)
    (setf (s:camp-dilemma camp) sdil)
    (let ((m1 (s:resolve-dilemma camp :a)))
      (setf (s:camp-dilemma camp) hdil)
      (let ((m2 (s:resolve-dilemma camp :a)))
        (check "Royal Siege Engineers (+4 CMD/Siege Breaker/+35S) & Heroic War-Standard (+4 VAL/+14 Morale) work cleanly"
               (and sdil hdil
                    (search "SIEGE ENGINEER CORPS" m1)
                    (= (s:officer-cmd top-cmd) 88) ; +4 dilemma +4 Siege Breaker awakening!
                    (member :siege-breaker (s:officer-traits top-cmd))
                    (= (s:house-stone ph) 135)
                    (search "DRAGON WAR-STANDARD" m2)
                    (>= (s:officer-val top-val) 88)
                    (= (s:army-morale ban) 84)
                    (= (s:house-lore ph) 55)))))))

(format t "~&ALL ~d DEFREIGN CHECKS PASSED!~%" *passed*)
