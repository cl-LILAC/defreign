;;;; First-class native playtest, balance telemetry, and visual observation harness
;;;; for DEFREIGN. Supports:
;;;;  1. Headless deterministic PPM frame capture across rich visual test scenarios
;;;;  2. Multi-seed 160-turn automated playtest bot with balance & pacing telemetry
;;;;  3. Frame-time profiling and 0-byte idle verification helpers
(defpackage :defreign.harness
  (:use :cl)
  (:local-nicknames (:d :defreign.data) (:w :defreign.world) (:b :defreign.battle)
                    (:s :defreign.sim) (:r :defreign.raster) (:sc :defreign.scene))
  (:export
   :write-surface-ppm
   :export-world-scroll-ppm
   :capture-scene-suite
   :bot-step-player
   :run-bot-campaign
   :run-balance-sweep
   :run-culture-matrix
   :run-engine-benchmark
   :run-visual-regression-gate
   :campaign-summary-plist))
(in-package :defreign.harness)

;;; ==================== HEADLESS PPM FRAME CAPTURE ====================
(defun write-surface-ppm (surf path)
  "Write a 0xAARRGGBB rasterizer surface to binary P6 PPM."
  (ensure-directories-exist path)
  (let* ((w (r:surface-w surf))
         (h (r:surface-h surf))
         (px (r:surface-pixels surf))
         (buf (make-array (* w h 3) :element-type '(unsigned-byte 8))))
    (declare (type (simple-array (unsigned-byte 32) (*)) px)
             (type (simple-array (unsigned-byte 8) (*)) buf))
    (dotimes (i (* w h))
      (let ((c (aref px i))
            (o (* i 3)))
        (setf (aref buf o)       (logand #xff (ash c -16))
              (aref buf (+ o 1)) (logand #xff (ash c -8))
              (aref buf (+ o 2)) (logand #xff c))))
    (with-open-file (out path :direction :output :if-exists :supersede
                              :element-type '(unsigned-byte 8))
      (let ((hdr (map '(simple-array (unsigned-byte 8) (*)) #'char-code
                      (format nil "P6~%~d ~d~%255~%" w h))))
        (write-sequence hdr out))
      (write-sequence buf out))
    path))

(defun export-world-scroll-ppm (camp path &key (cell 14))
  "Render a crisp Ink, Jade & Lacquer cartographic 48x32 continent scroll map to PPM."
  (ensure-directories-exist path)
  (let* ((wm (s:camp-map camp))
         (mw (w:wmap-w wm)) (mh (w:wmap-h wm))
         (w (* mw cell)) (h (* mh cell))
         (buf (make-array (* w h 3) :element-type '(unsigned-byte 8) :initial-element 20))
         (frozen-p (s:rivers-frozen-p camp)))
    (flet ((fill-rect (x0 y0 rw rh r g b)
             (loop for py from (max 0 y0) below (min h (+ y0 rh)) do
               (loop for px from (max 0 x0) below (min w (+ x0 rw)) do
                 (let ((o (* (+ (* py w) px) 3)))
                   (setf (aref buf o) r (aref buf (+ o 1)) g (aref buf (+ o 2)) b))))))
      ;; Base terrain & Coastal Bathymetry + Faction territory tint
      (dotimes (hr mh)
        (dotimes (hq mw)
          (let* ((hx (w:hex-at wm hq hr))
                 (ter (w:hex-terrain hx))
                 (x0 (* hq cell)) (y0 (* hr cell))
                 (r 88) (g 114) (b 86))
            (case ter
              (:sea
               (let ((coastal (some (lambda (p) (not (eq (w:hex-terrain (w:hex-at wm (car p) (cdr p))) :sea)))
                                    (w:hex-neighbors wm hq hr))))
                 (if coastal (setf r 52 g 136 b 134) (setf r 26 g 68 b 82))))
              (:river
               (if frozen-p (setf r 186 g 224 b 236) (setf r 64 g 148 b 142)))
              (:plain    (setf r 118 g 138 b 96))
              (:forest   (setf r 64  g 102 b 72))
              (:hill     (setf r 138 g 124 b 92))
              (:mountain (setf r 102 g 106 b 104)))
            ;; Blend Faction Commandery color tint!
            (when (w:hex-owner hx)
              (let* ((oh (s:find-house camp (w:hex-owner hx)))
                     (col (and oh (d:culture-color (d:find-culture (s:house-culture-id oh))))))
                (when col
                  (setf r (floor (+ (* r 45) (* (first col) 55)) 100)
                        g (floor (+ (* g 45) (* (second col) 55)) 100)
                        b (floor (+ (* b 45) (* (third col) 55)) 100)))))
            (fill-rect x0 y0 cell cell r g b)
            ;; Subtle sumi ink tile grid seam
            (fill-rect x0 y0 cell 1 (max 10 (- r 18)) (max 10 (- g 18)) (max 10 (- b 18)))
            (fill-rect x0 y0 1 cell (max 10 (- r 18)) (max 10 (- g 18)) (max 10 (- b 18)))
            ;; Unexcavated Ancient Monolith cyan beacon
            (when (and (eq (w:hex-deposit hx) :monolith) (eq (w:hex-ruin-state hx) :unexcavated))
              (fill-rect (+ x0 4) (+ y0 4) (- cell 8) (- cell 8) 98 232 222)))))
      ;; Commandery Cities (with golden Mandate Grand Wonder halos!)
      (dolist (c (s:camp-cities camp))
        (let* ((x0 (* (s:city-q c) cell)) (y0 (* (s:city-r c) cell))
               (oh (s:find-house camp (s:city-house-id c)))
               (col (and oh (d:culture-color (d:find-culture (s:house-culture-id oh))))))
          (when (s:city-wonder-p c)
            (fill-rect (- x0 3) (- y0 3) (+ cell 6) (+ cell 6) 248 212 102))
          (fill-rect (+ x0 1) (+ y0 1) (- cell 2) (- cell 2) 24 22 20)
          (fill-rect (+ x0 2) (+ y0 2) (- cell 4) (- cell 4) 244 236 218)
          (when col
            (fill-rect (+ x0 4) (+ y0 4) (- cell 8) (- cell 8) (first col) (second col) (third col)))))
      ;; Banner Armies
      (dolist (a (s:camp-armies camp))
        (let* ((x0 (* (s:army-q a) cell)) (y0 (* (s:army-r a) cell))
               (oh (s:find-house camp (s:army-house-id a)))
               (col (and oh (d:culture-color (d:find-culture (s:house-culture-id oh))))))
          (when col
            (fill-rect (+ x0 4) (+ y0 4) 6 6 (if (eq (s:army-kind a) :settler) 248 (first col))
                       (if (eq (s:army-kind a) :settler) 232 (second col))
                       (if (eq (s:army-kind a) :settler) 136 (third col)))))))
    (with-open-file (out path :direction :output :if-exists :supersede
                              :element-type '(unsigned-byte 8))
      (let ((hdr (map '(simple-array (unsigned-byte 8) (*)) #'char-code
                      (format nil "P6~%~d ~d~%255~%" w h))))
        (write-sequence hdr out))
      (write-sequence buf out))
    path))

(defmacro timed-ms (&body body)
  (let ((t0 (gensym)))
    `(let ((,t0 (get-internal-real-time)))
       ,@body
       (* 1000.0d0 (/ (- (get-internal-real-time) ,t0)
                      (float internal-time-units-per-second 1.0d0))))))

(defun capture-scene-suite (out-dir &key (seed 20261224) (w 480) (h 270))
  "Render a deterministic visual observation suite of DEFREIGN scenes to OUT-DIR.
   Returns an alist of (name path render-ms)."
  (let* ((dir (uiop:ensure-directory-pathname out-dir))
         (camp (s:make-campaign* :seed seed))
         (ph (s:player-house camp))
         (pid (s:house-id ph))
         (surf (r:make-surface* w h :snap-p t))
         (bsurf (r:make-surface* 160 176 :snap-p t))
         (results nil))
    (ensure-directories-exist (merge-pathnames "keep" dir))
    ;; 1. Turn 1 Lone Settler Vista
    (let* ((settler (find :settler (s:house-armies camp pid) :key #'s:army-kind))
           (sq (s:army-q settler)) (sr (s:army-r settler))
           (p1 (merge-pathnames "01_overland_start.ppm" dir))
           (ms (timed-ms (sc:render-overland-3d surf camp sq sr :lens :clean))))
      (write-surface-ppm surf p1)
      (push (list :overland-start (namestring p1) ms) results)

      ;; 2. Founded Capital + Supply Tether Lens
      (let ((cap (s:found-city camp (s:army-id settler))))
        (s:queue-city-build camp (s:city-id cap) :terraced-farm)
        (let* ((p2 (merge-pathnames "02_capital_supply.ppm" dir))
               (ms2 (timed-ms (sc:render-overland-3d surf camp (s:city-q cap) (s:city-r cap) :lens :supply))))
          (write-surface-ppm surf p2)
          (push (list :capital-supply (namestring p2) ms2) results))

        ;; 3. Advance to Winter Ice Vista
        (dotimes (i 3) (s:end-turn-wego camp))
        (let* ((p3 (merge-pathnames "03_winter_ice.ppm" dir))
               (ms3 (timed-ms (sc:render-overland-3d surf camp (s:city-q cap) (s:city-r cap) :lens :clean :orbit 0.95f0))))
          (write-surface-ppm surf p3)
          (push (list :winter-ice (namestring p3) ms3) results))))

    ;; 4. Stone Ford 3D Auto-Battler Mid-Clash (with Ritual Mist + Arrows!)
    (let ((bat (b:make-battle* :seed 777 :arena :ford :att-formation :crane-wing :def-formation :iron-wedge :att-ritual :wind-fire)))
      (dotimes (i 78) (b:step-battle bat))
      (let* ((p4 (merge-pathnames "04_battle_ford.ppm" dir))
             (ms4 (timed-ms (sc:render-battle-3d surf bat 1.2f0))))
        (write-surface-ppm surf p4)
        (push (list :battle-ford (namestring p4) ms4) results)))

    ;; 5. Walled City Storm Siege Arena
    (let ((bat2 (b:make-battle* :seed 888 :arena :siege :wall-level 2
                                :att-squads '(:iron-halberd :iron-halberd :timber-ram :repeating-crossbow :astrologer)
                                :att-ritual :battle-fog)))
      (dotimes (i 75) (b:step-battle bat2))
      (let* ((p5 (merge-pathnames "05_battle_siege.ppm" dir))
             (ms5 (timed-ms (sc:render-battle-3d surf bat2 1.5f0))))
        (write-surface-ppm surf p5)
        (push (list :battle-siege (namestring p5) ms5) results)))

    ;; 6. Era 4 Black-Powder Siege & Dual Rituals Showcase
    (let ((bat3 (b:make-battle* :seed 999 :arena :siege :wall-level 3 :season :autumn
                                :att-formation :crane-wing :def-formation :tortoise
                                :att-squads '(:bastion-pike :bombard :fire-lancer :dragoon :arch-diviner)
                                :def-squads '(:bastion-pike :repeating-crossbow :war-drummer :astrologer)
                                :att-ritual :wind-fire :def-ritual :soothe-panic)))
      (dotimes (i 52) (b:step-battle bat3))
      (let* ((p5b (merge-pathnames "05b_era4_bombard_siege.ppm" dir))
             (ms5b (timed-ms (sc:render-battle-3d surf bat3 1.4f0 :cam-orbit -0.18f0 :cam-zoom 1.32f0))))
        (write-surface-ppm surf p5b)
        (push (list :era4-siege (namestring p5b) ms5b) results)))

    ;; 7. Procedural 3D Officer Busts (Decorated Hero + Winged-Futou Astrologer + Dungeon Captive)
    (let* ((gen (or (find "Lin Zhao" (s:camp-officers camp) :key #'s:officer-name :test #'string=)
                    (first (s:camp-officers camp))))
           (p6 (merge-pathnames "06_bust_general.ppm" dir)))
      (setf (s:officer-wins gen) 3 (s:officer-duels gen) 1 (s:officer-relic gen) :cinnabar-halberd)
      (let ((ms6 (timed-ms (sc:render-officer-bust-3d bsurf gen :yaw 0.30f0))))
        (write-surface-ppm bsurf p6)
        (push (list :bust-general (namestring p6) ms6) results))
      (let* ((ast (s::make-officer :id 991 :name "Astrologer Gu" :house-id pid :age 54
                                   :cmd 48 :val 34 :gui 92 :stw 78 :loyalty 88 :ambition 32
                                   :traits '(:omen-reader :wind-caller) :bust-seed 404))
             (p7 (merge-pathnames "07_bust_astrologer.ppm" dir))
             (ms7 (timed-ms (sc:render-officer-bust-3d bsurf ast :yaw -0.22f0))))
        (write-surface-ppm bsurf p7)
        (push (list :bust-astrologer (namestring p7) ms7) results))
      (let* ((cap-o (s::make-officer :id 992 :name "Captive General Lu" :house-id 2 :age 39
                                     :cmd 82 :val 86 :gui 50 :stw 44 :loyalty 35 :ambition 82
                                     :captive-by pid :wins 2 :bust-seed 808))
             (p8 (merge-pathnames "08_bust_captive.ppm" dir))
             (ms8 (timed-ms (sc:render-officer-bust-3d bsurf cap-o :yaw 0.18f0))))
        (write-surface-ppm bsurf p8)
        (push (list :bust-captive (namestring p8) ms8) results)))

    (nreverse results)))

;;; ==================== HUMAN-LIKE PLAYTEST BOT & BALANCE SWEEP ====================
(defun bot-step-player (camp)
  "Play one realistic human-like Council phase for the Player House."
  (when (s:camp-dilemma camp)
    (s:resolve-dilemma camp (if (evenp (s:camp-turn camp)) :a :b)))
  (let* ((ph (s:player-house camp))
         (pid (s:house-id ph))
         (wm (s:camp-map camp))
         (cities (s:house-cities camp pid))
         (armies (s:house-armies camp pid)))
    ;; 1. Found Capital / Frontier Cities with any Settler Expedition
    (dolist (a (copy-list armies))
      (when (eq (s:army-kind a) :settler)
        (let ((near-city (some (lambda (c) (< (w:hex-distance (s:army-q a) (s:army-r a) (s:city-q c) (s:city-r c)) 5))
                               (s:camp-cities camp))))
          (if (or (null cities) (not near-city))
              (s:found-city camp (s:army-id a))
              (let ((spot (w:find-good-start-hex wm (mapcar (lambda (c) (cons (s:city-q c) (s:city-r c))) (s:camp-cities camp)) :min-dist 6)))
                (s:order-army-march camp (s:army-id a) (car spot) (cdr spot)))))))

    ;; 2. Manage Cities, Governor Stipends, Siege Emergency Levies & Queues
    (setf cities (s:house-cities camp pid))
    (let ((at-war-p (some (lambda (oh)
                            (and (not (eql (s:house-id oh) pid))
                                 (eq (s:house-treaty-with camp pid (s:house-id oh)) :war)))
                          (s:camp-houses camp))))
      (dolist (c cities)
        (when (and (plusp (s:city-besieged-turns c)) (>= (s:house-coin ph) 220))
          (let ((def-b (find-if (lambda (a)
                                  (and (eql (s:army-house-id a) pid)
                                       (eq (s:army-kind a) :banner)
                                       (= (s:army-q a) (s:city-q c)) (= (s:army-r a) (s:city-r c))))
                                (s:camp-armies camp))))
            (when (or (null def-b) (< (length (s:army-squads def-b)) 5))
              (s:levy-emergency-squad camp (s:city-id c)))))
        (when (s:city-governor-id c)
          (let ((gov (s:find-officer camp (s:city-governor-id c))))
            (cond
              ((and gov (< (s:officer-loyalty gov) 58) (>= (s:house-grain ph) 130))
               (s:open-granary-relief camp (s:city-id c)))
              ((and gov (< (s:officer-loyalty gov) 54))
               (s:bestow-stipend camp (s:officer-id gov))))))
        (when (null (s:city-queue c))
          (let* ((strategy (mod (s:camp-seed camp) 3))
                 (has-fort-p (block bot-fort
                               (w:do-hex-ring-within (hx wm (s:city-q c) (s:city-r c) 2)
                                 (when (and (eq (w:hex-improvement hx) :frontier-fort)
                                            (eql (w:hex-owner hx) pid))
                                   (return-from bot-fort t)))
                               nil))
                 (fort-tile (and at-war-p (not has-fort-p)
                                 (s:house-has-tech-p ph :signal-watchtowers)
                                 (block bot-ftile
                                   (w:do-hex-ring-within (hx wm (s:city-q c) (s:city-r c) 2)
                                     (when (s:valid-tile-build-p camp (s:city-id c) :frontier-fort (w:hex-q hx) (w:hex-r hx))
                                       (return-from bot-ftile hx)))
                                   nil))))
            (cond
              ((and (= strategy 0)
                    (member :imperial-foundry (s:house-techs ph))
                    (not (some #'s:city-wonder-p cities))
                    (>= (s:city-wall-level c) 2))
               (s:queue-city-build camp (s:city-id c) :grand-wonder))
              ((not (s:city-granary-p c)) (s:queue-city-build camp (s:city-id c) :granary))
              (fort-tile (s:queue-city-build camp (s:city-id c) :frontier-fort (w:hex-q fort-tile) (w:hex-r fort-tile)))
              ((and (< (length cities) 2) (not (some (lambda (a) (eq (s:army-kind a) :settler)) armies)))
               (s:queue-city-build camp (s:city-id c) :settler-expedition))
              ((not (s:city-academy-p c)) (s:queue-city-build camp (s:city-id c) :academy))
              ((and (< (length cities) 7) (= (mod (+ (s:camp-turn camp) (s:city-id c)) 10) 0))
               (s:queue-city-build camp (s:city-id c) :settler-expedition))
              ((and (< (s:city-wall-level c) 2) (>= (s:camp-turn camp) 14))
               (s:queue-city-build camp (s:city-id c) :citadel-walls))
              ((< (length (s:house-armies camp pid)) (min 6 (+ 2 (length cities))))
               (s:queue-city-build camp (s:city-id c)
                                   (cond
                                     ((and (= strategy 2) (zerop (mod (s:camp-turn camp) 3))) :levy-siege)
                                     ((and (= strategy 2) (= (mod (s:camp-turn camp) 3) 1)) :levy-cavalry)
                                     ((evenp (s:camp-turn camp)) :levy-infantry)
                                     (t :levy-ranged))))
              (t (s:queue-city-build camp (s:city-id c) :terraced-farm)))))))

    ;; 2b. Research strategy: Ascendancy strategy prioritizes Omen lane + Lost Archives!
    (let ((arch (find-if (lambda (tid) (not (member tid (s:house-techs ph))))
                         (s:house-discovered-archives ph))))
      (when (and arch (or (eq arch :crown-of-silent-star) (evenp (s:camp-turn camp))))
        (s:set-active-research camp pid arch)))
    (when (= (mod (s:camp-seed camp) 3) 1)
      (let ((omen-next (find-if (lambda (td)
                                  (and (eq (d:tech-lane td) :omen)
                                       (not (member (d:tech-id td) (s:house-techs ph)))
                                       (every (lambda (pr) (member pr (s:house-techs ph))) (d:tech-prereqs td))))
                                d:*canon-techs*)))
        (when (and omen-next (not (eq (s:house-active-tech ph) :crown-of-silent-star)))
          (s:set-active-research camp pid (d:tech-id omen-next)))))

    ;; 3. Handle Captives (Interrogate for Lost Archives when Scholar/Tech ready, else Recruit/Ransom!)
    (let ((can-int (or (s:house-has-tech-p ph :scholar-interrogation)
                       (some (lambda (o) (and (null (s:officer-captive-by o)) (>= (s:officer-gui o) 75)))
                             (s:house-officers camp pid)))))
      (dolist (cap-off (s:house-captives camp pid))
        (cond
          ((and can-int (< (length (s:house-discovered-archives ph)) 9))
           (s:resolve-captive camp (s:officer-id cap-off) :interrogate))
          ((> (s:officer-cmd cap-off) 72)
           (s:resolve-captive camp (s:officer-id cap-off) :recruit))
          (t
           (s:resolve-captive camp (s:officer-id cap-off) :ransom)))))

    ;; 3b. Active Diplomacy, Coalition, Vassal Integration, Spy Intrigue, Oath Banquet, Mentorship & Academy Talent!
    (when (zerop (mod (s:camp-turn camp) 6))
      (dolist (rh (s:camp-houses camp))
        (unless (s:house-player-p rh)
          (let ((tr (s:house-treaty-with camp pid (s:house-id rh))))
            (cond
              ((and (eq tr :vassal) (>= (s:house-coin ph) 360)
                    (<= 1 (length (s:house-cities camp (s:house-id rh))) 2))
               (s:integrate-vassal camp (s:house-id rh)))
              ((eq tr :vassal) (s:demand-tribute camp (s:house-id rh)))
              ((and (eq tr :alliance) (>= (s:house-coin ph) 180))
               (s:call-ally-to-war camp (s:house-id rh)))
              ((and (eq tr :trade) (>= (s:house-coin ph) 240))
               (s:propose-alliance camp (s:house-id rh)))
              ((and (eq tr :war) (>= (s:house-coin ph) 420)
                    (>= (length (s:house-cities camp (s:house-id rh))) 2))
               (s:dispatch-spy-rumor camp (s:house-id rh)))))))
      (let ((my-offs (s:house-officers camp pid)))
        (when (and (>= (s:house-coin ph) 320) (zerop (mod (s:camp-turn camp) 18)) my-offs)
          (let ((o1 (find-if (lambda (o) (and (null (s:officer-captive-by o))
                                              (>= (s:officer-loyalty o) 80)
                                              (null (s:officer-oath-ids o))))
                             my-offs)))
            (when o1 (s:host-oath-banquet camp (s:officer-id o1)))))
        (when (and (>= (s:house-coin ph) 240) (zerop (mod (s:camp-turn camp) 12)) my-offs)
          (let ((youth (find-if (lambda (o) (and (null (s:officer-captive-by o)) (<= (s:officer-age o) 34))) my-offs)))
            (when youth (s:mentor-officer camp (s:officer-id youth)))))
        (when (and (>= (s:house-coin ph) 280) (zerop (mod (s:camp-turn camp) 12)) my-offs)
          (let ((cand (find-if (lambda (o) (and (null (s:officer-captive-by o)) (< (s:officer-rank o) 2))) my-offs)))
            (when cand (s:promote-officer camp (s:officer-id cand)))))
        (when (and (< (length my-offs) (+ 3 (length cities)))
                   (>= (s:house-coin ph) 260))
          (let ((ac (find-if #'s:city-academy-p cities)))
            (when ac (s:recruit-regional-officer camp (s:city-id ac)))))))

    ;; 4. Direct Banner Armies: intercept besieged home cities first, then Rival Wonders, nearby threats, Monoliths or rival cities
    (let* ((besieged-city (find-if (lambda (c) (plusp (s:city-besieged-turns c))) cities))
           (threat-city
            (or besieged-city
                (find-if (lambda (c)
                           (some (lambda (ea)
                                   (and (not (eql (s:army-house-id ea) pid))
                                        (eq (s:army-kind ea) :banner)
                                        (<= (w:hex-distance (s:city-q c) (s:city-r c) (s:army-q ea) (s:army-r ea)) 3)))
                                 (s:camp-armies camp)))
                         cities)))
           (wonder-threat
            (find-if (lambda (ec)
                       (and (s:city-wonder-p ec)
                            (not (eql (s:city-house-id ec) pid))
                            (not (member (s:house-treaty-with camp pid (s:city-house-id ec)) '(:vassal :alliance)))))
                     (s:camp-cities camp))))
      (dolist (a (s:house-armies camp pid))
        (when (eq (s:army-kind a) :banner)
          ;; Veteran Banner Armory Refit when >= 2 outdated squads can upgrade to unlocked Era II-IV arms!
          (when (and (>= (s:house-coin ph) 120) (>= (s:house-stone ph) 65)
                     (>= (s:banner-refit-count camp (s:army-id a)) 2))
            (s:refit-banner-arms camp (s:army-id a)))
          ;; Emergency Field Rations for cut-off or fatigued Banners + Forced March for Siege/Wonder Relief!
          (when (and (or (zerop (s:army-supply a)) (< (s:army-morale a) 58))
                     (>= (s:house-coin ph) 160))
            (s:requisition-field-rations camp (s:army-id a)))
          (let ((urgent-p (or besieged-city wonder-threat)))
            (cond
              ((and urgent-p (not (s:army-forced-march-p a)) (>= (s:army-morale a) 65) (>= (s:house-grain ph) 120))
               (s:toggle-army-forced-march camp (s:army-id a)))
              ((and (not urgent-p) (s:army-forced-march-p a))
               (s:toggle-army-forced-march camp (s:army-id a))))))
        (when (and (eq (s:army-kind a) :banner) (or besieged-city wonder-threat threat-city (null (s:army-target-q a))))
          (let* ((monolith (block bot-mono
                             (w:do-hex-ring-within (hx wm (s:army-q a) (s:army-r a) 14)
                               (when (and (eq (w:hex-deposit hx) :monolith)
                                          (eq (w:hex-ruin-state hx) :unexcavated))
                                 (return-from bot-mono hx)))
                             nil))
                 (bandit-hx (block bot-bandit
                              (w:do-hex-ring-within (hx wm (s:army-q a) (s:army-r a) 7)
                                (when (eq (w:hex-improvement hx) :bandit-camp)
                                  (return-from bot-bandit hx)))
                              nil))
                 (rcity (car (sort (copy-list (remove-if (lambda (c) (eql (s:city-house-id c) pid)) (s:camp-cities camp)))
                                   #'< :key (lambda (c) (w:hex-distance (s:army-q a) (s:army-r a) (s:city-q c) (s:city-r c)))))))
            (cond
              (besieged-city (s:order-army-march camp (s:army-id a) (s:city-q besieged-city) (s:city-r besieged-city)))
              ((and wonder-threat (>= (length (s:army-squads a)) 3))
               (s:order-army-march camp (s:army-id a) (s:city-q wonder-threat) (s:city-r wonder-threat)))
              (threat-city   (s:order-army-march camp (s:army-id a) (s:city-q threat-city) (s:city-r threat-city)))
              (bandit-hx     (s:order-army-march camp (s:army-id a) (w:hex-q bandit-hx) (w:hex-r bandit-hx)))
              (monolith      (s:order-army-march camp (s:army-id a) (w:hex-q monolith) (w:hex-r monolith)))
              ((and rcity (>= (length (s:army-squads a)) 3))
               (s:order-army-march camp (s:army-id a) (s:city-q rcity) (s:city-r rcity))))))))))

(defun campaign-summary-plist (camp)
  (let* ((ph (s:player-house camp))
         (pid (s:house-id ph)))
    (list :seed (s:camp-seed camp)
          :turn (s:camp-turn camp)
          :year (s:camp-year camp)
          :season (s:camp-season camp)
          :victory (s:camp-victory camp)
          :player-cities (length (s:house-cities camp pid))
          :total-cities (length (s:camp-cities camp))
          :player-armies (length (s:house-armies camp pid))
          :player-officers (length (s:house-officers camp pid))
          :techs (length (s:house-techs ph))
          :archives (length (s:house-discovered-archives ph))
          :relics (length (s:house-relics ph))
          :grain (s:house-grain ph)
          :coin (s:house-coin ph)
          :lore (s:house-lore ph))))

(defun run-bot-campaign (&key (seed 20261224) (max-turns 160) (player-culture :river-bureaucrats))
  "Play up to MAX-TURNS autonomously and return detailed pacing & balance telemetry."
  (let* ((camp (s:make-campaign* :seed seed :player-culture player-culture))
         (t0 (get-internal-real-time))
         (battles 0) (first-clash nil) (first-archive nil) (rumors 0) (revolts 0) (supply-cuts 0) (oaths 0))
    (loop while (and (null (s:camp-victory camp)) (< (s:camp-turn camp) max-turns)) do
      (bot-step-player camp)
      (s:end-turn-wego camp)
      ;; Resolve any player pending clashes immediately via deterministic skip (with smart War Council counter-formation!)
      (dolist (cl (copy-list (s:camp-pending-clashes camp)))
        (incf battles)
        (unless first-clash (setf first-clash (s:camp-turn camp)))
        (let* ((bat (s:clash-battle cl))
               (ph  (s:player-house camp))
               (att-a (s:find-army camp (s:clash-att-army-id cl))))
          (when (and att-a (eql (s:army-house-id att-a) (s:house-id ph)))
            (let ((smart-f (s:choose-tactical-formation ph (b:battle-arena bat) (b:battle-def-formation bat)
                                                        :general-gui 76
                                                        :default-formation (b:battle-att-formation bat))))
              (unless (eq smart-f (b:battle-att-formation bat))
                (b:set-battle-formation bat :att smart-f)))))
        (s:apply-battle-outcome camp cl))
      (dolist (msg (s:camp-dispatch camp))
        (when (and (simple-string-p msg) (> (length msg) 6))
          (let ((c0 (schar msg 0))
                (len (length msg)))
            (case c0
              (#\C (when (and (>= len 11) (string= msg "COURT RUMOR" :end1 11)) (incf rumors)))
              (#\S (when (and (>= len 10) (string= msg "SUPPLY CUT" :end1 10)) (incf supply-cuts)))
              (#\R (when (and (>= len 7)  (string= msg "REVOLT!" :end1 7)) (incf revolts)))))))
      (when (and (null first-archive) (s:house-discovered-archives (s:player-house camp)))
        (setf first-archive (s:camp-turn camp))))
    (dolist (ce (s:camp-chronicle camp))
      (let ((txt (fourth ce)))
        (when (and (simple-string-p txt) (>= (length txt) 11) (char= (schar txt 0) #\S)
                   (string= txt "SWORN OATH!" :end1 11))
          (incf oaths))))
    (let* ((elapsed-ms (* 1000.0d0 (/ (- (get-internal-real-time) t0)
                                      (float internal-time-units-per-second 1.0d0))))
           (turns-run (max 1 (1- (s:camp-turn camp)))))
      (append (campaign-summary-plist camp)
              (list :battles battles
                    :first-clash-turn first-clash
                    :first-archive-turn first-archive
                    :rumors rumors
                    :revolts revolts
                    :supply-cuts supply-cuts
                    :oaths oaths
                    :ms-total (round elapsed-ms)
                    :ms-per-turn (/ elapsed-ms turns-run))))))

(defun run-balance-sweep (&key (seeds '(20261224 1337 4242 9001 77777)) (max-turns 160) (player-culture :river-bureaucrats))
  "Run multi-seed headless balance playtests and print a structured telemetry report."
  (let ((runs (mapcar (lambda (sd) (run-bot-campaign :seed sd :max-turns max-turns :player-culture player-culture)) seeds)))
    (format t "~&=== DEFREIGN Multi-Seed Balance Telemetry (~a · ~d seeds x ~d turns) ===~%" player-culture (length seeds) max-turns)
    (dolist (r runs)
      (format t "  seed=~8d | T=~3d (~10a) | Cities=~2d/~2d | Techs=~2d Arch=~d Relics=~d | Battles=~2d (1st T~a) | Rumors=~2d Revolts=~d Cuts=~2d | ~,2f ms/T~%"
              (getf r :seed) (getf r :turn) (or (getf r :victory) :ongoing)
              (getf r :player-cities) (getf r :total-cities)
              (getf r :techs) (getf r :archives) (getf r :relics)
              (getf r :battles) (or (getf r :first-clash-turn) "-")
              (getf r :rumors) (getf r :revolts) (getf r :supply-cuts)
              (getf r :ms-per-turn)))
    runs))

(defun run-culture-matrix (&key (count 10) (max-turns 160))
  "Run COUNT deterministic seeds for each of the 4 Cultural Heritages and print a comparative matrix."
  (let ((t0 (get-internal-real-time))
        (tot-turns 0) (tot-battles 0) (rows nil))
    (format t "~&=== DEFREIGN 4-Culture Matrix (~d seeds x 4 cultures, max ~d turns) ===~%" count max-turns)
    (dolist (cul '(:river-bureaucrats :steppe-horselords :mountain-smiths :marsh-starseers))
      (let ((m 0) (h 0) (a 0) (sc 0) (df 0) (tsum 0) (bsum 0) (osum 0))
        (dotimes (i count)
          (let* ((seed (+ 7000 (* i 37)))
                 (res (run-bot-campaign :seed seed :player-culture cul :max-turns max-turns)))
            (incf tsum (getf res :turn))
            (incf bsum (getf res :battles))
            (incf osum (or (getf res :oaths) 0))
            (incf tot-turns (getf res :turn))
            (incf tot-battles (getf res :battles))
            (case (getf res :victory)
              (:mandate (incf m))
              (:hegemony (incf h))
              (:ascendancy (incf a))
              (:score (incf sc))
              (t (incf df)))))
        (let ((win-pct (floor (* 100 (+ m h a sc)) (max 1 count)))
              (avg-t (/ (float tsum 1.0) (float (max 1 count) 1.0))))
          (format t "  ~18a | Win=~3d% (~2dM ~2dH ~2dA ~2dS ~2dD) | AvgT=~5,1f | Battles=~5d | Oaths=~3d~%"
                  cul win-pct m h a sc df avg-t bsum osum)
          (push (list :culture cul :win-pct win-pct :mandate m :hegemony h :ascendancy a :score sc :defeat df
                      :avg-turns avg-t :battles bsum :oaths osum)
                rows))))
    (let* ((el (/ (float (- (get-internal-real-time) t0) 1.0d0)
                  (float internal-time-units-per-second 1.0d0)))
           (ms-t (* 1000.0d0 (/ el (max 1 tot-turns)))))
      (format t "  TOTAL: ~d campaigns, ~d turns, ~d battles in ~,2fs (~,2f ms/T)~%"
              (* count 4) tot-turns tot-battles el ms-t))
    (nreverse rows)))

(defun run-engine-benchmark (&key (w 800) (h 450))
  "Measure active 3D Overland & Battle ms/frame + B/frame, Instant Battle speed, and WeGo sim ms/turn."
  (let* ((camp (s:make-campaign* :seed 20261224 :player-culture :river-bureaucrats))
         (pid (s:house-id (s:player-house camp)))
         (st (find :settler (s:house-armies camp pid) :key #'s:army-kind))
         (cap (and st (s:found-city camp (s:army-id st))))
         (cq (if cap (s:city-q cap) 20))
         (cr (if cap (s:city-r cap) 14))
         (gsurf (r:make-surface* w h :gpu-mode-p t))
         (bat (b:make-battle* :seed 909 :arena :siege :season :autumn
                              :att-squads '(:bastion-pike :fire-lancer :dragoon :bombard :arch-diviner)
                              :def-squads '(:bastion-pike :fire-lancer :dragoon :arch-diviner))))
    (dotimes (i 12) (b:step-battle bat))
    ;; Warmup
    (sc:render-overland-3d gsurf camp cq cr :anim-phase 0.5f0)
    (sc:render-battle-3d gsurf bat 0.5f0)
    (let* ((t0 (get-internal-real-time))
           (b0 (sb-ext:get-bytes-consed))
           (ov-n 12))
      (dotimes (i ov-n)
        (sc:render-overland-3d gsurf camp cq cr :anim-phase (+ 0.5f0 (* 0.05f0 i))))
      (let* ((ov-b (floor (- (sb-ext:get-bytes-consed) b0) ov-n))
             (ov-ms (/ (* 1000.0d0 (/ (- (get-internal-real-time) t0)
                                      (float internal-time-units-per-second 1.0d0))) ov-n))
             (t1 (get-internal-real-time))
             (b1 (sb-ext:get-bytes-consed))
             (bt-n 20))
        (dotimes (i bt-n)
          (sc:render-battle-3d gsurf bat (+ 0.5f0 (* 0.05f0 i))))
        (let* ((bt-b (floor (- (sb-ext:get-bytes-consed) b1) bt-n))
               (bt-ms (/ (* 1000.0d0 (/ (- (get-internal-real-time) t1)
                                        (float internal-time-units-per-second 1.0d0))) bt-n))
               (t2 (get-internal-real-time))
               (nb 40))
          (dotimes (i nb)
            (let ((sb (b:make-battle* :seed (+ 100 i) :arena :field
                                      :att-squads '(:bastion-pike :fire-lancer :dragoon :bombard)
                                      :def-squads '(:bastion-pike :fire-lancer :dragoon))))
              (b:resolve-battle-instant sb)))
          (let* ((sim-b-ms (/ (* 1000.0d0 (/ (- (get-internal-real-time) t2)
                                             (float internal-time-units-per-second 1.0d0))) nb))
                 (rep (run-bot-campaign :seed 20261224 :max-turns 40))
                 (sim-t-ms (getf rep :ms-per-turn)))
            (format t "~&=== DEFREIGN Engine Telemetry (~dx~d GPU Collector + Headless Sim) ===~%" w h)
            (format t "  Overland 3D : ~6,2f ms/frame | ~6d B/frame (~d tris)~%" ov-ms ov-b (r:surface-tri-count gsurf))
            (format t "  Battle 3D   : ~6,2f ms/frame | ~6d B/frame~%" bt-ms bt-b)
            (format t "  Auto-Battle : ~6,2f ms/battle (Instant Skip, Era IV)~%" sim-b-ms)
            (format t "  WeGo Sim    : ~6,2f ms/turn   (40-turn full continent)~%" sim-t-ms)
            (list :overland-ms ov-ms :overland-bytes ov-b
                  :battle-ms bt-ms :battle-bytes bt-b
                  :skip-battle-ms sim-b-ms :sim-turn-ms sim-t-ms)))))))

(defun surface-pixel-checksum (surf)
  "Compute a fast deterministic 32-bit FNV-style checksum over SURF's pixel buffer."
  (let* ((px (r:surface-pixels surf))
         (n (length px))
         (acc 2166136261))
    (declare (type (simple-array (unsigned-byte 32) (*)) px)
             (type (unsigned-byte 32) acc))
    (loop for i from 0 below n by 7 do
      (setf acc (logand #xffffffff (* (logxor acc (aref px i)) 16777619))))
    acc))

(defun run-visual-regression-gate ()
  "Automated 3D visual & zero-GC regression gate across all 4 seasons, 6 tactical lenses,
   4 Era IV battle arenas, and 4 cultural 3D officer busts (with Sworn Oath & Relic regalia)."
  (let* ((camp (s:make-campaign* :seed 20261224 :player-culture :river-bureaucrats))
         (ph (s:player-house camp))
         (pid (s:house-id ph))
         (st (find :settler (s:house-armies camp pid) :key #'s:army-kind))
         (cap (s:found-city camp (s:army-id st)))
         (ban (find :banner (s:house-armies camp pid) :key #'s:army-kind))
         (rh (find-if-not #'s:house-player-p (s:camp-houses camp)))
         (cq (s:city-q cap)) (cr (s:city-r cap))
         (gsurf (r:make-surface* 800 450 :gpu-mode-p t))
         (bsurf (r:make-surface* 112 124 :snap-p t))
         (ok t)
         (max-bytes 0)
         (bust-hashes nil))
    (setf (s:city-pop cap) 9 (s:city-wall-level cap) 3 (s:city-port-p cap) t
          (s:army-squads ban) '(:bombard :trebuchet :dragoon :siege-ram))
    (when (and (s:army-general-id ban) (s:army-lt1-id ban))
      (s:forge-sworn-oath camp (s:army-general-id ban) (s:army-lt1-id ban)))
    (when rh (s:set-treaty camp pid (s:house-id rh) :trade))
    ;; Warmup all 4 seasons & 6 lenses
    (sc:render-overland-3d gsurf camp cq cr :lens :clean :anim-phase 0.5f0)
    ;; 1. Verify all 4 seasons + 6 tactical lenses at 0 B/frame & healthy triangle budgets
    (dolist (season '(:spring :summer :autumn :winter))
      (setf (s:camp-season camp) season)
      (dolist (lens '(:clean :supply :loyalty :yields :diplomacy :fog))
        (sc:render-overland-3d gsurf camp cq cr :lens lens :anim-phase 0.75f0)
        (let ((b0 (sb-ext:get-bytes-consed)))
          (sc:render-overland-3d gsurf camp cq cr :lens lens :anim-phase 1.25f0)
          (let ((bc (- (sb-ext:get-bytes-consed) b0))
                (tc (r:surface-tri-count gsurf)))
            (when (> bc max-bytes) (setf max-bytes bc))
            (unless (and (zerop bc) (> tc 300) (< tc 14000))
              (setf ok nil))))))
    ;; 2. Verify all 4 Era IV Battle Arenas at 0 B/frame
    (dolist (arena '(:field :ford :siege :water))
      (let ((bat (b:make-battle* :seed 707 :arena arena :season :autumn :omen :blood-eclipse
                                 :att-squads '(:bastion-pike :fire-lancer :dragoon :bombard :arch-diviner)
                                 :def-squads '(:bastion-pike :fire-lancer :dragoon :bombard)
                                 :att-ritual :wind-fire)))
        (dotimes (i 18) (b:step-battle bat))
        (sc:render-battle-3d gsurf bat 0.5f0)
        (let ((b0 (sb-ext:get-bytes-consed)))
          (sc:render-battle-3d gsurf bat 1.0f0)
          (let ((bc (- (sb-ext:get-bytes-consed) b0))
                (tc (r:surface-tri-count gsurf)))
            (when (> bc max-bytes) (setf max-bytes bc))
            (unless (and (zerop bc) (> tc 150) (< tc 14000))
              (setf ok nil))))))
    ;; 3. Verify all 4 Cultural 3D Officer Busts produce 4 distinct non-empty portraits
    (let ((off (first (s:house-officers camp pid))))
      (setf (s:officer-relic off) (d:relic-id (first d:*relics*)))
      (dolist (cid '(:river-bureaucrats :steppe-horselords :mountain-smiths :marsh-starseers))
        (sc:render-officer-bust-3d bsurf off :yaw 0.25f0 :culture-id cid)
        (pushnew (surface-pixel-checksum bsurf) bust-hashes)))
    (unless (= (length bust-hashes) 4)
      (setf ok nil))
    (list :ok ok :max-bytes max-bytes :distinct-busts (length bust-hashes))))
