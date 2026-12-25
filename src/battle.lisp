;;;; Deterministic prep-only real-time auto-battler engine for DEFREIGN.
;;;; Zero mid-battle micro; Watching live and Instant Skip run the exact same
;;;; STEP-BATTLE loop for bit-identical outcomes.
(defpackage :defreign.battle
  (:use :cl)
  (:local-nicknames (:d :defreign.data))
  (:export
   :bsquad :bsquad-side :bsquad-unit-id :bsquad-arm :bsquad-era :bsquad-x :bsquad-y
   :bsquad-hp :bsquad-max-hp :bsquad-atk :bsquad-def :bsquad-range :bsquad-speed :bsquad-cd :bsquad-hit-flash
   :bproj :bproj-side :bproj-x :bproj-y :bproj-vx :bproj-vy :bproj-life :bproj-max-life :bproj-fire-p :bproj-powder-p
   :battle :make-battle* :battle-seed :battle-arena :battle-terrain :battle-season :battle-omen :battle-tick
   :battle-att-formation :battle-def-formation :battle-att-ritual :battle-def-ritual
   :battle-att-morale :battle-def-morale :battle-gate-hp :battle-gate-max-hp
   :battle-att-ritual-fired :battle-def-ritual-fired :battle-att-ritual-timer :battle-def-ritual-timer
   :battle-squads :battle-projectiles
   :battle-att-gen-name :battle-def-gen-name :battle-att-val :battle-def-val
   :battle-duel-state :battle-duel-timer :battle-duel-winner :battle-duel-x :battle-duel-y
   :battle-duel-att-hp :battle-duel-def-hp :battle-breach-flash
   :battle-log :battle-done-p :battle-winner :battle-captured-p :battle-looted-relic-p
   :battle-att-name :battle-def-name :battle-att-color :battle-def-color
   :set-battle-formation :step-battle :resolve-battle-instant :battle-surviving-squads))
(in-package :defreign.battle)

(defstruct bsquad
  (side :att :type keyword)          ; :att or :def
  (unit-id :bronze-spear :type keyword)
  (arm :infantry :type keyword)
  (era 1 :type fixnum)
  (x 0f0 :type single-float)
  (y 0f0 :type single-float)
  (hp 100f0 :type single-float)
  (max-hp 100f0 :type single-float)
  (atk 16f0 :type single-float)
  (def 16f0 :type single-float)
  (range 1f0 :type single-float)
  (speed 1f0 :type single-float)
  (cd 0 :type fixnum)
  (hit-flash 0 :type fixnum))

(defstruct bproj
  (side :att :type keyword)
  (x 0f0 :type single-float)
  (y 0f0 :type single-float)
  (vx 0f0 :type single-float)
  (vy 0f0 :type single-float)
  (life 40 :type fixnum)
  (max-life 40 :type fixnum)
  (fire-p nil :type boolean)
  (powder-p nil :type boolean))

(defstruct battle
  (seed 1 :type (unsigned-byte 32))
  (rng nil)
  (arena :ford :type keyword)        ; :ford :siege :water :field
  (terrain :plain :type keyword)     ; :plain :forest :hill :river :sea
  (season :autumn :type keyword)
  (omen :clear-heavens :type keyword)
  (tick 0 :type fixnum)
  (att-name "1st Banner" :type string)
  (def-name "Rival Host" :type string)
  (att-gen-name "Lin Zhao" :type string)
  (def-gen-name "Rival General" :type string)
  (att-color '(200 68 50))
  (def-color '(65 102 162))
  (att-formation :crane-wing :type keyword)
  (def-formation :iron-wedge :type keyword)
  (att-fdef nil)
  (def-fdef nil)
  (att-ritual :wind-fire)
  (def-ritual nil)
  (att-cmd 70 :type fixnum)
  (def-cmd 70 :type fixnum)
  (att-val 70 :type fixnum)
  (def-val 70 :type fixnum)
  (att-gui 60 :type fixnum)
  (def-gui 60 :type fixnum)
  (att-morale 100f0 :type single-float)
  (def-morale 100f0 :type single-float)
  (att-init-hp 1f0 :type single-float)
  (def-init-hp 1f0 :type single-float)
  (gate-hp 0f0 :type single-float)
  (gate-max-hp 0f0 :type single-float)
  (att-ritual-fired nil :type boolean)
  (def-ritual-fired nil :type boolean)
  (att-ritual-timer 0 :type fixnum)
  (def-ritual-timer 0 :type fixnum)
  (att-ritual-shock 0f0 :type single-float)
  (def-ritual-shock 0f0 :type single-float)
  ;; Mid-Battle 1v1 Officer Duel & Siege Gate Breach FX
  (duel-state nil)                   ; nil, :active, or :done
  (duel-timer 0 :type fixnum)
  (duel-winner nil)                  ; :attacker or :defender
  (duel-x 0f0 :type single-float)
  (duel-y 0f0 :type single-float)
  (duel-att-hp 100f0 :type single-float)
  (duel-def-hp 100f0 :type single-float)
  (breach-flash 0 :type fixnum)
  (squads nil :type list)
  (projectiles nil :type list)
  (log nil :type list)
  (done-p nil :type boolean)
  (winner nil)
  (captured-p nil :type boolean)
  (looted-relic-p nil :type boolean))

(defun deploy-side (side unit-ids formation-id cmd val &key (hp-mult 1f0) (atk-mult 1f0) (season :autumn) (omen :clear-heavens))
  (let* ((fdef (d:find-formation formation-id))
         (slots (d:formation-slots fdef))
         (sign (if (eq side :att) 1f0 -1f0))
         (omen-atk (if (member omen '(:amber-comet :blood-eclipse)) 1.06f0 1.0f0))
         (omen-hp  (if (eq omen :jade-rain) 1.06f0 1.0f0))
         (frost-p  (or (eq season :winter) (eq omen :early-frost)))
         (range-m  (cond ((eq omen :pale-aurora) 1.10f0)
                         (frost-p 0.88f0)
                         (t 1.0f0)))
         (stat-atk (* (+ 0.75f0 (* 0.004f0 (float val 1f0))) (float atk-mult 1f0) omen-atk))
         (stat-hp  (* (+ 0.80f0 (* 0.0035f0 (float cmd 1f0))) (float hp-mult 1f0) omen-hp)))
    (loop for uid in unit-ids
          for idx from 0 below (length slots)
          for udef = (or (d:find-unit uid) (first d:*unit-defs*))
          for (sx . sy) = (nth idx slots)
          collect (let* ((arm (d:unit-arm udef))
                         (inf-frost (if (and frost-p (eq arm :infantry)) 1.06f0 1.0f0))
                         (hp (* (float (d:unit-hp udef) 1f0) stat-hp inf-frost))
                         (base-rng (* 45f0 (float (d:unit-range udef) 1f0))))
                    (make-bsquad
                     :side side
                     :unit-id (d:unit-id udef)
                     :arm arm
                     :era (d:unit-era udef)
                     :x (* sign (float sx 1f0))
                     :y (float sy 1f0)
                     :hp hp :max-hp hp
                     :atk (* (float (d:unit-atk udef) 1f0) stat-atk)
                     :def (float (d:unit-def udef) 1f0)
                     :range (if (member arm '(:ranged :siege :ritualist)) (* base-rng range-m) base-rng)
                     :speed (* 0.9f0 (float (d:unit-speed udef) 1f0))
                     :cd (mod (* idx 7) 18))))))

(defun make-battle* (&key (seed 1) (arena :ford) (terrain :plain) (season :autumn) (omen :clear-heavens)
                          (att-name "1st Banner") (def-name "Rival Force")
                          (att-gen-name "Lin Zhao") (def-gen-name "Wei Chong")
                          (att-color '(200 68 50)) (def-color '(65 102 162))
                          (att-formation :crane-wing) (def-formation :iron-wedge)
                          (att-squads '(:bronze-spear :bronze-spear :composite-bow :bronze-chariot :war-drummer))
                          (def-squads '(:bronze-spear :bronze-chariot :bronze-chariot :composite-bow))
                          (att-cmd 75) (def-cmd 70) (att-val 75) (def-val 70) (att-gui 65) (def-gui 60)
                          (att-supply 100) (def-supply 100)
                          (att-ritual :wind-fire) (def-ritual nil)
                          (att-hp-mult 1f0) (def-hp-mult 1f0)
                          (att-atk-mult 1f0) (def-atk-mult 1f0)
                          (att-ritual-shock 0f0) (def-ritual-shock 0f0)
                          (gate-hp-mult 1f0)
                          (wall-level 0))
  (let* ((omen-shock (if (member omen '(:amber-comet :blood-eclipse)) 6f0 0f0))
         ;; Overland Tactical Geography in :field battles (Forest Cover +15% Def HP, High Ground +12% Def ATK)!
         (terr-def-hp (if (and (eq arena :field) (eq terrain :forest)) 1.15f0 1.0f0))
         (terr-def-atk (if (and (eq arena :field) (eq terrain :hill)) 1.12f0 1.0f0))
         (asq (deploy-side :att att-squads att-formation att-cmd att-val
                           :hp-mult att-hp-mult :atk-mult att-atk-mult :season season :omen omen))
         (dsq (deploy-side :def def-squads def-formation def-cmd def-val
                           :hp-mult (* (float def-hp-mult 1f0) terr-def-hp)
                           :atk-mult (* (float def-atk-mult 1f0) terr-def-atk)
                           :season season :omen omen))
         (all (append asq dsq))
         (a-hp (max 1f0 (loop for s in asq sum (bsquad-max-hp s))))
         (d-hp (max 1f0 (loop for s in dsq sum (bsquad-max-hp s))))
         (gate (if (eq arena :siege) (* 160f0 (float (max 1 wall-level) 1f0) (float gate-hp-mult 1f0)) 0f0))
         (a-mor (cond ((<= att-supply 0) 64f0) ((< att-supply 80) 84f0) (t 100f0)))
         (d-mor (cond ((<= def-supply 0) 64f0) ((< def-supply 80) 84f0) (t 100f0))))
    (make-battle
     :seed seed :rng (d:make-rng* seed) :arena arena :terrain terrain :season season :omen omen
     :att-name att-name :def-name def-name
     :att-gen-name att-gen-name :def-gen-name def-gen-name
     :att-color att-color :def-color def-color
     :att-formation att-formation :def-formation def-formation
     :att-fdef (d:find-formation att-formation) :def-fdef (d:find-formation def-formation)
     :att-ritual att-ritual :def-ritual def-ritual
     :att-ritual-shock (+ (float att-ritual-shock 1f0) omen-shock)
     :def-ritual-shock (+ (float def-ritual-shock 1f0) omen-shock)
     :att-cmd att-cmd :def-cmd def-cmd :att-val att-val :def-val def-val :att-gui att-gui :def-gui def-gui
     :att-morale a-mor :def-morale d-mor :att-init-hp a-hp :def-init-hp d-hp
     :gate-hp gate :gate-max-hp gate
     :squads all
     :log (list (format nil "~a (~a) engages ~a (~a) at ~a."
                        att-name (d:formation-name (d:find-formation att-formation))
                        def-name (d:formation-name (d:find-formation def-formation))
                        (string-downcase (symbol-name arena)))))))

(declaim (inline arm-counter-mult))
(defun arm-counter-mult (att-arm def-arm)
  (declare (optimize (speed 3) (safety 1)))
  (cond
    ((and (eq att-arm :infantry) (eq def-arm :cavalry)) 1.28f0)
    ((and (eq att-arm :cavalry)  (eq def-arm :ranged))  1.32f0)
    ((and (eq att-arm :ranged)   (eq def-arm :infantry)) 1.18f0)
    ((and (eq att-arm :siege)    (eq def-arm :infantry)) 1.22f0)
    (t 1.0f0)))

(defun nearest-enemy (u squads)
  (declare (optimize (speed 3) (safety 1)))
  (let ((best nil)
        (best-d2 1f18)
        (uside (bsquad-side u))
        (ux (bsquad-x u))
        (uy (bsquad-y u)))
    (declare (type single-float best-d2 ux uy))
    (dolist (o squads best)
      (when (and (not (eq (bsquad-side o) uside)) (> (bsquad-hp o) 0f0))
        (let* ((dx (- (bsquad-x o) ux))
               (dy (- (bsquad-y o) uy))
               (d2 (+ (* dx dx) (* dy dy))))
          (declare (type single-float dx dy d2))
          (when (< d2 best-d2) (setf best-d2 d2 best o)))))))

(defun trigger-ritual (b side ritual)
  (let ((rdef (d:find-ritual ritual))
        (shock (if (eq side :att) (battle-att-ritual-shock b) (battle-def-ritual-shock b))))
    (if (eq side :att)
        (setf (battle-att-ritual-fired b) t (battle-att-ritual-timer b) 75)
        (setf (battle-def-ritual-fired b) t (battle-def-ritual-timer b) 75))
    (push (format nil "~a channels ~a!" (if (eq side :att) (battle-att-name b) (battle-def-name b))
                  (d:ritual-name rdef))
          (battle-log b))
    (when (plusp shock)
      (if (eq side :att)
          (decf (battle-def-morale b) shock)
          (decf (battle-att-morale b) shock)))
    (case ritual
      (:wind-fire
       (if (eq side :att)
           (decf (battle-def-morale b) 16f0)
           (decf (battle-att-morale b) 16f0)))
      (:soothe-panic
       (if (eq side :att)
           (setf (battle-att-morale b) (min 100f0 (+ (battle-att-morale b) 20f0)))
           (setf (battle-def-morale b) (min 100f0 (+ (battle-def-morale b) 20f0))))))))

(defun set-battle-formation (b side form-id)
  "Switch SIDE (:att or :def) formation before battle starts, refreshing cached fdef & squad slot positions."
  (let* ((fdef (d:find-formation form-id))
         (slots (d:formation-slots fdef))
         (sign (if (eq side :att) 1f0 -1f0))
         (idx 0))
    (if (eq side :att)
        (setf (battle-att-formation b) form-id (battle-att-fdef b) fdef)
        (setf (battle-def-formation b) form-id (battle-def-fdef b) fdef))
    (dolist (u (battle-squads b))
      (when (eq (bsquad-side u) side)
        (let ((sl (nth (mod idx (length slots)) slots)))
          (setf (bsquad-x u) (* sign (float (car sl) 1f0))
                (bsquad-y u) (float (cdr sl) 1f0)))
        (incf idx)))
    b))

(defun step-battle (b &key (spawn-vfx-p t))
  "Advance the auto-battler by 1 deterministic tick.
When SPAWN-VFX-P is NIL (used by headless RESOLVE-BATTLE-INSTANT), cosmetic
projectile structs are skipped with 100% bit-identical RNG/HP/morale/outcome."
  (when (battle-done-p b) (return-from step-battle b))
  (incf (battle-tick b))
  (when (plusp (battle-att-ritual-timer b)) (decf (battle-att-ritual-timer b)))
  (when (plusp (battle-def-ritual-timer b)) (decf (battle-def-ritual-timer b)))
  (when (plusp (battle-breach-flash b)) (decf (battle-breach-flash b)))

  ;; Mid-Battle 1v1 Officer Duel Trigger & Resolution (100% Deterministic for Watch == Skip!)
  (when (and (null (battle-duel-state b))
             (>= (battle-tick b) 34) (<= (battle-tick b) 80)
             (or (not (eq (battle-arena b) :siege)) (<= (battle-gate-hp b) 0f0)))
    (let ((att-v (find-if (lambda (u) (and (eq (bsquad-side u) :att) (> (bsquad-hp u) 0f0))) (battle-squads b)))
          (def-v (find-if (lambda (u) (and (eq (bsquad-side u) :def) (> (bsquad-hp u) 0f0))) (battle-squads b))))
      (when (and att-v def-v
                 (< (abs (- (bsquad-x att-v) (bsquad-x def-v))) 135f0)
                 (d:rng-chance (battle-rng b) (min 65 (+ 18 (floor (+ (battle-att-val b) (battle-def-val b)) 6)))))
        (setf (battle-duel-state b) :active
              (battle-duel-timer b) 42
              (battle-duel-x b) (* 0.5f0 (+ (bsquad-x att-v) (bsquad-x def-v)))
              (battle-duel-y b) (* 0.5f0 (+ (bsquad-y att-v) (bsquad-y def-v)))
              (battle-duel-att-hp b) 100f0
              (battle-duel-def-hp b) 100f0)
        (push (format nil "OFFICER DUEL! ~a (VAL ~d) challenges ~a (VAL ~d)!"
                      (battle-att-gen-name b) (battle-att-val b)
                      (battle-def-gen-name b) (battle-def-val b))
              (battle-log b)))))

  (when (eq (battle-duel-state b) :active)
    (decf (battle-duel-timer b))
    ;; Deterministic Valor-driven blade strikes every 4 ticks
    (when (zerop (mod (battle-duel-timer b) 4))
      (let ((admg (+ 4f0 (* 0.08f0 (float (battle-att-val b) 1f0)) (float (d:rng-range (battle-rng b) 0 6) 1f0)))
            (ddmg (+ 4f0 (* 0.08f0 (float (battle-def-val b) 1f0)) (float (d:rng-range (battle-rng b) 0 6) 1f0))))
        (setf (battle-duel-def-hp b) (max 0f0 (- (battle-duel-def-hp b) admg))
              (battle-duel-att-hp b) (max 0f0 (- (battle-duel-att-hp b) ddmg)))))
    (when (or (<= (battle-duel-timer b) 0)
              (<= (battle-duel-att-hp b) 0f0)
              (<= (battle-duel-def-hp b) 0f0))
      (let ((att-won (>= (battle-duel-att-hp b) (battle-duel-def-hp b))))
        (setf (battle-duel-state b) :done
              (battle-duel-timer b) 0
              (battle-duel-winner b) (if att-won :attacker :defender))
        (if att-won
            (progn
              (setf (battle-att-morale b) (min 100f0 (+ (battle-att-morale b) 14f0)))
              (decf (battle-def-morale b) 18f0)
              (push (format nil "DUEL VICTORY! ~a bests ~a! Rival morale shatters (-18%)!"
                            (battle-att-gen-name b) (battle-def-gen-name b))
                    (battle-log b)))
            (progn
              (setf (battle-def-morale b) (min 100f0 (+ (battle-def-morale b) 14f0)))
              (decf (battle-att-morale b) 18f0)
              (push (format nil "DUEL DEFEAT! ~a bests ~a! Vanguard morale reels (-18%)!"
                            (battle-def-gen-name b) (battle-att-gen-name b))
                    (battle-log b)))))))
  (let* ((fa (or (battle-att-fdef b) (setf (battle-att-fdef b) (d:find-formation (battle-att-formation b)))))
         (fd (or (battle-def-fdef b) (setf (battle-def-fdef b) (d:find-formation (battle-def-formation b)))))
         (att-ctr (if (eq (d:formation-counters fa) (d:formation-id fd)) 1.18f0 1.0f0))
         (def-ctr (if (eq (d:formation-counters fd) (d:formation-id fa)) 1.18f0 1.0f0))
         (ford-p (member (battle-arena b) '(:ford :water)))
         (att-fog (and (battle-def-ritual-fired b) (eq (battle-def-ritual b) :battle-fog)))
         (def-fog (and (battle-att-ritual-fired b) (eq (battle-att-ritual b) :battle-fog)))
         (att-ice (and (battle-def-ritual-fired b) (eq (battle-def-ritual b) :freeze-ford)))
         (def-ice (and (battle-att-ritual-fired b) (eq (battle-att-ritual b) :freeze-ford))))
    ;; Auto-trigger prepared Battle Rituals around tick 68 or morale drop
    (when (and (battle-att-ritual b) (not (battle-att-ritual-fired b))
               (or (>= (battle-tick b) 68) (< (battle-att-morale b) 76f0)))
      (trigger-ritual b :att (battle-att-ritual b)))
    (when (and (battle-def-ritual b) (not (battle-def-ritual-fired b))
               (or (>= (battle-tick b) 74) (< (battle-def-morale b) 76f0)))
      (trigger-ritual b :def (battle-def-ritual b)))

    ;; Step each live squad
    (dolist (u (battle-squads b))
      (when (plusp (bsquad-hit-flash u)) (decf (bsquad-hit-flash u)))
      (when (> (bsquad-hp u) 0f0)
        (when (plusp (bsquad-cd u)) (decf (bsquad-cd u)))
        (let* ((is-att (eq (bsquad-side u) :att))
               (f-own (if is-att fa fd))
               (f-foe (if is-att fd fa))
               (ctr   (if is-att att-ctr def-ctr))
               (tgt   (nearest-enemy u (battle-squads b))))
          (when tgt
            (let* ((dx (- (bsquad-x tgt) (bsquad-x u)))
                   (dy (- (bsquad-y tgt) (bsquad-y u)))
                   (dist (max 1f0 (sqrt (+ (* dx dx) (* dy dy)))))
                   (reach (max 32f0 (bsquad-range u)))
                   (siege-gate (and (eq (battle-arena b) :siege) is-att (> (battle-gate-hp b) 0f0)
                                    (member (bsquad-arm u) '(:infantry :cavalry :siege)))))
              (cond
                ;; Attacking an intact city gate first (Bombards & Trebuchets bombard from standoff range!)
                ((and siege-gate
                      (< (bsquad-x u) (if (member (bsquad-unit-id u) '(:bombard :trebuchet)) -120f0 18f0)))
                 (incf (bsquad-x u) (* 1.9f0 (bsquad-speed u)))
                 (incf (bsquad-y u) (* (- 0f0 (bsquad-y u)) 0.025f0)))
                ((and siege-gate
                      (>= (bsquad-x u) (if (member (bsquad-unit-id u) '(:bombard :trebuchet)) -120f0 18f0)))
                 (when (zerop (bsquad-cd u))
                   (setf (bsquad-cd u) 14)
                   (let* ((powder-p (eq (bsquad-unit-id u) :bombard))
                          (dmg (* (bsquad-atk u) (if (eq (bsquad-arm u) :siege) 2.4f0 0.85f0))))
                     (when (and spawn-vfx-p (member (bsquad-unit-id u) '(:bombard :trebuchet)))
                       (let* ((gx (- 42f0 (bsquad-x u))) (gy (- 0f0 (bsquad-y u)))
                              (gd (max 1f0 (sqrt (+ (* gx gx) (* gy gy)))))
                              (lf (max 8 (min 36 (round gd 9.5f0)))))
                         (push (make-bproj :side (bsquad-side u) :x (bsquad-x u) :y (bsquad-y u)
                                           :vx (* (/ gx gd) 9.5f0) :vy (* (/ gy gd) 9.5f0)
                                           :life lf :max-life lf
                                           :fire-p t :powder-p powder-p)
                               (battle-projectiles b))))
                     (decf (battle-gate-hp b) dmg)
                     (when (<= (battle-gate-hp b) 0f0)
                       (setf (battle-gate-hp b) 0f0 (battle-breach-flash b) 28)
                       (push "The city gatehouse shatters! Defenders reel!" (battle-log b))
                       (decf (battle-def-morale b) 15f0)))))
                ;; Defenders hold behind intact gate during siege
                ((and (eq (battle-arena b) :siege) (not is-att) (> (battle-gate-hp b) 0f0)
                      (not (member (bsquad-arm u) '(:ranged :siege :ritualist))))
                 nil)
                ;; Move into range
                ((> dist reach)
                 (let ((spd (if (and (eq (bsquad-arm u) :ritualist) (> dist 180f0))
                                (* 0.45f0 (bsquad-speed u))
                                (* 1.6f0 (bsquad-speed u)))))
                   (incf (bsquad-x u) (* (/ dx dist) spd))
                   (incf (bsquad-y u) (* (/ dy dist) spd))))
                ;; In range: attack!
                ((zerop (bsquad-cd u))
                 (setf (bsquad-cd u) (if (eq (bsquad-arm u) :ranged) 20 15))
                 (let* ((arm-m (arm-counter-mult (bsquad-arm u) (bsquad-arm tgt)))
                        (fog-m (if (and (eq (bsquad-arm u) :ranged) (if is-att att-fog def-fog)) 0.65f0 1.0f0))
                        (ice-m (if (and (eq (bsquad-arm u) :cavalry) (if is-att att-ice def-ice)) 0.75f0 1.0f0))
                        (brg-m (if ford-p (d:formation-bridge f-own) 1.0f0))
                        (fire-p (and (eq (bsquad-arm u) :ranged)
                                     (if is-att (and (battle-att-ritual-fired b) (eq (battle-att-ritual b) :wind-fire))
                                                (and (battle-def-ritual-fired b) (eq (battle-def-ritual b) :wind-fire)))))
                        (fire-m (if fire-p 1.38f0 1.0f0))
                        (raw (* (bsquad-atk u) (d:formation-atk f-own) ctr arm-m fog-m ice-m brg-m fire-m))
                        (mit (* (bsquad-def tgt) (d:formation-def-mult f-foe) 0.45f0))
                        (dmg (max 3.5f0 (- raw mit))))
                   (decf (bsquad-hp tgt) dmg)
                   (setf (bsquad-hit-flash tgt) 5)
                   (when (and spawn-vfx-p
                              (or (member (bsquad-arm u) '(:ranged :siege :ritualist))
                                  (eq (bsquad-unit-id u) :dragoon)))
                     (let ((lf (max 8 (min 40 (round dist 8.5f0))))
                           (powder-p (not (null (member (bsquad-unit-id u) '(:fire-lancer :bombard :dragoon))))))
                       (push (make-bproj :side (bsquad-side u) :x (bsquad-x u) :y (bsquad-y u)
                                         :vx (* (/ dx dist) 8.5f0) :vy (* (/ dy dist) 8.5f0)
                                         :life lf :max-life lf
                                         :fire-p (not (null (or fire-p powder-p (eq (bsquad-arm u) :siege))))
                                         :powder-p powder-p)
                             (battle-projectiles b))))))))))))

    ;; Step projectiles in-place (zero list consing per tick; skipped in headless instant mode)
    (when (and spawn-vfx-p (battle-projectiles b))
      (let ((prev nil) (cur (battle-projectiles b)))
        (loop while cur do
          (let ((p (car cur))
                (nxt (cdr cur)))
            (incf (bproj-x p) (bproj-vx p))
            (incf (bproj-y p) (bproj-vy p))
            (decf (bproj-life p))
            (if (plusp (bproj-life p))
                (setf prev cur)
                (if prev
                    (setf (cdr prev) nxt)
                    (setf (battle-projectiles b) nxt)))
            (setf cur nxt)))))

    ;; Update morale from surviving squad HP
    (let ((a-cur 0f0) (d-cur 0f0))
      (dolist (u (battle-squads b))
        (when (> (bsquad-hp u) 0f0)
          (if (eq (bsquad-side u) :att) (incf a-cur (bsquad-hp u)) (incf d-cur (bsquad-hp u)))))
      (setf (battle-att-morale b) (min (battle-att-morale b) (max 0f0 (* 100f0 (/ a-cur (battle-att-init-hp b)))))
            (battle-def-morale b) (min (battle-def-morale b) (max 0f0 (* 100f0 (/ d-cur (battle-def-init-hp b))))))
      ;; Check victory/rout
      (when (or (<= a-cur 0f0) (<= d-cur 0f0)
                (<= (battle-att-morale b) 12f0) (<= (battle-def-morale b) 12f0)
                (>= (battle-tick b) 320))
        (setf (battle-done-p b) t
              (battle-winner b) (if (>= (battle-att-morale b) (battle-def-morale b)) :attacker :defender))
        (let* ((win-gui (if (eq (battle-winner b) :attacker) (battle-att-gui b) (battle-def-gui b)))
               (duel-bonus (if (eq (battle-duel-winner b) (battle-winner b)) 22 0))
               (cap-chance (min 85 (+ 28 (floor win-gui 3) duel-bonus))))
          (setf (battle-captured-p b) (d:rng-chance (battle-rng b) cap-chance)
                (battle-looted-relic-p b) (and (battle-captured-p b) (d:rng-chance (battle-rng b) 50))))
        (push (format nil "~a wins! (Morale ~d% vs ~d%)"
                      (if (eq (battle-winner b) :attacker) (battle-att-name b) (battle-def-name b))
                      (round (battle-att-morale b)) (round (battle-def-morale b)))
              (battle-log b)))))
  b)

(defun resolve-battle-instant (b)
  "Run the exact same STEP-BATTLE loop headlessly for bit-identical Skip (zero cosmetic VFX allocs)."
  (loop until (battle-done-p b) do (step-battle b :spawn-vfx-p nil))
  b)

(defun battle-surviving-squads (b side)
  (loop for u in (battle-squads b)
        when (and (eq (bsquad-side u) side) (> (bsquad-hp u) 0f0))
          collect (bsquad-unit-id u)))
