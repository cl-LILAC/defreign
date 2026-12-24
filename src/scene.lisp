;;;; Direction A (Ink, Jade & Lacquer) true-PS1 3D scene builders for DEFREIGN:
;;;;  1. Overland 48x32 hex diorama (extruded hexes, frozen winter rivers, barges,
;;;;     walled cities, monoliths, banner armies, WeGo march arrows, RT lenses)
;;;;  2. Full 3D prep-only Auto-Battler arena (Ford / Siege / Water / Field)
;;;;  3. Procedural low-poly PS1 3D Officer Bust portrait renderer (aging hair/armor!)
(defpackage :defreign.scene
  (:use :cl)
  (:local-nicknames (:d :defreign.data) (:w :defreign.world) (:b :defreign.battle)
                    (:s :defreign.sim) (:r :defreign.raster))
  (:export
   :hex-world-xy :world-xy-to-hex :hex-top-z
   :render-overland-3d
   :render-battle-3d
   :render-officer-bust-3d))
(in-package :defreign.scene)

;;; ==================== 64x64 PROCEDURAL MINERAL & LACQUER TEXTURES ====================
(defun tex-hash (x y) (logand 255 (* (logxor (* x 73) (* y 151) (* (+ x y) 37)) 17)))

(defparameter *tex-plain*
  (r:make-texture (lambda (x y) (+ 114 (ash (tex-hash (ash x -2) (ash y -2)) -3) (if (= (mod (+ x y) 16) 0) -10 0))) :id 0))
(defparameter *tex-wheat*
  (r:make-texture (lambda (x y) (+ 106 (if (zerop (logand y 4)) 28 -14) (ash (tex-hash (ash x -1) (ash y -2)) -4))) :id 1))
(defparameter *tex-stone*
  (r:make-texture (lambda (x y)
                    (let* ((row (ash y -3))
                           (seam-y (zerop (logand y 7)))
                           (seam-x (zerop (logand (+ x (* (logand row 1) 8)) 15))))
                      (if (or seam-y seam-x) 74 (+ 118 (ash (tex-hash (ash x -3) row) -4))))) :id 2))
(defparameter *tex-water*
  (r:make-texture (lambda (x y) (+ 112 (round (* 16 (sin (+ (* x 0.25) (* y 0.12))))) (if (= (logand (+ x (* y 2)) 15) 0) 20 0))) :id 3))
(defparameter *tex-ice*
  (r:make-texture (lambda (x y) (if (or (= (mod (+ x y) 19) 0) (= (mod (- x (* 2 y)) 23) 0)) 178 134)) :id 4))
(defparameter *tex-wood*
  (r:make-texture (lambda (x y) (+ 108 (if (zerop (logand y 3)) -18 10) (ash (tex-hash (ash x -3) (ash y -1)) -5))) :id 5))
(defparameter *tex-cloth*
  (r:make-texture (lambda (x y) (+ 124 (if (or (< x 4) (> x 59) (< y 4) (> y 59)) 22 0) (if (zerop (logand (+ x y) 7)) -8 4))) :id 6))
(defparameter *tex-mist*
  (r:make-texture (lambda (x y)
                    (let* ((dx (- x 31.5)) (dy (- y 31.5)) (dist (sqrt (+ (* dx dx) (* dy dy)))))
                      (if (> dist 28) 0 (round (* 150 (- 1.0 (/ dist 29.0))))))) :id 7))
(defparameter *tex-skin*
  (r:make-texture (lambda (x y) (+ 122 (ash (tex-hash (ash x -2) (ash y -2)) -5))) :id 8))

;;; ==================== HEX WORLD GEOMETRY ====================
(defconstant +hex-rad+ 110f0)

(defun hex-world-xy (q r)
  (let* ((dx (* +hex-rad+ 1.73205f0))
         (dy (* +hex-rad+ 1.50f0))
         (wx (+ (* (float q 1f0) dx) (if (oddp r) (* 0.5f0 dx) 0f0)))
         (wy (* (float r 1f0) dy)))
    (values wx wy)))

(defun world-xy-to-hex (wm wx wy)
  "Map continuous 3D world (WX,WY) to the nearest in-bounds hex (Q,R)."
  (let* ((dx (* +hex-rad+ 1.73205f0))
         (dy (* +hex-rad+ 1.50f0))
         (r0 (max 0 (min (1- (w:wmap-h wm)) (round wy dy))))
         (q0 (max 0 (min (1- (w:wmap-w wm)) (round (- wx (if (oddp r0) (* 0.5f0 dx) 0f0)) dx))))
         (best-q q0) (best-r r0) (best-d 1f18))
    (loop for rr from (max 0 (- r0 1)) to (min (1- (w:wmap-h wm)) (+ r0 1)) do
      (loop for qq from (max 0 (- q0 1)) to (min (1- (w:wmap-w wm)) (+ q0 1)) do
        (multiple-value-bind (hx hy) (hex-world-xy qq rr)
          (let ((d (+ (expt (- wx hx) 2) (expt (- wy hy) 2))))
            (when (< d best-d) (setf best-d d best-q qq best-r rr))))))
    (values best-q best-r)))

(defun hex-top-z (hx)
  (* (float (w:hex-elev hx) 1f0) 44f0))

(defun terrain-rgb (terrain season)
  (case terrain
    (:sea    (if (eq season :winter) (values 118 164 176) (values 60 120 124)))
    (:river  (if (eq season :winter) (values 176 218 226) (values 82 156 146)))
    (:plain  (ecase season
               (:spring (values 124 146 102)) (:summer (values 136 156 104))
               (:autumn (values 186 156 98))  (:winter (values 166 178 172))))
    (:forest (ecase season
               (:spring (values 72 114 88))   (:summer (values 64 108 80))
               (:autumn (values 144 96 58))   (:winter (values 86 112 104))))
    (:hill   (ecase season
               (:spring (values 112 126 96))  (:summer (values 120 132 96))
               (:autumn (values 152 132 92))  (:winter (values 140 150 148))))
    (:mountain (if (eq season :winter) (values 196 204 206) (values 122 124 114)))
    (t (values 140 136 116))))

;;; ==================== 1. OVERLAND 3D HEX DIORAMA ====================
(defun draw-city-3d (surf wx wy z0 c camp)
  (let* ((h (s:find-house camp (s:city-house-id c)))
         (col (d:culture-color (d:find-culture (s:house-culture-id h))))
         (cr (first col)) (cg (second col)) (cb (third col))
         (wh (+ 26f0 (* 12f0 (float (s:city-wall-level c) 1f0)))))
    ;; Outer stone rampart block
    (r:draw-box surf *tex-stone* wx wy z0 94f0 86f0 wh 186 178 158)
    ;; Inner timber keep & curved dark-tile roof
    (r:draw-box surf *tex-wood* wx wy (+ z0 wh) 48f0 44f0 32f0 144 126 102)
    (r:draw-cone surf *tex-stone* wx wy (+ z0 wh 32f0) 42f0 34f0 74 78 82)
    ;; Corner watchtowers
    (dolist (off '((-38f0 . -34f0) (38f0 . -34f0) (-38f0 . 34f0) (38f0 . 34f0)))
      (r:draw-box surf *tex-stone* (+ wx (car off)) (+ wy (cdr off)) (+ z0 wh) 16f0 16f0 18f0 170 164 148))
    ;; Grand Wonder pagoda spire if built!
    (when (s:city-wonder-p c)
      (r:draw-cone surf *tex-cloth* wx wy (+ z0 wh 64f0) 24f0 48f0 226 184 86))
    ;; Fluttering faction banner
    (r:draw-box surf *tex-wood* (+ wx 34f0) (+ wy 12f0) (+ z0 wh) 4f0 4f0 58f0 120 96 70)
    (r:draw-box surf *tex-cloth* (+ wx 48f0) (+ wy 12f0) (+ z0 wh 34f0) 26f0 4f0 22f0 cr cg cb)))

(defun draw-army-3d (surf wx wy z0 a camp anim-phase)
  (let* ((h (s:find-house camp (s:army-house-id a)))
         (col (d:culture-color (d:find-culture (s:house-culture-id h))))
         (cr (first col)) (cg (second col)) (cb (third col))
         (bob (* 3.5f0 (sin (+ (* anim-phase 6f0) (* 0.01f0 wx))))))
    (cond
      ;; Embarked River Barge / War-Junk!
      ((s:army-embarked-p a)
       (r:draw-box surf *tex-wood* wx wy (+ z0 4f0 bob) 66f0 30f0 14f0 128 96 66)
       (r:draw-box surf *tex-wood* wx wy (+ z0 18f0 bob) 4f0 4f0 52f0 110 86 60)
       (r:draw-box surf *tex-cloth* (+ wx 8f0) wy (+ z0 30f0 bob) 6f0 36f0 34f0 220 206 176)
       (r:draw-box surf *tex-cloth* wx wy (+ z0 56f0 bob) 22f0 4f0 14f0 cr cg cb))
      ;; Settler Expedition (covered wagon + escort)
      ((eq (s:army-kind a) :settler)
       (r:draw-box surf *tex-wood* wx wy (+ z0 2f0) 44f0 26f0 16f0 132 104 74)
       (r:draw-box surf *tex-cloth* wx wy (+ z0 18f0) 38f0 24f0 20f0 228 214 184)
       (r:draw-box surf *tex-cloth* (+ wx 26f0) wy (+ z0 24f0) 18f0 4f0 16f0 cr cg cb))
      ;; Banner Army (3 chunky low-poly soldier miniatures + tall cloth standard)
      (t
       (dolist (off '((-20f0 . -10f0) (16f0 . -12f0) (-4f0 . 16f0)))
         (r:draw-box surf *tex-cloth* (+ wx (car off)) (+ wy (cdr off)) z0 14f0 14f0 26f0 cr cg cb)
         (r:draw-box surf *tex-skin*  (+ wx (car off)) (+ wy (cdr off)) (+ z0 26f0) 10f0 10f0 10f0 218 190 158))
       ;; Tall command standard
       (r:draw-box surf *tex-wood* wx wy z0 5f0 5f0 74f0 120 96 72)
       (r:draw-box surf *tex-cloth* (+ wx 16f0) wy (+ z0 46f0 bob) 28f0 5f0 24f0 cr cg cb)))))

(defun render-overland-3d (surf camp cur-q cur-r &key cam-x cam-y (orbit 0.55f0) (tilt 0.72f0) (zoom 1.0f0) (lens :clean) (wego-t 0f0) (anim-phase 0f0))
  "Render early-PS2 3D hex diorama with decoupled continuous 3D camera (CAM-X, CAM-Y, ORBIT, TILT, ZOOM)."
  (let* ((wm (s:camp-map camp))
         (season (s:camp-season camp))
         (ph (s:player-house camp))
         (pbit (ash 1 (mod (s:house-id ph) 30)))
         (gpu-p (r:surface-gpu-mode-p surf)))
    ;; Warm parchment-celadon valley distance fog (pushed back for crisp early-PS2 draw distance!)
    (multiple-value-bind (fr fg fb)
        (ecase season
          (:spring (values 184 196 180))
          (:summer (values 202 200 176))
          (:autumn (values 210 198 168))
          (:winter (values 194 212 216)))
      (r:clear-surface surf fr fg fb)
      (r:set-fog surf fr fg fb (* (if gpu-p 2100f0 1350f0) zoom) (* (if gpu-p 2600f0 1850f0) zoom)))
    ;; Continuous free-roaming 3D diorama camera (decoupled from hex grid!)
    (multiple-value-bind (hx0 hy0) (hex-world-xy cur-q cur-r)
      (let* ((cx (float (or cam-x hx0) 1f0))
             (cy (float (or cam-y hy0) 1f0))
             (dist (* 1180f0 (float zoom 1f0)))
             (ez (* (+ 520f0 (* 540f0 (float tilt 1f0))) (float zoom 1f0)))
             (ex (+ cx (* dist (sin (float orbit 1f0)))))
             (ey (+ cy (* dist (cos (float orbit 1f0))))))
        (r:look-at surf ex ey ez cx cy 38f0 :width 1.15f0)
        ;; Draw neighborhood centered on camera world focus (larger radius on GPU!)
        (multiple-value-bind (cq cr) (world-xy-to-hex wm cx cy)
          (let* ((rq (if gpu-p (min 12 (round (* 9.5f0 zoom))) 6))
                 (rr (if gpu-p (min 10 (round (* 8.0f0 zoom))) 5))
                 (q0 (max 0 (- cq rq))) (q1 (min (1- (w:wmap-w wm)) (+ cq rq)))
                 (r0 (max 0 (- cr rr))) (r1 (min (1- (w:wmap-h wm)) (+ cr rr))))
      (loop for hr from r0 to r1 do
        (loop for hq from q0 to q1 do
          (let* ((hx (w:hex-at wm hq hr))
                 (explored (logtest pbit (w:hex-explored hx)))
                 (z1 (hex-top-z hx)))
            (multiple-value-bind (wx wy) (hex-world-xy hq hr)
              (multiple-value-bind (tr tg tb) (terrain-rgb (w:hex-terrain hx) season)
                ;; Apply Tactical Lenses (RT)
                (when (and (eq lens :fog) (not explored))
                  (setf tr (ash tr -1) tg (ash tg -1) tb (ash tb -1)))
                (when (and (eq lens :loyalty) (w:hex-owner hx))
                  (let* ((c (and (w:hex-city-id hx) (s:find-city camp (w:hex-city-id hx))))
                         (gov (and c (s:city-governor-id c) (s:find-officer camp (s:city-governor-id c)))))
                    (cond
                      ((and gov (< (s:officer-loyalty gov) 58)) (setf tr 220 tg 105 tb 64))
                      ((eql (w:hex-owner hx) (s:house-id ph))   (setf tr 92  tg 176 tb 134))
                      (t                                         (setf tr 92  tg 118 tb 176)))))
                (when (and (= hq cur-q) (= hr cur-r))
                  (setf tr (min 255 (+ tr 38)) tg (min 255 (+ tg 32)) tb (min 255 (+ tb 14))))
                (let ((top-tex (cond
                                 ((eq (w:hex-improvement hx) :terraced-farm) *tex-wheat*)
                                 ((and (member (w:hex-terrain hx) '(:river :sea)) (eq season :winter)) *tex-ice*)
                                 ((member (w:hex-terrain hx) '(:river :sea)) *tex-water*)
                                 ((eq (w:hex-terrain hx) :mountain) *tex-stone*)
                                 (t *tex-plain*))))
                  (r:draw-hex-column surf top-tex *tex-stone* wx wy -36f0 z1 (* +hex-rad+ 0.98f0) tr tg tb))

                ;; Roads & Bridges
                (when (or (w:hex-road-p hx) (w:hex-bridge-p hx))
                  (r:draw-box surf *tex-wood* wx wy (+ z1 1f0) 115f0 24f0 (if (w:hex-bridge-p hx) 12f0 4f0)
                              (if (w:hex-bridge-p hx) 136 172) (if (w:hex-bridge-p hx) 104 156) (if (w:hex-bridge-p hx) 74 128)))

                ;; 4-sided low-poly cone pine trees
                (when (and (eq (w:hex-terrain hx) :forest) (null (s:city-at camp hq hr)))
                  (let ((pr (if (eq season :autumn) 152 62)) (pg (if (eq season :autumn) 92 104)) (pb (if (eq season :autumn) 48 76)))
                    (r:draw-cone surf *tex-plain* (- wx 28f0) (- wy 14f0) z1 22f0 56f0 pr pg pb)
                    (r:draw-cone surf *tex-plain* (+ wx 24f0) (+ wy 16f0) z1 26f0 68f0 pr pg pb)
                    (r:draw-cone surf *tex-plain* (- wx 4f0) (+ wy 22f0) z1 18f0 48f0 pr pg pb)))

                ;; Mountain peak pyramid
                (when (eq (w:hex-terrain hx) :mountain)
                  (r:draw-cone surf *tex-stone* wx wy z1 76f0 120f0 132 134 126))

                ;; Direct tile improvements (Watchtower, Fort, Port, Mine)
                (case (w:hex-improvement hx)
                  (:watchtower
                   (r:draw-box surf *tex-wood* wx wy z1 24f0 24f0 54f0 144 114 82)
                   (r:draw-cone surf *tex-stone* wx wy (+ z1 54f0) 24f0 20f0 84 88 92))
                  (:frontier-fort
                   (r:draw-box surf *tex-stone* wx wy z1 64f0 64f0 32f0 176 168 152))
                  (:river-port
                   (r:draw-box surf *tex-wood* wx wy (+ z1 4f0) 60f0 36f0 12f0 138 108 78))
                  (:iron-mine
                   (r:draw-box surf *tex-stone* wx wy z1 38f0 34f0 26f0 116 112 108)))

                ;; Strategic deposits & Ancient Monoliths (uncanny celadon mist!)
                (case (w:hex-deposit hx)
                  (:monolith
                   (r:draw-box surf *tex-stone* wx wy z1 24f0 24f0 74f0 132 140 138)
                   (when (eq (w:hex-ruin-state hx) :unexcavated)
                     (r:sprite surf *tex-mist* (+ wx (* 18f0 (sin (* anim-phase 2f0))))
                               (+ wy (* 18f0 (cos (* anim-phase 2f0)))) (+ z1 48f0) 88f0 162 222 210 :mode :mix :alpha 180)))
                  (:iron (r:draw-cone surf *tex-stone* (+ wx 22f0) wy z1 18f0 26f0 118 122 132))
                  (:ley-stone (r:draw-cone surf *tex-ice* wx wy z1 16f0 36f0 112 204 198)))

                ;; Cursor golden beacon ring
                (when (and (= hq cur-q) (= hr cur-r))
                  (r:draw-box surf *tex-cloth* wx wy (+ z1 3f0) 96f0 6f0 8f0 242 204 98)
                  (r:draw-box surf *tex-cloth* wx wy (+ z1 3f0) 6f0 96f0 8f0 242 204 98)))))))

      ;; Cities
      (dolist (c (s:camp-cities camp))
        (when (and (<= q0 (s:city-q c) q1) (<= r0 (s:city-r c) r1))
          (multiple-value-bind (wx wy) (hex-world-xy (s:city-q c) (s:city-r c))
            (draw-city-3d surf wx wy (hex-top-z (w:hex-at wm (s:city-q c) (s:city-r c))) c camp))))

      ;; RT Supply Tether 3D glowing conduits
      (when (eq lens :supply)
        (dolist (a (s:camp-armies camp))
          (when (and (<= q0 (s:army-q a) q1) (<= r0 (s:army-r a) r1))
            (let ((path (s:army-supply-path a)))
              (if path
                  (loop for (p0 p1) on path while p1 do
                    (multiple-value-bind (x0 y0) (hex-world-xy (car p0) (cdr p0))
                      (multiple-value-bind (x1 y1) (hex-world-xy (car p1) (cdr p1))
                        (let ((sup (s:army-supply a)))
                          (r:draw-line-3d surf *tex-cloth* x0 y0 66f0 x1 y1 66f0 14f0
                                          (if (>= sup 80) 90 232) (if (>= sup 80) 216 184) (if (>= sup 80) 168 78))))))
                  ;; Starving red beacon over cut-off army!
                  (multiple-value-bind (ax ay) (hex-world-xy (s:army-q a) (s:army-r a))
                    (r:sprite surf *tex-mist* ax ay 110f0 90f0 236 74 58 :mode :mix :alpha 210)))))))

      ;; Planned WeGo march vectors & Armies (with WeGo interpolation!)
      (dolist (a (s:camp-armies camp))
        (let* ((aq (s:army-q a)) (ar (s:army-r a)))
          (when (and (<= (- q0 2) aq (+ q1 2)) (<= (- r0 2) ar (+ r1 2)))
            (multiple-value-bind (x0 y0) (hex-world-xy (s:army-prev-q a) (s:army-prev-r a))
              (multiple-value-bind (x1 y1) (hex-world-xy aq ar)
                (let* ((u (if (plusp wego-t) (min 1f0 wego-t) 1f0))
                       (wx (+ x0 (* (- x1 x0) u)))
                       (wy (+ y0 (* (- y1 y0) u)))
                       (z0 (hex-top-z (w:hex-at wm aq ar))))
                  ;; Dashed march order preview
                  (when (and (s:army-target-q a) (s:army-target-r a) (zerop wego-t))
                    (multiple-value-bind (tx ty) (hex-world-xy (s:army-target-q a) (s:army-target-r a))
                      (r:draw-line-3d surf *tex-cloth* wx wy (+ z0 36f0) tx ty (+ z0 36f0) 10f0 242 204 98)))
                  (draw-army-3d surf wx wy z0 a camp anim-phase)))))))))))))

;;; ==================== 2. FULL 3D PREP-ONLY AUTO-BATTLER ARENA ====================
(defun render-battle-3d (surf bat anim-phase)
  "Render a genuine true-PS1 3D tactical battle arena for BAT."
  (r:clear-surface surf 206 198 174)
  (r:set-fog surf 206 198 174 700f0 1200f0)
  (r:look-at surf -40f0 560f0 380f0 0f0 0f0 16f0 :width 1.12f0)
  (let ((arena (b:battle-arena bat)))
    ;; Ground banks / river / water
    (case arena
      (:water
       (r:draw-quad surf *tex-water* -420 -260 0 420 -260 0 420 260 0 -420 260 0 74 148 140)
       (r:draw-box surf *tex-wood* -135 0 2 210 260 12 132 102 72)
       (r:draw-box surf *tex-wood*  135 0 2 210 260 12 126 96 68))
      (:ford
       (r:draw-quad surf *tex-plain* -420 -260 0 -60 -260 0 -60 260 0 -420 260 0 176 150 104)
       (r:draw-quad surf *tex-plain*   60 -260 0 420 -260 0 420 260 0   60 260 0 176 150 104)
       (r:draw-quad surf *tex-water*  -60 -260 -12 60 -260 -12 60 260 -12 -60 260 -12 78 152 142)
       ;; Stone arched bridge
       (r:draw-box surf *tex-stone* 0 0 -4 140 120 14 184 176 158)
       (r:draw-box surf *tex-stone* 0 -58 10 140 8 14 160 152 136)
       (r:draw-box surf *tex-stone* 0  58 10 140 8 14 160 152 136))
      (:siege
       (r:draw-quad surf *tex-plain* -420 -260 0 420 -260 0 420 260 0 -420 260 0 172 146 102)
       ;; Walled Citadel Rampart & Destructible Timber Gate
       (r:draw-box surf *tex-stone* 65 -140 0 44 190 66 184 176 158)
       (r:draw-box surf *tex-stone* 65  140 0 44 190 66 184 176 158)
       (r:draw-box surf *tex-stone* 65 -55 0 54 38 86 174 166 148)
       (r:draw-box surf *tex-stone* 65  55 0 54 38 86 174 166 148)
       (when (> (b:battle-gate-hp bat) 0f0)
         (r:draw-box surf *tex-wood* 65 0 0 28 84 56 122 88 58)))
      (t
       (r:draw-quad surf *tex-plain* -420 -260 0 420 -260 0 420 260 0 -420 260 0 174 150 102)
       (r:draw-cone surf *tex-plain* -290 -180 0 32 70 72 104 76)
       (r:draw-cone surf *tex-plain*  290 -170 0 36 78 72 104 76)))

    ;; Low-poly 3D Squad Blocks
    (dolist (u (b:battle-squads bat))
      (when (> (b:bsquad-hp u) 0f0)
        (let* ((col (if (eq (b:bsquad-side u) :att) (b:battle-att-color bat) (b:battle-def-color bat)))
               (cr (first col)) (cg (second col)) (cb (third col))
               (ux (b:bsquad-x u)) (uy (b:bsquad-y u))
               (cnt (max 1 (min 4 (ceiling (* 4f0 (/ (b:bsquad-hp u) (b:bsquad-max-hp u))))))))
          (dotimes (i cnt)
            (let ((ox (+ ux (* (if (evenp i) -12f0 12f0) 1f0)))
                  (oy (+ uy (* (if (< i 2) -10f0 10f0) 1f0))))
              (case (b:bsquad-arm u)
                (:cavalry
                 (r:draw-box surf *tex-wood*  ox oy 0 22 10 14 134 104 76)
                 (r:draw-box surf *tex-cloth* ox oy 14 10 10 18 cr cg cb))
                (:siege
                 (r:draw-box surf *tex-wood*  ox oy 0 28 18 22 136 102 68))
                (:ritualist
                 (r:draw-box surf *tex-cloth* ox oy 0 14 14 28 74 128 118)
                 (r:draw-cone surf *tex-cloth* ox oy 28 10 14 48 54 56))
                (t
                 (r:draw-box surf *tex-cloth* ox oy 0 11 11 22 cr cg cb)
                 (r:draw-box surf *tex-skin*  ox oy 22 8 8 8 218 190 158)))))
          ;; Squad banner
          (r:draw-box surf *tex-wood* ux uy 0 3 3 48 110 88 64)
          (r:draw-box surf *tex-cloth* (+ ux 10f0) uy 32 18 3 14 cr cg cb))))

    ;; Ritual mist ribbons when triggered!
    (when (or (b:battle-att-ritual-fired bat) (b:battle-def-ritual-fired bat))
      (dotimes (k 5)
        (let ((mx (+ -80f0 (* 40f0 k) (* 18f0 (sin (+ (* anim-phase 3f0) k)))))
              (my (* 36f0 (cos (+ (* anim-phase 2.4f0) k)))))
          (r:sprite surf *tex-mist* mx my (+ 34f0 (* 8f0 k)) 92f0 164 232 218 :mode :mix :alpha 165))))

    ;; Flaming arrows / siege projectiles
    (dolist (p (b:battle-projectiles bat))
      (let ((px (b:bproj-x p)) (py (b:bproj-y p)))
        (r:streak surf *tex-cloth* px py 36f0 (- px (* 2.4f0 (b:bproj-vx p))) (- py (* 2.4f0 (b:bproj-vy p))) 32f0
                  (if (b:bproj-fire-p p) 9f0 4f0) 2f0
                  (if (b:bproj-fire-p p) 252 240) (if (b:bproj-fire-p p) 168 232) (if (b:bproj-fire-p p) 64 204))))))

;;; ==================== 3. PROCEDURAL LOW-POLY PS1 3D OFFICER BUST ====================
(defun render-officer-bust-3d (surf off &key (yaw 0.28f0))
  "Render a genuine low-poly PS1 3D Officer Bust (~100 tris) with aging hair/beard and role attire."
  (r:clear-surface surf 20 27 26)
  (r:set-fog surf 20 27 26 420f0 600f0)
  (let* ((ex (* 220f0 (sin yaw)))
         (ey (* 220f0 (cos yaw))))
    (r:look-at surf ex ey 88f0 0f0 0f0 74f0 :width 0.85f0))
  (let* ((seed (s:officer-bust-seed off))
         (age  (s:officer-age off))
         (aging-p (>= age 44))
         (hair-r (if aging-p 174 44)) (hair-g (if aging-p 176 42)) (hair-b (if aging-p 170 40))
         (is-astro (or (> (s:officer-gui off) (s:officer-cmd off)) (member :wind-caller (s:officer-traits off))))
         (is-gov   (not (null (s:officer-city-id off))))
         (robe-r (cond (is-astro 72)  (is-gov 142) (t 176)))
         (robe-g (cond (is-astro 128) (is-gov 112) (t 64)))
         (robe-b (cond (is-astro 118) (is-gov 58)  (t 52))))
    ;; Shoulders & Collar (chunky lamellar / lacquer robes)
    (r:draw-box surf *tex-cloth* 0 0 10 92 48 38 robe-r robe-g robe-b)
    (r:draw-box surf *tex-stone* -38 0 26 24 44 26 (if is-gov 188 130) (if is-gov 152 126) (if is-gov 74 122))
    (r:draw-box surf *tex-stone*  38 0 26 24 44 26 (if is-gov 188 130) (if is-gov 152 126) (if is-gov 74 122))
    ;; Neck & Faceted PS1 Head
    (r:draw-box surf *tex-skin* 0 0 46 24 24 14 198 166 134)
    (r:draw-box surf *tex-skin* 0 2 58 44 44 48 214 182 148)
    ;; Nose ridge & brow shadow
    (r:draw-box surf *tex-skin* 0 24 72 8 10 14 224 192 158)
    (r:draw-box surf *tex-cloth* -11 23 84 11 4 4 hair-r hair-g hair-b)
    (r:draw-box surf *tex-cloth*  11 23 84 11 4 4 hair-r hair-g hair-b)
    ;; Beard (for older or seeded officers)
    (when (or aging-p (zerop (mod seed 2)))
      (r:draw-box surf *tex-cloth* 0 20 50 32 14 18 hair-r hair-g hair-b))
    ;; Headgear by role!
    (cond
      (is-astro
       ;; Tall faceted lacquer scholar cap
       (r:draw-box surf *tex-cloth* 0 0 102 42 42 30 48 52 54)
       (r:sprite surf *tex-mist* 36 12 88 52 156 218 206 :mode :mix :alpha 140))
      (is-gov
       ;; Hair crown + gold court hairpin
       (r:draw-box surf *tex-cloth* 0 -2 100 46 46 16 hair-r hair-g hair-b)
       (r:draw-box surf *tex-cloth* 0 0 112 24 20 12 214 176 82))
      (t
       ;; Iron lamellar helmet + vermilion lacquer plume
       (r:draw-box surf *tex-stone* 0 0 98 50 50 22 134 136 138)
       (r:draw-cone surf *tex-stone* 0 0 118 28 16 144 146 148)
       (r:draw-box surf *tex-cloth* 0 -6 126 10 26 24 204 62 46)))))
