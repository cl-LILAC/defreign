;;;; Direction A (Ink, Jade & Lacquer) early-PS2 3D scene builders for DEFREIGN (M2):
;;;;  1. Rich 48x32 overland hex diorama: craggy ink-wash mountain peaks, layered pine
;;;;     groves, arched stone bridges, terraced paddies, multi-tier walled commandery
;;;;     cities, distinct 5-arm army miniatures & barges, seasonal weather particles
;;;;  2. Full 3D auto-battler arenas (Stone Ford, Walled City Storm, River-Sea Barge, Field)
;;;;  3. Sculpted multi-part low-poly early-PS2 3D Officer Bust portrait renderer
(defpackage :defreign.scene
  (:use :cl)
  (:local-nicknames (:d :defreign.data) (:w :defreign.world) (:b :defreign.battle)
                    (:s :defreign.sim) (:r :defreign.raster))
  (:export
   :hex-world-xy :world-xy-to-hex :hex-top-z :hex-adjacent-terrain-p
   :render-overland-3d
   :render-battle-3d
   :render-officer-bust-3d))
(in-package :defreign.scene)

;;; ==================== 64x64 PROCEDURAL MINERAL, ROCK, ROOF & LACQUER TEXTURES ====================
(defun tex-hash (x y) (logand 255 (* (logxor (* x 73) (* y 151) (* (+ x y) 37)) 17)))

(defparameter *tex-plain*
  (r:make-texture (lambda (x y) (+ 116 (ash (tex-hash (ash x -2) (ash y -2)) -3) (if (= (mod (+ x y) 16) 0) -8 0))) :id 0))
(defparameter *tex-wheat*
  (r:make-texture (lambda (x y) (+ 108 (if (zerop (logand y 4)) 28 -14) (ash (tex-hash (ash x -1) (ash y -2)) -4))) :id 1))
(defparameter *tex-stone*
  (r:make-texture (lambda (x y)
                    (let* ((row (ash y -3))
                           (seam-y (zerop (logand y 7)))
                           (seam-x (zerop (logand (+ x (* (logand row 1) 8)) 15))))
                      (if (or seam-y seam-x) 78 (+ 120 (ash (tex-hash (ash x -3) row) -4))))) :id 2))
(defparameter *tex-water*
  (r:make-texture (lambda (x y) (+ 114 (round (* 16 (sin (+ (* x 0.25) (* y 0.12))))) (if (= (logand (+ x (* y 2)) 15) 0) 20 0))) :id 3))
(defparameter *tex-ice*
  (r:make-texture (lambda (x y) (if (or (= (mod (+ x y) 19) 0) (= (mod (- x (* 2 y)) 23) 0)) 180 136)) :id 4))
(defparameter *tex-wood*
  (r:make-texture (lambda (x y) (+ 110 (if (zerop (logand y 3)) -18 10) (ash (tex-hash (ash x -3) (ash y -1)) -5))) :id 5))
(defparameter *tex-cloth*
  (r:make-texture (lambda (x y) (+ 124 (if (or (< x 4) (> x 59) (< y 4) (> y 59)) 22 0) (if (zerop (logand (+ x y) 7)) -8 4))) :id 6))
(defparameter *tex-mist*
  (r:make-texture (lambda (x y)
                    (let* ((dx (- x 31.5)) (dy (- y 31.5)) (dist (sqrt (+ (* dx dx) (* dy dy)))))
                      (if (> dist 28) 0 (round (* 150 (- 1.0 (/ dist 29.0))))))) :id 7))
(defparameter *tex-skin*
  (r:make-texture (lambda (x y) (+ 124 (ash (tex-hash (ash x -2) (ash y -2)) -5))) :id 8))
(defparameter *tex-rock*
  (r:make-texture (lambda (x y) (+ 102 (ash (tex-hash (ash (+ x y) -3) (ash y -2)) -3) (if (< y 14) 24 0))) :id 9))
(defparameter *tex-roof*
  (r:make-texture (lambda (x y) (if (< (mod y 8) 2) 86 (if (< (mod x 6) 2) 144 114))) :id 10))
(defparameter *tex-foliage*
  (r:make-texture (lambda (x y) (+ 106 (ash (tex-hash (ash x -2) (ash y -2)) -3))) :id 11))
(defparameter *tex-grass*
  (r:make-texture (lambda (x y) (+ 116 (ash (tex-hash (ash x -2) (ash y -2)) -3))) :id 12))

;;; ==================== HEX WORLD GEOMETRY ====================
(defconstant +hex-rad+ 110f0)

(defun hex-world-xy (q r)
  (declare (optimize (speed 3) (safety 1)) (type fixnum q r))
  (let* ((dx (* +hex-rad+ 1.73205f0))
         (dy (* +hex-rad+ 1.50f0))
         (wx (+ (* (float q 1f0) dx) (if (logbitp 0 r) (* 0.5f0 dx) 0f0)))
         (wy (* (float r 1f0) dy)))
    (declare (type single-float dx dy wx wy))
    (values wx wy)))

(defun world-xy-to-hex (wm wx wy)
  (let* ((fwx (float wx 1f0))
         (fwy (float wy 1f0))
         (dx (* +hex-rad+ 1.73205f0))
         (dy (* +hex-rad+ 1.50f0))
         (r0 (max 0 (min (1- (w:wmap-h wm)) (round fwy dy))))
         (q0 (max 0 (min (1- (w:wmap-w wm)) (round (- fwx (if (oddp r0) (* 0.5f0 dx) 0f0)) dx))))
         (best-q q0) (best-r r0) (best-d 1f18))
    (loop for rr from (max 0 (- r0 1)) to (min (1- (w:wmap-h wm)) (+ r0 1)) do
      (loop for qq from (max 0 (- q0 1)) to (min (1- (w:wmap-w wm)) (+ q0 1)) do
        (multiple-value-bind (hx hy) (hex-world-xy qq rr)
          (let* ((ddx (- fwx hx)) (ddy (- fwy hy))
                 (d (+ (* ddx ddx) (* ddy ddy))))
            (when (< d best-d) (setf best-d d best-q qq best-r rr))))))
    (values best-q best-r)))

(defun hex-top-z (hx)
  (declare (optimize (speed 3) (safety 1)))
  (* (float (the fixnum (w:hex-elev hx)) 1f0) 46f0))

(defun terrain-rgb (terrain season)
  (case terrain
    (:sea    (if (eq season :winter) (values 124 172 186) (values 56 126 132)))
    (:river  (if (eq season :winter) (values 186 226 236) (values 78 164 152)))
    (:plain  (ecase season
               (:spring (values 142 162 110)) (:summer (values 152 168 108))
               (:autumn (values 198 166 102)) (:winter (values 176 188 184))))
    (:forest (ecase season
               (:spring (values 68 118 88))   (:summer (values 58 110 78))
               (:autumn (values 150 96 54))   (:winter (values 82 114 106))))
    (:hill   (ecase season
               (:spring (values 128 134 94))  (:summer (values 138 138 92))
               (:autumn (values 166 134 86))  (:winter (values 150 156 152))))
    (:mountain (if (eq season :winter) (values 176 188 194) (values 116 122 114)))
    (t (values 146 140 116))))

;;; ==================== EARLY-PS2 SCULPTED PROPS ====================
(defun draw-tree-3d (surf x y z0 scale season)
  (declare (optimize (speed 3) (safety 1))
           (type single-float x y z0 scale))
  (let* ((sr (case season (:autumn 174) (:winter 74) (t 56)))
         (sg (case season (:autumn 102) (:winter 112) (t 108)))
         (sb (case season (:autumn 48)  (:winter 102) (t 74)))
         (win-p (eq season :winter)))
    (declare (type fixnum sr sg sb))
    ;; Cedar trunk
    (r:draw-box surf *tex-wood* x y z0 (* 6f0 scale) (* 6f0 scale) (* 18f0 scale) 96 72 52)
    ;; Two stacked 4-sided pine canopy tiers
    (r:draw-cone surf *tex-foliage* x y (+ z0 (* 14f0 scale)) (* 22f0 scale) (* 34f0 scale) sr sg sb)
    (r:draw-cone surf *tex-foliage* x y (+ z0 (* 34f0 scale)) (* 16f0 scale) (* 30f0 scale)
                 (+ sr (if win-p 72 16))
                 (+ sg (if win-p 66 16))
                 (+ sb (if win-p 66 10)))))

(defun draw-mountain-3d (surf wx wy z0 season hq hr)
  "Craggy ink-wash faceted mountain peak + shoulder ridges, alpine snow crests & foot pines (0 B/frame)."
  (declare (optimize (speed 3) (safety 1))
           (type single-float wx wy z0)
           (type fixnum hq hr))
  (let* ((win-p (eq season :winter))
         (mr (if win-p 168 118))
         (mg (if win-p 178 122))
         (mb (if win-p 184 114))
         (deep-snow-p (or win-p (eq season :autumn)))
         (ox (if (zerop (logand (+ hq hr) 1)) 22f0 -22f0)))
    (declare (type fixnum mr mg mb) (type single-float ox))
    ;; Main central peak
    (r:draw-cone surf *tex-rock* wx wy z0 86f0 132f0 mr mg mb)
    ;; Porcelain snow-crest summit (deeper in Autumn/Winter, crisp alpine cap in Spring/Summer!)
    (if deep-snow-p
        (r:draw-cone surf *tex-ice* wx wy (+ z0 82f0) 35f0 52f0 232 238 236)
        (r:draw-cone surf *tex-ice* wx wy (+ z0 98f0) 24f0 36f0 226 234 232))
    ;; Flanking jagged shoulder crags (with winter snow dusting on shoulder in Winter!)
    (r:draw-cone surf *tex-rock* (+ wx ox) (+ wy 24f0) z0 52f0 84f0 (- mr 14) (- mg 12) (- mb 10))
    (when win-p
      (r:draw-cone surf *tex-ice* (+ wx ox) (+ wy 24f0) (+ z0 54f0) 21f0 31f0 226 234 236))
    (r:draw-cone surf *tex-rock* (- wx (* 0.8f0 ox)) (- wy 26f0) z0 46f0 70f0 (- mr 20) (- mg 18) (- mb 14))
    ;; Classic shan-shui miniature crag-foot pine clinging to mountain base
    (when (zerop (logand (+ (* hq 5) (* hr 3)) 1))
      (draw-tree-3d surf (- wx (* 1.35f0 ox)) (+ wy 32f0) z0 0.68f0 season))))

(defun draw-city-3d (surf wx wy z0 c camp anim-phase)
  "Multi-tier walled antiquity commandery city with 4 distinct regional 3D architectural styles."
  (let* ((h (s:find-house camp (s:city-house-id c)))
         (cid (s:house-culture-id h))
         (col (d:culture-color (d:find-culture cid)))
         (cr (first col)) (cg (second col)) (cb (third col))
         (wh (+ 24f0 (* 11f0 (float (s:city-wall-level c) 1f0))))
         (wave (* 4f0 (sin (+ (* anim-phase 5f0) (* 0.01f0 wx)))))
         (wall-tex (case cid (:steppe-horselords *tex-wood*) (:mountain-smiths *tex-rock*) (t *tex-stone*)))
         (wr (case cid (:steppe-horselords 148) (:mountain-smiths 124) (:marsh-starseers 172) (t 190)))
         (wg (case cid (:steppe-horselords 118) (:mountain-smiths 124) (:marsh-starseers 184) (t 182)))
         (wb (case cid (:steppe-horselords 84)  (:mountain-smiths 130) (:marsh-starseers 178) (t 162))))
    ;; Terraced stone/timber plinth + cultural curtain wall perimeter
    (r:draw-box surf *tex-stone* wx wy z0 112f0 102f0 8f0 (max 0 (- wr 28)) (max 0 (- wg 28)) (max 0 (- wb 24)))
    (r:draw-box surf wall-tex wx (- wy 42f0) (+ z0 8f0) 104f0 12f0 wh wr wg wb)
    (r:draw-box surf wall-tex wx (+ wy 42f0) (+ z0 8f0) 104f0 12f0 wh wr wg wb)
    (r:draw-box surf wall-tex (- wx 46f0) wy (+ z0 8f0) 12f0 94f0 wh (max 0 (- wr 6)) (max 0 (- wg 6)) (max 0 (- wb 6)))
    (r:draw-box surf wall-tex (+ wx 46f0) wy (+ z0 8f0) 12f0 94f0 wh (max 0 (- wr 6)) (max 0 (- wg 6)) (max 0 (- wb 6)))
    ;; Southern Gatehouse with arched timber doors & cultural roof
    (r:draw-box surf *tex-wood* wx (+ wy 46f0) (+ z0 8f0) 24f0 10f0 22f0 98 70 46)
    (r:draw-box surf *tex-wood* wx (+ wy 42f0) (+ z0 8f0 wh) 34f0 18f0 16f0 154 134 106)
    (r:draw-cone surf *tex-roof* wx (+ wy 42f0) (+ z0 24f0 wh) 28f0 18f0
                 (if (eq cid :steppe-horselords) 168 64)
                 (if (eq cid :steppe-horselords) 132 70)
                 (if (eq cid :steppe-horselords) 72  76))
    ;; 4 Corner Bastion Watchtowers
    (let ((winter-p (eq (s:camp-season camp) :winter)))
      (when winter-p
        ;; Crisp porcelain Winter snow-drifts resting atop the 4 citadel curtain walls!
        (r:with-z-bias (surf -14f0)
          (r:draw-box surf *tex-ice* wx (- wy 42f0) (+ z0 8f0 wh) 100f0 10f0 3f0 226 236 238)
          (r:draw-box surf *tex-ice* wx (+ wy 42f0) (+ z0 8f0 wh) 100f0 10f0 3f0 226 236 238)
          (r:draw-box surf *tex-ice* (- wx 46f0) wy (+ z0 8f0 wh) 10f0 90f0 3f0 222 232 234)
          (r:draw-box surf *tex-ice* (+ wx 46f0) wy (+ z0 8f0 wh) 10f0 90f0 3f0 222 232 234)
          ;; Snow-frost crown atop the Southern Gatehouse roof eaves
          (r:draw-cone surf *tex-ice* wx (+ wy 42f0) (+ z0 31f0 wh) 20f0 12f0 230 238 242)))
      (dolist (off '((-46f0 . -42f0) (46f0 . -42f0) (-46f0 . 42f0) (46f0 . 42f0)))
        (r:draw-box surf wall-tex (+ wx (car off)) (+ wy (cdr off)) (+ z0 8f0) 20f0 20f0 (+ wh 14f0)
                    (max 0 (- wr 10)) (max 0 (- wg 10)) (max 0 (- wb 8)))
        (if (eq cid :mountain-smiths) ; Mountain Iron-Smiths use flat crenellated basalt keeps!
            (when winter-p
              (r:with-z-bias (surf -16f0)
                (r:draw-box surf *tex-ice* (+ wx (car off)) (+ wy (cdr off)) (+ z0 22f0 wh) 18f0 18f0 3.5f0 226 236 238)))
            (r:with-z-bias (surf -18f0)
              (r:draw-cone surf (if (eq cid :steppe-horselords) *tex-cloth* *tex-roof*)
                           (+ wx (car off)) (+ wy (cdr off)) (+ z0 22f0 wh) 16f0 13f0
                           (if (eq cid :steppe-horselords) 186 68)
                           (if (eq cid :steppe-horselords) 148 74)
                           (if (eq cid :steppe-horselords) 84  80))
              (when winter-p
                (r:draw-cone surf *tex-ice* (+ wx (car off)) (+ wy (cdr off)) (+ z0 28f0 wh) 11f0 8f0 230 238 242))))))
    ;; Distinct Regional Inner Commandery Citadel Keep!
    (let ((dusk-alpha (if (member (s:camp-season camp) '(:autumn :winter)) 215 155))
          (grand-p (or (>= (s:city-wall-level c) 2) (>= (s:city-pop c) 6))))
      (case cid
        (:steppe-horselords
         ;; Grand Khan Yurt Pavilion: golden-ochre felt cylinder + crimson trim + sweeping cone dome
         (r:draw-box surf *tex-cloth* wx (- wy 6f0) (+ z0 8f0) 50f0 46f0 28f0 222 204 166)
         ;; Warm hearth-lantern entrance slit
         (r:draw-box surf *tex-cloth* wx (+ wy 17f0) (+ z0 12f0) 10f0 4f0 14f0 248 188 84)
         (r:sprite surf *tex-mist* wx (+ wy 20f0) (+ z0 20f0) 22f0 252 192 88 :mode :add :alpha dusk-alpha)
         (r:with-z-bias (surf -20f0)
           (r:draw-box surf *tex-cloth* wx (- wy 6f0) (+ z0 36f0) 52f0 48f0 6f0 cr cg cb)
           (r:draw-cone surf *tex-cloth* wx (- wy 6f0) (+ z0 42f0) 40f0 28f0 232 192 98))
         ;; Lv.2+ Steppe Grand Monument: Twin Horse-Tail Tug Standards flanking the southern gate!
         (when grand-p
           (r:draw-box surf *tex-wood* (- wx 22f0) (+ wy 52f0) (+ z0 8f0) 4f0 4f0 36f0 124 88 54)
           (r:draw-box surf *tex-wood* (+ wx 22f0) (+ wy 52f0) (+ z0 8f0) 4f0 4f0 36f0 124 88 54)
           (r:draw-cone surf *tex-cloth* (- wx 22f0) (+ wy 52f0) (+ z0 44f0) 6f0 10f0 242 204 98)
           (r:draw-cone surf *tex-cloth* (+ wx 22f0) (+ wy 52f0) (+ z0 44f0) 6f0 10f0 242 204 98)
           (r:draw-box surf *tex-cloth* (- wx 22f0) (+ wy 54f0 (* 0.5f0 wave)) (+ z0 32f0) 8f0 4f0 12f0 238 228 202)
           (r:draw-box surf *tex-cloth* (+ wx 22f0) (+ wy 54f0 (* -0.5f0 wave)) (+ z0 32f0) 8f0 4f0 12f0 238 228 202)))
        (:mountain-smiths
         ;; Heavy Basalt Ziggurat Iron-Keep + twin glowing amber Foundry Forge Chimneys!
         (r:draw-box surf *tex-rock* wx (- wy 6f0) (+ z0 8f0) 52f0 46f0 30f0 108 112 120)
         ;; Glowing molten foundry window slits along basalt keep face
         (r:draw-box surf *tex-cloth* (- wx 12f0) (+ wy 17f0) (+ z0 16f0) 8f0 3f0 10f0 252 146 52)
         (r:draw-box surf *tex-cloth* (+ wx 12f0) (+ wy 17f0) (+ z0 16f0) 8f0 3f0 10f0 252 146 52)
         (r:sprite surf *tex-mist* wx (+ wy 20f0) (+ z0 22f0) 24f0 254 148 56 :mode :add :alpha dusk-alpha)
         (r:with-z-bias (surf -20f0)
           (r:draw-box surf *tex-rock* wx (- wy 6f0) (+ z0 38f0) 36f0 32f0 24f0 94 98 108)
           (r:draw-box surf *tex-rock* (- wx 14f0) (- wy 12f0) (+ z0 62f0) 10f0 10f0 18f0 78 82 90)
           (r:draw-box surf *tex-rock* (+ wx 14f0) (- wy 12f0) (+ z0 62f0) 10f0 10f0 18f0 78 82 90)
           (r:sprite surf *tex-mist* (- wx 14f0) (- wy 12f0) (+ z0 84f0) 32f0 250 144 52 :mode :add :alpha 185)
           (r:sprite surf *tex-mist* (+ wx 14f0) (- wy 12f0) (+ z0 84f0) 28f0 246 128 46 :mode :add :alpha 165))
         ;; Lv.2+ Mountain Grand Monument: Heavy Basalt Gate Buttresses & Twin Forge Braziers!
         (when grand-p
           (r:draw-box surf *tex-rock* (- wx 19f0) (+ wy 50f0) (+ z0 8f0) 12f0 12f0 28f0 92 96 106)
           (r:draw-box surf *tex-rock* (+ wx 19f0) (+ wy 50f0) (+ z0 8f0) 12f0 12f0 28f0 92 96 106)
           (r:sprite surf *tex-mist* (- wx 19f0) (+ wy 50f0) (+ z0 40f0) 22f0 254 146 54 :mode :add :alpha dusk-alpha)
           (r:sprite surf *tex-mist* (+ wx 19f0) (+ wy 50f0) (+ z0 40f0) 22f0 254 146 54 :mode :add :alpha dusk-alpha)))
        (:marsh-starseers
         ;; Stilted Pale-Celadon Observatory Spire + hovering glowing Jade Astrolabe Orb!
         (r:draw-box surf *tex-stone* wx (- wy 6f0) (+ z0 8f0) 42f0 38f0 34f0 162 184 176)
         ;; Glowing celadon star-lantern portal
         (r:draw-box surf *tex-cloth* wx (+ wy 13f0) (+ z0 16f0) 10f0 3f0 14f0 116 238 214)
         (r:sprite surf *tex-mist* wx (+ wy 16f0) (+ z0 22f0) 22f0 112 242 218 :mode :add :alpha dusk-alpha)
         (r:with-z-bias (surf -20f0)
           (r:draw-cone surf *tex-roof* wx (- wy 6f0) (+ z0 42f0) 34f0 22f0 54 88 86)
           (r:draw-box surf *tex-cloth* wx (- wy 6f0) (+ z0 56f0) 20f0 18f0 18f0 84 148 136)
           (r:draw-cone surf *tex-ice* wx (- wy 6f0) (+ z0 74f0 (* 3f0 (sin (* anim-phase 3f0)))) 14f0 22f0 118 232 216)
           (r:sprite surf *tex-mist* wx (- wy 6f0) (+ z0 86f0) 44f0 112 238 218 :mode :add :alpha 175))
         ;; Lv.2+ Marsh Grand Monument: Twin Celadon-Gold Astrolabe Pillars flanking southern approach!
         (when grand-p
           (let ((bob (* 2.5f0 (sin (+ (* anim-phase 3.2f0) (* 0.02f0 wx))))))
             (r:draw-box surf *tex-stone* (- wx 22f0) (+ wy 52f0) (+ z0 8f0) 7f0 7f0 28f0 148 176 168)
             (r:draw-box surf *tex-stone* (+ wx 22f0) (+ wy 52f0) (+ z0 8f0) 7f0 7f0 28f0 148 176 168)
             (r:draw-cone surf *tex-ice* (- wx 22f0) (+ wy 52f0) (+ z0 38f0 bob) 6f0 10f0 124 242 222)
             (r:draw-cone surf *tex-ice* (+ wx 22f0) (+ wy 52f0) (+ z0 38f0 (- bob)) 6f0 10f0 124 242 222)
             (r:sprite surf *tex-mist* (- wx 22f0) (+ wy 52f0) (+ z0 44f0 bob) 20f0 118 244 222 :mode :add :alpha dusk-alpha)
             (r:sprite surf *tex-mist* (+ wx 22f0) (+ wy 52f0) (+ z0 44f0 (- bob)) 20f0 118 244 222 :mode :add :alpha dusk-alpha))))
        (t
         ;; River Bureaucrats: Classic Jade-Lacquer Two-Tier Imperial Pagoda Keep!
         (r:draw-box surf *tex-wood* wx (- wy 6f0) (+ z0 8f0) 44f0 38f0 32f0 164 146 118)
         ;; Warm paper-lantern courtyard windows on pagoda face
         (r:draw-box surf *tex-cloth* (- wx 10f0) (+ wy 13f0) (+ z0 16f0) 7f0 3f0 11f0 250 198 92)
         (r:draw-box surf *tex-cloth* (+ wx 10f0) (+ wy 13f0) (+ z0 16f0) 7f0 3f0 11f0 250 198 92)
         (r:sprite surf *tex-mist* wx (+ wy 16f0) (+ z0 22f0) 24f0 252 200 94 :mode :add :alpha dusk-alpha)
         (r:with-z-bias (surf -20f0)
           (r:draw-cone surf *tex-roof* wx (- wy 6f0) (+ z0 40f0) 38f0 20f0 62 68 74))
         (r:with-z-bias (surf -26f0)
           (r:draw-box surf *tex-cloth* wx (- wy 6f0) (+ z0 50f0) 24f0 20f0 16f0 cr cg cb)
           (r:draw-cone surf *tex-roof* wx (- wy 6f0) (+ z0 66f0) 24f0 16f0 56 62 68))
         ;; Lv.2+ River Grand Monument: Ceremonial Vermilion & Gold Pailou Archway at southern approach!
         (when grand-p
           (r:draw-box surf *tex-cloth* (- wx 20f0) (+ wy 54f0) (+ z0 8f0) 5f0 5f0 30f0 176 52 40)
           (r:draw-box surf *tex-cloth* (+ wx 20f0) (+ wy 54f0) (+ z0 8f0) 5f0 5f0 30f0 176 52 40)
           (r:draw-box surf *tex-cloth* wx (+ wy 54f0) (+ z0 34f0) 48f0 6f0 6f0 226 188 92)
           (r:draw-box surf *tex-roof*  wx (+ wy 54f0) (+ z0 40f0) 52f0 9f0 4f0 56 96 86)))))
    ;; Inner Imperial Granary & Jade Court Academy buildings!
    (when (s:city-granary-p c)
      (r:draw-box surf *tex-wood* (- wx 24f0) (+ wy 16f0) (+ z0 8f0) 22f0 18f0 18f0 186 156 102)
      (r:draw-box surf *tex-wheat* (- wx 24f0) (+ wy 27f0) (+ z0 8f0) 14f0 6f0 7f0 226 196 108)
      (r:with-z-bias (surf -18f0)
        (r:draw-cone surf *tex-roof* (- wx 24f0) (+ wy 16f0) (+ z0 26f0) 18f0 12f0 148 112 58)))
    (when (s:city-academy-p c)
      (r:draw-box surf *tex-cloth* (+ wx 24f0) (+ wy 16f0) (+ z0 8f0) 22f0 18f0 20f0 84 134 122)
      (r:with-z-bias (surf -18f0)
        (r:draw-cone surf *tex-roof* (+ wx 24f0) (+ wy 16f0) (+ z0 28f0) 18f0 14f0 56 106 96)
        (r:sprite surf *tex-mist* (+ wx 24f0) (+ wy 16f0) (+ z0 44f0) 22f0 124 238 214 :mode :add :alpha 165)))
    ;; Metropolis Suburb Townhomes & Warm Market Lanterns (visible urban sprawl at Pop >= 6 & Pop >= 9!)
    (when (>= (s:city-pop c) 6)
      (r:draw-box surf *tex-stone* (+ wx 49f0) (+ wy 12f0) (+ z0 2f0) 16f0 13f0 15f0 212 202 180)
      (r:draw-cone surf *tex-roof* (+ wx 49f0) (+ wy 12f0) (+ z0 17f0) 13f0 10f0 64 70 76)
      (r:draw-box surf *tex-stone* (+ wx 40f0) (+ wy 38f0) (+ z0 2f0) 15f0 13f0 13f0 202 192 170)
      (r:draw-cone surf *tex-roof* (+ wx 40f0) (+ wy 38f0) (+ z0 15f0) 12f0 9f0 72 76 80)
      (r:sprite surf *tex-mist* (+ wx 46f0) (+ wy 26f0) (+ z0 24f0) 22f0 250 188 86 :mode :add :alpha 155))
    (when (>= (s:city-pop c) 9)
      (r:draw-box surf *tex-stone* (- wx 46f0) (- wy 20f0) (+ z0 2f0) 16f0 13f0 15f0 208 198 176)
      (r:draw-cone surf *tex-roof* (- wx 46f0) (- wy 20f0) (+ z0 17f0) 13f0 10f0 64 70 76)
      (r:draw-box surf *tex-stone* (+ wx 16f0) (+ wy 48f0) (+ z0 2f0) 16f0 12f0 13f0 204 194 172)
      (r:draw-cone surf *tex-roof* (+ wx 16f0) (+ wy 48f0) (+ z0 15f0) 13f0 9f0 68 74 78)
      (r:sprite surf *tex-mist* (+ wx 16f0) (+ wy 48f0) (+ z0 26f0) 20f0 250 192 92 :mode :add :alpha 145))
    ;; Lv.3 Imperial Metropolis 3rd pagoda tier, gilded ridge finial & courtyard lanterns (pop >= 8 or wall >= 3)
    (when (or (>= (s:city-pop c) 8) (>= (s:city-wall-level c) 3))
      (let* ((lp (sin (+ (* anim-phase 3.4f0) (* 0.015f0 wx))))
             (la (the fixnum (+ 175 (the fixnum (round (* 35f0 lp))))))
             (ls (+ 24f0 (* 3.5f0 lp))))
        (r:with-z-bias (surf -28f0)
          (r:draw-box surf *tex-cloth* wx (- wy 6f0) (+ z0 74f0) 16f0 14f0 12f0 226 186 92)
          (r:draw-cone surf *tex-roof* wx (- wy 6f0) (+ z0 86f0) 18f0 14f0 52 58 64)
          ;; Gilded lotus finial crowning the Lv.3 palace spire
          (r:draw-cone surf *tex-cloth* wx (- wy 6f0) (+ z0 99f0) 6f0 12f0 248 214 114))
        ;; Twin vermilion-lacquer Southern Gatehouse Lantern Pillars
        (r:draw-box surf *tex-cloth* (- wx 24f0) (+ wy 52f0) (+ z0 8f0) 5f0 5f0 24f0 178 58 44)
        (r:draw-box surf *tex-cloth* (+ wx 24f0) (+ wy 52f0) (+ z0 8f0) 5f0 5f0 24f0 178 58 44)
        (r:draw-box surf *tex-cloth* (- wx 24f0) (+ wy 52f0) (+ z0 31f0) 8f0 8f0 6f0 248 206 102)
        (r:draw-box surf *tex-cloth* (+ wx 24f0) (+ wy 52f0) (+ z0 31f0) 8f0 8f0 6f0 248 206 102)
        (r:sprite surf *tex-mist* (- wx 24f0) (+ wy 52f0) (+ z0 34f0) ls 255 204 94 :mode :add :alpha la)
        (r:sprite surf *tex-mist* (+ wx 24f0) (+ wy 52f0) (+ z0 34f0) ls 255 204 94 :mode :add :alpha la)
        ;; Twin Upper Rampart Courtyard Lanterns illuminating the imperial keep
        (r:with-z-bias (surf -22f0)
          (r:draw-box surf *tex-cloth* (- wx 30f0) (- wy 24f0) (+ z0 8f0 wh) 5f0 5f0 14f0 176 58 44)
          (r:draw-box surf *tex-cloth* (+ wx 18f0) (+ wy 24f0) (+ z0 8f0 wh) 5f0 5f0 14f0 176 58 44)
          (r:sprite surf *tex-mist* (- wx 30f0) (- wy 24f0) (+ z0 24f0 wh) (* ls 0.9f0) 252 198 92 :mode :add :alpha la)
          (r:sprite surf *tex-mist* (+ wx 18f0) (+ wy 24f0) (+ z0 24f0 wh) (* ls 0.9f0) 252 198 92 :mode :add :alpha la))))
    ;; Mandate Grand Wonder: 4 Distinct Cultural Monument Crown Spires + Animated Celestial Halos (0 B/frame!)
    (when (s:city-wonder-p c)
      (r:with-z-bias (surf -32f0)
        (let ((ang0 (* anim-phase 0.85f0))
              (wyw (- wy 6f0)))
          (case cid
            (:steppe-horselords
             ;; Golden Sun-Wheel Sanctuary: twin lacquer pillars + rotating 4-spoke bronze solar dial!
             (r:draw-box surf *tex-cloth* (- wx 12f0) wyw (+ z0 88f0) 8f0 8f0 34f0 176 54 42)
             (r:draw-box surf *tex-cloth* (+ wx 12f0) wyw (+ z0 88f0) 8f0 8f0 34f0 176 54 42)
             (r:draw-box surf *tex-cloth* wx wyw (+ z0 118f0) 32f0 10f0 8f0 238 196 88)
             (let ((rz (+ z0 136f0)) (rad 24f0))
               (dotimes (si 6)
                 (let* ((a0 (+ ang0 (* (float si 1f0) 1.0471976f0)))
                        (a1 (+ ang0 (* (float (1+ si) 1f0) 1.0471976f0))))
                   (r:draw-line-3d surf *tex-cloth*
                                   (+ wx (* rad (cos a0))) wyw (+ rz (* rad (sin a0)))
                                   (+ wx (* rad (cos a1))) wyw (+ rz (* rad (sin a1)))
                                   5.5f0 250 212 96)))
               (dotimes (sp 2)
                 (let* ((a (+ ang0 (* (float sp 1f0) 1.5707964f0)))
                        (dx (* rad (cos a))) (dz (* rad (sin a))))
                   (r:draw-line-3d surf *tex-cloth* (- wx dx) wyw (- rz dz) (+ wx dx) wyw (+ rz dz) 4.5f0 242 188 76)))))
            (:mountain-smiths
             ;; Obsidian Forge Obelisk: monolithic basalt tapered spire + pulsing molten ember brazier!
             (r:draw-box  surf *tex-rock*  wx wyw (+ z0 88f0) 24f0 24f0 16f0 74 78 86)
             (r:draw-box  surf *tex-rock*  wx wyw (+ z0 104f0) 16f0 16f0 28f0 62 66 74)
             (r:draw-cone surf *tex-rock*  wx wyw (+ z0 132f0) 14f0 28f0 86 92 100)
             (r:draw-box  surf *tex-cloth* wx wyw (+ z0 130f0) 18f0 18f0 4f0 236 172 68)
             (let ((rz (+ z0 136f0)) (rad 28f0))
               (dotimes (si 6)
                 (let* ((a0 (+ (* -1.1f0 ang0) (* (float si 1f0) 1.0471976f0)))
                        (a1 (+ (* -1.1f0 ang0) (* (float (1+ si) 1f0) 1.0471976f0))))
                   (r:draw-line-3d surf *tex-cloth*
                                   (+ wx (* rad (cos a0))) (+ wyw (* rad (sin a0))) rz
                                   (+ wx (* rad (cos a1))) (+ wyw (* rad (sin a1))) rz
                                   5.5f0 248 148 58)))))
            (:marsh-starseers
             ;; Floating Star-Astrolabe Ring: counter-tilted bronze armillary rings around a jade star crystal!
             (r:draw-box  surf *tex-stone* wx wyw (+ z0 88f0) 26f0 24f0 14f0 176 196 188)
             (r:draw-box  surf *tex-cloth* wx wyw (+ z0 102f0) 12f0 12f0 18f0 74 176 164)
             (r:draw-cone surf *tex-cloth* wx wyw (+ z0 120f0) 10f0 22f0 126 232 218)
             (let ((rz (+ z0 128f0)) (rad 30f0))
               (dotimes (si 6)
                 (let* ((a0 (+ ang0 (* (float si 1f0) 1.0471976f0)))
                        (a1 (+ ang0 (* (float (1+ si) 1f0) 1.0471976f0)))
                        (b0 (+ (* -0.9f0 ang0) (* (float si 1f0) 1.0471976f0)))
                        (b1 (+ (* -0.9f0 ang0) (* (float (1+ si) 1f0) 1.0471976f0))))
                   (r:draw-line-3d surf *tex-cloth*
                                   (+ wx (* rad (cos a0))) (+ wyw (* rad 0.75f0 (sin a0))) (+ rz (* 12f0 (sin a0)))
                                   (+ wx (* rad (cos a1))) (+ wyw (* rad 0.75f0 (sin a1))) (+ rz (* 12f0 (sin a1)))
                                   5.0f0 236 204 108)
                   (r:draw-line-3d surf *tex-cloth*
                                   (+ wx (* rad 0.75f0 (cos b0))) (+ wyw (* rad (sin b0))) (+ rz (* -12f0 (cos b0)))
                                   (+ wx (* rad 0.75f0 (cos b1))) (+ wyw (* rad (sin b1))) (+ rz (* -12f0 (cos b1)))
                                   4.5f0 112 224 212)))))
            (t
             ;; River-Dynasty Jade Celestial Pagoda Crown: double upturned jade eaves + golden finial & halo!
             (r:draw-box  surf *tex-cloth* wx wyw (+ z0 90f0) 26f0 24f0 12f0 232 190 92)
             (r:draw-cone surf *tex-roof*  wx wyw (+ z0 102f0) 24f0 16f0 64 138 118)
             (r:draw-box  surf *tex-cloth* wx wyw (+ z0 112f0) 14f0 14f0 12f0 242 204 104)
             (r:draw-cone surf *tex-cloth* wx wyw (+ z0 124f0) 14f0 36f0 248 214 108)
             (let ((rz (+ z0 128f0)) (rad 30f0))
               (dotimes (si 6)
                 (let* ((a0 (+ ang0 (* (float si 1f0) 1.0471976f0)))
                        (a1 (+ ang0 (* (float (1+ si) 1f0) 1.0471976f0))))
                   (r:draw-line-3d surf *tex-cloth*
                                   (+ wx (* rad (cos a0))) (+ wyw (* rad (sin a0))) rz
                                   (+ wx (* rad (cos a1))) (+ wyw (* rad (sin a1))) rz
                                   6f0 250 218 112)))))))))
    ;; Coastal / River Port Harbor Pier, Moored Cargo Skiff & Tall Waterfront Lighthouse Beacon!
    (when (s:city-port-p c)
      (let ((blk-p (s:city-port-blockaded-p camp c)))
        (r:draw-box surf *tex-wood* (- wx 56f0) (+ wy 32f0) (+ z0 2f0) 26f0 46f0 8f0 132 98 66)
        ;; Wrought-iron Harbor Pier Brazier illuminating the pier & moored merchant junk!
        (r:draw-box surf *tex-rock* (- wx 48f0) (+ wy 14f0) (+ z0 10f0) 6f0 6f0 12f0 74 78 82)
        (r:sprite surf *tex-mist* (- wx 48f0) (+ wy 14f0) (+ z0 25f0)
                  (+ 22f0 (* 3f0 (sin (+ (* anim-phase 7.5f0) (* 0.03f0 wx))))) 255 186 78 :mode :add :alpha 180)
        ;; Bobbing moored Crimson-Gold Imperial Merchant Junk with bow lantern beside Harbor Pier!
        (let ((jbob (* 1.6f0 (sin (+ (* anim-phase 3.0f0) (* 0.02f0 wx))))))
          (r:draw-box surf *tex-wood*  (- wx 34f0) (+ wy 56f0) (+ z0 2f0 jbob) 28f0 11f0 7f0 116 82 52)
          (r:draw-box surf *tex-cloth* (- wx 42f0) (+ wy 56f0) (+ z0 9f0 jbob) 10f0 9f0 8f0 176 54 42)
          (r:draw-box surf *tex-cloth* (- wx 32f0) (+ wy 56f0) (+ z0 9f0 jbob) 4f0 14f0 24f0 238 226 196)
          (r:draw-box surf *tex-cloth* (- wx 32f0) (+ wy 56f0) (+ z0 31f0 jbob) 4f0 14f0 3f0 238 198 92)
          (r:sprite   surf *tex-mist*  (- wx 20f0) (+ wy 56f0) (+ z0 13f0 jbob) 18f0 255 204 94 :mode :add :alpha 185))
        ;; Tall whitewashed stone lighthouse tower + lacquer cap + warm beacon (or Crimson Blockade Alarm!)
        (r:draw-box surf *tex-stone* (- wx 66f0) (+ wy 42f0) (+ z0 8f0) 14f0 14f0 50f0 214 206 186)
        (r:draw-cone surf *tex-roof* (- wx 66f0) (+ wy 42f0) (+ z0 58f0) 13f0 14f0 168 62 48)
        (if blk-p
            (let ((pulse (+ 34f0 (* 8f0 (sin (* anim-phase 6f0))))))
              ;; Floating timber harbor boom chain & pulsing crimson blockade alarm beacon!
              (r:draw-line-3d surf *tex-wood* (- wx 72f0) (+ wy 62f0) (+ z0 5f0) (- wx 18f0) (+ wy 68f0) (+ z0 5f0) 6f0 164 68 52)
              (r:sprite surf *tex-mist* (- wx 66f0) (+ wy 42f0) (+ z0 72f0) pulse 252 68 52 :mode :add :alpha 230))
            (progn
              ;; Rotating warm golden Lighthouse sweeping beam cones across the harbor water!
              (let* ((lx (- wx 66f0)) (ly (+ wy 42f0)) (lz (+ z0 68f0))
                     (bang (+ (* anim-phase 0.9f0) (* 0.015f0 wx)))
                     (bx (* 94f0 (cos bang))) (by (* 94f0 (sin bang))))
                (r:streak surf *tex-mist* lx ly lz (+ lx bx) (+ ly by) (- lz 14f0) 6f0 36f0 255 216 120 :mode :add :alpha 108)
                (r:streak surf *tex-mist* lx ly lz (- lx bx) (- ly by) (- lz 14f0) 6f0 30f0 255 204 108 :mode :add :alpha 82))
              (r:sprite surf *tex-mist* (- wx 66f0) (+ wy 42f0) (+ z0 70f0) 38f0 255 206 96 :mode :add :alpha 215)))))
    ;; Imperial Metropolis (Pop >= 9) Gilded Courtyard Bell-Tower Pavilion!
    (when (>= (s:city-pop c) 9)
      (let ((mx (+ wx 52f0)) (my (+ wy 32f0)))
        (r:draw-box  surf *tex-stone* mx my (+ z0 2f0)  22f0 22f0 8f0  168 164 150)
        (r:draw-box  surf *tex-cloth* mx my (+ z0 10f0) 16f0 16f0 16f0 164 52 40)
        (r:draw-box  surf *tex-cloth* mx my (+ z0 13f0) 8f0  8f0  10f0 226 188 86)
        (r:draw-cone surf *tex-roof*  mx my (+ z0 26f0) 17f0 13f0 218 176 74)
        (r:sprite    surf *tex-mist*  mx my (+ z0 18f0) 24f0 255 210 104 :mode :add :alpha 155)))
    ;; Besieged City: timber siege mantlets, flanking siege camp pavilions, flickering fire braziers & rising smoke!
    (when (plusp (s:city-besieged-turns c))
      (let ((flk (* 14f0 (sin (+ (* anim-phase 7f0) (* 0.02f0 wx))))))
        ;; Flanking timber siege mantlets
        (r:draw-box surf *tex-wood* (- wx 58f0) (+ wy 26f0) (+ z0 2f0) 10f0 30f0 16f0 112 78 48)
        (r:draw-box surf *tex-wood* (+ wx 58f0) (+ wy 26f0) (+ z0 2f0) 10f0 30f0 16f0 112 78 48)
        ;; Conical siege encampment command pavilions
        (r:draw-box surf *tex-cloth* (- wx 56f0) (- wy 24f0) (+ z0 2f0) 20f0 20f0 12f0 132 58 46)
        (r:draw-cone surf *tex-cloth* (- wx 56f0) (- wy 24f0) (+ z0 14f0) 16f0 14f0 164 66 50)
        (r:draw-box surf *tex-cloth* (+ wx 56f0) (- wy 24f0) (+ z0 2f0) 18f0 18f0 11f0 124 54 44)
        (r:draw-cone surf *tex-cloth* (+ wx 56f0) (- wy 24f0) (+ z0 13f0) 14f0 13f0 156 62 48)
        ;; Warm flickering siege firelight & rising billowing smoke plumes
        (r:sprite surf *tex-mist* (- wx 46f0) (+ wy 32f0) (+ z0 18f0) (+ 34f0 (* 0.4f0 flk)) 255 154 62 :mode :add :alpha 210)
        (r:sprite surf *tex-mist* (+ wx 46f0) (+ wy 32f0) (+ z0 18f0) (+ 32f0 (* -0.4f0 flk)) 255 142 54 :mode :add :alpha 200)
        (r:sprite surf *tex-mist* (- wx 16f0) (+ wy 12f0) (+ z0 56f0 (* 14f0 (mod anim-phase 2f0))) 66f0 228 112 58 :mode :mix :alpha 188)
        (r:sprite surf *tex-mist* (+ wx 14f0) (- wy 10f0) (+ z0 72f0 (* 12f0 (mod (+ anim-phase 1f0) 2f0))) 58f0 142 126 116 :mode :mix :alpha 165)
        ;; Siege Breaching Sap Earthworks, Timber Gabion Trench & Sapped Wall Fracture Cracks (Siege T2+)!
        (when (>= (s:city-besieged-turns c) 2)
          (r:draw-box surf *tex-rock* (- wx 22f0) (+ wy 56f0) (+ z0 1f0) 26f0 10f0 6f0 74 58 44)
          (r:draw-box surf *tex-wood* (- wx 32f0) (+ wy 56f0) (+ z0 3f0) 4f0 10f0 11f0 116 82 52)
          (r:draw-box surf *tex-wood* (- wx 12f0) (+ wy 56f0) (+ z0 3f0) 4f0 10f0 11f0 116 82 52)
          (r:draw-box surf *tex-rock* (+ wx 18f0) (+ wy 52f0) (+ z0 1f0) 14f0 10f0 7f0 96 92 86)
          (r:draw-line-3d surf *tex-rock* (- wx 8f0) (+ wy 47f0) (+ z0 6f0) (+ wx 4f0) (+ wy 47f0) (+ z0 24f0) 4.5f0 36 32 30)
          (r:sprite surf *tex-mist* (- wx 22f0) (+ wy 54f0) (+ z0 14f0) 20f0 255 164 62 :mode :add :alpha 195))))
    ;; Tall fluttering faction war-standard, Lv.2+ Heraldic Gatehouse Banners & warm gatehouse lantern glow!
    (r:with-z-bias (surf -30f0)
      (when (>= (s:city-wall-level c) 2)
        ;; Twin vertical heraldic silk gatehouse banners flanking the citadel archway
        (r:draw-box surf *tex-cloth* (- wx 17f0) (+ wy 47f0) (+ z0 12f0 (* 0.35f0 wave)) 6f0 3f0 22f0 cr cg cb)
        (r:draw-box surf *tex-cloth* (- wx 17f0) (+ wy 47.5f0) (+ z0 12f0 (* 0.35f0 wave)) 6f0 3f0 4f0 242 204 98)
        (r:draw-box surf *tex-cloth* (+ wx 17f0) (+ wy 47f0) (+ z0 12f0 (* -0.35f0 wave)) 6f0 3f0 22f0 cr cg cb)
        (r:draw-box surf *tex-cloth* (+ wx 17f0) (+ wy 47.5f0) (+ z0 12f0 (* -0.35f0 wave)) 6f0 3f0 4f0 242 204 98))
      (r:draw-box surf *tex-wood* (+ wx 34f0) (- wy 24f0) (+ z0 8f0 wh) 4f0 4f0 64f0 122 96 68)
      (r:draw-box surf *tex-cloth* (+ wx 50f0) (- wy 24f0) (+ z0 42f0 wh wave) 30f0 4f0 22f0 cr cg cb)
      (r:sprite surf *tex-mist* wx (+ wy 48f0) (+ z0 24f0) 30f0 250 186 82 :mode :add :alpha 165)
      ;; Winter Hearth Chimney Smoke rising peacefully above settled commandery cities
      (when (and (eq (s:camp-season camp) :winter) (zerop (s:city-besieged-turns c)))
        (let ((sm (mod anim-phase 2f0)))
          (r:sprite surf *tex-mist* (- wx 14f0) (- wy 12f0) (+ z0 62f0 (* 14f0 sm)) 36f0 226 234 238 :mode :mix :alpha 120)
          (r:sprite surf *tex-mist* (- wx 8f0)  (- wy 16f0) (+ z0 80f0 (* 12f0 (mod (+ anim-phase 1f0) 2f0))) 42f0 218 228 234 :mode :mix :alpha 95)))
      ;; Imperial Festival: vermilion-gold silk lantern garlands & floating Kongming paper sky-lanterns!
      (when (s:city-festival-p camp c)
        (let ((gz (+ z0 wh 26f0)))
          (r:draw-line-3d surf *tex-cloth* (- wx 42f0) (+ wy 38f0) gz (+ wx 42f0) (+ wy 38f0) gz 4f0 232 68 48)
          (dotimes (li 4)
            (let* ((fl (float li 1f0))
                   (phase (mod (+ (* anim-phase 0.45f0) (* fl 0.25f0)) 1f0))
                   (ang (+ (* anim-phase 0.8f0) (* fl 1.57f0)))
                   (lx (+ wx (* (+ 22f0 (* 18f0 phase)) (cos ang))))
                   (ly (+ wy (* (+ 18f0 (* 14f0 phase)) (sin ang))))
                   (lz (+ z0 wh 44f0 (* 78f0 phase))))
              ;; Miniature floating glowing paper Kongming lantern body + warm amber-gold halo!
              (r:draw-box surf *tex-cloth* lx ly lz 6f0 6f0 9f0 250 184 74)
              (r:sprite surf *tex-mist* lx ly (+ lz 4f0) 24f0 255 198 86 :mode :add :alpha 195)))))
      (when (s:city-wonder-p c)
        (case cid
          (:mountain-smiths
           (r:sprite surf *tex-mist* wx (- wy 6f0) (+ z0 138f0) 64f0 255 154 64 :mode :add :alpha 205))
          (:marsh-starseers
           (r:sprite surf *tex-mist* wx (- wy 6f0) (+ z0 128f0) 66f0 116 238 224 :mode :add :alpha 205))
          (t
           (r:sprite surf *tex-mist* wx (- wy 6f0) (+ z0 128f0) 64f0 254 218 112 :mode :add :alpha 195)))))))

(defparameter *army-squad-offs* '((-24f0 . -14f0) (22f0 . -14f0) (-18f0 . 18f0) (20f0 . 16f0)))

(defun draw-army-3d (surf wx wy z0 a camp anim-phase)
  "Sculpted low-poly Banner Army showing real Era 1-4 squad types, fluttering standard & warm torches."
  (let* ((h (s:find-house camp (s:army-house-id a)))
         (col (d:culture-color (d:find-culture (s:house-culture-id h))))
         (cr (first col)) (cg (second col)) (cb (third col))
         (bob (* 3.5f0 (sin (+ (* anim-phase 6f0) (* 0.01f0 wx))))))
    (cond
      ;; Embarked River Barge / War-Junk with upturned prow, stern lacquer cabin, bamboo-battened sail & wake ripples!
      ((s:army-embarked-p a)
       (let ((wake (* 12f0 (mod anim-phase 1.5f0))))
         ;; Hull, upturned bronze-trimmed prow & raised stern deckhouse with lacquer roof
         (r:draw-box surf *tex-wood* wx wy (+ z0 4f0 bob) 78f0 30f0 14f0 124 88 58)
         (r:draw-box surf *tex-wood* (+ wx 36f0) wy (+ z0 11f0 bob) 18f0 20f0 12f0 146 106 66)
         (r:draw-box surf *tex-rock* (+ wx 44f0) wy (+ z0 17f0 bob) 8f0 14f0 6f0 226 188 92)
         (r:draw-box surf *tex-wood* (- wx 30f0) wy (+ z0 12f0 bob) 24f0 24f0 16f0 112 78 52)
         (r:draw-cone surf *tex-roof* (- wx 30f0) wy (+ z0 28f0 bob) 19f0 10f0 164 58 46)
         ;; Mainmast, gilded finial, cream parchment sail with 3 bamboo battens & fluttering faction pennant
         (r:draw-box surf *tex-wood* (+ wx 2f0) wy (+ z0 18f0 bob) 5f0 5f0 66f0 104 76 50)
         (r:draw-cone surf *tex-rock* (+ wx 2f0) wy (+ z0 84f0 bob) 7f0 9f0 238 198 94)
         (r:draw-box surf *tex-cloth* (+ wx 10f0) wy (+ z0 30f0 bob) 6f0 46f0 40f0 232 220 192)
         (r:draw-box surf *tex-wood* (+ wx 11f0) wy (+ z0 39f0 bob) 7f0 48f0 3f0 108 82 54)
         (r:draw-box surf *tex-wood* (+ wx 11f0) wy (+ z0 50f0 bob) 7f0 48f0 3f0 108 82 54)
         (r:draw-box surf *tex-wood* (+ wx 11f0) wy (+ z0 61f0 bob) 7f0 48f0 3f0 108 82 54)
         (r:draw-box surf *tex-cloth* (+ wx 18f0) wy (+ z0 68f0 (* 1.4f0 bob)) 28f0 4f0 14f0 cr cg cb)
         (r:draw-box surf *tex-cloth* (+ wx 18f0) wy (+ z0 68f0 (* 1.4f0 bob)) 28f0 5f0 3f0 238 198 94)
         ;; Warm stern lantern glow & animated white-water hull wake ripples
         (r:sprite surf *tex-mist* (- wx 42f0) wy (+ z0 26f0 bob) 24f0 255 196 86 :mode :add :alpha 195)
         (r:sprite surf *tex-mist* (- wx 44f0 wake) (- wy 12f0) (+ z0 3f0) 24f0 206 238 236 :mode :mix :alpha 145)
         (r:sprite surf *tex-mist* (- wx 48f0 wake) (+ wy 12f0) (+ z0 3f0) 22f0 198 232 232 :mode :mix :alpha 135)))
      ;; Settler Expedition (covered canvas wain + escort + lantern)
      ((eq (s:army-kind a) :settler)
       (r:draw-box surf *tex-wood* wx wy (+ z0 2f0) 52f0 28f0 14f0 124 94 64)
       (r:draw-box surf *tex-cloth* wx wy (+ z0 16f0) 46f0 26f0 24f0 232 220 194)
       (r:draw-cone surf *tex-cloth* wx wy (+ z0 40f0) 22f0 10f0 218 204 176)
       (r:draw-box surf *tex-cloth* (+ wx 32f0) (+ wy 10f0) z0 10f0 10f0 22f0 cr cg cb)
       (r:draw-box surf *tex-skin*  (+ wx 32f0) (+ wy 10f0) (+ z0 22f0) 8f0 8f0 8f0 220 190 156))
      ;; Banner Army (distinct Era 1-4 squad silhouettes + raised spears + tall banner + flickering torch)
      (t
       (let ((sq (s:army-squads a)))
         (loop for uid in sq for off in *army-squad-offs*
               for ud = (or (d:find-unit uid) (first d:*unit-defs*))
               for era = (d:unit-era ud)
               for sx = (+ wx (car off)) for sy = (+ wy (cdr off)) do
           (case (d:unit-arm ud)
             (:cavalry
              ;; Armored warhorse torso + raised neck/head + rider + tall cavalry lance & pennant!
              (r:draw-box surf *tex-wood*  sx sy z0 24f0 10f0 14f0
                          (if (>= era 2) 144 132) (if (>= era 2) 148 98) (if (>= era 2) 156 68))
              (r:draw-box surf *tex-wood*  (+ sx 11f0) sy (+ z0 10f0) 8f0 7f0 11f0
                          (if (>= era 2) 136 122) (if (>= era 2) 140 90) (if (>= era 2) 148 62))
              (when (>= era 3)
                (r:draw-box surf *tex-rock* sx sy (+ z0 6f0) 25f0 11f0 5f0 226 188 92))
              (r:draw-box surf *tex-cloth* sx sy (+ z0 14f0) 10f0 10f0 16f0 cr cg cb)
              (r:draw-box surf *tex-skin*  sx sy (+ z0 30f0) 7f0 7f0 7f0 218 188 154)
              (r:draw-box surf *tex-wood*  (+ sx 5f0) (+ sy 5f0) (+ z0 14f0) 2f0 2f0 36f0 148 120 82)
              (r:draw-box surf *tex-cloth* (+ sx 10f0) (+ sy 5f0) (+ z0 40f0) 9f0 2f0 7f0 cr cg cb))
             (:siege
              (cond
                ((eq uid :bombard)
                 ;; Era 4 Cast-Bronze Bombard on heavy oak carriage + glowing matchlock fuse!
                 (r:draw-box surf *tex-wood* sx sy z0 26f0 14f0 9f0 118 84 52)
                 (r:draw-box surf *tex-rock* (+ sx 5f0) sy (+ z0 9f0) 28f0 9f0 9f0 206 164 78)
                 (r:draw-box surf *tex-rock* (+ sx 16f0) sy (+ z0 8f0) 4f0 11f0 11f0 236 196 96)
                 (r:sprite surf *tex-mist* (+ sx 20f0) sy (+ z0 14f0) 18f0 255 178 68 :mode :add :alpha 185))
                ((eq uid :trebuchet)
                 ;; Era 3 Counterweight Trebuchet: A-frame timber trestle, angled throwing arm & counterweight box!
                 (r:draw-box surf *tex-wood* sx sy z0 28f0 16f0 7f0 124 90 58)
                 (r:draw-box surf *tex-wood* sx (- sy 6f0) (+ z0 7f0) 5f0 4f0 28f0 132 98 64)
                 (r:draw-box surf *tex-wood* sx (+ sy 6f0) (+ z0 7f0) 5f0 4f0 28f0 132 98 64)
                 (r:draw-line-3d surf *tex-wood* (- sx 14f0) sy (+ z0 42f0) (+ sx 12f0) sy (+ z0 18f0) 4f0 146 112 72)
                 (r:draw-box surf *tex-rock* (+ sx 10f0) sy (+ z0 10f0) 10f0 10f0 10f0 118 122 128)
                 (r:sprite surf *tex-mist* (- sx 14f0) sy (+ z0 44f0) 15f0 255 162 62 :mode :add :alpha 165))
                (t
                 ;; Era 1-2 Timber Battering Ram: wheeled canopy roof + bronze-capped swinging ram beam!
                 (r:draw-box surf *tex-wood* sx sy z0 26f0 16f0 18f0 130 96 64)
                 (r:draw-cone surf *tex-roof* sx sy (+ z0 18f0) 18f0 10f0 84 68 52)
                 (r:draw-box surf *tex-wood* (+ sx 6f0) sy (+ z0 6f0) 26f0 6f0 6f0 112 78 48)
                 (r:draw-box surf *tex-rock* (+ sx 19f0) sy (+ z0 5f0) 6f0 8f0 8f0 222 184 92))))
             (:ritualist
              (r:draw-box surf *tex-cloth* sx sy z0 12f0 12f0 26f0 72 136 122)
              (r:draw-cone surf *tex-cloth* sx sy (+ z0 26f0) 9f0 12f0 46 54 56)
              (when (>= era 3)
                (r:sprite surf *tex-mist* sx sy (+ z0 42f0) 22f0 136 244 218 :mode :add :alpha 185)))
             (t
              (r:draw-box surf *tex-cloth* sx sy z0 13f0 13f0 24f0 cr cg cb)
              (when (>= era 3)
                (r:draw-box surf *tex-rock* sx sy (+ z0 10f0) 14f0 14f0 8f0 224 186 92))
              (r:draw-box surf *tex-skin*  sx sy (+ z0 24f0) 9f0 9f0 9f0 220 190 156)
              ;; Shield + upright spear/pike
              (r:draw-box surf *tex-stone* (+ sx 7f0) sy (+ z0 6f0) 4f0 11f0 16f0
                          (if (>= era 3) 212 176) (if (>= era 3) 184 154) (if (>= era 3) 104 112))
              (r:draw-box surf *tex-wood*  (- sx 7f0) sy (+ z0 4f0) 2f0 2f0 42f0 146 120 84)))))
       ;; Tall command standard + gilded bronze finial + gold trim stripe + warm flickering torch sprite
       (let ((oath-p (s:army-oath-bonus-p camp a)))
         ;; Entrenched Field Camp: 3D octagonal timber log palisade ring + sharpened corner stakes + glowing camp watch-fire!
         (when (s:army-entrenched-p a)
           (let ((prad 48f0))
             (dotimes (pi-i 6)
               (let* ((pi-j (if (= pi-i 5) 0 (1+ pi-i)))
                      (x0 (+ wx (* prad (aref r:*hex-cos* pi-i))))
                      (y0 (+ wy (* prad (aref r:*hex-sin* pi-i))))
                      (x1 (+ wx (* prad (aref r:*hex-cos* pi-j))))
                      (y1 (+ wy (* prad (aref r:*hex-sin* pi-j)))))
                 (r:draw-line-3d surf *tex-wood* x0 y0 (+ z0 9f0) x1 y1 (+ z0 9f0) 8f0 134 98 62)
                 (r:draw-box surf *tex-wood* x0 y0 z0 6f0 6f0 18f0 112 80 50)))
             ;; Glowing camp watch-fire brazier & flickering amber flame at the south gate!
             (r:draw-box surf *tex-stone* wx (+ wy 34f0) z0 11f0 11f0 6f0 96 92 86)
             (r:sprite surf *tex-mist* wx (+ wy 34f0) (+ z0 14f0 (* 2.5f0 (sin (* anim-phase 7f0))))
                       26f0 255 164 62 :mode :add :alpha 210)))
         (r:draw-box surf *tex-wood* wx wy z0 5f0 5f0 82f0 118 92 66)
         (r:draw-cone surf *tex-rock* wx wy (+ z0 82f0) 7f0 10f0 238 198 94)
         (r:draw-box surf *tex-cloth* (+ wx 18f0) wy (+ z0 52f0 bob) 32f0 5f0 24f0 cr cg cb)
         (r:draw-box surf *tex-cloth* (+ wx 18f0) wy (+ z0 52f0 bob) 32f0 6f0 5f0 238 198 94)
         ;; Sworn Brotherhood Banners carry Twin Golden Oath Streamers & warm ceremonial aura!
         (when oath-p
           (r:draw-box surf *tex-cloth* (- wx 12f0) wy (+ z0 66f0 (* -0.8f0 bob)) 20f0 4f0 6f0 248 214 104)
           (r:draw-box surf *tex-ice*   (- wx 10f0) wy (+ z0 58f0 (* -0.6f0 bob)) 16f0 4f0 5f0 114 236 210)
           (r:sprite surf *tex-mist* wx wy (+ z0 84f0) 34f0 252 216 104 :mode :add :alpha 165))
         ;; Forced March Stance: blazing vanguard/rear march torches, speed chevron streamer & swirling road dust!
         (when (s:army-forced-march-p a)
           (let ((flick (* 2.5f0 (sin (+ (* anim-phase 9.5f0) (* 0.05f0 wx))))))
             (r:draw-box surf *tex-wood* (+ wx 26f0) (+ wy 16f0) z0 3f0 3f0 34f0 112 78 48)
             (r:draw-box surf *tex-wood* (- wx 26f0) (- wy 14f0) z0 3f0 3f0 34f0 112 78 48)
             (r:sprite surf *tex-mist* (+ wx 26f0) (+ wy 16f0) (+ z0 36f0 flick) 28f0 255 154 52 :mode :add :alpha 215)
             (r:sprite surf *tex-mist* (- wx 26f0) (- wy 14f0) (+ z0 36f0 (- flick)) 26f0 255 168 62 :mode :add :alpha 205)
             (r:draw-box surf *tex-cloth* (- wx 16f0) wy (+ z0 44f0 (* 0.9f0 bob)) 24f0 4f0 8f0 238 118 46)
             (r:sprite surf *tex-mist* (- wx 24f0) (+ wy 8f0) (+ z0 10f0) 26f0 202 186 154 :mode :mix :alpha 118)))
         (let ((dusk-p (member (s:camp-season camp) '(:autumn :winter))))
           (r:sprite surf *tex-mist* (- wx 16f0) (+ wy 22f0) (+ z0 24f0)
                     (if dusk-p 34f0 26f0) 248 182 78 :mode :add :alpha (if dusk-p 215 180))))))))

(defun draw-supply-caravan-3d (surf camp a anim-phase q0 q1 r0 r1)
  "Bold Emergent Addition #2: visible miniature 3D Grain Supply Caravans (ox-carts on roads,
   grain skiffs on rivers) gliding along active supply tethers—or smoking overturned carts when cut!"
  (let* ((wm (s:camp-map camp))
         (path (s:army-supply-path a))
         (n (length path)))
    (cond
      ((and (>= n 2) (plusp (s:army-supply a)))
       ;; Animate 1-2 grain caravans sliding along the active supply route from Granary -> Banner
       (let* ((segs (1- n))
              (tpos (mod (+ (* anim-phase 0.55f0) (* 0.37f0 (float (s:army-id a) 1f0))) (float segs 1f0)))
              (si (min (1- segs) (floor tpos)))
              (frac (- tpos (float si 1f0)))
              (p0 (nth si path))
              (p1 (nth (1+ si) path)))
         (when (and (<= q0 (car p0) q1) (<= r0 (cdr p0) r1))
           (multiple-value-bind (x0 y0) (hex-world-xy (car p0) (cdr p0))
             (multiple-value-bind (x1 y1) (hex-world-xy (car p1) (cdr p1))
               (let* ((cx (+ x0 (* (- x1 x0) frac)))
                      (cy (+ y0 (* (- y1 y0) frac)))
                      (hx (w:hex-at wm (car p0) (cdr p0)))
                      (z0 (hex-top-z hx))
                      (water-p (member (w:hex-terrain hx) '(:river :sea))))
                 (let ((dusk-p (member (s:camp-season camp) '(:autumn :winter))))
                   (if water-p
                       ;; Miniature Grain River Skiff with reed sail, golden rice sacks & dusk bow-lantern!
                       (progn
                         (r:draw-box surf *tex-wood* cx cy (+ z0 3f0) 34f0 16f0 8f0 128 96 64)
                         (r:draw-box surf *tex-wheat* cx cy (+ z0 11f0) 18f0 12f0 9f0 226 196 112)
                         (r:draw-box surf *tex-cloth* (+ cx 6f0) cy (+ z0 14f0) 4f0 18f0 20f0 232 222 194)
                         (when dusk-p
                           (r:sprite surf *tex-mist* (- cx 14f0) cy (+ z0 14f0) 24f0 255 198 88 :mode :add :alpha 205)))
                       ;; Miniature Ox-Cart Grain Caravan with warm escort lantern (intensified in Autumn/Winter)!
                       (progn
                         (r:draw-box surf *tex-wood* cx cy (+ z0 3f0) 26f0 16f0 9f0 122 88 58)
                         (r:draw-box surf *tex-wheat* cx cy (+ z0 12f0) 22f0 14f0 10f0 224 192 108)
                         (r:draw-box surf *tex-wood* (+ cx 18f0) cy (+ z0 2f0) 12f0 8f0 10f0 106 82 62)
                         (r:sprite surf *tex-mist* (- cx 10f0) cy (+ z0 22f0)
                                   (if dusk-p 28f0 18f0) 254 198 88 :mode :add :alpha (if dusk-p 220 185)))))))))))
      ;; Supply Tether CUT: overturned cart & rising crimson smoke wisps beside starving Banner!
      ((and (zerop (s:army-supply a))
            (<= q0 (s:army-q a) q1) (<= r0 (s:army-r a) r1))
       (multiple-value-bind (ax ay) (hex-world-xy (s:army-q a) (s:army-r a))
         (let ((z0 (hex-top-z (w:hex-at wm (s:army-q a) (s:army-r a)))))
           (r:draw-box surf *tex-wood* (+ ax 34f0) (+ ay 22f0) (+ z0 2f0) 22f0 12f0 7f0 86 58 40)
           (r:sprite surf *tex-mist* (+ ax 34f0) (+ ay 22f0) (+ z0 24f0 (* 8f0 (mod anim-phase 2f0)))
                     42f0 232 82 54 :mode :mix :alpha 190)))))))

(defun draw-silk-caravan-pair (surf wm c1 c2 anim-phase seed-f q0 q1 r0 r1)
  "Zero-alloc helper drawing one golden-canopied Silk Road Merchant Carriage / River Sampan between C1 & C2."
  (multiple-value-bind (x0 y0) (hex-world-xy (s:city-q c1) (s:city-r c1))
    (multiple-value-bind (x1 y1) (hex-world-xy (s:city-q c2) (s:city-r c2))
      (let* ((raw (mod (+ (* anim-phase 0.085f0) seed-f) 2f0))
             (frac (if (> raw 1f0) (- 2f0 raw) raw))
             (cx (+ x0 (* (- x1 x0) frac)))
             (cy (+ y0 (* (- y1 y0) frac))))
        (multiple-value-bind (hq hr) (world-xy-to-hex wm cx cy)
          (when (and (<= q0 hq q1) (<= r0 hr r1))
            (let* ((hx (w:hex-at wm hq hr))
                   (z0 (hex-top-z hx))
                   (water-p (member (w:hex-terrain hx) '(:river :sea))))
              (if water-p
                  ;; Gold-trimmed Silk River Sampan with crimson awning & warm lantern!
                  (progn
                    (r:draw-box surf *tex-wood*  cx cy (+ z0 3f0) 30f0 14f0 7f0 132 94 58)
                    (r:draw-box surf *tex-cloth* cx cy (+ z0 10f0) 18f0 12f0 9f0 186 58 46)
                    (r:draw-box surf *tex-cloth* cx cy (+ z0 19f0) 19f0 13f0 3f0 244 206 96)
                    (r:sprite surf *tex-mist* (+ cx 14f0) cy (+ z0 16f0) 18f0 255 212 98 :mode :add :alpha 190))
                  ;; Gilded Silk Road Merchant Carriage with brocade canopy & pack ox!
                  (progn
                    (r:draw-box surf *tex-wood*  cx cy (+ z0 3f0) 24f0 14f0 8f0 126 88 56)
                    (r:draw-box surf *tex-cloth* cx cy (+ z0 11f0) 20f0 13f0 11f0 184 56 44)
                    (r:draw-box surf *tex-cloth* cx cy (+ z0 22f0) 22f0 15f0 3f0 246 210 98)
                    (r:draw-box surf *tex-wood*  (+ cx 16f0) cy (+ z0 2f0) 10f0 7f0 9f0 112 86 64)
                    (r:sprite surf *tex-mist* (- cx 10f0) cy (+ z0 24f0) 18f0 255 212 98 :mode :add :alpha 190))))))))))

(defun draw-silk-caravans-3d (surf camp anim-phase q0 q1 r0 r1)
  "Render zero-alloc living Silk Road Merchant Caravans linking domestic & allied/trading cities."
  (let* ((wm (s:camp-map camp))
         (pid (s:house-id (s:player-house camp)))
         (pcap nil)
         (idx 0))
    (dolist (c (s:camp-cities camp))
      (when (eql (s:city-house-id c) pid)
        (if (null pcap)
            (setf pcap c)
            (progn
              (draw-silk-caravan-pair surf wm pcap c anim-phase (* 0.37f0 (float idx 1f0)) q0 q1 r0 r1)
              (incf idx)))))
    (when pcap
      (dolist (rh (s:camp-houses camp))
        (let ((rhid (s:house-id rh)))
          (when (and (not (eql rhid pid))
                     (member (s:house-treaty-with camp pid rhid) '(:trade :alliance :vassal)))
            (let ((rcap nil))
              (dolist (c (s:camp-cities camp))
                (when (eql (s:city-house-id c) rhid) (setf rcap c) (return)))
              (when rcap
                (draw-silk-caravan-pair surf wm pcap rcap anim-phase (* 0.53f0 (float idx 1f0)) q0 q1 r0 r1)
                (incf idx)))))))))

(defun draw-seasonal-weather (surf cx cy season anim-phase &optional omen)
  "Lightweight 0 B/frame 3D atmospheric weather & Celestial Omen particles across Overland & Battle Arenas."
  (case season
    (:spring
     (dotimes (i 14)
       (let* ((px (+ cx (- (mod (* (+ i 3) 271) 1400) 700)))
              (py (+ cy (- (mod (* (+ i 7) 193) 1200) 600)))
              (pz (- 420f0 (mod (+ (* i 43) (* anim-phase 260f0)) 380f0))))
         (r:streak surf *tex-ice* px py pz (+ px 14f0) py (- pz 36f0) 3f0 2f0 184 218 214 :mode :mix :alpha 105)))
     ;; Delicate drifting Spring peach-blossom petals!
     (dotimes (i 8)
       (let* ((px (+ cx (- (mod (+ (* i 313) (round (* anim-phase 62f0))) 1400) 700)))
              (py (+ cy (- (mod (* (+ i 13) 227) 1200) 600)))
              (pz (- 340f0 (mod (+ (* i 47) (* anim-phase 48f0)) 300f0))))
         (r:sprite surf *tex-mist* px py pz 13f0 246 196 206 :mode :mix :alpha 175))))
    (:summer
     ;; Warm drifting Summer golden-jade fireflies hovering lazily above lush antiquity valleys!
     (dotimes (i 18)
       (let* ((fi (float i 1f0))
              (ph (+ (* anim-phase 1.35f0) (* fi 1.17f0)))
              (bx (+ cx (float (- (mod (* (+ i 5) 257) 1360) 680) 1f0)))
              (by (+ cy (float (- (mod (* (+ i 9) 197) 1140) 570) 1f0)))
              (px (+ bx (* 34f0 (cos ph))))
              (py (+ by (* 26f0 (sin (* ph 0.85f0)))))
              (pz (+ 48f0 (float (mod (* (+ i 3) 29) 88) 1f0) (* 14f0 (sin (+ (* anim-phase 2.4f0) fi)))))
              (pulse (sin (+ (* anim-phase 4.2f0) (* fi 1.9f0))))
              (al (the fixnum (+ 165 (the fixnum (round (* 55f0 pulse))))))
              (sz (+ 13f0 (* 4f0 pulse))))
         (r:sprite surf *tex-mist* px py pz sz
                   (if (evenp i) 254 224) (if (evenp i) 224 246) (if (evenp i) 108 134)
                   :mode :add :alpha al))))
    (:autumn
     (dotimes (i 16)
       (let* ((px (+ cx (- (mod (+ (* i 239) (round (* anim-phase 95f0))) 1400) 700)))
              (py (+ cy (- (mod (* (+ i 5) 181) 1200) 600)))
              (pz (- 360f0 (mod (+ (* i 37) (* anim-phase 70f0)) 320f0))))
         (r:sprite surf *tex-cloth* px py pz 14f0 218 134 58 :mode :mix :alpha 175)))
     ;; Classical Shan-Shui Autumn Migrating Wild Goose V-Formation (5 flapping birds, 0 B/f!)
     (let* ((gx0 (+ cx -240f0 (mod (+ 210f0 (* anim-phase 58f0)) 520f0)))
            (gy0 (+ cy -70f0 (* 40f0 (sin (* anim-phase 0.25f0)))))
            (gz0 165f0))
       (dotimes (gi 5)
         (let* ((rank (floor (1+ gi) 2))
                (side (cond ((zerop gi) 0f0) ((oddp gi) 1f0) (t -1f0)))
                (bx (- gx0 (* (float rank 1f0) 26f0)))
                (by (+ gy0 (* side (float rank 1f0) 22f0)))
                (bz (+ gz0 (* (float rank 1f0) 3f0)))
                (flap (* 8f0 (sin (+ (* anim-phase 6.8f0) (* (float gi 1f0) 0.75f0))))))
           (r:streak surf *tex-cloth* bx by bz (- bx 10f0) (- by 15f0) (+ bz flap) 5.0f0 2.5f0 44 38 34 :mode :mix :alpha 245)
           (r:streak surf *tex-cloth* bx by bz (- bx 10f0) (+ by 15f0) (+ bz flap) 5.0f0 2.5f0 44 38 34 :mode :mix :alpha 245)))))
    (:winter
     (dotimes (i 22)
       (let* ((px (+ cx (- (mod (+ (* i 211) (round (* anim-phase 55f0))) 1500) 750)))
              (py (+ cy (- (mod (* (+ i 11) 173) 1200) 600)))
              (pz (- 400f0 (mod (+ (* i 31) (* anim-phase 85f0)) 360f0))))
         (r:sprite surf *tex-mist* px py pz 16f0 236 246 252 :mode :mix :alpha 185)))))
  ;; Celestial Omen Atmospheric Particle Signatures (0 B/frame across all 5 active Omens!)
  (case omen
    (:early-frost
     ;; Crisp crystalline frost-snow flurries sweeping through early-frozen valleys
     (dotimes (i 16)
       (let* ((px (+ cx (- (mod (+ (* i 223) (round (* anim-phase 72f0))) 1440) 720)))
              (py (+ cy (- (mod (* (+ i 13) 167) 1200) 600)))
              (pz (- 390f0 (mod (+ (* i 29) (* anim-phase 92f0)) 350f0))))
         (r:sprite surf *tex-mist* px py pz 15f0 186 236 248 :mode :add :alpha 145))))
    (:jade-rain
     ;; Luminous blessed emerald-jade rain streaks & rising golden vitality motes
     (dotimes (i 12)
       (let* ((px (+ cx (- (mod (* (+ i 5) 263) 1400) 700)))
              (py (+ cy (- (mod (* (+ i 9) 191) 1200) 600)))
              (pz (- 420f0 (mod (+ (* i 41) (* anim-phase 245f0)) 380f0))))
         (r:streak surf *tex-ice* px py pz (+ px 10f0) py (- pz 34f0) 3.5f0 2.0f0 108 242 198 :mode :add :alpha 155))))
    (:blood-eclipse
     ;; Eerie drifting crimson-ash eclipse embers floating gently skyward
     (dotimes (i 14)
       (let* ((px (+ cx (- (mod (+ (* i 251) (round (* anim-phase 38f0))) 1400) 700)))
              (py (+ cy (- (mod (* (+ i 7) 199) 1200) 600)))
              (pz (+ 24f0 (mod (+ (* i 33) (* anim-phase 42f0)) 260f0))))
         (r:sprite surf *tex-mist* px py pz 14f0 236 74 52 :mode :add :alpha 165))))
    (:amber-comet
     ;; Shimmering warm golden comet stardust motes drifting across the heavens
     (dotimes (i 14)
       (let* ((px (+ cx (- (mod (+ (* i 277) (round (* anim-phase 68f0))) 1440) 720)))
              (py (+ cy (- (mod (* (+ i 11) 179) 1200) 600)))
              (pz (- 380f0 (mod (+ (* i 37) (* anim-phase 56f0)) 300f0))))
         (r:sprite surf *tex-mist* px py pz 15f0 254 204 88 :mode :add :alpha 165))))
    (:pale-aurora
     ;; High-altitude shimmering celadon-cyan aurora ribbons drifting silently overhead
     (dotimes (i 10)
       (let* ((fi (float i 1f0))
              (px (+ cx (- (* fi 140f0) 630f0) (* 36f0 (sin (+ (* anim-phase 0.9f0) fi)))))
              (py (+ cy (- (mod (* (+ i 3) 211) 1100) 550)))
              (pz (+ 190f0 (* 28f0 (cos (+ (* anim-phase 1.2f0) fi))))))
         (r:streak surf *tex-ice* px py pz px py (+ pz 54f0) 14f0 6f0 124 242 222 :mode :add :alpha 115)))))
  ;; High-altitude soaring crane flock gliding serenely above ink-wash valleys (non-winter)
  (unless (eq season :winter)
    (dotimes (bi 3)
      (let* ((ang (+ (* anim-phase 0.45f0) (* bi 0.28f0)))
             (bx (+ cx (* 260f0 (cos ang)) (* bi 24f0)))
             (by (+ cy (* 180f0 (sin ang)) (* bi -16f0)))
             (bz (+ 235f0 (* 8f0 (sin (+ (* anim-phase 6f0) (* bi 1.3f0))))))
             (flap (* 5f0 (sin (+ (* anim-phase 9f0) (* bi 1.7f0))))))
        (r:streak surf *tex-ice* (- bx 12f0) by (+ bz flap) bx by bz 3f0 2f0 242 238 228 :mode :mix :alpha 210)
        (r:streak surf *tex-ice* bx by bz (+ bx 12f0) by (+ bz flap) 2f0 3f0 242 238 228 :mode :mix :alpha 210)))))

(defparameter *edge-even-dirs* #((1 . 0) (0 . 1) (-1 . 1) (-1 . 0) (-1 . -1) (0 . -1)))
(defparameter *edge-odd-dirs*  #((1 . 0) (1 . 1) (0 . 1)  (-1 . 0) (0 . -1)  (1 . -1)))

(defun hex-adjacent-terrain-p (wm hq hr pred-kind)
  "Zero-alloc check whether any neighbor of (HQ,HR) matches PRED-KIND (:land, :water, or :highland)."
  (let ((dirs (if (oddp hr) *edge-odd-dirs* *edge-even-dirs*)))
    (dotimes (i 6 nil)
      (let* ((d (aref dirs i))
             (nq (+ hq (car d))) (nr (+ hr (cdr d))))
        (when (w:in-bounds-p wm nq nr)
          (let ((ter (w:hex-terrain (w:hex-at wm nq nr))))
            (when (case pred-kind
                    (:land     (not (eq ter :sea)))
                    (:highland (member ter '(:mountain :hill)))
                    (:river    (eq ter :river))
                    (t         (member ter '(:river :sea))))
              (return t))))))))

(defun settler-advisor-site-p (camp wm hq hr)
  "Zero-alloc check for prime Settler City-Site Advisor hex (fertile plain/hill, >=5 from cities, near water/deposit)."
  (let ((hx (w:hex-at wm hq hr)))
    (when (and (member (w:hex-terrain hx) '(:plain :hill))
               (null (w:hex-owner hx))
               (or (w:hex-deposit hx) (hex-adjacent-terrain-p wm hq hr :water)))
      (dolist (ct (s:camp-cities camp) t)
        (when (< (w:hex-distance hq hr (s:city-q ct) (s:city-r ct)) 5)
          (return nil))))))

(defun draw-territory-borders (surf wm camp hx hq hr wx wy z1 &optional (lens :clean))
  "Draw crisp Civ-style 3D Faction Territory Border Ribbons along outer Commandery boundaries."
  (let ((own (w:hex-owner hx)))
    (when own
      (let* ((h (s:find-house camp own))
             (pid (s:house-id (s:player-house camp)))
             (col (and h (d:culture-color (d:find-culture (s:house-culture-id h)))))
             (br (if col (min 255 (+ (first col) 38)) 220))
             (bg (if col (min 255 (+ (second col) 34)) 180))
             (bb (if col (min 255 (+ (third col) 30)) 96))
             (dirs (if (oddp hr) *edge-odd-dirs* *edge-even-dirs*))
             (rad (* +hex-rad+ 0.945f0))
             (rz (+ z1 3.5f0)))
        (when (eq lens :diplomacy)
          (let ((tr (if (eql own pid) :self (s:house-treaty-with camp pid own))))
            (case tr
              (:self      (setf br 108 bg 232 bb 188))
              (:war       (setf br 248 bg  68 bb  58))
              ((:alliance :vassal) (setf br 92 bg 236 bb 148))
              (:trade     (setf br 248 bg 206 bb  92))
              (t          (setf br 152 bg 176 bb 198)))))
        (r:with-z-bias (surf 40f0)
          (dotimes (ei 6)
            (let* ((dxy (aref dirs ei))
                   (nq (+ hq (car dxy)))
                   (nr (+ hr (cdr dxy)))
                   (nhx (and (w:in-bounds-p wm nq nr) (w:hex-at wm nq nr))))
              (unless (and nhx (eql (w:hex-owner nhx) own))
                (let ((ej (if (= ei 5) 0 (1+ ei))))
                  (r:draw-line-3d surf *tex-cloth*
                                  (+ wx (* rad (aref r:*hex-cos* ei))) (+ wy (* rad (aref r:*hex-sin* ei))) rz
                                  (+ wx (* rad (aref r:*hex-cos* ej))) (+ wy (* rad (aref r:*hex-sin* ej))) rz
                                  10f0 br bg bb))))))))))

(defun draw-omen-sky-3d (surf cx cy orbit zoom omen anim-phase)
  "Render atmospheric 3D Celestial Omen sky phenomena & valley effects at 0 B/frame."
  (let* ((ang (float orbit 1f0))
         (z (float zoom 1f0))
         (dist (* 640f0 z))
         ;; Place sky phenomena along the visible upper-horizon ridge inside the 16:9 frustum!
         (sx (- cx (* dist (sin ang))))
         (sy (- cy (* dist (cos ang))))
         (rx (cos ang)) (ry (- (sin ang)))
         (sz (* 215f0 z)))
    (case omen
      (:amber-comet
       (let ((hx (+ sx (* 180f0 rx z))) (hy (+ sy (* 180f0 ry z))) (hz (+ sz (* 18f0 z))))
         (r:streak surf *tex-mist* hx hy hz (- hx (* 340f0 rx z)) (- hy (* 340f0 ry z)) (+ hz (* 65f0 z))
                   36f0 5f0 255 168 58 :mode :add :alpha 235)
         (r:sprite surf *tex-mist* hx hy hz (* 96f0 z) 255 218 112 :mode :add :alpha 245)))
      (:blood-eclipse
       (let ((hx (+ sx (* 120f0 rx z))) (hy (+ sy (* 120f0 ry z))) (hz (+ sz (* 24f0 z))))
         (r:sprite surf *tex-mist* hx hy hz (* 165f0 z) 236 74 44 :mode :add :alpha 235)
         (r:sprite surf *tex-mist* hx hy hz (* 92f0 z) 254 148 68 :mode :add :alpha 225)
         (r:sprite surf *tex-mist* hx hy (+ hz 2f0) (* 72f0 z) 22 10 14 :mode :mix :alpha 252)))
      (:pale-aurora
       (dotimes (i 5)
         (let* ((off (* (- i 2) 130f0 z))
                (wave (* 22f0 (sin (+ (* anim-phase 1.8f0) (* i 0.9f0)))))
                (px (+ sx (* off rx))) (py (+ sy (* off ry))) (pz (+ sz wave)))
           (r:streak surf *tex-mist* px py pz (+ px (* 85f0 rx z)) (+ py (* 85f0 ry z)) (+ pz (* 95f0 z))
                     64f0 24f0 112 236 214 :mode :add :alpha 165))))
      (:early-frost
       ;; Crystalline azure-silver frost gusts sweeping across the chilled valley!
       (dotimes (i 12)
         (let* ((px (+ cx (- (mod (+ (* i 263) (round (* anim-phase 70f0))) 1100) 550)))
                (py (+ cy (- (mod (* (+ i 7) 197) 900) 450)))
                (pz (+ 48f0 (mod (* i 37) 180))))
           (r:streak surf *tex-ice* px py pz (+ px 38f0) (+ py 12f0) (- pz 22f0)
                     8f0 2f0 198 242 255 :mode :add :alpha 175)
           (r:sprite surf *tex-mist* px py pz 22f0 196 238 252 :mode :add :alpha 145))))
      (:jade-rain
       ;; Luminous celadon-jade spring blessing rain streaks & mist across the valley!
       (dotimes (i 14)
         (let* ((px (+ cx (- (mod (* (+ i 5) 241) 1100) 550)))
                (py (+ cy (- (mod (* (+ i 11) 181) 900) 450)))
                (pz (- 280f0 (mod (+ (* i 41) (* anim-phase 220f0)) 240f0))))
           (r:streak surf *tex-mist* px py pz (+ px 16f0) py (- pz 48f0)
                     6f0 2f0 108 238 188 :mode :add :alpha 185)))))))

;;; ==================== 1. OVERLAND 3D HEX DIORAMA ====================
(defun render-overland-3d (surf camp cur-q cur-r &key cam-x cam-y (orbit 0.55f0) (tilt 0.72f0) (zoom 1.0f0) (lens :clean) (wego-t 0f0) (anim-phase 0f0) place-city-id place-build-id march-from-id)
  "Render early-PS2 3D hex diorama with decoupled continuous 3D camera (CAM-X, CAM-Y, ORBIT, TILT, ZOOM)."
  (let* ((wm (s:camp-map camp))
         (season (s:camp-season camp))
         (omen (s:camp-omen camp))
         (ph (s:player-house camp))
         (pbit (ash 1 (mod (s:house-id ph) 30)))
         (war-mask (let ((m 0))
                     (declare (type fixnum m))
                     (dolist (h (s:camp-houses camp) m)
                       (when (dolist (tr (s:house-treaties h) nil)
                               (when (eq (cdr tr) :war) (return t)))
                         (setf m (logior m (ash 1 (mod (s:house-id h) 30))))))))
         (gpu-p (r:surface-gpu-mode-p surf)))
    (multiple-value-bind (fr fg fb)
        (ecase season
          (:spring (values 186 198 182))
          (:summer (values 204 200 174))
          (:autumn (values 212 196 164))
          (:winter (values 194 212 218)))
      ;; Subtle atmospheric Omen color grade!
      (case omen
        (:amber-comet   (setf fr (min 245 (+ fr 18)) fg (max 40 (- fg 4))  fb (max 40 (- fb 22))))
        (:blood-eclipse (setf fr (min 240 (+ fr 16)) fg (max 40 (- fg 24)) fb (max 40 (- fb 28))))
        (:pale-aurora   (setf fr (max 40 (- fr 14))  fg (min 245 (+ fg 12)) fb (min 248 (+ fb 16))))
        (:early-frost   (setf fr (max 40 (- fr 10))  fg (min 242 (+ fg 6))  fb (min 248 (+ fb 18))))
        (:jade-rain     (setf fr (max 40 (- fr 6))   fg (min 242 (+ fg 10)) fb (max 40 (- fb 2)))))
      (r:clear-surface surf fr fg fb)
      (r:set-fog surf fr fg fb (* (if gpu-p 2250f0 1350f0) zoom) (* (if gpu-p 2800f0 1850f0) zoom)))
    (multiple-value-bind (hx0 hy0) (hex-world-xy cur-q cur-r)
      (let* ((cx (float (or cam-x hx0) 1f0))
             (cy (float (or cam-y hy0) 1f0))
             (dist (* 1180f0 (float zoom 1f0)))
             (ez (* (+ 520f0 (* 540f0 (float tilt 1f0))) (float zoom 1f0)))
             (ex (+ cx (* dist (sin (float orbit 1f0)))))
             (ey (+ cy (* dist (cos (float orbit 1f0))))))
        (r:look-at surf ex ey ez cx cy 38f0 :width 1.15f0)
        (multiple-value-bind (cq cr) (world-xy-to-hex wm cx cy)
          (let* ((rq (if gpu-p (min 12 (round (* 9.5f0 zoom))) 6))
                 (rr (if gpu-p (min 10 (round (* 8.0f0 zoom))) 5))
                 (q0 (max 0 (- cq rq))) (q1 (min (1- (w:wmap-w wm)) (+ cq rq)))
                 (r0 (max 0 (- cr rr))) (r1 (min (1- (w:wmap-h wm)) (+ cr rr)))
                 (cur-a (or (and march-from-id (s:find-army camp march-from-id))
                            (s:army-at camp cur-q cur-r)))
                 (settler-hint-p (and cur-a (eq (s:army-kind cur-a) :settler)
                                      (eql (s:army-house-id cur-a) (s:house-id ph)))))
            (loop for hr from r0 to r1 do
              (loop for hq from q0 to q1 do
                (let* ((hx (w:hex-at wm hq hr))
                       (explored (logtest pbit (w:hex-explored hx)))
                       (z1 (hex-top-z hx)))
                  (multiple-value-bind (wx wy) (hex-world-xy hq hr)
                    (multiple-value-bind (tr tg tb) (terrain-rgb (w:hex-terrain hx) season)
                      ;; Coastal Shallows vs Deep Open Sea Bathymetry + Early Frost Frozen Autumn Rivers!
                      (when (and (eq (w:hex-terrain hx) :river) (s:rivers-frozen-p camp))
                        (setf tr 186 tg 226 tb 236))
                      (when (eq (w:hex-terrain hx) :sea)
                        (if (hex-adjacent-terrain-p wm hq hr :land)
                            (if (eq season :winter)
                                (setf tr 148 tg 196 tb 208)
                                (setf tr 74  tg 158 tb 154))
                            (if (eq season :winter)
                                (setf tr 108 tg 152 tb 172)
                                (setf tr 40  tg 104 tb 116))))
                      (when (not explored)
                        (if (eq lens :fog)
                            (setf tr (ash tr -1) tg (ash tg -1) tb (ash tb -1))
                            (setf tr (floor (* tr 84) 100) tg (floor (* tg 86) 100) tb (floor (* tb 88) 100))))
                      (when (eq lens :yields)
                        (multiple-value-bind (yg ys yc yl) (w:hex-yields hx season)
                          (cond
                            ((>= yl 3) (setf tr 88  tg 194 tb 176))
                            ((>= yc 4) (setf tr 224 tg 184 tb 84))
                            ((>= yg 4) (setf tr 196 tg 186 tb 92))
                            ((>= ys 4) (setf tr 132 tg 152 tb 166))
                            ((w:hex-deposit hx) (setf tr 186 tg 178 tb 118)))))
                      (when (and (eq lens :loyalty) (w:hex-owner hx))
                        (let* ((c (and (w:hex-city-id hx) (s:find-city camp (w:hex-city-id hx))))
                               (gov (and c (s:city-governor-id c) (s:find-officer camp (s:city-governor-id c)))))
                          (cond
                            ((and gov (< (s:officer-loyalty gov) 58)) (setf tr 224 tg 98  tb 58))
                            ((eql (w:hex-owner hx) (s:house-id ph))   (setf tr 88  tg 182 tb 136))
                            (t                                         (setf tr 86  tg 118 tb 184)))))
                      (when (and (eq lens :diplomacy) (w:hex-owner hx))
                        (if (eql (w:hex-owner hx) (s:house-id ph))
                            (setf tr 218 tg 182 tb 92)
                            (case (s:house-treaty-with camp (s:house-id ph) (w:hex-owner hx))
                              (:war      (setf tr 216 tg 74  tb 62))
                              (:alliance (setf tr 78  tg 194 tb 138))
                              (:vassal   (setf tr 92  tg 204 tb 186))
                              (:trade    (setf tr 210 tg 166 tb 82))
                              (t         (setf tr 108 tg 128 tb 152)))))
                      ;; Subtle hand-painted tonal variation across overland tiles
                      (when (member (w:hex-terrain hx) '(:plain :forest :hill))
                        (let ((dv (- (mod (+ (* hq 17) (* hr 31)) 17) 8)))
                          (setf tr (max 0 (min 255 (+ tr dv)))
                                tg (max 0 (min 255 (+ tg dv)))
                                tb (max 0 (min 255 (+ tb (ash dv -1)))))))
                      (when (and (= hq cur-q) (= hr cur-r))
                        (setf tr (min 255 (+ tr 36)) tg (min 255 (+ tg 30)) tb (min 255 (+ tb 14))))
                      (let ((top-tex (cond
                                       ((eq (w:hex-improvement hx) :terraced-farm) *tex-wheat*)
                                       ((and (eq (w:hex-terrain hx) :river) (s:rivers-frozen-p camp)) *tex-ice*)
                                       ((and (member (w:hex-terrain hx) '(:river :sea)) (eq season :winter)) *tex-ice*)
                                       ((member (w:hex-terrain hx) '(:river :sea)) *tex-water*)
                                       ((eq (w:hex-terrain hx) :mountain) *tex-rock*)
                                       (t *tex-plain*)))
                            (side-tex (if (member (w:hex-terrain hx) '(:hill :mountain)) *tex-rock* *tex-stone*)))
                        (r:with-z-bias (surf 90f0)
                          (r:draw-hex-column surf top-tex side-tex wx wy -36f0 z1 (* +hex-rad+ 0.985f0) tr tg tb
                                             :side-r 68 :side-g 72 :side-b 66)))

                      ;; Faction Territory Border Ribbons along outer Commandery edges!
                      (when (w:hex-owner hx)
                        (draw-territory-borders surf wm camp hx hq hr wx wy z1 lens))

                      ;; Winter / Early-Frost Frozen River Crystalline Ice Pressure Cracks (clearly crossable!)
                      (when (and (eq (w:hex-terrain hx) :river) (s:rivers-frozen-p camp))
                        (let ((s1 (if (evenp (+ hq hr)) 1f0 -1f0)))
                          (r:with-z-bias (surf 32f0)
                            (r:draw-line-3d surf *tex-ice* (- wx 42f0) (- wy (* 18f0 s1)) (+ z1 2f0)
                                            (+ wx 38f0) (+ wy (* 22f0 s1)) (+ z1 2f0) 4.0f0 226 248 255)
                            (r:draw-line-3d surf *tex-ice* (- wx 8f0) (+ wy (* 6f0 s1)) (+ z1 2f0)
                                            (+ wx 24f0) (- wy (* 28f0 s1)) (+ z1 2f0) 3.0f0 210 240 252))))

                      ;; Ink-Wash Scroll Cloud Shroud over unexplored frontier hexes in :fog lens!
                      (when (and (eq lens :fog) (not explored))
                        (r:sprite surf *tex-mist* wx wy (+ z1 46f0) 145f0 184 196 188 :mode :mix :alpha 150))

                      ;; Arched bridges & cobbled roads (biased cleanly above hex tops)
                      (when (or (w:hex-road-p hx) (w:hex-bridge-p hx))
                        (r:with-z-bias (surf 42f0)
                          (if (w:hex-bridge-p hx)
                              ;; Sculpted 3-Span Arched Lacquer Moon Bridge with 4 vermilion lantern posts!
                              (progn
                                (r:draw-box surf *tex-stone* (- wx 42f0) wy (+ z1 4f0) 44f0 34f0 10f0 176 168 148)
                                (r:draw-box surf *tex-stone* (+ wx 42f0) wy (+ z1 4f0) 44f0 34f0 10f0 176 168 148)
                                (r:draw-box surf *tex-stone* wx wy (+ z1 11f0) 56f0 34f0 10f0 192 184 162)
                                (r:draw-box surf *tex-cloth* wx (- wy 15f0) (+ z1 21f0) 64f0 4f0 9f0 176 58 44)
                                (r:draw-box surf *tex-cloth* wx (+ wy 15f0) (+ z1 21f0) 64f0 4f0 9f0 176 58 44)
                                (r:draw-box surf *tex-cloth* (- wx 52f0) (- wy 15f0) (+ z1 12f0) 6f0 6f0 18f0 186 62 46)
                                (r:draw-box surf *tex-cloth* (- wx 52f0) (+ wy 15f0) (+ z1 12f0) 6f0 6f0 18f0 186 62 46)
                                (r:draw-box surf *tex-cloth* (+ wx 52f0) (- wy 15f0) (+ z1 12f0) 6f0 6f0 18f0 186 62 46)
                                (r:draw-box surf *tex-cloth* (+ wx 52f0) (+ wy 15f0) (+ z1 12f0) 6f0 6f0 18f0 186 62 46)
                                (r:sprite surf *tex-mist* (- wx 52f0) wy (+ z1 32f0) 20f0 250 196 92 :mode :add :alpha 165)
                                (r:sprite surf *tex-mist* (+ wx 52f0) wy (+ z1 32f0) 20f0 250 196 92 :mode :add :alpha 165))
                              ;; Cobbled Imperial Roadway + carved stone milestone & dusk-reactive wayside lantern post!
                              (progn
                                (r:draw-box surf *tex-stone* wx wy (+ z1 1f0) 118f0 22f0 3f0 172 162 138)
                                (when (null (s:city-at camp hq hr))
                                  (let ((dusk-p (or (eq season :autumn) (eq season :winter))))
                                    (r:draw-box surf *tex-stone* (+ wx 24f0) (+ wy 17f0) (+ z1 2f0) 8f0 8f0 16f0 184 176 158)
                                    (r:draw-cone surf *tex-roof* (+ wx 24f0) (+ wy 17f0) (+ z1 18f0) 8f0 6f0 74 78 82)
                                    (r:sprite surf *tex-mist* (+ wx 24f0) (+ wy 17f0) (+ z1 25f0)
                                              (if dusk-p 22f0 14f0) 252 (if dusk-p 184 194) (if dusk-p 76 92)
                                              :mode :add :alpha (if dusk-p 195 135))
                                    (when dusk-p
                                      (r:draw-box surf *tex-wood* (- wx 24f0) (- wy 17f0) (+ z1 2f0) 4f0 4f0 18f0 112 84 56)
                                      (r:sprite surf *tex-mist* (- wx 24f0) (- wy 17f0) (+ z1 22f0) 20f0 252 178 72 :mode :add :alpha 185))
                                    ;; Imperial Frontier Roadway Checkpoint Gate (Guan Pass Archway) at realm borders!
                                    (let ((hown (w:hex-owner hx)))
                                      (when (and hown
                                                 (block border-road
                                                   (w:do-hex-neighbors (nq nr wm hq hr)
                                                     (let ((no (w:hex-owner (w:hex-at wm nq nr))))
                                                       (when (not (eql no hown))
                                                         (return-from border-road t))))
                                                   nil))
                                        (r:draw-box surf *tex-cloth* (- wx 6f0) (- wy 15f0) (+ z1 2f0) 5f0 5f0 24f0 168 48 38)
                                        (r:draw-box surf *tex-cloth* (- wx 6f0) (+ wy 15f0) (+ z1 2f0) 5f0 5f0 24f0 168 48 38)
                                        (r:draw-box surf *tex-roof*  (- wx 6f0) wy (+ z1 24f0) 11f0 38f0 5f0 64 72 78)
                                        (r:draw-box surf *tex-cloth* (- wx 6f0) wy (+ z1 20f0) 5f0 12f0 5f0 218 176 72)
                                        (r:sprite surf *tex-mist* (- wx 6f0) wy (+ z1 18f0) 15f0 252 198 86 :mode :add :alpha 165)))))))))

                      ;; Multi-tier pine groves (+ blooming Spring peach-blossom trees & forest wayside shrines!)
                      (when (and (eq (w:hex-terrain hx) :forest) (null (s:city-at camp hq hr)))
                        (draw-tree-3d surf (- wx 30f0) (- wy 14f0) z1 0.95f0 season)
                        (draw-tree-3d surf (+ wx 26f0) (+ wy 14f0) z1 1.15f0 season)
                        (if (and (eq season :spring) (zerop (mod (+ hq (* hr 3)) 3)))
                            ;; Blooming RotK Peach-Blossom tree nestled in the Spring jade pine grove!
                            (progn
                              (r:draw-box surf *tex-wood* (- wx 4f0) (+ wy 24f0) z1 5f0 5f0 16f0 104 76 54)
                              (r:draw-cone surf *tex-foliage* (- wx 4f0) (+ wy 24f0) (+ z1 12f0) 20f0 28f0 228 154 166)
                              (r:draw-cone surf *tex-foliage* (- wx 4f0) (+ wy 24f0) (+ z1 28f0) 15f0 22f0 246 188 196))
                            (draw-tree-3d surf (- wx 4f0) (+ wy 24f0) z1 0.85f0 season))
                        ;; Weathered vermilion wayside forest shrine on quiet woodland trails
                        (when (and (null (w:hex-improvement hx)) (null (w:hex-deposit hx))
                                   (zerop (mod (+ (* hq 13) (* hr 7)) 11)))
                          (r:draw-box surf *tex-cloth* (+ wx 4f0) (- wy 22f0) z1 4f0 4f0 20f0 176 54 42)
                          (r:draw-box surf *tex-cloth* (+ wx 22f0) (- wy 22f0) z1 4f0 4f0 20f0 176 54 42)
                          (r:draw-box surf *tex-cloth* (+ wx 13f0) (- wy 22f0) (+ z1 17f0) 26f0 5f0 4f0 188 60 44)
                          (r:sprite surf *tex-mist* (+ wx 13f0) (- wy 22f0) (+ z1 14f0) 16f0 250 198 92 :mode :add :alpha 145)))

                      ;; River stepping-stone ford slabs where overland roads meet unbridged rivers
                      (when (and (eq (w:hex-terrain hx) :river) (not (w:hex-bridge-p hx))
                                 (not (s:rivers-frozen-p camp))
                                 (block adj-road
                                   (w:do-hex-neighbors (nq nr wm hq hr)
                                     (when (w:hex-road-p (w:hex-at wm nq nr))
                                       (return-from adj-road t)))
                                   nil))
                        (r:with-z-bias (surf 46f0)
                          (r:draw-box surf *tex-stone* (- wx 22f0) (- wy 6f0) (+ z1 1f0) 16f0 12f0 4f0 178 176 164)
                          (r:draw-box surf *tex-stone* wx (+ wy 4f0) (+ z1 1f0) 18f0 13f0 4f0 184 182 170)
                          (r:draw-box surf *tex-stone* (+ wx 22f0) (- wy 4f0) (+ z1 1f0) 15f0 12f0 4f0 174 172 160)))

                      ;; Local Summer fireflies dancing low over sparkling rivers and shaded forest groves!
                      (when (and (eq season :summer)
                                 (or (eq (w:hex-terrain hx) :river)
                                     (and (eq (w:hex-terrain hx) :forest) (null (s:city-at camp hq hr))))
                                 (zerop (mod (+ hq (* hr 5)) 2)))
                        (let* ((seed (+ (* (float hq 1f0) 1.3f0) (* (float hr 1f0) 2.1f0)))
                               (ph1 (+ (* anim-phase 2.6f0) seed))
                               (ph2 (+ (* anim-phase 2.1f0) seed 2.3f0))
                               (al1 (the fixnum (+ 175 (the fixnum (round (* 48f0 (sin (* ph1 1.7f0))))))))
                               (al2 (the fixnum (+ 168 (the fixnum (round (* 48f0 (cos (* ph2 1.5f0)))))))))
                          (r:sprite surf *tex-mist*
                                    (+ wx (* 24f0 (cos ph1))) (+ wy (* 18f0 (sin ph1)))
                                    (+ z1 24f0 (* 8f0 (sin (* ph1 1.4f0))))
                                    13f0 254 228 112 :mode :add :alpha al1)
                          (r:sprite surf *tex-mist*
                                    (+ wx (* 20f0 (sin ph2))) (+ wy (* 22f0 (cos ph2)))
                                    (+ z1 32f0 (* 7f0 (cos (* ph2 1.3f0))))
                                    11f0 226 248 134 :mode :add :alpha al2)))

                      ;; Drifting Autumn / Jade-Rain River Lotus Lanterns (He-Deng) bobbing along unfrozen waterways (0 B/f)!
                      (when (and (eq (w:hex-terrain hx) :river)
                                 (not (s:rivers-frozen-p camp))
                                 (or (eq season :autumn) (eq (s:camp-omen camp) :jade-rain))
                                 (zerop (mod (+ (* hq 3) hr) 2)))
                        (r:with-z-bias (surf 50f0)
                          (dotimes (li 3)
                            (let* ((fl (float li 1f0))
                                   (seed (+ (* (float hq 1f0) 1.7f0) (* (float hr 1f0) 2.3f0) (* fl 2.1f0)))
                                   (drift (- (mod (+ (* anim-phase 14f0) (* fl 28f0) (* (float hq 1f0) 9f0)) 76f0) 38f0))
                                   (sway (* 14f0 (sin (+ (* anim-phase 1.1f0) seed))))
                                   (lx (+ wx drift))
                                   (ly (+ wy sway))
                                   (lz (+ z1 2.2f0 (* 0.8f0 (sin (+ (* anim-phase 3.2f0) seed))))))
                              (r:draw-box surf *tex-cloth* lx ly lz 7f0 7f0 3.5f0 228 104 92)
                              (r:sprite surf *tex-mist* lx ly (+ lz 4.5f0) 16f0 254 204 88 :mode :add :alpha 188)))))

                      ;; Craggy ink-wash mountain peaks (zero bricks!) + high valley mist wisps + soaring Mountain Eagles + Waterfalls!
                      (when (eq (w:hex-terrain hx) :mountain)
                        (draw-mountain-3d surf wx wy z1 season hq hr)
                        ;; P262 Shan-Shui Mountain-River Waterfall Cascade (frozen into gleaming icicles in Winter/Early Frost! 0 B/f)
                        (let ((dirs (if (oddp hr) *edge-odd-dirs* *edge-even-dirs*))
                              (w-dir -1))
                          (declare (type fixnum w-dir))
                          (dotimes (di 6)
                            (let* ((dxy (aref dirs di))
                                   (nq (+ hq (car dxy))) (nr (+ hr (cdr dxy))))
                              (when (and (w:in-bounds-p wm nq nr)
                                         (member (w:hex-terrain (w:hex-at wm nq nr)) '(:river :sea)))
                                (setf w-dir di)
                                (return))))
                          (when (>= w-dir 0)
                            (let* ((dxy (aref dirs w-dir))
                                   (nwx (nth-value 0 (hex-world-xy (+ hq (car dxy)) (+ hr (cdr dxy)))))
                                   (nwy (nth-value 1 (hex-world-xy (+ hq (car dxy)) (+ hr (cdr dxy)))))
                                   (dx (- nwx wx)) (dy (- nwy wy))
                                   (fx1 (+ wx (* 0.30f0 dx))) (fy1 (+ wy (* 0.30f0 dy)))
                                   (fx2 (+ wx (* 0.56f0 dx))) (fy2 (+ wy (* 0.56f0 dy)))
                                   (px (- (* 0.08f0 dy))) (py (* 0.08f0 dx))
                                   (frozen-p (s:rivers-frozen-p camp)))
                              (declare (type single-float nwx nwy dx dy fx1 fy1 fx2 fy2 px py))
                              (if frozen-p
                                  (progn
                                    (r:streak surf *tex-ice* fx1 fy1 (+ z1 76f0) fx2 fy2 (+ z1 -24f0) 6.5f0 8.5f0 218 242 250 :mode :mix :alpha 235)
                                    (r:streak surf *tex-ice* (+ fx1 px) (+ fy1 py) (+ z1 62f0) (+ fx2 px) (+ fy2 py) (+ z1 -20f0) 4.0f0 5.5f0 202 232 246 :mode :mix :alpha 215)
                                    (r:sprite surf *tex-mist* fx2 fy2 (+ z1 -14f0) 26f0 220 244 252 :mode :add :alpha 110))
                                  (let* ((f1 (mod (* anim-phase 1.6f0) 1f0))
                                         (f2 (mod (+ (* anim-phase 1.6f0) 0.5f0) 1f0))
                                         (bx1 (+ fx1 (* (- fx2 fx1) f1))) (by1 (+ fy1 (* (- fy2 fy1) f1)))
                                         (bz1 (+ z1 76f0 (* -100f0 f1)))
                                         (bx2 (+ fx1 (* (- fx2 fx1) f2))) (by2 (+ fy1 (* (- fy2 fy1) f2)))
                                         (bz2 (+ z1 76f0 (* -100f0 f2))))
                                    (declare (type single-float f1 f2 bx1 by1 bz1 bx2 by2 bz2))
                                    (r:streak surf *tex-ice* fx1 fy1 (+ z1 76f0) fx2 fy2 (+ z1 -24f0) 6.0f0 9.5f0 228 248 246 :mode :mix :alpha 225)
                                    (r:streak surf *tex-ice* (+ fx1 px) (+ fy1 py) (+ z1 64f0) (+ fx2 px) (+ fy2 py) (+ z1 -22f0) 3.5f0 5.5f0 186 234 232 :mode :mix :alpha 185)
                                    (r:sprite surf *tex-mist* bx1 by1 bz1 18f0 242 254 252 :mode :add :alpha 145)
                                    (r:sprite surf *tex-mist* bx2 by2 bz2 16f0 228 250 248 :mode :add :alpha 135)
                                    (r:sprite surf *tex-mist* fx2 fy2 (+ z1 -14f0 (* 3f0 (sin (* anim-phase 5f0)))) 34f0 232 250 248 :mode :mix :alpha 155))))))
                        (when (zerop (mod (+ hq (* hr 3)) 4))
                          (r:sprite surf *tex-mist*
                                    (+ wx (* 28f0 (sin (+ (* anim-phase 0.4f0) (* hq 0.9f0)))))
                                    (+ wy (* 18f0 (cos (+ (* anim-phase 0.3f0) (* hr 0.7f0)))))
                                    (+ z1 108f0) 118f0 226 232 224 :mode :mix :alpha 105))
                        (when (zerop (mod (+ (* hq 7) (* hr 11)) 7))
                          (dotimes (ei 2)
                            (let* ((fe (float ei 1f0))
                                   (ang (+ (* anim-phase 0.55f0) (* (float hq 1f0) 1.3f0) (* fe 3.14f0)))
                                   (ex (+ wx (* (+ 32f0 (* fe 12f0)) (cos ang))))
                                   (ey (+ wy (* (+ 24f0 (* fe 10f0)) (sin ang))))
                                   (ez (+ z1 134f0 (* fe 14f0) (* 4f0 (sin (+ (* anim-phase 1.8f0) fe)))))
                                   (flap (* 4.5f0 (sin (+ (* anim-phase 6.2f0) (* fe 2.1f0))))))
                              (r:streak surf *tex-cloth* (- ex 11f0) (- ey 4f0) (+ ez flap) ex ey ez 3.5f0 2.5f0 42 40 38)
                              (r:streak surf *tex-cloth* ex ey ez (+ ex 11f0) (+ ey 4f0) (+ ez flap) 2.5f0 3.5f0 42 40 38)))))
                      ;; P262 Summer Sunlit Shan-Shui Valley Mist Wisps over highland-bordering river valleys (0 B/frame)
                      (when (and (eq season :summer)
                                 (eq (w:hex-terrain hx) :river)
                                 (hex-adjacent-terrain-p wm hq hr :highland)
                                 (zerop (mod (+ (* hq 5) (* hr 3)) 2)))
                        (let* ((seed (+ (* (float hq 1f0) 1.1f0) (* (float hr 1f0) 1.7f0)))
                               (mx (+ wx (* 18f0 (sin (+ (* anim-phase 0.5f0) seed)))))
                               (my (+ wy (* 12f0 (cos (+ (* anim-phase 0.4f0) seed))))))
                          (r:sprite surf *tex-mist* mx my (+ z1 22f0) 64f0 236 244 226 :mode :mix :alpha 68)))

                      ;; Animated Coastal Shoreline Surf Crests lapping rhythmically along sea-to-land edges (0 B/frame!)
                      (when (and (eq (w:hex-terrain hx) :sea)
                                 (not (eq season :winter)))
                        (let* ((dirs (if (oddp hr) *edge-odd-dirs* *edge-even-dirs*))
                               (lap (* 0.045f0 (sin (+ (* anim-phase 2.4f0) (* (float hq 1f0) 0.9f0) (* (float hr 1f0) 1.3f0)))))
                               (rad (* +hex-rad+ (+ 0.87f0 lap)))
                               (rz (+ z1 2.2f0)))
                          (r:with-z-bias (surf 44f0)
                            (dotimes (ei 6)
                              (let* ((dxy (aref dirs ei))
                                     (nq (+ hq (car dxy))) (nr (+ hr (cdr dxy))))
                                (when (and (w:in-bounds-p wm nq nr)
                                           (not (eq (w:hex-terrain (w:hex-at wm nq nr)) :sea)))
                                  (let ((ej (if (= ei 5) 0 (1+ ei))))
                                    (r:draw-line-3d surf *tex-ice*
                                                    (+ wx (* rad (aref r:*hex-cos* ei))) (+ wy (* rad (aref r:*hex-sin* ei))) rz
                                                    (+ wx (* rad (aref r:*hex-cos* ej))) (+ wy (* rad (aref r:*hex-sin* ej))) rz
                                                    5.5f0 214 238 236))))))))

                      ;; Shan-Shui Coastal Sea-Stack Crags & Jade Reef Foam along coastal cliffs & bays (0 B/frame!)
                      (when (and (eq (w:hex-terrain hx) :sea)
                                 (hex-adjacent-terrain-p wm hq hr :land)
                                 (zerop (mod (+ (* hq 7) (* hr 13)) 7))
                                 (not (zerop (mod (+ (* hq 11) (* hr 17)) 5)))
                                 (null (s:army-at camp hq hr)))
                        (let* ((ox (- (float (mod (* hq 11) 24) 1f0) 12f0))
                               (oy (- (float (mod (* hr 13) 20) 1f0) 10f0))
                               (sx (+ wx ox)) (sy (+ wy oy)))
                          (r:draw-cone surf *tex-rock* sx sy z1 22f0 40f0 84 94 98)
                          (r:draw-cone surf *tex-rock* (+ sx 14f0) (+ sy 8f0) z1 13f0 22f0 74 84 88)
                          (when (eq season :winter)
                            (r:draw-cone surf *tex-ice* sx sy (+ z1 26f0) 9f0 15f0 228 238 242))
                          (r:sprite surf *tex-mist* sx sy (+ z1 3f0) 44f0 212 240 238 :mode :add :alpha 105)))

                      ;; Living Coastal Bamboo-Sail Fishing Skiffs gliding in shallow coastal bays (Spring/Summer/Autumn)!
                      (when (and (eq (w:hex-terrain hx) :sea)
                                 (not (eq season :winter))
                                 (hex-adjacent-terrain-p wm hq hr :land)
                                 (zerop (mod (+ (* hq 11) (* hr 17)) 5))
                                 (null (s:army-at camp hq hr)))
                        (let* ((seed (+ (* (float hq 1f0) 1.7f0) (* (float hr 1f0) 2.3f0)))
                               (sx (+ wx (* 16f0 (cos (+ (* anim-phase 0.45f0) seed)))))
                               (sy (+ wy (* 12f0 (sin (+ (* anim-phase 0.45f0) seed)))))
                               (bob (* 1.6f0 (sin (+ (* anim-phase 2.4f0) seed))))
                               (sz (+ z1 2f0 bob)))
                          (r:draw-box surf *tex-wood* sx sy sz 22f0 8f0 5f0 132 94 60)
                          (r:draw-box surf *tex-wood* (+ sx 2f0) sy (+ sz 5f0) 2f0 2f0 16f0 98 72 46)
                          (r:draw-cone surf *tex-cloth* (+ sx 2f0) sy (+ sz 8f0) 8f0 14f0 236 226 196)
                          (r:sprite surf *tex-mist* (- sx 11f0) sy (+ sz 6f0) 13f0 252 198 92 :mode :add :alpha 165)
                          (r:sprite surf *tex-mist* (+ sx 14f0) sy (+ z1 2f0) 16f0 218 242 238 :mode :add :alpha 95)))

                      ;; Winter Frozen-Harbor Pack-Ice Floes bobbing along coastal waters (0 B/frame!)
                      (when (and (eq (w:hex-terrain hx) :sea)
                                 (eq season :winter)
                                 (hex-adjacent-terrain-p wm hq hr :land)
                                 (zerop (mod (+ (* hq 7) (* hr 11)) 2))
                                 (null (s:army-at camp hq hr)))
                        (let* ((seed (+ (* (float hq 1f0) 1.5f0) (* (float hr 1f0) 2.1f0)))
                               (drift (* 6f0 (sin (+ (* anim-phase 0.55f0) seed))))
                               (bob (* 1.2f0 (cos (+ (* anim-phase 1.8f0) seed))))
                               (fx (+ wx drift)) (fy (+ wy (* 0.7f0 drift))))
                          (r:draw-box surf *tex-ice* fx fy (+ z1 1f0 bob) 34f0 22f0 4f0 214 234 242)
                          (r:draw-box surf *tex-ice* (+ fx 16f0) (- fy 12f0) (+ z1 1f0 (* -0.8f0 bob)) 18f0 14f0 3f0 226 242 248)
                          (r:sprite surf *tex-mist* fx fy (+ z1 4f0) 32f0 212 238 246 :mode :add :alpha 82)))

                      ;; Living Mountain River Rapids Shimmer & Spring/Summer Shan-Shui River Lotus Reeds (0 B/frame!)
                      (when (and (eq (w:hex-terrain hx) :river)
                                 (not (s:rivers-frozen-p camp))
                                 (null (s:city-at camp hq hr)))
                        (when (hex-adjacent-terrain-p wm hq hr :highland)
                          (let* ((seed (+ (* (float hq 1f0) 1.3f0) (* (float hr 1f0) 2.1f0)))
                                 (flow (- (mod (+ (* anim-phase 22f0) (* seed 9f0)) 34f0) 17f0))
                                 (flow2 (- (mod (+ (* anim-phase 22f0) (* seed 9f0) 17f0) 34f0) 17f0)))
                            (r:streak surf *tex-mist* (- wx 18f0) (+ wy flow) (+ z1 3.5f0)
                                      (+ wx 16f0) (+ wy flow -6f0) (+ z1 3.5f0) 4.0f0 2.5f0 228 248 244)
                            (r:streak surf *tex-mist* (- wx 12f0) (+ wy flow2) (+ z1 3.5f0)
                                      (+ wx 22f0) (+ wy flow2 -5f0) (+ z1 3.5f0) 3.5f0 2.0f0 204 238 234)
                            (r:sprite surf *tex-mist* wx (+ wy (* 6f0 (sin (+ (* anim-phase 2.2f0) seed)))) (+ z1 6f0)
                                      22f0 224 246 242 :mode :add :alpha 95)))
                        (when (and (member season '(:spring :summer))
                                   (not (w:hex-bridge-p hx))
                                   (zerop (mod (+ (* hq 3) (* hr 7)) 3)))
                          (r:draw-box surf *tex-grass* (- wx 28f0) (+ wy 14f0) (+ z1 1f0) 8f0 8f0 6f0 54 114 78)
                          (r:draw-box surf *tex-grass* (- wx 22f0) (+ wy 19f0) (+ z1 1f0) 6f0 6f0 8f0 62 126 84)
                          (r:draw-box surf *tex-cloth* (- wx 25f0) (+ wy 16f0) (+ z1 7f0) 5f0 5f0 3f0 242 198 206)))

                      ;; Winter Porcelain Snow-Dusted Hillock Mounds & Soft Alpine Mist Drifts (sparse & organic!)
                      (when (and (eq season :winter)
                                 (eq (w:hex-terrain hx) :hill)
                                 (null (w:hex-improvement hx))
                                 (null (s:city-at camp hq hr))
                                 (zerop (mod (+ (* hq 5) (* hr 9)) 3)))
                        (let* ((ox (- (float (mod (* hq 13) 26) 1f0) 13f0))
                               (oy (- (float (mod (* hr 17) 22) 1f0) 11f0))
                               (rad (+ 32f0 (float (mod (+ hq hr) 12) 1f0)))
                               (hh (+ 12f0 (float (mod (* hq hr) 7) 1f0))))
                          (r:draw-cone surf *tex-rock* (+ wx ox) (+ wy oy) z1 rad hh 198 212 222)
                          (r:sprite surf *tex-mist* (+ wx ox) (+ wy oy) (+ z1 12f0) 56f0 226 238 246 :mode :mix :alpha 102)))

                      ;; Commandery tile improvements (sculpted early-PS2 miniatures!)
                      (when (w:hex-improvement hx)
                        (let* ((oh (and (w:hex-owner hx) (s:find-house camp (w:hex-owner hx))))
                               (ocol (and oh (d:culture-color (d:find-culture (s:house-culture-id oh)))))
                               (fr (if ocol (first ocol) 206))
                               (fg (if ocol (second ocol) 72))
                               (fb (if ocol (third ocol) 54)))
                          (case (w:hex-improvement hx)
                            (:terraced-farm
                             ;; Sculpted farmhouse + 3-step staggered golden paddy terraces & water sluice!
                             (r:draw-box surf *tex-wheat* (+ wx 14f0) (+ wy 14f0) z1 42f0 24f0 6f0 218 188 102)
                             (r:draw-box surf *tex-wheat* (+ wx 18f0) (+ wy 4f0)  (+ z1 6f0) 32f0 16f0 5f0 228 198 112)
                             (r:draw-box surf *tex-water* (+ wx 4f0)  (+ wy 22f0) (+ z1 2f0) 14f0 8f0 3f0 82 162 154)
                             (r:draw-box surf *tex-wood* (- wx 22f0) (- wy 12f0) z1 24f0 18f0 16f0 168 134 86)
                             (r:draw-cone surf *tex-roof* (- wx 22f0) (- wy 12f0) (+ z1 16f0) 20f0 12f0 96 78 52)
                             ;; River-adjacent Terraced Farm Spinning Timber Waterwheel Mill & Splash Spray (0 B/frame!)
                             (when (hex-adjacent-terrain-p wm hq hr :river)
                               (let* ((ang (if (s:rivers-frozen-p camp) 0.4f0 (* anim-phase 2.4f0)))
                                      (ca (* 10f0 (cos ang))) (sa (* 10f0 (sin ang)))
                                      (wcx (+ wx 4f0)) (wcy (+ wy 24f0)) (wcz (+ z1 12f0)))
                                 (r:draw-box surf *tex-wood* (- wcx 5f0) wcy z1 3f0 4f0 15f0 112 82 54)
                                 (r:draw-box surf *tex-wood* (+ wcx 5f0) wcy z1 3f0 4f0 15f0 112 82 54)
                                 (r:draw-line-3d surf *tex-wood* wcx (- wcy ca) (- wcz sa) wcx (+ wcy ca) (+ wcz sa) 4.0f0 148 112 72)
                                 (r:draw-line-3d surf *tex-wood* wcx (+ wcy sa) (- wcz ca) wcx (- wcy sa) (+ wcz ca) 4.0f0 148 112 72)
                                 (unless (s:rivers-frozen-p camp)
                                   (r:sprite surf *tex-mist* wcx wcy (+ z1 6f0) 20f0 220 246 244 :mode :add :alpha 115))))
                             (when (member season '(:spring :summer))
                               ;; Fluttering golden-jade valley butterflies dancing above Spring/Summer paddies (0 B/frame!)
                               (let* ((seed (+ (* (float hq 1f0) 1.7f0) (* (float hr 1f0) 2.3f0)))
                                      (bx1 (+ wx 14f0 (* 14f0 (cos (+ (* anim-phase 2.2f0) seed)))))
                                      (by1 (+ wy 10f0 (* 10f0 (sin (+ (* anim-phase 2.9f0) seed)))))
                                      (bz1 (+ z1 18f0 (* 4f0 (sin (+ (* anim-phase 6.5f0) seed)))))
                                      (bx2 (+ wx 8f0 (* 12f0 (sin (+ (* anim-phase 1.9f0) (* 1.4f0 seed))))))
                                      (by2 (+ wy 16f0 (* 12f0 (cos (+ (* anim-phase 2.5f0) seed)))))
                                      (bz2 (+ z1 22f0 (* 3.5f0 (cos (+ (* anim-phase 7.2f0) seed))))))
                                 (r:sprite surf *tex-mist* bx1 by1 bz1 7.5f0 250 226 118 :mode :add :alpha 190)
                                 (r:sprite surf *tex-mist* bx2 by2 bz2 6.5f0 172 238 214 :mode :add :alpha 175)))
                             (when (eq season :spring)
                               ;; Spring blossoming orchard tree beside the terraced farmhouse!
                               (r:draw-box surf *tex-wood* (- wx 34f0) (+ wy 10f0) z1 4f0 4f0 12f0 112 78 52)
                               (r:draw-cone surf *tex-cloth* (- wx 34f0) (+ wy 10f0) (+ z1 11f0) 13f0 15f0 236 168 184))
                             (when (eq season :autumn)
                               ;; Golden harvest wheat sheaves, crimson persimmon orchard tree & glowing harvest lantern!
                               (r:draw-cone surf *tex-wheat* (+ wx 24f0) (+ wy 16f0) (+ z1 6f0) 8f0 12f0 232 194 92)
                               (r:draw-cone surf *tex-wheat* (+ wx 12f0) (+ wy 18f0) (+ z1 6f0) 7f0 11f0 226 184 86)
                               (r:draw-box surf *tex-wood* (- wx 34f0) (+ wy 10f0) z1 4f0 4f0 12f0 104 72 48)
                               (r:draw-cone surf *tex-cloth* (- wx 34f0) (+ wy 10f0) (+ z1 11f0) 13f0 16f0 218 112 46)
                               (r:draw-box surf *tex-wood* (- wx 8f0) (- wy 16f0) z1 3f0 3f0 24f0 112 82 54)
                               (r:draw-box surf *tex-cloth* (- wx 8f0) (- wy 16f0) (+ z1 22f0) 7f0 7f0 8f0 228 74 48)
                               (r:sprite surf *tex-mist* (- wx 8f0) (- wy 16f0) (+ z1 26f0) 24f0 254 196 88 :mode :add :alpha 185)
                               (r:sprite surf *tex-mist* (- wx 22f0) (- wy 12f0) (+ z1 30f0) 20f0 252 196 92 :mode :add :alpha 155)))
                            (:watchtower
                             (r:draw-box surf *tex-stone* wx wy z1 28f0 28f0 20f0 176 168 150)
                             (r:draw-box surf *tex-wood* wx wy (+ z1 20f0) 22f0 22f0 38f0 144 114 82)
                             (r:draw-cone surf *tex-roof* wx wy (+ z1 58f0) 26f0 20f0 64 70 76)
                             (r:draw-box surf *tex-wood* (+ wx 12f0) wy (+ z1 50f0) 4f0 4f0 32f0 112 86 60)
                             (r:draw-box surf *tex-cloth* (+ wx 19f0) wy (+ z1 68f0) 16f0 4f0 11f0 fr fg fb)
                             (let ((at-war-p (and (w:hex-owner hx)
                                                  (logtest war-mask (ash 1 (mod (the fixnum (w:hex-owner hx)) 30))))))
                               (if at-war-p
                                   ;; Three-Kingdoms Wolf-Dung Signal Fire & rising dark-ochre war-smoke plume!
                                   (let ((s1 (mod (+ (* anim-phase 24f0) (* 0.3f0 wx)) 46f0))
                                         (s2 (mod (+ 23f0 (* anim-phase 24f0) (* 0.3f0 wx)) 46f0)))
                                     (r:sprite surf *tex-mist* wx wy (+ z1 84f0) (+ 34f0 (* 4f0 (sin (* anim-phase 9f0))))
                                               255 122 44 :mode :add :alpha 230)
                                     (r:sprite surf *tex-mist* (+ wx (* 0.25f0 s1)) wy (+ z1 92f0 s1) 26f0 94 82 74 :mode :mix :alpha 155)
                                     (r:sprite surf *tex-mist* (+ wx (* 0.25f0 s2)) wy (+ z1 96f0 s2) 30f0 84 74 68 :mode :mix :alpha 135))
                                   (r:sprite surf *tex-mist* wx wy (+ z1 82f0) 26f0 250 178 72 :mode :add :alpha 180))))
                            (:frontier-fort
                             (r:draw-box surf *tex-stone* wx wy z1 76f0 76f0 28f0 182 174 156)
                             (r:draw-box surf *tex-wood* wx (+ wy 38f0) z1 22f0 6f0 20f0 108 78 48)
                             (dolist (po '((-34f0 . -34f0) (34f0 . -34f0) (-34f0 . 34f0) (34f0 . 34f0)))
                               (r:draw-box surf *tex-wood* (+ wx (car po)) (+ wy (cdr po)) (+ z1 24f0) 12f0 12f0 16f0 132 98 66))
                             (r:draw-cone surf *tex-roof* wx wy (+ z1 28f0) 32f0 22f0 64 70 76)
                             (r:draw-box surf *tex-wood* (+ wx 20f0) wy (+ z1 28f0) 4f0 4f0 38f0 112 86 60)
                             (r:draw-box surf *tex-cloth* (+ wx 28f0) wy (+ z1 50f0) 20f0 4f0 13f0 fr fg fb)
                             (let ((at-war-p (and (w:hex-owner hx)
                                                  (logtest war-mask (ash 1 (mod (the fixnum (w:hex-owner hx)) 30))))))
                               (r:sprite surf *tex-mist* (- wx 22f0) (+ wy 22f0) (+ z1 38f0)
                                         (if at-war-p 30f0 22f0) 254 (if at-war-p 126 178) (if at-war-p 48 72)
                                         :mode :add :alpha (if at-war-p 220 165))
                               (when at-war-p
                                 (let ((s1 (mod (+ (* anim-phase 22f0) (* 0.25f0 wy)) 40f0)))
                                   (r:sprite surf *tex-mist* (+ wx 22f0) (+ wy 22f0) (+ z1 42f0) 28f0 254 128 48 :mode :add :alpha 210)
                                   (r:sprite surf *tex-mist* (- wx 22f0 (* -0.2f0 s1)) (+ wy 22f0) (+ z1 48f0 s1) 24f0 96 84 76 :mode :mix :alpha 140)))))
                            (:river-port
                             (r:draw-box surf *tex-wood* wx wy (+ z1 4f0) 70f0 40f0 10f0 136 104 72)
                             (r:draw-box surf *tex-wood* (+ wx 18f0) wy (+ z1 14f0) 26f0 20f0 18f0 156 126 92)
                             (r:draw-cone surf *tex-roof* (+ wx 18f0) wy (+ z1 32f0) 20f0 12f0 66 72 78)
                             (r:draw-box surf *tex-wood* (- wx 32f0) (- wy 12f0) (+ z1 14f0) 4f0 4f0 24f0 118 88 58)
                             (r:sprite surf *tex-mist* (- wx 32f0) (- wy 12f0) (+ z1 40f0) 22f0 250 198 92 :mode :add :alpha 175)
                             ;; Stacked timber cargo crates, crimson-gold silk trade bale & harbor loading jib crane!
                             (r:draw-box surf *tex-wood* (- wx 10f0) (- wy 8f0) (+ z1 14f0) 11f0 10f0 9f0 176 136 86)
                             (r:draw-box surf *tex-wood* (- wx 19f0) (+ wy 2f0) (+ z1 14f0) 9f0 9f0 8f0 154 114 72)
                             (r:draw-box surf *tex-cloth* (- wx 10f0) (- wy 8f0) (+ z1 23f0) 8f0 8f0 6f0 194 64 52)
                             (r:draw-box surf *tex-wood* (- wx 4f0) (+ wy 12f0) (+ z1 14f0) 4f0 4f0 22f0 116 86 56)
                             (r:draw-box surf *tex-wood* (- wx 12f0) (+ wy 16f0) (+ z1 32f0) 18f0 4f0 4f0 126 94 62)
                             ;; Moored river skiff bobbing beside pier
                             (let ((sb (* 2.5f0 (sin (* anim-phase 4f0)))))
                               (r:draw-box surf *tex-wood* (- wx 22f0) (+ wy 24f0) (+ z1 2f0 sb) 28f0 12f0 7f0 122 90 58)
                               (r:draw-box surf *tex-cloth* (- wx 18f0) (+ wy 24f0) (+ z1 9f0 sb) 4f0 14f0 16f0 232 222 194)))
                            (:iron-mine
                             ;; Quarry rockface + timber mine headframe + glowing amber iron-smelter furnace!
                             (r:draw-box surf *tex-rock* wx wy z1 44f0 36f0 26f0 116 112 108)
                             (r:draw-box surf *tex-wood* wx (+ wy 16f0) z1 20f0 8f0 24f0 112 84 56)
                             (r:draw-box surf *tex-wood* wx (+ wy 16f0) (+ z1 24f0) 26f0 6f0 5f0 128 96 64)
                             (r:draw-box surf *tex-rock* (+ wx 22f0) (- wy 8f0) z1 16f0 16f0 34f0 88 92 98)
                             (r:sprite surf *tex-mist* (+ wx 22f0) (- wy 8f0) (+ z1 38f0) 28f0 252 146 52 :mode :add :alpha 185)
                             (r:draw-cone surf *tex-rock* (- wx 16f0) (- wy 12f0) z1 18f0 24f0 94 102 114))
                            (:bandit-camp
                             ;; Jagged charred timber stockade, tattered crimson-charcoal outlaw tent, skull war-banner & smoky campfire!
                             (let ((wave (* 4f0 (sin (+ (* anim-phase 5.5f0) (* 0.03f0 wx)))))
                                   (smoke (mod (+ (* anim-phase 22f0) (* 0.25f0 (+ wx wy))) 36f0)))
                               ;; 4 jagged timber palisade walls with sharpened corner stakes
                               (r:draw-box surf *tex-wood* wx (- wy 28f0) z1 54f0 6f0 16f0 92 66 46)
                               (r:draw-box surf *tex-wood* (- wx 28f0) wy z1 6f0 48f0 15f0 88 62 44)
                               (r:draw-box surf *tex-wood* (+ wx 28f0) (- wy 4f0) z1 6f0 44f0 16f0 94 68 48)
                               (r:draw-box surf *tex-wood* (- wx 12f0) (+ wy 28f0) z1 30f0 6f0 14f0 86 60 42)
                               (r:draw-cone surf *tex-wood* (- wx 28f0) (- wy 28f0) (+ z1 14f0) 5f0 10f0 74 52 38)
                               (r:draw-cone surf *tex-wood* (+ wx 28f0) (- wy 28f0) (+ z1 14f0) 5f0 10f0 74 52 38)
                               (r:draw-cone surf *tex-wood* (- wx 28f0) (+ wy 28f0) (+ z1 14f0) 5f0 10f0 74 52 38)
                               (r:draw-cone surf *tex-wood* (+ wx 28f0) (+ wy 24f0) (+ z1 14f0) 5f0 10f0 74 52 38)
                               ;; Outlaw hideout tent & loot crates
                               (r:draw-box surf *tex-cloth* (- wx 10f0) (- wy 8f0) z1 24f0 20f0 13f0 98 34 30)
                               (r:draw-cone surf *tex-cloth* (- wx 10f0) (- wy 8f0) (+ z1 13f0) 18f0 14f0 124 38 32)
                               (r:draw-box surf *tex-wood* (+ wx 14f0) (+ wy 10f0) z1 12f0 10f0 9f0 126 94 58)
                               ;; Notched outlaw skull war-banner pole
                               (r:draw-box surf *tex-wood* (+ wx 16f0) (- wy 12f0) z1 4f0 4f0 50f0 82 58 40)
                               (r:draw-box surf *tex-cloth* (+ wx 26f0) (+ (- wy 12f0) wave) (+ z1 34f0) 20f0 4f0 14f0 186 38 34)
                               (r:draw-box surf *tex-cloth* (+ wx 26f0) (+ (- wy 10f0) wave) (+ z1 38f0) 7f0 5f0 7f0 232 222 194)
                               ;; Crackling campfire & rising smoke plume
                               (r:draw-box surf *tex-wood* (+ wx 6f0) (+ wy 6f0) z1 9f0 9f0 5f0 72 48 34)
                               (r:sprite surf *tex-mist* (+ wx 6f0) (+ wy 6f0) (+ z1 14f0) 28f0 254 134 42 :mode :add :alpha 195)
                               (r:sprite surf *tex-mist* (+ wx 6f0 (* 0.35f0 smoke)) (+ wy 6f0) (+ z1 22f0 smoke) 22f0 98 92 88 :mode :mix :alpha 135))))))

                      ;; Strategic deposits & Ancient Monoliths (rich sculpted landmarks!)
                      (case (w:hex-deposit hx)
                        (:monolith
                         (r:draw-box surf *tex-rock* wx wy z1 34f0 34f0 10f0 122 128 126)
                         (r:draw-box surf *tex-rock* wx wy (+ z1 10f0) 22f0 22f0 74f0 138 148 146)
                         (r:draw-cone surf *tex-rock* wx wy (+ z1 84f0) 15f0 16f0 148 158 156)
                         (if (eq (w:hex-ruin-state hx) :unexcavated)
                             ;; Mysterious cyan Lost Archive aura over unexcavated monolith!
                             (r:sprite surf *tex-mist* (+ wx (* 20f0 (sin (* anim-phase 2f0))))
                                       (+ wy (* 20f0 (cos (* anim-phase 2f0)))) (+ z1 54f0) 94f0 158 228 214 :mode :mix :alpha 185)
                             ;; Studied Jade-Gold Scholar Pavilion Shrine + hovering celadon lantern orb beside excavated monolith!
                             (let ((orb-z (+ z1 48f0 (* 5f0 (sin (* anim-phase 2.6f0))))))
                               (r:draw-box surf *tex-wood* (+ wx 28f0) (+ wy 16f0) z1 22f0 22f0 18f0 146 112 76)
                               (r:draw-cone surf *tex-roof* (+ wx 28f0) (+ wy 16f0) (+ z1 18f0) 20f0 14f0 64 114 102)
                               (r:sprite surf *tex-mist* (+ wx 28f0) (+ wy 16f0) (+ z1 36f0) 26f0 250 206 96 :mode :add :alpha 185)
                               (r:sprite surf *tex-mist* (+ wx (* 14f0 (cos (* anim-phase 1.8f0))))
                                         (+ wy (* 14f0 (sin (* anim-phase 1.8f0)))) orb-z 22f0 124 240 204 :mode :add :alpha 195))))
                        (:iron
                         (r:draw-cone surf *tex-rock* (+ wx 16f0) (- wy 6f0) z1 24f0 34f0 104 114 128)
                         (r:draw-cone surf *tex-rock* (- wx 14f0) (+ wy 10f0) z1 18f0 22f0 86 92 106))
                        (:horses
                         ;; Timber corral fence + pair of sculpted chestnut warhorses
                         (r:draw-box surf *tex-wood* wx (- wy 18f0) z1 46f0 4f0 9f0 132 98 66)
                         (r:draw-box surf *tex-wood* wx (+ wy 18f0) z1 46f0 4f0 9f0 132 98 66)
                         (r:draw-box surf *tex-wood* (- wx 12f0) (- wy 4f0) z1 18f0 8f0 11f0 156 106 66)
                         (r:draw-box surf *tex-wood* (- wx 4f0)  (- wy 4f0) (+ z1 10f0) 7f0 6f0 9f0 144 96 58)
                         (r:draw-box surf *tex-wood* (+ wx 10f0) (+ wy 6f0) z1 18f0 8f0 11f0 124 84 54)
                         (r:draw-box surf *tex-wood* (+ wx 18f0) (+ wy 6f0) (+ z1 10f0) 7f0 6f0 9f0 112 76 48))
                        (:salt-silk
                         ;; Gleaming salt mounds + jade-and-cream silk merchant pavilion tent
                         (r:draw-cone surf *tex-ice* (- wx 14f0) (- wy 4f0) z1 20f0 22f0 232 226 208)
                         (r:draw-cone surf *tex-ice* (+ wx 18f0) (+ wy 12f0) z1 15f0 15f0 218 212 192)
                         (r:draw-box surf *tex-cloth* (+ wx 12f0) (- wy 12f0) z1 20f0 16f0 12f0 232 222 196)
                         (r:draw-cone surf *tex-cloth* (+ wx 12f0) (- wy 12f0) (+ z1 12f0) 17f0 11f0 68 158 134))
                        (:ley-stone
                         (let ((lev (* 5f0 (sin (* anim-phase 3f0)))))
                           (r:draw-cone surf *tex-ice* wx wy (+ z1 4f0 lev) 18f0 46f0 102 222 208)
                           (r:draw-cone surf *tex-ice* (+ wx 18f0) (- wy 10f0) (+ z1 2f0) 11f0 26f0 86 196 186)
                           (r:sprite surf *tex-mist* wx wy (+ z1 38f0 lev) 58f0 112 238 218 :mode :add :alpha 165))))

                      ;; :yields Tactical Lens — Glowing Strategic Deposit Beacons & Rich-Hex 3D Yield Pips (0 B/frame)!
                      (when (eq lens :yields)
                        (let ((dep (w:hex-deposit hx)))
                          (when dep
                            (let* ((br (case dep (:salt-silk 248) (:horses 232) (:iron 146) (t 112)))
                                   (bg (case dep (:salt-silk 204) (:horses 176) (:iron 184) (t 238)))
                                   (bb (case dep (:salt-silk 88)  (:horses 98)  (:iron 226) (t 214)))
                                   (pulse (* 8f0 (sin (+ (* anim-phase 3.5f0) (* 0.02f0 wx))))))
                              (r:with-z-bias (surf 38f0)
                                (let ((rad (* +hex-rad+ 0.86f0)) (rz (+ z1 4f0)))
                                  (dotimes (ei 6)
                                    (let ((ej (if (= ei 5) 0 (1+ ei))))
                                      (r:draw-line-3d surf *tex-cloth*
                                                      (+ wx (* rad (aref r:*hex-cos* ei))) (+ wy (* rad (aref r:*hex-sin* ei))) rz
                                                      (+ wx (* rad (aref r:*hex-cos* ej))) (+ wy (* rad (aref r:*hex-sin* ej))) rz
                                                      7f0 br bg bb)))))
                              (r:sprite surf *tex-mist* wx wy (+ z1 56f0 pulse) 44f0 br bg bb :mode :add :alpha 185)))
                          (multiple-value-bind (yg ys yc yl) (w:hex-yields hx season)
                            (when (>= (+ yg ys yc yl) 6)
                              (let ((px (- wx 24f0)))
                                (when (>= yg 3)
                                  (r:draw-box surf *tex-wheat* px (+ wy 28f0) (+ z1 10f0) 10f0 10f0 (* 4f0 (float (min 6 yg) 1f0)) 234 206 98)
                                  (incf px 15f0))
                                (when (>= ys 3)
                                  (r:draw-box surf *tex-stone* px (+ wy 28f0) (+ z1 10f0) 10f0 10f0 (* 4f0 (float (min 6 ys) 1f0)) 164 182 198)
                                  (incf px 15f0))
                                (when (>= yc 3)
                                  (r:draw-box surf *tex-rock* px (+ wy 28f0) (+ z1 10f0) 10f0 10f0 (* 4f0 (float (min 6 yc) 1f0)) 248 198 78)
                                  (incf px 15f0))
                                (when (>= yl 2)
                                  (r:draw-box surf *tex-cloth* px (+ wy 28f0) (+ z1 10f0) 10f0 10f0 (* 4f0 (float (min 6 yl) 1f0)) 104 232 204)))))))

                      ;; :fog Tactical Lens — Glowing Celadon Scout Outpost Rings on Watchtowers & Frontier Forts (0 B/frame)!
                      (when (and (eq lens :fog) explored
                                 (member (w:hex-improvement hx) '(:watchtower :frontier-fort)))
                        (let ((pulse (* 6f0 (sin (+ (* anim-phase 3.2f0) (* 0.02f0 wx))))))
                          (r:with-z-bias (surf 38f0)
                            (let ((rad (* +hex-rad+ 0.86f0)) (rz (+ z1 4f0)))
                              (dotimes (ei 6)
                                (let ((ej (if (= ei 5) 0 (1+ ei))))
                                  (r:draw-line-3d surf *tex-cloth*
                                                  (+ wx (* rad (aref r:*hex-cos* ei))) (+ wy (* rad (aref r:*hex-sin* ei))) rz
                                                  (+ wx (* rad (aref r:*hex-cos* ej))) (+ wy (* rad (aref r:*hex-sin* ej))) rz
                                                  7f0 96 232 192)))))
                          (r:draw-box surf *tex-cloth* wx wy (+ z1 18f0) 6f0 6f0 56f0 104 236 198)
                          (r:sprite surf *tex-mist* wx wy (+ z1 76f0 pulse) 46f0 112 242 208 :mode :add :alpha 175)))

                      ;; :fog Tactical Lens — Pulsing Crimson Outlaw Threat Ring on Frontier Bandit Camps!
                      (when (and (eq lens :fog) explored (eq (w:hex-improvement hx) :bandit-camp))
                        (r:with-z-bias (surf 38f0)
                          (let ((rad (* +hex-rad+ 0.86f0)) (rz (+ z1 4f0)))
                            (dotimes (ei 6)
                              (let ((ej (if (= ei 5) 0 (1+ ei))))
                                (r:draw-line-3d surf *tex-cloth*
                                                (+ wx (* rad (aref r:*hex-cos* ei))) (+ wy (* rad (aref r:*hex-sin* ei))) rz
                                                (+ wx (* rad (aref r:*hex-cos* ej))) (+ wy (* rad (aref r:*hex-sin* ej))) rz
                                                7f0 232 76 62))))))

                      ;; Historic 3D Duel & Battle-Site Memorial Stele + Crossed Bronze Spears (zero-alloc!)
                      (when (and (w:hex-battle-memorial hx) (null (s:city-at camp hq hr)))
                        (r:draw-box surf *tex-stone* (- wx 26f0) (+ wy 22f0) z1 18f0 12f0 6f0 156 150 138)
                        (r:draw-box surf *tex-stone* (- wx 26f0) (+ wy 22f0) (+ z1 6f0) 10f0 6f0 28f0 184 178 164)
                        (r:streak surf *tex-rock* (- wx 34f0) (+ wy 22f0) (+ z1 4f0) (- wx 18f0) (+ wy 22f0) (+ z1 36f0) 3f0 2f0 198 164 88)
                        (r:streak surf *tex-rock* (- wx 18f0) (+ wy 22f0) (+ z1 4f0) (- wx 34f0) (+ wy 22f0) (+ z1 36f0) 3f0 2f0 198 164 88)
                        (r:sprite surf *tex-mist* (- wx 26f0) (+ wy 22f0) (+ z1 36f0) 20f0 232 98 64 :mode :add :alpha 155))

                      ;; Direct Commandery Tile Placement glowing jade rings for valid hexes!
                      (when (and place-city-id place-build-id
                                 (s:valid-tile-build-p camp place-city-id place-build-id hq hr))
                        (r:with-z-bias (surf 38f0)
                          (let ((rad (* +hex-rad+ 0.88f0)) (rz (+ z1 4f0)))
                            (dotimes (ei 6)
                              (let ((ej (if (= ei 5) 0 (1+ ei))))
                                (r:draw-line-3d surf *tex-cloth*
                                                (+ wx (* rad (aref r:*hex-cos* ei))) (+ wy (* rad (aref r:*hex-sin* ei))) rz
                                                (+ wx (* rad (aref r:*hex-cos* ej))) (+ wy (* rad (aref r:*hex-sin* ej))) rz
                                                7f0 94 228 176))))))

                      ;; 3D Settler City-Site Advisor Rings when selecting a Settler Expedition!
                      (when (and settler-hint-p (null place-city-id)
                                 (not (and (= hq cur-q) (= hr cur-r)))
                                 (<= (w:hex-distance hq hr (s:army-q cur-a) (s:army-r cur-a)) 5)
                                 (settler-advisor-site-p camp wm hq hr))
                        (r:with-z-bias (surf 39f0)
                          (let ((rad (* +hex-rad+ 0.78f0)) (rz (+ z1 4f0)))
                            (dotimes (ei 6)
                              (let ((ej (if (= ei 5) 0 (1+ ei))))
                                (r:draw-line-3d surf *tex-cloth*
                                                (+ wx (* rad (aref r:*hex-cos* ei))) (+ wy (* rad (aref r:*hex-sin* ei))) rz
                                                (+ wx (* rad (aref r:*hex-cos* ej))) (+ wy (* rad (aref r:*hex-sin* ej))) rz
                                                6f0 112 224 176))))))

                      ;; Crisp golden magnetic reticle ring around focused hex
                      (when (and (= hq cur-q) (= hr cur-r))
                        (r:with-z-bias (surf 35f0)
                          (let ((rad (* +hex-rad+ 0.94f0)) (rz (+ z1 5f0)))
                            (dotimes (ei 6)
                              (let ((ej (if (= ei 5) 0 (1+ ei))))
                                (r:draw-line-3d surf *tex-cloth*
                                                (+ wx (* rad (aref r:*hex-cos* ei))) (+ wy (* rad (aref r:*hex-sin* ei))) rz
                                                (+ wx (* rad (aref r:*hex-cos* ej))) (+ wy (* rad (aref r:*hex-sin* ej))) rz
                                                9f0 246 208 98)))))))))))

            ;; Walled Cities
            (dolist (c (s:camp-cities camp))
              (when (and (<= q0 (s:city-q c) q1) (<= r0 (s:city-r c) r1))
                (multiple-value-bind (wx wy) (hex-world-xy (s:city-q c) (s:city-r c))
                  (let ((cz (hex-top-z (w:hex-at wm (s:city-q c) (s:city-r c)))))
                    (draw-city-3d surf wx wy cz c camp anim-phase)
                    ;; :loyalty Tactical Lens — 3D City Loyalty Rings & Pulsing Crimson Revolt-Risk Warning Beacons (0 B/frame)!
                    (when (eq lens :loyalty)
                      (let* ((gov (and (s:city-governor-id c) (s:find-officer camp (s:city-governor-id c))))
                             (eff-loy (cond ((plusp (s:city-besieged-turns c)) 40)
                                            (gov (s:officer-loyalty gov))
                                            (t 78)))
                             (revolt-p (< eff-loy 58))
                             (warn-p (< eff-loy 75))
                             (rr (cond (revolt-p 246) (warn-p 242) (t 96)))
                             (gg (cond (revolt-p 72)  (warn-p 192) (t 226)))
                             (bb (cond (revolt-p 56)  (warn-p 78)  (t 172)))
                             (rad (* +hex-rad+ (if revolt-p (+ 0.90f0 (* 0.06f0 (sin (* anim-phase 5f0)))) 0.88f0)))
                             (rz (+ cz 5f0)))
                        (r:with-z-bias (surf 36f0)
                          (dotimes (ei 6)
                            (let ((ej (if (= ei 5) 0 (1+ ei))))
                              (r:draw-line-3d surf *tex-cloth*
                                              (+ wx (* rad (aref r:*hex-cos* ei))) (+ wy (* rad (aref r:*hex-sin* ei))) rz
                                              (+ wx (* rad (aref r:*hex-cos* ej))) (+ wy (* rad (aref r:*hex-sin* ej))) rz
                                              (if revolt-p 11f0 8f0) rr gg bb))))
                        (when revolt-p
                          (r:draw-box surf *tex-cloth* wx wy (+ cz 22f0) 8f0 8f0 96f0 242 74 58)
                          (dotimes (si 3)
                            (let* ((phase (mod (+ (* anim-phase 0.9f0) (* (float si 1f0) 0.33f0)) 1f0))
                                   (ang (+ (* anim-phase 2.2f0) (* (float si 1f0) 2.094f0)))
                                   (sx (+ wx (* 22f0 (cos ang))))
                                   (sy (+ wy (* 22f0 (sin ang))))
                                   (sz (+ cz 52f0 (* 68f0 phase))))
                              (r:sprite surf *tex-mist* sx sy sz 34f0 248 92 64 :mode :add :alpha 205))))
                        (when (and warn-p (not revolt-p))
                          (r:sprite surf *tex-mist* wx wy (+ cz 84f0 (* 5f0 (sin (* anim-phase 3f0)))) 46f0 246 196 84 :mode :add :alpha 160))))))))

            ;; :fog Tactical Lens — Pulsing Crimson Hostile Incursion Threat Rings around enemy Banners (0 B/frame)!
            (when (eq lens :fog)
              (let ((pid (s:house-id (s:player-house camp))))
                (dolist (a (s:camp-armies camp))
                  (let ((aq (s:army-q a)) (ar (s:army-r a)) (hid (s:army-house-id a)))
                    (when (and (not (= hid pid))
                               (not (member (s:house-treaty-with camp pid hid) '(:alliance :vassal)))
                               (<= q0 aq q1) (<= r0 ar r1)
                               (logtest pbit (w:hex-explored (w:hex-at wm aq ar))))
                      (multiple-value-bind (ax ay) (hex-world-xy aq ar)
                        (let* ((az (+ (hex-top-z (w:hex-at wm aq ar)) 5f0))
                               (rad (* +hex-rad+ (+ 0.86f0 (* 0.06f0 (sin (* anim-phase 4.5f0)))))))
                          (r:with-z-bias (surf 36f0)
                            (dotimes (ei 6)
                              (let ((ej (if (= ei 5) 0 (1+ ei))))
                                (r:draw-line-3d surf *tex-cloth*
                                                (+ ax (* rad (aref r:*hex-cos* ei))) (+ ay (* rad (aref r:*hex-sin* ei))) az
                                                (+ ax (* rad (aref r:*hex-cos* ej))) (+ ay (* rad (aref r:*hex-sin* ej))) az
                                                10f0 244 76 58))))
                          (r:sprite surf *tex-mist* ax ay (+ az 82f0 (* 6f0 (sin (* anim-phase 3.5f0)))) 54f0 246 86 64 :mode :add :alpha 190))))))))

            ;; Visible 3D Grain Supply Caravans & Living Silk Road Merchant Caravans (0 B/frame!)
            (dolist (a (s:camp-armies camp))
              (when (eq (s:army-kind a) :banner)
                (draw-supply-caravan-3d surf camp a anim-phase q0 q1 r0 r1)))
            (when (member lens '(:clean :diplomacy))
              (draw-silk-caravans-3d surf camp anim-phase q0 q1 r0 r1))
            (when (eq lens :supply)
              (let ((pid (s:house-id (s:player-house camp))))
                (dolist (a (s:camp-armies camp))
                  (when (eq (s:army-kind a) :banner)
                    (let* ((hid (s:army-house-id a))
                           (friendly-p (or (= hid pid) (member (s:house-treaty-with camp pid hid) '(:alliance :vassal))))
                           (path (s:army-supply-path a))
                           (sup (s:army-supply a))
                           (aq (s:army-q a)) (ar (s:army-r a))
                           (in-view (or (and (<= q0 aq q1) (<= r0 ar r1))
                                        (and path (some (lambda (pt) (and (<= q0 (car pt) q1) (<= r0 (cdr pt) r1))) path)))))
                      (when in-view
                        (if (and path (>= (length path) 2) (plusp sup))
                            (let ((rr (cond ((not friendly-p) 238) ((>= sup 80) 96) (t 242)))
                                  (gg (cond ((not friendly-p) 126) ((>= sup 80) 228) (t 186)))
                                  (bb (cond ((not friendly-p) 62)  ((>= sup 80) 178) (t 74)))
                                  (step-i 0))
                              ;; Golden Granary Origin Beacon at the source city hex!
                              (let* ((orig (first path))
                                     (oq (car orig)) (or* (cdr orig)))
                                (when (and (<= q0 oq q1) (<= r0 or* r1))
                                  (multiple-value-bind (ox oy) (hex-world-xy oq or*)
                                    (let ((oz (hex-top-z (w:hex-at wm oq or*))))
                                      (r:draw-box surf *tex-cloth* ox oy (+ oz 16f0) 10f0 10f0 74f0 246 208 98)
                                      (r:sprite surf *tex-mist* ox oy (+ oz 96f0) 48f0 248 214 108 :mode :add :alpha 185)))))
                              ;; Terrain-hugging elevated 3D Grain Supply Ribbon + travelling pulse / ambush stakes!
                              (loop for (p0 p1) on path while p1 do
                                (let ((q-a (car p0)) (r-a (cdr p0))
                                      (q-b (car p1)) (r-b (cdr p1)))
                                  (when (or (and (<= q0 q-a q1) (<= r0 r-a r1))
                                            (and (<= q0 q-b q1) (<= r0 r-b r1)))
                                    (multiple-value-bind (x0 y0) (hex-world-xy q-a r-a)
                                      (multiple-value-bind (x1 y1) (hex-world-xy q-b r-b)
                                        (let ((z0 (+ (hex-top-z (w:hex-at wm q-a r-a)) 26f0))
                                              (z1 (+ (hex-top-z (w:hex-at wm q-b r-b)) 26f0))
                                              (pulse (mod (+ (* anim-phase 0.75f0) (* 0.33f0 (float step-i 1f0))) 1f0)))
                                          (r:draw-line-3d surf *tex-cloth* x0 y0 z0 x1 y1 z1 18f0 rr gg bb)
                                          ;; Animated travelling grain-flow spark along ribbon!
                                          (r:sprite surf *tex-mist*
                                                    (+ x0 (* (- x1 x0) pulse))
                                                    (+ y0 (* (- y1 y0) pulse))
                                                    (+ z0 (* (- z1 z0) pulse) 8f0)
                                                    26f0 (if friendly-p 248 252) (if friendly-p 228 148) (if friendly-p 134 72)
                                                    :mode :add :alpha 195)
                                          ;; Raidable Enemy Supply Tether Ambush Marker on mid-route hex!
                                          (when (and (not friendly-p) (plusp step-i))
                                            (r:draw-box surf *tex-cloth* x0 y0 (- z0 24f0) 8f0 8f0 48f0 232 92 54)
                                            (r:sprite surf *tex-mist* x0 y0 (+ z0 30f0) 34f0 244 102 64 :mode :add :alpha 185)))))))
                                (incf step-i)))
                            ;; Broken Supply Tether: Pulsing Crimson X-Cross & Starvation Distress Beacon!
                            (when (and (<= q0 aq q1) (<= r0 ar r1))
                              (multiple-value-bind (ax ay) (hex-world-xy aq ar)
                                (let* ((az (+ (hex-top-z (w:hex-at wm aq ar)) 86f0))
                                       (bob (* 8f0 (sin (* anim-phase 4f0)))))
                                  (r:draw-line-3d surf *tex-cloth* (- ax 26f0) (- ay 26f0) (+ az bob) (+ ax 26f0) (+ ay 26f0) (+ az bob) 12f0 242 64 52)
                                  (r:draw-line-3d surf *tex-cloth* (- ax 26f0) (+ ay 26f0) (+ az bob) (+ ax 26f0) (- ay 26f0) (+ az bob) 12f0 242 64 52)
                                  (r:sprite surf *tex-mist* ax ay (+ az bob) 92f0 242 74 58 :mode :mix :alpha 215)))))))))))

            ;; :diplomacy Lens — 3D Silk Road Trade, Alliance & War Arches between Capitals (0 B/frame)!
            (when (eq lens :diplomacy)
              (let* ((pid (s:house-id (s:player-house camp)))
                     (pcap (first (s:house-cities camp pid))))
                (when pcap
                  (multiple-value-bind (px0 py0) (hex-world-xy (s:city-q pcap) (s:city-r pcap))
                    (let ((pz0 (+ (hex-top-z (w:hex-at wm (s:city-q pcap) (s:city-r pcap))) 62f0)))
                      (dolist (rh (s:camp-houses camp))
                        (unless (eql (s:house-id rh) pid)
                          (let ((tr (s:house-treaty-with camp pid (s:house-id rh)))
                                (rcap (first (s:house-cities camp (s:house-id rh)))))
                            (when (and rcap (member tr '(:trade :alliance :vassal :war)))
                              (multiple-value-bind (rx0 ry0) (hex-world-xy (s:city-q rcap) (s:city-r rcap))
                                (let ((rz0 (+ (hex-top-z (w:hex-at wm (s:city-q rcap) (s:city-r rcap))) 62f0))
                                      (rr (case tr (:war 236) (:trade 244) (t 98)))
                                      (gg (case tr (:war 68)  (:trade 198) (t 232)))
                                      (bb (case tr (:war 56)  (:trade 84)  (t 156))))
                                  (dotimes (si 8)
                                    (let* ((u0 (* (float si 1f0) 0.125f0))
                                           (u1 (* (float (1+ si) 1f0) 0.125f0))
                                           (ax (+ px0 (* (- rx0 px0) u0)))
                                           (ay (+ py0 (* (- ry0 py0) u0)))
                                           (az (+ pz0 (* (- rz0 pz0) u0) (* 180f0 u0 (- 1f0 u0))))
                                           (bx (+ px0 (* (- rx0 px0) u1)))
                                           (by (+ py0 (* (- ry0 py0) u1)))
                                           (bz (+ pz0 (* (- rz0 pz0) u1) (* 180f0 u1 (- 1f0 u1)))))
                                      (r:draw-line-3d surf *tex-cloth* ax ay az bx by bz 12f0 rr gg bb)))
                                  ;; Travelling spark along active commerce, alliance, or war-front arc!
                                  (let* ((mu (mod (+ (* anim-phase (if (eq tr :war) 0.42f0 0.25f0))
                                                     (* 0.21f0 (float (s:house-id rh) 1f0))) 1f0))
                                         (mx (+ px0 (* (- rx0 px0) mu)))
                                         (my (+ py0 (* (- ry0 py0) mu)))
                                         (mz (+ pz0 (* (- rz0 pz0) mu) (* 180f0 mu (- 1f0 mu)) 6f0)))
                                    (if (eq tr :war)
                                        (r:sprite surf *tex-mist* mx my mz 38f0 254 88 58 :mode :add :alpha 225)
                                        (r:sprite surf *tex-mist* mx my mz 34f0 255 218 112 :mode :add :alpha 210))))))))))))
                  ;; Rival-to-Rival Continental Pact & War Web Arches (zero-alloc capital lookup!)
                  (dolist (h1 (s:camp-houses camp))
                    (let ((id1 (s:house-id h1)))
                      (unless (eql id1 pid)
                        (dolist (h2 (s:camp-houses camp))
                          (let ((id2 (s:house-id h2)))
                            (when (and (< id1 id2) (not (eql id2 pid)))
                              (let ((rtr (s:house-treaty-with camp id1 id2)))
                                (when (member rtr '(:war :alliance))
                                  (let ((c1 nil) (c2 nil))
                                    (dolist (ct (s:camp-cities camp))
                                      (let ((chid (s:city-house-id ct)))
                                        (when (and (null c1) (eql chid id1)) (setf c1 ct))
                                        (when (and (null c2) (eql chid id2)) (setf c2 ct))))
                                    (when (and c1 c2)
                                      (multiple-value-bind (x1 y1) (hex-world-xy (s:city-q c1) (s:city-r c1))
                                        (multiple-value-bind (x2 y2) (hex-world-xy (s:city-q c2) (s:city-r c2))
                                          (let ((z1 (+ (hex-top-z (w:hex-at wm (s:city-q c1) (s:city-r c1))) 54f0))
                                                (z2 (+ (hex-top-z (w:hex-at wm (s:city-q c2) (s:city-r c2))) 54f0))
                                                (rr (if (eq rtr :war) 224 88))
                                                (gg (if (eq rtr :war) 64 212))
                                                (bb (if (eq rtr :war) 52 148)))
                                            (dotimes (si 6)
                                              (let* ((u0 (* (float si 1f0) 0.16666667f0))
                                                     (u1 (* (float (1+ si) 1f0) 0.16666667f0))
                                                     (ax (+ x1 (* (- x2 x1) u0)))
                                                     (ay (+ y1 (* (- y2 y1) u0)))
                                                     (az (+ z1 (* (- z2 z1) u0) (* 150f0 u0 (- 1f0 u0))))
                                                     (bx (+ x1 (* (- x2 x1) u1)))
                                                     (by (+ y1 (* (- y2 y1) u1)))
                                                     (bz (+ z1 (* (- z2 z1) u1) (* 150f0 u1 (- 1f0 u1)))))
                                                (r:draw-line-3d surf *tex-cloth* ax ay az bx by bz 8.5f0 rr gg bb))))))))))))))))))

            ;; Planned WeGo march vectors & Banner Armies
            (dolist (a (s:camp-armies camp))
              (let* ((aq (s:army-q a)) (ar (s:army-r a)))
                (when (and (<= (- q0 2) aq (+ q1 2)) (<= (- r0 2) ar (+ r1 2)))
                  (multiple-value-bind (x0 y0) (hex-world-xy (s:army-prev-q a) (s:army-prev-r a))
                    (multiple-value-bind (x1 y1) (hex-world-xy aq ar)
                      (let* ((u (if (plusp wego-t) (min 1f0 wego-t) 1f0))
                             (wx (+ x0 (* (- x1 x0) u)))
                             (wy (+ y0 (* (- y1 y0) u)))
                             (z0 (hex-top-z (w:hex-at wm aq ar))))
                        (when (and (s:army-target-q a) (s:army-target-r a) (zerop wego-t))
                          (multiple-value-bind (tx ty) (hex-world-xy (s:army-target-q a) (s:army-target-r a))
                            (let ((tz (hex-top-z (w:hex-at wm (s:army-target-q a) (s:army-target-r a)))))
                              ;; 4-segment parabolic WeGo march arc + destination pennant stake!
                              (dotimes (si 4)
                                (let* ((u0 (* 0.25f0 (float si 1f0))) (u1 (* 0.25f0 (float (1+ si) 1f0)))
                                       (ax0 (+ wx (* (- tx wx) u0))) (ay0 (+ wy (* (- ty wy) u0)))
                                       (az0 (+ z0 (* (- tz z0) u0) 36f0 (* 64f0 u0 (- 1f0 u0))))
                                       (ax1 (+ wx (* (- tx wx) u1))) (ay1 (+ wy (* (- ty wy) u1)))
                                       (az1 (+ z0 (* (- tz z0) u1) 36f0 (* 64f0 u1 (- 1f0 u1)))))
                                  (r:draw-line-3d surf *tex-cloth* ax0 ay0 az0 ax1 ay1 az1 11f0 246 208 98)))
                              (r:draw-box surf *tex-wood* tx ty tz 4f0 4f0 56f0 134 102 68)
                              (r:draw-box surf *tex-cloth* (+ tx 14f0) ty (+ tz 36f0) 22f0 4f0 16f0 232 94 64)
                              (r:sprite surf *tex-mist* tx ty (+ tz 18f0) 34f0 248 210 98 :mode :add :alpha 165))))
                        ;; Kinetic WeGo marching dust / snow kick plumes (or river barge wake!) while moving!
                        (when (and (plusp wego-t)
                                   (or (/= (s:army-q a) (s:army-prev-q a))
                                       (/= (s:army-r a) (s:army-prev-r a))))
                          (let* ((dx (- x0 x1)) (dy (- y0 y1))
                                 (dl (max 1f0 (sqrt (+ (* dx dx) (* dy dy)))))
                                 (ux (/ dx dl)) (uy (/ dy dl))
                                 (emb (s:army-embarked-p a))
                                 (win (eq season :winter)))
                            (r:sprite surf *tex-mist* (+ wx (* ux 24f0)) (+ wy (* uy 24f0)) (+ z0 16f0)
                                      38f0 (if emb 212 (if win 228 206)) (if emb 238 (if win 236 188)) (if emb 234 (if win 242 146))
                                      :mode :mix :alpha 135)
                            (r:sprite surf *tex-mist* (+ wx (* ux 46f0)) (+ wy (* uy 46f0)) (+ z0 24f0)
                                      50f0 (if emb 196 (if win 218 198)) (if emb 232 (if win 228 182)) (if emb 226 (if win 236 142))
                                      :mode :mix :alpha 95)))
                        (draw-army-3d surf wx wy z0 a camp anim-phase)))))))

            ;; Live Ghost WeGo March Preview Arc while selecting a destination hex!
            (when (and march-from-id (zerop wego-t))
              (let ((ma (s:find-army camp march-from-id)))
                (when (and ma (not (and (= (s:army-q ma) cur-q) (= (s:army-r ma) cur-r))))
                  (multiple-value-bind (sx sy) (hex-world-xy (s:army-q ma) (s:army-r ma))
                    (multiple-value-bind (tx ty) (hex-world-xy cur-q cur-r)
                      (let ((sz (hex-top-z (w:hex-at wm (s:army-q ma) (s:army-r ma))))
                            (tz (hex-top-z (w:hex-at wm cur-q cur-r))))
                        (dotimes (si 4)
                          (let* ((u0 (* 0.25f0 (float si 1f0))) (u1 (* 0.25f0 (float (1+ si) 1f0)))
                                 (ax0 (+ sx (* (- tx sx) u0))) (ay0 (+ sy (* (- ty sy) u0)))
                                 (az0 (+ sz (* (- tz sz) u0) 38f0 (* 78f0 u0 (- 1f0 u0))))
                                 (ax1 (+ sx (* (- tx sx) u1))) (ay1 (+ sy (* (- ty sy) u1)))
                                 (az1 (+ sz (* (- tz sz) u1) 38f0 (* 78f0 u1 (- 1f0 u1)))))
                            (r:draw-line-3d surf *tex-cloth* ax0 ay0 az0 ax1 ay1 az1 12f0 108 232 186)))
                        (r:sprite surf *tex-mist* tx ty (+ tz 24f0) 44f0 112 238 192 :mode :add :alpha 185)))))))

            ;; Seasonal 3D atmospheric weather particles & celestial Omen sky phenomenon!
            (draw-seasonal-weather surf cx cy season anim-phase (s:camp-omen camp))
            (when (member omen '(:amber-comet :blood-eclipse :pale-aurora :early-frost :jade-rain))
              (r:with-z-bias (surf 2800f0)
                (draw-omen-sky-3d surf cx cy orbit zoom omen anim-phase)))))))))

;;; ==================== 2. FULL 3D PREP-ONLY AUTO-BATTLER ARENA ====================
(defun draw-tiled-quad (surf tex x0 y0 x1 y1 z nx ny r g b &key (road-band nil))
  "Subdivide large battle ground/water quads into crisp tiles so painter's Z-sort never slices units."
  (let ((dx (/ (- (float x1 1f0) (float x0 1f0)) (float nx 1f0)))
        (dy (/ (- (float y1 1f0) (float y0 1f0)) (float ny 1f0))))
    (dotimes (iy ny)
      (dotimes (ix nx)
        (let* ((ax (+ x0 (* ix dx))) (bx (+ ax dx))
               (ay (+ y0 (* iy dy))) (by (+ ay dy))
               (cy (* 0.5f0 (+ ay by)))
               (on-road (and road-band (< (abs cy) 62f0)))
               (dv (- (mod (+ (* ix 19) (* iy 29)) 13) 6))
               (tr (max 0 (min 255 (+ (if on-road (+ r 14) r) dv))))
               (tg (max 0 (min 255 (+ (if on-road (+ g 8)  g) dv))))
               (tb (max 0 (min 255 (+ (if on-road (- b 8)  b) (ash dv -1))))))
          (r:draw-quad surf (if on-road *tex-stone* tex) ax ay z bx ay z bx by z ax by z tr tg tb))))))

(defun render-battle-3d (surf bat anim-phase &key (cam-orbit 0f0) (cam-zoom 1f0))
  "Render early-PS2 3D tactical battle arena with seasonal sky/weather, spectator orbit/zoom,
   War-Junk deck elevation, hit-flash, gate-breach rubble, and mid-battle 1v1 Officer Duels!"
  (let* ((arena (b:battle-arena bat))
         (season (b:battle-season bat))
         (base-z (if (eq arena :water) 18f0 0f0)))
    (multiple-value-bind (sr sg sb)
        (ecase season
          (:spring (values 188 198 182))
          (:summer (values 206 196 170))
          (:autumn (values 214 192 158))
          (:winter (values 192 210 218)))
      (r:clear-surface surf sr sg sb)
      (r:set-fog surf sr sg sb 760f0 1420f0))
    ;; Dynamic tactical camera: tracks battle center, supports live spectator orbit/zoom, zooms for 1v1 Duels!
    (let* ((duel-p (eq (b:battle-duel-state bat) :active))
           (fx 0f0) (fy -10f0) (cnt 0))
      (dolist (u (b:battle-squads bat))
        (when (> (b:bsquad-hp u) 0f0)
          (incf fx (b:bsquad-x u)) (incf fy (b:bsquad-y u)) (incf cnt)))
      (let* ((cx (if duel-p (b:battle-duel-x bat) (* 0.45f0 (/ fx (float (max 1 cnt) 1f0)))))
             (cy (if duel-p (b:battle-duel-y bat) (* 0.35f0 (/ fy (float (max 1 cnt) 1f0)))))
             (ang (+ (float cam-orbit 1f0) (* (if duel-p 0.14f0 0.045f0) (sin (* anim-phase 0.55f0)))))
             (rad (* (if duel-p 350f0 535f0) (float cam-zoom 1f0)))
             ;; Subtle PS2 impact camera shake on Siege Gate Breach or 1v1 Duel blade clash!
             (shake (cond ((plusp (b:battle-breach-flash bat)) (* 11f0 (sin (* anim-phase 52f0))))
                          ((and duel-p (> (abs (sin (* anim-phase 14f0))) 0.90f0)) (* 5f0 (cos (* anim-phase 48f0))))
                          (t 0f0)))
             (ex (+ cx (* rad (sin ang)) shake))
             (ey (+ cy (* rad (cos ang))))
             (ez (+ (* (if duel-p 220f0 345f0) (float cam-zoom 1f0)) (* 0.5f0 shake))))
        (r:look-at surf ex ey ez (+ cx (* 0.4f0 shake)) cy (+ base-z (if duel-p 28f0 24f0)) :width (if duel-p 0.96f0 1.12f0))))
    (multiple-value-bind (gr gg gb)
        (ecase season
          (:spring (values 144 160 108))
          (:summer (values 156 152 104))
          (:autumn (values 186 154 96))
          (:winter (values 174 186 184)))
    ;; Distant ink-wash shan-shui horizon peaks, drifting valley mist clouds, celestial omen sky & pines!
    (r:with-z-bias (surf 2600f0)
      (let ((mr (if (eq season :winter) 168 128))
            (mg (if (eq season :winter) 178 130))
            (mb (if (eq season :winter) 184 116)))
        (r:draw-cone surf *tex-rock* -360 -310 0 145 168 mr mg mb)
        (r:draw-cone surf *tex-rock* -220 -290 0 96 108 (- mr 10) (- mg 8) (- mb 6))
        (r:draw-cone surf *tex-rock*  -85 -340 0 165 192 (+ mr 4) (+ mg 4) (+ mb 4))
        (r:draw-cone surf *tex-rock*   95 -295 0 92 104 (- mr 8) (- mg 6) (- mb 4))
        (r:draw-cone surf *tex-rock*  235 -330 0 158 178 (- mr 4) (- mg 4) mb)
        ;; Drifting shan-shui ink-wash mist clouds gliding across the distant mountain foothills
        (dotimes (mi 3)
          (let* ((fmi (float mi 1f0))
                 (mx (+ -250f0 (* fmi 250f0) (* 36f0 (sin (+ (* anim-phase 0.25f0) (* fmi 1.7f0))))))
                 (mz (+ 22f0 (* fmi 10f0))))
            (r:sprite surf *tex-mist* mx -284f0 mz 155f0
                      (if (eq season :autumn) 236 226) (if (eq season :autumn) 220 234) (if (eq season :autumn) 198 228)
                      :mode :mix :alpha 122))))
      (draw-tree-3d surf -350f0 -205f0 0f0 1.2f0 season)
      (draw-tree-3d surf -295f0 -225f0 0f0 1.0f0 season)
      (draw-tree-3d surf  325f0 -210f0 0f0 1.15f0 season))
    ;; Celestial Omen Sky Phenomenon framed cleanly in the mountain valley horizon below the Battle HUD!
    (let ((omen (b:battle-omen bat)))
      (when (member omen '(:blood-eclipse :amber-comet :pale-aurora))
        (r:with-z-bias (surf 2000f0)
          (case omen
            (:blood-eclipse
             (r:sprite surf *tex-mist* 215f0 -285f0 46f0 86f0 236 74 44 :mode :add :alpha 235)
             (r:sprite surf *tex-mist* 215f0 -284f0 46f0 52f0 254 148 68 :mode :add :alpha 230)
             (r:sprite surf *tex-mist* 215f0 -283f0 46f0 36f0 22  10 14 :mode :mix :alpha 252))
            (:amber-comet
             (let ((cx (+ -215f0 (* 24f0 (sin (* anim-phase 0.5f0))))))
               (r:streak surf *tex-ice* cx -285f0 44f0 (- cx 96f0) -285f0 70f0 16f0 4f0 250 188 78 :mode :add :alpha 205)
               (r:sprite surf *tex-mist* cx -285f0 44f0 46f0 255 218 112 :mode :add :alpha 240)))
            (:pale-aurora
             (dotimes (ai 4)
               (let ((ax (+ -240f0 (* (float ai 1f0) 155f0))))
                 (r:streak surf *tex-ice* ax -285f0 26f0 (+ ax 82f0) -285f0 (+ 58f0 (* 12f0 (sin (+ (* anim-phase 1.4f0) (float ai 1f0)))))
                           28f0 10f0 112 238 208 :mode :add :alpha 145))))))))
    (case arena
      (:water
       (r:with-z-bias (surf 1400f0)
         (draw-tiled-quad surf (if (eq season :winter) *tex-ice* *tex-water*) -480 -300 480 300 0 8 6
                          (if (eq season :winter) 144 68) (if (eq season :winter) 188 148) (if (eq season :winter) 202 142)))
       ;; Twin antiquity War-Junks lashed together for deck boarding combat!
       (let ((ac (b:battle-att-color bat)) (dc (b:battle-def-color bat)))
         (r:with-z-bias (surf 600f0)
           (r:draw-box surf *tex-wood* -145 0 2 228 264 16 132 98 66)
           (r:draw-box surf *tex-wood*  145 0 2 228 264 16 124 92 62)
           ;; Raised gunwales with vermilion & faction lacquer trim
           (r:draw-box surf *tex-wood* -145 -128 18 228 8 10 108 78 52)
           (r:draw-box surf *tex-wood* -145  128 18 228 8 10 108 78 52)
           (r:draw-box surf *tex-cloth* -145 -128 28 226 5 4 (first ac) (second ac) (third ac))
           (r:draw-box surf *tex-wood*  145 -128 18 228 8 10 102 74 50)
           (r:draw-box surf *tex-wood*  145  128 18 228 8 10 102 74 50)
           (r:draw-box surf *tex-cloth*  145 -128 28 226 5 4 (first dc) (second dc) (third dc))
           ;; Twin wooden boarding ramps with dark iron grappling cleats & taut grappling-hook ropes!
           (r:draw-box surf *tex-wood* 0 -58 14 78 38 6 154 122 84)
           (r:draw-box surf *tex-wood* 0  58 14 78 38 6 154 122 84)
           (r:draw-box surf *tex-rock* -34 -58 20 8 36 3 78 82 88)
           (r:draw-box surf *tex-rock*  34 -58 20 8 36 3 78 82 88)
           (r:draw-box surf *tex-rock* -34  58 20 8 36 3 78 82 88)
           (r:draw-box surf *tex-rock*  34  58 20 8 36 3 78 82 88)
           (r:draw-line-3d surf *tex-wood* -44f0 -96f0 24f0 44f0 -88f0 24f0 3.5f0 166 138 94)
           (r:draw-line-3d surf *tex-wood* -44f0  96f0 24f0 44f0  88f0 24f0 3.5f0 166 138 94)
           ;; Gilded Bronze Prow Finials & Bow Signal Lanterns on both War-Junks
           (r:draw-cone surf *tex-rock* -42 128 28 8 18 228 186 92)
           (r:draw-cone surf *tex-rock*  42 128 28 8 18 228 186 92)
           (r:sprite surf *tex-mist* -42f0 128f0 46f0 24f0 252 194 86 :mode :add :alpha 165)
           (r:sprite surf *tex-mist*  42f0 128f0 46f0 24f0 252 194 86 :mode :add :alpha 165)
           ;; 5 Synchronized Rowing Sweep-Oars along each War-Junk's outer flank (+ water splash foam!)
           (let ((frozen-p (or (eq season :winter) (eq (b:battle-omen bat) :early-frost)))
                 (oswing (* 14f0 (sin (* anim-phase 3.4f0))))
                 (odip   (* 5f0  (cos (* anim-phase 3.4f0)))))
             (dotimes (oi 5)
               (let* ((oy (+ -84f0 (* (float oi 1f0) 42f0)))
                      (oz (+ 6f0 (if frozen-p 4f0 odip)))
                      (sw (if frozen-p 0f0 oswing)))
                 (r:draw-line-3d surf *tex-wood* -256f0 oy 14f0 -300f0 (+ oy sw) oz 4.0f0 142 106 68)
                 (r:draw-line-3d surf *tex-wood*  256f0 oy 14f0  300f0 (- oy sw) oz 4.0f0 136 100 64)
                 (when (and (not frozen-p) (< odip 0f0))
                   (r:sprite surf *tex-mist* -300f0 (+ oy sw) 4f0 18f0 218 244 242 :mode :add :alpha 115)
                   (r:sprite surf *tex-mist*  300f0 (- oy sw) 4f0 18f0 218 244 242 :mode :add :alpha 115))))))
         ;; Stern Pagoda Deckhouses + Warm Ship Lanterns + Bamboo-Battened Junk Sails & Faction Pennants!
         (r:draw-box surf *tex-wood* -230 -88 18 52 72 34 148 118 84)
         (r:draw-box surf *tex-wood*  230 -88 18 52 72 34 142 114 82)
         (r:with-z-bias (surf -28f0)
           (r:draw-cone surf *tex-roof* -230 -88 52 44 24 62 68 74)
           (r:draw-cone surf *tex-roof*  230 -88 52 44 24 62 68 74)
           (r:sprite surf *tex-mist* -204f0 -54f0 44f0 28f0 250 192 86 :mode :add :alpha 165)
           (r:sprite surf *tex-mist*  204f0 -54f0 44f0 28f0 250 192 86 :mode :add :alpha 165))
         ;; Left & Right Masts + Bamboo-Battened Square Sails + Fluttering Masthead Pennants!
         (let ((pw (* 3.5f0 (sin (* anim-phase 6.5f0)))))
           (r:draw-box surf *tex-wood*  -165 -112 18 6 6 126 102 76 50)
           (r:draw-box surf *tex-cloth* -165 -112 46 66 6 68 232 220 192)
           (r:draw-box surf *tex-wood*  -165 -108 62 68 3 3 118 88 58)
           (r:draw-box surf *tex-wood*  -165 -108 84 68 3 3 118 88 58)
           (r:draw-box surf *tex-cloth* -146 (+ -112f0 pw) 122 34 4 16 (first ac) (second ac) (third ac))
           (r:draw-box surf *tex-wood*   165 -112 18 6 6 126 102 76 50)
           (r:draw-box surf *tex-cloth*  165 -112 46 66 6 68 226 214 186)
           (r:draw-box surf *tex-wood*   165 -108 62 68 3 3 114 84 56)
           (r:draw-box surf *tex-wood*   165 -108 84 68 3 3 114 84 56)
           (r:draw-box surf *tex-cloth*  146 (+ -112f0 (- pw)) 122 34 4 16 (first dc) (second dc) (third dc))
           ;; P254 Swinging Lacquer War-Junk Deck Lanterns hung from fore/aft timber gibbets (0 B/frame)
           (let ((lsw1 (* 6.5f0 (sin (* anim-phase 2.8f0))))
                 (lsw2 (* 6.5f0 (cos (* anim-phase 2.8f0)))))
             (dolist (lx '(-108f0 108f0))
               (let* ((sy (if (< lx 0f0) lsw1 lsw2))
                      (ly (+ -112f0 sy)))
                 (r:draw-box surf *tex-wood* lx -112f0 18f0 4f0 4f0 50f0 112 82 54)
                 (r:draw-line-3d surf *tex-wood* lx -112f0 66f0 lx ly 48f0 2.0f0 94 72 48)
                 (r:draw-box surf *tex-cloth* lx ly 42f0 8f0 8f0 10f0 218 68 42)
                 (r:sprite surf *tex-mist* lx ly 46f0 (+ 24f0 (* 3f0 (abs (sin (* anim-phase 5.5f0)))))
                           254 188 76 :mode :add :alpha 180)))
             (dolist (lx '(-212f0 212f0))
               (let* ((sy (if (< lx 0f0) (- lsw2) (- lsw1)))
                      (ly (+ 114f0 sy)))
                 (r:draw-box surf *tex-wood* lx 114f0 18f0 4f0 4f0 46f0 112 82 54)
                 (r:draw-line-3d surf *tex-wood* lx 114f0 62f0 lx ly 46f0 2.0f0 94 72 48)
                 (r:draw-box surf *tex-cloth* lx ly 40f0 8f0 8f0 10f0 218 68 42)
                 (r:sprite surf *tex-mist* lx ly 44f0 22f0 254 182 72 :mode :add :alpha 165)))))
         ;; Animated gentle water foam ripples (non-winter) OR jagged pack-ice pressure cracks (Winter/Early Frost)!
         (if (or (eq season :winter) (eq (b:battle-omen bat) :early-frost))
             (r:with-z-bias (surf 1200f0)
               (dotimes (ci 4)
                 (let* ((cy (+ -135f0 (* (float ci 1f0) 90f0)))
                        (off (* 22f0 (if (evenp ci) 1f0 -1f0))))
                   (r:draw-line-3d surf *tex-ice* -260f0 cy 2f0 -335f0 (+ cy off) 2f0 3.0f0 218 242 250)
                   (r:draw-line-3d surf *tex-ice* -335f0 (+ cy off) 2f0 -385f0 (- cy (* 0.5f0 off)) 2f0 2.0f0 202 232 246)
                   (r:draw-line-3d surf *tex-ice*  260f0 cy 2f0  335f0 (- cy off) 2f0 3.0f0 218 242 250)
                   (r:draw-line-3d surf *tex-ice*  335f0 (- cy off) 2f0  385f0 (+ cy (* 0.5f0 off)) 2f0 2.0f0 202 232 246))))
             (dotimes (ri 4)
               (let ((ry (+ -110f0 (* 72f0 ri) (* 18f0 (sin (+ (* anim-phase 2.4f0) ri))))))
                 (r:sprite surf *tex-mist* -264f0 ry 6f0 32f0 210 236 232 :mode :mix :alpha 105)
                 (r:sprite surf *tex-mist*  264f0 ry 6f0 32f0 210 236 232 :mode :mix :alpha 105))))))
      (:ford
       (r:with-z-bias (surf 1400f0)
         (draw-tiled-quad surf *tex-grass* -480 -300 -64 300 0 4 6 gr gg gb :road-band t)
         (draw-tiled-quad surf *tex-grass*   64 -300 480 300 0 4 6 gr gg gb :road-band t)
         (draw-tiled-quad surf (if (eq season :winter) *tex-ice* *tex-water*) -54 -300 54 300 -16 2 8
                          (if (eq season :winter) 186 76) (if (eq season :winter) 226 156) (if (eq season :winter) 236 146)))
       ;; Sloped earthen river banks + Stone arched bridge + 4 Vermilion Lacquer Lantern Posts!
       (r:with-z-bias (surf 600f0)
         (r:draw-quad surf *tex-rock* -64 -300 0 -52 -300 -18 -52 300 -18 -64 300 0 116 102 74)
         (r:draw-quad surf *tex-rock*  64 -300 0  52 -300 -18  52 300 -18  64 300 0 116 102 74)
         (r:draw-box surf *tex-stone* 0 0 -6 148 122 18 188 180 160)
         (r:draw-box surf *tex-stone* 0 -58 12 146 10 16 168 160 142)
         (r:draw-box surf *tex-stone* 0  58 12 146 10 16 168 160 142))
       (dolist (px '(-68 68))
         (dolist (py '(-58 58))
           (r:draw-box surf *tex-cloth* px py 28 8 8 24 186 62 46)
           (r:sprite surf *tex-mist* (float px 1f0) (float py 1f0) 56f0
                     (+ 25f0 (* 3f0 (sin (+ (* anim-phase 8f0) px)))) 250 196 92 :mode :add :alpha 160)))
       ;; Animated celadon river current foam streaks (non-winter) OR jagged frozen ice-fissure cracks (Winter/Early Frost)!
       (if (or (eq season :winter) (eq (b:battle-omen bat) :early-frost))
           (r:with-z-bias (surf 1200f0)
             (dotimes (ci 4)
               (let* ((cy (case ci (0 -215f0) (1 -118f0) (2 96f0) (t 186f0)))
                      (mid-x (if (evenp ci) -14f0 16f0)))
                 (r:draw-line-3d surf *tex-ice* -48f0 cy -14f0 mid-x (+ cy 22f0) -14f0 3.0f0 226 246 252)
                 (r:draw-line-3d surf *tex-ice* mid-x (+ cy 22f0) -14f0 48f0 (- cy 12f0) -14f0 2.5f0 206 236 248)
                 (r:draw-line-3d surf *tex-ice* mid-x (+ cy 22f0) -14f0 (+ mid-x 18f0) (+ cy 54f0) -14f0 2.0f0 194 226 242))))
           (dotimes (ci 4)
             (let ((cy (- (mod (+ (* anim-phase 65f0) (* ci 140f0)) 520f0) 260f0))
                   (cx (if (evenp ci) -22f0 22f0)))
               (r:streak surf *tex-mist* cx cy -13f0 cx (+ cy 36f0) -13f0 6f0 2f0 198 234 228 :mode :mix :alpha 115))))
       ;; Watchtower gatehouse behind left flank + Riverbank War-Banner Braziers on both banks!
       (r:draw-box surf *tex-stone* -320 -130 0 44 120 56 184 176 156)
       (r:with-z-bias (surf -28f0)
         (r:draw-cone surf *tex-roof* -320 -130 56 46 32 62 68 74))
       (let ((ac (b:battle-att-color bat)) (dc (b:battle-def-color bat)))
         (r:draw-box surf *tex-wood* -118 -108 0 6 6 58 112 82 54)
         (r:draw-box surf *tex-cloth* -106 -108 38 22 4 16 (first ac) (second ac) (third ac))
         (r:sprite surf *tex-mist* -118f0 -92f0 20f0 24f0 252 174 68 :mode :add :alpha 165)
         (r:draw-box surf *tex-wood*  118 -108 0 6 6 58 112 82 54)
         (r:draw-box surf *tex-cloth*  106 -108 38 22 4 16 (first dc) (second dc) (third dc))
         (r:sprite surf *tex-mist*  118f0 -92f0 20f0 24f0 252 174 68 :mode :add :alpha 165)))
      (:siege
       (r:with-z-bias (surf 1400f0)
         (draw-tiled-quad surf *tex-grass* -480 -300 480 300 0 8 6 gr gg gb :road-band t))
       ;; Walled Citadel Rampart, Battlement Merlons, Corner Towers, Scaling Ladders & Destructible Gate!
       (r:draw-box surf *tex-stone* 42 -150 0 46 196 68 186 178 158)
       (r:draw-box surf *tex-stone* 42  150 0 46 196 68 186 178 158)
       ;; Crenellated stone merlons crowning upper ramparts (+ Winter snow-dusted parapet caps!)
       (dotimes (mi 4)
         (let ((my (+ 96f0 (* (float mi 1f0) 42f0))))
           (r:draw-box surf *tex-stone* 22 (- my) 68 10 18 12 194 186 166)
           (r:draw-box surf *tex-stone* 22 my     68 10 18 12 194 186 166)))
       (when (or (eq season :winter) (eq (b:battle-omen bat) :early-frost))
         (r:draw-box surf *tex-ice* 42 -150 68 48 196 4 224 236 242)
         (r:draw-box surf *tex-ice* 42  150 68 48 196 4 224 236 242))
       ;; Twin angled Timber Siege Scaling Ladders leaning against north & south walls + P254 Assault Climbers!
       (let ((ac (b:battle-att-color bat)) (dc (b:battle-def-color bat)))
         (dolist (ly '(-122f0 122f0))
           (r:draw-line-3d surf *tex-wood* -8f0 (- ly 7f0) 2f0 18f0 (- ly 7f0) 68f0 4f0 138 98 62)
           (r:draw-line-3d surf *tex-wood* -8f0 (+ ly 7f0) 2f0 18f0 (+ ly 7f0) 68f0 4f0 138 98 62)
           (dotimes (ri 4)
             (let* ((u (+ 0.18f0 (* (float ri 1f0) 0.21f0)))
                    (rx (+ -8f0 (* 26f0 u)))
                    (rz (+ 2f0 (* 66f0 u))))
               (r:draw-line-3d surf *tex-wood* rx (- ly 7f0) rz rx (+ ly 7f0) rz 3f0 156 116 74)))
           ;; 2 Animated Attacker Storming Climbers ascending each ladder w/ raised bucklers (0 B/frame)
           (dotimes (ci 2)
             (let* ((cu (mod (+ (* anim-phase 0.42f0) (* 0.46f0 (float ci 1f0)) (if (< ly 0f0) 0.12f0 0.34f0)) 0.84f0))
                    (cx (+ -10f0 (* 25f0 cu)))
                    (cz (+ 6f0 (* 62f0 cu)))
                    (sw (* 1.8f0 (sin (+ (* anim-phase 7.5f0) (* 2.1f0 (float ci 1f0)))))))
               (r:draw-box surf *tex-cloth* cx (+ ly sw) cz 6f0 7f0 11f0 (first ac) (second ac) (third ac))
               (r:draw-box surf *tex-skin*  cx (+ ly sw) (+ cz 11f0) 5f0 5f0 5f0 222 190 156)
               (r:draw-box surf *tex-wood*  (+ cx 4f0) (- ly 4f0) (+ cz 6f0) 3f0 8f0 9f0 148 112 72)))
           ;; Defender Rampart Spearman repelling climbers from the parapet!
           (let ((thrust (* 5f0 (sin (+ (* anim-phase 6.2f0) (if (< ly 0f0) 0f0 1.6f0))))))
             (r:draw-box surf *tex-cloth* 28f0 ly 68f0 7f0 8f0 12f0 (first dc) (second dc) (third dc))
             (r:draw-box surf *tex-skin*  28f0 ly 80f0 5f0 5f0 5f0 218 186 154)
             (r:draw-line-3d surf *tex-wood* 26f0 ly 77f0 (+ 10f0 thrust) ly (+ 58f0 (* 0.6f0 thrust)) 2.5f0 162 126 82))))
       ;; Attacker forward timber siege mantlets & assault braziers
       (r:draw-box surf *tex-wood* -196 -108 0 14 48 26 116 82 52)
       (r:draw-box surf *tex-wood* -196  108 0 14 48 26 116 82 52)
       (r:sprite surf *tex-mist* -196f0 -108f0 32f0 26f0 252 162 64 :mode :add :alpha 165)
       (r:sprite surf *tex-mist* -196f0  108f0 32f0 26f0 252 162 64 :mode :add :alpha 165)
       (r:draw-box surf *tex-stone* 42 -58 0 58 42 94 176 168 150)
       (r:draw-box surf *tex-stone* 42  58 0 58 42 94 176 168 150)
       (r:draw-box surf *tex-wood* 42 0 64 50 96 28 148 122 92)
       (r:with-z-bias (surf -28f0)
         (r:draw-cone surf *tex-roof* 42 -58 94 38 26 62 68 74)
         (r:draw-cone surf *tex-roof* 42  58 94 38 26 62 68 74)
         (r:draw-cone surf *tex-roof* 42 0 92 58 34 58 64 70)
         ;; Draped Defender faction war-banners & warm rampart signal braziers!
         (let ((dc (b:battle-def-color bat)))
           (r:draw-box surf *tex-cloth* 12 -58 46 4 14 34 (first dc) (second dc) (third dc))
           (r:draw-box surf *tex-cloth* 12  58 46 4 14 34 (first dc) (second dc) (third dc))
           (r:sprite surf *tex-mist* 42f0 -58f0 124f0 36f0 250 176 74 :mode :add :alpha 185)
           (r:sprite surf *tex-mist* 42f0  58f0 124f0 36f0 250 176 74 :mode :add :alpha 185)))
       (if (> (b:battle-gate-hp bat) 0f0)
           (progn
             (r:draw-box surf *tex-wood* 42 0 0 28 84 62 118 82 52)
             ;; Rising siege smoke wisps, progressive structural gate cracks & flying timber splinter bursts!
             (let ((ghp-frac (/ (b:battle-gate-hp bat) (max 1f0 (b:battle-gate-max-hp bat)))))
               (when (< ghp-frac 0.65f0)
                 ;; Jagged dark fracture cracks across the battered gatehouse face & chipped masonry rubble!
                 (r:draw-line-3d surf *tex-rock* 27f0 -26f0 48f0 27f0 -6f0 28f0 4.0f0 42 32 24)
                 (r:draw-line-3d surf *tex-rock* 27f0 -6f0 28f0 27f0 18f0 12f0 3.5f0 36 28 22)
                 (r:draw-line-3d surf *tex-rock* 27f0 22f0 52f0 27f0 4f0 30f0 3.5f0 42 32 24)
                 (r:draw-box surf *tex-stone* 18 -18 0 12 10 7 152 146 132)
                 (r:draw-box surf *tex-wood*  20  22 0 14 8  5 96 68 44)
                 (when (< ghp-frac 0.35f0)
                   (r:sprite surf *tex-mist* 25f0 0f0 28f0 36f0 252 138 52 :mode :add :alpha 175)))
               (when (< ghp-frac 0.85f0)
                 (let* ((sm (mod (* anim-phase 1.4f0) 1f0))
                        (sp (* 18f0 sm)))
                   (r:streak surf *tex-wood* 24f0 -12f0 32f0 (- 10f0 sp) (- -22f0 (* 0.4f0 sp)) (+ 42f0 (* 0.5f0 sp)) 4.5f0 2.0f0 176 124 72 :mode :mix :alpha 220)
                   (r:streak surf *tex-wood* 24f0  10f0 28f0 (- 12f0 sp) (+ 22f0 (* 0.4f0 sp)) (+ 38f0 (* 0.4f0 sp)) 4.5f0 2.0f0 162 114 66 :mode :mix :alpha 210)
                   (r:streak surf *tex-stone* 24f0 0f0  44f0 (- 8f0 sp)  (* 6f0 (sin (* anim-phase 9f0))) (+ 54f0 (* 0.5f0 sp)) 4.0f0 2.0f0 204 196 178 :mode :mix :alpha 200)
                   (r:sprite surf *tex-mist* 28f0 -14f0 (+ 54f0 (* 36f0 sm)) 44f0 218 148 92 :mode :mix :alpha 145)
                   (r:sprite surf *tex-mist* 32f0  16f0 (+ 62f0 (* 32f0 (mod (+ sm 0.5f0) 1f0))) 48f0 176 158 142 :mode :mix :alpha 125)))))
           ;; Shattered charred timber & stone gatehouse rubble!
           (progn
             (r:with-z-bias (surf 200f0)
               (r:draw-box surf *tex-wood*  26 -24 0 22 14 10 88 60 40)
               (r:draw-box surf *tex-stone* 52  18 0 18 18 12 148 142 128)
               (r:draw-box surf *tex-wood*  38  30 0 26 10  8 76 52 36)
               (r:draw-box surf *tex-stone* 18  10 0 16 14  9 138 132 118)
               ;; Smoldering ember coals & curling smoke plumes rising from shattered gatehouse timbers!
               (let ((smk1 (+ 18f0 (mod (* anim-phase 22f0) 48f0)))
                     (smk2 (+ 14f0 (mod (+ 24f0 (* anim-phase 22f0)) 48f0))))
                 (r:sprite surf *tex-mist* 36f0 -14f0 14f0 28f0 248 136 52 :mode :add :alpha 165)
                 (r:sprite surf *tex-mist* 42f0  16f0 12f0 24f0 244 128 48 :mode :add :alpha 145)
                 (r:sprite surf *tex-mist* (+ 36f0 (* 4f0 (sin (* anim-phase 2f0)))) -12f0 smk1 36f0 68 64 60 :mode :mix :alpha 110)
                 (r:sprite surf *tex-mist* (+ 44f0 (* 4f0 (cos (* anim-phase 2f0))))  18f0 smk2 32f0 64 60 58 :mode :mix :alpha 98)))
             (when (plusp (b:battle-breach-flash bat))
               (r:sprite surf *tex-mist* 38f0 0f0 38f0 140f0 248 184 96 :mode :add :alpha 210)))))
      (t
       (let* ((terr (b:battle-terrain bat))
              (fr (if (eq terr :forest) (max 60 (- gr 22)) gr))
              (fg (if (eq terr :forest) (min 220 (+ gg 14)) gg))
              (fb (if (eq terr :forest) (max 60 (- gb 14)) gb)))
         (r:with-z-bias (surf 1400f0)
           (draw-tiled-quad surf (if (eq terr :hill) *tex-rock* *tex-grass*) -480 -300 480 300 0 8 6 fr fg fb :road-band t))
         ;; Opposing Commander War-Camp Pavilions, Tall War-Standards, Signal Braziers & Terrain Features!
         (let ((ac (b:battle-att-color bat)) (dc (b:battle-def-color bat))
               (fw (* 3.5f0 (sin (* anim-phase 6.5f0)))))
           ;; Attacker War-Camp Pavilion, Raised Lacquer Command Dais & Fluttering Standard
           (r:draw-box  surf *tex-stone* -245 -132 0 70 68 6 138 132 122)
           (r:draw-box  surf *tex-cloth* -245 -132 6 56 54 28 (first ac) (second ac) (third ac))
           (r:draw-cone surf *tex-cloth* -245 -132 34 46 28 228 216 188)
           (when (or (eq season :winter) (eq (b:battle-omen bat) :early-frost))
             (r:draw-cone surf *tex-ice* -245 -132 48 28 16 232 242 248))
           (r:draw-box  surf *tex-wood*  -205 -126 0 4 4 74 118 88 58)
           (r:draw-box  surf *tex-cloth* -190 (+ -126f0 fw) 48 28 4 20 (first ac) (second ac) (third ac))
           (r:sprite    surf *tex-mist*  -205f0 -106f0 26f0 (+ 28f0 (* 4f0 (abs (sin (* anim-phase 7f0))))) 250 184 78 :mode :add :alpha 165)
           ;; Defender War-Camp Pavilion, Raised Lacquer Command Dais & Fluttering Standard
           (r:draw-box  surf *tex-stone*  245 -132 0 70 68 6 138 132 122)
           (r:draw-box  surf *tex-cloth*  245 -132 6 56 54 28 (first dc) (second dc) (third dc))
           (r:draw-cone surf *tex-cloth*  245 -132 34 46 28 220 212 188)
           (when (or (eq season :winter) (eq (b:battle-omen bat) :early-frost))
             (r:draw-cone surf *tex-ice*  245 -132 48 28 16 232 242 248))
           (r:draw-box  surf *tex-wood*   205 -126 0 4 4 74 118 88 58)
           (r:draw-box  surf *tex-cloth*  190 (+ -126f0 (- fw)) 48 28 4 20 (first dc) (second dc) (third dc))
           (r:sprite    surf *tex-mist*   205f0 -106f0 26f0 (+ 28f0 (* 4f0 (abs (cos (* anim-phase 7f0))))) 250 184 78 :mode :add :alpha 165)
           ;; Forest/Hill Ambush Flanking Cover Pines when Attacker triggers Ambush Surprise!
           (when (b:battle-ambush-p bat)
             (draw-tree-3d surf -260f0 140f0 0f0 1.25f0 season)
             (draw-tree-3d surf -180f0 155f0 0f0 1.15f0 season)
             (draw-tree-3d surf -140f0 -145f0 0f0 1.20f0 season)
             (draw-tree-3d surf -290f0 45f0 0f0 1.10f0 season))
           ;; Flank Timber Chevaux-de-Frise Stakes, Ceremonial War-Drums & Ancient Boundary Cairns!
           (r:draw-box  surf *tex-wood*  -115  128 0 66 10 14 124 88 56)
           (r:draw-box  surf *tex-wood*   115  128 0 66 10 14 124 88 56)
           (r:draw-box  surf *tex-cloth* -224  -94 4 14 16 14 184 52 40)
           (r:draw-box  surf *tex-cloth*  224  -94 4 14 16 14 184 52 40)
           (r:draw-box  surf *tex-stone*   0  -142 0 18 18 36 164 166 156)
           (r:draw-cone surf *tex-roof*    0  -142 36 18 14 68 74 72)
           (case terr
             (:forest
              ;; Shaded Woodland Ambush Arena: Flanking 3D Pine Groves along North & South Perimeter!
              (draw-tree-3d surf -220f0 -195f0 0f0 1.25f0 season)
              (draw-tree-3d surf -115f0 -185f0 0f0 1.15f0 season)
              (draw-tree-3d surf   85f0 -190f0 0f0 1.20f0 season)
              (draw-tree-3d surf  210f0 -195f0 0f0 1.25f0 season)
              (draw-tree-3d surf -240f0  175f0 0f0 1.15f0 season)
              (draw-tree-3d surf  -75f0  182f0 0f0 1.05f0 season)
              (draw-tree-3d surf  155f0  178f0 0f0 1.20f0 season)
              (draw-tree-3d surf  265f0  165f0 0f0 1.10f0 season))
             (:hill
              ;; High-Ground Hilltop Arena: Craggy Basalt Outcrops & Terraced Stone Escarpment!
              (r:draw-cone surf *tex-rock* -165 -185 0 58 54 128 130 122)
              (r:draw-cone surf *tex-rock*  145 -185 0 72 68 134 136 126)
              (r:draw-cone surf *tex-rock*  275 -165 0 64 62 126 128 120)
              (r:draw-cone surf *tex-rock*  255  165 0 58 52 122 124 116)
              (r:draw-box  surf *tex-stone* 190 0 0 165 210 8 144 142 132))
             (t
              (r:draw-cone surf *tex-rock*  -120 -185 0 38 36 122 124 114)
              (r:draw-cone surf *tex-rock*   160  185 0 42 32 118 122 112)))))))

    ;; Seasonal Drifting Valley Blossoms (Spring) & Burnished Autumn Leaves across Battle Skies (0 B/frame!)
    (unless (or (eq arena :water) (eq season :winter) (eq (b:battle-omen bat) :early-frost))
      (when (or (eq season :spring) (eq season :autumn))
        (let ((spr-p (eq season :spring)))
          (dotimes (bi 10)
            (let* ((fbi (float bi 1f0))
                   (px (- (mod (+ (* anim-phase (if spr-p 54f0 68f0)) (* fbi 73f0)) 560f0) 280f0))
                   (py (+ -140f0 (* 28f0 (mod bi 10)) (* 22f0 (sin (+ (* anim-phase 2.2f0) fbi)))))
                   (pz (+ 18f0 (mod (* (- 140f0 (* anim-phase 28f0)) (+ 1f0 (* 0.15f0 (mod bi 3)))) 115f0))))
              (r:sprite surf *tex-mist* px py pz (if spr-p 11f0 13f0)
                        (if spr-p 248 224) (if spr-p 194 148) (if spr-p 208 66)
                        :mode :mix :alpha (if spr-p 195 185)))))))

    ;; Sculpted 3D Squad Blocks with Era 1-4 Visual Evolution, Gilded Captains & Unit-Arm Battle Standards!
    (let ((done-p (b:battle-done-p bat))
          (win-side (cond ((eq (b:battle-winner bat) :attacker) :att)
                          ((eq (b:battle-winner bat) :defender) :def)
                          (t nil))))
      (dolist (u (b:battle-squads bat))
        (if (<= (b:bsquad-hp u) 0f0)
            ;; Routed / Fallen Squad Battle Remnant: tilted war-banner shaft, crumpled standard & dropped shield (0 B/frame!)
            (let* ((side (b:bsquad-side u))
                   (col (if (eq side :att) (b:battle-att-color bat) (b:battle-def-color bat)))
                   (ux (b:bsquad-x u)) (uy (b:bsquad-y u))
                   (dir (if (eq side :att) 1f0 -1f0)))
              (r:streak surf *tex-wood* (- ux (* dir 12f0)) (- uy 4f0) (+ base-z 2f0)
                        (+ ux (* dir 18f0)) (+ uy 6f0) (+ base-z 16f0) 3.0f0 2.0f0 112 84 56)
              (r:draw-box surf *tex-cloth* (+ ux (* dir 8f0)) (+ uy 3f0) (+ base-z 2f0) 18 12 3
                          (max 30 (- (first col) 38)) (max 30 (- (second col) 38)) (max 30 (- (third col) 38)))
              (r:draw-box surf *tex-stone* (- ux (* dir 10f0)) (+ uy 10f0) (+ base-z 1f0) 10 8 3 168 156 124)
              (r:sprite surf *tex-mist* ux uy (+ base-z 6f0) 24f0 142 134 118 :mode :mix :alpha 65))
          (let* ((side (b:bsquad-side u))
                 (col (if (eq side :att) (b:battle-att-color bat) (b:battle-def-color bat)))
                 (fl (> (b:bsquad-hit-flash u) 0))
                 (cr (if fl 252 (first col)))
                 (cg (if fl 240 (second col)))
                 (cb (if fl 198 (third col)))
                 (uid (b:bsquad-unit-id u))
                 (arm (b:bsquad-arm u))
                 (era (b:bsquad-era u))
                 (ux (b:bsquad-x u)) (uy (b:bsquad-y u))
                 (dir (if (eq side :att) 1f0 -1f0))
                 (victor-p (and done-p (eq side win-side)))
                 (salute (if victor-p (* 8f0 (abs (sin (+ (* anim-phase 6.5f0) (* 0.03f0 uy))))) 0f0))
                 (wave (* 2.5f0 (sin (+ (* anim-phase 7.5f0) (* 0.04f0 ux) (* 0.03f0 uy)))))
                 (cnt (max 1 (min 4 (ceiling (* 4f0 (/ (b:bsquad-hp u) (b:bsquad-max-hp u))))))))
            (dotimes (i cnt)
              (let ((ox (+ ux (if (evenp i) -13f0 13f0)))
                    (oy (+ uy (if (< i 2) -11f0 11f0)))
                    (cap-p (zerop i)))
                (case arm
                  (:cavalry
                   ;; Horse body (armored steel barding in Era 2-4!)
                   (r:draw-box surf *tex-wood* ox oy base-z 24 10 14
                               (if (>= era 2) 144 134) (if (>= era 2) 148 100) (if (>= era 2) 156 70))
                   (r:draw-box surf *tex-cloth* ox oy (+ base-z 14f0) 10 10 18 cr cg cb)
                   (r:draw-box surf *tex-skin*  ox oy (+ base-z 32f0) 7 7 7 218 188 154)
                   (when (or cap-p (>= era 3))
                     (r:draw-cone surf *tex-rock* ox oy (+ base-z 39f0) 6 7 232 192 92))
                   (when cap-p
                     (r:draw-box surf *tex-cloth* (- ox (* dir 4f0)) oy (+ base-z 43f0) 9 3 5 cr cg cb))
                   (when (eq uid :dragoon)
                     (r:draw-box surf *tex-rock* (+ ox (* dir 12f0)) oy (+ base-z 22f0) 14 3 3 196 156 76)))
                  (:siege
                   (case uid
                     (:bombard
                      ;; Era 4 Cast-Bronze Bombard on Timber Gun Carriage w/ Glowing Match & Black-Powder Smoke Billows!
                      (let ((smk (mod (+ (* anim-phase 20f0) (* 0.25f0 oy)) 34f0)))
                        (r:draw-box surf *tex-wood* ox oy base-z 30 16 11 118 84 52)
                        (r:draw-box surf *tex-rock* (+ ox (* dir 4f0)) oy (+ base-z 11f0) 32 10 10 198 158 76)
                        (r:draw-box surf *tex-rock* (+ ox (* dir 18f0)) oy (+ base-z 11f0) 6 12 12 172 132 58)
                        (r:sprite surf *tex-mist* (+ ox (* dir 22f0)) oy (+ base-z 17f0) 20f0 255 178 68 :mode :add :alpha 180)
                        (r:sprite surf *tex-mist* (+ ox (* dir 24f0) (* 0.3f0 smk)) oy (+ base-z 22f0 smk)
                                  (+ 22f0 (* 0.45f0 smk)) 188 184 176 :mode :mix :alpha 122)))
                     (:trebuchet
                      ;; Era 3 Tall Timber Counterweight Trebuchet Frame w/ pivoting throwing beam!
                      (let* ((sw (sin (+ (* anim-phase 5.5f0) (* 0.04f0 oy))))
                             (cw-z (+ base-z 22f0 (* -5f0 sw)))
                             (tip-x (+ ox (* dir (+ 14f0 (* 12f0 sw)))))
                             (tip-z (+ base-z 46f0 (* 14f0 sw))))
                        (r:draw-box surf *tex-wood* ox oy base-z 32 20 14 128 92 60)
                        (r:draw-box surf *tex-wood* ox oy (+ base-z 14f0) 6 6 34 114 82 54)
                        (r:draw-line-3d surf *tex-wood* (- ox (* dir 10f0)) oy (+ base-z 34f0 (* -6f0 sw))
                                        tip-x oy tip-z 4.0f0 154 114 72)
                        (r:draw-box surf *tex-stone* (- ox (* dir 10f0)) oy cw-z 10 10 10 148 144 136)))
                     (t
                      ;; Wheeled Timber Battering Ram w/ animated lunging bronze-capped oak ramming beam!
                      (let ((lunge (* dir 7f0 (sin (+ (* anim-phase 7.5f0) (* 0.05f0 oy))))))
                        (r:draw-box surf *tex-wood*  ox oy base-z 32 20 22 132 96 64)
                        (r:draw-cone surf *tex-roof* ox oy (+ base-z 22f0) 18 10 86 68 50)
                        (r:draw-box surf *tex-wood* (+ ox lunge (* dir 14f0)) oy (+ base-z 9f0) 24 6 6 106 74 46)
                        (r:draw-box surf *tex-rock* (+ ox lunge (* dir 25f0)) oy (+ base-z 9f0) 6 8 8 214 176 86)))))
                  (:ritualist
                   (r:draw-box surf *tex-cloth* ox oy base-z 14 14 28 70 134 120)
                   (r:draw-cone surf *tex-cloth* ox oy (+ base-z 28f0) 11 16 46 52 54)
                   (when (or cap-p (>= era 3))
                     (r:sprite surf *tex-mist* ox oy (+ base-z 48f0) 24f0 136 244 218 :mode :add :alpha 190))
                   (when cap-p
                     ;; Pulsing golden-jade War-Drum / Incense Aura Ring & expanding 8-segment acoustic wave!
                     (let* ((prog (mod (* anim-phase 0.85f0) 1f0))
                            (rad (+ 22f0 (* 26f0 prog)))
                            (ring-z (+ base-z 6f0)))
                       (r:sprite surf *tex-mist* ux uy ring-z (+ 22f0 (* 18f0 prog)) 142 234 196 :mode :add :alpha 95)
                       (r:with-z-bias (surf 240f0)
                         (dotimes (wi 8)
                           (let* ((a0 (* wi (/ (* 2f0 (float pi 1f0)) 8f0)))
                                  (a1 (* (1+ wi) (/ (* 2f0 (float pi 1f0)) 8f0))))
                             (r:draw-line-3d surf *tex-cloth*
                                             (+ ux (* rad (cos a0))) (+ uy (* rad (sin a0))) ring-z
                                             (+ ux (* rad (cos a1))) (+ uy (* rad (sin a1))) ring-z
                                             3.5f0 232 204 112)))))))
                  (:ranged
                   (r:draw-box surf *tex-cloth* ox oy base-z 12 12 22 cr cg cb)
                   (r:draw-box surf *tex-skin*  ox oy (+ base-z 22f0) 8 8 8 220 190 156)
                   (when cap-p
                     (r:draw-cone surf *tex-rock* ox oy (+ base-z 30f0) 6 6 232 192 92))
                   (if (eq uid :fire-lancer)
                       ;; Era 4 Black-Powder Fire-Lance Tube w/ glowing ember muzzle & rising sulfur smoke wisp!
                       (let ((smk (mod (+ (* anim-phase 18f0) (* 0.2f0 ox)) 26f0)))
                         (r:draw-box surf *tex-rock* (+ ox (* dir 10f0)) oy (+ base-z 14f0) 18 4 4 196 154 74)
                         (r:sprite surf *tex-mist* (+ ox (* dir 19f0)) oy (+ base-z 16f0) 16f0 255 154 58 :mode :add :alpha 190)
                         (when cap-p
                           (r:sprite surf *tex-mist* (+ ox (* dir 20f0)) oy (+ base-z 20f0 smk) 22f0 182 178 170 :mode :mix :alpha 105)))
                       (r:draw-box surf *tex-wood* (+ ox (* dir 7f0)) oy (+ base-z 10f0) 4 12 14 146 112 72)))
                  (t
                   (r:draw-box surf *tex-cloth* ox oy base-z 12 12 22 cr cg cb)
                   (when (>= era 3)
                     ;; Era 3-4 Imperial Guard / Bastion Pike gilded lamellar cuirass & long pike!
                     (r:draw-box surf *tex-rock* ox oy (+ base-z 10f0) 13 13 8 224 186 92)
                     (r:draw-box surf *tex-wood* (+ ox (* dir 6f0)) oy (+ base-z 4f0) 2 2 44 188 184 176))
                   (r:draw-box surf *tex-skin*  ox oy (+ base-z 22f0) 8 8 8 220 190 156)
                   (cond
                     (cap-p
                      ;; Gilded Squad Captain helmet & crest!
                      (r:draw-cone surf *tex-rock* ox oy (+ base-z 30f0) 7 7 236 196 94)
                      (r:draw-box surf *tex-cloth* (- ox (* dir 4f0)) oy (+ base-z 34f0) 8 3 5 cr cg cb))
                     ((>= era 3)
                      (r:draw-cone surf *tex-rock* ox oy (+ base-z 30f0) 7 6 168 174 182)))
                   (r:draw-box surf *tex-stone* (+ ox (* dir 7f0)) oy (+ base-z 5f0) 4 10 14
                               (if (>= era 3) 212 176) (if (>= era 3) 184 154) (if (>= era 3) 104 112))))))
            ;; Subtle battlefield dust plumes, Cavalry charge-speed wind streaks & Siege pitch-brazier pots (0 B/frame!)
            (when (and (not (eq arena :water)) (member arm '(:cavalry :infantry)))
              (r:sprite surf *tex-mist* (- ux 6f0) (+ uy 8f0) (+ base-z 8f0) 28f0 198 184 148 :mode :mix :alpha 85)
              (when (eq arm :cavalry)
                (let ((trail (* 8f0 (sin (+ (* anim-phase 9f0) (* 0.05f0 uy))))))
                  (r:sprite surf *tex-mist* (- ux (* dir 22f0)) (+ uy trail) (+ base-z 11f0) 22f0 206 190 152 :mode :mix :alpha 78)
                  (r:streak surf *tex-ice* (- ux (* dir 8f0)) (- uy 12f0) (+ base-z 26f0)
                            (- ux (* dir 36f0)) (- uy 14f0) (+ base-z 24f0) 3.5f0 1.2f0 242 214 134 :mode :add :alpha 135)
                  (r:streak surf *tex-ice* (- ux (* dir 8f0)) (+ uy 12f0) (+ base-z 22f0)
                            (- ux (* dir 34f0)) (+ uy 14f0) (+ base-z 20f0) 3.5f0 1.2f0 242 214 134 :mode :add :alpha 135))))
            (when (eq arm :siege)
              (let ((bx (- ux (* dir 24f0))))
                (r:draw-box surf *tex-stone* bx (+ uy 14f0) base-z 8 8 6 92 88 82)
                (r:sprite surf *tex-mist* bx (+ uy 14f0) (+ base-z 12f0 (* 2f0 (sin (* anim-phase 8f0))))
                          18f0 255 152 54 :mode :add :alpha 195)))
            ;; Crisp Steel-Clash Spark Crosses (or Ranged Volley Flash) when squad takes active combat impact!
            (when (plusp (b:bsquad-hit-flash u))
              (let ((sx (+ ux (* dir 16f0))) (sz (+ base-z 24f0)))
                (r:streak surf *tex-ice* (- sx 12f0) (- uy 8f0) (- sz 8f0) (+ sx 12f0) (+ uy 8f0) (+ sz 12f0)
                          5f0 2f0 255 242 172 :mode :add :alpha 215)
                (r:streak surf *tex-ice* (- sx 12f0) (+ uy 8f0) (+ sz 10f0) (+ sx 12f0) (- uy 8f0) (- sz 6f0)
                          5f0 2f0 255 206 108 :mode :add :alpha 210)
                (r:sprite surf *tex-mist* sx uy sz 26f0 255 224 128 :mode :add :alpha 185)))
            ;; Tall Fluttering Unit-Arm Battle Standard + Gilded Finial + Shaken Morale Dip + Victory Salute!
            (let* ((side-morale (if (eq side :att) (b:battle-att-morale bat) (b:battle-def-morale bat)))
                   (shaken-dip (if (< side-morale 45f0) -10f0 0f0))
                   (pz (+ base-z salute shaken-dip))
                   (fx (- ux (* dir 12f0)))
                   (tr (case arm (:infantry 212) (:ranged 246) (:cavalry 96)  (:siege 236) (t 132)))
                   (tg (case arm (:infantry 218) (:ranged 202) (:cavalry 218) (:siege 128) (t 238)))
                   (tb (case arm (:infantry 226) (:ranged 84)  (:cavalry 168) (:siege 56)  (t 216))))
              (r:draw-box surf *tex-wood* ux uy pz 3 3 60 116 88 60)
              (r:draw-cone surf *tex-rock* ux uy (+ pz 60f0) 5 7 238 198 94)
              (r:draw-box surf *tex-cloth* fx (+ uy wave) (+ pz 38f0) 22 3 18 cr cg cb)
              ;; Unit-Arm emblem stripe along banner lower edge
              (r:draw-box surf *tex-cloth* fx (+ uy wave) (+ pz 38f0) 22 4 5 tr tg tb)
              ;; Cavalry twin forked streamer tail
              (when (eq arm :cavalry)
                (r:draw-box surf *tex-cloth* (- fx (* dir 13f0)) (+ uy (* 1.4f0 wave)) (+ pz 48f0) 9 3 6 tr tg tb)
                (r:draw-box surf *tex-cloth* (- fx (* dir 13f0)) (+ uy (* 1.4f0 wave)) (+ pz 39f0) 9 3 6 cr cg cb))
              ;; Shaken/Routing Morale Retreat Dust Haze when army morale < 35%!
              (when (and (not (eq arena :water)) (< side-morale 35f0))
                (let ((dr (* 7f0 (sin (+ (* anim-phase 6.2f0) (* 0.05f0 uy))))))
                  (r:sprite surf *tex-mist* (- ux (* dir 18f0)) (+ uy dr) (+ base-z 16f0)
                            30f0 168 154 134 :mode :mix :alpha 105)))
              ;; Post-clash victorious army golden salute glint!
              (when victor-p
                (r:sprite surf *tex-mist* ux uy (+ pz 68f0) 32f0 250 214 102 :mode :add :alpha 165)))))))

    ;; Mounted Commanding Hero Generals directing each Battle Line (unless riding out in a 1v1 Duel! 0 B/frame!)
    (unless (or (eq arena :water) (eq (b:battle-duel-state bat) :active))
      (let* ((ac (b:battle-att-color bat))
             (dc (b:battle-def-color bat))
             (sw (* 5f0 (sin (* anim-phase 4.8f0))))
             (cp (* 3.5f0 (sin (* anim-phase 8.5f0)))))
        (flet ((draw-line-general (gx gy dir col steed-r steed-g steed-b)
                 (let ((gz base-z)
                       (r0 (first col)) (g0 (second col)) (b0 (third col)))
                   ;; Subtle gilded Marshal Aura Ring under command steed
                   (r:sprite surf *tex-mist* gx gy (+ gz 4f0) 42f0 246 206 104 :mode :add :alpha 88)
                   ;; Barded Warhorse + gilded horsehead armor
                   (r:draw-box surf *tex-wood*  gx gy gz 32 13 16 steed-r steed-g steed-b)
                   (r:draw-box surf *tex-rock*  gx gy (+ gz 5f0) 28 15 9 182 152 84)
                   (r:draw-box surf *tex-wood*  (+ gx (* dir 16f0)) gy (+ gz 14f0) 9 9 12 steed-r steed-g steed-b)
                   ;; Armored Commander torso, gilded cuirass, flowing cape, helm & twin crimson plumes
                   (r:draw-box surf *tex-cloth* gx gy (+ gz 16f0) 15 14 22 r0 g0 b0)
                   (r:draw-box surf *tex-rock*  gx gy (+ gz 23f0) 17 16 9 232 194 94)
                   (r:draw-box surf *tex-cloth* (- gx (* dir 10f0)) (+ gy cp) (+ gz 14f0) 7 12 22 r0 g0 b0)
                   (r:draw-box surf *tex-skin*  gx gy (+ gz 38f0) 10 10 10 224 194 160)
                   (r:draw-cone surf *tex-rock* gx gy (+ gz 48f0) 10 9 224 188 92)
                   (r:draw-box surf *tex-cloth* (- gx (* dir 6f0)) (+ gy (* 0.6f0 cp)) (+ gz 54f0) 14 3 7 236 68 48)
                   ;; Raised commanding gilded sword / polearm pointing toward the enemy line!
                   (r:streak surf *tex-wood* (+ gx (* dir 6f0)) gy (+ gz 30f0)
                             (+ gx (* dir 30f0)) (+ gy sw) (+ gz 52f0) 3.5f0 2.0f0 198 164 84)
                   (r:streak surf *tex-ice* (+ gx (* dir 24f0)) (+ gy (* 0.7f0 sw)) (+ gz 46f0)
                             (+ gx (* dir 36f0)) (+ gy sw) (+ gz 58f0) 5.0f0 1.8f0 252 246 226))))
          (when (> (b:battle-att-morale bat) 12f0)
            (draw-line-general -238f0 -72f0 1f0 ac 124 88 58))
          (when (> (b:battle-def-morale bat) 12f0)
            (draw-line-general  238f0 -72f0 -1f0 dc 96 92 98)))))

    ;; Dramatic 1v1 Officer Duel Arena Circle, Hero Generals & Golden Clash Sparks!
    (when (eq (b:battle-duel-state bat) :active)
      (let* ((dx (b:battle-duel-x bat))
             (dy (b:battle-duel-y bat))
             (ac (b:battle-att-color bat))
             (dc (b:battle-def-color bat))
             (lunge (* 10f0 (sin (* anim-phase 14f0))))
             (swing (* 12f0 (cos (* anim-phase 14f0))))
             (ax (- dx 28f0 (* -0.55f0 lunge)))
             (bx (+ dx 28f0 (* 0.55f0 lunge)))
             (duel-z (if (eq arena :ford) (+ base-z 13f0) base-z))
             (cape (* 4f0 (sin (* anim-phase 11f0)))))
        ;; Golden honor ring + flanking Champion Duel Standards cleanly seated on deck!
        (r:with-z-bias (surf 220f0)
          (dotimes (i 12)
            (let* ((a0 (* i (/ (* 2f0 (float pi 1f0)) 12f0)))
                   (a1 (* (1+ i) (/ (* 2f0 (float pi 1f0)) 12f0))))
              (r:draw-line-3d surf *tex-cloth*
                              (+ dx (* 52f0 (cos a0))) (+ dy (* 52f0 (sin a0))) (+ duel-z 2f0)
                              (+ dx (* 52f0 (cos a1))) (+ dy (* 52f0 (sin a1))) (+ duel-z 2f0)
                              6f0 246 204 94)))
          ;; Counter-rotating outer gilded duel spotlight ring + 4 corner fire braziers!
          (dotimes (i 8)
            (let* ((rot (* anim-phase -0.7f0))
                   (a0 (+ rot (* (float i 1f0) 0.7853982f0)))
                   (a1 (+ a0 0.42f0)))
              (r:draw-line-3d surf *tex-cloth*
                              (+ dx (* 68f0 (cos a0))) (+ dy (* 68f0 (sin a0))) (+ duel-z 2.5f0)
                              (+ dx (* 68f0 (cos a1))) (+ dy (* 68f0 (sin a1))) (+ duel-z 2.5f0)
                              4f0 252 174 72))))
        ;; 4 Corner Wrought-Iron Arena Braziers framing the 1v1 Hero Duel Ring!
        (dotimes (bi 4)
          (let* ((sx (if (evenp bi) -54f0 54f0))
                 (sy (if (< bi 2) -42f0 42f0))
                 (bxp (+ dx sx)) (byp (+ dy sy))
                 (flk (+ 22f0 (* 4f0 (sin (+ (* anim-phase 8.5f0) (* (float bi 1f0) 1.6f0)))))))
            (r:draw-box surf *tex-rock* bxp byp duel-z 7f0 7f0 16f0 72 74 78)
            (r:sprite surf *tex-mist* bxp byp (+ duel-z 20f0) flk 255 178 68 :mode :add :alpha 185)))
        ;; Swirling Horse-Gallop Hoof-Dust Spiral circling the duel arena!
        (dotimes (di 6)
          (let* ((fdi (float di 1f0))
                 (da (+ (* anim-phase 2.6f0) (* fdi 1.0471976f0)))
                 (dr (+ 44f0 (* 8f0 (sin (+ (* anim-phase 3.2f0) fdi)))))
                 (px (+ dx (* dr (cos da))))
                 (py (+ dy (* dr (sin da))))
                 (pz (+ duel-z 6f0 (* 6f0 (abs (sin (+ (* anim-phase 4.0f0) fdi)))))))
            (r:sprite surf *tex-mist* px py pz (+ 16f0 (* 4f0 (sin (+ anim-phase fdi))))
                      214 192 152 :mode :mix :alpha 120)))
        ;; Twin Champion Duel Standards w/ gilded spearhead finials & gold hem trim!
        (r:draw-box  surf *tex-wood*  (- dx 62f0) (- dy 24f0) duel-z 4 4 78 118 88 58)
        (r:draw-cone surf *tex-cloth* (- dx 62f0) (- dy 24f0) (+ duel-z 78f0) 5f0 10f0 248 212 98)
        (r:draw-box  surf *tex-cloth* (- dx 48f0) (- dy 24f0) (+ duel-z 48f0) 26 4 20 (first ac) (second ac) (third ac))
        (r:draw-box  surf *tex-cloth* (- dx 48f0) (- dy 24f0) (+ duel-z 46f0) 26 4 3 246 206 94)
        (r:draw-box  surf *tex-wood*  (+ dx 62f0) (- dy 24f0) duel-z 4 4 78 118 88 58)
        (r:draw-cone surf *tex-cloth* (+ dx 62f0) (- dy 24f0) (+ duel-z 78f0) 5f0 10f0 248 212 98)
        (r:draw-box  surf *tex-cloth* (+ dx 48f0) (- dy 24f0) (+ duel-z 48f0) 26 4 20 (first dc) (second dc) (third dc))
        (r:draw-box  surf *tex-cloth* (+ dx 48f0) (- dy 24f0) (+ duel-z 46f0) 26 4 3 246 206 94)
        ;; Mounted Hero-Scale Attacker General (armored steed + gilded lamellar + fluttering cape + helmet plume)
        (r:draw-box surf *tex-wood*  ax dy duel-z 36 14 18 122 86 58)
        (r:draw-box surf *tex-rock*  ax dy (+ duel-z 6f0) 32 16 10 176 148 82)
        (r:draw-box surf *tex-wood*  (+ ax 18f0) dy (+ duel-z 16f0) 10 10 14 114 78 52)
        (r:draw-box surf *tex-cloth* ax dy (+ duel-z 18f0) 18 16 26 (first ac) (second ac) (third ac))
        (r:draw-box surf *tex-rock*  ax dy (+ duel-z 26f0) 20 18 10 232 192 94)
        (r:draw-box surf *tex-cloth* (- ax 12f0) dy (+ duel-z 16f0 cape) 8 14 26 (first ac) (second ac) (third ac))
        (r:draw-box surf *tex-skin*  ax dy (+ duel-z 44f0) 11 11 11 226 196 162)
        (r:draw-cone surf *tex-rock* ax dy (+ duel-z 55f0) 11 10 166 170 176)
        (r:draw-box surf *tex-cloth* (- ax 7f0) dy (+ duel-z 61f0) 16 4 9 232 68 48)
        ;; Mounted Hero-Scale Defender General (steel-barded charger + lamellar + flowing cape + plume)
        (r:draw-box surf *tex-wood*  bx dy duel-z 36 14 18 96 92 98)
        (r:draw-box surf *tex-rock*  bx dy (+ duel-z 6f0) 32 16 10 144 156 176)
        (r:draw-box surf *tex-wood*  (- bx 18f0) dy (+ duel-z 16f0) 10 10 14 88 84 92)
        (r:draw-box surf *tex-cloth* bx dy (+ duel-z 18f0) 18 16 26 (first dc) (second dc) (third dc))
        (r:draw-box surf *tex-rock*  bx dy (+ duel-z 26f0) 20 18 10 212 184 102)
        (r:draw-box surf *tex-cloth* (+ bx 12f0) dy (+ duel-z 16f0 (- cape)) 8 14 26 (first dc) (second dc) (third dc))
        (r:draw-box surf *tex-skin*  bx dy (+ duel-z 44f0) 11 11 11 222 192 158)
        (r:draw-cone surf *tex-rock* bx dy (+ duel-z 55f0) 11 10 148 158 174)
        (r:draw-box surf *tex-cloth* (+ bx 7f0) dy (+ duel-z 61f0) 16 4 9 (first dc) (second dc) (third dc))
        ;; Sweeping Bronze-and-Steel Halberd / Guan-Dao Arcs + Crisp Golden Blade Clash Sparks!
        (r:streak surf *tex-wood* (+ ax 8f0) dy (+ duel-z 34f0) (+ dx 10f0) (+ dy swing) (+ duel-z 54f0) 4f0 2f0 162 126 78)
        (r:streak surf *tex-ice*  (+ dx 4f0) (+ dy (* 0.6f0 swing)) (+ duel-z 46f0) (+ dx 16f0) (+ dy swing) (+ duel-z 60f0) 7f0 2f0 250 246 232)
        (r:streak surf *tex-wood* (- bx 8f0) dy (+ duel-z 34f0) (- dx 10f0) (- dy swing) (+ duel-z 54f0) 4f0 2f0 152 118 74)
        (r:streak surf *tex-ice*  (- dx 4f0) (- dy (* 0.6f0 swing)) (+ duel-z 46f0) (- dx 16f0) (- dy swing) (+ duel-z 60f0) 7f0 2f0 232 244 255)
        (r:streak surf *tex-mist* dx dy (+ duel-z 48f0) (+ dx 22f0) (+ dy 12f0) (+ duel-z 66f0) 4f0 2f0 255 218 104 :mode :add :alpha 140)
        (r:streak surf *tex-mist* dx dy (+ duel-z 48f0) (- dx 22f0) (- dy 12f0) (+ duel-z 64f0) 4f0 2f0 255 194 82  :mode :add :alpha 140)
        (r:sprite surf *tex-mist* dx dy (+ duel-z 48f0) (+ 34f0 (* 12f0 (abs (sin (* anim-phase 16f0))))) 254 218 104 :mode :add :alpha 125)))

    ;; Distinct 3D Visual Spectacles + Rotating Antiquity Ground Sigil Ring for all 4 Battle Rituals (0 B/frame!)
    (flet ((draw-ritual-fx (rit side-sign)
             (let ((rx (* side-sign 36f0))
                   (r-z (+ base-z 5f0))
                   (rr (case rit (:wind-fire 252) (:freeze-ford 154) (:soothe-panic 246) (t 132)))
                   (rg (case rit (:wind-fire 146) (:freeze-ford 228) (:soothe-panic 206) (t 232)))
                   (rb (case rit (:wind-fire 56)  (:freeze-ford 254) (:soothe-panic 96)  (t 208)))
                   (rot (* anim-phase 0.9f0 side-sign)))
               ;; 8-segment rotating 3D Antiquity Ground Ritual Sigil Ring cleanly seated on battlefield deck
               (r:with-z-bias (surf 260f0)
                 (dotimes (si 8)
                   (let* ((a0 (+ rot (* si (/ (* 2f0 (float pi 1f0)) 8f0))))
                          (a1 (+ rot (* (1+ si) (/ (* 2f0 (float pi 1f0)) 8f0)))))
                     (r:draw-line-3d surf *tex-cloth*
                                     (+ rx (* 94f0 (cos a0))) (* 94f0 (sin a0)) r-z
                                     (+ rx (* 94f0 (cos a1))) (* 94f0 (sin a1)) r-z
                                     5f0 rr rg rb)))))
             (case rit
               (:wind-fire
                ;; Sweeping crimson-amber fire-wind gale streaks & ember clouds!
                (dotimes (k 7)
                  (let* ((mx (+ -130f0 (* 42f0 k) (* 24f0 (sin (+ (* anim-phase 5f0) k)))))
                         (my (* 48f0 (cos (+ (* anim-phase 3.2f0) (* k 0.9f0)))))
                         (mz (+ base-z 34f0 (* 9f0 k))))
                    (r:streak surf *tex-cloth* mx my mz (+ mx (* side-sign 68f0)) (+ my 14f0) (+ mz 16f0)
                              14f0 4f0 255 142 46 :mode :add :alpha 210)
                    (r:sprite surf *tex-mist* mx my mz 52f0 255 186 72 :mode :add :alpha 185)))
                ;; Battle of Red Cliffs Tribute: Blazing Drifting Fire-Rafts on :ford & :water channels!
                (when (member arena '(:ford :water))
                  (let ((rz (if (eq arena :ford) -13f0 4f0)))
                    (dotimes (fi 3)
                      (let* ((fy (- (mod (+ (* anim-phase 54f0) (* (float fi 1f0) 155f0)) 440f0) 220f0))
                             (fx (if (eq arena :ford)
                                     (case fi (0 -24f0) (1 20f0) (t -4f0))
                                     (case fi (0 -18f0) (1 18f0) (t (* side-sign 276f0)))))
                             (flk (* 6f0 (sin (+ (* anim-phase 11f0) (float fi 1f0))))))
                        (r:draw-box surf *tex-wood* fx fy rz 24f0 36f0 6f0 112 72 44)
                        (r:draw-box surf *tex-wheat* fx fy (+ rz 6f0) 16f0 24f0 6f0 226 168 62)
                        (r:sprite surf *tex-mist* fx fy (+ rz 22f0) (+ 40f0 flk) 255 138 42 :mode :add :alpha 215)
                        (r:sprite surf *tex-mist* fx (+ fy -8f0) (+ rz 42f0) 36f0 120 108 102 :mode :mix :alpha 135))))))
               (:freeze-ford
                ;; Crystalline pale-azure winter frost gale & ice shards!
                (dotimes (k 7)
                  (let* ((mx (+ -110f0 (* 36f0 k) (* 18f0 (cos (+ (* anim-phase 4f0) k)))))
                         (my (* 54f0 (sin (+ (* anim-phase 2.8f0) (* k 1.1f0)))))
                         (mz (+ base-z 26f0 (* 8f0 k))))
                    (r:streak surf *tex-ice* mx my mz (+ mx (* side-sign 52f0)) (- my 12f0) (+ mz 22f0)
                              10f0 3f0 186 238 255 :mode :add :alpha 205)
                    (r:sprite surf *tex-mist* mx my mz 64f0 176 232 248 :mode :mix :alpha 155))))
               (:soothe-panic
                ;; Warm golden-jade resonant rally pillars rising over allied ranks!
                (dotimes (k 5)
                  (let* ((mx (+ (* side-sign -110f0) (* 36f0 (- k 2))))
                         (my (* 42f0 (sin (+ (* anim-phase 2.2f0) (* k 1.3f0)))))
                         (mz (+ base-z 20f0)))
                    (r:streak surf *tex-mist* mx my mz mx my (+ mz 105f0)
                              18f0 6f0 242 198 92 :mode :add :alpha 105)
                    (r:sprite surf *tex-mist* mx my (+ mz 84f0) 48f0 116 226 192 :mode :add :alpha 95))))
               (t
                ;; :battle-fog — Dense celadon-jade ink-wash valley mist!
                (dotimes (k 6)
                  (let ((mx (+ -90f0 (* 36f0 k) (* 20f0 (sin (+ (* anim-phase 3f0) k)))))
                        (my (* 38f0 (cos (+ (* anim-phase 2.4f0) k)))))
                    (r:sprite surf *tex-mist* mx my (+ base-z 36f0 (* 7f0 k)) 104f0 162 234 218 :mode :mix :alpha 170)))))))
      (when (b:battle-att-ritual-fired bat) (draw-ritual-fx (b:battle-att-ritual bat)  1f0))
      (when (b:battle-def-ritual-fired bat) (draw-ritual-fx (b:battle-def-ritual bat) -1f0)))
    ;; RotK X Heroic Last-Stand Rally Golden Shockwave Ring & Rising Banner Pillars (0 B/frame!)
    (flet ((draw-rally-fx (side-sign timer)
             (let* ((prog (max 0f0 (min 1f0 (/ (float (- 28 timer) 1f0) 28f0))))
                    (rad (+ 32f0 (* 92f0 prog)))
                    (rx (* side-sign -96f0))
                    (rz (+ base-z 6f0)))
               (r:with-z-bias (surf 240f0)
                 (dotimes (si 8)
                   (let* ((a0 (+ (* anim-phase 1.4f0) (* (float si 1f0) 0.7853982f0)))
                          (a1 (+ a0 0.7853982f0)))
                     (r:draw-line-3d surf *tex-cloth*
                                     (+ rx (* rad (cos a0))) (* rad (sin a0)) rz
                                     (+ rx (* rad (cos a1))) (* rad (sin a1)) rz
                                     6.5f0 255 214 92))))
               (r:streak surf *tex-mist* rx 0f0 (+ base-z 10f0) rx 0f0 (+ base-z 135f0)
                         24f0 6f0 255 212 96 :mode :add :alpha 155)
               (r:sprite surf *tex-mist* rx 0f0 (+ base-z 68f0) (+ 66f0 (* 28f0 prog))
                         255 224 114 :mode :add :alpha 165))))
      (when (plusp (b:battle-att-rally-timer bat)) (draw-rally-fx  1f0 (b:battle-att-rally-timer bat)))
      (when (plusp (b:battle-def-rally-timer bat)) (draw-rally-fx -1f0 (b:battle-def-rally-timer bat))))

    ;; True Parabolic Flaming Arrow, Siege & Era 4 Black-Powder Bombard Volley Arcs!
    (dolist (p (b:battle-projectiles bat))
      (let* ((px (b:bproj-x p)) (py (b:bproj-y p))
             (ml (max 1 (b:bproj-max-life p)))
             (u0 (max 0f0 (min 1f0 (/ (float (- ml (b:bproj-life p)) 1f0) (float ml 1f0)))))
             (u1 (max 0f0 (min 1f0 (/ (float (max 0 (- ml (b:bproj-life p) 2)) 1f0) (float ml 1f0)))))
             (pw (b:bproj-powder-p p))
             (arc-h (cond (pw 64f0) ((b:bproj-fire-p p) 82f0) (t 56f0)))
             (z0 (+ base-z 24f0 (* arc-h (sin (* (float pi 1f0) u0)))))
             (z1 (+ base-z 24f0 (* arc-h (sin (* (float pi 1f0) u1))))))
        (cond
          (pw
           ;; Era 4 Black-Powder Cannonball / Fire-Lance Shell + Muzzle Flash + Shrapnel Impact Bloom!
           (let ((tx (- px (* 3.2f0 (b:bproj-vx p))))
                 (ty (- py (* 3.2f0 (b:bproj-vy p)))))
             (r:draw-box surf *tex-rock* px py z0 7f0 7f0 7f0 56 54 60)
             (r:streak surf *tex-cloth* px py z0 tx ty z1 13f0 4f0 255 138 48 :mode :add :alpha 225)
             (r:sprite surf *tex-mist* px py z0 28f0 255 192 84 :mode :add :alpha 225)
             (r:sprite surf *tex-mist* tx ty z1 42f0 214 218 216 :mode :mix :alpha 165)
             (when (< u0 0.20f0)
               ;; Muzzle-flash gold flare + black-powder launch cloud
               (r:sprite surf *tex-mist* tx ty z1 54f0 255 228 134 :mode :add :alpha 235)
               (r:sprite surf *tex-mist* tx ty (+ z1 10f0) 64f0 206 210 212 :mode :mix :alpha 155))
             (when (> u0 0.84f0)
               ;; Kinetic shell detonation bloom + rising smoke plume
               (r:sprite surf *tex-mist* px py z0 62f0 255 148 56 :mode :add :alpha 240)
               (r:sprite surf *tex-mist* px py (+ z0 16f0) 56f0 186 184 182 :mode :mix :alpha 175))))
          ((b:bproj-fire-p p)
           ;; Flaming Siege Pots & Fire-Arrow Twin Blazing Arcs + Impact Flame Flare!
           (let ((tx (- px (* 2.8f0 (b:bproj-vx p))))
                 (ty (- py (* 2.8f0 (b:bproj-vy p)))))
             (r:streak surf *tex-cloth* px py z0 tx ty z1 10f0 2.5f0 254 176 64 :mode :add :alpha 225)
             (r:streak surf *tex-cloth* px (+ py 7f0) (- z0 4f0) tx (+ ty 7f0) (- z1 4f0) 7f0 2f0 252 134 48 :mode :add :alpha 195)
             (r:sprite surf *tex-mist* px py z0 22f0 255 186 78 :mode :add :alpha 200)
             (when (> u0 0.85f0)
               (r:sprite surf *tex-mist* px py z0 44f0 255 154 58 :mode :add :alpha 225))))
          (t
           ;; Crisp 3-Arrow Fanned Volley Hail with bright ivory-gold fletching streaks!
           (let ((tx (- px (* 2.6f0 (b:bproj-vx p))))
                 (ty (- py (* 2.6f0 (b:bproj-vy p)))))
             (r:streak surf *tex-cloth* px py z0 tx ty z1 4.5f0 2f0 246 238 208)
             (r:streak surf *tex-cloth* (- px 4f0) (+ py 9f0) (- z0 4f0) (- tx 4f0) (+ ty 9f0) (- z1 4f0) 3.5f0 1.5f0 232 224 196)
             (r:streak surf *tex-cloth* (+ px 4f0) (- py 9f0) (+ z0 4f0) (+ tx 4f0) (- ty 9f0) (+ z1 4f0) 3.5f0 1.5f0 232 224 196))))))

    ;; Post-Clash Victorious Kongming Sky-Lanterns rising over the victorious army (0 B/frame!)
    (let ((winner (b:battle-winner bat)))
      (when (or (eq winner :attacker) (eq winner :defender))
        (let ((wx0 (if (eq winner :attacker) -140f0 20f0)))
          (dotimes (li 6)
            (let* ((lx (+ wx0 (* 26f0 li) (* 12f0 (sin (+ (* anim-phase 1.7f0) (* 1.1f0 li))))))
                   (ly (+ -82f0 (* 32f0 li) (* 10f0 (cos (+ (* anim-phase 1.4f0) (* 0.9f0 li))))))
                   (lz (+ base-z 42f0 (mod (+ (* anim-phase 22f0) (* 19f0 li)) 110f0))))
              (r:draw-box surf *tex-cloth* lx ly lz 7f0 7f0 9f0 248 192 84)
              (r:sprite surf *tex-mist* lx ly (+ lz 4f0) 26f0 255 206 98 :mode :add :alpha 185))))))

    ;; Live Seasonal Weather & Celestial Omen Particles over the 3D Battle Arena!
    (draw-seasonal-weather surf 0f0 0f0 season anim-phase (b:battle-omen bat)))))

;;; ==================== 3. SCULPTED EARLY-PS2 3D OFFICER BUST ====================
(defun draw-tapered-prism (surf tex cx cy z0 z1 w0 d0 w1 d1 r g b)
  "Draw a tapered 4-sided frustum — key primitive for sculpted jaws, cheekbones, helmets & robes."
  (let ((hx0 (* 0.5f0 w0)) (hy0 (* 0.5f0 d0))
        (hx1 (* 0.5f0 w1)) (hy1 (* 0.5f0 d1)))
    ;; Front (+Y, warmest light)
    (r:draw-quad surf tex (- cx hx0) (+ cy hy0) z0 (+ cx hx0) (+ cy hy0) z0
                 (+ cx hx1) (+ cy hy1) z1 (- cx hx1) (+ cy hy1) z1
                 (min 255 (+ r 14)) (min 255 (+ g 12)) (min 255 (+ b 10)))
    ;; Right (+X)
    (r:draw-quad surf tex (+ cx hx0) (+ cy hy0) z0 (+ cx hx0) (- cy hy0) z0
                 (+ cx hx1) (- cy hy1) z1 (+ cx hx1) (+ cy hy1) z1
                 (max 0 (- r 24)) (max 0 (- g 24)) (max 0 (- b 22)))
    ;; Left (-X, key rim light)
    (r:draw-quad surf tex (- cx hx0) (- cy hy0) z0 (- cx hx0) (+ cy hy0) z0
                 (- cx hx1) (+ cy hy1) z1 (- cx hx1) (- cy hy1) z1
                 (max 0 (- r 10)) (max 0 (- g 10)) (max 0 (- b 8)))
    ;; Back (-Y)
    (r:draw-quad surf tex (+ cx hx0) (- cy hy0) z0 (- cx hx0) (- cy hy0) z0
                 (- cx hx1) (- cy hy1) z1 (+ cx hx1) (- cy hy1) z1
                 (max 0 (- r 42)) (max 0 (- g 42)) (max 0 (- b 38)))
    ;; Top cap
    (r:draw-quad surf tex (- cx hx1) (- cy hy1) z1 (+ cx hx1) (- cy hy1) z1
                 (+ cx hx1) (+ cy hy1) z1 (- cx hx1) (+ cy hy1) z1
                 (min 255 (+ r 20)) (min 255 (+ g 18)) (min 255 (+ b 14)))))

(defun render-officer-bust-3d (surf off &key (yaw 0.28f0) (culture-id :river-bureaucrats) (reforged-p nil))
  "Render a sculpted ~180-tri early-PS2 low-poly 3D Officer Bust with 4-Culture wardrobe & rank diversity."
  (let ((captive-p (not (null (s:officer-captive-by off)))))
    (if captive-p
        (progn (r:clear-surface surf 14 18 24) (r:set-fog surf 14 18 24 380f0 560f0))
        (progn (r:clear-surface surf 18 26 25) (r:set-fog surf 18 26 25 380f0 560f0))))
  (let* ((ex (* 215f0 (sin (float yaw 1f0))))
         (ey (* 215f0 (cos (float yaw 1f0)))))
    (r:look-at surf ex ey 94f0 0f0 0f0 80f0 :width 0.82f0))
  (let* ((seed (s:officer-bust-seed off))
         (age  (s:officer-age off))
         (aging-p (>= age 44))
         (elder-p (>= age 56))
         (captive-p (not (null (s:officer-captive-by off))))
         (vet-p   (or (>= (s:officer-val off) 84) (>= (s:officer-cmd off) 86)))
         (hero-p  (or (>= (s:officer-wins off) 2) (plusp (s:officer-duels off))))
         (oath-p  (and (not captive-p) (not (null (s:officer-oath-ids off)))))
         (low-loy (< (s:officer-loyalty off) 55))
         (hr (cond (elder-p 216) (aging-p 174) (t 40)))
         (hg (cond (elder-p 218) (aging-p 176) (t 38)))
         (hb (cond (elder-p 212) (aging-p 170) (t 36)))
         (is-astro (or (> (s:officer-gui off) (s:officer-cmd off)) (member :wind-caller (s:officer-traits off))))
         (is-gov   (not (null (s:officer-city-id off))))
         (cul (or culture-id :river-bureaucrats))
         (rr (cond (is-astro (if (eq cul :marsh-starseers) 46 72))
                   (is-gov   (case cul (:steppe-horselords 138) (:mountain-smiths 76) (:marsh-starseers 54) (t 78)))
                   (t        (case cul (:steppe-horselords 184) (:mountain-smiths 76) (:marsh-starseers 52) (t 172)))))
         (rg (cond (is-astro (if (eq cul :marsh-starseers) 136 132))
                   (is-gov   (case cul (:steppe-horselords 92)  (:mountain-smiths 82) (:marsh-starseers 118) (t 70)))
                   (t        (case cul (:steppe-horselords 108) (:mountain-smiths 84) (:marsh-starseers 132) (t 56)))))
         (rb (cond (is-astro (if (eq cul :marsh-starseers) 122 118))
                   (is-gov   (case cul (:steppe-horselords 48)  (:mountain-smiths 94) (:marsh-starseers 106) (t 62)))
                   (t        (case cul (:steppe-horselords 44)  (:mountain-smiths 96) (:marsh-starseers 116) (t 44)))))
         (tr (cond ((eq cul :steppe-horselords) 216)
                   ((eq cul :mountain-smiths)   (if vet-p 214 148))
                   ((eq cul :marsh-starseers)   174)
                   (vet-p 228) (is-astro 142) (is-gov 216) (t 132)))
         (tg (cond ((eq cul :steppe-horselords) 202)
                   ((eq cul :mountain-smiths)   (if vet-p 178 156))
                   ((eq cul :marsh-starseers)   226)
                   (vet-p 188) (is-astro 196) (is-gov 178) (t 134)))
         (tb (cond ((eq cul :steppe-horselords) 174)
                   ((eq cul :mountain-smiths)   (if vet-p 98 168))
                   ((eq cul :marsh-starseers)   210)
                   (vet-p 88)  (is-astro 182) (is-gov 84)  (t 138))))
    ;; Role, Culture, Captive, Sworn Oath, Relic & loyalty expressive studio aura behind shoulders!
    (cond
      (captive-p             (r:sprite surf *tex-mist* 0f0 -42f0 74f0 175f0 72 86 112 :mode :mix :alpha 120))
      (low-loy               (r:sprite surf *tex-mist* 0f0 -42f0 74f0 175f0 198 72 52 :mode :mix :alpha 135))
      ((s:officer-relic off) (r:sprite surf *tex-mist* 0f0 -42f0 78f0 185f0 246 206 94 :mode :mix :alpha 145))
      (oath-p                (r:sprite surf *tex-mist* 0f0 -42f0 78f0 180f0 232 194 96 :mode :mix :alpha 135))
      ((or is-astro (eq cul :marsh-starseers))
                             (r:sprite surf *tex-mist* 0f0 -42f0 74f0 175f0 78 164 148 :mode :mix :alpha 135))
      ((eq cul :steppe-horselords)
                             (r:sprite surf *tex-mist* 0f0 -42f0 74f0 170f0 176 122 66 :mode :mix :alpha 115))
      ((eq cul :mountain-smiths)
                             (r:sprite surf *tex-mist* 0f0 -42f0 74f0 170f0 112 126 146 :mode :mix :alpha 115))
      (t                     (r:sprite surf *tex-mist* 0f0 -42f0 74f0 165f0 94 114 96 :mode :mix :alpha 105)))
    (when oath-p
      ;; Subtle ceremonial golden-jade Sworn Brotherhood aura behind shoulders
      (r:sprite surf *tex-mist* 0f0 -40f0 102f0 140f0 248 214 108 :mode :add :alpha 82))

    ;; 1. Sculpted Torso, Culture-Distinct Armor/Robes & Sloped Pauldrons
    (draw-tapered-prism surf *tex-cloth* 0f0 -4f0 8f0 46f0 94f0 46f0 72f0 38f0 rr rg rb)
    ;; Crossed lapel / collar V + culture chest detail
    (draw-tapered-prism surf *tex-cloth* 0f0 16f0 18f0 48f0 42f0 12f0 28f0 14f0 tr tg tb)
    (case cul
      (:steppe-horselords
       ;; Thick pale wolf-fur steppe collar ruff across shoulders!
       (draw-tapered-prism surf *tex-cloth* 0f0 4f0 40f0 54f0 84f0 40f0 64f0 34f0 218 206 184))
      (:mountain-smiths
       ;; Forged dark-iron gorget neck guard + bronze rivet bar!
       (draw-tapered-prism surf *tex-rock* 0f0 12f0 38f0 53f0 56f0 26f0 40f0 22f0 108 114 126)
       (r:draw-box surf *tex-rock* 0f0 23f0 43f0 34f0 4f0 5f0 216 176 86))
      (:marsh-starseers
       ;; Luminous jade astrolabe chest pendant!
       (r:draw-box surf *tex-ice* 0f0 22f0 36f0 12f0 4f0 12f0 106 238 214)
       (r:draw-box surf *tex-cloth* 0f0 23f0 36f0 6f0 4f0 6f0 242 208 102)))
    (when (and is-astro (not (eq cul :marsh-starseers)))
      (r:draw-box surf *tex-ice* 0f0 22f0 38f0 9f0 4f0 9f0 108 232 212))
    ;; Sworn Brotherhood Ceremonial Gilded-Crimson Sash & Jade Seal Medallion!
    (when oath-p
      (r:draw-line-3d surf *tex-cloth* -32f0 22.5f0 44f0 28f0 22.5f0 14f0 8f0 232 188 86)
      (r:draw-line-3d surf *tex-cloth* -30f0 23.2f0 43f0 26f0 23.2f0 15f0 4f0 188 58 46)
      (r:draw-box surf *tex-ice*   -18f0 24.0f0 34f0 9f0 4f0 9f0 108 234 206)
      (r:draw-box surf *tex-cloth* -18f0 24.5f0 34f0 5f0 4f0 5f0 248 214 104))
    ;; Imperial Court Rank Seal Brooch (Tier I+ gilded-crimson collar bar & Tier II shoulder crests!)
    (when (and (>= (s:officer-rank off) 1) (not captive-p))
      (r:draw-box surf *tex-cloth* 0f0 23.8f0 32f0 22f0 4f0 7f0 242 198 86)
      (r:draw-box surf *tex-cloth* 0f0 24.4f0 32f0 10f0 4f0 5f0 198 54 44))
    ;; Equipped Imperial Relic Gilded Throat Clasp & Subtle Amber Shimmer!
    (when (and (s:officer-relic off) (not captive-p))
      (r:draw-box surf *tex-cloth* 0f0 24.0f0 46f0 11f0 4f0 8f0 248 210 98)
      (r:sprite surf *tex-mist* 0f0 25.0f0 46f0 (if reforged-p 34f0 26f0)
                (if reforged-p 142 254) (if reforged-p 244 218) (if reforged-p 204 112)
                :mode :add :alpha (if reforged-p 185 135))
      (when reforged-p
        ;; Masterwork Inscribed Relic: Jade-Gold Throat Gem + Twin Radiant Shoulder Glints (0 B/f!)
        (r:draw-box surf *tex-cloth* 0f0 25.0f0 46f0 5f0 3f0 5f0 108 238 196)
        (r:sprite surf *tex-mist* -30f0 10f0 96f0 30f0 252 224 118 :mode :add :alpha 125)
        (r:sprite surf *tex-mist*  30f0 10f0 96f0 30f0 252 224 118 :mode :add :alpha 125)))
    ;; Flared shoulder pauldrons (broad spiked iron for Mountain Smiths, fur-trimmed for Steppe, gilded lion-crests for Champions/Rank II!)
    (let ((pw (if (eq cul :mountain-smiths) 34f0 28f0))
          (ptex (if (or is-astro (eq cul :marsh-starseers) (eq cul :steppe-horselords)) *tex-cloth* *tex-rock*)))
      (draw-tapered-prism surf ptex -44f0 -2f0 22f0 48f0 pw 44f0 18f0 32f0 tr tg tb)
      (draw-tapered-prism surf ptex  44f0 -2f0 22f0 48f0 pw 44f0 18f0 32f0 tr tg tb)
      (when (eq cul :mountain-smiths)
        (r:draw-cone surf *tex-rock* -48f0 -2f0 48f0 7f0 12f0 186 192 202)
        (r:draw-cone surf *tex-rock*  48f0 -2f0 48f0 7f0 12f0 186 192 202))
      (when (and (or hero-p (>= (s:officer-rank off) 2) (>= (s:officer-cmd off) 88) (>= (s:officer-val off) 88))
                 (not captive-p) (not is-astro))
        ;; Gilded RotK Grand Marshal shoulder lion-crest bosses!
        (r:draw-box surf *tex-cloth* -46f0 8f0 44f0 12f0 10f0 9f0 236 194 86)
        (r:draw-box surf *tex-cloth*  46f0 8f0 44f0 12f0 10f0 9f0 236 194 86)))

    ;; 2. Neck + Sculpted Tapered Jaw, Cheekbones & Cranium
    (draw-tapered-prism surf *tex-skin* 0f0 0f0 44f0 62f0 26f0 24f0 22f0 22f0 188 154 124)
    ;; Lower jaw / chin (tapers inward at bottom!)
    (draw-tapered-prism surf *tex-skin* 0f0 4f0 56f0 76f0 26f0 28f0 42f0 40f0 206 172 138)
    ;; Upper face / cheekbones to brow
    (draw-tapered-prism surf *tex-skin* 0f0 2f0 76f0 102f0 42f0 40f0 44f0 44f0 218 184 148)
    ;; Cranium taper
    (draw-tapered-prism surf *tex-cloth* 0f0 -2f0 100f0 114f0 44f0 44f0 34f0 34f0 hr hg hb)
    ;; Ears
    (r:draw-box surf *tex-skin* -23f0 2f0 74f0 6f0 10f0 14f0 184 150 118)
    (r:draw-box surf *tex-skin*  23f0 2f0 74f0 6f0 10f0 14f0 184 150 118)

    ;; 3. Sculpted Facial Features (Nose bridge, expressive brow ridge, battle scar, eyes, mouth)
    (draw-tapered-prism surf *tex-skin* 0f0 22f0 74f0 89f0 9f0 10f0 6f0 6f0 228 194 158) ; nose bridge
    ;; Furrowed angry V-brows on low loyalty / captive, calm level brows otherwise
    (if (or low-loy captive-p)
        (progn
          (r:draw-line-3d surf *tex-cloth* -16f0 23.5f0 93f0 -4f0 23.5f0 89f0 3.5f0 hr hg hb)
          (r:draw-line-3d surf *tex-cloth*  16f0 23.5f0 93f0  4f0 23.5f0 89f0 3.5f0 hr hg hb))
        (progn
          (r:draw-box surf *tex-cloth* -10f0 23f0 92f0 12f0 4f0 4f0 hr hg hb)
          (r:draw-box surf *tex-cloth*  10f0 23f0 92f0 12f0 4f0 4f0 hr hg hb)))
    ;; Subtle cheek battle scar on decorated duel/battle heroes!
    (when hero-p
      (r:draw-line-3d surf *tex-skin* 8f0 23.5f0 78f0 16f0 23.5f0 71f0 2.5f0 166 106 94))
    ;; Eyes (recessed sclera + dark pupils)
    (r:draw-box surf *tex-ice*   -10f0 22f0 84f0 9f0 2f0 4f0 224 218 206)
    (r:draw-box surf *tex-ice*    10f0 22f0 84f0 9f0 2f0 4f0 224 218 206)
    (r:draw-box surf *tex-cloth* -10f0 23f0 84f0 4f0 2f0 4f0 32 30 28)
    (r:draw-box surf *tex-cloth*  10f0 23f0 84f0 4f0 2f0 4f0 32 30 28)
    ;; Mouth line
    (r:draw-box surf *tex-skin* 0f0 21f0 67f0 12f0 3f0 3f0 156 112 96)

    ;; 4. Sculpted Tapering Beard (for aging officers or seeded styles)
    (when (or aging-p is-gov (zerop (mod seed 2)))
      (draw-tapered-prism surf *tex-cloth* 0f0 18f0 44f0 68f0 14f0 10f0 34f0 16f0 hr hg hb)
      ;; Mustache wings
      (r:draw-box surf *tex-cloth* -8f0 22f0 69f0 10f0 4f0 4f0 hr hg hb)
      (r:draw-box surf *tex-cloth*  8f0 22f0 69f0 10f0 4f0 4f0 hr hg hb))

    ;; 5. Culture & Role-Distinct Headgear!
    (cond
      (is-astro
       ;; Tall faceted dark lacquer scholar cap (winged futou!) + drifting incense wisp
       (draw-tapered-prism surf *tex-roof* 0f0 -1f0 102f0 138f0 46f0 44f0 38f0 36f0 54 60 62)
       (r:draw-box surf *tex-cloth* 0f0 0f0 102f0 48f0 46f0 6f0 (if (eq cul :marsh-starseers) 96 92) (if (eq cul :marsh-starseers) 216 152) (if (eq cul :marsh-starseers) 196 138))
       ;; Traditional horizontal gauze scholar cap wings (futou) + gold tips for High-Guile Laureates!
       (r:draw-box surf *tex-roof* -36f0 -2f0 114f0 30f0 4f0 6f0 48 54 58)
       (r:draw-box surf *tex-roof*  36f0 -2f0 114f0 30f0 4f0 6f0 48 54 58)
       (when (or (>= (s:officer-gui off) 84) (>= (s:officer-stw off) 84))
         (r:draw-box surf *tex-cloth* -48f0 -2f0 114f0 7f0 5f0 6f0 232 192 88)
         (r:draw-box surf *tex-cloth*  48f0 -2f0 114f0 7f0 5f0 6f0 232 192 88))
       (r:sprite surf *tex-mist* 36f0 8f0 92f0 48f0 154 222 208 :mode :mix :alpha 145))
      (is-gov
       ;; Swept hair + gilded lacquer court crown + hairpin
       (draw-tapered-prism surf *tex-cloth* 0f0 -3f0 102f0 118f0 48f0 46f0 32f0 32f0 hr hg hb)
       (draw-tapered-prism surf *tex-cloth* 0f0 -4f0 114f0 132f0 22f0 20f0 18f0 18f0 218 178 82)
       (r:draw-box surf *tex-cloth* 0f0 -4f0 122f0 44f0 4f0 4f0 232 194 94))
      ((eq cul :steppe-horselords)
       ;; Fur-brimmed Bronze Spangenhelm + Pointed Spire + Sweeping Amber-Gold Horsehair Plume!
       (draw-tapered-prism surf *tex-cloth* 0f0 -1f0 95f0 108f0 56f0 54f0 52f0 50f0 214 200 176)
       (r:draw-cone surf *tex-rock* 0f0 -1f0 108f0 28f0 30f0 178 144 82)
       (r:draw-box surf *tex-cloth* -25f0 -2f0 74f0 8f0 26f0 24f0 156 104 54)
       (r:draw-box surf *tex-cloth*  25f0 -2f0 74f0 8f0 26f0 24f0 156 104 54)
       (draw-tapered-prism surf *tex-cloth* 0f0 -10f0 126f0 152f0 9f0 26f0 7f0 38f0 234 156 54))
      ((eq cul :mountain-smiths)
       ;; Heavy Forged Dark-Iron Helm + Twin Sweeping Crescent Iron Horns + Steel Cheek Guards!
       (draw-tapered-prism surf *tex-rock* 0f0 -1f0 98f0 118f0 54f0 52f0 44f0 42f0 94 102 114)
       (r:draw-cone surf *tex-rock* 0f0 -1f0 118f0 29f0 16f0 108 116 128)
       (r:draw-box surf *tex-rock* 0f0 22f0 97f0 50f0 8f0 7f0 128 136 148)
       (r:draw-box surf *tex-rock* -26f0 -2f0 72f0 9f0 28f0 28f0 86 94 106)
       (r:draw-box surf *tex-rock*  26f0 -2f0 72f0 9f0 28f0 28f0 86 94 106)
       ;; Twin gilded-steel mountain horns sweeping upward from brow!
       (r:streak surf *tex-rock* -18f0 18f0 108f0 -38f0 14f0 144f0 9f0 3f0 218 186 102)
       (r:streak surf *tex-rock*  18f0 18f0 108f0  38f0 14f0 144f0 9f0 3f0 218 186 102)
       (when hero-p
         (r:draw-cone surf *tex-cloth* 0f0 22f0 106f0 8f0 15f0 238 198 92)))
      ((eq cul :marsh-starseers)
       ;; Jade-Banded Obsidian Star-Seer War-Tiara + Celadon Silk Streamer + Mist Wisp!
       (draw-tapered-prism surf *tex-roof* 0f0 -1f0 99f0 126f0 50f0 48f0 40f0 38f0 48 58 62)
       (r:draw-box surf *tex-ice* 0f0 2f0 100f0 52f0 50f0 7f0 98 214 192)
       (r:draw-cone surf *tex-ice* 0f0 20f0 108f0 8f0 16f0 132 242 222)
       (draw-tapered-prism surf *tex-cloth* 0f0 -10f0 120f0 146f0 8f0 24f0 6f0 34f0 72 184 162)
       (r:sprite surf *tex-mist* 32f0 8f0 102f0 42f0 142 232 214 :mode :mix :alpha 130))
      (t
       ;; River Bureaucrats: Sculpted iron lamellar helmet dome + cheek guards + curved vermilion crest!
       (draw-tapered-prism surf *tex-rock* 0f0 -1f0 98f0 116f0 52f0 50f0 42f0 40f0 136 140 144)
       (r:draw-cone surf *tex-rock* 0f0 -1f0 116f0 30f0 18f0 146 150 154)
       (r:draw-box surf *tex-rock* 0f0 22f0 97f0 48f0 8f0 6f0 156 158 162)
       (r:draw-box surf *tex-rock* -25f0 -2f0 74f0 8f0 28f0 26f0 122 126 130)
       (r:draw-box surf *tex-rock*  25f0 -2f0 74f0 8f0 28f0 26f0 122 126 130)
       (when hero-p
         (r:draw-cone surf *tex-cloth* 0f0 22f0 104f0 9f0 16f0 238 198 92))
       (draw-tapered-prism surf *tex-cloth* 0f0 -8f0 126f0 152f0 8f0 28f0 6f0 38f0 206 58 44)))

    ;; Iconic RotK Twin Sweeping Crimson-Gold Pheasant-Tail Plumes for Champions & Grand Marshals (or Tier II Crown Diadem for Grand Tutors)!
    (when (and (or hero-p (>= (s:officer-rank off) 2) (>= (s:officer-val off) 88) (>= (s:officer-cmd off) 88))
               (not captive-p))
      (if (or is-astro is-gov)
          (when (>= (s:officer-rank off) 2)
            ;; Radiant Jade-Gold Grand Tutor Ceremonial Diadem Halo
            (r:draw-box surf *tex-cloth* 0f0 18f0 128f0 28f0 5f0 8f0 246 208 96)
            (r:draw-cone surf *tex-ice*  0f0 18f0 136f0 7f0 14f0 112 242 214)
            (r:sprite surf *tex-mist*   0f0 18f0 144f0 34f0 254 220 116 :mode :add :alpha 145))
          (progn
            (r:streak surf *tex-cloth* -8f0 -6f0 128f0 -46f0 -14f0 158f0 5.5f0 2.0f0 236 184 74)
            (r:streak surf *tex-cloth*  8f0 -6f0 128f0  46f0 -14f0 158f0 5.5f0 2.0f0 236 184 74)
            (r:streak surf *tex-cloth* -46f0 -14f0 158f0 -62f0 -18f0 144f0 3.0f0 1.2f0 206 62 46)
            (r:streak surf *tex-cloth*  46f0 -14f0 158f0  62f0 -18f0 144f0 3.0f0 1.2f0 206 62 46))))

    ;; 6. Subtle Foreground Iron Dungeon Bars for Prisoners of War!
    (when captive-p
      (r:with-z-bias (surf -60f0)
        (r:draw-box surf *tex-rock* -40f0 56f0 0f0 4f0 4f0 160f0 74 80 88)
        (r:draw-box surf *tex-rock*  40f0 56f0 0f0 4f0 4f0 160f0 74 80 88)))))
