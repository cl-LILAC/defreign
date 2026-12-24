;;;; DEFREIGN Generix desktop client:
;;;;  - True-PS1 480x270 3D viewport (Ink, Jade & Lacquer, 15-bit Bayer dither, subtle toggleable snap)
;;;;  - Readable Mid-Retro Lacquer HUD (pixel-beveled borders, gold rivets, 3D Officer Bust portrait)
;;;;  - Pad-first UX: D-pad snap, R-stick orbit/tilt, LB/RB queue, LT radial, RT lenses,
;;;;    X Inspect Lisp S-exprs, Y Dual Tech & Mortal Court Ledger, START WeGo playback & Auto-Battler
;;;;  - 0 B steady-state idle when resting between animations!
(defpackage :defreign.generix
  (:use :cl :generix.protocol :generix.ui :generix.canvas)
  (:local-nicknames (:d :defreign.data) (:w :defreign.world) (:b :defreign.battle)
                    (:s :defreign.sim) (:r :defreign.raster) (:sc :defreign.scene)
                    (:p :defreign.pad) (:win :generix.windows) (:session :generix.session) (:wm :generix.tier1))
  (:export :open-defreign :reign-window :moving-p
           :live-state :drive :set-camera :measure-idle-bytes :load-demo-battle :reset-campaign))
(in-package :defreign.generix)

;;; Ink, Jade & Lacquer readable mid-retro HUD palette (RGBA)
(macrolet ((cols (&rest pairs) `(progn ,@(loop for (k v) on pairs by #'cddr collect `(defconstant ,k ,v)))))
  (cols +bg+      #x101615ee +panel+   #x151c1be8 +panel-hi+ #x222d2ae8
        +border+  #x8f7549ff +inner+   #x364842ff +gold+     #xd6a958ff
        +ink+     #xf2eadbff +muted+   #xa6b4a8ff +lacquer+  #xc84432ff
        +jade+    #x5a9e8fff +ok+      #x63c291ff +bad+      #xe35c4aff
        +rival+   #x4b70abff +veil+    #x0b0f0fd8))

(defparameter *lenses* #(:clean :supply :loyalty :yields :fog))

(defclass reign-view (ui-node)
  ((camp        :initarg :camp :accessor camp)
   (pads        :initform (p:make-pads*) :reader pads)
   (cur-q       :initform 0 :accessor cur-q)
   (cur-r       :initform 0 :accessor cur-r)
   (orbit       :initform 0.55f0 :accessor orbit)
   (tilt        :initform 0.72f0 :accessor tilt)
   (lens-idx    :initform 0 :accessor lens-idx)
   (mode        :initform :overland :accessor view-mode) ; :overland :radial :ledger :inspect :clash-prompt :battle :dispatch
   (radial-idx  :initform 0 :accessor radial-idx)
   (ledger-tab  :initform 0 :accessor ledger-tab)        ; 0 Canon, 1 Lost Archives, 2 Mortal Court
   (ledger-idx  :initform 0 :accessor ledger-idx)
   (queue-idx   :initform 0 :accessor queue-idx)
   (active-clash :initform nil :accessor active-clash)
   (battle-speed :initform 1 :accessor battle-speed)
   (march-from-id :initform nil :accessor march-from-id)
   (wego-anim   :initform 0f0 :accessor wego-anim)
   (anim-phase  :initform 0f0 :accessor anim-phase)
   (status-line :initform "Turn 1 Spring: Press A to found your Capital, LT/L for Radial Orders, RT/R for Lenses." :accessor status-line)
   ;; Reusable 480x270 3D surface + 112x124 3D officer bust surface (zero realloc!)
   (surf3d      :initform (r:make-surface* 480 270 :snap-p t) :reader surf3d)
   (stage3d     :initform nil :accessor stage3d)
   (surf-bust   :initform (r:make-surface* 112 124 :snap-p t) :reader surf-bust)
   (stage-bust  :initform nil :accessor stage-bust)
   (bust-for    :initform nil :accessor bust-for)
   (dirty-3d    :initform t :accessor dirty-3d))
  (:default-initargs :weight 1 :min-w 800 :min-h 500 :focusable-p t :id :defreign))

(defclass reign-app (ui-window-app)
  ((view :initarg :view :reader view))
  (:default-initargs :title "DEFREIGN"))

(defun data-dir ()
  (uiop:ensure-directory-pathname
   (or (uiop:getenv "DEFREIGN_DATA") (uiop:xdg-data-home "defreign/"))))

(defun current-lens (v) (aref *lenses* (lens-idx v)))

(defun snap-to-player-start (v)
  (let* ((c (camp v)) (ph (s:player-house c))
         (armies (s:house-armies c (s:house-id ph)))
         (settler (find :settler armies :key #'s:army-kind))
         (a (or settler (first armies)))
         (ct (first (s:house-cities c (s:house-id ph)))))
    (cond (a  (setf (cur-q v) (s:army-q a) (cur-r v) (s:army-r a)))
          (ct (setf (cur-q v) (s:city-q ct) (cur-r v) (s:city-r ct))))))

;;; ==================== 3D SURFACE UPLOAD & BLIT ====================
(defun release-stages (v)
  (when (stage3d v) (destroy-rgba-canvas (stage3d v)) (setf (stage3d v) nil))
  (when (stage-bust v) (destroy-rgba-canvas (stage-bust v)) (setf (stage-bust v) nil)))

(defun upload-surface (surf stage-canvas)
  (let ((px (r:surface-pixels surf)) (sap (canvas-sap stage-canvas)))
    (declare (type (simple-array (unsigned-byte 32) (*)) px) (type sb-sys:system-area-pointer sap) (optimize speed))
    (dotimes (i (length px))
      (setf (sb-sys:sap-ref-32 sap (* 4 i)) (aref px i)))))

(defun blit-nearest (c stage surf x y w h)
  (let ((blit (find-symbol "CANVAS-BLIT-BGRA-CANVAS" :generix.canvas)))
    (if (and blit (fboundp blit))
        (funcall blit c stage x y w h)
        (let* ((px (r:surface-pixels surf)) (pw (r:surface-w surf)) (ph (r:surface-h surf))
               (sap (canvas-sap c)) (cw (canvas-pixel-width c)) (ch (canvas-pixel-height c))
               (sc (max 1 (round (canvas-scale-fp c) 65536)))
               (dx (* sc x)) (dy (* sc y)) (dw (* sc w)) (dh (* sc h)))
          (declare (type (simple-array (unsigned-byte 32) (*)) px)
                   (type (integer 1 16384) pw ph cw ch dw dh) (type (integer 0 16384) dx dy)
                   (type sb-sys:system-area-pointer sap) (optimize speed))
          (loop for row of-type (integer 0 16384) from 0 below (min dh (max 0 (- ch dy))) do
            (let ((sy (min (1- ph) (floor (* row ph) dh))))
              (loop for col of-type (integer 0 16384) from 0 below (min dw (max 0 (- cw dx))) do
                (let ((sx (min (1- pw) (floor (* col pw) dw))))
                  (setf (sb-sys:sap-ref-32 sap (* 4 (+ dx col (* cw (+ dy row)))))
                        (aref px (+ sx (* pw sy))))))))))))

;;; ==================== READABLE MID-RETRO LACQUER HUD PRIMITIVES ====================
(defun lacquer-box (c x y w h &optional (bg +panel+))
  (canvas-fill-rect c x y w h bg)
  ;; Pixel-beveled outer gold-bronze border + inner jade sumi hairline + gold corner rivets
  (canvas-fill-rect c x y w 2 +border+)
  (canvas-fill-rect c x (+ y h -2) w 2 +border+)
  (canvas-fill-rect c x y 2 h +border+)
  (canvas-fill-rect c (+ x w -2) y 2 h +border+)
  (canvas-fill-rect c (+ x 3) (+ y 3) (- w 6) 1 +inner+)
  (canvas-fill-rect c (+ x 3) (+ y h -4) (- w 6) 1 +inner+)
  (canvas-fill-rect c (+ x 2) (+ y 2) 4 4 +gold+)
  (canvas-fill-rect c (+ x w -6) (+ y 2) 4 4 +gold+)
  (canvas-fill-rect c (+ x 2) (+ y h -6) 4 4 +gold+)
  (canvas-fill-rect c (+ x w -6) (+ y h -6) 4 4 +gold+))

(defun put (c x y rgba text) (canvas-draw-text c text x y rgba :font :mono))

(defun paint-bar (c x y w h pct fill)
  (canvas-fill-rect c x y w h #x0d1211ff)
  (canvas-fill-rect c (+ x 1) (+ y 1) (max 0 (min (- w 2) (floor (* (- w 2) pct) 100))) (- h 2) fill))

;;; ==================== CONTEXT RADIAL ACTIONS ====================
(defun radial-actions (v)
  (let* ((camp (camp v)) (q (cur-q v)) (r (cur-r v))
         (a (s:army-at camp q r)) (ct (s:city-at camp q r))
         (pid (s:house-id (s:player-house camp))))
    (cond
      ((and a (eql (s:army-house-id a) pid) (eq (s:army-kind a) :settler))
       (list (cons "Found Capital / City" (lambda () (when (s:found-city camp (s:army-id a))
                                                       (setf (status-line v) "Founded Commandery City! Check Gov. Shen Liang."))))
             (cons "Plot March Order"     (lambda () (setf (march-from-id v) (s:army-id a)
                                                           (status-line v) "Move cursor to target hex and press A to plot march.")))
             (cons "Cycle Lens (RT)"      (lambda () (setf (lens-idx v) (mod (1+ (lens-idx v)) (length *lenses*)))))
             (cons "Inspect Omen (X)"     (lambda () (setf (view-mode v) :inspect)))))
      ((and a (eql (s:army-house-id a) pid))
       (list (cons "Plot March Order"     (lambda () (setf (march-from-id v) (s:army-id a)
                                                           (status-line v) "Move cursor to target hex and press A to plot WeGo march.")))
             (cons "Cycle Formation"      (lambda ()
                                            (let* ((ids (mapcar #'d:formation-id d:*formations*))
                                                   (nxt (nth (mod (1+ (or (position (s:army-formation a) ids) 0)) (length ids)) ids)))
                                              (s:set-army-formation camp (s:army-id a) nxt)
                                              (setf (status-line v) (format nil "~a shifted to ~a." (s:army-name a) (d:formation-name (d:find-formation nxt)))))))
             (cons "Cycle Battle Ritual"  (lambda ()
                                            (let* ((ids (mapcar #'d:ritual-id d:*rituals*))
                                                   (nxt (nth (mod (1+ (or (position (s:army-ritual a) ids) 0)) (length ids)) ids)))
                                              (s:set-army-ritual camp (s:army-id a) nxt)
                                              (setf (status-line v) (format nil "Prepared Battle Ritual: ~a." (d:ritual-name (d:find-ritual nxt)))))))
             (cons "Supply Tether Lens"   (lambda () (setf (lens-idx v) 1)))
             (cons "Inspect Formation (X)" (lambda () (setf (view-mode v) :inspect)))
             (cons "End Turn (WeGo)"      (lambda () (trigger-wego-turn v)))))
      ((and ct (eql (s:city-house-id ct) pid))
       (list (cons "Queue Terraced Farm"  (lambda () (s:queue-city-build camp (s:city-id ct) :terraced-farm) (setf (status-line v) "Queued Terraced Farm.")))
             (cons "Queue River Port"     (lambda () (s:queue-city-build camp (s:city-id ct) :river-port) (setf (status-line v) "Queued River Port (Port Embarkation).")))
             (cons "Queue Settler Exp."   (lambda () (s:queue-city-build camp (s:city-id ct) :settler-expedition) (setf (status-line v) "Queued Settler Expedition.")))
             (cons "Levy Infantry Squad"  (lambda () (s:queue-city-build camp (s:city-id ct) :levy-infantry) (setf (status-line v) "Queued Infantry Squad.")))
             (cons "Cycle Gov. Mandate"   (lambda ()
                                            (let* ((ids (mapcar #'d:mandate-id d:*mandates*))
                                                   (nxt (nth (mod (1+ (or (position (s:city-mandate ct) ids) 0)) (length ids)) ids)))
                                              (setf (s:city-mandate ct) nxt
                                                    (status-line v) (format nil "~a Governor Mandate: ~a." (s:city-name ct) (d:mandate-name (d:find-mandate nxt)))))))
             (cons "Bestow Stipend (-60C)" (lambda ()
                                             (when (and (s:city-governor-id ct) (s:bestow-stipend camp (s:city-governor-id ct)))
                                               (setf (status-line v) "Bestowed Imperial Stipend (+16 Loyalty)!"))))))
      (t
       (list (cons "Cycle Supply Lens"    (lambda () (setf (lens-idx v) 1)))
             (cons "Cycle Loyalty Lens"   (lambda () (setf (lens-idx v) 2)))
             (cons "Open Tech & Court (Y)" (lambda () (setf (view-mode v) :ledger)))
             (cons "Inspect Lisp Rule (X)" (lambda () (setf (view-mode v) :inspect))))))))

;;; ==================== TURN & BATTLE FLOW ====================
(defun trigger-wego-turn (v)
  (s:end-turn-wego (camp v))
  (setf (wego-anim v) 0.01f0
        (march-from-id v) nil
        (dirty-3d v) t
        (view-mode v) :overland
        (status-line v) (format nil "WeGo Playback · Year ~d ~a..." (s:camp-year (camp v)) (d:season-label (s:camp-season (camp v)))))
  (ui-invalidate v))

(defun paint-side-drawer (v c x y w h)
  (let* ((camp (camp v)) (q (cur-q v)) (r (cur-r v))
         (a (s:army-at camp q r)) (ct (s:city-at camp q r))
         (hx (w:hex-at (s:camp-map camp) q r))
         (off (cond ((and a (s:army-general-id a)) (s:find-officer camp (s:army-general-id a)))
                    ((and ct (s:city-governor-id ct)) (s:find-officer camp (s:city-governor-id ct)))
                    (t nil)))
         (row (+ y 12)))
    (lacquer-box c x y w h)
    (cond
      (a
       (put c (+ x 14) row +gold+ (s:army-name a)) (incf row 22)
       (when off
         ;; Render real procedural 3D PS1 Officer Bust in drawer!
         (unless (stage-bust v) (setf (stage-bust v) (make-rgba-canvas 112 124)))
         (unless (eq (bust-for v) off)
           (setf (bust-for v) off)
           (sc:render-officer-bust-3d (surf-bust v) off :yaw 0.30f0)
           (upload-surface (surf-bust v) (stage-bust v)))
         (canvas-fill-rect c (+ x 14) row 96 106 #x0b0f0fff)
         (blit-nearest c (stage-bust v) (surf-bust v) (+ x 16) (+ row 2) 92 102)
         (put c (+ x 118) (+ row 4)  +ink+   (s:officer-name off))
         (put c (+ x 118) (+ row 24) +muted+ (format nil "Age ~d · L ~d" (s:officer-age off) (s:officer-loyalty off)))
         (put c (+ x 118) (+ row 44) +gold+  (format nil "CMD ~d  VAL ~d" (s:officer-cmd off) (s:officer-val off)))
         (put c (+ x 118) (+ row 64) +jade+  (format nil "GUI ~d  STW ~d" (s:officer-gui off) (s:officer-stw off)))
         (put c (+ x 118) (+ row 84) +muted+ (format nil "Ambition ~d" (s:officer-ambition off)))
         (incf row 116))
       (put c (+ x 14) row +ink+ (format nil "Formation: ~a" (d:formation-name (d:find-formation (s:army-formation a))))) (incf row 20)
       (put c (+ x 14) row +jade+ (format nil "Ritual: ~a" (if (s:army-ritual a) (d:ritual-name (d:find-ritual (s:army-ritual a))) "None"))) (incf row 20)
       (put c (+ x 14) row +ink+ (format nil "Supply Tether: ~d%   Morale: ~d%" (s:army-supply a) (s:army-morale a))) (incf row 18)
       (paint-bar c (+ x 14) row (- w 28) 10 (s:army-supply a) (if (zerop (s:army-supply a)) +bad+ +ok+)) (incf row 18)
       (put c (+ x 14) row +muted+ (format nil "Squads (~d):" (length (s:army-squads a)))) (incf row 19)
       (dolist (uid (subseq (s:army-squads a) 0 (min 5 (length (s:army-squads a)))))
         (let ((ud (d:find-unit uid)))
           (put c (+ x 22) row +ink+ (format nil "- ~a" (if ud (d:unit-name ud) uid)))
           (incf row 18)))
       (incf row 8)
       (put c (+ x 14) row +gold+ (if (eq (s:army-kind a) :settler) "[A/Space] Found Capital   [L] Radial" "[A/Space] Plot March   [L] Radial")) (incf row 20)
       (put c (+ x 14) row +jade+ "[X] Inspect Formation Lisp"))
      (ct
       (put c (+ x 14) row +gold+ (format nil "~a (Pop ~d · Wall ~d)" (s:city-name ct) (s:city-pop ct) (s:city-wall-level ct))) (incf row 22)
       (when off
         (unless (stage-bust v) (setf (stage-bust v) (make-rgba-canvas 112 124)))
         (unless (eq (bust-for v) off)
           (setf (bust-for v) off)
           (sc:render-officer-bust-3d (surf-bust v) off :yaw -0.26f0)
           (upload-surface (surf-bust v) (stage-bust v)))
         (canvas-fill-rect c (+ x 14) row 96 106 #x0b0f0fff)
         (blit-nearest c (stage-bust v) (surf-bust v) (+ x 16) (+ row 2) 92 102)
         (put c (+ x 118) (+ row 4)  +ink+ (format nil "Gov. ~a" (s:officer-name off)))
         (put c (+ x 118) (+ row 24) (if (< (s:officer-loyalty off) 55) +bad+ +ok+)
              (format nil "Loyalty ~d · Amb ~d" (s:officer-loyalty off) (s:officer-ambition off)))
         (put c (+ x 118) (+ row 44) +gold+ (format nil "Mandate: ~a" (d:mandate-name (d:find-mandate (s:city-mandate ct)))))
         (put c (+ x 118) (+ row 64) +muted+ (format nil "STW ~d · CMD ~d" (s:officer-stw off) (s:officer-cmd off)))
         (when (< (s:officer-loyalty off) 55) (put c (+ x 118) (+ row 84) +bad+ "REVOLT RISK!"))
         (incf row 116))
       (put c (+ x 14) row +muted+ "City & Commandery Queue:") (incf row 20)
       (if (s:city-queue ct)
           (dolist (qi (subseq (s:city-queue ct) 0 (min 3 (length (s:city-queue ct)))))
             (put c (+ x 20) row +ink+ (format nil "- ~a" (d:build-name (d:find-build (car qi))))) (incf row 19))
           (progn (put c (+ x 20) row +muted+ "(Empty — Governor auto-queues)") (incf row 19)))
       (incf row 10)
       (put c (+ x 14) row +gold+ "[LT/L] Queue / Mandate / Stipend") (incf row 20)
       (put c (+ x 14) row +jade+ "[X] Inspect Governor Mandate Lisp"))
      (hx
       (multiple-value-bind (yg ys yc yl) (w:hex-yields hx (s:camp-season camp))
         (put c (+ x 14) row +gold+ (format nil "Hex (~d,~d) · ~a" q r (string-capitalize (symbol-name (w:hex-terrain hx))))) (incf row 24)
         (put c (+ x 14) row +ink+ (format nil "Yields: ~dG  ~dS  ~dC  ~dL" yg ys yc yl)) (incf row 22)
         (when (w:hex-deposit hx)
           (put c (+ x 14) row +gold+ (format nil "Deposit: ~a" (string-capitalize (symbol-name (w:hex-deposit hx))))) (incf row 22))
         (when (w:hex-improvement hx)
           (put c (+ x 14) row +jade+ (format nil "Built: ~a" (string-capitalize (symbol-name (w:hex-improvement hx))))) (incf row 22))
         (when (and (eq (w:hex-terrain hx) :river) (eq (s:camp-season camp) :winter))
           (put c (+ x 14) row +ok+ "FROZEN ICE: Crossable this season!")) (incf row 22)
         (put c (+ x 14) row +muted+ "[X] Inspect Omen / Monolith S-Expr"))))))

(defun paint-overlays (v c x y w h)
  (let ((camp (camp v)))
    (case (view-mode v)
      (:radial
       (let* ((acts (radial-actions v)) (bw 330) (bh (+ 54 (* 30 (length acts))))
              (bx (+ x (floor (- w bw) 2))) (by (+ y (floor (- h bh) 2))))
         (lacquer-box c bx by bw bh +bg+)
         (put c (+ bx 16) (+ by 14) +gold+ "LT · COMMAND RADIAL  (W/S pick, A confirm, B close)")
         (loop for (lbl) in acts for i from 0 for ry from (+ by 44) by 30 do
           (when (= i (radial-idx v))
             (canvas-fill-rect c (+ bx 12) (- ry 4) (- bw 24) 24 +lacquer+))
           (put c (+ bx 22) ry (if (= i (radial-idx v)) +ink+ +muted+) (format nil "~:[  ~;> ~]~a" (= i (radial-idx v)) lbl)))))
      (:inspect
       (multiple-value-bind (title sexpr) (s:inspect-sexpr-for-hex camp (cur-q v) (cur-r v))
         (let* ((bw (min (- w 60) 760)) (bh (min (- h 110) 420))
                (bx (+ x (floor (- w bw) 2))) (by (+ y (floor (- h bh) 2))))
           (lacquer-box c bx by bw bh #x0c1110f5)
           (put c (+ bx 18) (+ by 16) +gold+ (format nil "INSPECT (X) · ~a" title))
           (loop for line in (d:format-sexpr-pretty sexpr) for ry from (+ by 48) by 20
                 while (< ry (+ by bh -34))
                 do (put c (+ bx 20) ry +jade+ line))
           (put c (+ bx 18) (+ by bh -28) +muted+ "Data-driven S-expression · Editable Governor & Formation Doctrines · Press B/Esc to close"))))
      (:ledger
       (let* ((bw (- w 48)) (bh (- h 96)) (bx (+ x 24)) (by (+ y 48))
              (ph (s:player-house camp)))
         (lacquer-box c bx by bw bh #x0e1413f4)
         (put c (+ bx 18) (+ by 14) +gold+
              (format nil "EMPIRE LEDGER (Y) · [LB/RB] Tabs:  ~a   ~a   ~a"
                      (if (= (ledger-tab v) 0) "[IMPERIAL CANON]" "Imperial Canon")
                      (if (= (ledger-tab v) 1) "[LOST ARCHIVES]" "Lost Archives")
                      (if (= (ledger-tab v) 2) "[MORTAL COURT]" "Mortal Court")))
         (let ((ry (+ by 48)))
           (case (ledger-tab v)
             (0
              (put c (+ bx 18) ry +jade+ (format nil "Active Research: ~a (~d / ~d Lore) · 56 Techs across 4 Eras × 4 Lanes"
                                                 (if (s:house-active-tech ph) (d:tech-name (d:find-tech (s:house-active-tech ph))) "None")
                                                 (s:house-tech-progress ph)
                                                 (if (s:house-active-tech ph) (d:tech-cost (d:find-tech (s:house-active-tech ph))) 0)))
              (incf ry 28)
              (loop for td in (subseq d:*canon-techs* (min (length d:*canon-techs*) (* 12 (floor (ledger-idx v) 12)))
                                      (min (length d:*canon-techs*) (+ 12 (* 12 (floor (ledger-idx v) 12)))))
                    for i from 0
                    for known = (member (d:tech-id td) (s:house-techs ph))
                    for active = (eq (d:tech-id td) (s:house-active-tech ph))
                    while (< ry (+ by bh -38)) do
                (put c (+ bx 22) ry (cond (active +gold+) (known +ok+) (t +ink+))
                     (format nil "Era ~d [~10a] ~24a (~3dL) ~a"
                             (d:tech-era td) (string-upcase (symbol-name (d:tech-lane td)))
                             (d:tech-name td) (d:tech-cost td) (cond (active "ACTIVE") (known "DONE") (t (d:tech-summary td)))))
                (incf ry 22)))
             (1
              (put c (+ bx 18) ry +jade+ "Procedural Lost Archives — Excavate Ancient Monoliths to unlock:")
              (incf ry 28)
              (dolist (td d:*archive-techs*)
                (let ((disc (member (d:tech-id td) (s:house-discovered-archives ph)))
                      (done (member (d:tech-id td) (s:house-techs ph))))
                  (put c (+ bx 22) ry (cond (done +ok+) (disc +gold+) (t +muted+))
                       (format nil "[~10a] ~24a — ~a"
                               (cond (done "MASTERED") (disc "REVEALED") (t "SHROUDED"))
                               (if (or disc done) (d:tech-name td) "??? Ancient Blueprint ???")
                               (if (or disc done) (d:tech-summary td) "Excavate an Ancient Monolith on the 48x32 map.")))
                  (incf ry 24))))
             (2
              (put c (+ bx 18) ry +jade+ "Mortal Officer Court & Prisoners of War:")
              (incf ry 28)
              (dolist (o (s:house-officers camp (s:house-id ph)))
                (when (< ry (+ by bh -40))
                  (put c (+ bx 22) ry (if (< (s:officer-loyalty o) 55) +bad+ +ink+)
                       (format nil "~14a Age ~2d | CMD ~2d VAL ~2d GUI ~2d STW ~2d | Loy ~2d Amb ~2d | Relic: ~a"
                               (s:officer-name o) (s:officer-age o) (s:officer-cmd o) (s:officer-val o)
                               (s:officer-gui o) (s:officer-stw o) (s:officer-loyalty o) (s:officer-ambition o)
                               (if (s:officer-relic o) (d:relic-name (d:find-relic (s:officer-relic o))) "None")))
                  (incf ry 24))))))
         (put c (+ bx 18) (+ by bh -26) +muted+ "LB/RB or Q/E switch tabs · B/Esc return to 3D diorama")))
      (:clash-prompt
       (let* ((cl (active-clash v)) (bat (and cl (s:clash-battle cl)))
              (bw 540) (bh 165) (bx (+ x (floor (- w bw) 2))) (by (+ y (floor (- h bh) 2))))
         (lacquer-box c bx by bw bh +bg+)
         (put c (+ bx 18) (+ by 16) +gold+ "WEGO CLASH INTERCEPTED!")
         (when bat
           (put c (+ bx 18) (+ by 48) +ink+ (format nil "~a vs ~a (~a arena)"
                                                    (b:battle-att-name bat) (b:battle-def-name bat)
                                                    (string-capitalize (symbol-name (b:battle-arena bat))))))
         (put c (+ bx 18) (+ by 82) +jade+ "Zero mid-battle RTS micro — pure prep-only 3D auto-battler spectacle.")
         (put c (+ bx 18) (+ by 122) +gold+ "[A / Space] Watch 3D Auto-Battle      [X] Instant Skip (Bit-Identical)")))
      (:dispatch
       (let* ((bw (min (- w 80) 700)) (bh (min (- h 120) 340))
              (bx (+ x (floor (- w bw) 2))) (by (+ y (floor (- h bh) 2))))
         (lacquer-box c bx by bw bh +bg+)
         (put c (+ bx 18) (+ by 16) +gold+ (format nil "COURT DISPATCH · Year ~d ~a" (s:camp-year camp) (d:season-label (s:camp-season camp))))
         (loop for msg in (s:camp-dispatch camp) for ry from (+ by 48) by 24
               while (< ry (+ by bh -44))
               do (put c (+ bx 20) ry (if (or (search "REVOLT" msg) (search "RUMOR" msg) (search "SUPPLY CUT" msg)) +bad+ +ink+) msg))
         (put c (+ bx 18) (+ by bh -30) +gold+ "[A / Space / Enter] Begin Council Phase"))))))

(defun paint (v c x y w h)
  (let* ((camp (camp v)) (ph (s:player-house camp)))
    (unless (stage3d v) (setf (stage3d v) (make-rgba-canvas 480 270)))
    ;; Re-render 480x270 True-PS1 3D viewport only when dirty or animating (0 B idle!)
    (when (or (dirty-3d v) (plusp (wego-anim v)) (eq (view-mode v) :battle))
      (if (and (eq (view-mode v) :battle) (active-clash v))
          (sc:render-battle-3d (surf3d v) (s:clash-battle (active-clash v)) (anim-phase v))
          (sc:render-overland-3d (surf3d v) camp (cur-q v) (cur-r v)
                                 :orbit (orbit v) :tilt (tilt v) :lens (current-lens v)
                                 :wego-t (wego-anim v) :anim-phase (anim-phase v)))
      (upload-surface (surf3d v) (stage3d v))
      (setf (dirty-3d v) nil))

    ;; Crisp nearest-neighbor stretch of 480x270 PS1 3D scene to window
    (blit-nearest c (stage3d v) (surf3d v) x y w h)

    ;; Top Readable Mid-Retro Ink/Jade/Lacquer Bar
    (lacquer-box c (+ x 8) (+ y 8) (- w 16) 36 +bg+)
    (canvas-fill-rect c (+ x 14) (+ y 14) 6 24 +lacquer+)
    (put c (+ x 28) (+ y 18) +gold+
         (format nil "YEAR ~d ~a  |  OMEN: ~a  |  LENS: ~a"
                 (s:camp-year camp) (string-upcase (d:season-label (s:camp-season camp)))
                 (d:omen-name (d:find-omen (s:camp-omen camp)))
                 (string-upcase (symbol-name (current-lens v)))))
    (put c (- (+ x w) 370) (+ y 18) +ink+
         (format nil "GRN ~d  STN ~d  COIN ~d  LORE ~d"
                 (s:house-grain ph) (s:house-stone ph) (s:house-coin ph) (s:house-lore ph)))

    ;; Live Side-Drawer in Overland or Battle Morale Strip
    (if (and (eq (view-mode v) :battle) (active-clash v))
        (let ((bat (s:clash-battle (active-clash v))))
          (lacquer-box c (+ x 12) (+ y 52) (- w 24) 52 +bg+)
          (put c (+ x 24) (+ y 62) +gold+ (format nil "~a (~d%)  vs  ~a (~d%)   [Speed ~dx · Space/X Skip]"
                                                  (b:battle-att-name bat) (round (b:battle-att-morale bat))
                                                  (b:battle-def-name bat) (round (b:battle-def-morale bat))
                                                  (battle-speed v)))
          (paint-bar c (+ x 24) (+ y 84) (floor (- w 80) 2) 10 (round (b:battle-att-morale bat)) +ok+)
          (paint-bar c (+ x 44 (floor (- w 80) 2)) (+ y 84) (floor (- w 80) 2) 10 (round (b:battle-def-morale bat)) +rival+))
        (let ((dw (min 340 (floor (* w 34) 100))))
          (paint-side-drawer v c (- (+ x w) dw 10) (+ y 52) dw (- h 106))))

    ;; Bottom Readable Controller Bar + Status
    (lacquer-box c (+ x 8) (- (+ y h) 44) (- w 16) 36 +bg+)
    (let* ((hints "[Q] Queue  [L] Radial  [R] Lens  [X] Lisp  [Y] Ledger  [Enter] WeGo")
           (hw (max 420 (+ 24 (measure-text hints :font :mono))))
           (max-st (max 20 (floor (- w hw 36) (max 7 (measure-text "M" :font :mono)))))
           (st (status-line v))
           (st-fit (if (> (length st) max-st) (format nil "~a..." (subseq st 0 (max 4 (- max-st 3)))) st)))
      (put c (+ x 18) (- (+ y h) 34) +gold+ st-fit)
      (put c (- (+ x w) hw) (- (+ y h) 34) +muted+ hints))

    ;; Modal overlays (Radial / Inspect / Ledger / Clash Prompt / Dispatch)
    (paint-overlays v c x y w h)))

(defmethod ui-render ((v reign-view) c theme root)
  (declare (ignore theme))
  (let ((x (ui-draw-x v root)) (y (ui-draw-y v root)))
    (with-widget-clip (c x y (ui-w v) (ui-h v)) (paint v c x y (ui-w v) (ui-h v)))))

;;; ==================== INPUT (GAMEPAD + KEYBOARD) ====================
(defun move-cursor (v dq dr)
  (let ((wm (s:camp-map (camp v))))
    (setf (cur-q v) (max 0 (min (1- (w:wmap-w wm)) (+ (cur-q v) dq)))
          (cur-r v) (max 0 (min (1- (w:wmap-h wm)) (+ (cur-r v) dr)))
          (dirty-3d v) t)
    (ui-invalidate v)))

(defun handle-action (v act)
  (let ((camp (camp v)))
    (case (view-mode v)
      (:battle
       (when (active-clash v)
         (let ((bat (s:clash-battle (active-clash v))))
           (case act
             ((:x :a :start)
              (b:resolve-battle-instant bat)
              (s:apply-battle-outcome camp (active-clash v))
              (setf (active-clash v) nil (view-mode v) :dispatch (dirty-3d v) t))
             (:rb (setf (battle-speed v) (ecase (battle-speed v) (1 2) (2 4) (4 1))))))))
      (:clash-prompt
       (case act
         (:a (setf (view-mode v) :battle (dirty-3d v) t))
         (:x (when (active-clash v)
               (s:apply-battle-outcome camp (active-clash v))
               (setf (active-clash v) nil
                     (view-mode v) (if (s:camp-pending-clashes camp) :clash-prompt :dispatch)
                     (active-clash v) (first (s:camp-pending-clashes camp))
                     (dirty-3d v) t)))))
      (:dispatch
       (when (member act '(:a :b :start))
         (setf (view-mode v) :overland (dirty-3d v) t)))
      (:inspect
       (when (member act '(:b :x))
         (setf (view-mode v) :overland)))
      (:ledger
       (case act
         (:b (setf (view-mode v) :overland))
         (:y (setf (view-mode v) :overland))
         (:lb (setf (ledger-tab v) (mod (+ (ledger-tab v) 2) 3)))
         (:rb (setf (ledger-tab v) (mod (1+ (ledger-tab v)) 3)))
         (:up (setf (ledger-idx v) (max 0 (- (ledger-idx v) 12))))
         (:down (setf (ledger-idx v) (min 48 (+ (ledger-idx v) 12))))))
      (:radial
       (let ((acts (radial-actions v)))
         (case act
           (:b (setf (view-mode v) :overland))
           (:lt (setf (view-mode v) :overland))
           (:up (setf (radial-idx v) (mod (+ (radial-idx v) (1- (length acts))) (length acts))))
           (:down (setf (radial-idx v) (mod (1+ (radial-idx v)) (length acts))))
           (:a (let ((fn (cdr (nth (radial-idx v) acts))))
                 (setf (view-mode v) :overland (dirty-3d v) t)
                 (when fn (funcall fn)))))))
      (:overland
       (case act
         (:up    (move-cursor v 0 -1))
         (:down  (move-cursor v 0 1))
         (:left  (move-cursor v -1 0))
         (:right (move-cursor v 1 0))
         (:orbit-l (incf (orbit v) 0.14f0) (setf (dirty-3d v) t))
         (:orbit-r (decf (orbit v) 0.14f0) (setf (dirty-3d v) t))
         (:tilt-u  (setf (tilt v) (min 1.15f0 (+ (tilt v) 0.08f0)) (dirty-3d v) t))
         (:tilt-d  (setf (tilt v) (max 0.35f0 (- (tilt v) 0.08f0)) (dirty-3d v) t))
         (:lt (setf (view-mode v) :radial (radial-idx v) 0))
         (:rt (setf (lens-idx v) (mod (1+ (lens-idx v)) (length *lenses*)) (dirty-3d v) t
                    (status-line v) (format nil "Tactical Lens: ~a" (string-upcase (symbol-name (current-lens v))))))
         ((:lb :rb)
          (let ((items (s:actionable-items camp)))
            (when items
              (setf (queue-idx v) (mod (if (eq act :rb) (1+ (queue-idx v)) (+ (queue-idx v) (1- (length items)))) (length items)))
              (let ((it (nth (queue-idx v) items)))
                (setf (cur-q v) (first it) (cur-r v) (second it) (dirty-3d v) t
                      (status-line v) (format nil "Queue (~d/~d): ~a" (1+ (queue-idx v)) (length items) (fifth it)))))))
         (:x (setf (view-mode v) :inspect))
         (:y (setf (view-mode v) :ledger (ledger-tab v) 0))
         (:start (trigger-wego-turn v))
         (:snap (setf (r:surface-snap-p (surf3d v)) (not (r:surface-snap-p (surf3d v))) (dirty-3d v) t
                      (status-line v) (format nil "PS1 Vertex Snap: ~:[OFF~;Subtle ON~]" (r:surface-snap-p (surf3d v)))))
         (:save (let ((p (merge-pathnames "quicksave.lisp" (data-dir))))
                  (s:save-campaign camp p)
                  (setf (status-line v) (format nil "Saved S-expr campaign to ~a" p))))
         (:a
          (let ((a (s:army-at camp (cur-q v) (cur-r v))))
            (cond
              ((march-from-id v)
               (s:order-army-march camp (march-from-id v) (cur-q v) (cur-r v))
               (setf (status-line v) (format nil "WeGo march plotted to (~d,~d). Press START/Enter to execute!" (cur-q v) (cur-r v))
                     (march-from-id v) nil (dirty-3d v) t))
              ((and a (eq (s:army-kind a) :settler))
               (when (s:found-city camp (s:army-id a))
                 (setf (status-line v) "Founded Commandery City! Press LT/L to queue builds or manage Gov. Shen Liang."
                       (dirty-3d v) t)))
              (a
               (setf (march-from-id v) (s:army-id a)
                     (status-line v) "Move cursor to destination hex and press A to plot march."))))))))
    (ui-invalidate v)))

(defun key-to-action (ks)
  (let ((k (if (<= 65 ks 90) (+ ks 32) ks)))
    (case k
      ((#xff52 119) :up) ((#xff54 115) :down) ((#xff51 97) :left) ((#xff53 100) :right)
      ((32 106) :a) ((#xff1b 107) :b) (120 :x) ((121 #xff09) :y)
      (113 :lb) (101 :rb) (108 :lt) (114 :rt)
      ((#xff0d #xff8d) :start)
      (91 :orbit-l) (93 :orbit-r) (45 :tilt-d) (61 :tilt-u)
      (118 :snap) (#xffc2 :save))))

(defmethod win:app-handle-key ((app reign-app) window engine kc ks mods state)
  (declare (ignorable window engine kc))
  (if (and (= state 1) (not (logtest #x4c mods)))
      (let ((act (key-to-action ks)))
        (if act (progn (handle-action (view app) act) t) (call-next-method)))
      (call-next-method)))

;;; ==================== SESSION LIFECYCLE & 0 B IDLE POLLING ====================
(define-application defreign (:title "DEFREIGN" :default-activity :dev)
  "Romance of the Three Kingdoms meets Civilization II in true-PS1 3D."
  (let* ((camp (s:make-campaign* :seed (logand #xffffffff (get-universal-time))))
         (v (make-instance 'reign-view :camp camp))
         (app (make-instance 'reign-app :view v)))
    (snap-to-player-start v)
    (ui-attach (ui-app-root app) v)
    app))

(defmethod win:app-window-closing :before ((app reign-app) w)
  (declare (ignore w))
  (let ((v (view app)))
    (ignore-errors (s:save-campaign (camp v) (merge-pathnames "autosave.lisp" (data-dir))))
    (p:close-pads (pads v))
    (release-stages v)))

(defun reign-window (session)
  (dolist (w (session:session-native-windows session))
    (when (and (win:native-window-live-p w) (typep (win:native-window-app w) 'reign-app)) (return w))))

(defun live-view (session)
  (let ((w (reign-window session)) (engine (session:session-engine session)))
    (when (and w (wm:surface-entry-active-p (win:window-entry w))
               (eq (wm:surface-entry-activity (win:window-entry w)) (wm:engine-active-activity engine)))
      (values (view (win:native-window-app w))
              (eql (wm:engine-focused-surface-id engine) (wm:surface-entry-id (win:window-entry w)))))))

(defun moving-p (session)
  (multiple-value-bind (v kb) (live-view session)
    (and v kb (or (plusp (wego-anim v)) (eq (view-mode v) :battle) (not (zerop (p:pads-mask (pads v))))))))

(defun poll (session)
  (multiple-value-bind (v kb) (live-view session)
    (when (and v kb)
      ;; Zero-alloc evdev pad poll
      (let* ((pads (p:poll-pads (pads v)))
             (edge (p:pads-edge pads))
             (mask (p:pads-mask pads)))
        (unless (zerop mask) (setf (session::session-last-input session) (get-internal-real-time)))
        (unless (zerop edge)
          (dolist (pair (list (cons p:+up+ :up) (cons p:+down+ :down) (cons p:+left+ :left) (cons p:+right+ :right)
                              (cons p:+a+ :a) (cons p:+b+ :b) (cons p:+x+ :x) (cons p:+y+ :y)
                              (cons p:+lb+ :lb) (cons p:+rb+ :rb) (cons p:+lt+ :lt) (cons p:+rt+ :rt)
                              (cons p:+start+ :start) (cons p:+select+ :snap)))
            (when (logtest (car pair) edge) (handle-action v (cdr pair)))))
        ;; Continuous Right-Stick camera orbit/tilt
        (when (logtest p:+rleft+ mask)  (incf (orbit v) 0.04f0) (setf (dirty-3d v) t) (ui-invalidate v))
        (when (logtest p:+rright+ mask) (decf (orbit v) 0.04f0) (setf (dirty-3d v) t) (ui-invalidate v))
        (when (logtest p:+rup+ mask)    (setf (tilt v) (min 1.15f0 (+ (tilt v) 0.03f0)) (dirty-3d v) t) (ui-invalidate v))
        (when (logtest p:+rdown+ mask)  (setf (tilt v) (max 0.35f0 (- (tilt v) 0.03f0)) (dirty-3d v) t) (ui-invalidate v)))
      ;; WeGo animation playback
      (when (plusp (wego-anim v))
        (incf (wego-anim v) 0.045f0)
        (incf (anim-phase v) 0.05f0)
        (when (>= (wego-anim v) 1.0f0)
          (setf (wego-anim v) 0f0)
          (let ((clashes (s:camp-pending-clashes (camp v))))
            (if clashes
                (setf (active-clash v) (first clashes) (view-mode v) :clash-prompt)
                (setf (view-mode v) :dispatch))))
        (setf (dirty-3d v) t)
        (ui-invalidate v))
      ;; Live 3D Auto-Battler playback
      (when (and (eq (view-mode v) :battle) (active-clash v))
        (let ((bat (s:clash-battle (active-clash v))))
          (dotimes (i (battle-speed v)) (b:step-battle bat))
          (incf (anim-phase v) 0.06f0)
          (when (b:battle-done-p bat)
            (s:apply-battle-outcome (camp v) (active-clash v))
            (setf (active-clash v) (first (s:camp-pending-clashes (camp v)))
                  (view-mode v) (if (active-clash v) :clash-prompt :dispatch)))
          (setf (dirty-3d v) t)
          (ui-invalidate v))))))

(define-command open-defreign ((object presentation-object)) ()
  "Open DEFREIGN."
  (declare (ignore object))
  (let* ((session session:*active-session*) (engine (session:session-engine session))
         (old (reign-window session)) (w (session:open-session-tool 'defreign :existing old)))
    (when (and w (not (eq w old)))
      (let ((entry (win:window-entry w)))
        (multiple-value-bind (x y width height)
            (wm::output-work-area engine (wm:engine-find-output engine (wm:surface-entry-output-id entry)))
          (let ((ww (min 1280 (- width 20))) (wh (min 760 height)))
            (wm:engine-set-floating engine (wm:surface-entry-id entry) t :width ww :height wh
                                    :x (+ x (floor (- width ww) 2)) :y (+ y (floor (- height wh) 2)))))))
    w))

(session:register-session-poller :defreign 'poll)
(session:register-session-high-rate-hook :defreign 'moving-p)

;;; ==================== NATIVE PLAYTEST & VISUAL OBSERVATION API ====================
(defun active-reign-view ()
  (let ((w (reign-window session:*active-session*)))
    (and w (view (win:native-window-app w)))))

(defun live-state ()
  "Return a structured S-expression snapshot of the live DEFREIGN window for playtest observation."
  (let ((v (active-reign-view)))
    (when v
      (let* ((camp (camp v)) (ph (s:player-house camp)))
        (list :mode (view-mode v)
              :cursor (list (cur-q v) (cur-r v))
              :camera (list :orbit (orbit v) :tilt (tilt v))
              :lens (current-lens v)
              :year (s:camp-year camp) :season (s:camp-season camp) :turn (s:camp-turn camp)
              :omen (s:camp-omen camp)
              :yields (list :grain (s:house-grain ph) :stone (s:house-stone ph)
                            :coin (s:house-coin ph) :lore (s:house-lore ph))
              :cities (length (s:house-cities camp (s:house-id ph)))
              :armies (length (s:house-armies camp (s:house-id ph)))
              :officers (length (s:house-officers camp (s:house-id ph)))
              :pending-clashes (length (s:camp-pending-clashes camp))
              :status (status-line v))))))

(defun drive (&rest actions)
  "Drive the live DEFREIGN window with controller/keyboard actions (:a :b :x :y :lt :rt :lb :rb :start ...)."
  (let ((v (active-reign-view)))
    (when v
      (dolist (act actions) (handle-action v act))
      (setf (dirty-3d v) t)
      (ui-invalidate v)
      (live-state))))

(defun set-camera (&key q r orbit tilt lens mode)
  "Position cursor, camera, lens, or mode directly on the live DEFREIGN window for visual inspection."
  (let ((v (active-reign-view)))
    (when v
      (when q (setf (cur-q v) q))
      (when r (setf (cur-r v) r))
      (when orbit (setf (orbit v) (float orbit 1f0)))
      (when tilt (setf (tilt v) (float tilt 1f0)))
      (when lens
        (let ((idx (position lens *lenses*)))
          (when idx (setf (lens-idx v) idx))))
      (when mode (setf (view-mode v) mode))
      (setf (dirty-3d v) t)
      (ui-invalidate v)
      (live-state))))

(defun reset-campaign (&optional (seed 20261224))
  (let ((v (active-reign-view)))
    (when v
      (setf (camp v) (s:make-campaign* :seed seed)
            (view-mode v) :overland
            (active-clash v) nil
            (bust-for v) nil
            (dirty-3d v) t)
      (snap-to-player-start v)
      (ui-invalidate v)
      (live-state))))

(defun load-demo-battle (&key (arena :ford) (steps 72))
  "Open a live 3D auto-battle mid-clash for visual inspection & playtesting."
  (let ((v (active-reign-view)))
    (when v
      (let* ((bat (b:make-battle* :seed 777 :arena arena :att-formation :crane-wing
                                  :def-formation :iron-wedge :att-ritual :wind-fire
                                  :wall-level (if (eq arena :siege) 2 0)))
             (cl (s::make-pending-clash :att-army-id 0 :def-army-id 0 :q (cur-q v) :r (cur-r v) :battle bat)))
        (dotimes (i steps) (b:step-battle bat))
        (setf (active-clash v) cl (view-mode v) :battle (dirty-3d v) t)
        (ui-invalidate v)
        (live-state)))))

(defun measure-idle-bytes (&optional (polls 500))
  "Measure bytes consed over POLLS steady-state idle poll ticks."
  (let ((s session:*active-session*))
    (poll s) ; warm up
    (let ((b0 (sb-ext:get-bytes-consed)))
      (dotimes (i polls) (poll s))
      (- (sb-ext:get-bytes-consed) b0))))
