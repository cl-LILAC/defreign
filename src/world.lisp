;;;; 48x32 procedural hex continent generator, odd-r hex math,
;;;; seasonal passability (Winter frozen rivers + Port Embarkation),
;;;; and live BFS Grain Supply Tether solver.
(defpackage :defreign.world
  (:use :cl)
  (:local-nicknames (:d :defreign.data))
  (:export
   :+map-w+ :+map-h+
   :hex :hex-q :hex-r :hex-terrain :hex-elev :hex-deposit :hex-improvement
   :hex-owner :hex-city-id :hex-ruin-state :hex-road-p :hex-bridge-p :hex-explored :hex-battle-memorial
   :world-map :make-world-map* :wmap-w :wmap-h :wmap-hexes :wmap-seed
   :hex-at :in-bounds-p :hex-neighbors :hex-distance :hex-ring-within
   :hex-yields :hex-passable-p :hex-move-cost
   :find-step-toward :compute-supply-tether :find-good-start-hex))
(in-package :defreign.world)

(defconstant +map-w+ 48)
(defconstant +map-h+ 32)

(defstruct hex
  (q 0 :type fixnum)
  (r 0 :type fixnum)
  (terrain :plain :type keyword)     ; :sea :river :plain :forest :hill :mountain
  (elev 1 :type fixnum)              ; 0 water, 1 plain/forest, 2 hill, 3 mountain
  (deposit nil)                      ; nil :iron :horses :salt-silk :ley-stone :monolith
  (improvement nil)                  ; nil :terraced-farm :iron-mine :river-port :watchtower :frontier-fort
  (owner nil)                        ; house-id or nil
  (city-id nil)                      ; city-id if city center or governed commandery
  (ruin-state nil)                   ; nil :unexcavated :excavated
  (road-p nil :type boolean)
  (bridge-p nil :type boolean)
  (explored 0 :type fixnum)          ; bitmask of houses that have seen this hex
  (battle-memorial nil))             ; commemorative string for historic Duel/Battle site or nil

(defstruct (world-map (:conc-name wmap-))
  (w +map-w+ :type fixnum)
  (h +map-h+ :type fixnum)
  (seed 1 :type (unsigned-byte 32))
  (hexes nil :type (simple-array t (*))))

(declaim (inline in-bounds-p hex-at))
(defun in-bounds-p (wm q r)
  (and (>= q 0) (< q (wmap-w wm)) (>= r 0) (< r (wmap-h wm))))

(defun hex-at (wm q r)
  (when (in-bounds-p wm q r)
    (aref (wmap-hexes wm) (+ q (* r (wmap-w wm))))))

;;; Odd-r horizontal offset hex coordinates
(defparameter *even-r-dirs* #((1 . 0) (0 . -1) (-1 . -1) (-1 . 0) (-1 . 1) (0 . 1)))
(defparameter *odd-r-dirs*  #((1 . 0) (1 . -1) (0 . -1)  (-1 . 0) (0 . 1)  (1 . 1)))

(defun hex-neighbors (wm q r)
  (let ((dirs (if (oddp r) *odd-r-dirs* *even-r-dirs*)))
    (loop for i below 6
          for (dq . dr) = (aref dirs i)
          for nq = (+ q dq)
          for nr = (+ r dr)
          when (in-bounds-p wm nq nr)
            collect (cons nq nr))))

(defun offset-to-cube (q r)
  (let* ((x (- q (ash (- r (logand r 1)) -1)))
         (z r)
         (y (- (- x) z)))
    (values x y z)))

(defun hex-distance (q1 r1 q2 r2)
  (multiple-value-bind (x1 y1 z1) (offset-to-cube q1 r1)
    (multiple-value-bind (x2 y2 z2) (offset-to-cube q2 r2)
      (ash (+ (abs (- x1 x2)) (abs (- y1 y2)) (abs (- z1 z2))) -1))))

(defun hex-ring-within (wm cq cr radius)
  (let ((out ()))
    (loop for r from (max 0 (- cr radius)) to (min (1- (wmap-h wm)) (+ cr radius)) do
      (loop for q from (max 0 (- cq radius)) to (min (1- (wmap-w wm)) (+ cq radius)) do
        (when (<= (hex-distance cq cr q r) radius)
          (push (hex-at wm q r) out))))
    out))

;;; Smooth deterministic 2D value noise for procedural continents
(defun hash2 (x y seed)
  (let ((h (logand #xffffffff (logxor (* x 374761393) (* y 668265263) (* seed 1442695041)))))
    (setf h (logand #xffffffff (* (logxor h (ash h -13)) 1274126177)))
    (/ (float (logand #xffff (logxor h (ash h -16))) 1f0) 65535f0)))

(defun lerp (a b u) (+ a (* (- b a) u)))
(defun smoothstep (u) (* u u (- 3f0 (* 2f0 u))))

(defun vnoise (x y seed)
  (let* ((ix (floor x)) (iy (floor y))
         (fx (smoothstep (- x ix))) (fy (smoothstep (- y iy)))
         (v00 (hash2 ix iy seed)) (v10 (hash2 (1+ ix) iy seed))
         (v01 (hash2 ix (1+ iy) seed)) (v11 (hash2 (1+ ix) (1+ iy) seed)))
    (lerp (lerp v00 v10 fx) (lerp v01 v11 fx) fy)))

(defun fbm (x y seed)
  (+ (* 0.55f0 (vnoise x y seed))
     (* 0.30f0 (vnoise (* 2.1f0 x) (* 2.1f0 y) (+ seed 97)))
     (* 0.15f0 (vnoise (* 4.3f0 x) (* 4.3f0 y) (+ seed 211)))))

(defun carve-river (wm rng start-q start-r)
  "Carve a winding river downhill toward sea or map edge."
  (let ((q start-q) (r start-r) (steps 0))
    (loop while (< steps 52) do
      (incf steps)
      (let ((h (hex-at wm q r)))
        (when (or (null h) (eq (hex-terrain h) :sea)) (return))
        (setf (hex-terrain h) :river (hex-elev h) 0)
        (let* ((nbs (hex-neighbors wm q r))
               ;; Prefer moving downhill or slightly east/south toward coastlines
               (best (car (sort (copy-list nbs)
                                (lambda (a b)
                                  (let ((ha (hex-at wm (car a) (cdr a)))
                                        (hb (hex-at wm (car b) (cdr b))))
                                    (< (+ (* 10 (hex-elev ha)) (d:rng-range rng 0 7))
                                       (+ (* 10 (hex-elev hb)) (d:rng-range rng 0 7)))))))))
          (unless best (return))
          (setf q (car best) r (cdr best)))))))

(defun make-world-map* (seed &key (w +map-w+) (h +map-h+))
  "Generate a 48x32 procedural antiquity continent with inland sea, rivers, deposits, and monoliths."
  (let* ((rng (d:make-rng* seed))
         (hexes (make-array (* w h)))
         (wm (make-world-map :w w :h h :seed seed :hexes hexes))
         (sea-cx (+ 16 (d:rng-range rng 0 16)))
         (sea-cy (+ 10 (d:rng-range rng 0 12))))
    ;; 1. Base elevation + coastal rim + central inland sea
    (dotimes (r h)
      (dotimes (q w)
        (let* ((nx (/ (float q 1f0) 9.5f0))
               (ny (/ (float r 1f0) 8.0f0))
               (edge-x (min (/ (float q 1f0) 4.0f0) (/ (float (- w 1 q) 1f0) 4.0f0) 1f0))
               (edge-y (min (/ (float r 1f0) 3.5f0) (/ (float (- h 1 r) 1f0) 3.5f0) 1f0))
               (edge (* edge-x edge-y))
               (d-sea (sqrt (+ (expt (/ (- q sea-cx) 6.5f0) 2) (expt (/ (- r sea-cy) 4.2f0) 2))))
               (inland-dip (if (< d-sea 1.15f0) (* 0.42f0 (- 1.15f0 d-sea)) 0f0))
               (elev-v (- (* (fbm nx ny seed) (+ 0.35f0 (* 0.72f0 edge))) inland-dip))
               (forest-v (fbm (+ nx 13.7f0) (+ ny 4.1f0) (+ seed 503)))
               (terrain (cond
                          ((< elev-v 0.27f0) :sea)
                          ((> elev-v 0.74f0) :mountain)
                          ((> elev-v 0.57f0) :hill)
                          ((> forest-v 0.56f0) :forest)
                          (t :plain)))
               (el (case terrain (:sea 0) (:mountain 3) (:hill 2) (t 1))))
          (setf (aref hexes (+ q (* r w)))
                (make-hex :q q :r r :terrain terrain :elev el)))))
    ;; 2. Carve 4 major rivers from highland hills
    (let ((hills (loop for i below (* w h)
                       for hx = (aref hexes i)
                       when (and (eq (hex-terrain hx) :hill)
                                 (> (hex-q hx) 5) (< (hex-q hx) (- w 6))
                                 (> (hex-r hx) 4) (< (hex-r hx) (- h 5)))
                         collect hx)))
      (dotimes (i 4)
        (when hills
          (let ((src (d:rng-pick rng hills)))
            (carve-river wm rng (hex-q src) (hex-r src))))))
    ;; 3. Place Strategic Deposits & 8 Unexcavated Ancient Monoliths
    (let ((land (loop for i below (* w h)
                      for hx = (aref hexes i)
                      when (member (hex-terrain hx) '(:plain :forest :hill))
                        collect hx)))
      (labels ((place-some (kind count pred)
                 (let ((pool (remove-if-not pred land)) (placed 0))
                   (loop while (and (< placed count) pool)
                         for tries from 0 below 400
                         for hx = (d:rng-pick rng pool)
                         when (null (hex-deposit hx)) do
                           (setf (hex-deposit hx) kind)
                           (when (eq kind :monolith) (setf (hex-ruin-state hx) :unexcavated))
                           (incf placed)))))
        (place-some :iron 12 (lambda (hx) (eq (hex-terrain hx) :hill)))
        (place-some :horses 10 (lambda (hx) (eq (hex-terrain hx) :plain)))
        (place-some :salt-silk 9 (lambda (hx) (member (hex-terrain hx) '(:plain :forest))))
        (place-some :ley-stone 7 (lambda (hx) (member (hex-terrain hx) '(:hill :forest))))
        (place-some :monolith 8 (lambda (hx) (member (hex-terrain hx) '(:hill :forest :plain))))))
    wm))

(defun find-good-start-hex (wm existing-starts &key (min-dist 10))
  "Find a fertile plain near a river/coast well separated from EXISTING-STARTS."
  (let ((best nil) (best-score -9999))
    (dotimes (r (wmap-h wm))
      (dotimes (q (wmap-w wm))
        (let ((hx (hex-at wm q r)))
          (when (and (eq (hex-terrain hx) :plain)
                     (null (hex-deposit hx))
                     (> q 3) (< q (- (wmap-w wm) 4))
                     (> r 3) (< r (- (wmap-h wm) 4))
                     (every (lambda (s) (>= (hex-distance q r (car s) (cdr s)) min-dist))
                            existing-starts))
            (let* ((nbs (hex-neighbors wm q r))
                   (rivers (count-if (lambda (p) (eq (hex-terrain (hex-at wm (car p) (cdr p))) :river)) nbs))
                   (plains (count-if (lambda (p) (member (hex-terrain (hex-at wm (car p) (cdr p))) '(:plain :forest))) nbs))
                   (hills  (count-if (lambda (p) (eq (hex-terrain (hex-at wm (car p) (cdr p))) :hill)) nbs))
                   (score (+ (* rivers 18) (* plains 6) (* hills 8))))
              (when (> score best-score)
                (setf best-score score best (cons q r))))))))
    (or best (cons (floor (wmap-w wm) 2) (floor (wmap-h wm) 2)))))

(defun hex-yields (hx season)
  "Return (values grain stone coin lore) for HX in SEASON."
  (let ((g 0) (s 0) (c 0) (l 0))
    (case (hex-terrain hx)
      (:plain    (setf g 3 s 1 c 1))
      (:forest   (setf g 1 s 3 c 1))
      (:hill     (setf g 1 s 3 c 1))
      (:river    (setf g 2 s 0 c 2))
      (:sea      (setf g 1 s 0 c 2))
      (:mountain (setf g 0 s 2 c 0 l 1)))
    (case (hex-improvement hx)
      (:terraced-farm (incf g 3))
      (:iron-mine     (incf s 3))
      (:river-port    (incf c 3) (incf g 1))
      (:watchtower    (incf l 1))
      (:frontier-fort (incf s 1)))
    (case (hex-deposit hx)
      (:iron      (incf s 2))
      (:horses    (incf g 1) (incf c 2))
      (:salt-silk (incf c 4))
      (:ley-stone (incf l 4))
      (:monolith  (incf l (if (eq (hex-ruin-state hx) :excavated) 5 1))))
    (when (eq season :autumn) (incf g (max 1 (floor g 4))))
    (when (eq season :winter) (setf g (max 0 (1- g))))
    (values g s c l)))

(defun hex-passable-p (hx season &key (can-embark-river nil) (can-embark-sea nil))
  (case (hex-terrain hx)
    (:mountain nil)
    (:sea can-embark-sea)
    (:river (or (hex-bridge-p hx) (hex-road-p hx) (eq season :winter) can-embark-river))
    (t t)))

(defun hex-move-cost (hx season &key (mud-immune nil))
  (cond
    ((hex-road-p hx) 1)
    ((and (eq season :spring) (member (hex-terrain hx) '(:plain :forest)) (not mud-immune)) 2)
    ((member (hex-terrain hx) '(:hill :forest :river :sea)) 2)
    (t 1)))

(defun find-step-toward (wm fq fr tq tr season &key can-embark-river can-embark-sea)
  "Return the best adjacent (q . r) moving from (FQ,FR) toward (TQ,TR), or NIL."
  (when (and (= fq tq) (= fr tr)) (return-from find-step-toward nil))
  (let ((best nil) (best-d 99999))
    (dolist (nb (hex-neighbors wm fq fr) best)
      (let ((hx (hex-at wm (car nb) (cdr nb))))
        (when (hex-passable-p hx season :can-embark-river can-embark-river :can-embark-sea can-embark-sea)
          (let ((d (+ (* 10 (hex-distance (car nb) (cdr nb) tq tr))
                      (if (hex-road-p hx) -2 0))))
            (when (< d best-d)
              (setf best-d d best nb))))))))

(defun compute-supply-tether (wm house-id aq ar city-coords season &key (max-range 7) (can-embark-river nil) (blocked-coords nil))
  "BFS from owned CITY-COORDS to army at (AQ,AR). Returns (values supply-pct path-list).
   Supply is 100 within range, 60 at outer edge, 0 if cut off."
  (let ((visited (make-hash-table :test 'equal))
        (parent (make-hash-table :test 'equal))
        (queue (make-array 256 :fill-pointer 0 :adjustable t))
        (head 0)
        (target (cons aq ar))
        (blocked (make-hash-table :test 'equal)))
    (dolist (b blocked-coords) (setf (gethash b blocked) t))
    (dolist (c city-coords)
      (setf (gethash c visited) 0)
      (vector-push-extend c queue))
    (loop while (< head (length queue)) do
      (let* ((cur (aref queue head))
             (dist (gethash cur visited)))
        (incf head)
        (when (equal cur target)
          ;; Reconstruct path
          (let ((path (list cur)) (p (gethash cur parent)))
            (loop while p do (push p path) (setf p (gethash p parent)))
            (return-from compute-supply-tether
              (values (if (<= dist (- max-range 2)) 100 60) path))))
        (when (< dist max-range)
          (dolist (nb (hex-neighbors wm (car cur) (cdr cur)))
            (unless (or (gethash nb visited) (gethash nb blocked))
              (let ((hx (hex-at wm (car nb) (cdr nb))))
                ;; Supply travels along roads, friendly/neutral passable terrain, or river barges
                (when (and (hex-passable-p hx season :can-embark-river can-embark-river :can-embark-sea can-embark-river)
                           (or (null (hex-owner hx)) (eql (hex-owner hx) house-id) (equal nb target)))
                  (setf (gethash nb visited) (1+ dist)
                        (gethash nb parent) cur)
                  (vector-push-extend nb queue))))))))
    (values 0 nil)))
