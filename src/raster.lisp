;;;; Dual-backend true-PS1 / early-PS2 3D renderer core for DEFREIGN.
;;;; Supports:
;;;;  1. Zero-allocation GPU triangle collector (consumed by defreign.gpu on GLisp EGL)
;;;;  2. Zero-dependency CPU software rasterizer (15-bit 4x4 Bayer dither, depth buffer,
;;;;     warm celadon-parchment valley fog, toggleable very-subtle per-vertex grid snap)
;;;;     for headless testing and non-GPU fallback.
(defpackage :defreign.raster
  (:use :cl)
  (:export
   :surface :make-surface* :surface-w :surface-h :surface-pixels :surface-snap-p
   :surface-gpu-mode-p :surface-tri-count :surface-sorted-verts :surface-clear-rgb :surface-fog
   :surface-view :surface-half-w :surface-centre :surface-focal
   :surface-frust-x :surface-frust-y
   :surface-z-bias :with-z-bias
   :sort-gpu-triangles
   :clear-surface :look-at :set-fog :project :pack-15bit
   :texture :make-texture :texture-id
   :with-corners :corner :polygon :sprite :streak
   :*hex-cos* :*hex-sin*
   :draw-quad :draw-box :draw-hex-column :draw-cone :draw-line-3d))
(in-package :defreign.raster)

(deftype f () 'single-float)
(deftype floats () '(simple-array single-float (*)))
(deftype pixels () '(simple-array (unsigned-byte 32) (*)))

(defconstant +near+ 120f0)
(defconstant +stride+ 9)
(defconstant +most+ 12)
(defconstant +gpu-max-tris+ 20000)
(defconstant +gpu-vfloats+ 12) ; ndc-x ndc-y depth fog | r g b a | u v tex-id mode

(defstruct (texture (:constructor %make-texture))
  (id 0 :type fixnum)
  (data nil :type (simple-array (unsigned-byte 8) (4096))))

(defstruct (surface (:constructor %make-surface))
  (w 800 :type fixnum)
  (h 450 :type fixnum)
  (fw 800f0 :type f)
  (fh 450f0 :type f)
  (half-w 400f0 :type f)
  (inv-w 0.0025f0 :type f)
  (inv-h 0.0044444446f0 :type f)
  (pixels nil :type pixels)
  (depth nil :type (simple-array (signed-byte 32) (*)))
  (view (make-array 12 :element-type 'f :initial-element 0f0) :type floats)
  (focal 1f0 :type f)
  (centre 0f0 :type f)
  (fog (make-array 6 :element-type 'f :initial-element 1f0) :type floats)
  (clear-rgb (make-array 3 :element-type 'f :initial-element 0f0) :type floats)
  (in (make-array (* +stride+ +most+) :element-type 'f :initial-element 0f0) :type floats)
  (cut (make-array (* +stride+ +most+) :element-type 'f :initial-element 0f0) :type floats)
  (count 0 :type (integer 0 16))
  (snap-p t :type boolean)
  (z-bias 0f0 :type f)
  (zb-k 2400f0 :type f)
  (frust-x 0.58f0 :type f)
  (frust-y 0.33f0 :type f)
  (fnx 1.7391304f0 :type f)
  (fny 3.0917873f0 :type f)
  (cx-ndc 0f0 :type f)
  (cy-ndc 0f0 :type f)
  (fog-inv-n 0.0005f0 :type f)
  ;; GPU triangle batch buffers (allocated lazily when gpu-mode-p is enabled)
  (gpu-mode-p nil :type boolean)
  (tri-count 0 :type fixnum)
  (tri-verts nil)
  (tri-depths nil)
  (tri-keys nil)
  (tri-order nil)
  (tri-order-tmp nil)
  (radix-cnt nil)
  (sorted-verts nil))

(defun make-surface* (w h &key (snap-p t) (gpu-mode-p nil))
  (let ((fw (float w 1f0)) (fh (float h 1f0)))
    (%make-surface
     :w w :h h :fw fw :fh fh :half-w (* 0.5f0 fw)
     :inv-w (/ 2f0 fw) :inv-h (/ 2f0 fh)
     :pixels (make-array (* w h) :element-type '(unsigned-byte 32) :initial-element #xff101615)
     :depth (make-array (* w h) :element-type '(signed-byte 32) :initial-element 0)
     :snap-p snap-p
     :gpu-mode-p gpu-mode-p
     :tri-verts (when gpu-mode-p (make-array (* +gpu-max-tris+ 3 +gpu-vfloats+) :element-type 'f :initial-element 0f0))
     :tri-depths (when gpu-mode-p (make-array +gpu-max-tris+ :element-type 'f :initial-element 0f0))
     :tri-keys (when gpu-mode-p (make-array +gpu-max-tris+ :element-type '(unsigned-byte 16) :initial-element 0))
     :tri-order (when gpu-mode-p (make-array +gpu-max-tris+ :element-type 'fixnum :initial-element 0))
     :tri-order-tmp (when gpu-mode-p (make-array +gpu-max-tris+ :element-type 'fixnum :initial-element 0))
     :radix-cnt (when gpu-mode-p (make-array 256 :element-type 'fixnum :initial-element 0))
     :sorted-verts (when gpu-mode-p (make-array (* +gpu-max-tris+ 3 +gpu-vfloats+) :element-type 'f :initial-element 0f0)))))

(defun make-texture (fn &key (id 0))
  (let ((v (make-array 4096 :element-type '(unsigned-byte 8))))
    (dotimes (y 64)
      (dotimes (x 64)
        (setf (aref v (+ x (* 64 y))) (max 0 (min 255 (round (funcall fn x y)))))))
    (%make-texture :id id :data v)))

(defun set-fog (s r g b start depth)
  (let ((f (surface-fog s))
        (d (max 1f0 (float depth 1f0))))
    (setf (aref f 0) (float r 1f0)
          (aref f 1) (float g 1f0)
          (aref f 2) (float b 1f0)
          (aref f 3) (float start 1f0)
          (aref f 4) d
          (aref f 5) (/ 256f0 d)
          (surface-fog-inv-n s) (/ 1f0 d))))

(declaim (type (simple-array fixnum (16)) *bayer*) (inline pack-15bit))
(defparameter *bayer*
  (make-array 16 :element-type 'fixnum
              :initial-contents '(-4 0 -3 1 2 -2 3 -1 -3 1 -4 0 3 -1 2 -2)))

(defun pack-15bit (x y r g b)
  (declare (type fixnum x y r g b) (optimize speed (safety 0)))
  (let ((d (aref *bayer* (logior (logand x 3) (ash (logand y 3) 2)))))
    (flet ((five (v)
             (let ((q (logand #xf8 (max 0 (min 255 (the fixnum (+ v d)))))))
               (logior q (ash q -5)))))
      (declare (inline five))
      (logior #xff000000
              (ash (the (unsigned-byte 8) (five r)) 16)
              (ash (the (unsigned-byte 8) (five g)) 8)
              (the (unsigned-byte 8) (five b))))))

(defun clear-surface (s r g b)
  (declare (type surface s) (type fixnum r g b))
  (let ((clr (surface-clear-rgb s)))
    (setf (aref clr 0) (/ (float r 1f0) 255f0)
          (aref clr 1) (/ (float g 1f0) 255f0)
          (aref clr 2) (/ (float b 1f0) 255f0)))
  (setf (surface-tri-count s) 0)
  (unless (surface-gpu-mode-p s)
    (fill (surface-depth s) 0)
    (let ((px (surface-pixels s)) (w (surface-w s)) (h (surface-h s)))
      (declare (type pixels px) (type fixnum w h) (optimize speed (safety 0)))
      (dotimes (y h)
        (let* ((row (* y w))
               (tval (ash (* y 24) -8))
               (rr (max 0 (min 255 (- r tval))))
               (gg (max 0 (min 255 (- g tval))))
               (bb (max 0 (min 255 (- b tval)))))
          (declare (type fixnum row tval rr gg bb))
          (dotimes (x w)
            (setf (aref px (+ row x)) (pack-15bit x y rr gg bb))))))))

(defun look-at (s ex ey ez tx ty tz &key (width 1.15f0))
  (let* ((v (surface-view s))
         (fex (float ex 1f0)) (fey (float ey 1f0)) (fez (float ez 1f0))
         (dx (- (float tx 1f0) fex)) (dy (- (float ty 1f0) fey)) (dz (- (float tz 1f0) fez))
         (flat (max 1f0 (sqrt (+ (* dx dx) (* dy dy)))))
         (d (max 1f0 (sqrt (+ (* flat flat) (* dz dz)))))
         (fx (/ dx d)) (fy (/ dy d)) (fz (/ dz d))
         (rx (- (/ dy flat))) (ry (/ dx flat)))
    (setf (aref v 0) fex (aref v 1) fey (aref v 2) fez
          (aref v 3) fx  (aref v 4) fy  (aref v 5) fz
          (aref v 6) rx  (aref v 7) ry  (aref v 8) 0f0
          (aref v 9) (- (* fz (/ dx flat)))
          (aref v 10) (- (* fz (/ dy flat)))
          (aref v 11) (/ flat d)
          (surface-focal s) (/ (float (surface-w s) 1f0) (float width 1f0))
          (surface-centre s) (/ (float (surface-h s) 1f0) 2f0))
    (let* ((focal (surface-focal s))
           (scx (surface-half-w s))
           (scy (surface-centre s))
           (inv-w (surface-inv-w s))
           (inv-h (surface-inv-h s)))
      (setf (surface-frust-x s) (/ (+ scx 2f0) focal)
            (surface-frust-y s) (/ (+ scy 2f0) focal)
            (surface-fnx s) (* focal inv-w)
            (surface-fny s) (* focal inv-h)
            (surface-cx-ndc s) (- (* scx inv-w) 1f0)
            (surface-cy-ndc s) (- 1f0 (* scy inv-h))))
    s))

(defun project (s x y z)
  (let* ((v (surface-view s))
         (dx (- (float x 1f0) (aref v 0)))
         (dy (- (float y 1f0) (aref v 1)))
         (dz (- (float z 1f0) (aref v 2)))
         (depth (+ (* dx (aref v 3)) (* dy (aref v 4)) (* dz (aref v 5)))))
    (when (> depth +near+)
      (values (+ (/ (surface-w s) 2f0) (/ (* (surface-focal s) (+ (* dx (aref v 6)) (* dy (aref v 7)))) depth))
              (- (surface-centre s) (/ (* (surface-focal s) (+ (* dx (aref v 9)) (* dy (aref v 10)) (* dz (aref v 11)))) depth))
              depth))))

(defmacro with-z-bias ((s bias) &body body)
  (let ((sv (gensym "SURF")) (old (gensym "OLD")) (oldk (gensym "OLDK")) (nb (gensym "NB")))
    `(let* ((,sv ,s)
            (,old (surface-z-bias ,sv))
            (,oldk (surface-zb-k ,sv))
            (,nb (float ,bias 1f0)))
       (setf (surface-z-bias ,sv) ,nb
             (surface-zb-k ,sv) (* (+ ,nb 200f0) 12f0))
       (multiple-value-prog1 (progn ,@body)
         (setf (surface-z-bias ,sv) ,old
               (surface-zb-k ,sv) ,oldk)))))

(defmacro with-corners ((s) &body body) `(progn (setf (surface-count ,s) 0) ,@body))

(declaim (inline corner))
(defun corner (s x y z u v r g b)
  (declare (type f x y z u v r g b) (type surface s))
  (let* ((view (surface-view s)) (in (surface-in s)) (fog (surface-fog s))
         (i (* +stride+ (surface-count s)))
         (dx (- x (aref view 0))) (dy (- y (aref view 1))) (dz (- z (aref view 2)))
         (depth (+ (* dx (aref view 3)) (* dy (aref view 4)) (* dz (aref view 5)))))
    (setf (aref in i)       (+ (* dx (aref view 6)) (* dy (aref view 7)))
          (aref in (+ i 1)) (+ (* dx (aref view 9)) (* dy (aref view 10)) (* dz (aref view 11)))
          (aref in (+ i 2)) depth
          (aref in (+ i 3)) u (aref in (+ i 4)) v
          (aref in (+ i 5)) r (aref in (+ i 6)) g (aref in (+ i 7)) b
          (aref in (+ i 8)) (max 0f0 (min 256f0 (* (- depth (aref fog 3)) (aref fog 5)))))
    (incf (surface-count s))))

(defun clip-near (s)
  "Clip input polygon against Z = +near+. Returns (values vertex-count buffer), avoiding copy when all vertices are in front!"
  (declare (type surface s) (optimize speed (safety 0)))
  (let ((in (surface-in s)) (out (surface-cut s)) (n (surface-count s)) (all-in t))
    (declare (type floats in out) (type (integer 0 12) n))
    (dotimes (a n)
      (when (<= (aref in (+ (* +stride+ a) 2)) +near+)
        (setf all-in nil)
        (return)))
    (when all-in
      (return-from clip-near (values n in)))
    (let ((made 0))
      (declare (type (integer 0 16) made))
      (dotimes (a n (values made out))
        (let* ((b (if (= (1+ a) n) 0 (1+ a)))
               (ai (* +stride+ a)) (bi (* +stride+ b))
               (za (aref in (+ ai 2))) (zb (aref in (+ bi 2)))
               (ina (> za +near+)) (inb (> zb +near+)))
          (declare (type fixnum ai bi) (type f za zb))
          (when ina
            (let ((dst (* +stride+ made)))
              (declare (type fixnum dst))
              (dotimes (k +stride+) (setf (aref out (+ dst k)) (aref in (+ ai k)))))
            (incf made))
          (when (not (eq ina inb))
            (let ((at (/ (- +near+ za) (- zb za)))
                  (dst (* +stride+ made)))
              (declare (type f at) (type fixnum dst))
              (dotimes (k +stride+)
                (let ((va (aref in (+ ai k))))
                  (setf (aref out (+ dst k)) (+ va (* at (- (aref in (+ bi k)) va)))))))
            (incf made)))))))

(defun fill-triangle (s c ai bi ci tex-data mode alpha bias)
  (declare (type surface s) (type floats c) (type fixnum ai bi ci bias) (type (integer 0 255) alpha)
           (type (simple-array (unsigned-byte 8) (4096)) tex-data) (type symbol mode)
           (optimize speed (safety 0)))
  (let* ((w (surface-w s)) (h (surface-h s))
         (pixels (surface-pixels s)) (depths (surface-depth s)) (fog (surface-fog s)))
    (declare (type (integer 0 4096) w h))
    (macrolet ((at (i k) `(aref c (+ ,i ,k)))
               (int (form) `(the (signed-byte 32) (truncate (the (single-float -1f9 1f9) ,form)))))
      (let* ((x0 (at ai 0)) (y0 (at ai 1)) (x1 (at bi 0)) (y1 (at bi 1)) (x2 (at ci 0)) (y2 (at ci 1))
             (area (- (* (- x1 x0) (- y2 y0)) (* (- x2 x0) (- y1 y0)))))
        (declare (type f area))
        (when (< (abs area) 0.5f0) (return-from fill-triangle nil))
        (let* ((left (max 0 (int (min x0 x1 x2)))) (right (min (1- w) (int (max x0 x1 x2))))
               (top (max 0 (int (min y0 y1 y2)))) (bottom (min (1- h) (int (max y0 y1 y2))))
               (fr (int (aref fog 0))) (fg (int (aref fog 1))) (fb (int (aref fog 2))))
          (declare (type (signed-byte 32) left right top bottom) (type (integer 0 255) fr fg fb))
          (macrolet
              ((with-slopes (specs &body body)
                 `(let* ,(loop for (name k scale) in specs
                               for dx = (intern (format nil "~a/X" name)) for dy = (intern (format nil "~a/Y" name))
                               append `((a (* ,scale (at ai ,k))) (b (- (* ,scale (at bi ,k)) a)) (d (- (* ,scale (at ci ,k)) a))
                                        (gx (/ (- (* b (- y2 y0)) (* d (- y1 y0))) area))
                                        (gy (/ (- (* d (- x1 x0)) (* b (- x2 x0))) area))
                                        (,dx (int (max -1f9 (min 1f9 gx)))) (,dy (int (max -1f9 (min 1f9 gy))))
                                        (,name (the fixnum (truncate (the (single-float -1f15 1f15)
                                                                          (+ a (* gx (- left x0)) (* gy (- top y0)))))))))
                    (declare (type fixnum ,@(loop for (name) in specs append
                                              (list name (intern (format nil "~a/X" name)) (intern (format nil "~a/Y" name)))))
                             (ignorable ,@(loop for (name) in specs append
                                              (list name (intern (format nil "~a/X" name)) (intern (format nil "~a/Y" name))))))
                    ,@body)))
            (with-slopes ((iz 2 1f0) (u 3 65536f0) (v 4 65536f0) (r 5 65536f0) (g 6 65536f0) (b* 7 65536f0) (fogged 8 65536f0))
              (loop for y of-type fixnum from top to bottom do
                (let ((lo 0) (hi 0) (fy (+ 0.5f0 y)) (from 1f6) (to -1f6))
                  (declare (type (signed-byte 32) lo hi) (type f fy from to))
                  (flet ((edge (xa ya xb yb)
                           (declare (type f xa ya xb yb))
                           (when (> ya yb) (rotatef xa xb) (rotatef ya yb))
                           (when (and (< ya fy) (< fy yb))
                             (let ((x (+ xa (/ (* (- fy ya) (- xb xa)) (- yb ya)))))
                               (setf from (min from x) to (max to x))))))
                    (declare (inline edge))
                    (edge x0 y0 x1 y1) (edge x1 y1 x2 y2) (edge x2 y2 x0 y0))
                  (setf lo (max left (int (fceiling (- from 0.5f0)))) hi (min right (1- (int (fceiling (- to 0.5f0))))))
                  (when (<= lo hi)
                    (let* ((skip (- lo left)) (down (- y top)) (row (* y w)))
                      (declare (type (signed-byte 32) skip down) (type fixnum row))
                      (macrolet ((start (name)
                                   (let ((dx (intern (format nil "~a/X" name))) (dy (intern (format nil "~a/Y" name))))
                                     `(the (signed-byte 60) (+ ,name (the (signed-byte 58) (* skip (the (signed-byte 32) ,dx)))
                                                               (the (signed-byte 58) (* down (the (signed-byte 32) ,dy))))))))
                        (let ((ziz (start iz)) (zu (start u)) (zv (start v)) (zr (start r)) (zg (start g)) (zb (start b*)) (zf (start fogged)))
                          (declare (type (signed-byte 60) ziz zu zv zr zg zb zf))
                          (loop for x of-type fixnum from lo to hi do
                            (let* ((i (+ row x)) (near (the (signed-byte 31) (max 0 (min 1000000000 (the (signed-byte 60) (+ ziz bias))))))
                                   (texel (aref tex-data (logior (logand 63 (ash zu -16)) (ash (logand 63 (ash zv -16)) 6)))))
                              (when (and (> texel 0) (>= near (aref depths i)))
                                (let ((mist (max 0 (min 256 (ash zf -16)))))
                                  (declare (type (integer 0 256) mist))
                                  (flet ((light (v f)
                                           (declare (type (signed-byte 60) v) (type (integer 0 255) f))
                                           (let ((lit (min 255 (ash (* texel (the (integer 0 255) (max 0 (min 255 (ash v -16))))) -7))))
                                             (declare (type (integer 0 255) lit))
                                             (if (eq mode :add)
                                                 (ash (* lit (- 256 mist)) -8)
                                                 (ash (+ (* lit (- 256 mist)) (* f mist)) -8)))))
                                    (declare (inline light))
                                    (let ((pr (light zr fr)) (pg (light zg fg)) (pb (light zb fb)))
                                      (declare (type (integer 0 255) pr pg pb))
                                      (case mode
                                        (:solid (setf (aref depths i) near (aref pixels i) (pack-15bit x y pr pg pb)))
                                        (t (let* ((old (aref pixels i)) (a (if (eq mode :add) 256 (min 256 (ash (* alpha texel) -7))))
                                                  (keep (if (eq mode :add) 256 (- 256 a))))
                                             (declare (type (integer 0 256) a keep))
                                             (flet ((mix (new shift)
                                                      (declare (type (integer 0 255) new) (type (integer -16 0) shift))
                                                      (min 255 (ash (+ (* a new) (* keep (logand 255 (ash old shift)))) -8))))
                                               (setf (aref pixels i) (pack-15bit x y (mix pr -16) (mix pg -8) (mix pb 0)))))))))))
                              (incf ziz iz/x) (incf zu u/x) (incf zv v/x) (incf zr r/x) (incf zg g/x) (incf zb b*/x) (incf zf fogged/x))))))))))
            nil))))))

(defun sort-gpu-triangles (s)
  "O(N) zero-allocation 2-pass stable 16-bit LSB radix sort back-to-front (largest Z first)."
  (declare (type surface s) (optimize speed (safety 0)))
  (let ((n (surface-tri-count s)))
    (declare (type (integer 0 200000) n))
    (when (zerop n) (return-from sort-gpu-triangles 0))
    (let ((keys (the (simple-array (unsigned-byte 16) (*)) (surface-tri-keys s)))
          (ord  (the (simple-array fixnum (*)) (surface-tri-order s)))
          (tmp  (the (simple-array fixnum (*)) (surface-tri-order-tmp s)))
          (cnt  (the (simple-array fixnum (256)) (surface-radix-cnt s)))
          (src  (the floats (surface-tri-verts s)))
          (dst  (the floats (surface-sorted-verts s))))
      ;; Pass 1: low 8 bits (0..255) -> TMP
      (dotimes (b 256) (setf (aref cnt b) 0))
      (dotimes (i n)
        (let ((b (logand (aref keys i) #xff)))
          (incf (aref cnt b))))
      (let ((sum 0))
        (declare (type fixnum sum))
        (dotimes (b 256)
          (let ((c (aref cnt b)))
            (setf (aref cnt b) sum)
            (incf sum c))))
      (dotimes (i n)
        (let* ((b (logand (aref keys i) #xff))
               (pos (aref cnt b)))
          (setf (aref tmp pos) i
                (aref cnt b) (1+ pos))))
      ;; Pass 2: high 8 bits (0..255) -> ORD
      (dotimes (b 256) (setf (aref cnt b) 0))
      (dotimes (i n)
        (let ((b (ash (aref keys (aref tmp i)) -8)))
          (incf (aref cnt b))))
      (let ((sum 0))
        (declare (type fixnum sum))
        (dotimes (b 256)
          (let ((c (aref cnt b)))
            (setf (aref cnt b) sum)
            (incf sum c))))
      (dotimes (i n)
        (let* ((idx (aref tmp i))
               (b (ash (aref keys idx) -8))
               (pos (aref cnt b)))
          (setf (aref ord pos) idx
                (aref cnt b) (1+ pos))))
      ;; Pack sorted triangles contiguously into SORTED-VERTS
      (let ((tri-floats (* 3 +gpu-vfloats+)))
        (declare (type fixnum tri-floats))
        (dotimes (i n)
          (let ((so (* (aref ord i) tri-floats))
                (doff (* i tri-floats)))
            (declare (type fixnum so doff))
            (dotimes (k tri-floats)
              (setf (aref dst (+ doff k)) (aref src (+ so k)))))))
      (* n 3))))

(defun %polygon (s texture mode alpha bias)
  (declare (type surface s) (type texture texture) (type symbol mode) (type fixnum alpha bias) (optimize speed (safety 0)))
  (let* ((in (surface-in s))
         (cnt (surface-count s))
         (all-in t))
    (declare (type floats in) (type (integer 0 16) cnt))
    (loop for k of-type fixnum from 2 by +stride+ repeat cnt do
      (when (<= (aref in k) +near+)
        (setf all-in nil)
        (return)))
    (multiple-value-bind (n c) (if all-in (values cnt in) (clip-near s))
      (declare (type (integer 0 13) n) (type floats c))
      (when (>= n 3)
        (let ((focal (surface-focal s))
              (cx (surface-half-w s))
              (cy (surface-centre s))
              (snap-p (surface-snap-p s))
              (gpu-p (surface-gpu-mode-p s)))
          (declare (type f focal cx cy))
          (if gpu-p
              ;; Fast GPU collector path: fused projection/NDC/RGB-scale + polygon frustum cull + inlined fan emit!
              (let ((min-x 1f9) (max-x -1f9) (min-y 1f9) (max-y -1f9)
                    (fw (surface-fw s)) (fh (surface-fh s))
                    (inv-w (surface-inv-w s)) (inv-h (surface-inv-h s)))
                (declare (type f min-x max-x min-y max-y fw fh inv-w inv-h))
                (if snap-p
                    (loop for k of-type fixnum from 0 by +stride+ repeat n do
                      (let* ((depth (aref c (+ k 2))) (scale (/ focal depth))
                             (rsx (max -20000f0 (min 20000f0 (+ cx (* (aref c k) scale)))))
                             (rsy (max -20000f0 (min 20000f0 (- cy (* (aref c (+ k 1)) scale)))))
                             (sx (float (the (signed-byte 32)
                                             (truncate (the (single-float -20001f0 20001f0)
                                                            (if (>= rsx 0f0) (+ rsx 0.5f0) (- rsx 0.5f0)))))
                                        1f0))
                             (sy (float (the (signed-byte 32)
                                             (truncate (the (single-float -20001f0 20001f0)
                                                            (if (>= rsy 0f0) (+ rsy 0.5f0) (- rsy 0.5f0)))))
                                        1f0)))
                        (declare (type f depth scale rsx rsy sx sy))
                        (when (< sx min-x) (setf min-x sx))
                        (when (> sx max-x) (setf max-x sx))
                        (when (< sy min-y) (setf min-y sy))
                        (when (> sy max-y) (setf max-y sy))
                        (setf (aref c k) (- (* sx inv-w) 1f0)
                              (aref c (+ k 1)) (- 1f0 (* sy inv-h))
                              (aref c (+ k 5)) (* (aref c (+ k 5)) 0.003921569f0)
                              (aref c (+ k 6)) (* (aref c (+ k 6)) 0.003921569f0)
                              (aref c (+ k 7)) (* (aref c (+ k 7)) 0.003921569f0)
                              (aref c (+ k 8)) (* (aref c (+ k 8)) 0.00390625f0))))
                    (loop for k of-type fixnum from 0 by +stride+ repeat n do
                      (let* ((depth (aref c (+ k 2))) (scale (/ focal depth))
                             (sx (max -20000f0 (min 20000f0 (+ cx (* (aref c k) scale)))))
                             (sy (max -20000f0 (min 20000f0 (- cy (* (aref c (+ k 1)) scale))))))
                        (declare (type f depth scale sx sy))
                        (when (< sx min-x) (setf min-x sx))
                        (when (> sx max-x) (setf max-x sx))
                        (when (< sy min-y) (setf min-y sy))
                        (when (> sy max-y) (setf max-y sy))
                        (setf (aref c k) (- (* sx inv-w) 1f0)
                              (aref c (+ k 1)) (- 1f0 (* sy inv-h))
                              (aref c (+ k 5)) (* (aref c (+ k 5)) 0.003921569f0)
                              (aref c (+ k 6)) (* (aref c (+ k 6)) 0.003921569f0)
                              (aref c (+ k 7)) (* (aref c (+ k 7)) 0.003921569f0)
                              (aref c (+ k 8)) (* (aref c (+ k 8)) 0.00390625f0)))))
                ;; Whole-polygon viewport frustum cull before tri emission!
                (when (or (< max-x 0f0) (> min-x fw) (< max-y 0f0) (> min-y fh))
                  (return-from %polygon t))
                ;; Emit fan triangles inline with hoisted surface state, inside-viewport fast path & incremental vertex base!
                (let* ((idx (surface-tri-count s))
                       (base (* idx 3 +gpu-vfloats+))
                       (inside-p (and (>= min-x 0f0) (<= max-x fw) (>= min-y 0f0) (<= max-y fh)))
                       (tv (the floats (surface-tri-verts s)))
                       (tk (the (simple-array (unsigned-byte 16) (*)) (surface-tri-keys s)))
                       (af (* (float alpha 1f0) 0.00390625f0))
                       (tf (float (texture-id texture) 1f0))
                       (mf (cond ((eq mode :add) 2f0) ((eq mode :mix) 1f0) (t 0f0)))
                       (zb-off (- (surface-z-bias s) (* 0.00025f0 (float bias 1f0))))
                       (x0 (aref c 0)) (y0 (aref c 1)) (z0 (aref c 2))
                       (u0 (aref c 3)) (v0 (aref c 4)) (r0 (aref c 5))
                       (g0 (aref c 6)) (b0 (aref c 7)) (f0 (aref c 8)))
                  (declare (type fixnum idx base) (type f af tf mf zb-off x0 y0 z0 u0 v0 r0 g0 b0 f0))
                  (loop for i of-type fixnum from 1 below (1- n) do
                    (when (< idx +gpu-max-tris+)
                      (let* ((bi (* i +stride+))
                             (ci (+ bi +stride+))
                             (x1 (aref c bi)) (y1 (aref c (+ bi 1)))
                             (x2 (aref c ci)) (y2 (aref c (+ ci 1))))
                        (declare (type fixnum bi ci) (type f x1 y1 x2 y2))
                        (when (or inside-p
                                  (not (or (< (max x0 x1 x2) -1f0) (> (min x0 x1 x2) 1f0)
                                           (< (max y0 y1 y2) -1f0) (> (min y0 y1 y2) 1f0))))
                          (let* ((zb (aref c (+ bi 2)))
                                 (zc (aref c (+ ci 2)))
                                 (cz (+ (* 0.33333334f0 (+ z0 zb zc)) zb-off))
                                 (qkey (max 0 (min 65535 (the (signed-byte 32)
                                                              (truncate (the (single-float -1f8 1f8) (* (+ cz 200f0) 12f0))))))))
                            (declare (type (integer 0 65535) qkey) (type f zb zc cz))
                            (setf (aref tk idx) (- 65535 qkey))
                            ;; Vertex 0 (hoisted in registers!)
                            (setf (aref tv (+ base 0))  x0
                                  (aref tv (+ base 1))  y0
                                  (aref tv (+ base 2))  z0
                                  (aref tv (+ base 3))  f0
                                  (aref tv (+ base 4))  r0
                                  (aref tv (+ base 5))  g0
                                  (aref tv (+ base 6))  b0
                                  (aref tv (+ base 7))  af
                                  (aref tv (+ base 8))  u0
                                  (aref tv (+ base 9))  v0
                                  (aref tv (+ base 10)) tf
                                  (aref tv (+ base 11)) mf
                                  ;; Vertex 1
                                  (aref tv (+ base 12)) x1
                                  (aref tv (+ base 13)) y1
                                  (aref tv (+ base 14)) zb
                                  (aref tv (+ base 15)) (aref c (+ bi 8))
                                  (aref tv (+ base 16)) (aref c (+ bi 5))
                                  (aref tv (+ base 17)) (aref c (+ bi 6))
                                  (aref tv (+ base 18)) (aref c (+ bi 7))
                                  (aref tv (+ base 19)) af
                                  (aref tv (+ base 20)) (aref c (+ bi 3))
                                  (aref tv (+ base 21)) (aref c (+ bi 4))
                                  (aref tv (+ base 22)) tf
                                  (aref tv (+ base 23)) mf
                                  ;; Vertex 2
                                  (aref tv (+ base 24)) x2
                                  (aref tv (+ base 25)) y2
                                  (aref tv (+ base 26)) zc
                                  (aref tv (+ base 27)) (aref c (+ ci 8))
                                  (aref tv (+ base 28)) (aref c (+ ci 5))
                                  (aref tv (+ base 29)) (aref c (+ ci 6))
                                  (aref tv (+ base 30)) (aref c (+ ci 7))
                                  (aref tv (+ base 31)) af
                                  (aref tv (+ base 32)) (aref c (+ ci 3))
                                  (aref tv (+ base 33)) (aref c (+ ci 4))
                                  (aref tv (+ base 34)) tf
                                  (aref tv (+ base 35)) mf)
                            (incf idx)
                            (incf base 36))))))
                  (setf (surface-tri-count s) idx)))
              ;; Software rasterizer path (headless PPM screenshots / legacy fallback)
              (progn
                (if snap-p
                    (dotimes (i n)
                      (let* ((k (* i +stride+)) (depth (aref c (+ k 2))) (scale (/ focal depth))
                             (sx (max -20000f0 (min 20000f0 (+ cx (* (aref c k) scale)))))
                             (sy (max -20000f0 (min 20000f0 (- cy (* (aref c (+ k 1)) scale))))))
                        (declare (type fixnum k) (type f depth scale sx sy))
                        (setf (aref c k)
                              (float (the (signed-byte 32)
                                          (truncate (the (single-float -20001f0 20001f0)
                                                         (if (>= sx 0f0) (+ sx 0.5f0) (- sx 0.5f0)))))
                                     1f0)
                              (aref c (+ k 1))
                              (float (the (signed-byte 32)
                                          (truncate (the (single-float -20001f0 20001f0)
                                                         (if (>= sy 0f0) (+ sy 0.5f0) (- sy 0.5f0)))))
                                     1f0)
                              (aref c (+ k 2)) (/ 1f11 depth))))
                    (dotimes (i n)
                      (let* ((k (* i +stride+)) (depth (aref c (+ k 2))) (scale (/ focal depth))
                             (sx (+ cx (* (aref c k) scale)))
                             (sy (- cy (* (aref c (+ k 1)) scale))))
                        (declare (type fixnum k) (type f depth scale sx sy))
                        (setf (aref c k) (max -20000f0 (min 20000f0 sx))
                              (aref c (+ k 1)) (max -20000f0 (min 20000f0 sy))
                              (aref c (+ k 2)) (/ 1f11 depth)))))
                (let ((tdata (texture-data texture)))
                  (loop for i of-type fixnum from 1 below (1- n)
                        do (fill-triangle s c 0 (* i +stride+) (* (1+ i) +stride+) tdata mode alpha bias)))))
          t)))))

(defun polygon (s texture &key (mode :solid) (alpha 256) (bias 0))
  (%polygon s texture mode alpha bias))

(defmacro f32 (x)
  `(let ((v ,x))
     (cond ((typep v 'single-float) (the single-float v))
           ((typep v 'fixnum) (float (the fixnum v) 1f0))
           ((typep v 'double-float) (float (the double-float v) 1f0))
           (t (locally (declare (optimize (speed 1) (safety 1))) (float v 1f0))))))

(defun sprite (s texture x y z size r g b &key (mode :mix) (alpha 220) (bias 120000))
  (declare (type surface s) (type texture texture) (type symbol mode) (type fixnum r g b alpha bias)
           (optimize speed (safety 0)))
  (let* ((fx (f32 x)) (fy (f32 y)) (fz (f32 z))
         (h (* 0.5f0 (f32 size)))
         (v (surface-view s)))
    (declare (type floats v) (type f fx fy fz h))
    ;; Direct GPU VBO billboard fast-path (center transform ONCE + zero-div frustum pre-cull, 0 B/frame!)
    (when (surface-gpu-mode-p s)
      (let* ((dx (- fx (aref v 0))) (dy (- fy (aref v 1))) (dz (- fz (aref v 2)))
             (cd (+ (* dx (aref v 3)) (* dy (aref v 4)) (* dz (aref v 5)))))
        (declare (type f dx dy dz cd))
        (when (> cd +near+)
          (let* ((cvx (+ (* dx (aref v 6)) (* dy (aref v 7))))
                 (cvy (+ (* dx (aref v 9)) (* dy (aref v 10)) (* dz (aref v 11))))
                 (limx (* cd (surface-frust-x s)))
                 (limy (* cd (surface-frust-y s))))
            (declare (type f cvx cvy limx limy))
            (when (or (> (- cvx h) limx) (< (+ cvx h) (- limx))
                      (> (- cvy h) limy) (< (+ cvy h) (- limy)))
              (return-from sprite nil))
            (let* ((focal (surface-focal s)) (cx (surface-half-w s)) (cy (surface-centre s))
                   (inv-w (surface-inv-w s)) (inv-h (surface-inv-h s))
                   (sc (/ focal cd))
                   (hs (* h sc))
                   (rsx0 (max -20000f0 (min 20000f0 (+ cx (* cvx sc) (- hs)))))
                   (rsx1 (max -20000f0 (min 20000f0 (+ cx (* cvx sc) hs))))
                   (rsy0 (max -20000f0 (min 20000f0 (- cy (* cvy sc) hs))))
                   (rsy1 (max -20000f0 (min 20000f0 (- cy (* cvy sc) (- hs)))))
                   (snap-p (surface-snap-p s))
                   (sx0 (if snap-p (float (- (the (signed-byte 32) (truncate (the (single-float 0f0 40001f0) (+ rsx0 20000.5f0)))) 20000) 1f0) rsx0))
                   (sx1 (if snap-p (float (- (the (signed-byte 32) (truncate (the (single-float 0f0 40001f0) (+ rsx1 20000.5f0)))) 20000) 1f0) rsx1))
                   (sy0 (if snap-p (float (- (the (signed-byte 32) (truncate (the (single-float 0f0 40001f0) (+ rsy0 20000.5f0)))) 20000) 1f0) rsy0))
                   (sy1 (if snap-p (float (- (the (signed-byte 32) (truncate (the (single-float 0f0 40001f0) (+ rsy1 20000.5f0)))) 20000) 1f0) rsy1))
                   (fw (surface-fw s)) (fh (surface-fh s)))
              (declare (type f focal cx cy inv-w inv-h sc hs rsx0 rsx1 rsy0 rsy1 sx0 sx1 sy0 sy1 fw fh))
              (when (or (< sx1 0f0) (> sx0 fw) (< sy1 0f0) (> sy0 fh))
                (return-from sprite nil))
              (let ((idx (surface-tri-count s)))
                (declare (type fixnum idx))
                (when (<= (+ idx 2) +gpu-max-tris+)
                  (let* ((nx0 (- (* sx0 inv-w) 1f0)) (nx1 (- (* sx1 inv-w) 1f0))
                         (ny0 (- 1f0 (* sy0 inv-h))) (ny1 (- 1f0 (* sy1 inv-h)))
                         (fog (surface-fog s))
                         (fg0 (max 0f0 (min 1f0 (* (- cd (aref fog 3)) (surface-fog-inv-n s)))))
                         (rf (* (float r 1f0) 0.003921569f0))
                         (gf (* (float g 1f0) 0.003921569f0))
                         (bf (* (float b 1f0) 0.003921569f0))
                         (af (* (float alpha 1f0) 0.00390625f0))
                         (tf (float (texture-id texture) 1f0))
                         (mf (cond ((eq mode :add) 2f0) ((eq mode :mix) 1f0) (t 0f0)))
                         (cz (+ cd (surface-z-bias s) (- (if (plusp bias) 40f0 0f0))))
                         (qk (max 0 (min 65535 (the (signed-byte 32) (truncate (the (single-float -1f8 1f8) (* (+ cz 200f0) 12f0)))))))
                         (key (- 65535 qk))
                         (tv (the floats (surface-tri-verts s)))
                         (tk (the (simple-array (unsigned-byte 16) (*)) (surface-tri-keys s)))
                         (b0 (* idx 36))
                         (b1 (+ b0 36)))
                    (declare (type f nx0 nx1 ny0 ny1 fg0 rf gf bf af tf mf cz)
                             (type (integer 0 65535) qk key)
                             (type fixnum b0 b1)
                             (type floats fog))
                    (setf (aref tk idx) key
                          (aref tv (+ b0 0))  nx0 (aref tv (+ b0 1))  ny0 (aref tv (+ b0 2))  cd
                          (aref tv (+ b0 3))  fg0 (aref tv (+ b0 4))  rf  (aref tv (+ b0 5))  gf
                          (aref tv (+ b0 6))  bf  (aref tv (+ b0 7))  af  (aref tv (+ b0 8))  0f0
                          (aref tv (+ b0 9))  0f0 (aref tv (+ b0 10)) tf  (aref tv (+ b0 11)) mf
                          (aref tv (+ b0 12)) nx1 (aref tv (+ b0 13)) ny0 (aref tv (+ b0 14)) cd
                          (aref tv (+ b0 15)) fg0 (aref tv (+ b0 16)) rf  (aref tv (+ b0 17)) gf
                          (aref tv (+ b0 18)) bf  (aref tv (+ b0 19)) af  (aref tv (+ b0 20)) 63.9f0
                          (aref tv (+ b0 21)) 0f0 (aref tv (+ b0 22)) tf  (aref tv (+ b0 23)) mf
                          (aref tv (+ b0 24)) nx1 (aref tv (+ b0 25)) ny1 (aref tv (+ b0 26)) cd
                          (aref tv (+ b0 27)) fg0 (aref tv (+ b0 28)) rf  (aref tv (+ b0 29)) gf
                          (aref tv (+ b0 30)) bf  (aref tv (+ b0 31)) af  (aref tv (+ b0 32)) 63.9f0
                          (aref tv (+ b0 33)) 63.9f0 (aref tv (+ b0 34)) tf (aref tv (+ b0 35)) mf
                          (aref tk (1+ idx)) key
                          (aref tv (+ b1 0))  nx0 (aref tv (+ b1 1))  ny0 (aref tv (+ b1 2))  cd
                          (aref tv (+ b1 3))  fg0 (aref tv (+ b1 4))  rf  (aref tv (+ b1 5))  gf
                          (aref tv (+ b1 6))  bf  (aref tv (+ b1 7))  af  (aref tv (+ b1 8))  0f0
                          (aref tv (+ b1 9))  0f0 (aref tv (+ b1 10)) tf  (aref tv (+ b1 11)) mf
                          (aref tv (+ b1 12)) nx1 (aref tv (+ b1 13)) ny1 (aref tv (+ b1 14)) cd
                          (aref tv (+ b1 15)) fg0 (aref tv (+ b1 16)) rf  (aref tv (+ b1 17)) gf
                          (aref tv (+ b1 18)) bf  (aref tv (+ b1 19)) af  (aref tv (+ b1 20)) 63.9f0
                          (aref tv (+ b1 21)) 63.9f0 (aref tv (+ b1 22)) tf (aref tv (+ b1 23)) mf
                          (aref tv (+ b1 24)) nx0 (aref tv (+ b1 25)) ny1 (aref tv (+ b1 26)) cd
                          (aref tv (+ b1 27)) fg0 (aref tv (+ b1 28)) rf  (aref tv (+ b1 29)) gf
                          (aref tv (+ b1 30)) bf  (aref tv (+ b1 31)) af  (aref tv (+ b1 32)) 0f0
                          (aref tv (+ b1 33)) 63.9f0 (aref tv (+ b1 34)) tf (aref tv (+ b1 35)) mf
                          (surface-tri-count s) (+ idx 2)))))
              (return-from sprite t))))))
    (let ((fr (float r 1f0)) (fg (float g 1f0)) (fb (float b 1f0))
          (rx (* h (aref v 6))) (ry (* h (aref v 7)))
          (ux (* h (aref v 9))) (uy (* h (aref v 10))) (uz (* h (aref v 11))))
      (declare (type f fr fg fb rx ry ux uy uz))
      (with-corners (s)
        (corner s (+ (- fx rx) ux) (+ (- fy ry) uy) (+ fz uz) 0f0 0f0 fr fg fb)
        (corner s (+ fx rx ux) (+ fy ry uy) (+ fz uz) 63.9f0 0f0 fr fg fb)
        (corner s (- (+ fx rx) ux) (- (+ fy ry) uy) (- fz uz) 63.9f0 63.9f0 fr fg fb)
        (corner s (- fx rx ux) (- fy ry uy) (- fz uz) 0f0 63.9f0 fr fg fb))
      (%polygon s texture mode alpha bias))))

(defun streak (s texture ax ay az bx by bz wide-a wide-b r g b &key (mode :add) (alpha 256))
  (declare (type surface s) (type texture texture) (type symbol mode) (type fixnum r g b alpha)
           (optimize speed (safety 0)))
  (let* ((ax (f32 ax)) (ay (f32 ay)) (az (f32 az))
         (bx (f32 bx)) (by (f32 by)) (bz (f32 bz))
         (wa (f32 wide-a)) (wb (f32 wide-b))
         (v (surface-view s))
         (dx (- bx ax)) (dy (- by ay)) (dz (- bz az))
         (ex (- ax (aref v 0))) (ey (- ay (aref v 1))) (ez (- az (aref v 2)))
         (sx (- (* dy ez) (* dz ey))) (sy (- (* dz ex) (* dx ez))) (sz (- (* dx ey) (* dy ex)))
         (len2 (+ (* sx sx) (* sy sy) (* sz sz)))
         (len (if (> len2 1f0) (sqrt (the (single-float 0f0) len2)) 1f0))
         (inv2 (/ 0.5f0 len))
         (a (* wa inv2)) (b* (* wb inv2))
         (ax1 (+ ax (* a sx))) (ay1 (+ ay (* a sy))) (az1 (+ az (* a sz)))
         (bx1 (+ bx (* b* sx))) (by1 (+ by (* b* sy))) (bz1 (+ bz (* b* sz)))
         (bx2 (- bx (* b* sx))) (by2 (- by (* b* sy))) (bz2 (- bz (* b* sz)))
         (ax2 (- ax (* a sx))) (ay2 (- ay (* a sy))) (az2 (- az (* a sz))))
    (declare (type floats v)
             (type f ax ay az bx by bz wa wb dx dy dz ex ey ez sx sy sz len2 len inv2 a b*
                   ax1 ay1 az1 bx1 by1 bz1 bx2 by2 bz2 ax2 ay2 az2))
    (when (surface-gpu-mode-p s)
      ;; Direct view-space -> GPU VBO fast-path (bypasses surface-in & %polygon, 100% bit-exact!)
      (let* ((v0 (aref v 0)) (v1 (aref v 1)) (v2 (aref v 2))
             (v3 (aref v 3)) (v4 (aref v 4)) (v5 (aref v 5))
             (v6 (aref v 6)) (v7 (aref v 7))
             (v9 (aref v 9)) (v10 (aref v 10)) (v11 (aref v 11))
             (p0x (- ax1 v0)) (p0y (- ay1 v1)) (p0z (- az1 v2))
             (d0 (+ (* p0x v3) (* p0y v4) (* p0z v5)))
             (p1x (- bx1 v0)) (p1y (- by1 v1)) (p1z (- bz1 v2))
             (d1 (+ (* p1x v3) (* p1y v4) (* p1z v5)))
             (p2x (- bx2 v0)) (p2y (- by2 v1)) (p2z (- bz2 v2))
             (d2 (+ (* p2x v3) (* p2y v4) (* p2z v5)))
             (p3x (- ax2 v0)) (p3y (- ay2 v1)) (p3z (- az2 v2))
             (d3 (+ (* p3x v3) (* p3y v4) (* p3z v5))))
        (declare (type f v0 v1 v2 v3 v4 v5 v6 v7 v9 v10 v11
                       p0x p0y p0z d0 p1x p1y p1z d1 p2x p2y p2z d2 p3x p3y p3z d3))
        (when (and (> d0 +near+) (> d1 +near+) (> d2 +near+) (> d3 +near+))
          (let* ((x0 (+ (* p0x v6) (* p0y v7)))
                 (y0 (+ (* p0x v9) (* p0y v10) (* p0z v11)))
                 (x1 (+ (* p1x v6) (* p1y v7)))
                 (y1 (+ (* p1x v9) (* p1y v10) (* p1z v11)))
                 (x2 (+ (* p2x v6) (* p2y v7)))
                 (y2 (+ (* p2x v9) (* p2y v10) (* p2z v11)))
                 (x3 (+ (* p3x v6) (* p3y v7)))
                 (y3 (+ (* p3x v9) (* p3y v10) (* p3z v11)))
                 (maxd (max d0 d1 d2 d3))
                 (limx (* maxd (surface-frust-x s)))
                 (limy (* maxd (surface-frust-y s))))
            (declare (type f x0 y0 x1 y1 x2 y2 x3 y3 maxd limx limy))
            (when (or (> (min x0 x1 x2 x3) limx) (< (max x0 x1 x2 x3) (- limx))
                      (> (min y0 y1 y2 y3) limy) (< (max y0 y1 y2 y3) (- limy)))
              (return-from streak nil))
            (let* ((focal (surface-focal s)) (cx (surface-half-w s)) (cy (surface-centre s))
                 (fw (surface-fw s)) (fh (surface-fh s))
                 (inv-w (surface-inv-w s)) (inv-h (surface-inv-h s))
                 (snap-p (surface-snap-p s))
                 (s0 (/ focal d0)) (s1 (/ focal d1)) (s2 (/ focal d2)) (s3 (/ focal d3))
                 (rsx0 (max -20000f0 (min 20000f0 (+ cx (* x0 s0)))))
                 (rsy0 (max -20000f0 (min 20000f0 (- cy (* y0 s0)))))
                 (rsx1 (max -20000f0 (min 20000f0 (+ cx (* x1 s1)))))
                 (rsy1 (max -20000f0 (min 20000f0 (- cy (* y1 s1)))))
                 (rsx2 (max -20000f0 (min 20000f0 (+ cx (* x2 s2)))))
                 (rsy2 (max -20000f0 (min 20000f0 (- cy (* y2 s2)))))
                 (rsx3 (max -20000f0 (min 20000f0 (+ cx (* x3 s3)))))
                 (rsy3 (max -20000f0 (min 20000f0 (- cy (* y3 s3)))))
                 (sx0 (if snap-p (float (the (signed-byte 32) (truncate (the (single-float -20001f0 20001f0) (if (>= rsx0 0f0) (+ rsx0 0.5f0) (- rsx0 0.5f0))))) 1f0) rsx0))
                 (sy0 (if snap-p (float (the (signed-byte 32) (truncate (the (single-float -20001f0 20001f0) (if (>= rsy0 0f0) (+ rsy0 0.5f0) (- rsy0 0.5f0))))) 1f0) rsy0))
                 (sx1 (if snap-p (float (the (signed-byte 32) (truncate (the (single-float -20001f0 20001f0) (if (>= rsx1 0f0) (+ rsx1 0.5f0) (- rsx1 0.5f0))))) 1f0) rsx1))
                 (sy1 (if snap-p (float (the (signed-byte 32) (truncate (the (single-float -20001f0 20001f0) (if (>= rsy1 0f0) (+ rsy1 0.5f0) (- rsy1 0.5f0))))) 1f0) rsy1))
                 (sx2 (if snap-p (float (the (signed-byte 32) (truncate (the (single-float -20001f0 20001f0) (if (>= rsx2 0f0) (+ rsx2 0.5f0) (- rsx2 0.5f0))))) 1f0) rsx2))
                 (sy2 (if snap-p (float (the (signed-byte 32) (truncate (the (single-float -20001f0 20001f0) (if (>= rsy2 0f0) (+ rsy2 0.5f0) (- rsy2 0.5f0))))) 1f0) rsy2))
                 (sx3 (if snap-p (float (the (signed-byte 32) (truncate (the (single-float -20001f0 20001f0) (if (>= rsx3 0f0) (+ rsx3 0.5f0) (- rsx3 0.5f0))))) 1f0) rsx3))
                 (sy3 (if snap-p (float (the (signed-byte 32) (truncate (the (single-float -20001f0 20001f0) (if (>= rsy3 0f0) (+ rsy3 0.5f0) (- rsy3 0.5f0))))) 1f0) rsy3))
                 (min-x (min sx0 sx1 sx2 sx3)) (max-x (max sx0 sx1 sx2 sx3))
                 (min-y (min sy0 sy1 sy2 sy3)) (max-y (max sy0 sy1 sy2 sy3)))
            (declare (type f focal cx cy fw fh inv-w inv-h s0 s1 s2 s3
                           rsx0 rsy0 rsx1 rsy1 rsx2 rsy2 rsx3 rsy3
                           sx0 sy0 sx1 sy1 sx2 sy2 sx3 sy3 min-x max-x min-y max-y))
            (unless (or (< max-x 0f0) (> min-x fw) (< max-y 0f0) (> min-y fh))
              (let* ((fog (surface-fog s)) (fstart (aref fog 3)) (finv (aref fog 5))
                     (nx0 (- (* sx0 inv-w) 1f0)) (ny0 (- 1f0 (* sy0 inv-h)))
                     (nx1 (- (* sx1 inv-w) 1f0)) (ny1 (- 1f0 (* sy1 inv-h)))
                     (nx2 (- (* sx2 inv-w) 1f0)) (ny2 (- 1f0 (* sy2 inv-h)))
                     (nx3 (- (* sx3 inv-w) 1f0)) (ny3 (- 1f0 (* sy3 inv-h)))
                     (rf (* (float r 1f0) 0.003921569f0))
                     (gf (* (float g 1f0) 0.003921569f0))
                     (bf (* (float b 1f0) 0.003921569f0))
                     (af (* (float alpha 1f0) 0.00390625f0))
                     (tf (float (texture-id texture) 1f0))
                     (mf (cond ((eq mode :add) 2f0) ((eq mode :mix) 1f0) (t 0f0)))
                     (zb-off (- (surface-z-bias s) 40f0))
                     (f0 (* (max 0f0 (min 256f0 (* (- d0 fstart) finv))) 0.00390625f0))
                     (f1 (* (max 0f0 (min 256f0 (* (- d1 fstart) finv))) 0.00390625f0))
                     (f2 (* (max 0f0 (min 256f0 (* (- d2 fstart) finv))) 0.00390625f0))
                     (f3 (* (max 0f0 (min 256f0 (* (- d3 fstart) finv))) 0.00390625f0))
                     (idx (surface-tri-count s))
                     (inside-p (and (>= min-x 0f0) (<= max-x fw) (>= min-y 0f0) (<= max-y fh)))
                     (tv (the floats (surface-tri-verts s)))
                     (tk (the (simple-array (unsigned-byte 16) (*)) (surface-tri-keys s))))
                (declare (type floats fog)
                         (type f fstart finv nx0 ny0 nx1 ny1 nx2 ny2 nx3 ny3 rf gf bf af tf mf zb-off f0 f1 f2 f3)
                         (type fixnum idx))
                (when (and (< idx +gpu-max-tris+)
                           (or inside-p
                               (not (or (< (max nx0 nx1 nx2) -1f0) (> (min nx0 nx1 nx2) 1f0)
                                        (< (max ny0 ny1 ny2) -1f0) (> (min ny0 ny1 ny2) 1f0)))))
                  (let* ((base (* idx 36))
                         (cz (+ (* 0.33333334f0 (+ d0 d1 d2)) zb-off))
                         (qk (max 0 (min 65535 (the (signed-byte 32) (truncate (the (single-float -1f8 1f8) (* (+ cz 200f0) 12f0))))))))
                    (declare (type fixnum base) (type (integer 0 65535) qk) (type f cz))
                    (setf (aref tk idx) (- 65535 qk)
                          (aref tv (+ base 0))  nx0 (aref tv (+ base 1))  ny0 (aref tv (+ base 2))  d0
                          (aref tv (+ base 3))  f0  (aref tv (+ base 4))  rf  (aref tv (+ base 5))  gf
                          (aref tv (+ base 6))  bf  (aref tv (+ base 7))  af  (aref tv (+ base 8))  0f0
                          (aref tv (+ base 9))  0f0 (aref tv (+ base 10)) tf  (aref tv (+ base 11)) mf
                          (aref tv (+ base 12)) nx1 (aref tv (+ base 13)) ny1 (aref tv (+ base 14)) d1
                          (aref tv (+ base 15)) f1  (aref tv (+ base 16)) rf  (aref tv (+ base 17)) gf
                          (aref tv (+ base 18)) bf  (aref tv (+ base 19)) af  (aref tv (+ base 20)) 63.9f0
                          (aref tv (+ base 21)) 0f0 (aref tv (+ base 22)) tf  (aref tv (+ base 23)) mf
                          (aref tv (+ base 24)) nx2 (aref tv (+ base 25)) ny2 (aref tv (+ base 26)) d2
                          (aref tv (+ base 27)) f2  (aref tv (+ base 28)) rf  (aref tv (+ base 29)) gf
                          (aref tv (+ base 30)) bf  (aref tv (+ base 31)) af  (aref tv (+ base 32)) 63.9f0
                          (aref tv (+ base 33)) 63.9f0 (aref tv (+ base 34)) tf (aref tv (+ base 35)) mf)
                    (incf idx)))
                (when (and (< idx +gpu-max-tris+)
                           (or inside-p
                               (not (or (< (max nx0 nx2 nx3) -1f0) (> (min nx0 nx2 nx3) 1f0)
                                        (< (max ny0 ny2 ny3) -1f0) (> (min ny0 ny2 ny3) 1f0)))))
                  (let* ((base (* idx 36))
                         (cz (+ (* 0.33333334f0 (+ d0 d2 d3)) zb-off))
                         (qk (max 0 (min 65535 (the (signed-byte 32) (truncate (the (single-float -1f8 1f8) (* (+ cz 200f0) 12f0))))))))
                    (declare (type fixnum base) (type (integer 0 65535) qk) (type f cz))
                    (setf (aref tk idx) (- 65535 qk)
                          (aref tv (+ base 0))  nx0 (aref tv (+ base 1))  ny0 (aref tv (+ base 2))  d0
                          (aref tv (+ base 3))  f0  (aref tv (+ base 4))  rf  (aref tv (+ base 5))  gf
                          (aref tv (+ base 6))  bf  (aref tv (+ base 7))  af  (aref tv (+ base 8))  0f0
                          (aref tv (+ base 9))  0f0 (aref tv (+ base 10)) tf  (aref tv (+ base 11)) mf
                          (aref tv (+ base 12)) nx2 (aref tv (+ base 13)) ny2 (aref tv (+ base 14)) d2
                          (aref tv (+ base 15)) f2  (aref tv (+ base 16)) rf  (aref tv (+ base 17)) gf
                          (aref tv (+ base 18)) bf  (aref tv (+ base 19)) af  (aref tv (+ base 20)) 63.9f0
                          (aref tv (+ base 21)) 63.9f0 (aref tv (+ base 22)) tf (aref tv (+ base 23)) mf
                          (aref tv (+ base 24)) nx3 (aref tv (+ base 25)) ny3 (aref tv (+ base 26)) d3
                          (aref tv (+ base 27)) f3  (aref tv (+ base 28)) rf  (aref tv (+ base 29)) gf
                          (aref tv (+ base 30)) bf  (aref tv (+ base 31)) af  (aref tv (+ base 32)) 0f0
                          (aref tv (+ base 33)) 63.9f0 (aref tv (+ base 34)) tf (aref tv (+ base 35)) mf)
                    (incf idx)))
                (setf (surface-tri-count s) idx))))
            (return-from streak t)))))
    ;; Software / near-clip fallback
    (let ((fr (float r 1f0)) (fg (float g 1f0)) (fb (float b 1f0)))
      (declare (type f fr fg fb))
      (with-corners (s)
        (corner s ax1 ay1 az1 0f0 0f0 fr fg fb)
        (corner s bx1 by1 bz1 63.9f0 0f0 fr fg fb)
        (corner s bx2 by2 bz2 63.9f0 63.9f0 fr fg fb)
        (corner s ax2 ay2 az2 0f0 63.9f0 fr fg fb))
      (%polygon s texture mode alpha 160000))))

;;; ==================== CHUNKY LOW-POLY 3D PRIMITIVES ====================
(declaim (inline %draw-quad-solid))
(defun %draw-quad-solid (s tex x0 y0 z0 x1 y1 z1 x2 y2 z2 x3 y3 z3 r g b)
  (declare (type surface s) (type texture tex)
           (type f x0 y0 z0 x1 y1 z1 x2 y2 z2 x3 y3 z3)
           (type fixnum r g b)
           (optimize speed (safety 0)))
  (let ((fr (float r 1f0)) (fg (float g 1f0)) (fb (float b 1f0)))
    (with-corners (s)
      (corner s x0 y0 z0 0f0 0f0 fr fg fb)
      (corner s x1 y1 z1 63.9f0 0f0 fr fg fb)
      (corner s x2 y2 z2 63.9f0 63.9f0 fr fg fb)
      (corner s x3 y3 z3 0f0 63.9f0 fr fg fb))
    (%polygon s tex :solid 256 0)))

(defun draw-quad (s tex x0 y0 z0 x1 y1 z1 x2 y2 z2 x3 y3 z3 r g b &key (mode :solid) (alpha 256) (bias 0))
  (declare (type surface s) (type texture tex) (type symbol mode) (type fixnum r g b alpha bias)
           (optimize speed (safety 0)))
  (let ((fx0 (f32 x0)) (fy0 (f32 y0)) (fz0 (f32 z0))
        (fx1 (f32 x1)) (fy1 (f32 y1)) (fz1 (f32 z1))
        (fx2 (f32 x2)) (fy2 (f32 y2)) (fz2 (f32 z2))
        (fx3 (f32 x3)) (fy3 (f32 y3)) (fz3 (f32 z3))
        (fr (float r 1f0)) (fg (float g 1f0)) (fb (float b 1f0)))
    (declare (type f fx0 fy0 fz0 fx1 fy1 fz1 fx2 fy2 fz2 fx3 fy3 fz3 fr fg fb))
    (with-corners (s)
      (corner s fx0 fy0 fz0 0f0 0f0 fr fg fb)
      (corner s fx1 fy1 fz1 63.9f0 0f0 fr fg fb)
      (corner s fx2 fy2 fz2 63.9f0 63.9f0 fr fg fb)
      (corner s fx3 fy3 fz3 0f0 63.9f0 fr fg fb))
    (%polygon s tex mode alpha bias)))

(declaim (inline %emit-solid-quad-gpu %emit-solid-tri-gpu))
(defun %emit-solid-quad-gpu (s tex x0 y0 d0 x1 y1 d1 x2 y2 d2 x3 y3 d3 r g b)
  "Direct view-space -> GPU VBO fast-path for uniform-color :solid quads (bypasses surface-in traffic!)."
  (declare (type surface s) (type texture tex)
           (type f x0 y0 d0 x1 y1 d1 x2 y2 d2 x3 y3 d3)
           (type fixnum r g b)
           (optimize speed (safety 0)))
  (let* ((fog (surface-fog s))
         (fstart (aref fog 3)) (finv (aref fog 5)))
    (declare (type floats fog) (type f fstart finv))
    (if (and (surface-gpu-mode-p s) (> d0 +near+) (> d1 +near+) (> d2 +near+) (> d3 +near+))
        (let* ((focal (surface-focal s)) (cx (surface-half-w s)) (cy (surface-centre s))
               (fw (surface-fw s)) (fh (surface-fh s))
               (inv-w (surface-inv-w s)) (inv-h (surface-inv-h s))
               (snap-p (surface-snap-p s))
               (s0 (/ focal d0)) (s1 (/ focal d1)) (s2 (/ focal d2)) (s3 (/ focal d3))
               (rsx0 (max -20000f0 (min 20000f0 (+ cx (* x0 s0)))))
               (rsy0 (max -20000f0 (min 20000f0 (- cy (* y0 s0)))))
               (rsx1 (max -20000f0 (min 20000f0 (+ cx (* x1 s1)))))
               (rsy1 (max -20000f0 (min 20000f0 (- cy (* y1 s1)))))
               (rsx2 (max -20000f0 (min 20000f0 (+ cx (* x2 s2)))))
               (rsy2 (max -20000f0 (min 20000f0 (- cy (* y2 s2)))))
               (rsx3 (max -20000f0 (min 20000f0 (+ cx (* x3 s3)))))
               (rsy3 (max -20000f0 (min 20000f0 (- cy (* y3 s3)))))
               (sx0 (if snap-p (float (the (signed-byte 32) (truncate (the (single-float -20001f0 20001f0) (if (>= rsx0 0f0) (+ rsx0 0.5f0) (- rsx0 0.5f0))))) 1f0) rsx0))
               (sy0 (if snap-p (float (the (signed-byte 32) (truncate (the (single-float -20001f0 20001f0) (if (>= rsy0 0f0) (+ rsy0 0.5f0) (- rsy0 0.5f0))))) 1f0) rsy0))
               (sx1 (if snap-p (float (the (signed-byte 32) (truncate (the (single-float -20001f0 20001f0) (if (>= rsx1 0f0) (+ rsx1 0.5f0) (- rsx1 0.5f0))))) 1f0) rsx1))
               (sy1 (if snap-p (float (the (signed-byte 32) (truncate (the (single-float -20001f0 20001f0) (if (>= rsy1 0f0) (+ rsy1 0.5f0) (- rsy1 0.5f0))))) 1f0) rsy1))
               (sx2 (if snap-p (float (the (signed-byte 32) (truncate (the (single-float -20001f0 20001f0) (if (>= rsx2 0f0) (+ rsx2 0.5f0) (- rsx2 0.5f0))))) 1f0) rsx2))
               (sy2 (if snap-p (float (the (signed-byte 32) (truncate (the (single-float -20001f0 20001f0) (if (>= rsy2 0f0) (+ rsy2 0.5f0) (- rsy2 0.5f0))))) 1f0) rsy2))
               (sx3 (if snap-p (float (the (signed-byte 32) (truncate (the (single-float -20001f0 20001f0) (if (>= rsx3 0f0) (+ rsx3 0.5f0) (- rsx3 0.5f0))))) 1f0) rsx3))
               (sy3 (if snap-p (float (the (signed-byte 32) (truncate (the (single-float -20001f0 20001f0) (if (>= rsy3 0f0) (+ rsy3 0.5f0) (- rsy3 0.5f0))))) 1f0) rsy3))
               (min-x (min sx0 sx1 sx2 sx3)) (max-x (max sx0 sx1 sx2 sx3))
               (min-y (min sy0 sy1 sy2 sy3)) (max-y (max sy0 sy1 sy2 sy3)))
          (declare (type f focal cx cy fw fh inv-w inv-h s0 s1 s2 s3
                         rsx0 rsy0 rsx1 rsy1 rsx2 rsy2 rsx3 rsy3
                         sx0 sy0 sx1 sy1 sx2 sy2 sx3 sy3 min-x max-x min-y max-y))
          (unless (or (< max-x 0f0) (> min-x fw) (< max-y 0f0) (> min-y fh))
            (let* ((nx0 (- (* sx0 inv-w) 1f0)) (ny0 (- 1f0 (* sy0 inv-h)))
                   (nx1 (- (* sx1 inv-w) 1f0)) (ny1 (- 1f0 (* sy1 inv-h)))
                   (nx2 (- (* sx2 inv-w) 1f0)) (ny2 (- 1f0 (* sy2 inv-h)))
                   (nx3 (- (* sx3 inv-w) 1f0)) (ny3 (- 1f0 (* sy3 inv-h)))
                   (rf (* (float r 1f0) 0.003921569f0))
                   (gf (* (float g 1f0) 0.003921569f0))
                   (bf (* (float b 1f0) 0.003921569f0))
                   (f0 (* (max 0f0 (min 256f0 (* (- d0 fstart) finv))) 0.00390625f0))
                   (f1 (* (max 0f0 (min 256f0 (* (- d1 fstart) finv))) 0.00390625f0))
                   (f2 (* (max 0f0 (min 256f0 (* (- d2 fstart) finv))) 0.00390625f0))
                   (f3 (* (max 0f0 (min 256f0 (* (- d3 fstart) finv))) 0.00390625f0))
                   (idx (surface-tri-count s))
                   (inside-p (and (>= min-x 0f0) (<= max-x fw) (>= min-y 0f0) (<= max-y fh)))
                   (tv (the floats (surface-tri-verts s)))
                   (tk (the (simple-array (unsigned-byte 16) (*)) (surface-tri-keys s)))
                   (tf (float (texture-id tex) 1f0))
                   (zb (surface-z-bias s)))
              (declare (type f nx0 ny0 nx1 ny1 nx2 ny2 nx3 ny3 rf gf bf f0 f1 f2 f3 tf zb)
                       (type fixnum idx))
              ;; Triangle 0: (0, 1, 2)
              (when (and (< idx +gpu-max-tris+)
                         (or inside-p
                             (not (or (< (max nx0 nx1 nx2) -1f0) (> (min nx0 nx1 nx2) 1f0)
                                      (< (max ny0 ny1 ny2) -1f0) (> (min ny0 ny1 ny2) 1f0)))))
                (let* ((base (* idx 36))
                       (cz (+ (* 0.33333334f0 (+ d0 d1 d2)) zb))
                       (qk (max 0 (min 65535 (the (signed-byte 32) (truncate (the (single-float -1f8 1f8) (* (+ cz 200f0) 12f0))))))))
                  (declare (type fixnum base) (type (integer 0 65535) qk) (type f cz))
                  (setf (aref tk idx) (- 65535 qk)
                        (aref tv (+ base 0))  nx0 (aref tv (+ base 1))  ny0 (aref tv (+ base 2))  d0
                        (aref tv (+ base 3))  f0  (aref tv (+ base 4))  rf  (aref tv (+ base 5))  gf
                        (aref tv (+ base 6))  bf  (aref tv (+ base 7))  1f0 (aref tv (+ base 8))  0f0
                        (aref tv (+ base 9))  0f0 (aref tv (+ base 10)) tf  (aref tv (+ base 11)) 0f0
                        (aref tv (+ base 12)) nx1 (aref tv (+ base 13)) ny1 (aref tv (+ base 14)) d1
                        (aref tv (+ base 15)) f1  (aref tv (+ base 16)) rf  (aref tv (+ base 17)) gf
                        (aref tv (+ base 18)) bf  (aref tv (+ base 19)) 1f0 (aref tv (+ base 20)) 63.9f0
                        (aref tv (+ base 21)) 0f0 (aref tv (+ base 22)) tf  (aref tv (+ base 23)) 0f0
                        (aref tv (+ base 24)) nx2 (aref tv (+ base 25)) ny2 (aref tv (+ base 26)) d2
                        (aref tv (+ base 27)) f2  (aref tv (+ base 28)) rf  (aref tv (+ base 29)) gf
                        (aref tv (+ base 30)) bf  (aref tv (+ base 31)) 1f0 (aref tv (+ base 32)) 63.9f0
                        (aref tv (+ base 33)) 63.9f0 (aref tv (+ base 34)) tf (aref tv (+ base 35)) 0f0)
                  (incf idx)))
              ;; Triangle 1: (0, 2, 3)
              (when (and (< idx +gpu-max-tris+)
                         (or inside-p
                             (not (or (< (max nx0 nx2 nx3) -1f0) (> (min nx0 nx2 nx3) 1f0)
                                      (< (max ny0 ny2 ny3) -1f0) (> (min ny0 ny2 ny3) 1f0)))))
                (let* ((base (* idx 36))
                       (cz (+ (* 0.33333334f0 (+ d0 d2 d3)) zb))
                       (qk (max 0 (min 65535 (the (signed-byte 32) (truncate (the (single-float -1f8 1f8) (* (+ cz 200f0) 12f0))))))))
                  (declare (type fixnum base) (type (integer 0 65535) qk) (type f cz))
                  (setf (aref tk idx) (- 65535 qk)
                        (aref tv (+ base 0))  nx0 (aref tv (+ base 1))  ny0 (aref tv (+ base 2))  d0
                        (aref tv (+ base 3))  f0  (aref tv (+ base 4))  rf  (aref tv (+ base 5))  gf
                        (aref tv (+ base 6))  bf  (aref tv (+ base 7))  1f0 (aref tv (+ base 8))  0f0
                        (aref tv (+ base 9))  0f0 (aref tv (+ base 10)) tf  (aref tv (+ base 11)) 0f0
                        (aref tv (+ base 12)) nx2 (aref tv (+ base 13)) ny2 (aref tv (+ base 14)) d2
                        (aref tv (+ base 15)) f2  (aref tv (+ base 16)) rf  (aref tv (+ base 17)) gf
                        (aref tv (+ base 18)) bf  (aref tv (+ base 19)) 1f0 (aref tv (+ base 20)) 63.9f0
                        (aref tv (+ base 21)) 63.9f0 (aref tv (+ base 22)) tf (aref tv (+ base 23)) 0f0
                        (aref tv (+ base 24)) nx3 (aref tv (+ base 25)) ny3 (aref tv (+ base 26)) d3
                        (aref tv (+ base 27)) f3  (aref tv (+ base 28)) rf  (aref tv (+ base 29)) gf
                        (aref tv (+ base 30)) bf  (aref tv (+ base 31)) 1f0 (aref tv (+ base 32)) 0f0
                        (aref tv (+ base 33)) 63.9f0 (aref tv (+ base 34)) tf (aref tv (+ base 35)) 0f0)
                  (incf idx)))
              (setf (surface-tri-count s) idx))))
        ;; Fallback for near-plane clipped quads or software rasterizer mode
        (let ((in (surface-in s))
              (fr (float r 1f0)) (fg (float g 1f0)) (fb (float b 1f0)))
          (declare (type floats in) (type f fr fg fb))
          (setf (aref in 0) x0  (aref in 1) y0  (aref in 2) d0
                (aref in 3) 0f0 (aref in 4) 0f0 (aref in 5) fr (aref in 6) fg (aref in 7) fb
                (aref in 8) (max 0f0 (min 256f0 (* (- d0 fstart) finv)))
                (aref in 9) x1  (aref in 10) y1 (aref in 11) d1
                (aref in 12) 63.9f0 (aref in 13) 0f0 (aref in 14) fr (aref in 15) fg (aref in 16) fb
                (aref in 17) (max 0f0 (min 256f0 (* (- d1 fstart) finv)))
                (aref in 18) x2 (aref in 19) y2 (aref in 20) d2
                (aref in 21) 63.9f0 (aref in 22) 63.9f0 (aref in 23) fr (aref in 24) fg (aref in 25) fb
                (aref in 26) (max 0f0 (min 256f0 (* (- d2 fstart) finv)))
                (aref in 27) x3 (aref in 28) y3 (aref in 29) d3
                (aref in 30) 0f0 (aref in 31) 63.9f0 (aref in 32) fr (aref in 33) fg (aref in 34) fb
                (aref in 35) (max 0f0 (min 256f0 (* (- d3 fstart) finv)))
                (surface-count s) 4)
          (%polygon s tex :solid 256 0)))))

(defun %emit-solid-tri-gpu (s tex x0 y0 d0 x1 y1 d1 x2 y2 d2 r g b r2 g2 b2)
  "Direct view-space -> GPU VBO fast-path for cone triangles (bypasses surface-in traffic!)."
  (declare (type surface s) (type texture tex)
           (type f x0 y0 d0 x1 y1 d1 x2 y2 d2)
           (type fixnum r g b r2 g2 b2)
           (optimize speed (safety 0)))
  (let* ((fog (surface-fog s))
         (fstart (aref fog 3)) (finv (aref fog 5)))
    (declare (type floats fog) (type f fstart finv))
    (if (and (surface-gpu-mode-p s) (> d0 +near+) (> d1 +near+) (> d2 +near+))
        (let* ((focal (surface-focal s)) (cx (surface-half-w s)) (cy (surface-centre s))
               (fw (surface-fw s)) (fh (surface-fh s))
               (inv-w (surface-inv-w s)) (inv-h (surface-inv-h s))
               (snap-p (surface-snap-p s))
               (s0 (/ focal d0)) (s1 (/ focal d1)) (s2 (/ focal d2))
               (rsx0 (max -20000f0 (min 20000f0 (+ cx (* x0 s0)))))
               (rsy0 (max -20000f0 (min 20000f0 (- cy (* y0 s0)))))
               (rsx1 (max -20000f0 (min 20000f0 (+ cx (* x1 s1)))))
               (rsy1 (max -20000f0 (min 20000f0 (- cy (* y1 s1)))))
               (rsx2 (max -20000f0 (min 20000f0 (+ cx (* x2 s2)))))
               (rsy2 (max -20000f0 (min 20000f0 (- cy (* y2 s2)))))
               (sx0 (if snap-p (float (the (signed-byte 32) (truncate (the (single-float -20001f0 20001f0) (if (>= rsx0 0f0) (+ rsx0 0.5f0) (- rsx0 0.5f0))))) 1f0) rsx0))
               (sy0 (if snap-p (float (the (signed-byte 32) (truncate (the (single-float -20001f0 20001f0) (if (>= rsy0 0f0) (+ rsy0 0.5f0) (- rsy0 0.5f0))))) 1f0) rsy0))
               (sx1 (if snap-p (float (the (signed-byte 32) (truncate (the (single-float -20001f0 20001f0) (if (>= rsx1 0f0) (+ rsx1 0.5f0) (- rsx1 0.5f0))))) 1f0) rsx1))
               (sy1 (if snap-p (float (the (signed-byte 32) (truncate (the (single-float -20001f0 20001f0) (if (>= rsy1 0f0) (+ rsy1 0.5f0) (- rsy1 0.5f0))))) 1f0) rsy1))
               (sx2 (if snap-p (float (the (signed-byte 32) (truncate (the (single-float -20001f0 20001f0) (if (>= rsx2 0f0) (+ rsx2 0.5f0) (- rsx2 0.5f0))))) 1f0) rsx2))
               (sy2 (if snap-p (float (the (signed-byte 32) (truncate (the (single-float -20001f0 20001f0) (if (>= rsy2 0f0) (+ rsy2 0.5f0) (- rsy2 0.5f0))))) 1f0) rsy2)))
          (declare (type f focal cx cy fw fh inv-w inv-h s0 s1 s2 rsx0 rsy0 rsx1 rsy1 rsx2 rsy2 sx0 sy0 sx1 sy1 sx2 sy2))
          (unless (or (< (max sx0 sx1 sx2) 0f0) (> (min sx0 sx1 sx2) fw)
                      (< (max sy0 sy1 sy2) 0f0) (> (min sy0 sy1 sy2) fh))
            (let ((idx (surface-tri-count s)))
              (declare (type fixnum idx))
              (when (< idx +gpu-max-tris+)
                (let* ((base (* idx 36))
                       (tv (the floats (surface-tri-verts s)))
                       (tk (the (simple-array (unsigned-byte 16) (*)) (surface-tri-keys s)))
                       (nx0 (- (* sx0 inv-w) 1f0)) (ny0 (- 1f0 (* sy0 inv-h)))
                       (nx1 (- (* sx1 inv-w) 1f0)) (ny1 (- 1f0 (* sy1 inv-h)))
                       (nx2 (- (* sx2 inv-w) 1f0)) (ny2 (- 1f0 (* sy2 inv-h)))
                       (rf (* (float r 1f0) 0.003921569f0))
                       (gf (* (float g 1f0) 0.003921569f0))
                       (bf (* (float b 1f0) 0.003921569f0))
                       (r2f (* (float r2 1f0) 0.003921569f0))
                       (g2f (* (float g2 1f0) 0.003921569f0))
                       (b2f (* (float b2 1f0) 0.003921569f0))
                       (f0 (* (max 0f0 (min 256f0 (* (- d0 fstart) finv))) 0.00390625f0))
                       (f1 (* (max 0f0 (min 256f0 (* (- d1 fstart) finv))) 0.00390625f0))
                       (f2 (* (max 0f0 (min 256f0 (* (- d2 fstart) finv))) 0.00390625f0))
                       (tf (float (texture-id tex) 1f0))
                       (cz (+ (* 0.33333334f0 (+ d0 d1 d2)) (surface-z-bias s)))
                       (qk (max 0 (min 65535 (the (signed-byte 32) (truncate (the (single-float -1f8 1f8) (* (+ cz 200f0) 12f0))))))))
                  (declare (type fixnum base) (type (integer 0 65535) qk)
                           (type f nx0 ny0 nx1 ny1 nx2 ny2 rf gf bf r2f g2f b2f f0 f1 f2 tf cz))
                  (setf (aref tk idx) (- 65535 qk)
                        (aref tv (+ base 0))  nx0 (aref tv (+ base 1))  ny0 (aref tv (+ base 2))  d0
                        (aref tv (+ base 3))  f0  (aref tv (+ base 4))  rf  (aref tv (+ base 5))  gf
                        (aref tv (+ base 6))  bf  (aref tv (+ base 7))  1f0 (aref tv (+ base 8))  0f0
                        (aref tv (+ base 9))  63.9f0 (aref tv (+ base 10)) tf (aref tv (+ base 11)) 0f0
                        (aref tv (+ base 12)) nx1 (aref tv (+ base 13)) ny1 (aref tv (+ base 14)) d1
                        (aref tv (+ base 15)) f1  (aref tv (+ base 16)) rf  (aref tv (+ base 17)) gf
                        (aref tv (+ base 18)) bf  (aref tv (+ base 19)) 1f0 (aref tv (+ base 20)) 63.9f0
                        (aref tv (+ base 21)) 63.9f0 (aref tv (+ base 22)) tf (aref tv (+ base 23)) 0f0
                        (aref tv (+ base 24)) nx2 (aref tv (+ base 25)) ny2 (aref tv (+ base 26)) d2
                        (aref tv (+ base 27)) f2  (aref tv (+ base 28)) r2f (aref tv (+ base 29)) g2f
                        (aref tv (+ base 30)) b2f (aref tv (+ base 31)) 1f0 (aref tv (+ base 32)) 32f0
                        (aref tv (+ base 33)) 0f0 (aref tv (+ base 34)) tf  (aref tv (+ base 35)) 0f0
                        (surface-tri-count s) (1+ idx)))))))
        (let ((in (surface-in s))
              (fr (float r 1f0)) (fg (float g 1f0)) (fb (float b 1f0))
              (fr2 (float r2 1f0)) (fg2 (float g2 1f0)) (fb2 (float b2 1f0)))
          (declare (type floats in) (type f fr fg fb fr2 fg2 fb2))
          (setf (aref in 0) x0 (aref in 1) y0 (aref in 2) d0
                (aref in 3) 0f0 (aref in 4) 63.9f0 (aref in 5) fr (aref in 6) fg (aref in 7) fb
                (aref in 8) (max 0f0 (min 256f0 (* (- d0 fstart) finv)))
                (aref in 9) x1 (aref in 10) y1 (aref in 11) d1
                (aref in 12) 63.9f0 (aref in 13) 63.9f0 (aref in 14) fr (aref in 15) fg (aref in 16) fb
                (aref in 17) (max 0f0 (min 256f0 (* (- d1 fstart) finv)))
                (aref in 18) x2 (aref in 19) y2 (aref in 20) d2
                (aref in 21) 32f0 (aref in 22) 0f0 (aref in 23) fr2 (aref in 24) fg2 (aref in 25) fb2
                (aref in 26) (max 0f0 (min 256f0 (* (- d2 fstart) finv)))
                (surface-count s) 3)
          (%polygon s tex :solid 256 0)))))

(defun draw-box (s tex cx cy z0 wx wy h r g b)
  (declare (type surface s) (type texture tex) (type fixnum r g b) (optimize speed (safety 0)))
  (let* ((fcx (f32 cx)) (fcy (f32 cy)) (fz0 (f32 z0))
         (fwx (f32 wx)) (fwy (f32 wy)) (fh (f32 h))
         (hx (* 0.5f0 fwx)) (hy (* 0.5f0 fwy)))
    (declare (type f fcx fcy fz0 fwx fwy fh hx hy))
    (let* ((x0 (- fcx hx)) (x1 (+ fcx hx)) (y0 (- fcy hy)) (y1 (+ fcy hy)) (z1 (+ fz0 fh))
           (v (surface-view s)) (ex (aref v 0)) (ey (aref v 1)) (ez (aref v 2))
           (f-top (> ez z1)) (f-py (> ey y1)) (f-px (> ex x1)) (f-ny (< ey y0)) (f-nx (< ex x0)))
      (declare (type floats v) (type f x0 x1 y0 y1 z1 ex ey ez))
      ;; Linear delta view-space transform for all 8 shared box corners ONCE + direct GPU VBO emit!
      (when (or f-top f-py f-px f-ny f-nx)
        (let* ((dx0 (- x0 ex)) (dy0 (- y0 ey)) (dz0 (- fz0 ez))
               (v3 (aref v 3)) (v4 (aref v 4)) (v5 (aref v 5))
               (v6 (aref v 6)) (v7 (aref v 7))
               (v9 (aref v 9)) (v10 (aref v 10)) (v11 (aref v 11))
               ;; Base corner 000 = (x0, y0, z0)
               (d000 (+ (* dx0 v3) (* dy0 v4) (* dz0 v5)))
               (x000 (+ (* dx0 v6) (* dy0 v7)))
               (y000 (+ (* dx0 v9) (* dy0 v10) (* dz0 v11)))
               ;; Axis deltas
               (ddx (* fwx v3)) (dxx (* fwx v6)) (dyx (* fwx v9))
               (ddy (* fwy v4)) (dxy (* fwy v7)) (dyy (* fwy v10))
               (ddz (* fh v5))                    (dyz (* fh v11))
               ;; 8 corners: xyz bits (0=min, 1=max)
               (d100 (+ d000 ddx)) (x100 (+ x000 dxx)) (y100 (+ y000 dyx))
               (d010 (+ d000 ddy)) (x010 (+ x000 dxy)) (y010 (+ y000 dyy))
               (d110 (+ d100 ddy)) (x110 (+ x100 dxy)) (y110 (+ y100 dyy))
               (d001 (+ d000 ddz)) (x001 x000)         (y001 (+ y000 dyz))
               (d101 (+ d100 ddz)) (x101 x100)         (y101 (+ y100 dyz))
               (d011 (+ d010 ddz)) (x011 x010)         (y011 (+ y010 dyz))
               (d111 (+ d110 ddz)) (x111 x110)         (y111 (+ y110 dyz)))
          (declare (type f dx0 dy0 dz0 v3 v4 v5 v6 v7 v9 v10 v11
                         d000 x000 y000 ddx dxx dyx ddy dxy dyy ddz dyz
                         d100 x100 y100 d010 x010 y010 d110 x110 y110
                         d001 x001 y001 d101 x101 y101 d011 x011 y011 d111 x111 y111))
          (if (and (surface-gpu-mode-p s)
                   (> d000 +near+) (> d100 +near+) (> d010 +near+) (> d110 +near+)
                   (> d001 +near+) (> d101 +near+) (> d011 +near+) (> d111 +near+))
              ;; Zero-division view-space frustum pre-cull BEFORE projecting 8 corners (exact!)
              (let* ((maxd (max d000 d100 d010 d110 d001 d101 d011 d111))
                     (limx (* maxd (surface-frust-x s)))
                     (limy (* maxd (surface-frust-y s))))
                (declare (type f maxd limx limy))
                (unless (or (> (min x000 x100 x010 x110) limx)
                            (< (max x000 x100 x010 x110) (- limx))
                            (> (min y000 y100 y010 y110 y001 y101 y011 y111) limy)
                            (< (max y000 y100 y010 y110 y001 y101 y011 y111) (- limy)))
                  ;; Project all 8 shared corners ONCE directly to NDC (branchless snap, cached per-frame camera constants!)
                  (let* ((focal (surface-focal s)) (scx (surface-half-w s)) (scy (surface-centre s))
                     (inv-w (surface-inv-w s)) (inv-h (surface-inv-h s))
                     (fog (surface-fog s)) (fstart (aref fog 3)) (finv-n (surface-fog-inv-n s))
                     (zb-k (surface-zb-k s))
                     (texf (float (texture-id tex) 1f0))
                     (tv (the floats (surface-tri-verts s)))
                     (tk (the (simple-array (unsigned-byte 16) (*)) (surface-tri-keys s)))
                     (nx000 0f0) (ny000 0f0) (fg000 0f0)
                     (nx100 0f0) (ny100 0f0) (fg100 0f0)
                     (nx010 0f0) (ny010 0f0) (fg010 0f0)
                     (nx110 0f0) (ny110 0f0) (fg110 0f0)
                     (nx001 0f0) (ny001 0f0) (fg001 0f0)
                     (nx101 0f0) (ny101 0f0) (fg101 0f0)
                     (nx011 0f0) (ny011 0f0) (fg011 0f0)
                     (nx111 0f0) (ny111 0f0) (fg111 0f0))
                (declare (type f focal scx scy inv-w inv-h fstart finv-n zb-k texf
                                 nx000 ny000 fg000 nx100 ny100 fg100 nx010 ny010 fg010 nx110 ny110 fg110
                                 nx001 ny001 fg001 nx101 ny101 fg101 nx011 ny011 fg011 nx111 ny111 fg111)
                         (type floats fog))
                (if (surface-snap-p s)
                    (macrolet ((pcorn-snap (vx vy vd nx ny fg)
                                 `(let* ((inv (/ focal ,vd))
                                         (rx (max -20000f0 (min 20000f0 (+ scx (* ,vx inv)))))
                                         (ry (max -20000f0 (min 20000f0 (- scy (* ,vy inv)))))
                                         (sx (float (- (the (signed-byte 32) (truncate (the (single-float 0f0 40001f0) (+ rx 20000.5f0)))) 20000) 1f0))
                                         (sy (float (- (the (signed-byte 32) (truncate (the (single-float 0f0 40001f0) (+ ry 20000.5f0)))) 20000) 1f0)))
                                    (declare (type f inv rx ry sx sy))
                                    (setf ,nx (- (* sx inv-w) 1f0)
                                          ,ny (- 1f0 (* sy inv-h))
                                          ,fg (max 0f0 (min 1f0 (* (- ,vd fstart) finv-n)))))))
                      (pcorn-snap x000 y000 d000 nx000 ny000 fg000)
                      (pcorn-snap x100 y100 d100 nx100 ny100 fg100)
                      (pcorn-snap x010 y010 d010 nx010 ny010 fg010)
                      (pcorn-snap x110 y110 d110 nx110 ny110 fg110)
                      (pcorn-snap x001 y001 d001 nx001 ny001 fg001)
                      (pcorn-snap x101 y101 d101 nx101 ny101 fg101)
                      (pcorn-snap x011 y011 d011 nx011 ny011 fg011)
                      (pcorn-snap x111 y111 d111 nx111 ny111 fg111))
                    (let ((fnx (surface-fnx s))
                          (fny (surface-fny s))
                          (cx-ndc (surface-cx-ndc s))
                          (cy-ndc (surface-cy-ndc s)))
                      (declare (type f fnx fny cx-ndc cy-ndc))
                      (macrolet ((pcorn-ndc (vx vy vd nx ny fg)
                                   `(let ((inv (/ 1f0 ,vd)))
                                      (declare (type f inv))
                                      (setf ,nx (+ cx-ndc (* ,vx fnx inv))
                                            ,ny (+ cy-ndc (* ,vy fny inv))
                                            ,fg (max 0f0 (min 1f0 (* (- ,vd fstart) finv-n)))))))
                        (pcorn-ndc x000 y000 d000 nx000 ny000 fg000)
                        (pcorn-ndc x100 y100 d100 nx100 ny100 fg100)
                        (pcorn-ndc x010 y010 d010 nx010 ny010 fg010)
                        (pcorn-ndc x110 y110 d110 nx110 ny110 fg110)
                        (pcorn-ndc x001 y001 d001 nx001 ny001 fg001)
                        (pcorn-ndc x101 y101 d101 nx101 ny101 fg101)
                        (pcorn-ndc x011 y011 d011 nx011 ny011 fg011)
                        (pcorn-ndc x111 y111 d111 nx111 ny111 fg111))))
                (let ((minx (min nx000 nx100 nx010 nx110 nx001 nx101 nx011 nx111))
                      (maxx (max nx000 nx100 nx010 nx110 nx001 nx101 nx011 nx111))
                      (miny (min ny000 ny100 ny010 ny110 ny001 ny101 ny011 ny111))
                      (maxy (max ny000 ny100 ny010 ny110 ny001 ny101 ny011 ny111)))
                  (declare (type f minx maxx miny maxy))
                  (unless (or (< maxx -1f0) (> minx 1f0) (< maxy -1f0) (> miny 1f0))
                    (let ((idx (surface-tri-count s))
                          (inside-p (and (>= minx -1f0) (<= maxx 1f0) (>= miny -1f0) (<= maxy 1f0))))
                      (declare (type fixnum idx))
                      (flet ((qface (anx any ad af bnx bny bd bf
                                     cnx cny cd cf dnx dny dd df cr cg cb)
                               (declare (type f anx any ad af bnx bny bd bf
                                                cnx cny cd cf dnx dny dd df)
                                        (type fixnum cr cg cb))
                               (let ((rf (* (float cr 1f0) 0.003921569f0))
                                     (gf (* (float cg 1f0) 0.003921569f0))
                                     (bf0 (* (float cb 1f0) 0.003921569f0)))
                                 (declare (type f rf gf bf0))
                                 (when (and (< idx +gpu-max-tris+)
                                            (or inside-p
                                                (not (or (< (max anx bnx cnx) -1f0) (> (min anx bnx cnx) 1f0)
                                                         (< (max any bny cny) -1f0) (> (min any bny cny) 1f0)))))
                                   (let* ((base (* idx 36))
                                          (qk (max 0 (min 65535 (the (signed-byte 32) (truncate (the (single-float -1f8 1f8) (+ (* 4f0 (+ ad bd cd)) zb-k))))))))
                                     (declare (type fixnum base) (type (integer 0 65535) qk))
                                     (setf (aref tk idx) (- 65535 qk)
                                           (aref tv (+ base 0))  anx (aref tv (+ base 1))  any (aref tv (+ base 2))  ad
                                           (aref tv (+ base 3))  af  (aref tv (+ base 4))  rf  (aref tv (+ base 5))  gf
                                           (aref tv (+ base 6))  bf0 (aref tv (+ base 7))  1f0 (aref tv (+ base 8))  0f0
                                           (aref tv (+ base 9))  0f0 (aref tv (+ base 10)) texf (aref tv (+ base 11)) 0f0
                                           (aref tv (+ base 12)) bnx (aref tv (+ base 13)) bny (aref tv (+ base 14)) bd
                                           (aref tv (+ base 15)) bf  (aref tv (+ base 16)) rf  (aref tv (+ base 17)) gf
                                           (aref tv (+ base 18)) bf0 (aref tv (+ base 19)) 1f0 (aref tv (+ base 20)) 63.9f0
                                           (aref tv (+ base 21)) 0f0 (aref tv (+ base 22)) texf (aref tv (+ base 23)) 0f0
                                           (aref tv (+ base 24)) cnx (aref tv (+ base 25)) cny (aref tv (+ base 26)) cd
                                           (aref tv (+ base 27)) cf  (aref tv (+ base 28)) rf  (aref tv (+ base 29)) gf
                                           (aref tv (+ base 30)) bf0 (aref tv (+ base 31)) 1f0 (aref tv (+ base 32)) 63.9f0
                                           (aref tv (+ base 33)) 63.9f0 (aref tv (+ base 34)) texf (aref tv (+ base 35)) 0f0)
                                     (incf idx)))
                                 (when (and (< idx +gpu-max-tris+)
                                            (or inside-p
                                                (not (or (< (max anx cnx dnx) -1f0) (> (min anx cnx dnx) 1f0)
                                                         (< (max any cny dny) -1f0) (> (min any cny dny) 1f0)))))
                                   (let* ((base (* idx 36))
                                          (qk (max 0 (min 65535 (the (signed-byte 32) (truncate (the (single-float -1f8 1f8) (+ (* 4f0 (+ ad cd dd)) zb-k))))))))
                                     (declare (type fixnum base) (type (integer 0 65535) qk))
                                     (setf (aref tk idx) (- 65535 qk)
                                           (aref tv (+ base 0))  anx (aref tv (+ base 1))  any (aref tv (+ base 2))  ad
                                           (aref tv (+ base 3))  af  (aref tv (+ base 4))  rf  (aref tv (+ base 5))  gf
                                           (aref tv (+ base 6))  bf0 (aref tv (+ base 7))  1f0 (aref tv (+ base 8))  0f0
                                           (aref tv (+ base 9))  0f0 (aref tv (+ base 10)) texf (aref tv (+ base 11)) 0f0
                                           (aref tv (+ base 12)) cnx (aref tv (+ base 13)) cny (aref tv (+ base 14)) cd
                                           (aref tv (+ base 15)) cf  (aref tv (+ base 16)) rf  (aref tv (+ base 17)) gf
                                           (aref tv (+ base 18)) bf0 (aref tv (+ base 19)) 1f0 (aref tv (+ base 20)) 63.9f0
                                           (aref tv (+ base 21)) 63.9f0 (aref tv (+ base 22)) texf (aref tv (+ base 23)) 0f0
                                           (aref tv (+ base 24)) dnx (aref tv (+ base 25)) dny (aref tv (+ base 26)) dd
                                           (aref tv (+ base 27)) df  (aref tv (+ base 28)) rf  (aref tv (+ base 29)) gf
                                           (aref tv (+ base 30)) bf0 (aref tv (+ base 31)) 1f0 (aref tv (+ base 32)) 0f0
                                           (aref tv (+ base 33)) 63.9f0 (aref tv (+ base 34)) texf (aref tv (+ base 35)) 0f0)
                                     (incf idx))))))
                        (when f-top
                          (qface nx001 ny001 d001 fg001 nx101 ny101 d101 fg101
                                 nx111 ny111 d111 fg111 nx011 ny011 d011 fg011
                                 (min 255 (+ r 18)) (min 255 (+ g 16)) (min 255 (+ b 14))))
                        (when f-py
                          (qface nx010 ny010 d010 fg010 nx110 ny110 d110 fg110
                                 nx111 ny111 d111 fg111 nx011 ny011 d011 fg011
                                 r g b))
                        (when f-px
                          (qface nx100 ny100 d100 fg100 nx110 ny110 d110 fg110
                                 nx111 ny111 d111 fg111 nx101 ny101 d101 fg101
                                 (max 0 (- r 26)) (max 0 (- g 26)) (max 0 (- b 24))))
                        (when f-ny
                          (qface nx000 ny000 d000 fg000 nx100 ny100 d100 fg100
                                 nx101 ny101 d101 fg101 nx001 ny001 d001 fg001
                                 (max 0 (- r 42)) (max 0 (- g 42)) (max 0 (- b 38))))
                        (when f-nx
                          (qface nx000 ny000 d000 fg000 nx010 ny010 d010 fg010
                                 nx011 ny011 d011 fg011 nx001 ny001 d001 fg001
                                 (max 0 (- r 16)) (max 0 (- g 16)) (max 0 (- b 14)))))
                      (setf (surface-tri-count s) idx)))))))
              (progn
                (when f-top
                  (%emit-solid-quad-gpu s tex x001 y001 d001 x101 y101 d101 x111 y111 d111 x011 y011 d011
                                        (min 255 (+ r 18)) (min 255 (+ g 16)) (min 255 (+ b 14))))
                (when f-py
                  (%emit-solid-quad-gpu s tex x010 y010 d010 x110 y110 d110 x111 y111 d111 x011 y011 d011
                                        r g b))
                (when f-px
                  (%emit-solid-quad-gpu s tex x100 y100 d100 x110 y110 d110 x111 y111 d111 x101 y101 d101
                                        (max 0 (- r 26)) (max 0 (- g 26)) (max 0 (- b 24))))
                (when f-ny
                  (%emit-solid-quad-gpu s tex x000 y000 d000 x100 y100 d100 x101 y101 d101 x001 y001 d001
                                        (max 0 (- r 42)) (max 0 (- g 42)) (max 0 (- b 38))))
                (when f-nx
                  (%emit-solid-quad-gpu s tex x000 y000 d000 x010 y010 d010 x011 y011 d011 x001 y001 d001
                                        (max 0 (- r 16)) (max 0 (- g 16)) (max 0 (- b 14)))))))))))

(defun draw-cone (s tex cx cy z0 rad h r g b)
  (declare (type surface s) (type texture tex) (type fixnum r g b) (optimize speed (safety 0)))
  (let* ((cx (f32 cx)) (cy (f32 cy)) (z0 (f32 z0))
         (rad (f32 rad)) (hf (f32 h)))
    (declare (type f cx cy z0 rad hf))
    (let* ((zt (+ z0 hf))
           (v (surface-view s))
           (dx (- (aref v 0) cx)) (dy (- (aref v 1) cy)) (dz (* rad (- (aref v 2) zt)))
           (f0 (> (+ (* hf dx) (* hf dy) dz) 0f0))
           (f1 (> (+ (* (- hf) dx) (* hf dy) dz) 0f0))
           (f2 (> (+ (* (- hf) dx) (* (- hf) dy) dz) 0f0))
           (f3 (> (+ (* hf dx) (* (- hf) dy) dz) 0f0)))
      (declare (type floats v) (type f zt dx dy dz))
      (when (or f0 f1 f2 f3)
        ;; Linear center-delta transform for ALL 4 base corners + apex ONCE + direct GPU VBO emit!
        (let* ((v3 (aref v 3)) (v4 (aref v 4)) (v5 (aref v 5))
               (v6 (aref v 6)) (v7 (aref v 7))
               (v9 (aref v 9)) (v10 (aref v 10)) (v11 (aref v 11))
               (cdx (- dx)) (cdy (- dy)) (cdz (- z0 (aref v 2)))
               (cd  (+ (* cdx v3) (* cdy v4) (* cdz v5)))
               (cvx (+ (* cdx v6) (* cdy v7)))
               (cvy (+ (* cdx v9) (* cdy v10) (* cdz v11)))
               (ap-d  (+ cd  (* hf v5)))
               (ap-vx cvx)
               (ap-vy (+ cvy (* hf v11)))
               (rdx (* rad v3)) (rxx (* rad v6)) (ryx (* rad v9))
               (rdy (* rad v4)) (rxy (* rad v7)) (ryy (* rad v10))
               (p0x (+ cvx rxx)) (p0y (+ cvy ryx)) (p0d (+ cd rdx))
               (p1x (+ cvx rxy)) (p1y (+ cvy ryy)) (p1d (+ cd rdy))
               (p2x (- cvx rxx)) (p2y (- cvy ryx)) (p2d (- cd rdx))
               (p3x (- cvx rxy)) (p3y (- cvy ryy)) (p3d (- cd rdy)))
          (declare (type f v3 v4 v5 v6 v7 v9 v10 v11 cdx cdy cdz cd cvx cvy ap-d ap-vx ap-vy
                         rdx rxx ryx rdy rxy ryy p0x p0y p0d p1x p1y p1d p2x p2y p2d p3x p3y p3d))
          (if (and (surface-gpu-mode-p s)
                   (> ap-d +near+) (> p0d +near+) (> p1d +near+) (> p2d +near+) (> p3d +near+))
              ;; Zero-division view-space frustum pre-cull BEFORE projecting 5 vertices (exact!)
              (let* ((maxd (max ap-d p0d p1d p2d p3d))
                     (limx (* maxd (surface-frust-x s)))
                     (limy (* maxd (surface-frust-y s))))
                (declare (type f maxd limx limy))
                (unless (or (> (min ap-vx p0x p1x p2x p3x) limx)
                            (< (max ap-vx p0x p1x p2x p3x) (- limx))
                            (> (min ap-vy p0y p1y p2y p3y) limy)
                            (< (max ap-vy p0y p1y p2y p3y) (- limy)))
                  ;; Project apex + 4 base corners ONCE directly to NDC (branchless snap, cached per-frame constants!)
                  (let* ((focal (surface-focal s)) (scx (surface-half-w s)) (scy (surface-centre s))
                     (inv-w (surface-inv-w s)) (inv-h (surface-inv-h s))
                     (fog (surface-fog s)) (fstart (aref fog 3)) (finv-n (surface-fog-inv-n s))
                     (zb-k (surface-zb-k s))
                     (texf (float (texture-id tex) 1f0))
                     (tv (the floats (surface-tri-verts s)))
                     (tk (the (simple-array (unsigned-byte 16) (*)) (surface-tri-keys s)))
                     (anx 0f0) (any 0f0) (afg 0f0)
                     (nx0 0f0) (ny0 0f0) (fg0 0f0)
                     (nx1 0f0) (ny1 0f0) (fg1 0f0)
                     (nx2 0f0) (ny2 0f0) (fg2 0f0)
                     (nx3 0f0) (ny3 0f0) (fg3 0f0))
                (declare (type f focal scx scy inv-w inv-h fstart finv-n zb-k texf
                                 anx any afg nx0 ny0 fg0 nx1 ny1 fg1 nx2 ny2 fg2 nx3 ny3 fg3)
                         (type floats fog))
                (if (surface-snap-p s)
                    (macrolet ((pvert-snap (vx vy vd nx ny fg)
                                 `(let* ((inv (/ focal ,vd))
                                         (rx (max -20000f0 (min 20000f0 (+ scx (* ,vx inv)))))
                                         (ry (max -20000f0 (min 20000f0 (- scy (* ,vy inv)))))
                                         (sx (float (- (the (signed-byte 32) (truncate (the (single-float 0f0 40001f0) (+ rx 20000.5f0)))) 20000) 1f0))
                                         (sy (float (- (the (signed-byte 32) (truncate (the (single-float 0f0 40001f0) (+ ry 20000.5f0)))) 20000) 1f0)))
                                    (declare (type f inv rx ry sx sy))
                                    (setf ,nx (- (* sx inv-w) 1f0)
                                          ,ny (- 1f0 (* sy inv-h))
                                          ,fg (max 0f0 (min 1f0 (* (- ,vd fstart) finv-n)))))))
                      (pvert-snap ap-vx ap-vy ap-d anx any afg)
                      (pvert-snap p0x p0y p0d nx0 ny0 fg0)
                      (pvert-snap p1x p1y p1d nx1 ny1 fg1)
                      (pvert-snap p2x p2y p2d nx2 ny2 fg2)
                      (pvert-snap p3x p3y p3d nx3 ny3 fg3))
                    (let ((fnx (surface-fnx s))
                          (fny (surface-fny s))
                          (cx-ndc (surface-cx-ndc s))
                          (cy-ndc (surface-cy-ndc s)))
                      (declare (type f fnx fny cx-ndc cy-ndc))
                      (macrolet ((pvert-ndc (vx vy vd nx ny fg)
                                   `(let ((inv (/ 1f0 ,vd)))
                                      (declare (type f inv))
                                      (setf ,nx (+ cx-ndc (* ,vx fnx inv))
                                            ,ny (+ cy-ndc (* ,vy fny inv))
                                            ,fg (max 0f0 (min 1f0 (* (- ,vd fstart) finv-n)))))))
                        (pvert-ndc ap-vx ap-vy ap-d anx any afg)
                        (pvert-ndc p0x p0y p0d nx0 ny0 fg0)
                        (pvert-ndc p1x p1y p1d nx1 ny1 fg1)
                        (pvert-ndc p2x p2y p2d nx2 ny2 fg2)
                        (pvert-ndc p3x p3y p3d nx3 ny3 fg3))))
                (let ((minx (min anx nx0 nx1 nx2 nx3)) (maxx (max anx nx0 nx1 nx2 nx3))
                      (miny (min any ny0 ny1 ny2 ny3)) (maxy (max any ny0 ny1 ny2 ny3)))
                  (declare (type f minx maxx miny maxy))
                  (unless (or (< maxx -1f0) (> minx 1f0) (< maxy -1f0) (> miny 1f0))
                    (let ((idx (surface-tri-count s))
                          (inside-p (and (>= minx -1f0) (<= maxx 1f0) (>= miny -1f0) (<= maxy 1f0))))
                      (declare (type fixnum idx))
                      (flet ((cface (anx0 any0 ad af bnx bny bd bf sh)
                               (declare (type f anx0 any0 ad af bnx bny bd bf) (type fixnum sh))
                               (when (and (< idx +gpu-max-tris+)
                                          (or inside-p
                                              (not (or (< (max anx0 bnx anx) -1f0) (> (min anx0 bnx anx) 1f0)
                                                       (< (max any0 bny any) -1f0) (> (min any0 bny any) 1f0)))))
                                 (let* ((base (* idx 36))
                                        (rr (max 0 (min 255 (+ r sh))))
                                        (gg (max 0 (min 255 (+ g sh))))
                                        (bb (max 0 (min 255 (+ b sh))))
                                        (rf (* (float rr 1f0) 0.003921569f0))
                                        (gf (* (float gg 1f0) 0.003921569f0))
                                        (bf0 (* (float bb 1f0) 0.003921569f0))
                                        (r2f (* (float (min 255 (+ rr 22)) 1f0) 0.003921569f0))
                                        (g2f (* (float (min 255 (+ gg 20)) 1f0) 0.003921569f0))
                                        (b2f (* (float (min 255 (+ bb 16)) 1f0) 0.003921569f0))
                                        (qk (max 0 (min 65535 (the (signed-byte 32) (truncate (the (single-float -1f8 1f8) (+ (* 4f0 (+ ad bd ap-d)) zb-k))))))))
                                   (declare (type fixnum base rr gg bb) (type (integer 0 65535) qk)
                                            (type f rf gf bf0 r2f g2f b2f))
                                   (setf (aref tk idx) (- 65535 qk)
                                         (aref tv (+ base 0))  anx0 (aref tv (+ base 1))  any0 (aref tv (+ base 2))  ad
                                         (aref tv (+ base 3))  af   (aref tv (+ base 4))  rf   (aref tv (+ base 5))  gf
                                         (aref tv (+ base 6))  bf0  (aref tv (+ base 7))  1f0  (aref tv (+ base 8))  0f0
                                         (aref tv (+ base 9))  63.9f0 (aref tv (+ base 10)) texf (aref tv (+ base 11)) 0f0
                                         (aref tv (+ base 12)) bnx  (aref tv (+ base 13)) bny  (aref tv (+ base 14)) bd
                                         (aref tv (+ base 15)) bf   (aref tv (+ base 16)) rf   (aref tv (+ base 17)) gf
                                         (aref tv (+ base 18)) bf0  (aref tv (+ base 19)) 1f0  (aref tv (+ base 20)) 63.9f0
                                         (aref tv (+ base 21)) 63.9f0 (aref tv (+ base 22)) texf (aref tv (+ base 23)) 0f0
                                         (aref tv (+ base 24)) anx  (aref tv (+ base 25)) any  (aref tv (+ base 26)) ap-d
                                         (aref tv (+ base 27)) afg  (aref tv (+ base 28)) r2f  (aref tv (+ base 29)) g2f
                                         (aref tv (+ base 30)) b2f  (aref tv (+ base 31)) 1f0  (aref tv (+ base 32)) 32f0
                                         (aref tv (+ base 33)) 0f0  (aref tv (+ base 34)) texf (aref tv (+ base 35)) 0f0)
                                   (incf idx)))))
                        (when f0 (cface nx0 ny0 p0d fg0 nx1 ny1 p1d fg1 18))
                        (when f1 (cface nx1 ny1 p1d fg1 nx2 ny2 p2d fg2 -8))
                        (when f2 (cface nx2 ny2 p2d fg2 nx3 ny3 p3d fg3 -30))
                        (when f3 (cface nx3 ny3 p3d fg3 nx0 ny0 p0d fg0 -12)))
                      (setf (surface-tri-count s) idx)))))))
              (flet ((face (ax ay ad bx by bd sh)
                       (declare (type f ax ay ad bx by bd) (type fixnum sh))
                       (let* ((rr (max 0 (min 255 (+ r sh))))
                              (gg (max 0 (min 255 (+ g sh))))
                              (bb (max 0 (min 255 (+ b sh)))))
                         (declare (type fixnum rr gg bb))
                         (%emit-solid-tri-gpu s tex ax ay ad bx by bd ap-vx ap-vy ap-d
                                              rr gg bb (min 255 (+ rr 22)) (min 255 (+ gg 20)) (min 255 (+ bb 16))))))
                (declare (inline face))
                (when f0 (face p0x p0y p0d p1x p1y p1d 18))
                (when f1 (face p1x p1y p1d p2x p2y p2d -8))
                (when f2 (face p2x p2y p2d p3x p3y p3d -30))
                (when f3 (face p3x p3y p3d p0x p0y p0d -12)))))))))

(declaim (type (simple-array single-float (6)) *hex-cos* *hex-sin* *hex-u* *hex-v* *hex-mid-nx* *hex-mid-ny*
               *hex-tvx* *hex-tvy* *hex-td* *hex-tf* *hex-sx* *hex-sy* *hex-nx* *hex-ny*
               *hex-bsx* *hex-bsy* *hex-bnx* *hex-bny* *hex-bd* *hex-bf*))
(defparameter *hex-bsx* (make-array 6 :element-type 'single-float :initial-element 0f0))
(defparameter *hex-bsy* (make-array 6 :element-type 'single-float :initial-element 0f0))
(defparameter *hex-bnx* (make-array 6 :element-type 'single-float :initial-element 0f0))
(defparameter *hex-bny* (make-array 6 :element-type 'single-float :initial-element 0f0))
(defparameter *hex-bd*  (make-array 6 :element-type 'single-float :initial-element 0f0))
(defparameter *hex-bf*  (make-array 6 :element-type 'single-float :initial-element 0f0))
(defparameter *hex-cos*
  (make-array 6 :element-type 'single-float
              :initial-contents (loop for i below 6 collect (float (cos (* (/ pi 180.0) (- (* 60 i) 30))) 1f0))))
(defparameter *hex-sin*
  (make-array 6 :element-type 'single-float
              :initial-contents (loop for i below 6 collect (float (sin (* (/ pi 180.0) (- (* 60 i) 30))) 1f0))))
(defparameter *hex-u*
  (make-array 6 :element-type 'single-float
              :initial-contents (loop for i below 6 collect (+ 32f0 (* 30f0 (aref *hex-cos* i))))))
(defparameter *hex-v*
  (make-array 6 :element-type 'single-float
              :initial-contents (loop for i below 6 collect (+ 32f0 (* 30f0 (aref *hex-sin* i))))))
(defparameter *hex-mid-nx*
  (make-array 6 :element-type 'single-float
              :initial-contents (loop for i below 6
                                      for j = (if (= i 5) 0 (1+ i))
                                      collect (* 0.5f0 (+ (aref *hex-cos* i) (aref *hex-cos* j))))))
(defparameter *hex-mid-ny*
  (make-array 6 :element-type 'single-float
              :initial-contents (loop for i below 6
                                      for j = (if (= i 5) 0 (1+ i))
                                      collect (* 0.5f0 (+ (aref *hex-sin* i) (aref *hex-sin* j))))))
(defparameter *hex-tvx* (make-array 6 :element-type 'single-float :initial-element 0f0))
(defparameter *hex-tvy* (make-array 6 :element-type 'single-float :initial-element 0f0))
(defparameter *hex-td*  (make-array 6 :element-type 'single-float :initial-element 0f0))
(defparameter *hex-tf*  (make-array 6 :element-type 'single-float :initial-element 0f0))
(defparameter *hex-sx*  (make-array 6 :element-type 'single-float :initial-element 0f0))
(defparameter *hex-sy*  (make-array 6 :element-type 'single-float :initial-element 0f0))
(defparameter *hex-nx*  (make-array 6 :element-type 'single-float :initial-element 0f0))
(defparameter *hex-ny*  (make-array 6 :element-type 'single-float :initial-element 0f0))

(defun draw-hex-column (s top-tex side-tex cx cy z0 z1 rad r g b &key (side-r 52) (side-g 60) (side-b 56))
  (declare (type surface s) (type texture top-tex side-tex) (type fixnum r g b side-r side-g side-b)
           (optimize speed (safety 0)))
  (let ((cx (f32 cx)) (cy (f32 cy)) (rad (f32 rad))
        (z0 (f32 z0)) (z1 (f32 z1))
        (fr (float r 1f0)) (fg (float g 1f0)) (fb (float b 1f0)))
    (declare (type f cx cy rad z0 z1 fr fg fb))
    (let* ((hcos *hex-cos*) (hsin *hex-sin*) (hu *hex-u*) (hv *hex-v*)
           (tvx *hex-tvx*) (tvy *hex-tvy*) (td *hex-td*) (tf *hex-tf*)
           (v (surface-view s)) (fog (surface-fog s))
           (fstart (aref fog 3)) (finv (aref fog 5))
           (v3 (aref v 3)) (v4 (aref v 4)) (v5 (aref v 5))
           (v6 (aref v 6)) (v7 (aref v 7))
           (v9 (aref v 9)) (v10 (aref v 10)) (v11 (aref v 11))
           (dcx (- cx (aref v 0))) (dcy (- cy (aref v 1))) (dz1 (- z1 (aref v 2)))
           (cd (+ (* dcx v3) (* dcy v4) (* dz1 v5)))
           (cvx (+ (* dcx v6) (* dcy v7)))
           (cvy (+ (* dcx v9) (* dcy v10) (* dz1 v11)))
           (rv3 (* rad v3)) (rv4 (* rad v4))
           (rv6 (* rad v6)) (rv7 (* rad v7))
           (rv9 (* rad v9)) (rv10 (* rad v10))
           (all-in t))
      (declare (type (simple-array single-float (6)) hcos hsin hu hv tvx tvy td tf)
               (type floats v fog)
               (type f fstart finv v3 v4 v5 v6 v7 v9 v10 v11 dcx dcy dz1 cd cvx cvy rv3 rv4 rv6 rv7 rv9 rv10))
      ;; Transform 6 top vertices linearly around hex center & compute view-space AABB for zero-div pre-cull!
      (let ((vminx 1f9) (vmaxx -1f9) (vminy 1f9) (vmaxy -1f9) (vmaxd -1f9))
        (declare (type f vminx vmaxx vminy vmaxy vmaxd))
        (dotimes (i 6)
          (let* ((co (aref hcos i)) (si (aref hsin i))
                 (vx (+ cvx (* co rv6) (* si rv7)))
                 (vy (+ cvy (* co rv9) (* si rv10)))
                 (d  (+ cd  (* co rv3) (* si rv4))))
            (declare (type f co si vx vy d))
            (setf (aref tvx i) vx (aref tvy i) vy (aref td i) d)
            (when (< vx vminx) (setf vminx vx))
            (when (> vx vmaxx) (setf vmaxx vx))
            (when (< vy vminy) (setf vminy vy))
            (when (> vy vmaxy) (setf vmaxy vy))
            (when (> d  vmaxd) (setf vmaxd d))
            (when (<= d +near+) (setf all-in nil))))
        ;; Direct GPU VBO fast-path for 6-vertex hex top cap (Zero-div full-column pre-cull + Direct-NDC!)
        (if (and (surface-gpu-mode-p s) all-in)
            (let* ((dz (if (> z1 z0) (- z0 z1) 0f0))
                   (ddz (* dz v5))
                   (dyz (* dz v11))
                   (col-maxd (max vmaxd (+ vmaxd ddz)))
                   (col-miny (min vminy (+ vminy dyz)))
                   (col-maxy (max vmaxy (+ vmaxy dyz)))
                   (limx (* col-maxd (surface-frust-x s)))
                   (limy (* col-maxd (surface-frust-y s))))
              (declare (type f dz ddz dyz col-maxd col-miny col-maxy limx limy))
              (when (or (> vminx limx) (< vmaxx (- limx)) (> col-miny limy) (< col-maxy (- limy)))
                (return-from draw-hex-column nil))
              (let* ((focal (surface-focal s)) (scx (surface-half-w s)) (scy (surface-centre s))
                 (inv-w (surface-inv-w s)) (inv-h (surface-inv-h s))
                 (snap-p (surface-snap-p s))
                 (hnx *hex-nx*) (hny *hex-ny*)
                 (minx 1f9) (maxx -1f9) (miny 1f9) (maxy -1f9))
            (declare (type f focal scx scy inv-w inv-h minx maxx miny maxy)
                     (type (simple-array single-float (6)) hnx hny))
            (if snap-p
                (let ((finv-n (surface-fog-inv-n s)))
                  (declare (type f finv-n))
                  (dotimes (i 6)
                    (let* ((di (aref td i))
                           (sc (/ focal di))
                           (rsx (max -20000f0 (min 20000f0 (+ scx (* (aref tvx i) sc)))))
                           (rsy (max -20000f0 (min 20000f0 (- scy (* (aref tvy i) sc)))))
                           (sx (float (- (the (signed-byte 32) (truncate (the (single-float 0f0 40001f0) (+ rsx 20000.5f0)))) 20000) 1f0))
                           (sy (float (- (the (signed-byte 32) (truncate (the (single-float 0f0 40001f0) (+ rsy 20000.5f0)))) 20000) 1f0))
                           (nx (- (* sx inv-w) 1f0))
                           (ny (- 1f0 (* sy inv-h))))
                      (declare (type f di sc rsx rsy sx sy nx ny))
                      (when (< nx minx) (setf minx nx))
                      (when (> nx maxx) (setf maxx nx))
                      (when (< ny miny) (setf miny ny))
                      (when (> ny maxy) (setf maxy ny))
                      (setf (aref hnx i) nx (aref hny i) ny
                            (aref tf i) (max 0f0 (min 1f0 (* (- di fstart) finv-n)))))))
                (let ((fnx (surface-fnx s))
                      (fny (surface-fny s))
                      (cx-ndc (surface-cx-ndc s))
                      (cy-ndc (surface-cy-ndc s))
                      (finv-n (surface-fog-inv-n s)))
                  (declare (type f fnx fny cx-ndc cy-ndc finv-n))
                  (dotimes (i 6)
                    (let* ((di (aref td i))
                           (inv (/ 1f0 di))
                           (nx (+ cx-ndc (* (aref tvx i) fnx inv)))
                           (ny (+ cy-ndc (* (aref tvy i) fny inv))))
                      (declare (type f di inv nx ny))
                      (when (< nx minx) (setf minx nx))
                      (when (> nx maxx) (setf maxx nx))
                      (when (< ny miny) (setf miny ny))
                      (when (> ny maxy) (setf maxy ny))
                      (setf (aref hnx i) nx (aref hny i) ny
                            (aref tf i) (max 0f0 (min 1f0 (* (- di fstart) finv-n))))))))
            (unless (or (< maxx -1f0) (> minx 1f0) (< maxy -1f0) (> miny 1f0))
              (let ((idx (surface-tri-count s))
                    (inside-p (and (>= minx -1f0) (<= maxx 1f0) (>= miny -1f0) (<= maxy 1f0))))
                (declare (type fixnum idx))
                (when (<= (+ idx 4) +gpu-max-tris+)
                  (let* ((tv (the floats (surface-tri-verts s)))
                         (tk (the (simple-array (unsigned-byte 16) (*)) (surface-tri-keys s)))
                         (texf (float (texture-id top-tex) 1f0))
                         (zb-k (surface-zb-k s))
                         (rhi (* (min 255f0 (+ fr 10f0)) 0.003921569f0))
                         (ghi (* (min 255f0 (+ fg 10f0)) 0.003921569f0))
                         (bhi (* (min 255f0 (+ fb 10f0)) 0.003921569f0))
                         (rlo (* (max 0f0 (- fr 8f0)) 0.003921569f0))
                         (glo (* (max 0f0 (- fg 8f0)) 0.003921569f0))
                         (blo (* (max 0f0 (- fb 8f0)) 0.003921569f0))
                         (nx0 (aref hnx 0)) (ny0 (aref hny 0)) (d0 (aref td 0)) (f0 (aref tf 0))
                         (u0 (aref hu 0)) (v0 (aref hv 0)))
                    (declare (type f texf zb-k rhi ghi bhi rlo glo blo nx0 ny0 d0 f0 u0 v0))
                    (loop for k of-type fixnum from 1 to 4 do
                      (let* ((j (1+ k))
                             (nxk (aref hnx k)) (nyk (aref hny k))
                             (nxj (aref hnx j)) (nyj (aref hny j)))
                        (declare (type fixnum j) (type f nxk nyk nxj nyj))
                        (when (or inside-p
                                  (not (or (< (max nx0 nxk nxj) -1f0) (> (min nx0 nxk nxj) 1f0)
                                           (< (max ny0 nyk nyj) -1f0) (> (min ny0 nyk nyj) 1f0))))
                          (let* ((base (* idx 36))
                                 (dk (aref td k)) (dj (aref td j))
                                 (qk (max 0 (min 65535 (the (signed-byte 32) (truncate (the (single-float -1f8 1f8) (+ (* 4f0 (+ d0 dk dj)) zb-k)))))))
                                 (rk (if (<= k 2) rhi rlo)) (gk (if (<= k 2) ghi glo)) (bk (if (<= k 2) bhi blo))
                                 (rj (if (<= j 2) rhi rlo)) (gj (if (<= j 2) ghi glo)) (bj (if (<= j 2) bhi blo)))
                            (declare (type fixnum base) (type (integer 0 65535) qk) (type f dk dj rk gk bk rj gj bj))
                            (setf (aref tk idx) (- 65535 qk)
                                  (aref tv (+ base 0))  nx0 (aref tv (+ base 1))  ny0 (aref tv (+ base 2))  d0
                                  (aref tv (+ base 3))  f0  (aref tv (+ base 4))  rhi (aref tv (+ base 5))  ghi
                                  (aref tv (+ base 6))  bhi (aref tv (+ base 7))  1f0 (aref tv (+ base 8))  u0
                                  (aref tv (+ base 9))  v0  (aref tv (+ base 10)) texf (aref tv (+ base 11)) 0f0
                                  (aref tv (+ base 12)) nxk (aref tv (+ base 13)) nyk (aref tv (+ base 14)) dk
                                  (aref tv (+ base 15)) (aref tf k)  (aref tv (+ base 16)) rk  (aref tv (+ base 17)) gk
                                  (aref tv (+ base 18)) bk  (aref tv (+ base 19)) 1f0 (aref tv (+ base 20)) (aref hu k)
                                  (aref tv (+ base 21)) (aref hv k)  (aref tv (+ base 22)) texf (aref tv (+ base 23)) 0f0
                                  (aref tv (+ base 24)) nxj (aref tv (+ base 25)) nyj (aref tv (+ base 26)) dj
                                  (aref tv (+ base 27)) (aref tf j)  (aref tv (+ base 28)) rj  (aref tv (+ base 29)) gj
                                  (aref tv (+ base 30)) bj  (aref tv (+ base 31)) 1f0 (aref tv (+ base 32)) (aref hu j)
                                  (aref tv (+ base 33)) (aref hv j)  (aref tv (+ base 34)) texf (aref tv (+ base 35)) 0f0)
                            (incf idx)))))
                    (setf (surface-tri-count s) idx)))))))
          ;; Fallback for near-plane straddling hexes or CPU software rasterizer mode
          (let ((in (surface-in s)) (k 0))
            (declare (type floats in) (type fixnum k))
            (dotimes (i 6)
              (let* ((d (aref td i))
                     (fgv (max 0f0 (min 256f0 (* (- d fstart) finv))))
                     (lit (if (<= i 2) 10f0 -8f0)))
                (declare (type f d fgv lit))
                (setf (aref in k)       (aref tvx i)
                      (aref in (+ k 1)) (aref tvy i)
                      (aref in (+ k 2)) d
                      (aref in (+ k 3)) (aref hu i)
                      (aref in (+ k 4)) (aref hv i)
                      (aref in (+ k 5)) (max 0f0 (min 255f0 (+ fr lit)))
                      (aref in (+ k 6)) (max 0f0 (min 255f0 (+ fg lit)))
                      (aref in (+ k 7)) (max 0f0 (min 255f0 (+ fb lit)))
                      (aref in (+ k 8)) fgv)
                (incf k +stride+)))
            (setf (surface-count s) 6)
            (%polygon s top-tex :solid 256 0))))
      ;; Reuse cached projected top-ring vertices + bottom Z-delta for all visible cliff faces!
      (when (> z1 z0)
        (let* ((vx (- dcx))
               (vy (- dcy))
               (thresh (* rad 0.75f0))
               (dz (- z0 z1))
               (ddz (* dz v5))
               (dyz (* dz v11))
               (mnx *hex-mid-nx*) (mny *hex-mid-ny*)
               (gpu-fast (and (surface-gpu-mode-p s) all-in)))
          (declare (type f vx vy thresh dz ddz dyz)
                   (type (simple-array single-float (6)) mnx mny))
          (if gpu-fast
              (let* ((focal (surface-focal s)) (scx (surface-half-w s)) (scy (surface-centre s))
                     (inv-w (surface-inv-w s)) (inv-h (surface-inv-h s))
                     (fnx (surface-fnx s)) (fny (surface-fny s))
                     (cx-ndc (surface-cx-ndc s)) (cy-ndc (surface-cy-ndc s))
                     (finv-n (surface-fog-inv-n s))
                     (snap-p (surface-snap-p s))
                     (zb-k (surface-zb-k s)) (stexf (float (texture-id side-tex) 1f0))
                     (tv (the floats (surface-tri-verts s)))
                     (tk (the (simple-array (unsigned-byte 16) (*)) (surface-tri-keys s)))
                     (hnx *hex-nx*) (hny *hex-ny*)
                     (bnx *hex-bnx*) (bny *hex-bny*)
                     (hbf *hex-bf*)
                     (rf-lo (* (float (max 0 (- side-r 10)) 1f0) 0.003921569f0))
                     (gf-lo (* (float (max 0 (- side-g 10)) 1f0) 0.003921569f0))
                     (bf-lo (* (float (max 0 (- side-b 10)) 1f0) 0.003921569f0))
                     (rf-hi (* (float (max 0 (+ side-r 10)) 1f0) 0.003921569f0))
                     (gf-hi (* (float (max 0 (+ side-g 10)) 1f0) 0.003921569f0))
                     (bf-hi (* (float (max 0 (+ side-b 10)) 1f0) 0.003921569f0))
                     (bmask 0)
                     (idx (surface-tri-count s)))
                (declare (type f focal scx scy inv-w inv-h fnx fny cx-ndc cy-ndc finv-n zb-k stexf rf-lo gf-lo bf-lo rf-hi gf-hi bf-hi)
                         (type (simple-array single-float (6)) hnx hny bnx bny hbf)
                         (type fixnum bmask idx))
                (dotimes (i 6)
                  (when (> (+ (* vx (aref mnx i)) (* vy (aref mny i))) thresh)
                    (let* ((j (if (= i 5) 0 (1+ i)))
                           (di (aref td i)) (dj (aref td j))
                           (bdi (+ di ddz)) (bdj (+ dj ddz)))
                      (declare (type fixnum j) (type f di dj bdi bdj))
                      (if (and (> bdi +near+) (> bdj +near+))
                          (progn
                            ;; Project shared bottom corner i ONCE per hex (branchless snap / Direct-NDC)!
                            (unless (logbitp i bmask)
                              (setf bmask (logior bmask (ash 1 i)))
                              (if snap-p
                                  (let* ((sci (/ focal bdi))
                                         (rxi (max -20000f0 (min 20000f0 (+ scx (* (aref tvx i) sci)))))
                                         (ryi (max -20000f0 (min 20000f0 (- scy (* (+ (aref tvy i) dyz) sci)))))
                                         (sxi (float (- (the (signed-byte 32) (truncate (the (single-float 0f0 40001f0) (+ rxi 20000.5f0)))) 20000) 1f0))
                                         (syi (float (- (the (signed-byte 32) (truncate (the (single-float 0f0 40001f0) (+ ryi 20000.5f0)))) 20000) 1f0)))
                                    (declare (type f sci rxi ryi sxi syi))
                                    (setf (aref bnx i) (- (* sxi inv-w) 1f0)
                                          (aref bny i) (- 1f0 (* syi inv-h))
                                          (aref hbf i) (max 0f0 (min 1f0 (* (- bdi fstart) finv-n)))))
                                  (let ((inv (/ 1f0 bdi)))
                                    (declare (type f inv))
                                    (setf (aref bnx i) (+ cx-ndc (* (aref tvx i) fnx inv))
                                          (aref bny i) (+ cy-ndc (* (+ (aref tvy i) dyz) fny inv))
                                          (aref hbf i) (max 0f0 (min 1f0 (* (- bdi fstart) finv-n)))))))
                            ;; Project shared bottom corner j ONCE per hex!
                            (unless (logbitp j bmask)
                              (setf bmask (logior bmask (ash 1 j)))
                              (if snap-p
                                  (let* ((scj (/ focal bdj))
                                         (rxj (max -20000f0 (min 20000f0 (+ scx (* (aref tvx j) scj)))))
                                         (ryj (max -20000f0 (min 20000f0 (- scy (* (+ (aref tvy j) dyz) scj)))))
                                         (sxj (float (- (the (signed-byte 32) (truncate (the (single-float 0f0 40001f0) (+ rxj 20000.5f0)))) 20000) 1f0))
                                         (syj (float (- (the (signed-byte 32) (truncate (the (single-float 0f0 40001f0) (+ ryj 20000.5f0)))) 20000) 1f0)))
                                    (declare (type f scj rxj ryj sxj syj))
                                    (setf (aref bnx j) (- (* sxj inv-w) 1f0)
                                          (aref bny j) (- 1f0 (* syj inv-h))
                                          (aref hbf j) (max 0f0 (min 1f0 (* (- bdj fstart) finv-n)))))
                                  (let ((inv (/ 1f0 bdj)))
                                    (declare (type f inv))
                                    (setf (aref bnx j) (+ cx-ndc (* (aref tvx j) fnx inv))
                                          (aref bny j) (+ cy-ndc (* (+ (aref tvy j) dyz) fny inv))
                                          (aref hbf j) (max 0f0 (min 1f0 (* (- bdj fstart) finv-n)))))))
                            (let* ((bnxi (aref bnx i)) (bnyi (aref bny i))
                                   (bnxj (aref bnx j)) (bnyj (aref bny j))
                                   (tnxi (aref hnx i)) (tnyi (aref hny i))
                                   (tnxj (aref hnx j)) (tnyj (aref hny j))
                                   (qminx (min bnxi bnxj tnxj tnxi)) (qmaxx (max bnxi bnxj tnxj tnxi))
                                   (qminy (min bnyi bnyj tnyj tnyi)) (qmaxy (max bnyi bnyj tnyj tnyi)))
                              (declare (type f bnxi bnyi bnxj bnyj tnxi tnyi tnxj tnyj qminx qmaxx qminy qmaxy))
                              (unless (or (< qmaxx -1f0) (> qminx 1f0) (< qmaxy -1f0) (> qminy 1f0))
                                (let* ((q-in (and (>= qminx -1f0) (<= qmaxx 1f0) (>= qminy -1f0) (<= qmaxy 1f0)))
                                       (bfi (aref hbf i)) (bfj (aref hbf j))
                                       (tfi (aref tf i)) (tfj (aref tf j))
                                       (rf (if (< i 3) rf-lo rf-hi))
                                       (gf (if (< i 3) gf-lo gf-hi))
                                       (bf0 (if (< i 3) bf-lo bf-hi)))
                                  (declare (type f bfi bfj tfi tfj rf gf bf0))
                                  (when (and (< idx +gpu-max-tris+)
                                             (or q-in
                                                 (not (or (< (max bnxi bnxj tnxj) -1f0) (> (min bnxi bnxj tnxj) 1f0)
                                                          (< (max bnyi bnyj tnyj) -1f0) (> (min bnyi bnyj tnyj) 1f0)))))
                                    (let* ((base (* idx 36))
                                           (qk (max 0 (min 65535 (the (signed-byte 32) (truncate (the (single-float -1f8 1f8) (+ (* 4f0 (+ bdi bdj dj)) zb-k))))))))
                                      (declare (type fixnum base) (type (integer 0 65535) qk))
                                      (setf (aref tk idx) (- 65535 qk)
                                            (aref tv (+ base 0))  bnxi (aref tv (+ base 1))  bnyi (aref tv (+ base 2))  bdi
                                            (aref tv (+ base 3))  bfi  (aref tv (+ base 4))  rf   (aref tv (+ base 5))  gf
                                            (aref tv (+ base 6))  bf0  (aref tv (+ base 7))  1f0  (aref tv (+ base 8))  0f0
                                            (aref tv (+ base 9))  0f0  (aref tv (+ base 10)) stexf (aref tv (+ base 11)) 0f0
                                            (aref tv (+ base 12)) bnxj (aref tv (+ base 13)) bnyj (aref tv (+ base 14)) bdj
                                            (aref tv (+ base 15)) bfj  (aref tv (+ base 16)) rf   (aref tv (+ base 17)) gf
                                            (aref tv (+ base 18)) bf0  (aref tv (+ base 19)) 1f0  (aref tv (+ base 20)) 63.9f0
                                            (aref tv (+ base 21)) 0f0  (aref tv (+ base 22)) stexf (aref tv (+ base 23)) 0f0
                                            (aref tv (+ base 24)) tnxj (aref tv (+ base 25)) tnyj (aref tv (+ base 26)) dj
                                            (aref tv (+ base 27)) tfj  (aref tv (+ base 28)) rf   (aref tv (+ base 29)) gf
                                            (aref tv (+ base 30)) bf0  (aref tv (+ base 31)) 1f0  (aref tv (+ base 32)) 63.9f0
                                            (aref tv (+ base 33)) 63.9f0 (aref tv (+ base 34)) stexf (aref tv (+ base 35)) 0f0)
                                      (incf idx)))
                                  (when (and (< idx +gpu-max-tris+)
                                             (or q-in
                                                 (not (or (< (max bnxi tnxj tnxi) -1f0) (> (min bnxi tnxj tnxi) 1f0)
                                                          (< (max bnyi tnyj tnyi) -1f0) (> (min bnyi tnyj tnyi) 1f0)))))
                                    (let* ((base (* idx 36))
                                           (qk (max 0 (min 65535 (the (signed-byte 32) (truncate (the (single-float -1f8 1f8) (+ (* 4f0 (+ bdi dj di)) zb-k))))))))
                                      (declare (type fixnum base) (type (integer 0 65535) qk))
                                      (setf (aref tk idx) (- 65535 qk)
                                            (aref tv (+ base 0))  bnxi (aref tv (+ base 1))  bnyi (aref tv (+ base 2))  bdi
                                            (aref tv (+ base 3))  bfi  (aref tv (+ base 4))  rf   (aref tv (+ base 5))  gf
                                            (aref tv (+ base 6))  bf0  (aref tv (+ base 7))  1f0  (aref tv (+ base 8))  0f0
                                            (aref tv (+ base 9))  0f0  (aref tv (+ base 10)) stexf (aref tv (+ base 11)) 0f0
                                            (aref tv (+ base 12)) tnxj (aref tv (+ base 13)) tnyj (aref tv (+ base 14)) dj
                                            (aref tv (+ base 15)) tfj  (aref tv (+ base 16)) rf   (aref tv (+ base 17)) gf
                                            (aref tv (+ base 18)) bf0  (aref tv (+ base 19)) 1f0  (aref tv (+ base 20)) 63.9f0
                                            (aref tv (+ base 21)) 63.9f0 (aref tv (+ base 22)) stexf (aref tv (+ base 23)) 0f0
                                            (aref tv (+ base 24)) tnxi (aref tv (+ base 25)) tnyi (aref tv (+ base 26)) di
                                            (aref tv (+ base 27)) tfi  (aref tv (+ base 28)) rf   (aref tv (+ base 29)) gf
                                            (aref tv (+ base 30)) bf0  (aref tv (+ base 31)) 1f0  (aref tv (+ base 32)) 0f0
                                            (aref tv (+ base 33)) 63.9f0 (aref tv (+ base 34)) stexf (aref tv (+ base 35)) 0f0)
                                      (incf idx)))))))
                          (let ((vxi (aref tvx i)) (vyi (aref tvy i))
                                (vxj (aref tvx j)) (vyj (aref tvy j))
                                (sh (if (< i 3) -10 10)))
                            (declare (type f vxi vyi vxj vyj) (type fixnum sh))
                            (setf (surface-tri-count s) idx)
                            (%emit-solid-quad-gpu s side-tex
                                                  vxi (+ vyi dyz) bdi vxj (+ vyj dyz) bdj
                                                  vxj vyj dj vxi vyi di
                                                  (max 0 (+ side-r sh)) (max 0 (+ side-g sh)) (max 0 (+ side-b sh)))
                            (setf idx (surface-tri-count s)))))))
                (setf (surface-tri-count s) idx))
              (dotimes (i 6)
                (when (> (+ (* vx (aref mnx i)) (* vy (aref mny i))) thresh)
                  (let* ((j (if (= i 5) 0 (1+ i)))
                         (sh (if (< i 3) -10 10))
                         (vxi (aref tvx i)) (vyi (aref tvy i)) (di (aref td i))
                         (vxj (aref tvx j)) (vyj (aref tvy j)) (dj (aref td j)))
                    (declare (type fixnum j sh) (type f vxi vyi di vxj vyj dj))
                    (%emit-solid-quad-gpu s side-tex
                                          vxi (+ vyi dyz) (+ di ddz)
                                          vxj (+ vyj dyz) (+ dj ddz)
                                          vxj vyj dj
                                          vxi vyi di
                                          (max 0 (+ side-r sh)) (max 0 (+ side-g sh)) (max 0 (+ side-b sh))))))))))))

(defun draw-line-3d (s tex ax ay az bx by bz width r g b)
  (streak s tex ax ay az bx by bz width width r g b :mode :mix :alpha 235))
