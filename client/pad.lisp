;;;; Zero-C Linux evdev gamepad driver for DEFREIGN.
;;;; Reads D-pad, Left Stick, Right Stick, A/B/X/Y, LB/RB, LT/RT, Start/Select
;;;; into pre-allocated buffers so idle polling allocates zero bytes.
(defpackage :defreign.pad
  (:use :cl)
  (:export
   :+up+ :+down+ :+left+ :+right+ :+a+ :+b+ :+x+ :+y+
   :+lb+ :+rb+ :+lt+ :+rt+ :+start+ :+select+
   :+rup+ :+rdown+ :+rleft+ :+rright+
   :pads :make-pads* :close-pads :poll-pads :pads-mask :pads-edge))
(in-package :defreign.pad)

(defconstant +event+ 24)

(defconstant +up+     (ash 1 0))
(defconstant +down+   (ash 1 1))
(defconstant +left+   (ash 1 2))
(defconstant +right+  (ash 1 3))
(defconstant +a+      (ash 1 4))
(defconstant +b+      (ash 1 5))
(defconstant +x+      (ash 1 6))
(defconstant +y+      (ash 1 7))
(defconstant +lb+     (ash 1 8))
(defconstant +rb+     (ash 1 9))
(defconstant +lt+     (ash 1 10))
(defconstant +rt+     (ash 1 11))
(defconstant +start+  (ash 1 12))
(defconstant +select+ (ash 1 13))
(defconstant +rup+    (ash 1 14))
(defconstant +rdown+  (ash 1 15))
(defconstant +rleft+  (ash 1 16))
(defconstant +rright+ (ash 1 17))

(defstruct pad
  (fd -1 :type fixnum)
  (swapped nil)
  (keys 0 :type fixnum) (hat 0 :type fixnum) (lstick 0 :type fixnum) (rstick 0 :type fixnum) (trig 0 :type fixnum)
  (low-x -12000 :type fixnum) (high-x 12000 :type fixnum)
  (low-y -12000 :type fixnum) (high-y 12000 :type fixnum)
  (low-rx -12000 :type fixnum) (high-rx 12000 :type fixnum)
  (low-ry -12000 :type fixnum) (high-ry 12000 :type fixnum)
  (trig-hi 120 :type fixnum)
  (rest 0 :type fixnum))

(defstruct (pads (:constructor %make-pads))
  (list () :type list)
  (watch nil) (due 0 :type (or null fixnum))
  (mask 0 :type fixnum)
  (prev 0 :type fixnum)
  (edge 0 :type fixnum)
  (bytes (make-array (* 32 +event+) :element-type '(unsigned-byte 8)) :type (simple-array (unsigned-byte 8) (*))))

(defun pad-mask (p) (logior (pad-keys p) (pad-hat p) (pad-lstick p) (pad-rstick p) (pad-trig p)))

(defun key-bit (p code)
  (case code
    (#x130 +a+) (#x131 +b+)
    (#x133 (if (pad-swapped p) +y+ +x+))
    (#x134 (if (pad-swapped p) +x+ +y+))
    (#x136 +lb+) (#x137 +rb+)
    (#x138 +lt+) (#x139 +rt+)
    (#x13a +select+) (#x13b +start+)
    (#x220 +up+) (#x221 +down+) (#x222 +left+) (#x223 +right+)
    (t 0)))

(defun decode (p type code value)
  (declare (type fixnum type code value))
  (flet ((way (val lo hi less more) (cond ((< val lo) less) ((> val hi) more) (t 0))))
    (case type
      (1 (let ((bit (key-bit p code)))
           (setf (pad-keys p) (if (zerop value) (logandc2 (pad-keys p) bit) (logior (pad-keys p) bit)))))
      (3 (case code
           (#x10 (setf (pad-hat p) (logior (logand (pad-hat p) (logior +up+ +down+))
                                           (way value (- (pad-rest p)) (pad-rest p) +left+ +right+))))
           (#x11 (setf (pad-hat p) (logior (logand (pad-hat p) (logior +left+ +right+))
                                           (way value (- (pad-rest p)) (pad-rest p) +up+ +down+))))
           (0 (setf (pad-lstick p) (logior (logand (pad-lstick p) (logior +up+ +down+))
                                           (way value (pad-low-x p) (pad-high-x p) +left+ +right+))))
           (1 (setf (pad-lstick p) (logior (logand (pad-lstick p) (logior +left+ +right+))
                                           (way value (pad-low-y p) (pad-high-y p) +up+ +down+))))
           (3 (setf (pad-rstick p) (logior (logand (pad-rstick p) (logior +rup+ +rdown+))
                                           (way value (pad-low-rx p) (pad-high-rx p) +rleft+ +rright+))))
           (4 (setf (pad-rstick p) (logior (logand (pad-rstick p) (logior +rleft+ +rright+))
                                           (way value (pad-low-ry p) (pad-high-ry p) +rup+ +rdown+))))
           (2 (setf (pad-trig p) (if (> value (pad-trig-hi p)) (logior (pad-trig p) +lt+) (logandc2 (pad-trig p) +lt+))))
           (5 (setf (pad-trig p) (if (> value (pad-trig-hi p)) (logior (pad-trig p) +rt+) (logandc2 (pad-trig p) +rt+)))))))))

(defun ask (fd number size bytes)
  (sb-sys:with-pinned-objects (bytes)
    (<= 0 (sb-alien:alien-funcall
           (sb-alien:extern-alien "ioctl" (function sb-alien:int sb-alien:int sb-alien:unsigned-long sb-sys:system-area-pointer))
           fd (logior (ash 2 30) (ash size 16) (ash #x45 8) number) (sb-sys:vector-sap bytes)))))

(defun s32 (bytes at)
  (let ((v (logior (aref bytes at) (ash (aref bytes (+ at 1)) 8) (ash (aref bytes (+ at 2)) 16) (ash (aref bytes (+ at 3)) 24))))
    (if (logbitp 31 v) (- v #x100000000) v)))

(defun open-pad (path)
  (let ((fd (ignore-errors (sb-posix:open path (logior sb-posix:o-rdonly sb-posix:o-nonblock)))) (kept nil))
    (when fd
      (unwind-protect
           (let ((bits (make-array 96 :element-type '(unsigned-byte 8) :initial-element 0))
                 (name (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0)))
             (when (and (ask fd #x21 96 bits) (logbitp (mod #x130 8) (aref bits (floor #x130 8))))
               (ask fd #x06 256 name)
               (let* ((nm (string-downcase (map 'string #'code-char (subseq name 0 (position 0 name)))))
                      (p (make-pad :fd fd :swapped (notany (lambda (s) (search s nm))
                                                           '("sony" "playstation" "dualsense" "dualshock" "wireless controller" "nintendo" "joy-con")))))
                 (flet ((range (axis)
                          (let ((v (make-array 24 :element-type '(unsigned-byte 8) :initial-element 0)))
                            (ask fd (+ #x40 axis) 24 v)
                            (let* ((lo (s32 v 4)) (hi (s32 v 8)) (mid (floor (+ lo hi) 2)) (aw (max 1 (floor (* 2 (- hi lo)) 9))))
                              (values (- mid aw) (+ mid aw) (if (<= (- hi lo) 2) 0 aw))))))
                   (setf (values (pad-low-x p) (pad-high-x p)) (range 0)
                         (values (pad-low-y p) (pad-high-y p)) (range 1)
                         (values (pad-low-rx p) (pad-high-rx p)) (range 3)
                         (values (pad-low-ry p) (pad-high-ry p)) (range 4)
                         (pad-rest p) (nth-value 2 (range #x10))))
                 (setf kept p))))
        (unless kept (sb-posix:close fd))))
    kept))

(defun drop-pads (pads)
  (dolist (p (pads-list pads)) (ignore-errors (sb-posix:close (pad-fd p))))
  (setf (pads-list pads) () (pads-mask pads) 0 (pads-prev pads) 0 (pads-edge pads) 0))

(defun close-pads (pads)
  (drop-pads pads)
  (when (pads-watch pads) (ignore-errors (sb-posix:close (pads-watch pads))))
  (setf (pads-watch pads) nil (pads-due pads) 0))

(defun watch-devices (pads)
  (let ((fd (sb-alien:alien-funcall (sb-alien:extern-alien "inotify_init1" (function sb-alien:int sb-alien:int)) #o2004000)))
    (when (>= fd 0)
      (sb-alien:alien-funcall
       (sb-alien:extern-alien "inotify_add_watch" (function sb-alien:int sb-alien:int sb-alien:c-string sb-alien:unsigned-int))
       fd "/dev/input" #x304)
      (setf (pads-watch pads) fd))))

(defun look-for-pads (pads)
  (drop-pads pads)
  (setf (pads-list pads)
        (loop for path in (directory "/dev/input/event*" :resolve-symlinks nil)
              for p = (open-pad (namestring path)) when p collect p)))

(declaim (inline take))
(defun take (fd bytes)
  (declare (type fixnum fd) (type (simple-array (unsigned-byte 8) (*)) bytes))
  (let ((n (sb-sys:with-pinned-objects (bytes)
             (sb-alien:alien-funcall
              (sb-alien:extern-alien "read" (function sb-alien:long sb-alien:int sb-sys:system-area-pointer sb-alien:unsigned-long))
              fd (sb-sys:vector-sap bytes) (length bytes)))))
    (and (plusp n) n)))

(defun make-pads* () (%make-pads))

(defun poll-pads (pads)
  (let ((now (get-internal-real-time)) (bytes (pads-bytes pads)))
    (declare (type fixnum now))
    (unless (pads-watch pads) (watch-devices pads))
    (when (and (pads-watch pads) (take (pads-watch pads) bytes))
      (setf (pads-due pads) (+ now (floor internal-time-units-per-second 4))))
    (when (and (pads-due pads) (>= now (pads-due pads)))
      (setf (pads-due pads) nil)
      (look-for-pads pads))
    (setf (pads-prev pads) (pads-mask pads) (pads-mask pads) 0)
    (dolist (p (pads-list pads))
      (loop
        (let ((n (take (pad-fd p) bytes)))
          (unless n (return))
          (loop for at from 0 below n by +event+
                do (decode p (logior (aref bytes (+ at 16)) (ash (aref bytes (+ at 17)) 8))
                           (logior (aref bytes (+ at 18)) (ash (aref bytes (+ at 19)) 8))
                           (s32 bytes (+ at 20))))
          (when (< n (length bytes)) (return))))
      (setf (pads-mask pads) (logior (pads-mask pads) (pad-mask p))))
    (setf (pads-edge pads) (logandc2 (pads-mask pads) (pads-prev pads)))
    pads))
