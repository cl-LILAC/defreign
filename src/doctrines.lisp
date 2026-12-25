;;;; Safe, sandboxed live-editable Lisp Doctrines for DEFREIGN (M7).
;;;; Zero Lisp is ever required to play on pad or keyboard—built-in presets work
;;;; out of the box—but players and Generix Workbench tinkerers can export, edit,
;;;; and hot-reload data-only S-expr `defmandate` and `defformation` rules safely
;;;; (*read-eval* is strictly NIL; all modifiers are clamped to balanced budgets).
(defpackage :defreign.doctrines
  (:use :cl)
  (:local-nicknames (:d :defreign.data))
  (:export
   :*custom-mandates* :*custom-formations*
   :*last-reload-log* :*last-reload-errors* :*last-reload-warnings*
   :reload-status-summary
   :doctrines-dir :template-path
   :export-doctrine-template :export-doctrine-library
   :active-doctrine-counts :reset-custom-doctrines
   :load-doctrines-from-string
   :reload-custom-doctrines
   :find-custom-mandate-rules
   :eval-mandate-rules))
(in-package :defreign.doctrines)

(defparameter *custom-mandates* (make-hash-table :test 'eq))
(defparameter *custom-formations* (make-hash-table :test 'eq))
(defparameter *stock-mandates* (make-hash-table :test 'eq))
(defparameter *stock-formations* (make-hash-table :test 'eq))
(defparameter *last-reload-log* nil)
(defparameter *last-reload-errors* 0)
(defparameter *last-reload-warnings* nil)

(defun record-doctrine-warning (msg)
  (push msg *last-reload-warnings*)
  (push msg *last-reload-log*))

(defun record-doctrine-error (msg)
  (incf *last-reload-errors*)
  (push msg *last-reload-warnings*)
  (push msg *last-reload-log*))

(defun reload-status-summary ()
  "Return (values status-string severity) where severity is :OK, :WARN, or :ERROR."
  (multiple-value-bind (mc fc) (active-doctrine-counts)
    (cond
      ((plusp *last-reload-errors*)
       (values (format nil "RELOAD ERROR (~d): ~a"
                       *last-reload-errors*
                       (or (first *last-reload-warnings*)
                           (car (last *last-reload-log*))
                           "Parse error — safe defaults retained"))
               :error))
      (*last-reload-warnings*
       (values (format nil "CLAMPED / WARNED (~d): ~a"
                       (length *last-reload-warnings*)
                       (first *last-reload-warnings*))
               :warn))
      ((plusp (+ mc fc))
       (values (format nil "VALIDATED OK · ~dM / ~dF custom doctrine(s) live (*read-eval* NIL)" mc fc)
               :ok))
      (t
       (values (or (car (last *last-reload-log*))
                   "Stock Canon & Mandate Presets active (*read-eval* NIL sandbox)")
               :ok)))))

(defun doctrines-dir ()
  (uiop:ensure-directory-pathname
   (merge-pathnames "doctrines/"
                    (uiop:ensure-directory-pathname
                     (or (uiop:getenv "DEFREIGN_DATA") (uiop:xdg-data-home "defreign/"))))))

(defun template-path ()
  (merge-pathnames "custom-doctrines.lisp" (doctrines-dir)))

(defparameter *mandate-starter-template*
";;;; DEFREIGN Custom Governor Mandates (Safe Data-Only S-Expressions)
;;;; Edit in Generix Super-Workbench or any editor, then press [R] inside
;;;; Inspect (X) in DEFREIGN to hot-reload live with zero restart!
;;;;
;;;; Supported rule clauses (first matching rule queues that build):
;;;;   (grain-below <n> <build-id>)   (no-granary <build-id>)
;;;;   (no-academy <build-id>)        (no-port <build-id>)
;;;;   (wall-below <lv> <build-id>)   (enemy-near <hexes> <build-id>)
;;;;   (season <kw> <build-id>)       (default <build-id>)

(defmandate :fortify
  (:name \"Iron River Bastion\")
  (:tribute 0.25)
  (:rules
    ((grain-below 150 :terraced-farm)
     (no-granary :granary)
     (enemy-near 5 :levy-infantry)
     (wall-below 2 :citadel-walls)
     (season :autumn :watchtower)
     (default :levy-ranged))))

(defmandate :grow
  (:name \"Jade Granary Harvest\")
  (:tribute 0.18)
  (:rules
    ((grain-below 200 :terraced-farm)
     (no-granary :granary)
     (no-academy :academy)
     (no-port :river-port)
     (default :stone-road))))
")

(defparameter *formation-starter-template*
";;;; DEFREIGN Custom Battle Formations (Safe Data-Only S-Expressions)
;;;; All modifiers are clamped to [0.75..1.35] with sum <= 4.55 so custom
;;;; doctrines stay sharp and tactically balanced without breaking gameplay.

(defformation :crane-wing
  (:name \"Crane Wing (Refined)\")
  (:counters :iron-wedge)
  (:atk 1.06)
  (:def 1.24)
  (:flank 1.15)
  (:bridge 1.10))

(defformation :iron-wedge
  (:name \"Iron Wedge (Vanguard)\")
  (:counters :tortoise-shell)
  (:atk 1.28)
  (:def 0.94)
  (:flank 1.18)
  (:bridge 1.12))
")

(defparameter *doctrines-guide-text*
"DEFREIGN LIVE DOCTRINES QUICK REFERENCE
=======================================
Safety: *READ-EVAL* is strictly NIL. Only data-only (defmandate ...) and
(defformation ...) forms are accepted; invalid syntax safely keeps defaults.

Mandate IDs:    :grow :fortify :supply-hub :frontier-war
Formation IDs:  :crane-wing :iron-wedge :tortoise-shell :ambush-mist :river-barge :fire-arrow
Seasons:        :spring :summer :autumn :winter
City/Tile IDs:  :terraced-farm :iron-mine :stone-road :river-port :watchtower :frontier-fort
                :granary :academy :citadel-walls :settler-expedition
                :levy-infantry :levy-ranged :levy-cavalry :levy-siege

Inside DEFREIGN Inspect (X):
  [A] Export 3-file starter library to this folder
  [R] Hot-reload all *.lisp files in this folder live
  [Y] Revert all custom overrides back to stock presets
")

(defun export-doctrine-library (&optional (dir (doctrines-dir)))
  "Export 3 well-documented starter doctrine files into DIR (non-destructive if present)."
  (let* ((dpath (uiop:ensure-directory-pathname dir))
         (p1 (merge-pathnames "01-custom-mandate.lisp" dpath))
         (p2 (merge-pathnames "02-custom-formation.lisp" dpath))
         (p3 (merge-pathnames "03-doctrines-guide.txt" dpath)))
    (ensure-directories-exist p1)
    (dolist (pair (list (cons p1 *mandate-starter-template*)
                        (cons p2 *formation-starter-template*)
                        (cons p3 *doctrines-guide-text*)))
      (unless (probe-file (car pair))
        (with-open-file (out (car pair) :direction :output :if-exists :supersede :external-format :utf-8)
          (write-string (cdr pair) out))))
    (values dpath (list p1 p2 p3))))

(defun export-doctrine-template (&optional (path (template-path)))
  (export-doctrine-library (uiop:pathname-directory-pathname path))
  (uiop:pathname-directory-pathname path))

(defun active-doctrine-counts ()
  "Return (values custom-mandates-count custom-formations-count)."
  (values (hash-table-count *custom-mandates*)
          (hash-table-count *custom-formations*)))

(defun snapshot-stock-mandate (mdef)
  (unless (gethash (d:mandate-id mdef) *stock-mandates*)
    (setf (gethash (d:mandate-id mdef) *stock-mandates*)
          (list (d:mandate-name mdef) (d:mandate-tribute mdef) (d:mandate-sexpr mdef)))))

(defun snapshot-stock-formation (fdef)
  (unless (gethash (d:formation-id fdef) *stock-formations*)
    (setf (gethash (d:formation-id fdef) *stock-formations*)
          (list (d:formation-name fdef) (d:formation-counters fdef)
                (d:formation-atk fdef) (d:formation-def-mult fdef)
                (d:formation-flank fdef) (d:formation-bridge fdef)
                (d:formation-sexpr fdef)))))

(defun reset-custom-doctrines ()
  "Revert all custom Mandate & Formation overrides back to stock Canon defaults."
  (maphash (lambda (id snap)
             (let ((mdef (find id d:*mandates* :key #'d:mandate-id)))
               (when mdef
                 (setf (d:mandate-name mdef) (first snap)
                       (d:mandate-tribute mdef) (second snap)
                       (d:mandate-sexpr mdef) (third snap)))))
           *stock-mandates*)
  (maphash (lambda (id snap)
             (let ((fdef (find id d:*formations* :key #'d:formation-id)))
               (when fdef
                 (setf (d:formation-name fdef) (first snap)
                       (d:formation-counters fdef) (second snap)
                       (d:formation-atk fdef) (third snap)
                       (d:formation-def-mult fdef) (fourth snap)
                       (d:formation-flank fdef) (fifth snap)
                       (d:formation-bridge fdef) (sixth snap)
                       (d:formation-sexpr fdef) (seventh snap)))))
           *stock-formations*)
  (clrhash *custom-mandates*)
  (clrhash *custom-formations*)
  (setf *last-reload-errors* 0
        *last-reload-warnings* nil
        *last-reload-log* (list "Reverted to stock Imperial Canon Mandates & Formations."))
  t)

(defun to-keyword (sym)
  (cond ((null sym) nil)
        ((keywordp sym) sym)
        ((symbolp sym) (intern (symbol-name sym) :keyword))
        (t nil)))

(defun valid-build-id-p (id)
  (and (keywordp id) (not (null (d:find-build id)))))

(defun clampf (v lo hi)
  (max (float lo 1f0) (min (float hi 1f0) (float v 1f0))))

(defun apply-defmandate (form)
  (let* ((id (to-keyword (second form)))
         (clauses (cddr form))
         (name (second (assoc :name clauses :key #'to-keyword)))
         (trib (second (assoc :tribute clauses :key #'to-keyword)))
         (rules (second (assoc :rules clauses :key #'to-keyword)))
         (mdef (and id (find id d:*mandates* :key #'d:mandate-id))))
    (unless mdef
      (record-doctrine-error (format nil "Skipped unknown mandate id: ~s" id))
      (return-from apply-defmandate nil))
    (snapshot-stock-mandate mdef)
    (let ((clean-rules nil) (dropped 0))
      (dolist (r rules)
        (if (and (consp r) (>= (length r) 2))
            (let* ((op (to-keyword (first r)))
                   (bid (to-keyword (car (last r)))))
              (if (and (member op '(:grain-below :no-granary :no-academy :no-port :wall-below :enemy-near :season :default))
                       (valid-build-id-p bid))
                  (push (cons op (append (butlast (cdr r)) (list bid))) clean-rules)
                  (progn
                    (incf dropped)
                    (record-doctrine-warning
                     (format nil "Mandate ~a: dropped invalid rule (~s -> ~s)." id op bid)))))
            (progn
              (incf dropped)
              (record-doctrine-warning
               (format nil "Mandate ~a: dropped malformed rule ~s." id r)))))
      (unless clean-rules
        (record-doctrine-warning
         (format nil "Mandate ~a: 0 valid rules (~d dropped) — kept stock." id dropped))
        (return-from apply-defmandate nil))
      (setf clean-rules (nreverse clean-rules))
      (setf (gethash id *custom-mandates*) clean-rules)
      (when (stringp name) (setf (d:mandate-name mdef) name))
      (when (numberp trib)
        (let* ((raw (float trib 1f0))
               (clamped (clampf raw 0.05f0 0.50f0)))
          (when (> (abs (- raw clamped)) 0.001f0)
            (record-doctrine-warning
             (format nil "Mandate ~a: tribute ~,2f clamped to ~,2f [0.05..0.50]." id raw clamped)))
          (setf (d:mandate-tribute mdef) clamped)))
      (setf (d:mandate-sexpr mdef)
            (with-output-to-string (s)
              (let ((*print-case* :downcase) (*print-pretty* t))
                (format s ";; CUSTOM HOT-RELOADED DOCTRINE~%~s" form))))
      (push (format nil "Loaded custom mandate ~a (~d rules)." id (length clean-rules)) *last-reload-log*)
      t)))

(defun apply-defformation (form)
  (let* ((id (to-keyword (second form)))
         (clauses (cddr form))
         (fdef (and id (find id d:*formations* :key #'d:formation-id))))
    (unless fdef
      (record-doctrine-error (format nil "Skipped unknown formation id: ~s" id))
      (return-from apply-defformation nil))
    (snapshot-stock-formation fdef)
    (let* ((name (second (assoc :name clauses :key #'to-keyword)))
           (ctr  (to-keyword (second (assoc :counters clauses :key #'to-keyword))))
           (raw-atk (or (second (assoc :atk clauses :key #'to-keyword)) (d:formation-atk fdef)))
           (raw-def (or (second (assoc :def clauses :key #'to-keyword)) (d:formation-def-mult fdef)))
           (raw-flk (or (second (assoc :flank clauses :key #'to-keyword)) (d:formation-flank fdef)))
           (raw-brg (or (second (assoc :bridge clauses :key #'to-keyword)) (d:formation-bridge fdef)))
           (atk  (clampf raw-atk 0.75f0 1.35f0))
           (def  (clampf raw-def 0.75f0 1.35f0))
           (flk  (clampf raw-flk 0.75f0 1.35f0))
           (brg  (clampf raw-brg 0.75f0 1.35f0))
           ;; Enforce fair balanced stat envelope (sum <= 4.55) so custom formations stay tactical!
           (tot  (+ atk def flk brg))
           (scale (if (> tot 4.55f0) (/ 4.55f0 tot) 1.0f0)))
      (when (or (> (abs (- (float raw-atk 1f0) atk)) 0.001f0)
                (> (abs (- (float raw-def 1f0) def)) 0.001f0)
                (> (abs (- (float raw-flk 1f0) flk)) 0.001f0)
                (> (abs (- (float raw-brg 1f0) brg)) 0.001f0))
        (record-doctrine-warning
         (format nil "Formation ~a: stat clamped to [0.75..1.35] balance envelope." id)))
      (when (< scale 0.999f0)
        (record-doctrine-warning
         (format nil "Formation ~a: stat sum ~,2f > 4.55 — auto-scaled to budget." id tot)))
      (setf (d:formation-atk fdef)      (* atk scale)
            (d:formation-def-mult fdef) (* def scale)
            (d:formation-flank fdef)    (* flk scale)
            (d:formation-bridge fdef)   (* brg scale))
      (when (stringp name) (setf (d:formation-name fdef) name))
      (when ctr
        (if (find ctr d:*formations* :key #'d:formation-id)
            (setf (d:formation-counters fdef) ctr)
            (record-doctrine-warning
             (format nil "Formation ~a: unknown counter target ~s kept stock." id ctr))))
      (setf (d:formation-sexpr fdef)
            (format nil ";; CUSTOM HOT-RELOADED DOCTRINE (Budget-Clamped)~%(defformation ~a~%  (:name ~s)~%  (:counters ~s)~%  (:modifiers (:atk ~,2f :def ~,2f :flank ~,2f :bridge ~,2f)))"
                    (string-downcase (symbol-name id)) (d:formation-name fdef) (d:formation-counters fdef)
                    (d:formation-atk fdef) (d:formation-def-mult fdef) (d:formation-flank fdef) (d:formation-bridge fdef)))
      (setf (gethash id *custom-formations*) t)
      (push (format nil "Loaded custom formation ~a (atk ~,2f def ~,2f)." id (d:formation-atk fdef) (d:formation-def-mult fdef))
            *last-reload-log*)
      t)))

(defun load-doctrines-from-string (text)
  "Safely parse data-only S-expr doctrines with *READ-EVAL* strictly NIL."
  (let ((*read-eval* nil)
        (*package* (find-package :defreign.doctrines))
        (count 0))
    (setf *last-reload-log* nil
          *last-reload-errors* 0
          *last-reload-warnings* nil)
    (handler-case
        (with-input-from-string (in text)
          (loop for form = (read in nil :eof)
                until (eq form :eof) do
            (when (consp form)
              (let ((head (to-keyword (first form))))
                (case head
                  (:defmandate   (when (apply-defmandate form) (incf count)))
                  (:defformation (when (apply-defformation form) (incf count)))
                  (t (record-doctrine-error (format nil "Ignored unsupported form: ~s" head))))))))
      (error (e)
        (record-doctrine-error (format nil "Parse error (kept safe defaults): ~a" e))))
    (setf *last-reload-log* (nreverse *last-reload-log*)
          *last-reload-warnings* (nreverse *last-reload-warnings*))
    count))

(defun reload-custom-doctrines (&optional (dir (doctrines-dir)))
  "Load all .lisp doctrine files from DIR safely."
  (let ((total 0) (errs 0) (logs nil) (warns nil))
    (when (probe-file dir)
      (dolist (p (sort (copy-list (directory (merge-pathnames "*.lisp" dir))) #'string< :key #'namestring))
        (incf total (load-doctrines-from-string (uiop:read-file-string p)))
        (incf errs *last-reload-errors*)
        (setf logs (append logs *last-reload-log*)
              warns (append warns *last-reload-warnings*))))
    (setf *last-reload-log* logs
          *last-reload-errors* errs
          *last-reload-warnings* warns)
    total))

(defun find-custom-mandate-rules (mandate-id)
  (gethash mandate-id *custom-mandates*))

(defun eval-mandate-rules (rules &key grain granary-p academy-p port-p wall-level season enemy-dist)
  "Evaluate a validated list of custom mandate rules; return chosen build-id or NIL."
  (dolist (r rules nil)
    (let ((op (first r)) (bid (car (last r))))
      (when (case op
              (:grain-below (and (numberp (second r)) (< grain (second r))))
              (:no-granary  (not granary-p))
              (:no-academy  (not academy-p))
              (:no-port     (not port-p))
              (:wall-below  (and (numberp (second r)) (< wall-level (second r))))
              (:enemy-near  (and (numberp (second r)) enemy-dist (<= enemy-dist (second r))))
              (:season      (eq season (to-keyword (second r))))
              (:default     t)
              (t            nil))
        (return bid)))))
