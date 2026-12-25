;;;; Safe, sandboxed live-editable Lisp Doctrines for DEFREIGN (M7).
;;;; Zero Lisp is ever required to play on pad or keyboard—built-in presets work
;;;; out of the box—but players and Generix Workbench tinkerers can export, edit,
;;;; and hot-reload data-only S-expr `defmandate` and `defformation` rules safely
;;;; (*read-eval* is strictly NIL; all modifiers are clamped to balanced budgets).
(defpackage :defreign.doctrines
  (:use :cl)
  (:local-nicknames (:d :defreign.data))
  (:export
   :*custom-mandates* :*custom-formations* :*last-reload-log*
   :doctrines-dir :template-path
   :export-doctrine-template
   :load-doctrines-from-string
   :reload-custom-doctrines
   :find-custom-mandate-rules
   :eval-mandate-rules))
(in-package :defreign.doctrines)

(defparameter *custom-mandates* (make-hash-table :test 'eq))
(defparameter *custom-formations* (make-hash-table :test 'eq))
(defparameter *last-reload-log* nil)

(defun doctrines-dir ()
  (uiop:ensure-directory-pathname
   (merge-pathnames "doctrines/"
                    (uiop:ensure-directory-pathname
                     (or (uiop:getenv "DEFREIGN_DATA") (uiop:xdg-data-home "defreign/"))))))

(defun template-path ()
  (merge-pathnames "custom-doctrines.lisp" (doctrines-dir)))

(defparameter *default-template*
";;;; DEFREIGN Custom S-Expression Doctrines (Safe Data-Only Format)
;;;; Edit in Generix Super-Workbench or any editor, then press [R] inside
;;;; Inspect (X) in DEFREIGN to hot-reload live with zero restart!
;;;;
;;;; Valid Governor Mandate clauses (first matching rule queues that build):
;;;;   (grain-below <n> <build-id>)   (no-granary <build-id>)
;;;;   (no-academy <build-id>)        (no-port <build-id>)
;;;;   (wall-below <lv> <build-id>)   (enemy-near <hexes> <build-id>)
;;;;   (season <kw> <build-id>)       (default <build-id>)
;;;;
;;;; Valid Formation modifiers are clamped to [0.75..1.35] with sum <= 4.55.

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

(defformation :crane-wing
  (:name \"Crane Wing (Refined)\")
  (:counters :iron-wedge)
  (:atk 1.06)
  (:def 1.24)
  (:flank 1.15)
  (:bridge 1.10))
")

(defun export-doctrine-template (&optional (path (template-path)))
  (ensure-directories-exist path)
  (unless (probe-file path)
    (with-open-file (out path :direction :output :if-exists :supersede :external-format :utf-8)
      (write-string *default-template* out)))
  path)

(defun to-keyword (sym)
  (cond ((keywordp sym) sym)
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
      (push (format nil "Skipped unknown mandate id: ~s" id) *last-reload-log*)
      (return-from apply-defmandate nil))
    (let ((clean-rules nil))
      (dolist (r rules)
        (when (and (consp r) (>= (length r) 2))
          (let* ((op (to-keyword (first r)))
                 (bid (to-keyword (car (last r)))))
            (when (and (member op '(:grain-below :no-granary :no-academy :no-port :wall-below :enemy-near :season :default))
                       (valid-build-id-p bid))
              (push (cons op (append (butlast (cdr r)) (list bid))) clean-rules)))))
      (when clean-rules
        (setf clean-rules (nreverse clean-rules))
        (setf (gethash id *custom-mandates*) clean-rules)
        (when (stringp name) (setf (d:mandate-name mdef) name))
        (when (numberp trib) (setf (d:mandate-tribute mdef) (clampf trib 0.05f0 0.50f0)))
        (setf (d:mandate-sexpr mdef)
              (with-output-to-string (s)
                (let ((*print-case* :downcase) (*print-pretty* t))
                  (format s ";; CUSTOM HOT-RELOADED DOCTRINE~%~s" form))))
        (push (format nil "Loaded custom mandate ~a (~d rules)." id (length clean-rules)) *last-reload-log*)
        t))))

(defun apply-defformation (form)
  (let* ((id (to-keyword (second form)))
         (clauses (cddr form))
         (fdef (and id (find id d:*formations* :key #'d:formation-id))))
    (unless fdef
      (push (format nil "Skipped unknown formation id: ~s" id) *last-reload-log*)
      (return-from apply-defformation nil))
    (let* ((name (second (assoc :name clauses :key #'to-keyword)))
           (ctr  (to-keyword (second (assoc :counters clauses :key #'to-keyword))))
           (atk  (clampf (or (second (assoc :atk clauses :key #'to-keyword)) (d:formation-atk fdef)) 0.75f0 1.35f0))
           (def  (clampf (or (second (assoc :def clauses :key #'to-keyword)) (d:formation-def-mult fdef)) 0.75f0 1.35f0))
           (flk  (clampf (or (second (assoc :flank clauses :key #'to-keyword)) (d:formation-flank fdef)) 0.75f0 1.35f0))
           (brg  (clampf (or (second (assoc :bridge clauses :key #'to-keyword)) (d:formation-bridge fdef)) 0.75f0 1.35f0))
           ;; Enforce fair balanced stat envelope (sum <= 4.55) so custom formations stay tactical!
           (tot  (+ atk def flk brg))
           (scale (if (> tot 4.55f0) (/ 4.55f0 tot) 1.0f0)))
      (setf (d:formation-atk fdef)      (* atk scale)
            (d:formation-def-mult fdef) (* def scale)
            (d:formation-flank fdef)    (* flk scale)
            (d:formation-bridge fdef)   (* brg scale))
      (when (stringp name) (setf (d:formation-name fdef) name))
      (when (and ctr (find ctr d:*formations* :key #'d:formation-id))
        (setf (d:formation-counters fdef) ctr))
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
    (setf *last-reload-log* nil)
    (handler-case
        (with-input-from-string (in text)
          (loop for form = (read in nil :eof)
                until (eq form :eof) do
            (when (consp form)
              (let ((head (to-keyword (first form))))
                (case head
                  (:defmandate   (when (apply-defmandate form) (incf count)))
                  (:defformation (when (apply-defformation form) (incf count)))
                  (t (push (format nil "Ignored unsupported form: ~s" head) *last-reload-log*)))))))
      (error (e)
        (push (format nil "Parse error (kept safe defaults): ~a" e) *last-reload-log*)))
    (setf *last-reload-log* (nreverse *last-reload-log*))
    count))

(defun reload-custom-doctrines (&optional (dir (doctrines-dir)))
  "Load all .lisp doctrine files from DIR safely."
  (let ((total 0) (logs nil))
    (when (probe-file dir)
      (dolist (p (directory (merge-pathnames "*.lisp" dir)))
        (incf total (load-doctrines-from-string (uiop:read-file-string p)))
        (setf logs (append logs *last-reload-log*))))
    (setf *last-reload-log* logs)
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
