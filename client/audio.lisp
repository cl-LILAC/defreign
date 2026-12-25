;;;; Subtle procedural antiquity PipeWire audio cues for DEFREIGN (M8).
;;;; Zero external sound files: synthesizes warm woodblock taps, bronze bells,
;;;; war-horns, steel duel clashes, siege drums & pentatonic stone chimes as
;;;; cached 22.05kHz PCM WAVs and dispatches non-blockingly via pw-play.
;;;; Never runs on idle polls (preserves 0 B steady-state idle discipline).
(defpackage :defreign.audio
  (:use :cl)
  (:export
   :*audio-enabled*
   :toggle-audio
   :synthesize-cue-wav
   :ensure-sfx-cache
   :play-sfx))
(in-package :defreign.audio)

(defparameter *audio-enabled* t)
(defparameter *sample-rate* 22050)
(defparameter *sfx-paths* (make-hash-table :test 'eq))
(defparameter *last-play-ms* 0)

(defun sfx-dir ()
  (uiop:ensure-directory-pathname
   (merge-pathnames "sfx/"
                    (uiop:ensure-directory-pathname
                     (or (uiop:getenv "DEFREIGN_DATA") (uiop:xdg-data-home "defreign/"))))))

(defun write-le16 (buf off v)
  (let ((u (logand #xffff (round v))))
    (setf (aref buf off) (logand #xff u)
          (aref buf (1+ off)) (logand #xff (ash u -8)))))

(defun write-le32 (buf off v)
  (let ((u (logand #xffffffff (round v))))
    (setf (aref buf off)       (logand #xff u)
          (aref buf (+ off 1)) (logand #xff (ash u -8))
          (aref buf (+ off 2)) (logand #xff (ash u -16))
          (aref buf (+ off 3)) (logand #xff (ash u -24)))))

(defun encode-pcm16-wav (samples)
  "Wrap a vector of float samples in [-1, 1] into a standard 16-bit mono PCM WAV byte vector."
  (let* ((n (length samples))
         (data-bytes (* n 2))
         (buf (make-array (+ 44 data-bytes) :element-type '(unsigned-byte 8) :initial-element 0)))
    (loop for ch across "RIFF" for i from 0 do (setf (aref buf i) (char-code ch)))
    (write-le32 buf 4 (+ 36 data-bytes))
    (loop for ch across "WAVEfmt " for i from 8 do (setf (aref buf i) (char-code ch)))
    (write-le32 buf 16 16)
    (write-le16 buf 20 1)
    (write-le16 buf 22 1)
    (write-le32 buf 24 *sample-rate*)
    (write-le32 buf 28 (* *sample-rate* 2))
    (write-le16 buf 32 2)
    (write-le16 buf 34 16)
    (loop for ch across "data" for i from 36 do (setf (aref buf i) (char-code ch)))
    (write-le32 buf 40 data-bytes)
    (dotimes (i n buf)
      (let* ((f (max -0.98f0 (min 0.98f0 (aref samples i))))
             (s (round (* f 32000f0))))
        (write-le16 buf (+ 44 (* i 2)) s)))))

(defparameter *all-cues*
  '(:click :found :horn :duel :breach :season :winter :oath :volley :bombard :ritual :victory :revolt :scroll :omen :coin :plunder :blockade :festival :laureate :bandit :bridge :coalition :mentor :seal :granary :treaty :anvil :highway :decree))

(defun synthesize-cue-wav (cue)
  "Synthesize a procedural antiquity SFX cue to 16-bit mono PCM WAV bytes."
  (let* ((dur (ecase cue
                (:click   0.055f0)
                (:found   0.42f0)
                (:horn    0.46f0)
                (:duel    0.36f0)
                (:breach  0.30f0)
                (:season  0.48f0)
                (:winter  0.52f0)
                (:oath    0.68f0)
                (:volley  0.22f0)
                (:bombard 0.44f0)
                (:ritual  0.58f0)
                (:victory 0.85f0)
                (:revolt  0.65f0)
                (:scroll  0.26f0)
                (:omen    0.72f0)
                (:coin    0.24f0)
                (:plunder 0.48f0)
                (:blockade 0.62f0)
                (:festival 0.64f0)
                (:laureate 0.56f0)
                (:bandit    0.46f0)
                (:bridge    0.48f0)
                (:coalition 0.70f0)
                (:mentor    0.62f0)
                (:seal      0.66f0)
                (:granary   0.52f0)
                (:treaty    0.58f0)
                (:anvil     0.50f0)
                (:highway   0.46f0)
                (:decree    0.64f0)))
         (n (round (* dur *sample-rate*)))
         (samples (make-array n :element-type 'single-float :initial-element 0f0))
         (twopi (* 2.0d0 pi))
         (sr (float *sample-rate* 1.0d0)))
    (dotimes (i n)
      (let* ((ti (/ (float i 1.0d0) sr))
             (u (/ (float i 1.0d0) (float (max 1 n) 1.0d0)))
             (val
               (ecase cue
                 (:click
                  ;; Crisp lacquered woodblock tap
                  (let ((env (exp (* -62.0d0 ti))))
                    (* 0.30d0 env (+ (sin (* twopi 520.0d0 ti))
                                     (* 0.45d0 (sin (* twopi 1180.0d0 ti)))))))
                 (:found
                  ;; Resonant bronze court bell + warm fifth
                  (let ((env (* (min 1.0d0 (* ti 90.0d0)) (exp (* -6.2d0 ti)))))
                    (* 0.34d0 env (+ (sin (* twopi 330.0d0 ti))
                                     (* 0.55d0 (sin (* twopi 495.0d0 ti)))
                                     (* 0.25d0 (sin (* twopi 990.0d0 ti)))))))
                 (:horn
                  ;; Deep antiquity bronze war-horn call
                  (let* ((atk (min 1.0d0 (* ti 14.0d0)))
                         (rel (if (> u 0.72d0) (max 0.0d0 (/ (- 1.0d0 u) 0.28d0)) 1.0d0))
                         (f (+ 146.8d0 (* 18.0d0 (min 1.0d0 (* ti 5.0d0))))))
                    (* 0.30d0 atk rel (+ (sin (* twopi f ti))
                                         (* 0.45d0 (sin (* twopi (* 2.0d0 f) ti)))
                                         (* 0.22d0 (sin (* twopi (* 3.0d0 f) ti)))))))
                 (:duel
                  ;; Metallic steel clash + shimmering overtones
                  (let* ((env (exp (* -9.5d0 ti)))
                         (noise (* 0.35d0 (exp (* -45.0d0 ti)) (sin (* twopi 3710.0d0 ti (1+ (* 0.2d0 (sin (* 90.0d0 ti)))))))))
                    (* 0.32d0 (+ (* env (+ (* 0.6d0 (sin (* twopi 1480.0d0 ti)))
                                           (* 0.4d0 (sin (* twopi 2290.0d0 ti)))))
                                 noise))))
                 (:breach
                  ;; Low timber-boom siege drum impact
                  (let* ((env (exp (* -11.0d0 ti)))
                         (f (+ 58.0d0 (* 90.0d0 (exp (* -28.0d0 ti))))))
                    (* 0.38d0 env (+ (sin (* twopi f ti))
                                     (* 0.35d0 (sin (* twopi (* 1.6d0 f) ti)))))))
                 (:season
                  ;; Gentle pentatonic stone-chime (D5 -> E5 -> A5)
                  (let* ((note-f (cond ((< ti 0.14d0) 587.3d0)
                                       ((< ti 0.28d0) 659.3d0)
                                       (t 880.0d0)))
                         (lt (cond ((< ti 0.14d0) ti)
                                   ((< ti 0.28d0) (- ti 0.14d0))
                                   (t (- ti 0.28d0))))
                         (env (* (min 1.0d0 (* lt 110.0d0)) (exp (* -9.5d0 lt)))))
                    (* 0.26d0 env (+ (sin (* twopi note-f lt))
                                     (* 0.30d0 (sin (* twopi (* 2.0d0 note-f) lt)))))))
                 (:winter
                  ;; Crystalline Winter frost chime & crisp high mountain wind shimmer (B5 -> E6)
                  (let* ((nf (if (< ti 0.22d0) 987.8d0 1318.5d0))
                         (lt (if (< ti 0.22d0) ti (- ti 0.22d0)))
                         (env (* (min 1.0d0 (* lt 95.0d0)) (exp (* -7.0d0 lt))))
                         (frost (* 0.12d0 (sin (* pi u)) (sin (* twopi 2480.0d0 ti (1+ (* 0.25d0 (sin (* 42.0d0 ti)))))))))
                    (* 0.24d0 (+ (* env (+ (sin (* twopi nf lt))
                                           (* 0.42d0 (sin (* twopi (* 2.0d0 nf) lt)))))
                                 frost))))
                 (:oath
                  ;; Ceremonial Sworn Brotherhood jade-bell & guzheng chord (D4 + A4 + D5 + F#5)
                  (let* ((env (* (min 1.0d0 (* ti 55.0d0)) (exp (* -4.2d0 ti))))
                         (pluck (* (min 1.0d0 (* ti 140.0d0)) (exp (* -11.0d0 ti)))))
                    (* 0.28d0 (+ (* env (+ (* 0.55d0 (sin (* twopi 293.7d0 ti)))
                                           (* 0.45d0 (sin (* twopi 440.0d0 ti)))
                                           (* 0.35d0 (sin (* twopi 587.3d0 ti)))))
                                 (* pluck 0.40d0 (sin (* twopi 740.0d0 ti)))))))
                 (:volley
                  ;; Soft bowstring snap + feathered arrow-swarm whoosh
                  (let* ((snap (* (exp (* -48.0d0 ti)) (sin (* twopi 290.0d0 ti))))
                         (whoosh (* (sin (* pi u)) (exp (* -6.0d0 ti))
                                    (sin (* twopi (+ 900.0d0 (* 1400.0d0 u)) ti (1+ (* 0.35d0 (sin (* 170.0d0 ti)))))))))
                    (* 0.22d0 (+ (* 0.55d0 snap) (* 0.45d0 whoosh)))))
                 (:ritual
                  ;; Shimmering pentatonic wind-chime swell (A5 + B5 + D6 harmonic shimmer)
                  (let ((env (* (min 1.0d0 (* ti 8.0d0)) (exp (* -4.2d0 ti)))))
                    (* 0.24d0 env (+ (sin (* twopi 880.0d0 ti))
                                     (* 0.65d0 (sin (* twopi 987.8d0 ti)))
                                     (* 0.50d0 (sin (* twopi 1174.7d0 ti)))))))
                 (:victory
                  ;; Ascending 4-note imperial bronze fanfare (D4 -> F#4 -> A4 -> D5)
                  (let* ((nf (cond ((< ti 0.16d0) 293.7d0)
                                   ((< ti 0.32d0) 370.0d0)
                                   ((< ti 0.48d0) 440.0d0)
                                   (t 587.3d0)))
                         (lt (cond ((< ti 0.16d0) ti)
                                   ((< ti 0.32d0) (- ti 0.16d0))
                                   ((< ti 0.48d0) (- ti 0.32d0))
                                   (t (- ti 0.48d0))))
                         (env (* (min 1.0d0 (* lt 80.0d0)) (exp (* -5.0d0 lt)))))
                    (* 0.30d0 env (+ (sin (* twopi nf lt))
                                     (* 0.45d0 (sin (* twopi (* 2.0d0 nf) lt)))
                                     (* 0.20d0 (sin (* twopi (* 3.0d0 nf) lt)))))))
                 (:revolt
                  ;; Ominous deep bronze warning gong with slow beating shimmer
                  (let ((env (* (min 1.0d0 (* ti 55.0d0)) (exp (* -3.8d0 ti)))))
                    (* 0.34d0 env (+ (sin (* twopi 110.0d0 ti))
                                     (* 0.70d0 (sin (* twopi 113.5d0 ti)))
                                     (* 0.42d0 (sin (* twopi 165.0d0 ti)))))))
                 (:scroll
                  ;; Crisp bamboo-and-jade archive scroll chime (A5 -> E6)
                  (let* ((nf (if (< ti 0.11d0) 880.0d0 1318.5d0))
                         (lt (if (< ti 0.11d0) ti (- ti 0.11d0)))
                         (env (* (min 1.0d0 (* lt 120.0d0)) (exp (* -14.0d0 lt)))))
                    (* 0.24d0 env (+ (sin (* twopi nf lt))
                                     (* 0.35d0 (sin (* twopi (* 1.5d0 nf) lt)))))))
                 (:bombard
                  ;; Era IV Cast-Bronze Bombard black-powder boom + crackle decay
                  (let* ((env (exp (* -7.5d0 ti)))
                         (f (+ 44.0d0 (* 72.0d0 (exp (* -22.0d0 ti)))))
                         (crackle (* 0.38d0 (exp (* -18.0d0 ti))
                                     (sin (* twopi 1640.0d0 ti (1+ (* 0.42d0 (sin (* 230.0d0 ti)))))))))
                    (* 0.40d0 (+ (* env (+ (sin (* twopi f ti))
                                           (* 0.45d0 (sin (* twopi (* 1.5d0 f) ti)))))
                                 crackle))))
                 (:omen
                  ;; Uncanny celestial temple bronze-bell resonance (A3 + E4 + C#5 shimmer)
                  (let ((env (* (min 1.0d0 (* ti 28.0d0)) (exp (* -3.2d0 ti)))))
                    (* 0.30d0 env (+ (sin (* twopi 220.0d0 ti))
                                     (* 0.60d0 (sin (* twopi 330.0d0 ti)))
                                     (* 0.35d0 (sin (* twopi 554.4d0 ti)))
                                     (* 0.25d0 (sin (* twopi 222.5d0 ti)))))))
                 (:coin
                  ;; Crisp bronze-cash coin clink triad (G6 -> C7 -> E7)
                  (let* ((nf (cond ((< ti 0.06d0) 1568.0d0)
                                   ((< ti 0.12d0) 2093.0d0)
                                   (t 2637.0d0)))
                         (lt (cond ((< ti 0.06d0) ti)
                                   ((< ti 0.12d0) (- ti 0.06d0))
                                   (t (- ti 0.12d0))))
                         (env (* (min 1.0d0 (* lt 180.0d0)) (exp (* -22.0d0 lt)))))
                    (* 0.22d0 env (+ (sin (* twopi nf lt))
                                     (* 0.30d0 (sin (* twopi (* 1.49d0 nf) lt)))))))
                 (:plunder
                  ;; Imperial Treasury War Indemnity: low bronze triumph gong + shimmering cash-coin cascade!
                  (let* ((gong (* (min 1.0d0 (* ti 60.0d0)) (exp (* -5.5d0 ti))
                                  (+ (* 0.65d0 (sin (* twopi 196.0d0 ti)))
                                     (* 0.35d0 (sin (* twopi 293.7d0 ti))))))
                         (clink-f (cond ((< ti 0.12d0) 1760.0d0) ((< ti 0.24d0) 2349.3d0) (t 2637.0d0)))
                         (lt (mod ti 0.12d0))
                         (coins (* (min 1.0d0 (* lt 160.0d0)) (exp (* -20.0d0 lt))
                                   (sin (* twopi clink-f lt)))))
                    (* 0.28d0 (+ (* 0.60d0 gong) (* 0.40d0 coins)))))
                 (:blockade
                  ;; Resonant harbor bronze fog-bell + hollow wooden hull resonance (D3 + A3 beating)
                  (let ((env (* (min 1.0d0 (* ti 35.0d0)) (exp (* -3.6d0 ti)))))
                    (* 0.32d0 env (+ (sin (* twopi 146.8d0 ti))
                                     (* 0.58d0 (sin (* twopi 149.2d0 ti)))
                                     (* 0.42d0 (sin (* twopi 220.0d0 ti)))))))
                 (:festival
                  ;; Warm pentatonic bamboo dizi flute flourish (G5 -> A5 -> B5 -> D6) over a soft festival gong
                  (let* ((gong (* (min 1.0d0 (* ti 40.0d0)) (exp (* -4.5d0 ti))
                                  (+ (* 0.6d0 (sin (* twopi 196.0d0 ti)))
                                     (* 0.35d0 (sin (* twopi 293.7d0 ti))))))
                         (nf (cond ((< ti 0.14d0) 784.0d0) ((< ti 0.28d0) 880.0d0)
                                   ((< ti 0.42d0) 987.8d0) (t 1174.7d0)))
                         (lt (mod ti 0.14d0))
                         (fenv (* (min 1.0d0 (* lt 65.0d0)) (exp (* -7.5d0 lt))))
                         (flute (* fenv (+ (sin (* twopi nf ti)) (* 0.25d0 (sin (* twopi (* 2.0d0 nf) ti)))))))
                    (* 0.28d0 (+ (* 0.45d0 gong) (* 0.55d0 flute)))))
                 (:laureate
                  ;; Clear jade imperial academy chime triad (E5 -> G#5 -> B5 -> E6)
                  (let* ((nf (cond ((< ti 0.12d0) 659.3d0) ((< ti 0.24d0) 830.6d0)
                                   ((< ti 0.36d0) 987.8d0) (t 1318.5d0)))
                         (lt (mod ti 0.12d0))
                         (env (* (min 1.0d0 (* lt 130.0d0)) (exp (* -10.0d0 lt)))))
                    (* 0.26d0 env (+ (sin (* twopi nf lt))
                                     (* 0.38d0 (sin (* twopi (* 2.0d0 nf) lt)))
                                     (* 0.18d0 (sin (* twopi (* 3.0d0 nf) lt)))))))
                 (:bandit
                  ;; Low ambush taiko double-hit + sharp bronze blade clash
                  (let* ((drum-t (if (< ti 0.16d0) ti (- ti 0.16d0)))
                         (df (+ 62.0d0 (* 48.0d0 (exp (* -26.0d0 drum-t)))))
                         (drum (* (exp (* -11.0d0 drum-t)) (sin (* twopi df drum-t))))
                         (clang (if (>= ti 0.16d0)
                                    (* 0.42d0 (exp (* -14.0d0 (- ti 0.16d0)))
                                       (+ (sin (* twopi 1420.0d0 ti)) (* 0.6d0 (sin (* twopi 2190.0d0 ti)))))
                                    0.0d0)))
                    (* 0.34d0 (+ (* 0.70d0 drum) clang))))
                 (:bridge
                  ;; Crisp timber-mallet & resonant jade stone-chime triad (C5 -> G5 -> C6)
                  (let* ((nf (cond ((< ti 0.14d0) 523.3d0) ((< ti 0.28d0) 784.0d0) (t 1046.5d0)))
                         (lt (cond ((< ti 0.14d0) ti) ((< ti 0.28d0) (- ti 0.14d0)) (t (- ti 0.28d0))))
                         (env (* (min 1.0d0 (* lt 140.0d0)) (exp (* -11.0d0 lt))))
                         (knock (* 0.45d0 (exp (* -38.0d0 lt)) (sin (* twopi 240.0d0 lt)))))
                    (* 0.28d0 (+ (* env (+ (sin (* twopi nf lt)) (* 0.35d0 (sin (* twopi (* 2.0d0 nf) lt)))))
                                 knock))))
                 (:coalition
                  ;; Allied Coalition Summons: deep double taiko war-drum cadence + dual bronze fifth horns (G3 + D4)!
                  (let* ((dt (mod ti 0.22d0))
                         (drum (* (exp (* -13.0d0 dt)) (sin (* twopi (+ 58.0d0 (* 44.0d0 (exp (* -24.0d0 dt)))) dt))))
                         (henv (* (min 1.0d0 (* ti 14.0d0)) (exp (* -2.8d0 ti))))
                         (horn (* henv (+ (* 0.60d0 (sin (* twopi 196.0d0 ti)))
                                          (* 0.45d0 (sin (* twopi 293.7d0 ti)))
                                          (* 0.25d0 (sin (* twopi 392.0d0 ti)))))))
                    (* 0.32d0 (+ (* 0.48d0 drum) (* 0.52d0 horn)))))
                 (:mentor
                  ;; Tranquil ascending pentatonic guzheng pluck arpeggio (D4 -> E4 -> F#4 -> A4 -> D5)
                  (let* ((nf (cond ((< ti 0.11d0) 293.7d0) ((< ti 0.22d0) 329.6d0)
                                   ((< ti 0.33d0) 370.0d0) ((< ti 0.44d0) 440.0d0) (t 587.3d0)))
                         (lt (mod ti 0.11d0))
                         (env (* (min 1.0d0 (* lt 160.0d0)) (exp (* -9.5d0 lt)))))
                    (* 0.26d0 env (+ (sin (* twopi nf lt))
                                     (* 0.45d0 (sin (* twopi (* 2.0d0 nf) lt)))
                                     (* 0.20d0 (sin (* twopi (* 3.0d0 nf) lt)))))))
                 (:seal
                  ;; Imperial Rank Seal Conferral: resonant ceremonial temple gong + bright ascending fifth chime (A4 -> E5 -> A5)
                  (let* ((gong (* (exp (* -3.6d0 ti))
                                  (+ (* 0.55d0 (sin (* twopi 220.0d0 ti)))
                                     (* 0.38d0 (sin (* twopi 330.0d0 ti))))))
                         (nf (cond ((< ti 0.18d0) 440.0d0) ((< ti 0.36d0) 659.3d0) (t 880.0d0)))
                         (lt (mod ti 0.18d0))
                         (cenv (* (min 1.0d0 (* lt 110.0d0)) (exp (* -7.5d0 lt))))
                         (chime (* cenv (+ (sin (* twopi nf lt)) (* 0.32d0 (sin (* twopi (* 2.0d0 nf) lt)))))))
                    (* 0.28d0 (+ (* 0.45d0 gong) (* 0.55d0 chime)))))
                 (:granary
                  ;; Warm Imperial Granary Relief: wooden granary gate clack + gentle harvest-bell triad (G4 -> B4 -> D5)
                  (let* ((nf (cond ((< ti 0.15d0) 392.0d0) ((< ti 0.30d0) 493.9d0) (t 587.3d0)))
                         (lt (mod ti 0.15d0))
                         (env (* (min 1.0d0 (* lt 95.0d0)) (exp (* -8.5d0 lt))))
                         (wood (* 0.35d0 (exp (* -42.0d0 ti)) (sin (* twopi 310.0d0 ti)))))
                    (* 0.28d0 (+ wood (* env (+ (sin (* twopi nf lt))
                                                (* 0.30d0 (sin (* twopi (* 2.0d0 nf) lt)))))))))
                 (:treaty
                  ;; Solemn Diplomatic Jade-Seal Accord: soft lacquer seal thump + noble E4 -> B4 -> E5 jade-bell cadence
                  (let* ((nf (cond ((< ti 0.17d0) 329.6d0) ((< ti 0.34d0) 493.9d0) (t 659.3d0)))
                         (lt (cond ((< ti 0.17d0) ti) ((< ti 0.34d0) (- ti 0.17d0)) (t (- ti 0.34d0))))
                         (env (* (min 1.0d0 (* lt 110.0d0)) (exp (* -7.0d0 lt))))
                         (stamp (* 0.30d0 (exp (* -45.0d0 ti)) (sin (* twopi 165.0d0 ti)))))
                    (* 0.28d0 (+ stamp (* env (+ (sin (* twopi nf lt))
                                                 (* 0.38d0 (sin (* twopi (* 2.0d0 nf) lt)))))))))
                 (:anvil
                  ;; Imperial Armory Master-Smith Forge: twin resonant iron-on-anvil rings + soft quench hiss
                  (let* ((ht (if (< ti 0.20d0) ti (- ti 0.20d0)))
                         (henv (* (min 1.0d0 (* ht 240.0d0)) (exp (* -10.5d0 ht))))
                         (ring (* henv (+ (* 0.55d0 (sin (* twopi 1120.0d0 ht)))
                                          (* 0.38d0 (sin (* twopi 1785.0d0 ht)))
                                          (* 0.22d0 (sin (* twopi 2840.0d0 ht))))))
                         (quench (if (> ti 0.32d0)
                                     (* 0.14d0 (exp (* -14.0d0 (- ti 0.32d0)))
                                        (sin (* twopi 3420.0d0 ti (1+ (* 0.4d0 (sin (* 290.0d0 ti)))))))
                                     0.0d0)))
                    (* 0.30d0 (+ ring quench))))
                 (:highway
                  ;; Imperial Stone Highway Paving: crisp double stone-mason chisel taps + brisk D4->A4 courier horn
                  (let* ((tap1 (* 0.42d0 (exp (* -48.0d0 ti))
                                  (+ (sin (* twopi 920.0d0 ti)) (* 0.5d0 (sin (* twopi 1640.0d0 ti))))))
                         (tap2 (if (> ti 0.12d0)
                                   (let ((t2 (- ti 0.12d0)))
                                     (* 0.42d0 (exp (* -46.0d0 t2))
                                        (+ (sin (* twopi 1040.0d0 t2)) (* 0.5d0 (sin (* twopi 1820.0d0 t2))))))
                                   0.0d0))
                         (horn (if (> ti 0.18d0)
                                   (let* ((th (- ti 0.18d0))
                                          (hf (if (< th 0.12d0) 293.7d0 440.0d0))
                                          (he (* (min 1.0d0 (* th 40.0d0)) (exp (* -5.5d0 th)))))
                                     (* 0.32d0 he (+ (sin (* twopi hf th))
                                                     (* 0.35d0 (sin (* twopi (* 2.0d0 hf) th))))))
                                   0.0d0)))
                    (* 0.30d0 (+ tap1 tap2 horn))))
                 (:decree
                  ;; Grand Imperial Census & Court Edict: deep resonant ceremonial bronze gong + gilded C5->G5 chime
                  (let* ((gong (* 0.50d0 (min 1.0d0 (* ti 55.0d0)) (exp (* -3.2d0 ti))
                                  (+ (sin (* twopi 146.8d0 ti))
                                     (* 0.45d0 (sin (* twopi 293.7d0 ti)))
                                     (* 0.25d0 (sin (* twopi 466.2d0 ti))))))
                         (chime (if (> ti 0.18d0)
                                    (let* ((tc (- ti 0.18d0))
                                           (cf (if (< tc 0.18d0) 523.3d0 784.0d0))
                                           (lt (if (< tc 0.18d0) tc (- tc 0.18d0)))
                                           (ce (* (min 1.0d0 (* lt 120.0d0)) (exp (* -7.5d0 lt)))))
                                      (* 0.32d0 ce (+ (sin (* twopi cf lt))
                                                      (* 0.30d0 (sin (* twopi (* 2.0d0 cf) lt))))))
                                    0.0d0)))
                    (* 0.28d0 (+ gong chime)))))))
        (setf (aref samples i) (float val 1f0))))
    (encode-pcm16-wav samples)))

(defun ensure-sfx-cache ()
  "Synthesize and cache all 16 procedural SFX WAVs on disk if missing."
  (let ((dir (sfx-dir)))
    (ensure-directories-exist dir)
    (dolist (cue *all-cues*)
      (let ((p (merge-pathnames (format nil "~a.wav" (string-downcase (symbol-name cue))) dir)))
        (unless (probe-file p)
          (with-open-file (out p :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
            (write-sequence (synthesize-cue-wav cue) out)))
        (setf (gethash cue *sfx-paths*) (namestring p)))))
  *sfx-paths*)

(defun toggle-audio ()
  (setf *audio-enabled* (not *audio-enabled*)))

(defun play-sfx (cue)
  "Trigger a subtle, non-blocking PipeWire SFX cue (rate-limited, never blocks frame loop)."
  (when *audio-enabled*
    (let* ((now-ms (truncate (* 1000 (get-internal-real-time)) internal-time-units-per-second)))
      (when (>= (- now-ms *last-play-ms*) 55)
        (setf *last-play-ms* now-ms)
        (when (zerop (hash-table-count *sfx-paths*)) (ensure-sfx-cache))
        (let ((path (gethash cue *sfx-paths*)))
          (when (and path (probe-file "/usr/bin/pw-play"))
            (ignore-errors
              (sb-ext:run-program "/usr/bin/pw-play" (list "--volume=0.45" path)
                                  :wait nil :output nil :error nil)))))))
  nil)
