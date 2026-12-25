;;;; DEFREIGN WeGo 4-season grand strategy simulation engine.
;;;; Lone Settler start, commandery queues, Governors + revolt risk,
;;;; dual tech trees (Imperial Canon + Lost Archives), mortal officers,
;;;; Port Embarkation barges, supply tethers, 4 victory paths, S-expr saves.
(defpackage :defreign.sim
  (:use :cl)
  (:local-nicknames (:d :defreign.data) (:doc :defreign.doctrines) (:w :defreign.world) (:b :defreign.battle))
  (:export
   :officer :officer-id :officer-name :officer-house-id :officer-age :officer-max-age
   :officer-cmd :officer-val :officer-gui :officer-stw :officer-loyalty :officer-ambition
   :officer-traits :officer-relic :officer-city-id :officer-army-id :officer-captive-by :officer-bust-seed
   :officer-wins :officer-duels :officer-sieges :officer-oath-ids :officer-rival-id :officer-rank :officer-rank-title :officer-veteran-tier :officer-epithet :maybe-evolve-officer-mastery
   :forge-sworn-oath :forge-officer-rivalry :officers-nemesis-p :host-oath-banquet :mentor-officer :promote-officer :army-oath-bonus-p
   :predict-governor-build :governor-trait-perk-summary :army-combat-power :house-military-power :house-has-tech-p
   :city :city-id :city-name :city-house-id :city-q :city-r :city-pop :city-wall-level
   :city-granary-p :city-academy-p :city-port-p :city-wonder-p :city-wonder-turns
   :city-governor-id :city-mandate :city-tax-rate :city-queue :city-prod-bank :city-besieged-turns :city-fire-ship-cd
   :army :army-id :army-name :army-house-id :army-kind :army-q :army-r :army-prev-q :army-prev-r
   :army-target-q :army-target-r :army-general-id :army-lt1-id :army-lt2-id
   :army-squads :army-formation :army-ritual :army-morale :army-supply :army-supply-path :army-embarked-p :army-entrenched-p :army-forced-march-p :army-wins :army-guard-tier :army-fire-scorched-turns :army-remount-turns
   :house :house-id :house-name :house-culture-id :house-player-p :house-grain :house-stone :house-coin :house-lore
   :house-techs :house-active-tech :house-tech-progress :house-discovered-archives :house-treaties :house-relics :house-reforged-relics :house-kinship-ids :house-title-tier :house-dynastic-title
   :pending-clash :clash-att-army-id :clash-def-army-id :clash-city-id :clash-q :clash-r :clash-battle
   :campaign :make-campaign* :camp-seed :camp-year :camp-season :camp-turn :camp-omen :camp-next-omen
   :player-can-forecast-omen-p :rivers-frozen-p
   :camp-map :camp-houses :camp-cities :camp-armies :camp-officers
   :camp-pending-clashes :camp-dispatch :camp-victory :camp-victory-reason :camp-history
   :camp-chronicle :camp-snapshots :camp-dilemma :camp-census-cd :camp-banquet-cd :camp-jubilee-cd :camp-exam-cd :camp-foundry-cd :camp-remount-cd :camp-conclave-cd :camp-canal-cd :camp-canal-turns :camp-sweep-cd :camp-sweep-turns :camp-fortify-cd :record-chronicle :record-map-snapshot
   ;; Lookups & queries
   :player-house :find-house :find-city :find-army :find-officer
   :city-at :army-at :house-cities :house-armies :house-officers :house-captives
   :house-can-embark-river-p :house-can-embark-sea-p :house-supply-range :army-allied-supply-p :army-ambush-ready-p :hex-watchtower-beacon-p :city-port-blockaded-p :city-fire-ship-targets :city-trade-winds-bonus :city-road-connected-p :city-road-network-bonus :city-prosperity-tier :city-festival-p :city-counter-spy-strength :city-counter-spy-p :house-has-deposit-p
   :count-bandit-camps :maybe-spawn-bandit-camp :suppress-bandit-camp :resolve-bandit-raids
   :house-treaty-with :house-diplomacy-summary :house-warlord-personality :run-continental-diplomacy
   :valid-tile-build-p :can-queue-city-build-p :estimate-house-income :house-score :rival-mandate-threat :choose-tactical-formation
   :actionable-items :inspect-sexpr-for-hex :inspect-pages-for-hex
   ;; Player & Governor commands
   :found-city :queue-city-build :rush-city-queue :levy-emergency-squad :open-granary-relief :launch-fire-ships :imperial-census-edict :host-imperial-banquet :declare-tax-holiday :hold-imperial-exam :mobilize-imperial-foundry :remount-muster-cost :muster-imperial-remounts :imperial-conclave-cost :convene-imperial-conclave :grand-canal-cost :proclaim-grand-canal-corvee :imperial-sweep-cost :launch-counter-spy-sweep :frontier-fortify-cost :proclaim-frontier-fortification :imperial-market-rates :trade-imperial-market :appoint-governor :appoint-general :merge-armies :bestow-stipend :equip-relic :reforge-relic :assign-lieutenant
   :set-city-tax-rate :cycle-city-tax-rate
   :order-army-march :set-army-formation :set-army-ritual :toggle-army-entrench :toggle-army-forced-march :requisition-field-rations :banner-refit-count :refit-banner-arms :banner-pave-hex :adjacent-hostile-walled-city :dig-siege-sap :set-active-research
   :set-treaty :send-diplomatic-gift :demand-vassalage :propose-alliance :royal-marriage-pact :call-ally-to-war :integrate-vassal :demand-tribute :negotiate-reparations-peace :dispatch-spy-rumor :resolve-captive :recruit-regional-officer :resolve-dilemma :roll-court-dilemma :check-rival-overtures
   ;; WeGo Turn & Battle resolution
   :end-turn-wego :apply-battle-outcome :build-battle-report
   ;; Persistence
   :save-campaign :load-campaign :inspect-save-file :export-dynasty-annals :record-hall-of-fame :load-hall-of-fame))
(in-package :defreign.sim)

;;; ==================== STRUCTS ====================
(defstruct officer
  (id 0 :type fixnum)
  (name "" :type string)
  (house-id 0 :type fixnum)
  (age 26 :type fixnum)
  (max-age 64 :type fixnum)
  (cmd 60 :type fixnum)
  (val 60 :type fixnum)
  (gui 60 :type fixnum)
  (stw 60 :type fixnum)
  (loyalty 78 :type fixnum)
  (ambition 35 :type fixnum)        ; 0-100; high ambition (>65) risks revolt at low loyalty
  (traits nil :type list)
  (relic nil)
  (city-id nil)
  (army-id nil)
  (captive-by nil)                  ; house-id if prisoner of war
  (bust-seed 1 :type fixnum)
  (wins 0 :type fixnum)
  (duels 0 :type fixnum)
  (sieges 0 :type fixnum)
  (rank 0 :type fixnum)
  (oath-ids nil :type list)
  (rival-id nil))

(defstruct city
  (id 0 :type fixnum)
  (name "" :type string)
  (house-id 0 :type fixnum)
  (q 0 :type fixnum)
  (r 0 :type fixnum)
  (pop 3 :type fixnum)
  (wall-level 1 :type fixnum)
  (granary-p nil :type boolean)
  (academy-p nil :type boolean)
  (port-p nil :type boolean)
  (wonder-p nil :type boolean)
  (wonder-turns 0 :type fixnum)
  (governor-id nil)
  (mandate :grow :type keyword)
  (tax-rate :standard :type keyword) ; :light (+4G/-2C/+2Loy), :standard, :heavy (+7C/-2Loy)
  (queue nil :type list)            ; list of (build-id . (tq . tr))
  (prod-bank 0 :type fixnum)
  (besieged-turns 0 :type fixnum)
  (fire-ship-cd 0 :type fixnum))

(defstruct army
  (id 0 :type fixnum)
  (name "" :type string)
  (house-id 0 :type fixnum)
  (kind :banner :type keyword)      ; :banner or :settler
  (q 0 :type fixnum)
  (r 0 :type fixnum)
  (prev-q 0 :type fixnum)
  (prev-r 0 :type fixnum)
  (target-q nil)
  (target-r nil)
  (general-id nil)
  (lt1-id nil)
  (lt2-id nil)
  (squads nil :type list)
  (formation :crane-wing :type keyword)
  (ritual nil)
  (morale 100 :type fixnum)
  (supply 100 :type fixnum)
  (supply-path nil :type list)
  (embarked-p nil :type boolean)
  (entrenched-p nil :type boolean)
  (forced-march-p nil :type boolean)
  (wins 0 :type fixnum)
  (fire-scorched-turns 0 :type fixnum)
  (remount-turns 0 :type fixnum))

(defstruct house
  (id 0 :type fixnum)
  (name "" :type string)
  (culture-id :river-bureaucrats :type keyword)
  (player-p nil :type boolean)
  (grain 180 :type fixnum)
  (stone 140 :type fixnum)
  (coin 220 :type fixnum)
  (lore 25 :type fixnum)
  (techs nil :type list)
  (active-tech :terraced-granaries)
  (tech-progress 0 :type fixnum)
  (discovered-archives nil :type list)
  (treaties nil :type list)         ; alist of (other-house-id . :peace/:war/:alliance/:trade/:vassal)
  (relics nil :type list)
  (reforged-relics nil :type list)
  (kinship-ids nil :type list)
  (title-tier 1 :type fixnum))

(defstruct (pending-clash (:conc-name clash-))
  att-army-id def-army-id city-id q r battle)

(defstruct (campaign (:conc-name camp-))
  (seed 1 :type (unsigned-byte 32))
  (rng nil)
  (year 1 :type fixnum)
  (season :spring :type keyword)
  (turn 1 :type fixnum)
  (omen :clear-heavens :type keyword)
  (next-omen :clear-heavens :type keyword)
  (map nil)
  (houses nil :type list)
  (house-lut nil :type (or null simple-vector))
  (house-lut-head nil)
  (treaty-lut (make-array 64 :initial-element :peace) :type simple-vector)
  (cities nil :type list)
  (armies nil :type list)
  (officers nil :type list)
  (officer-lut nil :type (or null simple-vector))
  (officer-lut-head nil)
  (pending-clashes nil :type list)
  (dispatch nil :type list)
  (victory nil)
  (victory-reason nil)
  (history nil :type list)
  (chronicle nil :type list)        ; newest-first list of (year season kind text)
  (chronicle-len 0 :type fixnum)
  (snapshots nil :type list)        ; chronological list of (year season ((q r house-id) ...))
  (dilemma nil)                     ; active Imperial Court Decree plist or nil
  (census-cd 0 :type fixnum)        ; Imperial Grand Census & Military Draft cooldown (12 seasons)
  (banquet-cd 0 :type fixnum)       ; Imperial Grand Court Banquet cooldown (8 seasons)
  (jubilee-cd 0 :type fixnum)       ; Imperial Golden Age Tax Holiday / Jubilee cooldown (14 seasons)
  (exam-cd 0 :type fixnum)          ; Imperial Keju Palace Examination cooldown (10 seasons)
  (foundry-cd 0 :type fixnum)       ; Imperial Arsenal & Foundry Mobilization cooldown (12 seasons)
  (remount-cd 0 :type fixnum)       ; Imperial War-Horse Remount & Cavalry Muster cooldown (10 seasons)
  (conclave-cd 0 :type fixnum)      ; Imperial Library Scholar Conclave cooldown (8 seasons)
  (canal-cd 0 :type fixnum)         ; Imperial Grand Canal & River Dike Corvee cooldown (12 seasons)
  (canal-turns 0 :type fixnum)      ; Active Grand Canal Grain Bounty & +1 Supply Tether duration (4 seasons)
  (sweep-cd 0 :type fixnum)         ; Imperial Censorate Counter-Intelligence Sweep cooldown (10 seasons)
  (sweep-turns 0 :type fixnum)      ; Active Censorate Counter-Spy Shield (+25%, cap 75%) duration (4 seasons)
  (fortify-cd 0 :type fixnum)       ; Imperial Frontier Wall & Bastion Corvee cooldown (12 seasons)
  (next-id 1 :type fixnum))

(defun record-chronicle (camp kind text)
  "Append a durable annal to the Dynasty Chronicle (capped cleanly near 200 entries, zero-copy batched trim)."
  (declare (optimize (speed 3) (safety 1)))
  (let ((lst (cons (list (camp-year camp) (camp-season camp) kind text) (camp-chronicle camp)))
        (len (1+ (camp-chronicle-len camp))))
    (declare (type fixnum len))
    (setf (camp-chronicle camp) lst)
    (when (> len 260)
      (let ((tail (nthcdr 199 lst)))
        (when tail (setf (cdr tail) nil)))
      (setf len 200))
    (setf (camp-chronicle-len camp) len))
  text)

(defun record-map-snapshot (camp)
  "Record a compact continent ownership snapshot for the Era Map History Replay scrubber."
  (let ((snap (list (camp-year camp) (camp-season camp)
                    (mapcar (lambda (c) (list (city-q c) (city-r c) (city-house-id c)))
                            (camp-cities camp)))))
    (setf (camp-snapshots camp) (append (camp-snapshots camp) (list snap)))
    snap))

;;; ==================== LOOKUPS ====================
(defun fresh-id (camp) (prog1 (camp-next-id camp) (incf (camp-next-id camp))))
(defun player-house (camp)
  (declare (optimize (speed 3) (safety 1)))
  (dolist (h (camp-houses camp) nil)
    (when (house-player-p h) (return h))))
(defun %rebuild-house-lut (camp)
  (declare (optimize (speed 3) (safety 1)))
  (let* ((hs (camp-houses camp))
         (max-id 0))
    (declare (type fixnum max-id))
    (dolist (h hs)
      (let ((hid (house-id h)))
        (when (> hid max-id) (setf max-id hid))))
    (let* ((need (max 16 (+ max-id 4)))
           (old (camp-house-lut camp))
           (lut (if (and old (>= (length old) need))
                    (fill old nil)
                    (make-array need :initial-element nil))))
      (declare (type simple-vector lut))
      (dolist (h hs)
        (let ((hid (house-id h)))
          (when (and (>= hid 0) (< hid (length lut)))
            (setf (svref lut hid) h))))
      (setf (camp-house-lut camp) lut
            (camp-house-lut-head camp) hs)
      lut)))

(defun find-house (camp id)
  (declare (optimize (speed 3) (safety 1)))
  (when id
    (let* ((fid (the fixnum id))
           (hs (camp-houses camp))
           (lut (if (and (camp-house-lut camp) (eq (camp-house-lut-head camp) hs))
                    (camp-house-lut camp)
                    (%rebuild-house-lut camp))))
      (declare (type fixnum fid) (type simple-vector lut))
      (when (and (>= fid 0) (< fid (length lut)))
        (svref lut fid)))))
(defun find-city (camp id)
  (declare (optimize (speed 3) (safety 1)))
  (when id
    (let ((fid (the fixnum id)))
      (dolist (c (camp-cities camp) nil)
        (when (= (city-id c) fid) (return c))))))
(defun find-army (camp id)
  (declare (optimize (speed 3) (safety 1)))
  (when id
    (let ((fid (the fixnum id)))
      (dolist (a (camp-armies camp) nil)
        (when (= (army-id a) fid) (return a))))))
(defun %rebuild-officer-lut (camp)
  (declare (optimize (speed 3) (safety 1)))
  (let* ((offs (camp-officers camp))
         (max-id 0))
    (declare (type fixnum max-id))
    (dolist (o offs)
      (let ((oid (officer-id o)))
        (when (> oid max-id) (setf max-id oid))))
    (let* ((need (max 64 (+ max-id 32)))
           (old (camp-officer-lut camp))
           (lut (if (and old (>= (length old) need))
                    (fill old nil)
                    (make-array (max need (if old (* 2 (length old)) 128)) :initial-element nil))))
      (declare (type simple-vector lut))
      (dolist (o offs)
        (let ((oid (officer-id o)))
          (when (and (>= oid 0) (< oid (length lut)))
            (setf (svref lut oid) o))))
      (setf (camp-officer-lut camp) lut
            (camp-officer-lut-head camp) offs)
      lut)))

(defun find-officer (camp id)
  (declare (optimize (speed 3) (safety 1)))
  (when id
    (let* ((fid (the fixnum id))
           (offs (camp-officers camp))
           (lut (if (and (camp-officer-lut camp) (eq (camp-officer-lut-head camp) offs))
                    (camp-officer-lut camp)
                    (%rebuild-officer-lut camp))))
      (declare (type fixnum fid) (type simple-vector lut))
      (when (and (>= fid 0) (< fid (length lut)))
        (svref lut fid)))))
(defun city-at (camp q r)
  (declare (optimize (speed 3) (safety 1)) (type fixnum q r))
  (dolist (c (camp-cities camp) nil)
    (when (and (= (city-q c) q) (= (city-r c) r)) (return c))))
(defun army-at (camp q r)
  (declare (optimize (speed 3) (safety 1)) (type fixnum q r))
  (dolist (a (camp-armies camp) nil)
    (when (and (= (army-q a) q) (= (army-r a) r)) (return a))))
(defun house-cities (camp hid)
  (declare (optimize (speed 3) (safety 1)) (type fixnum hid))
  (loop for c in (camp-cities camp)
        when (= (city-house-id c) hid) collect c))
(defun house-armies (camp hid)
  (declare (optimize (speed 3) (safety 1)) (type fixnum hid))
  (loop for a in (camp-armies camp)
        when (= (army-house-id a) hid) collect a))
(defun house-officers (camp hid)
  (declare (optimize (speed 3) (safety 1)) (type fixnum hid))
  (loop for o in (camp-officers camp)
        when (and (= (officer-house-id o) hid) (null (officer-captive-by o))) collect o))
(defun house-captives (camp hid)
  (declare (optimize (speed 3) (safety 1)) (type fixnum hid))
  (loop for o in (camp-officers camp)
        when (let ((cb (officer-captive-by o))) (and cb (= (the fixnum cb) hid))) collect o))
(defun count-house-cities (camp hid)
  (declare (optimize (speed 3) (safety 1)) (type fixnum hid))
  (let ((n 0))
    (declare (type fixnum n))
    (dolist (c (camp-cities camp) n)
      (when (= (city-house-id c) hid) (incf n)))))
(defun house-has-cities-p (camp hid)
  (declare (optimize (speed 3) (safety 1)) (type fixnum hid))
  (dolist (c (camp-cities camp) nil)
    (when (= (city-house-id c) hid) (return t))))
(defun count-house-banners (camp hid)
  (declare (optimize (speed 3) (safety 1)) (type fixnum hid))
  (let ((n 0))
    (declare (type fixnum n))
    (dolist (a (camp-armies camp) n)
      (when (and (= (army-house-id a) hid) (eq (army-kind a) :banner)) (incf n)))))

(declaim (inline house-has-tech-p))
(defun house-has-tech-p (h tid)
  (declare (optimize (speed 3) (safety 1)))
  (dolist (x (house-techs h) nil)
    (when (eq x tid) (return t))))
(defun house-can-embark-river-p (camp h)
  (declare (optimize (speed 3) (safety 1)))
  (when (house-has-tech-p h :river-barges)
    (let ((hid (house-id h)))
      (dolist (c (camp-cities camp) nil)
        (when (and (= (city-house-id c) hid) (city-port-p c)) (return t))))))
(defun house-can-embark-sea-p (camp h)
  (declare (optimize (speed 3) (safety 1)))
  (when (house-has-tech-p h :war-junks)
    (let ((hid (house-id h)))
      (dolist (c (camp-cities camp) nil)
        (when (and (= (city-house-id c) hid) (city-port-p c)) (return t))))))
(defun house-supply-range (camp h)
  (declare (optimize (speed 3) (safety 1)))
  (let ((hid (house-id h))
        (rng (+ 6
                (if (eq (house-culture-id h) :river-bureaucrats) 1 0)
                (if (and (house-player-p h) (plusp (camp-canal-turns camp))) 1 0))))
    (declare (type fixnum hid rng))
    (dolist (c (camp-cities camp))
      (when (and (= (city-house-id c) hid) (city-granary-p c))
        (incf rng) (return)))
    (let ((g 0) (c 0) (d 0))
      (declare (type fixnum g c d))
      (dolist (tid (house-techs h))
        (case tid
          (:terraced-granaries (setf g 1))
          (:grand-canals       (setf c 2))
          (:dynastic-highways  (setf d 3))))
      (the fixnum (+ rng g c d)))))

(defun city-port-blockaded-p (camp c)
  "Zero-alloc predicate: T when Port City C has an embarked hostile Banner Army within 2 hexes."
  (declare (optimize (speed 3) (safety 1)))
  (when (and c (city-port-p c))
    (let ((cid (city-house-id c))
          (cq (city-q c)) (cr (city-r c)))
      (declare (type fixnum cid cq cr))
      (dolist (a (camp-armies camp) nil)
        (when (and (army-embarked-p a)
                   (eq (army-kind a) :banner)
                   (/= (army-house-id a) cid)
                   (<= (w:hex-distance cq cr (army-q a) (army-r a)) 2)
                   (let ((tr (house-treaty-with camp cid (army-house-id a))))
                     (not (or (eq tr :alliance) (eq tr :vassal)))))
          (return t))))))

(declaim (type (simple-array (unsigned-byte 32) (2048)) *road-vgen* *road-goal*)
         (type (simple-array fixnum (2048)) *road-queue*)
         (type (unsigned-byte 32) *road-gen*))
(defparameter *road-vgen*  (make-array 2048 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *road-goal*  (make-array 2048 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *road-queue* (make-array 2048 :element-type 'fixnum :initial-element 0))
(defparameter *road-gen*   0)

(defun city-road-connected-p (camp c)
  "Zero-alloc BFS: T when City C is linked via paved Stone Roads / Moon Bridges to another friendly city."
  (declare (optimize (speed 3) (safety 1)))
  (when (null c) (return-from city-road-connected-p nil))
  (let* ((hid (city-house-id c))
         (cid (city-id c))
         (wm (camp-map camp))
         (w (the (integer 0 256) (w:wmap-w wm)))
         (hexes (w:wmap-hexes wm))
         (cq (city-q c))
         (cr (city-r c)))
    (declare (type fixnum hid cid cq cr)
             (type (integer 0 256) w)
             (type (simple-array t (*)) hexes))
    ;; Fast O(cities) exit when house has only 1 city
    (let ((has-other nil))
      (dolist (oc (camp-cities camp))
        (when (and (= (city-house-id oc) hid) (/= (city-id oc) cid))
          (setf has-other t)
          (return)))
      (unless has-other (return-from city-road-connected-p nil)))
    ;; Fast O(6) exit when no adjacent hex has a road or bridge (L1 byte-flag check on standard 48x32 map!)
    (let* ((std-p (and (= w w:+map-w+) (= (the (integer 0 256) (w:wmap-h wm)) w:+map-h+)
                       (w:wmap-bfs-flags wm) (w:wmap-owner-codes wm)))
           (start-idx (+ cq (the (integer 0 65536) (* cr w)))))
      (declare (type (integer 0 65536) start-idx))
      (if std-p
          (let ((bflags (the (simple-array (unsigned-byte 8) (*)) (w:wmap-bfs-flags wm)))
                (ocodes (the (simple-array (unsigned-byte 8) (*)) (w:wmap-owner-codes wm)))
                (nbr-idx w:*bfs-nbr-idx*)
                (has-adj nil))
            (declare (type (simple-array (unsigned-byte 8) (*)) bflags ocodes)
                     (type (simple-array (signed-byte 16) (9216)) nbr-idx))
            (let ((sbase (* start-idx 6)))
              (declare (type (integer 0 9210) sbase))
              (dotimes (i 6)
                (let ((nidx (aref nbr-idx (+ sbase i))))
                  (declare (type (signed-byte 16) nidx))
                  (when (and (>= nidx 0) (logtest (aref bflags nidx) 8))
                    (setf has-adj t)
                    (return)))))
            (unless has-adj (return-from city-road-connected-p nil))
            ;; Zero-alloc, zero-heap-deref L1-byte 1D-LUT BFS along paved roads & Moon Bridges (max 24 steps)
            (let ((vgen *road-vgen*)
                  (goal *road-goal*)
                  (queue *road-queue*)
                  (gen (logand #xffffffff (1+ *road-gen*)))
                  (head 0) (tail 0))
              (declare (type (unsigned-byte 32) gen)
                       (type (integer 0 2048) head tail))
              (when (zerop gen)
                (fill vgen 0) (fill goal 0) (setf gen 1))
              (setf *road-gen* gen
                    (aref vgen start-idx) gen
                    (aref queue 0) start-idx
                    tail 1)
              (dolist (oc (camp-cities camp))
                (when (and (= (city-house-id oc) hid) (/= (city-id oc) cid))
                  (let ((oidx (+ (the (integer 0 256) (city-q oc))
                                 (the (integer 0 65536) (* (the (integer 0 256) (city-r oc)) w)))))
                    (declare (type (integer 0 65536) oidx))
                    (when (< oidx 2048) (setf (aref goal oidx) gen)))))
              (loop while (< head tail) do
                (let* ((item (aref queue head))
                       (cidx (logand item #xffff))
                       (dist (ash item -16)))
                  (declare (type fixnum item) (type (integer 0 1535) cidx) (type (integer 0 256) dist))
                  (incf head)
                  (when (< dist 24)
                    (let ((base (* cidx 6))
                          (ndist-shifted (ash (1+ dist) 16)))
                      (declare (type (integer 0 9210) base) (type fixnum ndist-shifted))
                      (dotimes (i 6)
                        (let ((nidx (aref nbr-idx (+ base i))))
                          (declare (type (signed-byte 16) nidx))
                          (when (and (>= nidx 0) (/= (aref vgen nidx) gen))
                            (let ((oc (aref ocodes nidx)))
                              (declare (type (unsigned-byte 8) oc))
                              (when (or (= oc 255) (= oc hid))
                                (when (= (aref goal nidx) gen)
                                  (return-from city-road-connected-p t))
                                (when (and (logtest (aref bflags nidx) 8) (< tail 2048))
                                  (setf (aref vgen nidx) gen
                                        (aref queue tail) (logior nidx ndist-shifted))
                                  (incf tail)))))))))))
              nil))
          (progn
            (let ((has-adj nil))
              (w:do-hex-neighbors (nq nr wm cq cr)
                (let ((nhx (aref hexes (+ nq (the (integer 0 65536) (* nr w))))))
                  (when (or (w:hex-road-p nhx) (w:hex-bridge-p nhx))
                    (setf has-adj t)
                    (return))))
              (unless has-adj (return-from city-road-connected-p nil)))
            (let ((vgen *road-vgen*)
                  (goal *road-goal*)
                  (queue *road-queue*)
                  (gen (logand #xffffffff (1+ *road-gen*)))
                  (head 0) (tail 0))
              (declare (type (unsigned-byte 32) gen)
                       (type (integer 0 2048) head tail))
              (when (zerop gen)
                (fill vgen 0) (fill goal 0) (setf gen 1))
              (setf *road-gen* gen
                    (aref vgen start-idx) gen
                    (aref queue 0) (logior cq (ash cr 8))
                    tail 1)
              (dolist (oc (camp-cities camp))
                (when (and (= (city-house-id oc) hid) (/= (city-id oc) cid))
                  (let ((oidx (+ (the (integer 0 256) (city-q oc))
                                 (the (integer 0 65536) (* (the (integer 0 256) (city-r oc)) w)))))
                    (declare (type (integer 0 65536) oidx))
                    (when (< oidx 2048) (setf (aref goal oidx) gen)))))
              (loop while (< head tail) do
                (let* ((pqr (aref queue head))
                       (pq (logand pqr #xff))
                       (pr (logand (ash pqr -8) #xff))
                       (dist (logand (ash pqr -16) #xff)))
                  (declare (type fixnum pqr) (type (integer 0 256) pq pr dist))
                  (incf head)
                  (when (< dist 24)
                    (w:do-hex-neighbors (nq nr wm pq pr)
                      (let ((nidx (+ nq (the (integer 0 65536) (* nr w)))))
                        (declare (type (integer 0 65536) nidx))
                        (unless (= (aref vgen nidx) gen)
                          (let* ((nhx (aref hexes nidx))
                                 (nho (w:hex-owner nhx)))
                            (when (or (null nho) (= (the fixnum nho) hid))
                              (when (= (aref goal nidx) gen)
                                (return-from city-road-connected-p t))
                              (when (and (or (w:hex-road-p nhx) (w:hex-bridge-p nhx))
                                         (< tail 2048))
                                (setf (aref vgen nidx) gen
                                      (aref queue tail) (logior nq (ash nr 8) (ash (1+ dist) 16)))
                                (incf tail))))))))))
              nil))))))

(defun city-road-network-bonus (camp c)
  "Imperial Road Network Trade Bonus: returns (values coin grain lore) for unbesieged road-connected cities (+3C/+2G/+1L; +5C w/ Imperial Bureaucracy)."
  (declare (optimize (speed 3) (safety 1)))
  (if (and c (zerop (city-besieged-turns c)) (city-road-connected-p camp c))
      (let ((h (find-house camp (city-house-id c))))
        (values (if (and h (house-has-tech-p h :imperial-bureaucracy)) 5 3) 2 1))
      (values 0 0 0)))

(defun city-prosperity-tier (c)
  "Zero-alloc Civ II / RotK X City Prosperity Tier: returns (values tier label tag coin prod lore).
Tier 1 Outpost (Pop 1-3), Tier 2 Commandery Town (Pop 4-6: +2C +1P),
Tier 3 Grand Prefecture (Pop 7-8: +4C +3P +1L), Tier 4 Imperial Metropolis (Pop 9+: +7C +5P +2L)."
  (declare (optimize (speed 3) (safety 1)))
  (let ((pop (if c (the fixnum (city-pop c)) 0)))
    (declare (type fixnum pop))
    (cond
      ((>= pop 9) (values 4 "Imperial Metropolis" "MTR" 7 5 2))
      ((>= pop 7) (values 3 "Grand Prefecture"    "PRF" 4 3 1))
      ((>= pop 4) (values 2 "Commandery Town"     "TWN" 2 1 0))
      (t          (values 1 "Frontier Outpost"    "OUT" 0 0 0)))))

(defun city-trade-winds-bonus (camp c &optional (boost-override :unknown))
  "Zero-alloc Seasonal Maritime Trade Winds bonus: returns (values coin lore) for an unblockaded,
unbesieged Port City during Spring/Summer Trade Winds (+4C/+2L base; +6C/+2L with War-Junks or Salt-Silk)."
  (declare (optimize (speed 3) (safety 1)))
  (if (and c (city-port-p c)
           (zerop (city-besieged-turns c))
           (let ((s (camp-season camp))) (or (eq s :spring) (eq s :summer)))
           (not (rivers-frozen-p camp))
           (not (city-port-blockaded-p camp c)))
      (let ((boost-p (if (eq boost-override :unknown)
                         (let* ((hid (city-house-id c))
                                (h (find-house camp hid)))
                           (and h (or (house-has-tech-p h :war-junks)
                                      (house-has-deposit-p camp hid :salt-silk))))
                         boost-override)))
        (values (if boost-p 6 4) 2))
      (values 0 0)))

(defun city-festival-p (camp c)
  "Zero-alloc Civ II/RotK Imperial Festival predicate: unbesieged Pop>=6 city with Loyal Gov (>=85) & non-Heavy tax."
  (declare (optimize (speed 3) (safety 1)))
  (when (and c (zerop (city-besieged-turns c)) (>= (city-pop c) 6)
             (not (eq (city-tax-rate c) :heavy)) (city-governor-id c))
    (let ((gov (find-officer camp (city-governor-id c))))
      (and gov (>= (officer-loyalty gov) 85)))))

(defun hex-watchtower-beacon-p (camp house-id q r)
  "T when HOUSE-ID owns an active :watchtower within 3 hexes of (Q,R) (zero-alloc Beacon Chain aura: +8% Def ATK & foils Ambush)."
  (declare (optimize (speed 3) (safety 1)))
  (let ((wm (camp-map camp))
        (hid (the fixnum house-id)))
    (declare (type fixnum hid))
    (block found
      (w:do-hex-ring-within (hx wm q r 3)
        (when (eq (w:hex-improvement hx) :watchtower)
          (let ((ho (w:hex-owner hx)))
            (when (and ho (= (the fixnum ho) hid))
              (return-from found t)))))
      nil)))

(defun city-counter-spy-strength (camp c)
  "Zero-alloc RotK X Imperial Counter-Espionage rating (0..50) for city C:
High-Guile Governors (GUI>=78 +15, GUI>=86 or :omen-reader/:ambusher +22), Watchtower in ring (+10),
Signal/Mirror Optics tech (+10), and Court Academy censors (+8)."
  (declare (optimize (speed 3) (safety 1)))
  (if (null c)
      0
      (let* ((hid (city-house-id c))
             (h (find-house camp hid))
             (gov (and (city-governor-id c) (find-officer camp (city-governor-id c))))
             (wm (camp-map camp))
             (score 0))
        (declare (type fixnum hid score))
        (when gov
          (let ((g (officer-gui gov)))
            (declare (type fixnum g))
            (cond ((or (>= g 86) (officer-has-trait-p gov :omen-reader) (officer-has-trait-p gov :ambusher))
                   (incf score 22))
                  ((>= g 78)
                   (incf score 15)))))
        (when (city-academy-p c) (incf score 8))
        (when (and h (or (house-has-tech-p h :signal-watchtowers) (house-has-tech-p h :mirror-optics)))
          (incf score 10))
        (block find-wt
          (w:do-hex-ring-within (hx wm (city-q c) (city-r c) 2)
            (when (eq (w:hex-improvement hx) :watchtower)
              (let ((ho (w:hex-owner hx)))
                (when (and ho (= (the fixnum ho) hid))
                  (incf score 10)
                  (return-from find-wt nil))))))
        (let ((sweep-p (and h (house-player-p h) (plusp (camp-sweep-turns camp)))))
          (when sweep-p (incf score 25))
          (min (if sweep-p 75 50) score)))))

(defun city-counter-spy-p (camp c)
  "T when city C maintains an active Imperial Counter-Espionage Shield (strength >= 20)."
  (>= (city-counter-spy-strength camp c) 20))

(defun house-has-deposit-p (camp house-id deposit-id)
  "Zero-alloc predicate: T when HOUSE-ID controls any commandery hex containing DEPOSIT-ID (:iron/:horses/:salt-silk/:ley-stone)."
  (declare (optimize (speed 3) (safety 1))
           (type fixnum house-id))
  (let ((wm (camp-map camp)))
    (dolist (c (camp-cities camp) nil)
      (when (= (city-house-id c) house-id)
        (w:do-hex-ring-within (hx wm (city-q c) (city-r c) 2)
          (when (eq (w:hex-deposit hx) deposit-id)
            (let ((ho (w:hex-owner hx)))
              (when (and ho (= (the fixnum ho) house-id))
                (return-from house-has-deposit-p t)))))))))

(defun house-vision-range (h)
  (declare (optimize (speed 3) (safety 1)))
  (let ((w 0) (m 0))
    (declare (type (integer 0 2) w m))
    (dolist (tid (house-techs h))
      (cond ((eq tid :signal-watchtowers) (setf w 1))
            ((eq tid :mirror-optics)      (setf m 2))))
    (the fixnum (+ 3 w m))))

(defun house-score (camp h)
  "Compute Dynastic Reign Score for Era Cap & standings (doubled by Celestial Accord)."
  (let* ((hid (house-id h))
         (cities (house-cities camp hid))
         (base (+ (* 120 (length cities))
                  (* 18 (loop for c in cities sum (city-pop c)))
                  (* 35 (length (house-techs h)))
                  (* 90 (count-if (lambda (td) (member (d:tech-id td) (house-techs h))) d:*archive-techs*))
                  (* 60 (length (house-relics h)))
                  (if (some #'city-wonder-p cities) 400 0))))
    (if (house-has-tech-p h :celestial-accord) (* 2 base) base)))

(defun rival-mandate-threat (camp)
  "Return (values wonder-city rival-house turns-held) for the most urgent hostile Great Power Mandate Wonder, or NIL."
  (let* ((ph (player-house camp))
         (pid (and ph (house-id ph)))
         (best-c nil) (best-h nil) (best-t -1))
    (when pid
      (dolist (c (camp-cities camp))
        (when (and (city-wonder-p c)
                   (/= (city-house-id c) pid)
                   (>= (count-house-cities camp (city-house-id c)) 3)
                   (not (member (house-treaty-with camp pid (city-house-id c)) '(:vassal :alliance))))
          (let ((wt (city-wonder-turns c)))
            (when (> wt best-t)
              (setf best-c c
                    best-h (find-house camp (city-house-id c))
                    best-t wt))))))
    (when best-c
      (values best-c best-h best-t))))

(defun house-dynastic-title (camp h)
  "Progressive RotK X Imperial Dynastic Title as (values title tier short-seal)."
  (let* ((hid (house-id h))
         (cities (house-cities camp hid))
         (nc (length cities))
         (has-w (some #'city-wonder-p cities))
         (nv (count-if (lambda (tr) (eq (cdr tr) :vassal)) (house-treaties h)))
         (sc (house-score camp h))
         (tier (cond ((or (>= nc 7) has-w (>= sc 1650)) 4)
                     ((or (>= nc 5) (and (>= nc 3) (plusp nv)) (>= sc 1000)) 3)
                     ((or (>= nc 3) (>= sc 550)) 2)
                     (t 1))))
    (ecase tier
      (4 (values "Son of Heaven"   4 "EMPEROR"))
      (3 (values "Hegemon King"    3 "KING"))
      (2 (values "Grand Protector" 2 "DUKE"))
      (1 (values "Regional Lord"   1 "LORD")))))

(defun check-dynastic-accession (camp)
  "Promote Player House's Dynastic Title Tier when milestones are crossed (+25 Lore, +4 Court Loy, Chronicle)."
  (let ((ph (player-house camp)))
    (when ph
      (multiple-value-bind (title tier seal) (house-dynastic-title camp ph)
        (declare (ignore seal))
        (when (> tier (house-title-tier ph))
          (setf (house-title-tier ph) tier)
          (incf (house-lore ph) 25)
          (dolist (o (house-officers camp (house-id ph)))
            (setf (officer-loyalty o) (min 100 (+ (officer-loyalty o) 4))))
          (let ((msg (format nil "IMPERIAL ACCESSION! ~a acclaimed as ~a! (+25 Lore, +4 Court Loy)"
                             (house-name ph) title)))
            (push msg (camp-dispatch camp))
            (record-chronicle camp :decree msg)
            title))))))

(defun army-combat-power (camp a)
  "Estimate Banner Army combat strength & highest squad Era as (values power max-era)."
  (let* ((gen (and (army-general-id a) (find-officer camp (army-general-id a))))
         (val (if gen (officer-val gen) 60))
         (max-era 1)
         (raw 0))
    (dolist (uid (army-squads a))
      (let ((ud (or (d:find-unit uid) (first d:*unit-defs*))))
        (setf max-era (max max-era (d:unit-era ud)))
        (incf raw (+ (d:unit-hp ud) (* 3 (d:unit-atk ud)) (* 2 (d:unit-def ud))))))
    (values (max 10 (round (* raw (/ (+ 70 val) 130f0) (/ (max 30 (army-morale a)) 100f0))))
            max-era)))

(defun house-military-power (camp hid)
  "Total Banner Army combat power fielded by House HID across the continent."
  (loop for a in (house-armies camp hid)
        when (eq (army-kind a) :banner)
        sum (nth-value 0 (army-combat-power camp a))))

(defun governor-trait-perk-summary (camp c)
  "Human-readable summary of active Commandery perks granted by City C's Governor traits, or NIL."
  (let* ((gov (and c (city-governor-id c) (find-officer camp (city-governor-id c))))
         (wm (camp-map camp))
         (parts nil))
    (when gov
      (when (officer-has-trait-p gov :master-builder) (push "+6 Prod" parts))
      (when (officer-has-trait-p gov :grand-steward)  (push "+4C/+4P/+2L" parts))
      (when (officer-has-trait-p gov :disciplined)    (push "+3 Prod" parts))
      (when (officer-has-trait-p gov :silver-tongue)  (push "+6 Coin" parts))
      (when (officer-has-trait-p gov :omen-reader)    (push "+4 Lore" parts))
      (when (officer-has-trait-p gov :iron-wall)      (push "+25% Gate" parts))
      (when (and (officer-has-trait-p gov :river-rat)
                 (or (city-port-p c)
                     (some (lambda (hx) (member (w:hex-terrain hx) '(:river :sea)))
                           (w:hex-ring-within wm (city-q c) (city-r c) 1))))
        (push "+5 Grain" parts)))
    (when parts (format nil "~{~a~^ · ~}" (nreverse parts)))))

(defun reveal-around (camp hid q r radius)
  (declare (optimize (speed 3) (safety 1))
           (type fixnum hid q r radius))
  ;; Fog-of-war exploration mask is only rendered/queried for the player house.
  (let ((ph (player-house camp)))
    (when (and ph (= hid (house-id ph)))
      (let ((bit (the fixnum (ash 1 (the (integer 0 29) (mod hid 30))))))
        (declare (type fixnum bit))
        (w:do-hex-ring-within (hx (camp-map camp) q r radius)
          (let ((ex (w:hex-explored hx)))
            (declare (type fixnum ex))
            (unless (logtest ex bit)
              (setf (w:hex-explored hx) (logior ex bit)))))))))

;;; ==================== PROCEDURAL OFFICER & WORLD SETUP ====================
(defun spawn-officer (camp hid &key (age nil) (role :general))
  (let* ((rng (camp-rng camp))
         (sn (d:rng-pick rng d:*officer-surnames*))
         (gn (d:rng-pick rng d:*officer-given-names*))
         (t1 (d:rng-pick rng d:*officer-traits*))
         (t2 (d:rng-pick rng d:*officer-traits*))
         (traits (if (eq t1 t2) (list t1) (list t1 t2)))
         (o (make-officer
             :id (fresh-id camp)
             :name (format nil "~a ~a" sn gn)
             :house-id hid
             :age (or age (d:rng-range rng 22 44))
             :max-age (d:rng-range rng 58 74)
             :cmd (+ (if (eq role :general) 68 48) (d:rng-range rng 0 24))
             :val (+ (if (eq role :general) 66 42) (d:rng-range rng 0 26))
             :gui (+ (if (eq role :astrologer) 74 48) (d:rng-range rng 0 22))
             :stw (+ (if (eq role :governor) 72 46) (d:rng-range rng 0 24))
             :loyalty (d:rng-range rng 64 92)
             :ambition (d:rng-range rng 20 82)
             :traits traits
             :bust-seed (d:next-u32 rng))))
    (push o (camp-officers camp))
    o))

(defun pick-city-name (camp)
  (let* ((used (mapcar #'city-name (camp-cities camp)))
         (avail (remove-if (lambda (n) (member n used :test #'string=))
                           (coerce d:*city-names* 'list))))
    (if avail
        (d:rng-pick (camp-rng camp) avail)
        (format nil "Commandery ~d" (1+ (length (camp-cities camp)))))))

(defun claim-commandery (camp c)
  "Assign a 2-hex commandery radius around city C."
  (let ((wm (camp-map camp)) (hid (city-house-id c)))
    (w:do-hex-ring-within (hx wm (city-q c) (city-r c) 2)
      (when (and (not (eq (w:hex-terrain hx) :sea))
                 (or (null (w:hex-owner hx)) (eql (w:hex-owner hx) hid)))
        (setf (w:hex-owner hx) hid (w:hex-city-id hx) (city-id c))))
    (let ((chx (w:hex-at wm (city-q c) (city-r c))))
      (setf (w:hex-road-p chx) t (w:hex-owner chx) hid (w:hex-city-id chx) (city-id c)))
    (when (some (lambda (p) (member (w:hex-terrain (w:hex-at wm (car p) (cdr p))) '(:river :sea)))
                (w:hex-neighbors wm (city-q c) (city-r c)))
      (setf (city-port-p c) t))
    (reveal-around camp hid (city-q c) (city-r c) 4)))

(defun rivers-frozen-p (camp)
  "T when rivers are frozen solid and crossable on foot (Winter OR Early Frost Celestial Omen)."
  (or (eq (camp-season camp) :winter)
      (eq (camp-omen camp) :early-frost)))

(declaim (type (simple-array fixnum (128)) *sup-src-qr* *sup-blk-qr* *sup-tgt-qr* *sup-fort-qr* *sup-fort-own*
                                           *sup-city-qr* *sup-city-own* *sup-army-qr* *sup-army-own*))
(declaim (type (simple-array (unsigned-byte 32) (32)) *sup-fmask*))
(declaim (type (simple-array fixnum (32)) *sup-house-acnt*))
(defparameter *sup-src-qr*     (make-array 128 :element-type 'fixnum :initial-element 0))
(defparameter *sup-blk-qr*     (make-array 128 :element-type 'fixnum :initial-element 0))
(defparameter *sup-tgt-qr*     (make-array 128 :element-type 'fixnum :initial-element 0))
(defparameter *sup-fort-qr*    (make-array 128 :element-type 'fixnum :initial-element 0))
(defparameter *sup-fort-own*   (make-array 128 :element-type 'fixnum :initial-element 0))
(defparameter *sup-city-qr*    (make-array 128 :element-type 'fixnum :initial-element 0))
(defparameter *sup-city-own*   (make-array 128 :element-type 'fixnum :initial-element 0))
(defparameter *sup-army-qr*    (make-array 128 :element-type 'fixnum :initial-element 0))
(defparameter *sup-army-own*   (make-array 128 :element-type 'fixnum :initial-element 0))
(defparameter *sup-fmask*      (make-array 32  :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *sup-house-acnt* (make-array 32  :element-type 'fixnum :initial-element 0))

(defun army-allied-supply-p (camp a)
  "Return (values T source-house-name) when Banner A is drawing Grain Supply via an Allied/Vassal/Suzerain Relief Convoy."
  (let ((spath (and a (plusp (army-supply a)) (army-supply-path a))))
    (when spath
      (let* ((root (first spath))
             (hx (and root (w:hex-at (camp-map camp) (car root) (cdr root))))
             (ho (and hx (w:hex-owner hx))))
        (when (and ho (/= ho (army-house-id a)))
          (let ((sh (find-house camp ho)))
            (values t (if sh (house-name sh) "Ally"))))))))

(defun refresh-supply-tethers (camp &key preserve-supply-p)
  "Compute exact Grain Supply Tethers for all armies using ONE zero-alloc early-exit multi-source BFS per house,
   including RotK X Allied/Vassal/Suzerain Imperial Relief Convoy supply sharing."
  (declare (optimize (speed 3) (safety 1)))
  (let* ((wm (camp-map camp))
         (hexes (w:wmap-hexes wm))
         (season (if (rivers-frozen-p camp) :winter (camp-season camp)))
         (houses (camp-houses camp))
         (cities (camp-cities camp))
         (armies (camp-armies camp))
         (src-qr *sup-src-qr*)
         (blk-qr *sup-blk-qr*)
         (tgt-qr *sup-tgt-qr*)
         (fort-qr *sup-fort-qr*)
         (fort-own *sup-fort-own*)
         (city-qr *sup-city-qr*)
         (city-own *sup-city-own*)
         (army-qr *sup-army-qr*)
         (army-own *sup-army-own*)
         (fmasks *sup-fmask*)
         (acnts *sup-house-acnt*)
         (fort-n 0)
         (city-n 0)
         (army-n 0))
    (declare (type (simple-array t (*)) hexes)
             (type (integer 0 128) fort-n city-n army-n))
    ;; 0. Pre-bucket houses' friendly bitmasks directly from house-treaties (ZERO find-house calls!),
    ;;    and single-pass pack all cities, armies & Frontier Forts into flat fixnum arrays!
    (dolist (h houses)
      (let ((hid (house-id h)))
        (declare (type fixnum hid))
        (when (and (>= hid 0) (< hid 31))
          (setf (aref fmasks hid) (the (unsigned-byte 32) (ash 1 (the (integer 0 30) hid)))
                (aref acnts hid) 0))))
    (dolist (h houses)
      (let ((hid (house-id h)))
        (declare (type fixnum hid))
        (when (and (>= hid 0) (< hid 31))
          (let ((hbit (the (unsigned-byte 32) (ash 1 (the (integer 0 30) hid)))))
            (dolist (tr (house-treaties h))
              (let ((st (cdr tr)))
                (when (or (eq st :alliance) (eq st :vassal))
                  (let ((ohid (the fixnum (car tr))))
                    (when (and (>= ohid 0) (< ohid 31))
                      (setf (aref fmasks hid)  (logior (aref fmasks hid)  (the (unsigned-byte 32) (ash 1 (the (integer 0 30) ohid))))
                            (aref fmasks ohid) (logior (aref fmasks ohid) hbit)))))))))))
    (dolist (c cities)
      (when (< city-n 128)
        (setf (aref city-qr city-n) (logior (the (integer 0 255) (city-q c))
                                            (ash (the (integer 0 255) (city-r c)) 8))
              (aref city-own city-n) (city-house-id c))
        (incf city-n)))
    (dolist (a armies)
      (let ((ahid (army-house-id a)))
        (declare (type fixnum ahid))
        (when (and (>= ahid 0) (< ahid 31))
          (incf (aref acnts ahid)))
        (when (< army-n 128)
          (setf (aref army-qr army-n) (logior (the (integer 0 255) (army-q a))
                                              (ash (the (integer 0 255) (army-r a)) 8))
                (aref army-own army-n) ahid)
          (incf army-n))))
    ;; 1. Zero-alloc L1 byte-array scan for owned :frontier-fort forward supply depots (O(1) skip when fort-cnt=0!)
    (let ((fcnt (w:wmap-fort-cnt wm)))
      (declare (type fixnum fcnt))
      (when (plusp fcnt)
        (let ((codes (w:wmap-imp-codes wm))
              (seen 0))
          (declare (type (or null (simple-array (unsigned-byte 8) (*))) codes)
                   (type fixnum seen))
          (when codes
            (dotimes (i (length codes))
              (when (= (aref codes i) 1)
                (incf seen)
                (let* ((hx (aref hexes i))
                       (ho (w:hex-owner hx)))
                  (when (and ho (< fort-n 128))
                    (setf (aref fort-qr fort-n) (logior (the (integer 0 255) (w:hex-q hx))
                                                        (ash (the (integer 0 255) (w:hex-r hx)) 8))
                          (aref fort-own fort-n) (the fixnum ho))
                    (incf fort-n)))
                (when (>= seen fcnt) (return))))))))
    (dolist (h houses)
      (let ((hid (house-id h)))
        (declare (type fixnum hid))
        (when (and (>= hid 0) (< hid 31) (plusp (aref acnts hid)))
          (let ((tgt-n 0)
                (blk-n 0)
                (self-bit (the (unsigned-byte 32) (ash 1 (the (integer 0 30) hid))))
                (fmask (aref fmasks hid))
                (src-n 0)
                (has-city nil))
            (declare (type (unsigned-byte 32) self-bit fmask)
                     (type (integer 0 128) tgt-n blk-n src-n))
            ;; Single linear scan over flat army-qr splits own targets & non-friendly blockers!
            (dotimes (ai army-n)
              (let ((ao (aref army-own ai)))
                (declare (type fixnum ao))
                (cond
                  ((= ao hid)
                   (setf (aref tgt-qr tgt-n) (aref army-qr ai))
                   (incf tgt-n))
                  ((not (and (>= ao 0) (< ao 31) (logbitp (the (integer 0 30) ao) fmask)))
                   (setf (aref blk-qr blk-n) (aref army-qr ai))
                   (incf blk-n)))))
            ;; Collect own cities from flat city-qr
            (dotimes (ci city-n)
              (when (= (aref city-own ci) hid)
                (setf has-city t)
                (when (< src-n 128)
                  (setf (aref src-qr src-n) (aref city-qr ci))
                  (incf src-n))))
            (if (not has-city)
                (dolist (a armies)
                  (when (= (army-house-id a) hid)
                    (unless preserve-supply-p (setf (army-supply a) 100))
                    (setf (army-supply-path a) nil)))
                (progn
                  ;; Reverse own-city slice to match original push-order tie-breaking bit-identically
                  (loop for i of-type (integer 0 128) from 0 below (ash src-n -1) do
                    (let* ((j (- src-n 1 i)) (tmp (aref src-qr i)))
                      (setf (aref src-qr i) (aref src-qr j) (aref src-qr j) tmp)))
                  ;; Append owned Frontier Forts in reverse scan order (exact original push order)
                  (loop for fi of-type fixnum from (1- fort-n) downto 0 do
                    (when (and (= (aref fort-own fi) hid) (< src-n 128))
                      (setf (aref src-qr src-n) (aref fort-qr fi))
                      (incf src-n)))
                  ;; Append Allied/Vassal/Suzerain cities & Frontier Forts for Coalition Relief Convoys!
                  (when (/= fmask self-bit)
                    (dotimes (ci city-n)
                      (let ((co (aref city-own ci)))
                        (declare (type fixnum co))
                        (when (and (/= co hid)
                                   (>= co 0) (< co 31)
                                   (logbitp (the (integer 0 30) co) fmask)
                                   (< src-n 128))
                          (setf (aref src-qr src-n) (aref city-qr ci))
                          (incf src-n))))
                    (loop for fi of-type fixnum from (1- fort-n) downto 0 do
                      (let ((fo (aref fort-own fi)))
                        (declare (type fixnum fo))
                        (when (and (/= fo hid)
                                   (>= fo 0) (< fo 31)
                                   (logbitp (the (integer 0 30) fo) fmask)
                                   (< src-n 128))
                          (setf (aref src-qr src-n) (aref fort-qr fi))
                          (incf src-n)))))
                  (let* ((max-r (house-supply-range camp h))
                         (embark (house-can-embark-river-p camp h))
                         (gen (w:run-house-supply-bfs-packed wm hid src-qr src-n blk-qr blk-n tgt-qr tgt-n season
                                                             :max-range max-r
                                                             :can-embark-river embark
                                                             :friendly-mask fmask)))
                    (dolist (a armies)
                      (when (= (army-house-id a) hid)
                        (multiple-value-bind (pct path)
                            (w:query-house-supply-tether wm gen (army-q a) (army-r a) season
                                                         :max-range max-r
                                                         :can-embark-river embark)
                          (unless preserve-supply-p (setf (army-supply a) pct))
                          (setf (army-supply-path a) path)))))))))))))

(defun roll-omen-for-season (rng season)
  "Deterministically roll an eligible Celestial Omen keyword for SEASON."
  (let* ((eligible (remove-if-not (lambda (om) (member season (d:omen-seasons om))) d:*omens*))
         (picked (if (and eligible (d:rng-chance rng 45)) (d:rng-pick rng eligible) (first d:*omens*))))
    (d:omen-id picked)))

(defun player-can-forecast-omen-p (camp)
  "T when the player can forecast next season's Celestial Omen (Marsh Star-Seers heritage, Bronze Astrolabe tech, or Omen-Reader / GUI>=80 Scholar)."
  (let* ((ph (player-house camp))
         (pid (and ph (house-id ph))))
    (and ph
         (or (eq (house-culture-id ph) :marsh-starseers)
             (house-has-tech-p ph :bronze-astrolabe)
             (some (lambda (o)
                     (and (null (officer-captive-by o))
                          (or (officer-has-trait-p o :omen-reader)
                              (>= (officer-gui o) 80))))
                   (house-officers camp pid))))))

(defun make-campaign* (&key (seed 20261224) (player-culture :river-bureaucrats))
  "Create a fresh 48x32 DEFREIGN campaign with Classic Lone Settler Turn 1 Start and 5 procedural cultural rivals."
  (let* ((rng (d:make-rng* seed))
         (wm (w:make-world-map* seed))
         (camp (make-campaign :seed seed :rng rng :map wm :year 1 :season :spring :turn 1
                              :omen :clear-heavens))
         (pcdef (d:find-culture player-culture))
         (pcid (d:culture-id pcdef))
         (pname (case pcid
                  (:steppe-horselords "Golden Steppe Banner")
                  (:mountain-smiths   "Iron Crag Dynasty")
                  (:marsh-starseers   "Pale Marsh Court")
                  (t                  "House of the Jade Seal")))
         (p-squads (case pcid
                     (:steppe-horselords '(:bronze-spear :bronze-chariot :composite-bow :war-drummer))
                     (:mountain-smiths   '(:bronze-spear :bronze-spear :composite-bow :timber-ram))
                     (:marsh-starseers   '(:bronze-spear :composite-bow :astrologer :war-drummer))
                     (t                  '(:bronze-spear :bronze-spear :composite-bow :war-drummer))))
         (starts nil))
    ;; Player House (id 1): Classic Lone Settler + Escort Banner on a fertile river valley!
    (let* ((p-pos (w:find-good-start-hex wm starts :min-dist 10))
           (ph (make-house :id (fresh-id camp) :name pname
                           :culture-id pcid :player-p t
                           :techs (case pcid
                                    (:steppe-horselords '(:bronze-phalanx :terraced-granaries :commandery-seals :spoke-chariots))
                                    (:mountain-smiths   '(:bronze-phalanx :terraced-granaries :commandery-seals :timber-rams))
                                    (:marsh-starseers   '(:bronze-phalanx :terraced-granaries :commandery-seals :wind-calling))
                                    (t                  '(:bronze-phalanx :terraced-granaries :commandery-seals)))
                           :active-tech :river-barges)))
      (push p-pos starts)
      (push ph (camp-houses camp))
      ;; Lone Settler Expedition (ready to found Capital on Turn 1 or pick adjacent valley!)
      (let ((settler (make-army :id (fresh-id camp) :name "Imperial Settlers"
                                :house-id (house-id ph) :kind :settler
                                :q (car p-pos) :r (cdr p-pos) :prev-q (car p-pos) :prev-r (cdr p-pos)
                                :squads '(:bronze-spear) :formation :tortoise-shell)))
        (push settler (camp-armies camp)))
      ;; Starter Sovereign Guard Banner on adjacent passable hex
      (let* ((nb (or (find-if (lambda (p) (w:hex-passable-p (w:hex-at wm (car p) (cdr p)) :spring))
                              (w:hex-neighbors wm (car p-pos) (cdr p-pos)))
                     p-pos))
             (gen (spawn-officer camp (house-id ph) :age 31 :role :general))
             (lt  (spawn-officer camp (house-id ph) :age 27 :role :astrologer))
             (banner (make-army :id (fresh-id camp) :name "1st Jade Banner"
                                :house-id (house-id ph) :kind :banner
                                :q (car nb) :r (cdr nb) :prev-q (car nb) :prev-r (cdr nb)
                                :general-id (officer-id gen) :lt1-id (officer-id lt)
                                :squads p-squads
                                :formation (d:culture-formation pcdef) :ritual :wind-fire)))
        (setf (officer-name gen) "Lin Zhao" (officer-cmd gen) 84 (officer-val gen) 78 (officer-loyalty gen) 90 (officer-ambition gen) 25
              (officer-army-id gen) (army-id banner)
              (officer-name lt) "Xu Mei" (officer-gui lt) 88 (officer-loyalty lt) 86 (officer-ambition lt) 22
              (officer-army-id lt) (army-id banner))
        (push banner (camp-armies camp)))
      (reveal-around camp (house-id ph) (car p-pos) (cdr p-pos) 5))

    ;; 5 Procedural Cultural Rival Houses across the 48x32 continent
    (let ((rival-specs '(("House Wei"    :steppe-horselords)
                         ("House Lu"     :mountain-smiths)
                         ("House Deng"   :marsh-starseers)
                         ("House Song"   :river-bureaucrats)
                         ("House Zhao"   :steppe-horselords))))
      (dolist (spec rival-specs)
        (let* ((rpos (w:find-good-start-hex wm starts :min-dist 9))
               (rh (make-house :id (fresh-id camp) :name (first spec) :culture-id (second spec) :player-p nil
                               :techs '(:bronze-phalanx :terraced-granaries :commandery-seals :spoke-chariots)
                               :active-tech :iron-forging)))
          (push rpos starts)
          (push rh (camp-houses camp))
          (let* ((gov (spawn-officer camp (house-id rh) :role :governor))
                 (gen (spawn-officer camp (house-id rh) :role :general))
                 (c (make-city :id (fresh-id camp) :name (pick-city-name camp) :house-id (house-id rh)
                               :q (car rpos) :r (cdr rpos) :pop 4 :wall-level 1 :governor-id (officer-id gov)
                               :mandate :fortify))
                 (cdef (d:find-culture (second spec)))
                 (arm (make-army :id (fresh-id camp) :name (format nil "~a Vanguard" (first spec))
                                 :house-id (house-id rh) :kind :banner
                                 :q (car rpos) :r (cdr rpos) :prev-q (car rpos) :prev-r (cdr rpos)
                                 :general-id (officer-id gen)
                                 :squads '(:bronze-spear :bronze-chariot :composite-bow :war-drummer)
                                 :formation (d:culture-formation cdef))))
            (setf (officer-city-id gov) (city-id c)
                  (officer-army-id gen) (army-id arm))
            (push c (camp-cities camp))
            (push arm (camp-armies camp))
            (claim-commandery camp c)))))
    ;; Initial treaties: Peace with everyone
    (dolist (h1 (camp-houses camp))
      (dolist (h2 (camp-houses camp))
        (unless (eql (house-id h1) (house-id h2))
          (push (cons (house-id h2) :peace) (house-treaties h1)))))
    (setf (camp-houses camp) (nreverse (camp-houses camp))
          (camp-dispatch camp)
          (list "Year 1 Spring: Your Settler Expedition stands on a fertile valley. Press A to found your Capital, or LT Radial to march first!"))
    (record-chronicle camp :era "The Realm awakens: 6 Dynastic Houses contend for the Mandate.")
    (record-map-snapshot camp)
    (refresh-supply-tethers camp)
    (setf (camp-next-omen camp) (roll-omen-for-season (camp-rng camp) :summer))
    camp))

;;; ==================== PLAYER & GOVERNOR COMMANDS ====================
(defun found-city (camp army-id)
  "Consume a Settler Expedition army to found a new Commandery City."
  (let ((a (find-army camp army-id)))
    (when (and a (eq (army-kind a) :settler))
      (let* ((hid (army-house-id a))
             (q (army-q a)) (r (army-r a))
             (hx (w:hex-at (camp-map camp) q r)))
        (when (and (member (w:hex-terrain hx) '(:plain :forest :hill))
                   (null (city-at camp q r)))
          (let* ((first-city-p (null (house-cities camp hid)))
                 (cname (if first-city-p "Jade Ford" (pick-city-name camp)))
                 (c (make-city :id (fresh-id camp) :name cname :house-id hid
                               :q q :r r :pop (if first-city-p 5 3) :wall-level 1
                               :granary-p first-city-p)))
            (push c (camp-cities camp))
            (setf (camp-armies camp) (remove a (camp-armies camp)))
            (claim-commandery camp c)
            ;; Appoint a Governor on founding Capital (Shen Liang) or frontier cities
            (if first-city-p
                (let ((gov (spawn-officer camp hid :age 44 :role :governor)))
                  (setf (officer-name gov) "Shen Liang" (officer-stw gov) 84 (officer-loyalty gov) 54
                        (officer-ambition gov) 76 (officer-city-id gov) (city-id c)
                        (city-governor-id c) (officer-id gov) (city-mandate c) :fortify))
                (let ((gov (spawn-officer camp hid :age (+ 28 (d:rng-range (camp-rng camp) 0 18)) :role :governor)))
                  (setf (officer-city-id gov) (city-id c)
                        (city-governor-id c) (officer-id gov)
                        (city-mandate c) (if (evenp (city-id c)) :grow :supply-hub))))
            (push (format nil "Founded Commandery City: ~a at (~d,~d)!" cname q r) (camp-dispatch camp))
            (push (list :found-city (camp-turn camp) cname q r) (camp-history camp))
            (record-chronicle camp :city (format nil "~a founded ~a at (~d,~d)." (house-name (find-house camp hid)) cname q r))
            (refresh-supply-tethers camp)
            c))))))

(defun queue-city-build (camp city-id build-id &optional target-q target-r)
  (let ((c (find-city camp city-id))
        (bdef (d:find-build build-id)))
    (when (and c bdef)
      (setf (city-queue c) (append (city-queue c) (list (cons build-id (when target-q (cons target-q target-r))))))
      t)))

(defun appoint-governor (camp city-id officer-id mandate-id)
  (let ((c (find-city camp city-id))
        (o (find-officer camp officer-id)))
    (when (and c o (eql (city-house-id c) (officer-house-id o))
               (null (officer-captive-by o)))
      ;; Prevent reassigning an active Banner Army General away from their field command
      (when (officer-army-id o)
        (let ((ar (find-army camp (officer-army-id o))))
          (when (and ar (eql (army-general-id ar) officer-id))
            (return-from appoint-governor nil))
          (when ar
            (when (eql (army-lt1-id ar) officer-id) (setf (army-lt1-id ar) nil))
            (when (eql (army-lt2-id ar) officer-id) (setf (army-lt2-id ar) nil))))
        (setf (officer-army-id o) nil))
      ;; Clear any previous city this officer governed
      (when (and (officer-city-id o) (not (eql (officer-city-id o) city-id)))
        (let ((prev-c (find-city camp (officer-city-id o))))
          (when (and prev-c (eql (city-governor-id prev-c) officer-id))
            (setf (city-governor-id prev-c) nil))))
      ;; Clear the target city's outgoing governor
      (when (and (city-governor-id c) (not (eql (city-governor-id c) officer-id)))
        (let ((old (find-officer camp (city-governor-id c))))
          (when old (setf (officer-city-id old) nil))))
      (setf (city-governor-id c) officer-id
            (city-mandate c) (d:mandate-id (d:find-mandate mandate-id))
            (officer-city-id o) city-id)
      t)))

(defun can-queue-city-build-p (camp city-id build-id)
  "Return (values ok-p reason) for queueing non-tile BUILD-ID in CITY-ID."
  (let* ((c (find-city camp city-id))
         (h (and c (find-house camp (city-house-id c))))
         (bd (d:find-build build-id)))
    (cond
      ((or (null c) (null h) (null bd)) (values nil "Invalid city or build."))
      ((and (d:build-tech bd) (not (member (d:build-tech bd) (house-techs h))))
       (values nil (format nil "Requires ~a" (d:tech-name (d:find-tech (d:build-tech bd))))))
      ((and (eq build-id :granary) (city-granary-p c)) (values nil "Already built"))
      ((and (eq build-id :academy) (city-academy-p c)) (values nil "Already built"))
      ((and (eq build-id :citadel-walls) (>= (city-wall-level c) 3)) (values nil "Max Wall Lv.3"))
      ((and (eq build-id :grand-wonder) (city-wonder-p c)) (values nil "Wonder built"))
      (t (values t nil)))))

(defun rush-city-queue (camp city-id)
  "Civ II Coin Rush-Buy: spend Coin (2x remaining prod, min 30C) to finish head of CITY-ID's queue immediately."
  (let* ((c (find-city camp city-id))
         (h (and c (find-house camp (city-house-id c))))
         (head (and c (first (city-queue c))))
         (bd (and head (d:find-build (car head)))))
    (when (and c h head bd (not (eq (car head) :grand-wonder)))
      (let* ((rem (max 1 (- (d:build-cost bd) (city-prod-bank c))))
             (cost (max 30 (* 2 rem))))
        (when (>= (house-coin h) cost)
          (decf (house-coin h) cost)
          (setf (city-prod-bank c) 0)
          (pop (city-queue c))
          (complete-city-build camp c head)
          (values t cost (d:build-name bd)))))))

(defun set-city-tax-rate (camp city-id rate)
  "Set a Commandery's Tribute Stance (:light, :standard, or :heavy)."
  (let ((c (find-city camp city-id)))
    (when (and c (member rate '(:light :standard :heavy)))
      (setf (city-tax-rate c) rate)
      rate)))

(defun cycle-city-tax-rate (camp city-id)
  "Cycle a Commandery's Tribute Stance (:standard -> :heavy -> :light -> :standard)."
  (let ((c (find-city camp city-id)))
    (when c
      (set-city-tax-rate camp city-id
                         (case (city-tax-rate c)
                           (:standard :heavy)
                           (:heavy    :light)
                           (t         :standard))))))

(defun estimate-house-income (camp house-id)
  "Estimate per-season net (values grain stone coin lore research-turns) for HOUSE-ID."
  (let* ((h (find-house camp house-id))
         (wm (camp-map camp))
         (season (camp-season camp))
         (g 6) (s 6) (co 8) (lo 6))
    (when h
      (let ((banners (count-if (lambda (a) (eq (army-kind a) :banner)) (house-armies camp house-id))))
        (dolist (c (house-cities camp house-id))
          (w:do-hex-ring-within (hx wm (city-q c) (city-r c) 2)
            (when (eql (w:hex-city-id hx) (city-id c))
              (multiple-value-bind (hg hs hc hl) (w:hex-yields hx season)
                (incf g hg) (incf s hs) (incf co hc) (incf lo hl))
              (when (and (eq (w:hex-improvement hx) :terraced-farm) (house-has-tech-p h :terraced-granaries)) (incf g 2))
              (when (and (eq (w:hex-improvement hx) :terraced-farm) (house-has-tech-p h :iron-plows)) (incf g 1) (incf s 1))
              (when (and (eq (w:hex-deposit hx) :salt-silk) (house-has-tech-p h :salt-monopoly)) (incf co 12))
              (when (and (eq (w:hex-deposit hx) :ley-stone) (house-has-tech-p h :ley-quarrying)) (incf lo 6))))
          (when (city-granary-p c) (incf g 6))
          (when (city-academy-p c) (incf lo (if (house-has-tech-p h :merit-exams) 7 5)))
          (case (city-tax-rate c)
            (:light (incf g 4) (setf co (max 0 (- co 2))))
            (:heavy (incf co 7)))
          (when (city-festival-p camp c) (incf co 4) (incf lo 2))
          (if (city-port-blockaded-p camp c)
              (setf co (max 0 (- co 3)))
              (multiple-value-bind (twc twl) (city-trade-winds-bonus camp c)
                (incf co twc) (incf lo twl)))
          (multiple-value-bind (rnc rng rnl) (city-road-network-bonus camp c)
            (incf co rnc) (incf g rng) (incf lo rnl))
          (when (zerop (city-besieged-turns c))
            (multiple-value-bind (pt pl ptag pco ppr plo) (city-prosperity-tier c)
              (declare (ignore pt pl ptag ppr))
              (incf co pco) (incf lo plo)))
          (when (city-governor-id c)
            (let ((gov (find-officer camp (city-governor-id c))))
              (when (house-has-tech-p h :grand-chancellery) (incf co 4) (incf g 4))
              (when (and gov (>= (officer-rank gov) 2)) (incf co 3) (incf lo 2))
              (when (officer-has-trait-p gov :silver-tongue)  (incf co 6))
              (when (officer-has-trait-p gov :grand-steward)  (incf co 4) (incf lo 2))
              (when (officer-has-trait-p gov :omen-reader)    (incf lo 4))
              (when (and (officer-has-trait-p gov :river-rat)
                         (or (city-port-p c)
                             (block has-w
                               (w:do-hex-ring-within (hx wm (city-q c) (city-r c) 1)
                                 (when (member (w:hex-terrain hx) '(:river :sea))
                                   (return-from has-w t))))))
                (incf g 5))
              ;; Relic Sanctuary Aura: Relic-bearing Governor radiates Commandery bonuses (+Masterwork bonus)!
              (when (and gov (officer-relic gov) (house-has-tech-p h :relic-sanctuaries))
                (incf g 5) (incf co 5) (incf lo 4)
                (when (member (officer-relic gov) (house-reforged-relics h))
                  (incf co 3) (incf lo 2))))))
        (dolist (tr (house-treaties h))
          (case (cdr tr)
            (:trade    (incf co 10))
            (:alliance (incf co 8) (incf lo 4))
            (:vassal   (incf co 14) (incf g 12))))
        (when (and (eq season :autumn) (house-has-tech-p h :crop-rotation)) (setf g (floor (* g 125) 100)))
        (when (eq (camp-omen camp) :jade-rain) (setf g (floor (* g 115) 100)))
        (when (and (house-player-p h) (plusp (camp-canal-turns camp))) (setf g (floor (* g 115) 100)))
        ;; Cultural Heritage Economic Passives
        (case (house-culture-id h)
          (:river-bureaucrats (setf g  (floor (* g  110) 100)))
          (:mountain-smiths   (setf s  (floor (* s  115) 100)))
          (:marsh-starseers   (setf lo (floor (* lo 115) 100))))
        (when (house-has-tech-p h :coin-minting) (setf co (floor (* co 120) 100)))
        (when (house-has-tech-p h :imperial-bureaucracy) (setf co (floor (* co 120) 100)))
        (when (house-has-deposit-p camp house-id :salt-silk) (setf co (floor (* co 110) 100)))
        (setf co (max 2 (- co (* banners (if (house-has-tech-p h :war-commissariat) 6 8)))))
        (let* ((at (house-active-tech h))
               (td (and at (d:find-tech at)))
               (rlore (max 6 (floor (* lo 56) 100)))
               (rturns (if td (max 1 (ceiling (max 1 (- (d:tech-cost td) (house-tech-progress h))) rlore)) 0)))
          (values g s co lo rturns))))))

(defun house-treaty-with (camp hid-a hid-b)
  (declare (optimize (speed 3) (safety 1)))
  (if (and hid-a hid-b)
      (let ((fa (the fixnum hid-a))
            (fb (the fixnum hid-b)))
        (if (and (>= fa 0) (< fa 8) (>= fb 0) (< fb 8))
            (svref (camp-treaty-lut camp) (logior (ash fa 3) fb))
            (let ((ha (find-house camp fa)))
              (if ha
                  (dolist (tr (house-treaties ha) :peace)
                    (when (= (the fixnum (car tr)) fb) (return (cdr tr))))
                  :peace))))
      :peace))

(defun valid-tile-build-p (camp city-id build-id q r)
  "Return T if (Q,R) is a valid Commandery hex for BUILD-ID under CITY-ID."
  (let* ((c (find-city camp city-id))
         (wm (camp-map camp))
         (hx (and c (w:in-bounds-p wm q r) (w:hex-at wm q r))))
    (and c hx
         (eql (w:hex-city-id hx) city-id)
         (not (and (= q (city-q c)) (= r (city-r c))))
         (null (w:hex-improvement hx))
         (case build-id
           (:terraced-farm (eq (w:hex-terrain hx) :plain))
           (:iron-mine (member (w:hex-terrain hx) '(:hill :mountain)))
           (:river-port (and (member (w:hex-terrain hx) '(:plain :forest :hill))
                             (some (lambda (p) (member (w:hex-terrain (w:hex-at wm (car p) (cdr p))) '(:river :sea)))
                                   (w:hex-neighbors wm q r))))
           (:stone-road (or (and (member (w:hex-terrain hx) '(:plain :forest :hill)) (not (w:hex-road-p hx)))
                            (and (eq (w:hex-terrain hx) :river) (not (w:hex-bridge-p hx)))))
           (t (member (w:hex-terrain hx) '(:plain :forest :hill)))))))

(defun equip-relic (camp officer-id relic-id)
  "Equip RELIC-ID from the officer's house vault onto OFFICER-ID (unequipping any prior holder)."
  (let* ((o (find-officer camp officer-id))
         (h (and o (find-house camp (officer-house-id o)))))
    (when (and o h (or (null relic-id) (member relic-id (house-relics h))))
      (when relic-id
        (dolist (other (house-officers camp (house-id h)))
          (when (eq (officer-relic other) relic-id) (setf (officer-relic other) nil))))
      (setf (officer-relic o) relic-id)
      t)))

(defun reforge-relic (camp officer-id)
  "RotK Imperial Armory Masterwork Reforging: spend 100C & 50S (discounted to 75C & 35S with Iron or Ley-Stone deposit!)
to inscribe OFFICER-ID's equipped Relic as a Masterwork (+4 to Relic's positive stats, +8 Loyalty, radiant 3D Bust gem
& +3C/+2L Sanctuary Aura bonus). Returns (values t msg) on success, or (values nil reason)."
  (let* ((o (find-officer camp officer-id))
         (h (and o (find-house camp (officer-house-id o))))
         (rid (and o (officer-relic o)))
         (rd (and rid (d:find-relic rid))))
    (cond
      ((or (null o) (null h) (officer-captive-by o))
       (values nil "Select a free Court Officer to reforge an equipped Relic."))
      ((null rd)
       (values nil (format nil "~a has no Relic equipped ([X] Equip Relic first)." (officer-name o))))
      ((member rid (house-reforged-relics h))
       (values nil (format nil "~a is already inscribed as a Masterwork Relic!" (d:relic-name rd))))
      (t
       (let* ((hid (house-id h))
              (disc-p (or (house-has-deposit-p camp hid :iron) (house-has-deposit-p camp hid :ley-stone)))
              (cc (if disc-p 75 100))
              (sc (if disc-p 35 50)))
         (cond
           ((or (< (house-coin h) cc) (< (house-stone h) sc))
            (values nil (format nil "Masterwork Reforge requires ~d Coin & ~d Stone~a."
                                cc sc (if disc-p " (Deposit Discount)" ""))))
           (t
            (decf (house-coin h) cc)
            (decf (house-stone h) sc)
            (pushnew rid (house-reforged-relics h))
            (let ((boosted nil))
              (when (plusp (d:relic-cmd rd)) (setf (officer-cmd o) (min 100 (+ (officer-cmd o) 4)) boosted t))
              (when (plusp (d:relic-val rd)) (setf (officer-val o) (min 100 (+ (officer-val o) 4)) boosted t))
              (when (plusp (d:relic-gui rd)) (setf (officer-gui o) (min 100 (+ (officer-gui o) 4)) boosted t))
              (when (plusp (d:relic-stw rd)) (setf (officer-stw o) (min 100 (+ (officer-stw o) 4)) boosted t))
              (unless boosted
                (setf (officer-cmd o) (min 100 (+ (officer-cmd o) 4))
                      (officer-val o) (min 100 (+ (officer-val o) 4)))))
            (setf (officer-loyalty o) (min 100 (+ (officer-loyalty o) 8)))
            (let ((msg (format nil "MASTERWORK REFORGED! ~a inscribed for ~a (+4 Relic Stats, +8 Loyalty, -~dC -~dS)!"
                               (d:relic-name rd) (officer-name o) cc sc)))
              (push msg (camp-dispatch camp))
              (record-chronicle camp :decree msg)
              (values t msg)))))))))

(defun assign-lieutenant (camp army-id officer-id)
  "Assign an idle Court Officer into a Banner Army's Lieutenant slot (lt1 or lt2), boosting battle stats."
  (let ((a (find-army camp army-id))
        (o (find-officer camp officer-id)))
    (when (and a o (eq (army-kind a) :banner)
               (eql (army-house-id a) (officer-house-id o))
               (null (officer-captive-by o))
               (not (eql (army-general-id a) officer-id))
               (not (eql (army-lt1-id a) officer-id))
               (not (eql (army-lt2-id a) officer-id)))
      ;; Clear previous army assignment if any
      (when (officer-army-id o)
        (let ((old (find-army camp (officer-army-id o))))
          (when old
            (when (eql (army-lt1-id old) officer-id) (setf (army-lt1-id old) nil))
            (when (eql (army-lt2-id old) officer-id) (setf (army-lt2-id old) nil)))))
      (cond
        ((null (army-lt1-id a)) (setf (army-lt1-id a) officer-id (officer-army-id o) army-id) t)
        ((null (army-lt2-id a)) (setf (army-lt2-id a) officer-id (officer-army-id o) army-id) t)
        (t
         ;; Rotate lt2 out for the newly appointed Lieutenant
         (let ((prev (find-officer camp (army-lt2-id a))))
           (when prev (setf (officer-army-id prev) nil)))
         (setf (army-lt2-id a) officer-id (officer-army-id o) army-id)
         t)))))

(defun appoint-general (camp army-id officer-id)
  "Promote an Imperial Officer to lead Banner Army ARMY-ID, moving outgoing General to Court."
  (let ((a (find-army camp army-id))
        (o (find-officer camp officer-id)))
    (when (and a o (eq (army-kind a) :banner)
               (eql (army-house-id a) (officer-house-id o))
               (null (officer-captive-by o))
               (not (eql (army-general-id a) officer-id)))
      ;; Detach officer from previous city or army command
      (when (officer-city-id o)
        (let ((prev-c (find-city camp (officer-city-id o))))
          (when (and prev-c (eql (city-governor-id prev-c) officer-id))
            (setf (city-governor-id prev-c) nil)))
        (setf (officer-city-id o) nil))
      (when (officer-army-id o)
        (let ((prev-a (find-army camp (officer-army-id o))))
          (when prev-a
            (when (eql (army-general-id prev-a) officer-id) (setf (army-general-id prev-a) nil))
            (when (eql (army-lt1-id prev-a) officer-id)     (setf (army-lt1-id prev-a) nil))
            (when (eql (army-lt2-id prev-a) officer-id)     (setf (army-lt2-id prev-a) nil)))))
      ;; Move outgoing General back to Court
      (when (army-general-id a)
        (let ((old (find-officer camp (army-general-id a))))
          (when old (setf (officer-army-id old) nil))))
      (setf (army-general-id a) officer-id
            (officer-army-id o) army-id)
      t)))

(defun merge-armies (camp src-id dst-id)
  "Consolidate squads from adjacent friendly Banner SRC-ID into DST-ID (up to 6 squads)."
  (let ((src (find-army camp src-id))
        (dst (find-army camp dst-id)))
    (when (and src dst (not (eql src-id dst-id))
               (eq (army-kind src) :banner) (eq (army-kind dst) :banner)
               (eql (army-house-id src) (army-house-id dst))
               (<= (w:hex-distance (army-q src) (army-r src) (army-q dst) (army-r dst)) 1)
               (< (length (army-squads dst)) 6))
      (let* ((room (- 6 (length (army-squads dst))))
             (take (subseq (army-squads src) 0 (min room (length (army-squads src)))))
             (left (nthcdr (length take) (army-squads src))))
        (setf (army-squads dst) (append (army-squads dst) take)
              (army-morale dst) (min 100 (round (+ (army-morale dst) (army-morale src)) 2)))
        (if left
            (setf (army-squads src) left)
            (progn
              (dolist (oid (list (army-general-id src) (army-lt1-id src) (army-lt2-id src)))
                (let ((o (and oid (find-officer camp oid))))
                  (when o (setf (officer-army-id o) nil))))
              (setf (camp-armies camp) (remove src (camp-armies camp)))))
        (refresh-supply-tethers camp)
        t))))

(defparameter *court-dilemmas*
  '((:id :wandering-blade
     :title "Wandering Swordmaster Seeks Commission"
     :body "A renowned frontier bladesman arrives at your capital gates bearing a lacquered halberd and asking to serve under your Imperial Seal."
     :opt-a "Grant Commission (-90 Coin · Recruit Elite General, VAL 86+)"
     :opt-b "Bestow Travel Purse (+18 Lore & Goodwill)")
    (:id :bumper-harvest
     :title "Bumper River Valley Harvest"
     :body "Warm rains and unbroken canals have yielded overflowing rice terraces across your commanderies. How shall the throne allocate the surplus?"
     :opt-a "Fill Imperial Granaries (+140 Grain for frontline Supply Tethers)"
     :opt-b "Levy Surplus Coin Tax (+110 Coin, -4 Governor Loyalty)")
    (:id :bronze-tablet
     :title "Ancient Bronze Tablet Unearthed"
     :body "Quarrymen uncovered a weathered pre-dynastic bronze tablet inscribed with archaic astronomical runes."
     :opt-a "Translate at Court Academy (+38 Lore toward Active Research)"
     :opt-b "Auction to Guild Merchants (+95 Coin & +35 Stone)")
    (:id :court-banquet
     :title "Solstice Banquet for Frontier Commanders"
     :body "Ambition stirs among distant governors as winter approaches. A ceremonial lacquer banquet could bind wavering hearts."
     :opt-a "Host Grand Imperial Banquet (-70 Coin · +10 Loyalty across ALL Officers!)"
     :opt-b "Keep Treasury Tight (+40 Grain & +30 Coin)")
    (:id :border-envoy
     :title "Secret Envoy from a Rival Banner"
     :body "A hooded envoy arrives under lantern light offering a quiet border truce and silk tribute to keep the river passes open."
     :opt-a "Accept Accord (+90 Coin & Peace with nearest warring Rival)"
     :opt-b "Dismiss with Pride (+12 Morale across all standing Banner Armies!)")
    (:id :star-omen-petition
     :title "Court Astrologers Petition for Incense"
     :body "Your Star-Seers request bronze astrolabe mirrors and cedar incense to decode buried monolith alignments."
     :opt-a "Fund Observatory (-60 Coin · +28 Lore & reveal a Lost Archive!)"
     :opt-b "Divert Masons to Fortifications (+45 Stone)")
    (:id :frontier-smugglers
     :title "Frontier Grain Smugglers Intercepted"
     :body "River patrols seized three unregistered grain barges slipping past the toll-bridges at dusk. Their river-wise captains plead for imperial clemency."
     :opt-a "Seize Contraband (+100 Grain & +65 Coin into Treasury)"
     :opt-b "Pardon into Supply Corps (All Banners +12 Morale & +15% Supply)")
    (:id :steppe-horse-breeder
     :title "Nomad Warhorse Breeder at the Pass"
     :body "A renowned northern horse-master offers a remount herd of swift steppe chargers trained to charge through river mud and arrow-hail."
     :opt-a "Purchase Remount Herd (-100 Coin · Add Era Cavalry Squad to Banner!)"
     :opt-b "Collect Frontier Grazing Toll (+55 Coin & +30 Grain)")
    (:id :relic-broker
     :title "Antiquarian Merchant Displays Sealed Box"
     :body "A grey-bearded collector unveils a jade-latched lacquer chest recovered from sunken marsh pilings—either an Imperial Relic or priceless lore."
     :opt-a "Acquire for Imperial Vault (-120 Coin · Recover Unclaimed Relic!)"
     :opt-b "Copy Inscriptions at Court (+45 Lore toward Active Research)")
    (:id :junior-general-petition
     :title "Ambitious Junior Officer Seeks Command"
     :body "A scarred young captain who held the breached river ford asks for formal promotion into your Imperial Court under his own war-banner."
     :opt-a "Promote Young Hero (-50 Coin · Recruit Disciplined Officer w/ :shock-rider)"
     :opt-b "Uphold Seniority Protocol (+6 Loyalty across ALL Court Officers)")
    (:id :martial-tournament
     :title "Grand Imperial Martial Tournament"
     :body "Your finest commanders petition to raise a vermilion dueling pavilion in the capital courtyard and test their halberds before the Throne."
     :opt-a "Host Martial Tournament (-65 Coin · Champion +5 VAL/+3 CMD & Sworn Oath!)"
     :opt-b "Order Garrison Field Drills (+10 Morale across Banners & +30 Grain)")
    (:id :court-debate
     :title "Jade Pavilion Scholar Debate"
     :body "Court philosophers and commandery stewards gather beneath jade lanterns to debate statecraft, astronomy, and the Mandate of Heaven."
     :opt-a "Convene Scholar Debate (-55 Coin · Top Sage +5 GUI/+4 STW & +42 Lore!)"
     :opt-b "Commission Imperial Tax Audit (+85 Coin & +25 Stone)")
    (:id :silk-caravan
     :title "Grand Silk Caravan at the River Gate"
     :body "Camel trains and painted river junks laden with western jade, salt, and lacquer silk arrive seeking an imperial market charter."
     :opt-a "Charter Imperial Bazaar (-50 Coin · +110G, +65S, +28L & Top Gov +3 STW/+5 Loy!)"
     :opt-b "Levy River Customs Duties (+120 Coin directly into Imperial Treasury)")
    (:id :ronin-vanguard
     :title "Wandering Veteran Spear-Captain Seeks Banner"
     :body "A grizzled frontier captain and his sworn halberdiers bow before the throne, offering blades hardened in a dozen border sieges."
     :opt-a "Enlist Veteran Vanguard (-95 Coin · Recruit VAL 86+ Hero & Era Infantry Squad!)"
     :opt-b "Gift Travel Rations (-20 Grain · +22 Lore & +4 Loyalty across Court)")
    (:id :lantern-fair
     :title "Imperial Lantern Fair & Artisan Guilds"
     :body "Lantern-makers, bronze-casters, and silk weavers petition to hold a seven-night Imperial Fair beneath your capital's ramparts."
     :opt-a "Sponsor Imperial Lantern Fair (-45 Coin · Capital +1 Pop, +26 Lore, +6 Court Loy!)"
     :opt-b "Collect Guild Booth Levies (+95 Coin & +40 Grain into Imperial Stores)")
    (:id :river-dike-crisis
     :title "Great River Embankment Swells"
     :body "Torrential highland snowmelt strains the valley's earthen levees; magistrates warn the downstream granaries face flooding."
     :opt-a "Reinforce Stone Dikes (-55 Stone · +85 Grain, Capital +30 Prod, Top Gov +4 STW!)"
     :opt-b "Divert into Marsh Basin (-35 Grain · +32 Lore Hydraulics & +50 Coin Timber)")
    (:id :observatory-conclave
     :title "Imperial Observatory Star-Chart Conclave"
     :body "Court astrologers from across the valleys convene to cast a grand bronze armillary sphere to chart upcoming Celestial Omens."
     :opt-a "Commission Bronze Armillary (-60 Coin · +44 Lore & Top Scholar +5 GUI / +6 Loy!)"
     :opt-b "Publish Imperial Farmer Almanac (+75 Grain & +55 Coin across commanderies)")
    (:id :royal-armory-forge
     :title "Royal Armory Master-Smith Petition"
     :body "A famed highland blade-smith offers to temper new lamellar plates and halberd heads for every standing Banner of the Throne."
     :opt-a "Fund Master-Smith Furnace (-65 Stone -40 Coin · Banners +12 Mor, Top Gen +4 VAL!)"
     :opt-b "Forge Civic Iron Plowshares (+90 Grain & +45 Stone into Imperial Stores)")
    (:id :imperial-library
     :title "Lost Imperial Library Excavation"
     :body "Canal engineers unearthed a sealed bronze-era vault packed with bamboo classics and forgotten siege engineering blueprints."
     :opt-a "Fund Royal Scriptorium (-55 Coin · +50 Lore & Top Scholar +4 GUI / +4 STW!)"
     :opt-b "Auction Bronze Plates to Guilds (+110 Coin & +30 Stone into Imperial Treasury)")
    (:id :outlaw-amnesty
     :title "Repentant Mountain Outlaw Chieftain"
     :body "A renowned highland bandit captain kneels before your frontier gate, offering his sworn saber and riders for Imperial Amnesty."
     :opt-a "Grant Imperial Amnesty (-60 Grain · Recruit VAL 85+ Chieftain & Banners +10 Mor!)"
     :opt-b "Seize Outlaw Hoard & Disband (+95 Coin, +45 Stone & +25 Grain)")
    (:id :maritime-guild
     :title "Grand Maritime Merchant Guild Charter"
     :body "River-port junk captains petition to form a chartered imperial shipping guild linking your harbors and grain depots."
     :opt-a "Charter Imperial Junk Guild (-55 Stone · +110 Coin, +45 Grain & Top Gov +4 STW!)"
     :opt-b "Levy Harbor Customs Tariff (+75 Coin & +35 Stone into Imperial Stores)")
    (:id :comet-divination
     :title "Imperial Comet Divination Altar"
     :body "Court diviners urge a midnight incense rite atop the high altar to read a pale comet streaking across the northern peaks."
     :opt-a "Hold Midnight Altar Rite (-45 Coin -35 Grain · +48 Lore & Banners +10 Morale!)"
     :opt-b "Distribute Altar Offerings to Troops (+60 Grain & +40 Coin Civic Relief)")
    (:id :royal-betrothal-envoy
     :title "Border Clan Noble Marriage Proposal"
     :body "A prestigious river-valley noble house sends jade betrothal tokens seeking dynastic kinship with your Immortal Throne."
     :opt-a "Host Silk Betrothal Banquet (-50 Coin · +40 Lore, +60 Grain & Court +6 Loyalty!)"
     :opt-b "Accept Frontier Tribute Gifts (+85 Coin & +40 Stone into Imperial Stores)")
    (:id :armada-drydock
     :title "Imperial River-Armada Drydock"
     :body "Master cedar shipwrights propose expanding the capital slipways to launch armored river war-junks and grain barges."
     :opt-a "Commission Cedar Drydocks (-65 Coin -40 Stone · Capital Port, +35 Prod & +8 Mor!)"
     :opt-b "Levy Shipwright Guild Tax (+90 Coin & +55 Grain into Imperial Treasury)")
    (:id :mountain-pass-scouts
     :title "Mountain Pass Ambush Intelligence"
     :body "Frontier rangers return from mist-shrouded defiles bearing secret maps of hidden forest trails and hill ambush hollows."
     :opt-a "Train Ambush Rangers (-45 Coin · Top Strategist gains :Ambusher & +4 GUI, +25 Lore!)"
     :opt-b "Fortify Mountain Watch-Posts (+60 Stone & +25 Prod to Capital)")
    (:id :sunken-bronze-tripod
     :title "Sunken Imperial Bronze Tripod"
     :body "Fishermen pull a carved antiquity ritual bronze tripod from the river silt — an auspicious sign of Heaven's Mandate."
     :opt-a "Dredge & Enshrine the Tripod (-70 Coin -30 Grain · +55 Lore, +8 Court Loy & Relic!)"
     :opt-b "Record the Auspicious Omen (+95 Coin & +30 Lore into Imperial Annals)")
    (:id :imperial-courier-relay
     :title "Imperial Courier Relay Post"
     :body "Royal road-wardens propose paving flagstone relay stations around the Capital to speed dispatches, caravans, and armies."
     :opt-a "Build Courier Relay Stations (-45 Coin -35 Stone · Pave Capital Roads & +8 Morale!)"
     :opt-b "Collect Frontier Road Tolls (+80 Coin & +40 Grain into Imperial Treasury)")
    (:id :autumn-moon-pavilion
     :title "Autumn Moon Poetry Pavilion"
     :body "Renowned calligraphers and court sages gather beneath the lantern-lit lakeside pavilion to compose odes to your dynasty."
     :opt-a "Host Moon-Viewing Conclave (-50 Coin · +52 Lore, +6 All Court Loy & +2 Top STW!)"
     :opt-b "Commission Court Scroll Copies (+35 Lore & +45 Coin into Imperial Stores)")
    (:id :metropolis-guild-charter
     :title "Grand Metropolis Guild Charter"
     :body "Master silk-weavers and bronze-founders petition for an imperial charter to expand your Capital's market quarters."
     :opt-a "Grant Charter (-55C -30G · Capital +1 Pop, +30 Prod & +25 Lore)"
     :opt-b "Levy Guild Customs Duties (+95 Coin & +40 Stone into Treasury)")
    (:id :wandering-sword-saint
     :title "Wandering Sword-Saint Challenge"
     :body "A silver-haired sword-saint steps before the court gate, offering to spar your foremost champion beneath the banners."
     :opt-a "Accept Sparring (-40C · Top Gen +5 VAL, +1 Duel, +6 Loy, +20L)"
     :opt-b "Copy His Fencing Treatise (+45 Lore & +8 Morale across Banners)")
    (:id :royal-siege-engineers
     :title "Royal Siege Engineer Corps"
     :body "Master subterranean sappers offer to drill your foremost Commander in breaching tunnels and reinforce your siege corps."
     :opt-a "Commission Corps (-50C · Top Gen +4 CMD, +1 Siege, +35S, +20L)"
     :opt-b "Fortify Capital Ramparts (+50 Stone & +25 Capital Production)")
    (:id :heroic-war-standard
     :title "Imperial Last-Stand War-Standard"
     :body "Veteran standard-bearers present a dragon-silk war-banner woven to rally faltering lines in desperate battle."
     :opt-a "Consecrate Standard (-45C · Top VAL +4, +14 Morale & +25 Lore)"
     :opt-b "Enshrine in Ancestral Hall (+45 Lore & +5 All Court Loyalty)")
    (:id :frontier-beacon-chain
     :title "Frontier Signal Tower Chain"
     :body "Border wardens petition to raise a stone signal watchtower overlooking your Capital approaches to foil ambushes."
     :opt-a "Erect Signal Watchtower (-45C -25S · Free Watchtower & +25L)"
     :opt-b "Drill Border Patrol Scouts (+4 Top GUI & +10 Banner Morale)")
    (:id :nemesis-challenge-letter
     :title "Rival Warlord's Challenge Letter"
     :body "An opposing general sends a crimson-inked challenge across the border, goading your foremost champion into a blood-feud."
     :opt-a "Accept Blood-Feud (Swear Nemesis · Top VAL +4, +30L, +8 Mor)"
     :opt-b "Study His Tactical Habits (+45 Lore & +4 Top Officer GUI)")
    (:id :allied-grain-convoy
     :title "Allied Relief Grain Convoy"
     :body "Border quartermasters propose chartering an imperial wagon-train to reinforce frontline depots and rally your field Banners."
     :opt-a "Charter Relief Convoy (-55C · +110G, 100% Sup, +12 Mor, +3 STW)"
     :opt-b "Tax Merchant Caravans (+75 Coin & +20 Lore)")
    (:id :imperial-harvest-jubilee
     :title "Imperial Harvest Jubilee Festival"
     :body "Provincial magistrates petition to proclaim a golden lantern harvest jubilee across your Capital and rural commanderies."
     :opt-a "Proclaim Grand Jubilee (-60C · Cap +1Pop/+25P, +6 All Loy, +35L)"
     :opt-b "Stockpile Imperial Granaries (+90 Grain & +25 Capital Prod)")
    (:id :keju-palace-exam
     :title "Imperial Keju Palace Examination"
     :body "Brilliant provincial scholars gather at the Jade Gate seeking an extraordinary Palace Examination to enter Imperial service."
     :opt-a "Convene Palace Exam (-55C · Top Laureate G84+/S82+ & +30 Lore)"
     :opt-b "Publish Classical Commentaries (+45 Lore & +5 All Court Loyalty)")
    (:id :dragon-banner-consecration
     :title "Imperial Dragon-Banner Consecration"
     :body "Veterans of your foremost Banner petition to consecrate a gilded Imperial Dragon-Standard beneath the ancestral drums."
     :opt-a "Consecrate Dragon-Standard (-50C · Banner +3 Wins, +12 Mor, +20L)"
     :opt-b "Drill Garrison Reserves (+40 Stone & +25 Capital Production)")
    (:id :red-cliffs-strategist
     :title "Red Cliffs Fire-Ship Strategist"
     :body "A river admiral submits blueprints for chained oil-junks and wind-driven fire-ships modeled on the famed Red Cliffs ambush."
     :opt-a "Commission Fire-Ship Flotilla (-50C · Cap Port, +30L, Top :river-rat/+4 GUI)"
     :opt-b "Fortify River Landings (+45 Stone & +25 Capital Production)")
    (:id :imperial-foundry-charter
     :title "Imperial Arsenal & Foundry Charter"
     :body "Master iron-founders offer to erect state blast furnaces to forge cast-bronze barrels, halberds and ashlar masonry."
     :opt-a "Expand Blast Furnaces (-55C · +85 Stone, +25 Cap Prod & +10 Banner Mor)"
     :opt-b "Tax Private Ironmongers (+85 Coin & +20 Lore)")
    (:id :steppe-remount-corral
     :title "Steppe Imperial Remount Corral"
     :body "Frontier horse-breeders bring swift Ferghana war-chargers to the palace gates, offering fresh cavalry remounts for the Banners."
     :opt-a "Purchase Ferghana Chargers (-50C · All Banners 3T Remounts, +12 Mor, +25L)"
     :opt-b "Levy Pasture Tolls (+80 Coin & +40 Grain)")
    (:id :imperial-library-scrolls
     :title "Imperial Bamboo-Slip Vault"
     :body "Archivists unearth sealed lacquer chests of pre-dynastic treatises on hydraulics, metallurgy and celestial cartography."
     :opt-a "Commission Grand Transcription (-50C · +48 Tech Prog, +25L, Top +3 GUI)"
     :opt-b "Sell Duplicate Classics (+75 Coin & +18 Lore)")
    (:id :grand-canal-sluice
     :title "Grand Canal Hydraulic Sluice Charter"
     :body "Master river engineers propose stone lock gates and dredged grain-barge channels linking your river valley commanderies."
     :opt-a "Fund Canal Sluice Gates (-50C/-25S · 4T Grand Canal Bounty, +65G, +25L)"
     :opt-b "Collect River Ferry Tolls (+80 Coin & +35 Grain)")
    (:id :shadow-censorate-net
     :title "Imperial Shadow Censorate Ledger"
     :body "Secret censors uncover a web of foreign couriers smuggling palace ciphers along the frontier post-roads."
     :opt-a "Launch Night Counter-Sweep (-45C · 4T Spy Shield +25%, Scout Rival, Top +3 GUI)"
     :opt-b "Ransom Intercepted Couriers (+85 Coin & +20 Lore)")))

(defun roll-court-dilemma (camp)
  (let ((d (d:rng-pick (camp-rng camp) *court-dilemmas*)))
    (setf (camp-dilemma camp) d)
    d))

(defun resolve-dilemma (camp choice)
  "Resolve active Imperial Court Dilemma (:A or :B), updating treasury/officers/chronicle."
  (let* ((dil (camp-dilemma camp))
         (ph (player-house camp))
         (pid (house-id ph))
         (msg nil))
    (when dil
      (ecase (getf dil :id)
        (:wandering-blade
         (if (and (eq choice :a) (>= (house-coin ph) 90))
             (let ((o (spawn-officer camp pid :age 29 :role :general)))
               (decf (house-coin ph) 90)
               (setf (officer-val o) (max 86 (officer-val o))
                     (officer-cmd o) (max 78 (officer-cmd o))
                     msg (format nil "Commissioned elite swordmaster Gen. ~a (VAL ~d)!" (officer-name o) (officer-val o))))
             (progn (incf (house-lore ph) 18)
                    (setf msg "Bestowed travel purse on the wandering swordmaster (+18 Lore)."))))
        (:bumper-harvest
         (if (eq choice :a)
             (progn (incf (house-grain ph) 140) (setf msg "Filled Imperial Granaries with the bumper harvest (+140 Grain)."))
             (progn (incf (house-coin ph) 110)
                    (dolist (o (house-officers camp pid))
                      (when (officer-city-id o) (setf (officer-loyalty o) (max 15 (- (officer-loyalty o) 4)))))
                    (setf msg "Levied surplus harvest tax (+110 Coin, -4 Governor Loyalty)."))))
        (:bronze-tablet
         (if (eq choice :a)
             (progn (incf (house-lore ph) 38) (incf (house-tech-progress ph) 38)
                    (setf msg "Translated the Bronze Tablet at Court Academy (+38 Lore)!"))
             (progn (incf (house-coin ph) 95) (incf (house-stone ph) 35)
                    (setf msg "Auctioned archaic bronze tablet to merchants (+95 Coin, +35 Stone)."))))
        (:court-banquet
         (if (and (eq choice :a) (>= (house-coin ph) 70))
             (progn (decf (house-coin ph) 70)
                    (dolist (o (house-officers camp pid))
                      (setf (officer-loyalty o) (min 100 (+ (officer-loyalty o) 10))))
                    (setf msg "Hosted Solstice Imperial Banquet! All Court Officers gained +10 Loyalty!"))
             (progn (incf (house-grain ph) 40) (incf (house-coin ph) 30)
                    (setf msg "Kept the Imperial Treasury tight (+40 Grain, +30 Coin)."))))
        (:border-envoy
         (if (eq choice :a)
             (let ((foe (find-if (lambda (h) (and (not (eql (house-id h) pid))
                                                  (eq (house-treaty-with camp pid (house-id h)) :war)))
                                 (camp-houses camp))))
               (incf (house-coin ph) 90)
               (when foe (set-treaty camp pid (house-id foe) :peace))
               (setf msg (if foe
                             (format nil "Signed secret border peace with ~a (+90 Coin)!" (house-name foe))
                             "Accepted frontier trade tribute (+90 Coin).")))
             (progn (dolist (a (house-armies camp pid))
                      (setf (army-morale a) (min 100 (+ (army-morale a) 12))))
                    (setf msg "Dismissed rival envoy with imperial pride (+12 Morale across Banners)!"))))
        (:star-omen-petition
         (if (and (eq choice :a) (>= (house-coin ph) 60))
             (let ((undisc (remove-if (lambda (td)
                                        (or (eq (d:tech-id td) :crown-of-silent-star)
                                            (member (d:tech-id td) (house-discovered-archives ph))))
                                      d:*archive-techs*)))
               (decf (house-coin ph) 60)
               (incf (house-lore ph) 28) (incf (house-tech-progress ph) 28)
               (if undisc
                   (let ((rev (d:rng-pick (camp-rng camp) undisc)))
                     (pushnew (d:tech-id rev) (house-discovered-archives ph))
                     (setf msg (format nil "Funded Observatory (+28 Lore) & revealed Lost Archive: ~a!" (d:tech-name rev))))
                   (setf msg "Funded Observatory (+28 Lore toward Active Research)!")))
             (progn (incf (house-stone ph) 45)
                    (setf msg "Diverted court masons to frontier stoneworks (+45 Stone)."))))
        (:frontier-smugglers
         (if (eq choice :a)
             (progn (incf (house-grain ph) 100) (incf (house-coin ph) 65)
                    (setf msg "Seized contraband grain barges (+100 Grain, +65 Coin)."))
             (progn
               (dolist (a (house-armies camp pid))
                 (setf (army-morale a) (min 100 (+ (army-morale a) 12))
                       (army-supply a) (min 100 (+ (army-supply a) 15))))
               (setf msg "Pardoned river smugglers into Imperial Logistics (+12 Morale & +15% Supply across Banners)!"))))
        (:steppe-horse-breeder
         (let ((ban (find-if (lambda (a) (and (eq (army-kind a) :banner) (< (length (army-squads a)) 6)))
                             (house-armies camp pid))))
           (if (and (eq choice :a) (>= (house-coin ph) 100) ban)
               (let ((ud (or (d:best-unit-for-arm :cavalry (house-techs ph)) (d:find-unit :bronze-chariot))))
                 (decf (house-coin ph) 100)
                 (setf (army-squads ban) (append (army-squads ban) (list (d:unit-id ud)))
                       msg (format nil "Outfitted ~a with ~a remount squadron (-100 Coin)!"
                                   (army-name ban) (d:unit-name ud))))
               (progn (incf (house-coin ph) 55) (incf (house-grain ph) 30)
                      (setf msg "Collected frontier grazing toll from steppe breeders (+55 Coin, +30 Grain).")))))
        (:relic-broker
         (let ((unowned (remove-if (lambda (r) (member (d:relic-id r) (house-relics ph))) d:*relics*)))
           (if (and (eq choice :a) (>= (house-coin ph) 120) unowned)
               (let ((picked (d:rng-pick (camp-rng camp) unowned)))
                 (decf (house-coin ph) 120)
                 (pushnew (d:relic-id picked) (house-relics ph))
                 (setf msg (format nil "Acquired Ancient Relic ~a into the Imperial Vault (-120 Coin)!" (d:relic-name picked))))
               (progn (incf (house-lore ph) 45) (incf (house-tech-progress ph) 45)
                      (setf msg "Copied antique inscriptions at Court Academy (+45 Lore)!")))))
        (:junior-general-petition
         (if (and (eq choice :a) (>= (house-coin ph) 50))
             (let ((o (spawn-officer camp pid :age 24 :role :general)))
               (decf (house-coin ph) 50)
               (setf (officer-val o) (max 82 (officer-val o))
                     (officer-loyalty o) 86
                     (officer-traits o) '(:shock-rider :disciplined)
                     msg (format nil "Promoted rising captain ~a (VAL ~d, Shock-Rider/Disciplined)!"
                                 (officer-name o) (officer-val o))))
             (progn
               (dolist (o (house-officers camp pid))
                 (setf (officer-loyalty o) (min 100 (+ (officer-loyalty o) 6))))
               (setf msg "Upheld Imperial Court seniority (+6 Loyalty across ALL Officers)!"))))
        (:martial-tournament
         (let ((offs (sort (copy-list (house-officers camp pid)) #'> :key #'officer-val)))
           (if (and (eq choice :a) (>= (house-coin ph) 65) offs)
               (let ((champ (first offs))
                     (rival (second offs)))
                 (decf (house-coin ph) 65)
                 (setf (officer-val champ) (min 99 (+ (officer-val champ) 5))
                       (officer-cmd champ) (min 99 (+ (officer-cmd champ) 3)))
                 (incf (officer-duels champ))
                 (maybe-evolve-officer-mastery camp champ)
                 (dolist (o offs)
                   (setf (officer-loyalty o) (min 100 (+ (officer-loyalty o) 6))))
                 (let ((oath-made (and rival (forge-sworn-oath camp (officer-id champ) (officer-id rival)))))
                   (setf msg (if oath-made
                                 (format nil "TOURNAMENT CHAMPION! ~a (+5 VAL/+3 CMD) & ~a forged a Sworn Oath in the pavilion!"
                                         (officer-name champ) (officer-name rival))
                                 (format nil "TOURNAMENT CHAMPION! ~a triumphed (+5 VAL, +3 CMD, +6 Court Loyalty)!"
                                         (officer-name champ))))))
               (progn
                 (incf (house-grain ph) 30)
                 (dolist (a (house-armies camp pid))
                   (setf (army-morale a) (min 100 (+ (army-morale a) 10))))
                 (setf msg "Held garrison field drills (+10 Banner Morale & +30 Grain).")))))
        (:court-debate
         (let ((sages (sort (copy-list (house-officers camp pid)) #'>
                            :key (lambda (o) (+ (officer-gui o) (officer-stw o))))))
           (if (and (eq choice :a) (>= (house-coin ph) 55) sages)
               (let ((sage (first sages)))
                 (decf (house-coin ph) 55)
                 (setf (officer-gui sage) (min 99 (+ (officer-gui sage) 5))
                       (officer-stw sage) (min 99 (+ (officer-stw sage) 4))
                       (officer-loyalty sage) (min 100 (+ (officer-loyalty sage) 8)))
                 (incf (house-lore ph) 42)
                 (incf (house-tech-progress ph) 42)
                 (setf msg (format nil "JADE PAVILION DEBATE! ~a (+5 GUI, +4 STW, +8 Loy) illuminated +42 Lore!"
                                   (officer-name sage))))
               (progn
                 (incf (house-coin ph) 85)
                 (incf (house-stone ph) 25)
                 (setf msg "Commissioned imperial commandery tax audits (+85 Coin, +25 Stone).")))))
        (:silk-caravan
         (if (and (eq choice :a) (>= (house-coin ph) 50))
             (let ((gov (car (sort (copy-list (house-officers camp pid)) #'> :key #'officer-stw))))
               (decf (house-coin ph) 50)
               (incf (house-grain ph) 110)
               (incf (house-stone ph) 65)
               (incf (house-lore ph) 28)
               (incf (house-tech-progress ph) 28)
               (when gov
                 (setf (officer-stw gov) (min 99 (+ (officer-stw gov) 3))
                       (officer-loyalty gov) (min 100 (+ (officer-loyalty gov) 5))))
               (setf msg (format nil "IMPERIAL SILK BAZAAR! +110G, +65S, +28L~a!"
                                 (if gov (format nil " & ~a (+3 STW, +5 Loy)" (officer-name gov)) ""))))
             (progn
               (incf (house-coin ph) 120)
               (setf msg "Levied Silk Caravan river customs duties (+120 Coin into Treasury)."))))
        (:ronin-vanguard
         (if (and (eq choice :a) (>= (house-coin ph) 95))
             (let ((o (spawn-officer camp pid :age 34 :role :general))
                   (ban (find-if (lambda (a) (and (eq (army-kind a) :banner) (< (length (army-squads a)) 6)))
                                 (house-armies camp pid))))
               (decf (house-coin ph) 95)
               (setf (officer-val o) (max 86 (officer-val o))
                     (officer-cmd o) (max 80 (officer-cmd o))
                     (officer-loyalty o) 86
                     (officer-wins o) 2
                     (officer-traits o) '(:vanguard-hero :disciplined))
               (let ((added nil))
                 (when ban
                   (let ((ud (or (d:best-unit-for-arm :infantry (house-techs ph)) (d:find-unit :bronze-spear))))
                     (setf (army-squads ban) (append (army-squads ban) (list (d:unit-id ud)))
                           added (d:unit-name ud))))
                 (setf msg (format nil "VETERAN VANGUARD! Enlisted ~a (VAL ~d)~a!"
                                   (officer-name o) (officer-val o)
                                   (if added (format nil " & ~a into ~a" added (army-name ban)) "")))))
             (progn
               (setf (house-grain ph) (max 0 (- (house-grain ph) 20)))
               (incf (house-lore ph) 22)
               (incf (house-tech-progress ph) 22)
               (dolist (o (house-officers camp pid))
                 (setf (officer-loyalty o) (min 100 (+ (officer-loyalty o) 4))))
               (setf msg "Honored wandering veterans with travel rations (+22 Lore, +4 Court Loyalty)."))))
        (:lantern-fair
         (let ((cap (first (house-cities camp pid))))
           (if (and (eq choice :a) (>= (house-coin ph) 45))
               (progn
                 (decf (house-coin ph) 45)
                 (incf (house-lore ph) 26)
                 (incf (house-tech-progress ph) 26)
                 (when cap
                   (if (< (city-pop cap) 12)
                       (incf (city-pop cap))
                       (incf (city-prod-bank cap) 30)))
                 (dolist (o (house-officers camp pid))
                   (setf (officer-loyalty o) (min 100 (+ (officer-loyalty o) 6))))
                 (dolist (a (house-armies camp pid))
                   (setf (army-morale a) (min 100 (+ (army-morale a) 10))))
                 (setf msg (format nil "LANTERN FAIR! Sky-lanterns illuminated ~a (+1 Pop, +26 Lore, +6 Court Loyalty)!"
                                   (if cap (city-name cap) "the capital"))))
               (progn
                 (incf (house-coin ph) 95)
                 (incf (house-grain ph) 40)
                 (setf msg "Collected Lantern Fair guild booth levies (+95 Coin, +40 Grain).")))))
        (:river-dike-crisis
         (let* ((cap (first (house-cities camp pid)))
                (top-g (car (sort (copy-list (house-officers camp pid)) #'> :key #'officer-stw))))
           (if (and (eq choice :a) (>= (house-stone ph) 55))
               (progn
                 (decf (house-stone ph) 55)
                 (incf (house-grain ph) 85)
                 (when cap (incf (city-prod-bank cap) 30))
                 (when top-g
                   (setf (officer-stw top-g) (min 99 (+ (officer-stw top-g) 4))
                         (officer-loyalty top-g) (min 100 (+ (officer-loyalty top-g) 6))))
                 (setf msg (format nil "STONE DIKES HELD! Protected valley granaries (+85G, +30 Prod~a)!"
                                   (if top-g (format nil ", ~a +4 STW" (officer-name top-g)) ""))))
               (progn
                 (setf (house-grain ph) (max 0 (- (house-grain ph) 35)))
                 (incf (house-lore ph) 32)
                 (incf (house-tech-progress ph) 32)
                 (incf (house-coin ph) 50)
                 (setf msg "Diverted floodwaters into marsh channels (-35G, +32 Lore Hydraulics, +50 Coin).")))))
        (:observatory-conclave
         (let ((top-s (car (sort (copy-list (house-officers camp pid)) #'> :key #'officer-gui))))
           (if (and (eq choice :a) (>= (house-coin ph) 60))
               (progn
                 (decf (house-coin ph) 60)
                 (incf (house-lore ph) 44)
                 (incf (house-tech-progress ph) 44)
                 (when top-s
                   (setf (officer-gui top-s) (min 99 (+ (officer-gui top-s) 5))
                         (officer-loyalty top-s) (min 100 (+ (officer-loyalty top-s) 6))))
                 (setf msg (format nil "BRONZE ARMILLARY CAST! Imperial Observatory charted the heavens (+44 Lore~a)!"
                                   (if top-s (format nil ", ~a +5 GUI" (officer-name top-s)) ""))))
               (progn
                 (incf (house-grain ph) 75)
                 (incf (house-coin ph) 55)
                 (setf msg "Published the Imperial Farmer Almanac across valley markets (+75 Grain, +55 Coin).")))))
        (:royal-armory-forge
         (let* ((cap (first (house-cities camp pid)))
                (top-v (car (sort (copy-list (house-officers camp pid)) #'> :key #'officer-val))))
           (if (and (eq choice :a) (>= (house-stone ph) 65) (>= (house-coin ph) 40))
               (progn
                 (decf (house-stone ph) 65)
                 (decf (house-coin ph) 40)
                 (when cap (incf (city-prod-bank cap) 25))
                 (dolist (a (house-armies camp pid))
                   (when (eq (army-kind a) :banner)
                     (setf (army-morale a) (min 100 (+ (army-morale a) 12)))))
                 (when top-v
                   (setf (officer-val top-v) (min 99 (+ (officer-val top-v) 4))
                         (officer-loyalty top-v) (min 100 (+ (officer-loyalty top-v) 5))))
                 (setf msg (format nil "ROYAL ARMORY TEMPERED! Banners gained +12 Morale & +25 Capital Prod~a!"
                                   (if top-v (format nil " (~a +4 VAL)" (officer-name top-v)) ""))))
               (progn
                 (incf (house-grain ph) 90)
                 (incf (house-stone ph) 45)
                 (setf msg "Master-smiths forged iron plowshares for valley farmers (+90 Grain, +45 Stone).")))))
        (:imperial-library
         (let ((top-s (car (sort (copy-list (house-officers camp pid)) #'> :key #'officer-gui))))
           (if (and (eq choice :a) (>= (house-coin ph) 55))
               (progn
                 (decf (house-coin ph) 55)
                 (incf (house-lore ph) 50)
                 (incf (house-tech-progress ph) 50)
                 (when top-s
                   (setf (officer-gui top-s) (min 99 (+ (officer-gui top-s) 4))
                         (officer-stw top-s) (min 99 (+ (officer-stw top-s) 4))
                         (officer-loyalty top-s) (min 100 (+ (officer-loyalty top-s) 5))))
                 (setf msg (format nil "LOST LIBRARY DECIPHERED! Royal Scriptorium gained +50 Lore~a!"
                                   (if top-s (format nil " (~a +4 GUI/+4 STW)" (officer-name top-s)) ""))))
               (progn
                 (incf (house-coin ph) 110)
                 (incf (house-stone ph) 30)
                 (setf msg "Auctioned excavated bronze plates to merchant guilds (+110 Coin, +30 Stone).")))))
        (:outlaw-amnesty
         (if (and (eq choice :a) (>= (house-grain ph) 60))
             (let* ((rng (camp-rng camp))
                    (chief (make-officer :id (fresh-id camp)
                                         :name (format nil "~a ~a"
                                                       (d:rng-pick rng #("Yan" "Zang" "Liao" "Guan" "Ma" "Zhang"))
                                                       (d:rng-pick rng #("Ba" "Hua" "Kui" "Xiong" "Tie" "Fei")))
                                         :house-id pid
                                         :age (+ 27 (d:rng-range rng 0 9)) :max-age (+ 62 (d:rng-range rng 0 10))
                                         :cmd (+ 76 (d:rng-range rng 0 10))
                                         :val (+ 85 (d:rng-range rng 0 8))
                                         :gui (+ 54 (d:rng-range rng 0 14))
                                         :stw (+ 52 (d:rng-range rng 0 14))
                                         :loyalty 84 :ambition 48
                                         :traits (list :shock-rider :iron-wall)
                                         :bust-seed (d:rng-range rng 1 99999))))
               (decf (house-grain ph) 60)
               (push chief (camp-officers camp))
               (dolist (a (house-armies camp pid))
                 (when (eq (army-kind a) :banner)
                   (setf (army-morale a) (min 100 (+ (army-morale a) 10)))))
               (setf msg (format nil "IMPERIAL AMNESTY! Outlaw Chieftain ~a (VAL ~d) swore fealty & Banners gained +10 Morale!"
                                 (officer-name chief) (officer-val chief))))
             (progn
               (incf (house-coin ph) 95)
               (incf (house-stone ph) 45)
               (incf (house-grain ph) 25)
               (setf msg "Disbanded the highland warband and seized their hoard (+95 Coin, +45 Stone, +25 Grain)."))))
        (:maritime-guild
         (let ((top-g (car (sort (copy-list (house-officers camp pid)) #'> :key #'officer-stw))))
           (if (and (eq choice :a) (>= (house-stone ph) 55))
               (progn
                 (decf (house-stone ph) 55)
                 (incf (house-coin ph) 110)
                 (incf (house-grain ph) 45)
                 (when top-g
                   (setf (officer-stw top-g) (min 99 (+ (officer-stw top-g) 4))
                         (officer-loyalty top-g) (min 100 (+ (officer-loyalty top-g) 5))))
                 (setf msg (format nil "MARITIME GUILD CHARTERED! River junks enriched the realm (+110 Coin, +45 Grain~a)!"
                                   (if top-g (format nil ", ~a +4 STW" (officer-name top-g)) ""))))
               (progn
                 (incf (house-coin ph) 75)
                 (incf (house-stone ph) 35)
                 (setf msg "Levied imperial harbor customs tariffs across river ports (+75 Coin, +35 Stone).")))))
        (:comet-divination
         (let ((top-s (car (sort (copy-list (house-officers camp pid)) #'> :key #'officer-gui))))
           (if (and (eq choice :a) (>= (house-coin ph) 45) (>= (house-grain ph) 35))
               (progn
                 (decf (house-coin ph) 45)
                 (decf (house-grain ph) 35)
                 (incf (house-lore ph) 48)
                 (incf (house-tech-progress ph) 48)
                 (dolist (a (house-armies camp pid))
                   (when (eq (army-kind a) :banner)
                     (setf (army-morale a) (min 100 (+ (army-morale a) 10)))))
                 (when top-s
                   (setf (officer-gui top-s) (min 99 (+ (officer-gui top-s) 3))))
                 (setf msg (format nil "COMET DIVINATION COMPLETE! High Altar rite unlocked +48 Lore & Banners +10 Morale~a!"
                                   (if top-s (format nil " (~a +3 GUI)" (officer-name top-s)) ""))))
               (progn
                 (incf (house-grain ph) 60)
                 (incf (house-coin ph) 40)
                 (setf msg "Distributed high altar offerings to frontier garrisons (+60 Grain, +40 Coin).")))))
        (:royal-betrothal-envoy
         (if (and (eq choice :a) (>= (house-coin ph) 50))
             (progn
               (decf (house-coin ph) 50)
               (incf (house-lore ph) 40)
               (incf (house-tech-progress ph) 40)
               (incf (house-grain ph) 60)
               (dolist (o (house-officers camp pid))
                 (setf (officer-loyalty o) (min 100 (+ (officer-loyalty o) 6))))
               (setf msg "NOBLE BETROTHAL BANQUET! Kinship ties enriched the realm (+40 Lore, +60 Grain & +6 Court Loyalty)!"))
             (progn
               (incf (house-coin ph) 85)
               (incf (house-stone ph) 40)
               (setf msg "Accepted noble frontier tribute into Imperial Stores (+85 Coin, +40 Stone)."))))
        (:armada-drydock
         (if (and (eq choice :a) (>= (house-coin ph) 65) (>= (house-stone ph) 40))
             (progn
               (decf (house-coin ph) 65)
               (decf (house-stone ph) 40)
               (let ((pcs (house-cities camp pid)))
                 (when (first pcs) (setf (city-port-p (first pcs)) t))
                 (dolist (c pcs) (incf (city-prod-bank c) 35)))
               (dolist (a (house-armies camp pid))
                 (when (eq (army-kind a) :banner)
                   (setf (army-morale a) (min 100 (+ (army-morale a) 8)))))
               (setf msg "ARMADA DRYDOCK LAUNCHED! Capital gained Imperial Port, all cities +35 Prod & Banners +8 Morale!"))
             (progn
               (incf (house-coin ph) 90)
               (incf (house-grain ph) 55)
               (setf msg "Levied river shipwright guild tax (+90 Coin, +55 Grain into Imperial Treasury)."))))
        (:mountain-pass-scouts
         (if (and (eq choice :a) (>= (house-coin ph) 45))
             (let* ((offs (house-officers camp pid))
                    (top (car (sort (copy-list offs) #'> :key #'officer-gui))))
               (decf (house-coin ph) 45)
               (incf (house-lore ph) 25)
               (when top
                 (setf (officer-gui top) (min 99 (+ (officer-gui top) 4)))
                 (pushnew :ambusher (officer-traits top)))
               (dolist (a (house-armies camp pid))
                 (when (eq (army-kind a) :banner)
                   (setf (army-morale a) (min 100 (+ (army-morale a) 8)))))
               (setf msg (format nil "AMBUSH RANGERS TRAINED! ~a mastered :Ambusher (+4 GUI), +25 Lore & +8 Morale!"
                                 (if top (officer-name top) "Your vanguard"))))
             (progn
               (incf (house-stone ph) 60)
               (let ((cap (first (house-cities camp pid))))
                 (when cap (incf (city-prod-bank cap) 25)))
               (setf msg "Fortified frontier mountain watch-posts (+60 Stone, +25 Capital Prod)."))))
        (:sunken-bronze-tripod
         (if (and (eq choice :a) (>= (house-coin ph) 70) (>= (house-grain ph) 30))
             (let* ((avail (remove-if (lambda (r) (member (d:relic-id r) (house-relics ph))) d:*relics*))
                    (rel (first avail)))
               (decf (house-coin ph) 70)
               (decf (house-grain ph) 30)
               (incf (house-lore ph) 55)
               (dolist (o (house-officers camp pid))
                 (setf (officer-loyalty o) (min 100 (+ (officer-loyalty o) 8))))
               (if rel
                   (progn
                     (pushnew (d:relic-id rel) (house-relics ph))
                     (setf msg (format nil "IMPERIAL TRIPOD ENSHRINED! +55 Lore, +8 Court Loy & recovered ~a!" (d:relic-name rel))))
                   (progn
                     (incf (house-coin ph) 120)
                     (setf msg "IMPERIAL TRIPOD ENSHRINED! +55 Lore, +8 Court Loy & +120 Coin noble tribute!"))))
             (progn
               (incf (house-coin ph) 95)
               (incf (house-lore ph) 30)
               (setf msg "Recorded the auspicious bronze tripod omen (+95 Coin, +30 Lore into Imperial Annals)."))))
        (:imperial-courier-relay
         (if (and (eq choice :a) (>= (house-coin ph) 45) (>= (house-stone ph) 35))
             (let* ((cap (car (last (house-cities camp pid))))
                    (paved 0))
               (decf (house-coin ph) 45)
               (decf (house-stone ph) 35)
               (when cap
                 (w:do-hex-ring-within (hx (camp-map camp) (city-q cap) (city-r cap) 1)
                   (when (and (not (member (w:hex-terrain hx) '(:sea :mountain :river)))
                              (not (w:hex-road-p hx)))
                     (setf (w:hex-road-p hx) t)
                     (incf paved))))
               (dolist (a (house-armies camp pid))
                 (when (eq (army-kind a) :banner)
                   (setf (army-morale a) (min 100 (+ (army-morale a) 8)))))
               (setf msg (format nil "COURIER RELAY BUILT! Paved ~d flagstone highway hexes around Capital & Banners +8 Morale!" paved)))
             (progn
               (incf (house-coin ph) 80)
               (incf (house-grain ph) 40)
               (setf msg "Collected imperial highway patrol tolls (+80 Coin, +40 Grain into Treasury)."))))
        (:autumn-moon-pavilion
         (if (and (eq choice :a) (>= (house-coin ph) 50))
             (let* ((offs (house-officers camp pid))
                    (top (car (sort (copy-list offs) #'> :key #'officer-stw))))
               (decf (house-coin ph) 50)
               (incf (house-lore ph) 52)
               (dolist (o offs)
                 (setf (officer-loyalty o) (min 100 (+ (officer-loyalty o) 6))))
               (when top (setf (officer-stw top) (min 99 (+ (officer-stw top) 2))))
               (setf msg (format nil "MOON PAVILION CONCLAVE! +52 Lore, +6 All Court Loy & ~a +2 STW!"
                                 (if top (officer-name top) "Chief Minister"))))
             (progn
               (incf (house-lore ph) 35)
               (incf (house-coin ph) 45)
               (setf msg "Archived lakeside pavilion verse scrolls (+35 Lore, +45 Coin)."))))
        (:metropolis-guild-charter
         (let ((cap (first (house-cities camp pid))))
           (if (and (eq choice :a) (>= (house-coin ph) 55) (>= (house-grain ph) 30))
               (progn
                 (decf (house-coin ph) 55)
                 (decf (house-grain ph) 30)
                 (incf (house-lore ph) 25)
                 (when cap
                   (when (< (city-pop cap) 12) (incf (city-pop cap)))
                   (incf (city-prod-bank cap) 30)
                   (when (and (>= (city-pop cap) 9) (city-governor-id cap))
                     (maybe-evolve-officer-mastery camp (find-officer camp (city-governor-id cap)) :metropolis)))
                 (setf msg (format nil "METROPOLIS CHARTER! ~a surges (+1 Pop, +30 Prod, +25 Lore)!"
                                   (if cap (city-name cap) "Capital"))))
               (progn
                 (incf (house-coin ph) 95)
                 (incf (house-stone ph) 40)
                 (setf msg "Collected guild customs duties (+95 Coin, +40 Stone into Treasury).")))))
        (:wandering-sword-saint
         (let* ((offs (house-officers camp pid))
                (top (car (sort (copy-list offs) #'> :key #'officer-val))))
           (if (and (eq choice :a) (>= (house-coin ph) 40) top)
               (progn
                 (decf (house-coin ph) 40)
                 (incf (house-lore ph) 20)
                 (setf (officer-val top) (min 99 (+ (officer-val top) 5))
                       (officer-loyalty top) (min 100 (+ (officer-loyalty top) 6)))
                 (incf (officer-duels top))
                 (maybe-evolve-officer-mastery camp top)
                 (setf msg (format nil "SWORD-SAINT SPARRING! ~a gains +5 VAL, +1 Duel, +6 Loy & +20 Lore!"
                                   (officer-name top))))
               (progn
                 (incf (house-lore ph) 45)
                 (dolist (a (house-armies camp pid))
                   (when (eq (army-kind a) :banner)
                     (setf (army-morale a) (min 100 (+ (army-morale a) 8)))))
                 (setf msg "Copied Sword-Saint manual into Armory (+45 Lore, +8 Banner Morale).")))) )
        (:royal-siege-engineers
         (let* ((offs (house-officers camp pid))
                (top (car (sort (copy-list offs) #'> :key #'officer-cmd)))
                (cap (first (house-cities camp pid))))
           (if (and (eq choice :a) (>= (house-coin ph) 50) top)
               (progn
                 (decf (house-coin ph) 50)
                 (incf (house-stone ph) 35)
                 (incf (house-lore ph) 20)
                 (setf (officer-cmd top) (min 99 (+ (officer-cmd top) 4)))
                 (incf (officer-sieges top))
                 (maybe-evolve-officer-mastery camp top)
                 (setf msg (format nil "SIEGE ENGINEER CORPS! ~a gains +4 CMD, +1 Siege, +35 Stone & +20 Lore!"
                                   (officer-name top))))
               (progn
                 (incf (house-stone ph) 50)
                 (when cap (incf (city-prod-bank cap) 25))
                 (setf msg "Fortified Capital ramparts with reserve timber & masonry (+50 Stone, +25 Prod).")))))
        (:heroic-war-standard
         (let* ((offs (house-officers camp pid))
                (top (car (sort (copy-list offs) #'> :key #'officer-val))))
           (if (and (eq choice :a) (>= (house-coin ph) 45) top)
               (progn
                 (decf (house-coin ph) 45)
                 (incf (house-lore ph) 25)
                 (setf (officer-val top) (min 99 (+ (officer-val top) 4)))
                 (dolist (a (house-armies camp pid))
                   (when (eq (army-kind a) :banner)
                     (setf (army-morale a) (min 100 (+ (army-morale a) 14)))))
                 (setf msg (format nil "DRAGON WAR-STANDARD! ~a gains +4 VAL, +14 Banner Morale & +25 Lore!"
                                   (officer-name top))))
               (progn
                 (incf (house-lore ph) 45)
                 (dolist (o offs)
                   (setf (officer-loyalty o) (min 100 (+ (officer-loyalty o) 5))))
                 (setf msg "Enshrined war-standard in Ancestral Hall (+45 Lore, +5 All Court Loyalty).")))) )
        (:frontier-beacon-chain
         (let* ((cap (first (house-cities camp pid)))
                (wt-hx (and cap (pick-tile-for-build camp cap :watchtower))))
           (if (and (eq choice :a) (>= (house-coin ph) 45) (>= (house-stone ph) 25) cap wt-hx)
               (progn
                 (decf (house-coin ph) 45)
                 (decf (house-stone ph) 25)
                 (incf (house-lore ph) 25)
                 (setf (w:hex-improvement wt-hx) :watchtower
                       (w:hex-owner wt-hx) pid)
                 (reveal-around camp pid (w:hex-q wt-hx) (w:hex-r wt-hx) 5)
                 (let ((gov (and (city-governor-id cap) (find-officer camp (city-governor-id cap)))))
                   (when gov (setf (officer-loyalty gov) (min 100 (+ (officer-loyalty gov) 4)))))
                 (setf msg (format nil "BEACON TOWER RAISED! Watchtower at (~d,~d) guards ~a (+8% Def ATK & +25 Lore)!"
                                   (w:hex-q wt-hx) (w:hex-r wt-hx) (city-name cap))))
               (let ((top-g (car (sort (copy-list (house-officers camp pid)) #'> :key #'officer-gui))))
                 (when top-g (setf (officer-gui top-g) (min 99 (+ (officer-gui top-g) 4))))
                 (dolist (a (house-armies camp pid))
                   (when (eq (army-kind a) :banner)
                     (setf (army-morale a) (min 100 (+ (army-morale a) 10)))))
                 (setf msg "Drilled border patrol scouts (+4 Top GUI & +10 Banner Morale).")))))
        (:nemesis-challenge-letter
         (let* ((offs (house-officers camp pid))
                (top-v (car (sort (copy-list offs) #'> :key #'officer-val)))
                (r-offs (remove-if (lambda (o) (or (eql (officer-house-id o) pid) (officer-captive-by o)))
                                   (camp-officers camp)))
                (foe-v (car (sort (copy-list r-offs) #'> :key #'officer-val))))
           (if (and (eq choice :a) top-v foe-v)
               (progn
                 (forge-officer-rivalry camp (officer-id top-v) (officer-id foe-v))
                 (setf (officer-val top-v) (min 99 (+ (officer-val top-v) 4)))
                 (incf (house-lore ph) 30)
                 (dolist (a (house-armies camp pid))
                   (when (eq (army-kind a) :banner)
                     (setf (army-morale a) (min 100 (+ (army-morale a) 8)))))
                 (setf msg (format nil "BLOOD-FEUD SWORN! ~a accepted ~a's challenge (+4 VAL, +30 Lore, +8 Morale)!"
                                   (officer-name top-v) (officer-name foe-v))))
               (let ((top-g (car (sort (copy-list offs) #'> :key #'officer-gui))))
                 (incf (house-lore ph) 45)
                 (when top-g (setf (officer-gui top-g) (min 99 (+ (officer-gui top-g) 4))))
                 (setf msg "Studied the enemy general's tactical treatise (+45 Lore & +4 Top GUI).")))))
        (:allied-grain-convoy
         (if (and (eq choice :a) (>= (house-coin ph) 55))
             (let ((top-s (car (sort (copy-list (house-officers camp pid)) #'> :key #'officer-stw))))
               (decf (house-coin ph) 55)
               (incf (house-grain ph) 110)
               (when top-s (setf (officer-stw top-s) (min 99 (+ (officer-stw top-s) 3))))
               (dolist (a (house-armies camp pid))
                 (when (eq (army-kind a) :banner)
                   (setf (army-supply a) 100
                         (army-morale a) (min 100 (+ (army-morale a) 12)))))
               (setf msg "RELIEF CONVOY ARRIVED! (-55C -> +110 Grain, 100% Banner Supply, +12 Morale & +3 Top STW)!"))
             (progn
               (incf (house-coin ph) 75)
               (incf (house-lore ph) 20)
               (setf msg "Taxed border merchant caravans (+75 Coin & +20 Lore)."))))
        (:imperial-harvest-jubilee
         (let ((cap (first (house-cities camp pid)))
               (offs (house-officers camp pid)))
           (if (and (eq choice :a) (>= (house-coin ph) 60) cap)
               (progn
                 (decf (house-coin ph) 60)
                 (incf (house-lore ph) 35)
                 (if (< (city-pop cap) 9)
                     (incf (city-pop cap))
                     (incf (city-prod-bank cap) 30))
                 (incf (city-prod-bank cap) 25)
                 (dolist (o offs)
                   (setf (officer-loyalty o) (min 100 (+ (officer-loyalty o) 6))))
                 (setf msg (format nil "HARVEST JUBILEE! ~a celebrated (-60C -> +1 Pop/+25P, +6 All Court Loyalty & +35 Lore)!"
                                   (city-name cap))))
               (progn
                 (incf (house-grain ph) 90)
                 (when cap (incf (city-prod-bank cap) 25))
                 (setf msg "Stockpiled the Imperial Granaries (+90 Grain & +25 Capital Production).")))))
        (:keju-palace-exam
         (if (and (eq choice :a) (>= (house-coin ph) 55))
             (let ((o (spawn-officer camp pid :role :astrologer)))
               (decf (house-coin ph) 55)
               (incf (house-lore ph) 30)
               (setf (officer-gui o) (min 96 (max 84 (+ (officer-gui o) 14)))
                     (officer-stw o) (min 95 (max 82 (+ (officer-stw o) 12)))
                     (officer-loyalty o) (max 90 (officer-loyalty o)))
               (unless (member :omen-reader (officer-traits o))
                 (push :omen-reader (officer-traits o)))
               (setf msg (format nil "KEJU TOP LAUREATE! ~a (G~d S~d · Loy ~d) entered court & +30 Lore (-55C)!"
                                 (officer-name o) (officer-gui o) (officer-stw o) (officer-loyalty o))))
             (let ((offs (house-officers camp pid)))
               (incf (house-lore ph) 45)
               (dolist (o offs)
                 (setf (officer-loyalty o) (min 100 (+ (officer-loyalty o) 5))))
               (setf msg "Published classical commentaries across the academies (+45 Lore & +5 All Court Loyalty)."))))
        (:dragon-banner-consecration
         (let* ((banners (remove-if-not (lambda (a) (eq (army-kind a) :banner)) (house-armies camp pid)))
                (top-b (car (sort (copy-list banners) #'> :key #'army-wins)))
                (cap (first (house-cities camp pid))))
           (if (and (eq choice :a) (>= (house-coin ph) 50) top-b)
               (progn
                 (decf (house-coin ph) 50)
                 (incf (house-lore ph) 20)
                 (incf (army-wins top-b) 3)
                 (setf (army-morale top-b) (min 100 (+ (army-morale top-b) 12)))
                 (setf msg (format nil "DRAGON-BANNER CONSECRATED! ~a elevated to ~d Battle Honors (Tier ~d) & +12 Morale (-50C)!"
                                   (army-name top-b) (army-wins top-b) (army-guard-tier top-b))))
               (progn
                 (incf (house-stone ph) 40)
                 (when cap (incf (city-prod-bank cap) 25))
                 (setf msg "Drilled capital garrison reserves (+40 Stone & +25 Capital Production).")))))
        (:red-cliffs-strategist
         (let* ((cap (first (house-cities camp pid)))
                (offs (house-officers camp pid))
                (top (car (sort (copy-list offs) #'> :key #'officer-gui))))
           (if (and (eq choice :a) (>= (house-coin ph) 50))
               (progn
                 (decf (house-coin ph) 50)
                 (incf (house-lore ph) 30)
                 (when cap (setf (city-port-p cap) t))
                 (when top
                   (setf (officer-gui top) (min 98 (+ (officer-gui top) 4)))
                   (unless (member :river-rat (officer-traits top))
                     (push :river-rat (officer-traits top))))
                 (setf msg (format nil "RED CLIFFS DOCTRINE! ~a outfitted Fire-Ship docks (+30L & ~a :river-rat/+4 GUI) (-50C)!"
                                   (if cap (city-name cap) "Capital") (if top (officer-name top) "Admiral"))))
               (progn
                 (incf (house-stone ph) 45)
                 (when cap (incf (city-prod-bank cap) 25))
                 (setf msg "Fortified capital river landings (+45 Stone & +25 Capital Production).")))))
        (:imperial-foundry-charter
         (let ((cap (first (house-cities camp pid))))
           (if (and (eq choice :a) (>= (house-coin ph) 55))
               (progn
                 (decf (house-coin ph) 55)
                 (incf (house-stone ph) 85)
                 (when cap (incf (city-prod-bank cap) 25))
                 (dolist (a (house-armies camp pid))
                   (when (eq (army-kind a) :banner)
                     (setf (army-morale a) (min 100 (+ (army-morale a) 10)))))
                 (setf msg "IMPERIAL BLAST FURNACES! (-55C -> +85 Stone, +25 Capital Prod & +10 All Banner Morale)!"))
               (progn
                 (incf (house-coin ph) 85)
                 (incf (house-lore ph) 20)
                 (setf msg "Taxed private ironmonger guilds (+85 Coin & +20 Lore).")))))
        (:steppe-remount-corral
         (let* ((offs (house-officers camp pid))
                (top (car (sort (copy-list offs) #'> :key #'officer-val))))
           (if (and (eq choice :a) (>= (house-coin ph) 50))
               (progn
                 (decf (house-coin ph) 50)
                 (incf (house-lore ph) 25)
                 (dolist (a (house-armies camp pid))
                   (when (eq (army-kind a) :banner)
                     (setf (army-remount-turns a) (max 3 (army-remount-turns a))
                           (army-morale a) (min 100 (+ (army-morale a) 12)))))
                 (when top (setf (officer-cmd top) (min 99 (+ (officer-cmd top) 3))))
                 (setf msg (format nil "FERGHANA REMOUNTS! (-50C -> All Banners 3T Remounts, +12 Mor, +25L & ~a +3 CMD)!"
                                   (if top (officer-name top) "Marshal"))))
               (progn
                 (incf (house-coin ph) 80)
                 (incf (house-grain ph) 40)
                 (setf msg "Levied frontier pasture tolls (+80 Coin & +40 Grain).")))))
        (:imperial-library-scrolls
         (let* ((offs (house-officers camp pid))
                (top (car (sort (copy-list offs) #'> :key #'officer-gui))))
           (if (and (eq choice :a) (>= (house-coin ph) 50))
               (progn
                 (decf (house-coin ph) 50)
                 (incf (house-lore ph) 25)
                 (when top (setf (officer-gui top) (min 99 (+ (officer-gui top) 3))))
                 (unless (house-active-tech ph)
                   (let ((nxt (find-if (lambda (nt)
                                         (and (not (house-has-tech-p ph (d:tech-id nt)))
                                              (every (lambda (pr) (house-has-tech-p ph pr)) (d:tech-prereqs nt))))
                                       d:*canon-techs*)))
                     (when nxt (setf (house-active-tech ph) (d:tech-id nxt)))))
                 (let* ((tid (house-active-tech ph))
                        (td (and tid (d:find-tech tid)))
                        (done-name nil))
                   (when td
                     (incf (house-tech-progress ph) 48)
                     (when (>= (house-tech-progress ph) (d:tech-cost td))
                       (decf (house-tech-progress ph) (d:tech-cost td))
                       (setf done-name (d:tech-name td))
                       (pushnew tid (house-techs ph))
                       (let ((nxt (find-if (lambda (nt)
                                             (and (not (house-has-tech-p ph (d:tech-id nt)))
                                                  (every (lambda (pr) (house-has-tech-p ph pr)) (d:tech-prereqs nt))))
                                           d:*canon-techs*)))
                         (setf (house-active-tech ph) (and nxt (d:tech-id nxt))))))
                   (setf msg (if done-name
                                 (format nil "BAMBOO-SLIP BREAKTHROUGH! Completed ~a (+25L & ~a +3 GUI) (-50C)!"
                                         done-name (if top (officer-name top) "Scholar"))
                                 (format nil "GRAND TRANSCRIPTION! +48 Tech Prog, +25L & ~a +3 GUI (-50C)!"
                                         (if top (officer-name top) "Scholar"))))))
               (progn
                 (incf (house-coin ph) 75)
                 (incf (house-lore ph) 18)
                 (setf msg "Sold duplicate archival classics to noble houses (+75 Coin & +18 Lore).")))))
        (:grand-canal-sluice
         (if (and (eq choice :a) (>= (house-coin ph) 50) (>= (house-stone ph) 25))
             (progn
               (decf (house-coin ph) 50)
               (decf (house-stone ph) 25)
               (incf (house-grain ph) 65)
               (incf (house-lore ph) 25)
               (setf (camp-canal-turns camp) (max 4 (camp-canal-turns camp)))
               (let ((cap (first (house-cities camp pid))))
                 (when cap (incf (city-prod-bank cap) 20)))
               (setf msg "GRAND CANAL SLUICES OPENED! 4T +15% Grain/+1 Supply, +65G, +25L & +20 Cap Prod (-50C/-25S)!"))
             (progn
               (incf (house-coin ph) 80)
               (incf (house-grain ph) 35)
               (setf msg "Collected seasonal river ferry tolls (+80 Coin & +35 Grain)."))))
        (:shadow-censorate-net
         (let* ((offs (remove-if #'officer-captive-by (house-officers camp pid)))
                (top (car (sort (copy-list offs) #'> :key #'officer-gui))))
           (if (and (eq choice :a) (>= (house-coin ph) 45))
               (progn
                 (decf (house-coin ph) 45)
                 (incf (house-lore ph) 22)
                 (setf (camp-sweep-turns camp) (max 4 (camp-sweep-turns camp)))
                 (when top
                   (setf (officer-gui top) (min 99 (+ (officer-gui top) 3))
                         (officer-loyalty top) (min 100 (+ (officer-loyalty top) 6))))
                 (let ((rc (find-if (lambda (c) (/= (city-house-id c) pid)) (camp-cities camp))))
                   (when rc (reveal-around camp pid (city-q rc) (city-r rc) 5))
                   (setf msg (format nil "SHADOW CENSORATE NET! 4T +25% Spy Shield~a, +22L & ~a +3 GUI (-45C)!"
                                     (if rc (format nil " · ~a scouted" (city-name rc)) "")
                                     (if top (officer-name top) "Censor")))))
               (progn
                 (incf (house-coin ph) 85)
                 (incf (house-lore ph) 20)
                 (setf msg "Ransomed intercepted foreign couriers (+85 Coin & +20 Lore).")))))
        (:rival-ransom-offer
         (let* ((rid (getf dil :rival-id))
                (rh (and rid (find-house camp rid)))
                (oid (getf dil :officer-id))
                (cap (and oid (find-officer camp oid))))
           (if (and (eq choice :a) rh cap (eql (officer-captive-by cap) pid))
               (let ((was-war (eq (house-treaty-with camp pid rid) :war)))
                 (setf (officer-captive-by cap) nil)
                 (incf (house-coin ph) 220)
                 (if was-war
                     (set-treaty camp pid rid :peace)
                     (incf (house-lore ph) 45))
                 (setf msg (if was-war
                               (format nil "RANSOM SIGNED! Freed ~a to ~a for +220 Coin & a Peace Truce!"
                                       (officer-name cap) (house-name rh))
                               (format nil "RANSOM SIGNED! Freed ~a to ~a for +220 Coin & +45 Lore goodwill!"
                                       (officer-name cap) (house-name rh)))))
               (progn
                 (incf (house-lore ph) 15)
                 (setf msg (format nil "Declined ~a's ransom envoy; ~a remains in your Imperial Dungeon (+15 Lore)."
                                   (if rh (house-name rh) "rival")
                                   (if cap (officer-name cap) "the captive")))))))
        (:rival-peace-offer
         (let* ((rid (getf dil :rival-id))
                (rh (and rid (find-house camp rid)))
                (vassal-p (getf dil :vassal-p)))
           (if (and (eq choice :a) rh)
               (progn
                 (set-treaty camp pid rid (if vassal-p :vassal :peace))
                 (incf (house-coin ph) (if vassal-p 160 120))
                 (setf msg (if vassal-p
                               (format nil "Accepted Vassalage Fealty & 160 Coin tribute from ~a!" (house-name rh))
                               (format nil "Signed Peace & received 120 Coin war tribute from ~a!" (house-name rh)))))
               (progn
                 (dolist (a (house-armies camp pid))
                   (setf (army-morale a) (min 100 (+ (army-morale a) 10))))
                 (setf msg (format nil "Rejected ~a's peace envoy and pressed the campaign (+10 Banner Morale)!"
                                   (if rh (house-name rh) "rival"))))))))
      (setf (camp-dilemma camp) nil)
      (when msg
        (push msg (camp-dispatch camp))
        (record-chronicle camp :decree msg))
      msg)))

(defun check-rival-overtures (camp)
  "If a warring Rival House is badly outmatched, send a dynamic Peace/Vassalage Tribute envoy."
  (when (null (camp-dilemma camp))
    (let* ((ph (player-house camp)) (pid (house-id ph))
           (my-c (length (house-cities camp pid))))
      (when (>= my-c 2)
        (let ((losing (find-if (lambda (rh)
                                 (and (not (eql (house-id rh) pid))
                                      (eq (house-treaty-with camp pid (house-id rh)) :war)
                                      (let ((rc (length (house-cities camp (house-id rh)))))
                                        (and (plusp rc) (< rc my-c) (<= rc 2)))))
                               (camp-houses camp))))
          (when losing
            (let* ((rc (length (house-cities camp (house-id losing))))
                   (vassal-p (= rc 1))
                   (dil (list :id :rival-peace-offer
                              :rival-id (house-id losing)
                              :vassal-p vassal-p
                              :title (if vassal-p
                                         (format nil "~a Offers Vassalage & Fealty!" (house-name losing))
                                         (format nil "~a Envoys Sue for Peace & Tribute" (house-name losing)))
                              :body (if vassal-p
                                        (format nil "Reduced to their final stronghold, envoys from ~a kneel before your Dragon Seal offering permanent Vassalage and 160 Coin tribute." (house-name losing))
                                        (format nil "Battered by your banners, emissaries from ~a seek an immediate Peace Treaty and offer 120 Coin war reparations." (house-name losing)))
                              :opt-a (if vassal-p
                                         "Accept Vassalage Fealty (+160 Coin & Permanent Vassal)"
                                         "Sign Peace Treaty (+120 Coin War Reparations)")
                              :opt-b "Reject Envoy & Press the Campaign (+10 Morale to all Banners)")))
              (setf (camp-dilemma camp) dil)
              dil))))))
    ;; If no Peace/Vassal envoy arrived, a Rival House whose General is in our Dungeon sends a Ransom Envoy!
    (when (null (camp-dilemma camp))
      (let* ((ph (player-house camp)) (pid (house-id ph))
             (cap (find-if (lambda (o)
                             (let ((oh (find-house camp (officer-house-id o))))
                               (and oh (not (eql (house-id oh) pid))
                                    (plusp (length (house-cities camp (house-id oh)))))))
                           (house-captives camp pid))))
        (when cap
          (let* ((rh (find-house camp (officer-house-id cap)))
                 (rid (house-id rh))
                 (war-p (eq (house-treaty-with camp pid rid) :war))
                 (dil (list :id :rival-ransom-offer
                            :rival-id rid
                            :officer-id (officer-id cap)
                            :title (format nil "~a Envoy Offers Ransom for ~a!" (house-name rh) (officer-name cap))
                            :body (format nil "An emissary from ~a arrives bearing 220 Coin in gold ingots to ransom their captured commander ~a (VAL ~d, CMD ~d)~a."
                                          (house-name rh) (officer-name cap) (officer-val cap) (officer-cmd cap)
                                          (if war-p " and pledges an immediate Peace Truce" " with diplomatic goodwill"))
                            :opt-a (if war-p
                                       "Accept Ransom (+220 Coin, Free Captive & Sign Peace)"
                                       "Accept Ransom (+220 Coin, +45 Lore & Free Captive)")
                            :opt-b "Decline & Retain Captive in Dungeon (+15 Lore Prestige)")))
            (setf (camp-dilemma camp) dil)))))
    (camp-dilemma camp))

(defun bestow-stipend (camp officer-id)
  (let* ((o (find-officer camp officer-id))
         (h (and o (find-house camp (officer-house-id o)))))
    (when (and o h (>= (house-coin h) 60))
      (decf (house-coin h) 60)
      (setf (officer-loyalty o) (min 100 (+ (officer-loyalty o) 16)))
      t)))

(defun city-fire-ship-targets (camp city)
  "Return list of hostile Banner fleets currently embarked/on water within 3 hexes of waterfront CITY (when water is unfrozen)."
  (when (and city (not (rivers-frozen-p camp)))
    (let* ((wm (camp-map camp))
           (cq (city-q city)) (cr (city-r city))
           (waterfront-p (or (city-port-p city)
                             (block wf
                               (w:do-hex-neighbors (nq nr wm cq cr)
                                 (let ((t0 (w:hex-terrain (w:hex-at wm nq nr))))
                                   (when (or (eq t0 :river) (eq t0 :sea))
                                     (return-from wf t))))
                               nil))))
      (when waterfront-p
        (let ((cid (city-house-id city))
              (out nil))
          (dolist (a (camp-armies camp) (nreverse out))
            (when (and (eq (army-kind a) :banner)
                       (/= (army-house-id a) cid)
                       (not (member (house-treaty-with camp cid (army-house-id a)) '(:alliance :vassal)))
                       (<= (w:hex-distance cq cr (army-q a) (army-r a)) 3))
              (let ((ahx (w:hex-at wm (army-q a) (army-r a))))
                (when (and ahx (or (army-embarked-p a)
                                   (eq (w:hex-terrain ahx) :river)
                                   (eq (w:hex-terrain ahx) :sea)))
                  (push a out))))))))))

(defun launch-fire-ships (camp city-id)
  "RotK X Battle of Red Cliffs Fire-Ship Ambush Intercept: launch burning oil-junks from waterfront CITY-ID
   (-55C, or -40C w/ War-Junks / Fire-Lances / River Bureaucrats; 4T CD) against all hostile water fleets
   within 3 hexes (-22 Morale, -25% Supply, Scorched -15% HP for 2 seasons & +15 Lore)."
  (let* ((c (find-city camp city-id))
         (h (and c (find-house camp (city-house-id c))))
         (cost (if (and h (or (eq (house-culture-id h) :river-bureaucrats)
                              (house-has-tech-p h :war-junks)
                              (house-has-tech-p h :fire-lances)))
                   40 55)))
    (cond
      ((or (null c) (null h))
       (values nil "Select a waterfront Commandery City to launch Fire-Ships."))
      ((rivers-frozen-p camp)
       (values nil "Waterways are frozen solid — Fire-Ships require unfrozen rivers or coast!"))
      ((plusp (city-fire-ship-cd c))
       (values nil (format nil "~a's Fire-Ship flotilla refits in ~d season~:p." (city-name c) (city-fire-ship-cd c))))
      ((< (house-coin h) cost)
       (values nil (format nil "Launching Red Cliffs Fire-Ships requires ~d Coin." cost)))
      (t
       (let ((targets (city-fire-ship-targets camp c)))
         (if (null targets)
             (values nil (format nil "No hostile fleets on water within 3 hexes of ~a." (city-name c)))
             (progn
               (decf (house-coin h) cost)
               (incf (house-lore h) 15)
               (setf (city-fire-ship-cd c) 4)
               (dolist (ta targets)
                 (setf (army-morale ta) (max 20 (- (army-morale ta) 22))
                       (army-supply ta) (max 0 (- (army-supply ta) 25))
                       (army-fire-scorched-turns ta) (max 2 (army-fire-scorched-turns ta))))
               (let ((msg (format nil "RED CLIFFS FIRE-SHIPS! ~a loosed oil-junks into ~d hostile fleet~:p (-22 Mor, -25% Sup, Scorched -15% HP · +15L)!"
                                  (city-name c) (length targets))))
                 (when (house-player-p h) (push msg (camp-dispatch camp)))
                 (record-chronicle camp :war msg)
                 (values (length targets) msg)))))))))

(defun open-granary-relief (camp city-id)
  "RotK X Imperial Granary Relief Edict: distribute 65 Grain to a Commandery for +1 Pop (or +28 Prod at Pop>=9) & +14 Gov Loyalty."
  (let* ((c (find-city camp city-id))
         (h (and c (find-house camp (city-house-id c))))
         (gov (and c (city-governor-id c) (find-officer camp (city-governor-id c)))))
    (cond
      ((or (null c) (null h))
       (values nil "Select a friendly Commandery City to open the Imperial Granary."))
      ((< (house-grain h) 65)
       (values nil "Imperial Granary Relief requires 65 Grain."))
      (t
       (decf (house-grain h) 65)
       (let ((grew-p (< (city-pop c) 9)))
         (if grew-p
             (progn (incf (city-pop c)) (incf (city-prod-bank c) 12))
             (incf (city-prod-bank c) 28))
         (when gov
           (setf (officer-loyalty gov) (min 100 (+ (officer-loyalty gov) 14))))
         (let ((msg (format nil "GRANARY RELIEF! Opened storehouses at ~a (-65G -> ~a~a)!"
                            (city-name c)
                            (if grew-p (format nil "Pop ~d" (city-pop c)) "+28 Prod")
                            (if gov (format nil ", Gov. ~a +14 Loy" (officer-name gov)) ""))))
           (when (house-player-p h)
             (push msg (camp-dispatch camp))
             (record-chronicle camp :city msg))
           (values t msg)))))))

(defun order-army-march (camp army-id tq tr)
  (let ((a (find-army camp army-id)))
    (when (and a (w:in-bounds-p (camp-map camp) tq tr))
      (setf (army-target-q a) tq (army-target-r a) tr
            (army-entrenched-p a) nil)
      (push (list :march (camp-turn camp) army-id tq tr) (camp-history camp))
      t)))

(defun toggle-army-entrench (camp army-id)
  "Toggle Entrenched Field Camp stance on a land Banner Army (+20% Def HP, +8 Morale/T; breaks on march)."
  (let ((a (find-army camp army-id)))
    (when (and a (eq (army-kind a) :banner) (not (army-embarked-p a)))
      (let ((nv (not (army-entrenched-p a))))
        (setf (army-entrenched-p a) nv)
        (when nv (setf (army-forced-march-p a) nil (army-target-q a) nil (army-target-r a) nil))
        nv))))

(defun toggle-army-forced-march (camp army-id)
  "Toggle Forced March stance on a Banner Army (+1 hex WeGo movement for -20 Grain & -10 Morale per marching turn)."
  (let ((a (find-army camp army-id)))
    (cond
      ((or (null a) (not (eq (army-kind a) :banner)))
       (values nil "Select a Banner Army to toggle Forced March."))
      ((army-forced-march-p a)
       (setf (army-forced-march-p a) nil)
       (values nil (format nil "~a stood down from Forced March to standard pace." (army-name a))))
      ((< (army-morale a) 40)
       (values nil (format nil "~a Morale (~d%%) is too exhausted for Forced March (needs 40%%+)."
                           (army-name a) (army-morale a))))
      (t
       (setf (army-forced-march-p a) t
             (army-entrenched-p a) nil)
       (values t (format nil "~a ordered FORCED MARCH (+1 Hex/T, -20 Grain, -10 Morale when marching)!"
                         (army-name a)))))))

(defun requisition-field-rations (camp army-id)
  "Dispatch emergency field-ration mules to a cut-off or fatigued Banner Army (-55 Coin -> +60% Supply, +16 Morale)."
  (let* ((a (find-army camp army-id))
         (h (and a (find-house camp (army-house-id a)))))
    (cond
      ((or (null a) (null h) (not (eq (army-kind a) :banner)))
       (values nil "Select a Banner Army to dispatch Emergency Field Rations."))
      ((and (>= (army-supply a) 100) (>= (army-morale a) 85))
       (values nil (format nil "~a is already well-supplied (~d%%) and high-morale (~d%%)."
                           (army-name a) (army-supply a) (army-morale a))))
      ((< (house-coin h) 55)
       (values nil "Emergency Field Rations require 55 Coin."))
      (t
       (decf (house-coin h) 55)
       (setf (army-supply a) (min 100 (+ (army-supply a) 60))
             (army-morale a) (min 100 (+ (army-morale a) 16)))
       (let ((msg (format nil "FIELD RATIONS! Pack-mules resupplied ~a (+60%% Supply, +16 Morale, -55C)!"
                          (army-name a))))
         (when (house-player-p h)
           (push msg (camp-dispatch camp))
           (record-chronicle camp :city msg))
         (values t msg))))))

(defun banner-refit-count (camp army-id)
  "Return (values outdated-count coin-cost stone-cost near-city-p) for upgrading Banner squads to unlocked Era units (zero-alloc)."
  (let* ((a (find-army camp army-id))
         (h (and a (find-house camp (army-house-id a)))))
    (if (or (null a) (null h) (not (eq (army-kind a) :banner)))
        (values 0 0 0 nil)
        (let ((cnt 0)
              (techs (house-techs h))
              (aq (army-q a)) (ar (army-r a))
              (hid (house-id h))
              (near-city nil))
          (dolist (uid (army-squads a))
            (let* ((ud (d:find-unit uid))
                   (best (and ud (d:best-unit-for-arm (d:unit-arm ud) techs))))
              (when (and best (not (eq (d:unit-id best) uid))
                         (> (d:unit-era best) (d:unit-era ud)))
                (incf cnt))))
          (when (plusp cnt)
            (dolist (c (camp-cities camp))
              (when (and (eql (city-house-id c) hid)
                         (<= (w:hex-distance aq ar (city-q c) (city-r c)) 1))
                (setf near-city t)
                (return))))
          (values cnt (if near-city 45 65) (if near-city 25 35) near-city)))))

(defun refit-banner-arms (camp army-id)
  "Upgrade every outdated squad in a Banner Army to the Dynasty's latest unlocked Era unit (-45C/-25S near city, -65C/-35S in field; +8 Morale)."
  (let* ((a (find-army camp army-id))
         (h (and a (find-house camp (army-house-id a)))))
    (multiple-value-bind (cnt ccost scost near-city) (banner-refit-count camp army-id)
      (cond
        ((or (null a) (null h) (not (eq (army-kind a) :banner)))
         (values nil "Select a Banner Army to refit arms."))
        ((zerop cnt)
         (values nil (format nil "~a is already equipped with your Dynasty's latest Era arms." (army-name a))))
        ((and (not near-city) (zerop (army-supply a)))
         (values nil (format nil "~a has a cut supply line — reconnect Grain Tether or return near a City to refit!" (army-name a))))
        ((or (< (house-coin h) ccost) (< (house-stone h) scost))
         (values nil (format nil "Armory Refit requires ~d Coin and ~d Stone~a."
                             ccost scost (if near-city " (City Armory discount)" ""))))
        (t
         (decf (house-coin h) ccost)
         (decf (house-stone h) scost)
         (let ((techs (house-techs h))
               (max-era 1)
               (new-sq nil))
           (dolist (uid (army-squads a))
             (let* ((ud (d:find-unit uid))
                    (best (and ud (d:best-unit-for-arm (d:unit-arm ud) techs)))
                    (chosen (if (and best (> (d:unit-era best) (d:unit-era ud))) best ud)))
               (when chosen
                 (setf max-era (max max-era (d:unit-era chosen)))
                 (push (d:unit-id chosen) new-sq))))
           (setf (army-squads a) (nreverse new-sq)
                 (army-morale a) (min 100 (+ (army-morale a) 8)))
           (let* ((era-str (nth (max 0 (min 3 (1- max-era))) '("I" "II" "III" "IV")))
                  (msg (format nil "ARMORY REFIT! ~a re-equipped ~d squad~p with Era ~a arms (-~dC -~dS, +8 Morale)!"
                               (army-name a) cnt cnt era-str ccost scost)))
             (when (house-player-p h)
               (push msg (camp-dispatch camp))
               (record-chronicle camp :city msg))
             (values cnt msg))))))))

(defun adjacent-hostile-walled-city (camp a)
  "Return the nearest non-allied/non-vassal walled rival city within hex-distance 1 of Banner A, or NIL."
  (when (and a (eq (army-kind a) :banner) (not (army-embarked-p a)))
    (let ((hid (army-house-id a))
          (aq (army-q a)) (ar (army-r a)))
      (dolist (c (camp-cities camp) nil)
        (when (and (/= (city-house-id c) hid)
                   (>= (city-wall-level c) 1)
                   (= (w:hex-distance aq ar (city-q c) (city-r c)) 1)
                   (not (member (house-treaty-with camp hid (city-house-id c)) '(:alliance :vassal))))
          (return c))))))

(defun dig-siege-sap (camp army-id)
  "RotK X Tactical Siege Breaching Sap: Banner adjacent to a hostile walled city digs undermining sap trenches
(-45C -30S; -30C -20S w/ :siege-breaker or :master-builder) -> +2 siege turns (Gate -30%), cracks Lv.2+ wall -1
with :siege-breaker or Counterweight Siege, +6 Morale, and logs SIEGE SAP! Returns (values city msg)."
  (let* ((a (find-army camp army-id))
         (h (and a (find-house camp (army-house-id a))))
         (ag (and a (army-general-id a) (find-officer camp (army-general-id a))))
         (rc (and a (adjacent-hostile-walled-city camp a)))
         (disc-p (and ag (or (officer-has-trait-p ag :siege-breaker) (officer-has-trait-p ag :master-builder))))
         (ccost (if disc-p 30 45))
         (scost (if disc-p 20 30)))
    (cond
      ((or (null a) (null h) (not (eq (army-kind a) :banner)))
       (values nil "Select a Banner Army to dig Siege Breaching Saps."))
      ((null rc)
       (values nil "Move adjacent to a hostile walled city to undermine its fortifications."))
      ((>= (city-besieged-turns rc) 4)
       (values nil (format nil "~a's walls are already maximally undermined (Siege T~d)!" (city-name rc) (city-besieged-turns rc))))
      ((or (< (house-coin h) ccost) (< (house-stone h) scost))
       (values nil (format nil "Siege Breaching Sap requires ~d Coin and ~d Stone." ccost scost)))
      (t
       (decf (house-coin h) ccost)
       (decf (house-stone h) scost)
       (unless (eq (house-treaty-with camp (house-id h) (city-house-id rc)) :war)
         (set-treaty camp (house-id h) (city-house-id rc) :war))
       (setf (city-besieged-turns rc) (min 4 (+ (city-besieged-turns rc) 2))
             (army-morale a) (min 100 (+ (army-morale a) 6))
             (army-entrenched-p a) nil)
       (let ((cracked nil))
         (when (and (>= (city-wall-level rc) 2)
                    (or (and ag (officer-has-trait-p ag :siege-breaker))
                        (house-has-tech-p h :counterweight-siege)))
           (decf (city-wall-level rc))
           (setf cracked t))
         (let ((msg (format nil "SIEGE SAP! ~a undermined ~a (-~dC -~dS -> Siege T~d, Gate -~d%~a)!"
                            (army-name a) (city-name rc) ccost scost
                            (city-besieged-turns rc) (min 55 (* 15 (city-besieged-turns rc)))
                            (if cracked (format nil ", Wall cracked to Lv.~d" (city-wall-level rc)) ""))))
           (when (house-player-p h) (push msg (camp-dispatch camp)))
           (record-chronicle camp :battle msg)
           (values rc msg)))))))

(defun banner-pave-hex (camp army-id)
  "Order Banner Army field engineers to pave an Imperial Stone Road on land or erect a permanent Arched Moon Bridge on a river (-45 Stone, -35 Coin)."
  (let* ((a (find-army camp army-id))
         (h (and a (find-house camp (army-house-id a))))
         (wm (camp-map camp))
         (hx (and a (w:hex-at wm (army-q a) (army-r a)))))
    (cond
      ((or (null a) (null h) (null hx) (not (eq (army-kind a) :banner)))
       (values nil "Select a Banner Army to deploy Field Engineers."))
      ((eq (w:hex-terrain hx) :sea)
       (values nil "Cannot pave or bridge open sea hexes."))
      ((and (eq (w:hex-terrain hx) :river) (w:hex-bridge-p hx))
       (values nil "This river crossing already has an Arched Moon Bridge."))
      ((and (member (w:hex-terrain hx) '(:plain :forest :hill)) (w:hex-road-p hx))
       (values nil "This hex already has an Imperial Stone Road."))
      ((not (member (w:hex-terrain hx) '(:plain :forest :hill :river)))
       (values nil "Terrain unsuitable for Imperial road or bridge engineering."))
      ((or (< (house-stone h) 45) (< (house-coin h) 35))
       (values nil "Field Engineering requires 45 Stone and 35 Coin."))
      (t
       (decf (house-stone h) 45)
       (decf (house-coin h) 35)
       (setf (army-target-q a) nil (army-target-r a) nil (army-entrenched-p a) nil)
       (let ((bridge-p (eq (w:hex-terrain hx) :river)))
         (if bridge-p
             (setf (w:hex-bridge-p hx) t)
             (setf (w:hex-road-p hx) t))
         (refresh-supply-tethers camp)
         (let ((msg (if bridge-p
                        (format nil "FIELD ENGINEERS! ~a erected an Arched Moon Bridge across (~d,~d) (-45S -35C)!"
                                (army-name a) (w:hex-q hx) (w:hex-r hx))
                        (format nil "IMPERIAL HIGHWAY! ~a paved a Stone Roadway at (~d,~d) (-45S -35C)!"
                                (army-name a) (w:hex-q hx) (w:hex-r hx)))))
           (when (house-player-p h)
             (push msg (camp-dispatch camp))
             (record-chronicle camp :city msg))
           (values (if bridge-p :bridge :road) msg)))))))

(defun set-army-formation (camp army-id form-id)
  (let ((a (find-army camp army-id)))
    (when a (setf (army-formation a) (d:formation-id (d:find-formation form-id))) t)))

(defun set-army-ritual (camp army-id rit-id)
  (let ((a (find-army camp army-id)))
    (when a (setf (army-ritual a) (d:ritual-id (d:find-ritual rit-id))) t)))

(defun set-active-research (camp house-id tech-id)
  (let ((h (find-house camp house-id))
        (td (d:find-tech tech-id)))
    (when (and h td (not (house-has-tech-p h tech-id))
               (every (lambda (pr) (house-has-tech-p h pr)) (d:tech-prereqs td)))
      (when (or (eq (d:tech-tree td) :canon)
                (member tech-id (house-discovered-archives h)))
        (setf (house-active-tech h) tech-id)
        t))))

(defun trigger-mutual-defense (camp aggressor-id defender-id)
  "Call sworn Allies & Vassals of DEFENDER-ID into war against AGGRESSOR-ID (single-hop, no cascade)."
  (let ((agg (find-house camp aggressor-id))
        (def (find-house camp defender-id)))
    (when (and agg def)
      (dolist (oh (camp-houses camp))
        (let ((ohid (house-id oh)))
          (when (and (not (eql ohid aggressor-id))
                     (not (eql ohid defender-id))
                     (house-cities camp ohid)
                     (member (house-treaty-with camp ohid defender-id) '(:alliance :vassal))
                     (not (member (house-treaty-with camp ohid aggressor-id) '(:war :alliance :vassal))))
            (set-treaty camp ohid aggressor-id :war :trigger-allies nil)
            (let ((msg (format nil "ALLIANCE HONORED! ~a declared WAR on ~a in defense of ~a!"
                               (house-name oh) (house-name agg) (house-name def))))
              (push msg (camp-dispatch camp))
              (record-chronicle camp :war msg))))))))

(defun set-treaty (camp hid-a hid-b status &key (trigger-allies t))
  (let ((ha (find-house camp hid-a)) (hb (find-house camp hid-b)))
    (when (and ha hb (not (eql hid-a hid-b)))
      (let ((prev (house-treaty-with camp hid-a hid-b))
            (pa (assoc hid-b (house-treaties ha)))
            (pb (assoc hid-a (house-treaties hb))))
        (if pa (setf (cdr pa) status) (push (cons hid-b status) (house-treaties ha)))
        (if pb (setf (cdr pb) status) (push (cons hid-a status) (house-treaties hb)))
        (let ((fa (the fixnum hid-a)) (fb (the fixnum hid-b)) (lut (camp-treaty-lut camp)))
          (when (and (>= fa 0) (< fa 8) (>= fb 0) (< fb 8))
            (setf (svref lut (logior (ash fa 3) fb)) status
                  (svref lut (logior (ash fb 3) fa)) status)))
        (when (and trigger-allies (eq status :war) (not (eq prev :war)))
          (trigger-mutual-defense camp hid-a hid-b)))
      t)))

(defun send-diplomatic-gift (camp rival-id)
  "Send an 80 Coin silk & bronze gift to RIVAL-ID, improving treaty status by one step."
  (let* ((ph (player-house camp)) (pid (house-id ph))
         (rh (find-house camp rival-id)))
    (when (and ph rh (not (eql pid rival-id)) (>= (house-coin ph) 80))
      (let* ((cur (house-treaty-with camp pid rival-id))
             (nxt (case cur (:war :peace) (:peace :trade) (:trade :alliance) (t cur))))
        (unless (eq nxt cur)
          (decf (house-coin ph) 80)
          (set-treaty camp pid rival-id nxt)
          (record-chronicle camp :decree
                            (format nil "Silk envoy secured ~a with ~a (-80 Coin)."
                                    (string-capitalize (symbol-name nxt)) (house-name rh)))
          nxt)))))

(defun imperial-census-edict (camp &optional house-id)
  "Proclaim an Imperial Grand Census & Military Draft Edict (-40 Grain, -30 Coin, 12-season cooldown):
   accelerates construction across every Commandery City (+25 Prod Bank each) and rallies all Banners (+15 Morale)."
  (let* ((h (if house-id (find-house camp house-id) (player-house camp)))
         (hid (and h (house-id h)))
         (cities (and h (house-cities camp hid)))
         (banners (and h (remove-if-not (lambda (a) (eq (army-kind a) :banner))
                                        (house-armies camp hid)))))
    (cond
      ((or (null h) (null cities))
       (values nil "Grand Census Edict requires at least one founded Commandery City."))
      ((and (house-player-p h) (plusp (camp-census-cd camp)))
       (values nil (format nil "Grand Census Edict recovers in ~d season~:p." (camp-census-cd camp))))
      ((or (< (house-grain h) 40) (< (house-coin h) 30))
       (values nil "Grand Census Edict requires 40 Grain and 30 Coin."))
      (t
       (decf (house-grain h) 40)
       (decf (house-coin h) 30)
       (dolist (c cities)
         (incf (city-prod-bank c) 25))
       (dolist (a banners)
         (setf (army-morale a) (min 100 (+ (army-morale a) 15))))
       (when (house-player-p h)
         (setf (camp-census-cd camp) 12))
       (let ((msg (format nil "GRAND CENSUS EDICT! ~d ~a boosted (+25 Prod) & ~d Banner~:p rallied (+15 Morale) [-40G -30C]!"
                          (length cities) (if (= (length cities) 1) "city" "cities") (length banners))))
         (when (house-player-p h)
           (push msg (camp-dispatch camp)))
         (record-chronicle camp :decree msg)
         (values t msg))))))

(defun host-imperial-banquet (camp &optional house-id)
  "RotK X Imperial Grand Court Banquet: spend 90 Coin (70C w/ Bureaucracy) for +10 Loyalty across ALL Court Officers & +20 Lore (8T CD)."
  (let* ((hid (or house-id (house-id (player-house camp))))
         (h (find-house camp hid))
         (offs (house-officers camp hid))
         (cost (if (and h (house-has-tech-p h :imperial-bureaucracy)) 70 90)))
    (cond
      ((or (null h) (null offs))
       (values nil "No active Court Officers available to attend the Imperial Banquet."))
      ((and (house-player-p h) (plusp (camp-banquet-cd camp)))
       (values nil (format nil "Imperial Court Banquet recovers in ~d season~:p." (camp-banquet-cd camp))))
      ((< (house-coin h) cost)
       (values nil (format nil "Imperial Court Banquet requires ~d Coin." cost)))
      (t
       (decf (house-coin h) cost)
       (incf (house-lore h) 20)
       (dolist (o offs)
         (setf (officer-loyalty o) (min 100 (+ (officer-loyalty o) 10))))
       (when (house-player-p h)
         (setf (camp-banquet-cd camp) 8))
       (let ((msg (format nil "IMPERIAL COURT BANQUET! Hosted jade-wine feast (-~dC -> +10 Loy across ~d officer~:p & +20 Lore)!"
                          cost (length offs))))
         (when (house-player-p h)
           (push msg (camp-dispatch camp)))
         (record-chronicle camp :decree msg)
         (values t msg))))))

(defun declare-tax-holiday (camp &optional house-id)
  "RotK X Imperial Golden Age Civic Jubilee / Tax Holiday: spend 100 Coin (80C w/ Bureaucracy, 14T CD)
   to grant +1 Pop to every city below Pop 9 (+30 Prod Bank to Pop 9 Metropolises), +8 Loyalty to all
   active Governors, and +30 Lore across the realm."
  (let* ((h (if house-id (find-house camp house-id) (player-house camp)))
         (hid (and h (house-id h)))
         (cities (and h (house-cities camp hid)))
         (cost (if (and h (house-has-tech-p h :imperial-bureaucracy)) 80 100)))
    (cond
      ((or (null h) (null cities))
       (values nil "Imperial Tax Jubilee requires at least one founded Commandery City."))
      ((and (house-player-p h) (plusp (camp-jubilee-cd camp)))
       (values nil (format nil "Imperial Tax Jubilee recovers in ~d season~:p." (camp-jubilee-cd camp))))
      ((< (house-coin h) cost)
       (values nil (format nil "Imperial Tax Jubilee requires ~d Coin." cost)))
      (t
       (decf (house-coin h) cost)
       (incf (house-lore h) 30)
       (let ((grew 0) (boosted 0) (govs 0))
         (dolist (c cities)
           (if (< (city-pop c) 9)
               (progn (incf (city-pop c)) (incf grew))
               (progn (incf (city-prod-bank c) 30) (incf boosted)))
           (let ((gov (and (city-governor-id c) (find-officer camp (city-governor-id c)))))
             (when (and gov (null (officer-captive-by gov)))
               (setf (officer-loyalty gov) (min 100 (+ (officer-loyalty gov) 8)))
               (incf govs))))
         (when (house-player-p h)
           (setf (camp-jubilee-cd camp) 14))
         (let ((msg (format nil "IMPERIAL TAX JUBILEE! Tax remission (-~dC): ~d grew (+1 Pop), ~d Metro (+30P), ~d Gov (+8 Loy), +30 Lore!"
                            cost grew boosted govs)))
           (when (house-player-p h)
             (push msg (camp-dispatch camp)))
           (record-chronicle camp :decree msg)
           (values t msg)))))))

(defun hold-imperial-exam (camp &optional house-id)
  "RotK X Imperial Scholarly Palace Examination (Keju): spend 95 Coin (75C w/ Bureaucracy, 10T CD)
   to recruit an elite Top-Laureate Scholar/Strategist (GUI 82-95, STW 80-94, Loy >=88, 2 Traits)
   and grant +25 Lore (+35 Lore if house has a Court Academy)."
  (let* ((h (if house-id (find-house camp house-id) (player-house camp)))
         (hid (and h (house-id h)))
         (cities (and h (house-cities camp hid)))
         (cost (if (and h (house-has-tech-p h :imperial-bureaucracy)) 75 95)))
    (cond
      ((or (null h) (null cities))
       (values nil "Imperial Keju Examination requires at least one founded Commandery City."))
      ((and (house-player-p h) (plusp (camp-exam-cd camp)))
       (values nil (format nil "Imperial Keju Examination recovers in ~d season~:p." (camp-exam-cd camp))))
      ((< (house-coin h) cost)
       (values nil (format nil "Imperial Keju Examination requires ~d Coin." cost)))
      (t
       (decf (house-coin h) cost)
       (let* ((acad-p (some #'city-academy-p cities))
              (lore-gain (if acad-p 35 25))
              (o (spawn-officer camp hid :role :astrologer))
              (rng (camp-rng camp)))
         (incf (house-lore h) lore-gain)
         (setf (officer-gui o) (min 95 (max 82 (+ (officer-gui o) 14)))
               (officer-stw o) (min 94 (max 80 (+ (officer-stw o) 12)))
               (officer-cmd o) (min 92 (+ (officer-cmd o) 4))
               (officer-loyalty o) (max 88 (min 98 (+ (officer-loyalty o) 8))))
         (unless (member :omen-reader (officer-traits o))
           (push :omen-reader (officer-traits o)))
         (when (< (length (officer-traits o)) 2)
           (let ((pool (remove-if (lambda (tr) (member tr (officer-traits o)))
                                  '(:disciplined :logistician :ambusher :river-rat :iron-wall))))
             (when pool
               (push (d:rng-pick rng pool) (officer-traits o)))))
         (when (house-player-p h)
           (setf (camp-exam-cd camp) 10))
         (let ((msg (format nil "IMPERIAL KEJU EXAM! Top Laureate ~a (G~d S~d · ~d Traits) entered court & +~d Lore (-~dC)!"
                            (officer-name o) (officer-gui o) (officer-stw o)
                            (length (officer-traits o)) lore-gain cost)))
           (when (house-player-p h)
             (push msg (camp-dispatch camp)))
           (record-chronicle camp :decree msg)
           (values o msg)))))))

(defun mobilize-imperial-foundry (camp &optional house-id)
  "RotK X Imperial Arsenal & Foundry Mobilization Edict (-85C, or -65C w/ Imperial Foundry tech, Iron deposit,
   or Mountain-Smiths heritage; 12-season CD persisted in v2 saves):
   forges +70 Stone (+95 w/ Iron/Mountain-Smiths), +18 Prod to all unbesieged cities, auto-refits up to 2
   outdated Banner squads to latest unlocked Era arms & boosts all Banners +8 Morale."
  (let* ((h (if house-id (find-house camp house-id) (player-house camp)))
         (hid (and h (house-id h)))
         (cities (and h (house-cities camp hid)))
         (iron-p (and h (or (eq (house-culture-id h) :mountain-smiths)
                            (house-has-deposit-p camp hid :iron))))
         (disc-p (and h (or iron-p (house-has-tech-p h :imperial-foundry))))
         (cost (if disc-p 65 85))
         (stone-gain (if iron-p 95 70)))
    (cond
      ((or (null h) (null cities))
       (values nil "Imperial Foundry Mobilization requires at least one founded Commandery City."))
      ((and (house-player-p h) (plusp (camp-foundry-cd camp)))
       (values nil (format nil "Imperial Foundry Mobilization recovers in ~d season~:p." (camp-foundry-cd camp))))
      ((< (house-coin h) cost)
       (values nil (format nil "Imperial Foundry Mobilization requires ~d Coin." cost)))
      (t
       (decf (house-coin h) cost)
       (incf (house-stone h) stone-gain)
       (let ((techs (house-techs h))
             (prod-cities 0)
             (refit-left 2)
             (refit-done 0)
             (bans 0))
         (dolist (c cities)
           (when (zerop (city-besieged-turns c))
             (incf (city-prod-bank c) 18)
             (incf prod-cities)))
         (dolist (a (house-armies camp hid))
           (when (eq (army-kind a) :banner)
             (incf bans)
             (setf (army-morale a) (min 100 (+ (army-morale a) 8)))
             (when (plusp refit-left)
               (let ((new-sq nil))
                 (dolist (uid (army-squads a))
                   (let* ((ud (d:find-unit uid))
                          (best (and ud (plusp refit-left) (d:best-unit-for-arm (d:unit-arm ud) techs))))
                     (if (and best (> (d:unit-era best) (d:unit-era ud)))
                         (progn
                           (push (d:unit-id best) new-sq)
                           (decf refit-left)
                           (incf refit-done))
                         (push uid new-sq))))
                 (setf (army-squads a) (nreverse new-sq))))))
         (when (house-player-p h)
           (setf (camp-foundry-cd camp) 12))
         (let ((msg (format nil "IMPERIAL FOUNDRY MOBILIZED! +~dS, +18P across ~d cit~@p, ~d squad~:p refit & +8 Mor (~d Banner~:p) (-~dC)!"
                            stone-gain prod-cities prod-cities refit-done bans cost)))
           (when (house-player-p h)
             (push msg (camp-dispatch camp)))
           (record-chronicle camp :decree msg)
           (values (+ stone-gain refit-done) msg)))))))

(defun remount-muster-cost (camp &optional house-id)
  "Return (values coin-cost grain-cost discounted-p) for RotK X Imperial War-Horse Remount & Cavalry Muster."
  (let* ((h (if house-id (find-house camp house-id) (player-house camp)))
         (hid (and h (house-id h)))
         (disc-p (and h (or (eq (house-culture-id h) :steppe-horselords)
                            (house-has-deposit-p camp hid :horses)
                            (house-has-tech-p h :stirrups-barding)
                            (house-has-tech-p h :steppe-archery)))))
    (if disc-p (values 55 25 t) (values 75 35 nil))))

(defun muster-imperial-remounts (camp &optional house-id)
  "RotK X Imperial War-Horse Remount & Cavalry Muster Decree (-75C/-35G, or -55C/-25G w/ Horses, Stirrups,
   Mounted Archery, or Steppe Horse-Lords heritage; 10-season CD persisted in v2 saves):
   grants all friendly Banners 3 seasons of Fresh War-Horse Remounts (+1 free WeGo march hex/season,
   +8% battle ATK, +10 Morale, +15% Supply) and musters 1 free era-appropriate Cavalry squad into the
   leading Banner if below 6 squads."
  (let* ((h (if house-id (find-house camp house-id) (player-house camp)))
         (hid (and h (house-id h)))
         (banners (and h (remove-if-not (lambda (a) (eq (army-kind a) :banner)) (house-armies camp hid)))))
    (multiple-value-bind (ccost gcost) (remount-muster-cost camp hid)
      (cond
        ((or (null h) (null banners))
         (values nil "Imperial War-Horse Remounts requires at least one fielded Banner Army."))
        ((and (house-player-p h) (plusp (camp-remount-cd camp)))
         (values nil (format nil "Imperial War-Horse Remounts recover in ~d season~:p." (camp-remount-cd camp))))
        ((or (< (house-coin h) ccost) (< (house-grain h) gcost))
         (values nil (format nil "Imperial War-Horse Remounts requires ~d Coin & ~d Grain." ccost gcost)))
        (t
         (decf (house-coin h) ccost)
         (decf (house-grain h) gcost)
         (let ((techs (house-techs h))
               (bolstered 0)
               (added-cav nil))
           (dolist (a banners)
             (incf bolstered)
             (setf (army-remount-turns a) (max 3 (army-remount-turns a))
                   (army-morale a) (min 100 (+ (army-morale a) 10))
                   (army-supply a) (min 100 (+ (army-supply a) 15)))
             (when (and (null added-cav) (< (length (army-squads a)) 6))
               (let ((cav (d:best-unit-for-arm :cavalry techs)))
                 (when cav
                   (setf (army-squads a) (append (army-squads a) (list (d:unit-id cav)))
                         added-cav (d:unit-name cav))))))
           (when (house-player-p h)
             (setf (camp-remount-cd camp) 10))
           (let ((msg (format nil "WAR-HORSE REMOUNTS MUSTERED! ~d Banner~:p +1 Move/+8% ATK (3T), +10 Mor/+15% Sup~a (-~dC/-~dG)!"
                              bolstered (if added-cav (format nil " & +1 ~a" added-cav) "") ccost gcost)))
             (when (house-player-p h)
               (push msg (camp-dispatch camp)))
             (record-chronicle camp :decree msg)
             (values bolstered msg added-cav))))))))

(defun imperial-conclave-cost (camp &optional house-id)
  "Return (values coin-cost progress-gain discounted-p) for RotK X Imperial Library Scholar Conclave."
  (let* ((h (if house-id (find-house camp house-id) (player-house camp)))
         (hid (and h (house-id h)))
         (has-acad (and hid (some #'city-academy-p (house-cities camp hid))))
         (disc-p (and h (or (eq (house-culture-id h) :marsh-starseers)
                            has-acad
                            (house-has-deposit-p camp hid :ley-stone))))
         (prog-gain (if (or has-acad (and h (eq (house-culture-id h) :marsh-starseers))) 54 38)))
    (values (if disc-p 60 80) prog-gain (not (null disc-p)))))

(defun convene-imperial-conclave (camp &optional house-id)
  "RotK X / Civ II Imperial Library Canon Copying & Grand Scholar Conclave (-80C, or -60C w/ Court Academy,
   Ley-Stone deposit, or Marsh Star-Seers heritage; 8-season CD persisted in v2 saves):
   immediately accelerates active Tech research by +38 progress (+54 w/ Academy or Marsh Star-Seers,
   completing the tech immediately on breakthrough!), grants +18 Lore & elevates top-GUI Court Scholar
   by +2 GUI & +6 Loyalty."
  (let* ((h (if house-id (find-house camp house-id) (player-house camp)))
         (hid (and h (house-id h)))
         (td (and h (house-active-tech h) (d:find-tech (house-active-tech h)))))
    (multiple-value-bind (ccost pgain) (imperial-conclave-cost camp hid)
      (cond
        ((null h) (values nil "Invalid dynasty."))
        ((null td) (values nil "Imperial Scholar Conclave requires an active Canon or Archive research target."))
        ((and (house-player-p h) (plusp (camp-conclave-cd camp)))
         (values nil (format nil "Imperial Scholar Conclave recovers in ~d season~:p." (camp-conclave-cd camp))))
        ((< (house-coin h) ccost)
         (values nil (format nil "Imperial Scholar Conclave requires ~d Coin." ccost)))
        (t
         (decf (house-coin h) ccost)
         (incf (house-lore h) 18)
         (incf (house-tech-progress h) pgain)
         (let ((completed-name nil)
               (scholar (car (sort (copy-list (house-officers camp hid)) #'> :key #'officer-gui))))
           (when scholar
             (setf (officer-gui scholar) (min 99 (+ (officer-gui scholar) 2))
                   (officer-loyalty scholar) (min 100 (+ (officer-loyalty scholar) 6))))
           (when (>= (house-tech-progress h) (d:tech-cost td))
             (decf (house-tech-progress h) (d:tech-cost td))
             (pushnew (d:tech-id td) (house-techs h))
             (setf completed-name (d:tech-name td))
             (let ((next (or (when (and (member :crown-of-silent-star (house-discovered-archives h))
                                        (not (house-has-tech-p h :crown-of-silent-star)))
                               (d:find-tech :crown-of-silent-star))
                             (find-if (lambda (nt)
                                        (and (not (house-has-tech-p h (d:tech-id nt)))
                                             (every (lambda (pr) (house-has-tech-p h pr)) (d:tech-prereqs nt))))
                                      d:*canon-techs*))))
               (setf (house-active-tech h) (and next (d:tech-id next)))))
           (when (house-player-p h)
             (setf (camp-conclave-cd camp) 8))
           (let ((msg (if completed-name
                          (format nil "IMPERIAL CONCLAVE BREAKTHROUGH! Mastered ~a (+~d Prog, +18L~a, -~dC)!"
                                  completed-name pgain
                                  (if scholar (format nil ", ~a +2 GUI/+6 Loy" (officer-name scholar)) "")
                                  ccost)
                          (format nil "IMPERIAL SCHOLAR CONCLAVE! ~a +~d Prog, +18L~a (-~dC)!"
                                  (d:tech-name td) pgain
                                  (if scholar (format nil ", ~a +2 GUI/+6 Loy" (officer-name scholar)) "")
                                  ccost))))
             (when (house-player-p h)
               (push msg (camp-dispatch camp)))
             (record-chronicle camp :tech msg)
             (values pgain msg completed-name))))))))

(defun grand-canal-cost (camp &optional house-id)
  "Return (values coin-cost stone-cost discounted-p) for RotK X Imperial Grand Canal & River Dike Corvee."
  (let* ((h (if house-id (find-house camp house-id) (player-house camp)))
         (hid (and h (house-id h)))
         (has-port (and hid (some #'city-port-p (house-cities camp hid))))
         (disc-p (and h (or (eq (house-culture-id h) :river-bureaucrats)
                            (house-has-tech-p h :grand-canals)
                            (house-has-tech-p h :terraced-granaries)
                            has-port))))
    (if disc-p (values 60 28 t) (values 80 40 nil))))

(defun proclaim-grand-canal-corvee (camp &optional house-id)
  "RotK X Imperial Grand Canal & River Dike Corvee Edict (-80C/-40S, or -60C/-28S for River Bureaucrats,
   Port holders, or Grand Canals/Terraced Granaries; 12-season CD persisted in v2 saves):
   permanently bridges up to 2 unbridged Commandery River hexes into Arched Moon Bridges, boosts unbesieged
   Port/River cities (or Capital) +18 Prod Bank, and activates 4 seasons of Grand Canal Grain Bounty
   (+15% Empire Grain harvest & +1 Supply Tether range across all Banners)."
  (let* ((h (if house-id (find-house camp house-id) (player-house camp)))
         (hid (and h (house-id h)))
         (cities (and h (house-cities camp hid)))
         (wm (camp-map camp)))
    (multiple-value-bind (ccost scost) (grand-canal-cost camp hid)
      (cond
        ((or (null h) (null cities))
         (values nil "Imperial Grand Canal Corvee requires at least one founded Commandery City."))
        ((and (house-player-p h) (plusp (camp-canal-cd camp)))
         (values nil (format nil "Imperial Grand Canal Corvee recovers in ~d season~:p." (camp-canal-cd camp))))
        ((or (< (house-coin h) ccost) (< (house-stone h) scost))
         (values nil (format nil "Imperial Grand Canal Corvee requires ~d Coin & ~d Stone." ccost scost)))
        (t
         (decf (house-coin h) ccost)
         (decf (house-stone h) scost)
         (let ((bridged 0)
               (boosted 0))
           ;; Permanently construct up to 2 Arched Moon Bridges on unbridged Commandery river hexes!
           (dolist (c cities)
             (when (< bridged 2)
               (w:do-hex-ring-within (hx wm (city-q c) (city-r c) 2)
                 (when (and (< bridged 2)
                            (eq (w:hex-terrain hx) :river)
                            (not (w:hex-bridge-p hx)))
                   (setf (w:hex-bridge-p hx) t)
                   (incf bridged)))))
           ;; Boost unbesieged Port/River cities (+18 Prod Bank; or Capital if inland)
           (dolist (c cities)
             (when (and (zerop (city-besieged-turns c)) (city-port-p c))
               (incf (city-prod-bank c) 18)
               (incf boosted)))
           (when (zerop boosted)
             (let ((cap (first cities)))
               (when (and cap (zerop (city-besieged-turns cap)))
                 (incf (city-prod-bank cap) 18)
                 (incf boosted))))
           (when (house-player-p h)
             (setf (camp-canal-cd camp) 12
                   (camp-canal-turns camp) 4))
           (when (or (plusp bridged) (house-player-p h))
             (refresh-supply-tethers camp :preserve-supply-p t))
           (let ((msg (format nil "GRAND CANAL CORVEE! ~a+4T +15% Grain/+1 Sup & +18P (~d Cit~:@p) (-~dC/-~dS)!"
                              (if (plusp bridged) (format nil "~d Moon Bridge~:p built, " bridged) "")
                              boosted ccost scost)))
             (when (house-player-p h)
               (push msg (camp-dispatch camp)))
             (record-chronicle camp :decree msg)
             (values (max 1 bridged) msg bridged))))))))

(defun imperial-sweep-cost (camp &optional house-id)
  "Return (values coin-cost disc-p) for the RotK X Imperial Censorate Counter-Intelligence Sweep Decree.
Marsh Starseers, Court Academy holders, or Signal Watchtowers / Mirror Optics pay 50 Coin (else 70 Coin)."
  (let* ((h (if house-id (find-house camp house-id) (player-house camp)))
         (hid (and h (house-id h)))
         (disc-p (and h (or (eq (house-culture-id h) :marsh-starseers)
                            (house-has-tech-p h :signal-watchtowers)
                            (house-has-tech-p h :mirror-optics)
                            (some #'city-academy-p (house-cities camp hid))))))
    (values (if disc-p 50 70) (not (null disc-p)))))

(defun launch-counter-spy-sweep (camp &optional house-id)
  "RotK X Imperial Censorate Counter-Intelligence Sweep (-50/-70 Coin, 10T CD):
Activates 4 seasons of +25% Imperial Counter-Spy Shield (cap 75%) across all player cities,
pierces radius-5 Fog of War around the nearest rival Commandery, grants +15 Lore, and trains
the highest-GUI Minister (+1 GUI, +6 Loyalty). Returns (values target-name-or-t msg)."
  (let* ((h (if house-id (find-house camp house-id) (player-house camp)))
         (hid (and h (house-id h)))
         (my-cities (and hid (house-cities camp hid))))
    (multiple-value-bind (ccost disc-p) (imperial-sweep-cost camp hid)
      (declare (ignore disc-p))
      (cond
        ((or (null h) (null my-cities))
         (values nil "Imperial Censorate Sweep requires at least one founded Commandery."))
        ((and (house-player-p h) (plusp (camp-sweep-cd camp)))
         (values nil (format nil "Imperial Censorate Sweep recovers in ~d season~:p." (camp-sweep-cd camp))))
        ((< (house-coin h) ccost)
         (values nil (format nil "Need ~d Coin to mobilize the Imperial Censorate Sweep." ccost)))
        (t
         (decf (house-coin h) ccost)
         (incf (house-lore h) 15)
         (when (house-player-p h)
           (setf (camp-sweep-cd camp) 10
                 (camp-sweep-turns camp) 4))
         (let* ((cap (first my-cities))
                (cq (city-q cap)) (cr (city-r cap))
                (target nil)
                (best-score 999999))
           (dolist (rc (camp-cities camp))
             (when (/= (city-house-id rc) hid)
               (let* ((d (w:hex-distance cq cr (city-q rc) (city-r rc)))
                      (war-p (eq (house-treaty-with camp hid (city-house-id rc)) :war))
                      (sc (- d (if war-p 12 0))))
                 (when (< sc best-score)
                   (setf best-score sc target rc)))))
           (when target
             (reveal-around camp hid (city-q target) (city-r target) 5))
           (let* ((cands (remove-if #'officer-captive-by (house-officers camp hid)))
                  (top-g (car (sort (copy-list cands) #'> :key #'officer-gui))))
             (when top-g
               (setf (officer-gui top-g) (min 99 (1+ (officer-gui top-g)))
                     (officer-loyalty top-g) (min 100 (+ (officer-loyalty top-g) 6))))
             (let ((msg (format nil "CENSORATE SWEEP! 4T +25% Spy Shield~a, +15L~a (-~dC)!"
                                (if target (format nil " · ~a scouted" (city-name target)) "")
                                (if top-g (format nil " · ~a +1 GUI" (officer-name top-g)) "")
                                ccost)))
               (when (house-player-p h)
                 (push msg (camp-dispatch camp)))
               (record-chronicle camp :decree msg)
               (values (if target (city-name target) t) msg)))))))))

(defun frontier-fortify-cost (camp &optional house-id)
  "Return (values coin-cost stone-cost disc-p) for the RotK X Imperial Frontier Wall & Bastion Corvee Decree.
Mountain Iron-Smiths, Iron deposit holders, or Signal Watchtowers / Bastion Doctrine pay 45C/24S (else 65C/35S)."
  (let* ((h (if house-id (find-house camp house-id) (player-house camp)))
         (hid (and h (house-id h)))
         (disc-p (and h (or (eq (house-culture-id h) :mountain-smiths)
                            (house-has-tech-p h :signal-watchtowers)
                            (house-has-tech-p h :bastion-doctrine)
                            (and hid (house-has-deposit-p camp hid :iron))))))
    (if disc-p
        (values 45 24 t)
        (values 65 35 nil))))

(defun proclaim-frontier-fortification (camp &optional house-id)
  "RotK X Imperial Frontier Wall & Bastion Corvee (-45/-65C, -24/-35S, 12T CD):
Selects the house's most exposed/lowest-wall Commandery (besieged first, then wall < 3, then nearest rival),
upgrades its Citadel Walls +1 up to Lv.3 (or +35 Prod Bank if already Lv.3), erects 1 free Frontier Watchtower
on an unimproved ring hex if none is nearby (activating the P261 Watchtower Beacon Chain!), grants +20 Prod
to all other unbesieged cities, and rallies garrisoned/adjacent Banners +10 Morale.
Returns (values city-name msg wall-upgraded-p tower-built-p)."
  (let* ((h (if house-id (find-house camp house-id) (player-house camp)))
         (hid (and h (house-id h)))
         (my-cities (and hid (house-cities camp hid)))
         (wm (camp-map camp)))
    (multiple-value-bind (ccost scost disc-p) (frontier-fortify-cost camp hid)
      (declare (ignore disc-p))
      (cond
        ((or (null h) (null my-cities))
         (values nil "Frontier Wall Corvee requires at least one founded Commandery."))
        ((and (house-player-p h) (plusp (camp-fortify-cd camp)))
         (values nil (format nil "Imperial Frontier Wall Corvee recovers in ~d season~:p." (camp-fortify-cd camp))))
        ((or (< (house-coin h) ccost) (< (house-stone h) scost))
         (values nil (format nil "Need ~d Coin and ~d Stone to mobilize Frontier Wall Corvee." ccost scost)))
        (t
         (decf (house-coin h) ccost)
         (decf (house-stone h) scost)
         (when (house-player-p h)
           (setf (camp-fortify-cd camp) 12))
         (let ((target nil) (best-pri -999999))
           (dolist (c my-cities)
             (let ((near-foe 99))
               (dolist (rc (camp-cities camp))
                 (when (/= (city-house-id rc) hid)
                   (let ((d (w:hex-distance (city-q c) (city-r c) (city-q rc) (city-r rc))))
                     (when (< d near-foe) (setf near-foe d)))))
               (let ((pri (+ (if (plusp (city-besieged-turns c)) 500 0)
                             (* 120 (max 0 (- 3 (city-wall-level c))))
                             (- near-foe))))
                 (when (> pri best-pri)
                   (setf best-pri pri target c)))))
           (let ((upgraded-p nil)
                 (tower-p nil)
                 (rallied 0))
             (if (< (city-wall-level target) 3)
                 (progn (incf (city-wall-level target)) (setf upgraded-p t))
                 (incf (city-prod-bank target) 35))
             ;; Erect 1 free Watchtower inside ring-2 if target doesn't already have a Watchtower Beacon!
             (unless (hex-watchtower-beacon-p camp hid (city-q target) (city-r target))
               (block place-wt
                 (w:do-hex-ring-within (hx wm (city-q target) (city-r target) 2)
                   (when (and (not (and (= (w:hex-q hx) (city-q target)) (= (w:hex-r hx) (city-r target))))
                              (null (w:hex-improvement hx))
                              (member (w:hex-terrain hx) '(:hill :plain :forest)))
                     (setf (w:hex-improvement hx) :watchtower
                           (w:hex-owner hx) hid
                           tower-p t)
                     (when (house-player-p h)
                       (reveal-around camp hid (w:hex-q hx) (w:hex-r hx) 5))
                     (return-from place-wt nil)))))
             ;; +20 Prod Bank across other unbesieged cities
             (dolist (c my-cities)
               (when (and (not (eq c target)) (zerop (city-besieged-turns c)))
                 (incf (city-prod-bank c) 20)))
             ;; +10 Morale to Banners defending near any friendly city
             (dolist (a (house-armies camp hid))
               (when (and (eq (army-kind a) :banner)
                          (some (lambda (c) (<= (w:hex-distance (army-q a) (army-r a) (city-q c) (city-r c)) 2))
                                my-cities))
                 (setf (army-morale a) (min 100 (+ (army-morale a) 10)))
                 (incf rallied)))
             (let ((msg (format nil "FRONTIER WALL CORVEE! ~a ~a~a · ~d Banner~:p +10 Mor (-~dC/-~dS)!"
                                (city-name target)
                                (if upgraded-p (format nil "Walls -> Lv.~d" (city-wall-level target)) "Bastion +35P")
                                (if tower-p " + Beacon Watchtower" "")
                                rallied ccost scost)))
               (when (house-player-p h)
                 (push msg (camp-dispatch camp)))
               (record-chronicle camp :decree msg)
               (values (city-name target) msg upgraded-p tower-p)))))))))

(defun imperial-market-rates (camp &optional house-id)
  "Return (values buy-coin-cost buy-grain-gain sell-grain-cost sell-coin-gain) for the RotK X seasonal Rice Exchange:
   Autumn harvest yields cheap Grain (+105G/-60C); Winter frost yields premium Coin (+80C/-90G)."
  (let* ((season (camp-season camp))
         (h (if house-id (find-house camp house-id) (player-house camp)))
         (hid (and h (house-id h)))
         (silk-bonus (if (and h (or (house-has-tech-p h :salt-monopoly)
                                    (and hid (house-has-deposit-p camp hid :salt-silk))))
                         10 0))
         (buy-g (case season (:autumn 105) (:winter 75) (t 90)))
         (sell-c (+ (case season (:winter 80) (:autumn 55) (t 65)) silk-bonus)))
    (values 60 buy-g 90 sell-c)))

(defun trade-imperial-market (camp mode &optional house-id)
  "Execute a RotK X Imperial Rice & Coin Broker exchange (:buy-grain or :sell-grain)."
  (let* ((h (if house-id (find-house camp house-id) (player-house camp)))
         (hid (and h (house-id h))))
    (cond
      ((or (null h) (not (house-has-cities-p camp hid)))
       (values nil "Imperial Rice Exchange requires at least one founded Commandery City."))
      (t
       (multiple-value-bind (buy-c buy-g sell-g sell-c) (imperial-market-rates camp hid)
         (case mode
           (:buy-grain
            (if (< (house-coin h) buy-c)
                (values nil (format nil "Need ~d Coin to purchase ~d Grain from Imperial Rice Brokers." buy-c buy-g))
                (progn
                  (decf (house-coin h) buy-c)
                  (incf (house-grain h) buy-g)
                  (values t (format nil "RICE BROKER: Purchased +~d Grain for -~d Coin (~a rate)!"
                                    buy-g buy-c (d:season-label (camp-season camp)))))))
           (:sell-grain
            (if (< (house-grain h) sell-g)
                (values nil (format nil "Need ~d Grain to sell to Imperial Rice Brokers for +~d Coin." sell-g sell-c))
                (progn
                  (decf (house-grain h) sell-g)
                  (incf (house-coin h) sell-c)
                  (values t (format nil "RICE BROKER: Sold -~d Grain for +~d Coin (~a rate)!"
                                    sell-g sell-c (d:season-label (camp-season camp)))))))
           (t (values nil "Unknown Imperial Market order."))))))))

(defun demand-vassalage (camp rival-id)
  "Demand Vassalage submission from a weakened Rival (<= 1 city when player holds >= 3 cities)."
  (let* ((ph (player-house camp)) (pid (house-id ph))
         (rh (find-house camp rival-id))
         (my-c (length (house-cities camp pid)))
         (rc   (length (house-cities camp rival-id))))
    (when (and ph rh (not (eql pid rival-id))
               (not (eq (house-treaty-with camp pid rival-id) :vassal))
               (>= my-c 3) (<= rc 1))
      (set-treaty camp pid rival-id :vassal)
      (record-chronicle camp :decree (format nil "~a knelt in Vassalage before your throne!" (house-name rh)))
      t)))

(defun propose-alliance (camp rival-id)
  "Spend 120 Coin to forge a formal Imperial Alliance with a Peaceful/Trading rival (grants shared vision & siege relief)."
  (let* ((ph (player-house camp)) (pid (house-id ph))
         (rh (find-house camp rival-id))
         (tr (and ph rh (house-treaty-with camp pid rival-id))))
    (when (and ph rh (not (eql pid rival-id))
               (member tr '(:peace :trade))
               (>= (house-coin ph) 120)
               (or (house-has-tech-p ph :diplomatic-envoys) (eq tr :trade)))
      (decf (house-coin ph) 120)
      (set-treaty camp pid rival-id :alliance)
      (dolist (c (house-cities camp rival-id))
        (reveal-around camp pid (city-q c) (city-r c) 4))
      (let ((amsg (format nil "IMPERIAL ALLIANCE! ~a swore mutual defense & shared scouting (-120 Coin)!" (house-name rh))))
        (push amsg (camp-dispatch camp))
        (record-chronicle camp :decree amsg))
      t)))

(defun royal-marriage-pact (camp rival-id)
  "RotK X Royal Marriage & Dynastic Kinship Pact (-140 Coin): requires Peace/Trade/Alliance with a living
Rival House not yet linked by kinship. Elevates treaty to :alliance (Mutual Defense & shared vision),
awards +35 Lore, +6 Loyalty to all player officers, and welcomes a high-STW/GUI Royal Consort Envoy
into the player's Mortal Court. Returns (values consort-officer msg)."
  (let* ((ph (player-house camp))
         (pid (and ph (house-id ph)))
         (rh (find-house camp rival-id))
         (tr (and ph rh (house-treaty-with camp pid rival-id))))
    (cond
      ((or (null ph) (null rh) (eql pid rival-id))
       (values nil "Select a Rival House to propose a Royal Marriage."))
      ((not (house-has-cities-p camp rival-id))
       (values nil (format nil "~a holds no seat for a Royal Marriage." (house-name rh))))
      ((eq tr :war)
       (values nil (format nil "Cannot seal a Royal Marriage while at WAR with ~a!" (house-name rh))))
      ((member rival-id (house-kinship-ids ph))
       (values nil (format nil "Royal Kinship is already sealed with ~a." (house-name rh))))
      ((< (house-coin ph) 140)
       (values nil "Need 140 Coin for Imperial Betrothal Gifts & Banquet."))
      (t
       (decf (house-coin ph) 140)
       (incf (house-lore ph) 35)
       (pushnew rival-id (house-kinship-ids ph))
       (pushnew pid (house-kinship-ids rh))
       (unless (member tr '(:alliance :vassal))
         (set-treaty camp pid rival-id :alliance))
       (dolist (c (house-cities camp rival-id))
         (reveal-around camp pid (city-q c) (city-r c) 4))
       (dolist (o (house-officers camp pid))
         (setf (officer-loyalty o) (min 100 (+ (officer-loyalty o) 6))))
       (let* ((rng (camp-rng camp))
              (surnames '("Lady Sun" "Lady Zhen" "Lady Cai" "Lady Qiao" "Consort Wu" "Consort Lin" "Princess Zhao" "Princess Yan"))
              (cname (d:rng-pick rng surnames))
              (traits (case (house-culture-id rh)
                        (:steppe-horselords '(:shock-rider :disciplined))
                        (:mountain-smiths   '(:master-builder :iron-wall))
                        (:marsh-starseers   '(:omen-reader :wind-caller))
                        (t                  '(:master-builder :river-rat))))
              (consort (make-officer
                        :id (fresh-id camp)
                        :name cname
                        :house-id pid
                        :age (d:rng-range rng 22 27)
                        :max-age (d:rng-range rng 68 78)
                        :cmd (d:rng-range rng 68 76)
                        :val (d:rng-range rng 62 72)
                        :gui (d:rng-range rng 81 89)
                        :stw (d:rng-range rng 83 91)
                        :loyalty 94
                        :ambition 18
                        :traits traits
                        :bust-seed (d:rng-range rng 100 99999))))
         (push consort (camp-officers camp))
         (let ((msg (format nil "ROYAL MARRIAGE! ~a joined Court from ~a! Alliance sealed, +35 Lore & +6 Court Loyalty!"
                            cname (house-name rh))))
           (push msg (camp-dispatch camp))
           (record-chronicle camp :decree msg)
           (values consort msg)))))))

(defun call-ally-to-war (camp ally-id)
  "Spend 60 Coin to summon a Sworn Ally into WAR against all living rivals currently at war with the Player."
  (let* ((ph (player-house camp))
         (pid (and ph (house-id ph)))
         (ah (find-house camp ally-id))
         (tr (and ph ah (house-treaty-with camp pid ally-id))))
    (cond
      ((or (null ph) (null ah) (not (member tr '(:alliance :vassal))))
       (values nil "Call to Arms requires a Sworn Alliance or Vassal."))
      ((< (house-coin ph) 60)
       (values nil "Need 60 Coin to dispatch Imperial Coalition Summons."))
      (t
       (let ((joined nil))
         (dolist (foe (camp-houses camp))
           (let ((fid (house-id foe)))
             (when (and (not (= fid pid)) (not (= fid ally-id))
                        (house-has-cities-p camp fid)
                        (eq (house-treaty-with camp pid fid) :war)
                        (not (eq (house-treaty-with camp ally-id fid) :war)))
               (set-treaty camp ally-id fid :war)
               (push (house-name foe) joined))))
         (if (null joined)
             (values nil (format nil "~a is already fighting all your active enemies (or you are at peace)." (house-name ah)))
             (progn
               (decf (house-coin ph) 60)
               (let ((msg (format nil "COALITION RALLIED! ~a answered your summons against ~{~a~^, ~} (-60C)!"
                                  (house-name ah) (nreverse joined))))
                 (push msg (camp-dispatch camp))
                 (record-chronicle camp :war msg)
                 (values (length joined) msg)))))))))

(defun integrate-vassal (camp vassal-id)
  "Peacefully absorb a loyal Vassal House (1-2 cities) into the Player's Dynasty for 200 Coin."
  (let* ((ph (player-house camp))
         (pid (and ph (house-id ph)))
         (vh (find-house camp vassal-id))
         (tr (and ph vh (house-treaty-with camp pid vassal-id)))
         (vcities (and vh (house-cities camp vassal-id))))
    (cond
      ((or (null ph) (null vh) (not (eq tr :vassal)))
       (values nil "Peaceful Integration requires a Vassal House."))
      ((or (null vcities) (> (length vcities) 2))
       (values nil "Vassal must hold 1-2 cities to integrate peacefully."))
      ((< (house-coin ph) 200)
       (values nil "Need 200 Coin to charter Peaceful Vassal Integration."))
      (t
       (decf (house-coin ph) 200)
       (let ((c-cnt 0) (o-cnt 0) (wm (camp-map camp)))
         (dolist (c vcities)
           (incf c-cnt)
           (setf (city-house-id c) pid
                 (city-wonder-turns c) 0)
           (w:do-hex-ring-within (hx wm (city-q c) (city-r c) 2)
             (when (eql (w:hex-owner hx) vassal-id)
               (setf (w:hex-owner hx) pid (w:hex-city-id hx) (city-id c))))
           (claim-commandery camp c))
         (dolist (a (house-armies camp vassal-id))
           (setf (army-house-id a) pid))
         (dolist (o (house-officers camp vassal-id))
           (unless (officer-captive-by o)
             (incf o-cnt)
             (setf (officer-house-id o) pid
                   (officer-loyalty o) (max 78 (officer-loyalty o)))))
         (dolist (rid (copy-list (house-relics vh)))
           (pushnew rid (house-relics ph))
           (setf (house-relics vh) (remove rid (house-relics vh))))
         (refresh-supply-tethers camp)
         (let ((msg (format nil "VASSAL INTEGRATED! ~a merged ~d cit~@p & ~d officer~p into your Throne (-200C)!"
                            (house-name vh) c-cnt c-cnt o-cnt o-cnt)))
           (push msg (camp-dispatch camp))
           (record-chronicle camp :city msg)
           (values c-cnt msg)))))))

(defun house-warlord-personality (camp h)
  "Deterministically derive a RotK Warlord Personality Archetype for house H from campaign seed, house-id & culture.
Returns (values archetype-kw title short-tag summary)."
  (let* ((bias (case (house-culture-id h)
                 (:steppe-horselords 0)
                 (:mountain-smiths   1)
                 (:marsh-starseers   2)
                 (t                  3)))
         (h32 (logand #xffffffff (logxor (logand #xffffffff (* (house-id h) 2654435761))
                                         (logand #xffffffff (* (camp-seed camp) 2246822519))
                                         (logand #xffffffff (* bias 3266489917)))))
         (roll (logand 3 (ash h32 -16))))
    (ecase roll
      (0 (values :conqueror "Warlord Conqueror" "CONQ" "Aggressive raids · Resists tribute · Seeks Hegemony"))
      (1 (values :fortifier "Iron Warden"       "WARD" "Builds Frontier Forts & high walls · Stubborn siege defense"))
      (2 (values :schemer   "Court Schemer"     "SCHM" "Favors coalitions & ambushes · Pragmatic peace accords"))
      (3 (values :merchant  "Silk Magnate"      "MAGN" "Pursues Trade Pacts & Granaries · Yields tribute cleanly")))))

(defun demand-tribute (camp rival-id)
  "Demand 100 Coin Tribute from a Vassal or outnumbered Rival. Returns :paid, :refused, or :war."
  (let* ((ph (player-house camp)) (pid (house-id ph))
         (rh (find-house camp rival-id))
         (tr (and ph rh (house-treaty-with camp pid rival-id))))
    (when (and ph rh (not (eql pid rival-id)) (not (member tr '(:war :alliance))))
      (let ((my-c (length (house-cities camp pid)))
            (rc   (length (house-cities camp rival-id)))
            (pers (nth-value 0 (house-warlord-personality camp rh))))
        (cond
          ((or (eq tr :vassal) (> my-c rc) (and (eq pers :merchant) (>= my-c rc)))
           (incf (house-coin ph) 100)
           (when (eq tr :trade) (set-treaty camp pid rival-id :peace))
           (let ((tmsg (format nil "TRIBUTE RECEIVED! ~a dispatched +100 Coin to your treasury." (house-name rh))))
             (push tmsg (camp-dispatch camp))
             (record-chronicle camp :decree tmsg))
           :paid)
          ((or (eq pers :conqueror) (member (house-culture-id rh) '(:steppe-horselords :mountain-smiths)))
           (set-treaty camp pid rival-id :war)
           (let ((wmsg (format nil "DEFIANCE! ~a answered your tribute demand with WAR!" (house-name rh))))
             (push wmsg (camp-dispatch camp))
             (record-chronicle camp :war wmsg))
           :war)
          (t :refused))))))

(defun negotiate-reparations-peace (camp rival-id)
  "Force a Civ II / RotK War Reparations Peace Accord with a rival at :war when player holds
military or territorial leverage (adjusted by Rival Warlord Personality: Silk Magnates yield at 80%
power; Warlord Conquerors demand 105% power or superior cities). Returns (values coin-gain msg)."
  (let* ((ph (player-house camp)) (pid (and ph (house-id ph)))
         (rh (find-house camp rival-id))
         (tr (and ph rh (house-treaty-with camp pid rival-id))))
    (cond
      ((or (null ph) (null rh) (eql pid rival-id))
       (values nil "Select a Rival House to negotiate War Reparations."))
      ((not (eq tr :war))
       (values nil (format nil "War Reparations requires active WAR with ~a." (house-name rh))))
      (t
       (let* ((r-c (count-house-cities camp rival-id))
              (my-c (count-house-cities camp pid))
              (my-pwr (house-military-power camp pid))
              (r-pwr (house-military-power camp rival-id))
              (pers (nth-value 0 (house-warlord-personality camp rh)))
              (pwr-num (case pers (:merchant 8) (:conqueror 105) (t 9)))
              (pwr-den (case pers (:conqueror 100) (t 10))))
         (cond
           ((zerop r-c)
            (values nil (format nil "~a holds no commanderies to pay reparations." (house-name rh))))
           ((or (>= my-pwr (floor (* r-pwr pwr-num) pwr-den)) (>= my-c r-c))
            (let ((coin-gain  (min 180 (+ 80 (* 20 (min 5 r-c)))))
                  (grain-gain (min 100 (+ 40 (* 15 (min 4 r-c)))))
                  (lore-gain  15))
              (set-treaty camp pid rival-id :peace)
              (incf (house-coin ph) coin-gain)
              (incf (house-grain ph) grain-gain)
              (incf (house-lore ph) lore-gain)
              (decf (house-coin rh) (min (house-coin rh) (floor coin-gain 2)))
              (let ((msg (format nil "WAR REPARATIONS! ~a signed Peace & paid +~dC +~dG +~dL indemnity!"
                                 (house-name rh) coin-gain grain-gain lore-gain)))
                (push msg (camp-dispatch camp))
                (record-chronicle camp :decree msg)
                (values coin-gain msg))))
           (t
            (values nil (format nil "~a (~a) refuses Reparations (Power ~d vs your ~d)!"
                                (house-name rh) (nth-value 1 (house-warlord-personality camp rh)) r-pwr my-pwr)))))))))

(defun dispatch-spy-rumor (camp rival-id)
  "Spend 90 Coin to send your highest-Guile Spymaster to sow rumors in a RIVAL-ID commandery,
scouting radius-4 vision, eroding Governor Loyalty (-18), and triggering City Defection if Loyalty < 32
on a multi-city rival. Returns (values status message) where status is :defected, :subverted, :failed, or NIL."
  (let* ((ph (player-house camp)) (pid (house-id ph))
         (rh (find-house camp rival-id))
         (rcities (and rh (house-cities camp rival-id)))
         (my-offs (house-officers camp pid)))
    (when (and ph rh (not (eql pid rival-id)) (>= (house-coin ph) 90) rcities my-offs)
      (let* ((spy (car (sort (copy-list my-offs) #'>
                             :key (lambda (o)
                                    (+ (officer-gui o)
                                       (if (or (member :ambusher (officer-traits o))
                                               (member :omen-reader (officer-traits o))) 12 0))))))
             ;; Target the rival's most disloyal governed city!
             (tgt-c (car (sort (copy-list rcities) #'<
                               :key (lambda (ct)
                                      (let ((g (and (city-governor-id ct) (find-officer camp (city-governor-id ct)))))
                                        (if g (officer-loyalty g) 85))))))
             (gov (and tgt-c (city-governor-id tgt-c) (find-officer camp (city-governor-id tgt-c))))
             (gov-loy (if gov (officer-loyalty gov) 75))
             (trait-b (if (or (member :ambusher (officer-traits spy))
                              (member :omen-reader (officer-traits spy))) 10 0))
             (shield (city-counter-spy-strength camp tgt-c))
             (chance (max 12 (min 88 (+ 38 (floor (officer-gui spy) 2) trait-b (- (floor gov-loy 4)) (- shield))))))
        (decf (house-coin ph) 90)
        (if (d:rng-chance (camp-rng camp) chance)
            (progn
              (reveal-around camp pid (city-q tgt-c) (city-r tgt-c) 4)
              (when gov (setf (officer-loyalty gov) (max 12 (- (officer-loyalty gov) 18))))
              (if (and gov (< (officer-loyalty gov) 32) (> (length rcities) 1))
                  (let ((dmsg (format nil "CITY DEFECTED! Spymaster ~a subverted Gov. ~a — ~a raised your Banner!"
                                      (officer-name spy) (officer-name gov) (city-name tgt-c))))
                    (setf (city-house-id tgt-c) pid
                          (city-wonder-turns tgt-c) 0
                          (officer-house-id gov) pid
                          (officer-loyalty gov) 72)
                    (w:do-hex-ring-within (hx (camp-map camp) (city-q tgt-c) (city-r tgt-c) 2)
                      (when (eql (w:hex-owner hx) rival-id)
                        (setf (w:hex-owner hx) pid (w:hex-city-id hx) (city-id tgt-c))))
                    (claim-commandery camp tgt-c)
                    (refresh-supply-tethers camp)
                    (push dmsg (camp-dispatch camp))
                    (record-chronicle camp :city dmsg)
                    (values :defected dmsg))
                  (let ((smsg (format nil "SPY INTRIGUE! ~a sowed rumors in ~a (Gov. Loy -> ~d%) & scouted walls!"
                                      (officer-name spy) (city-name tgt-c)
                                      (if gov (officer-loyalty gov) (max 12 (- gov-loy 18))))))
                    (push smsg (camp-dispatch camp))
                    (record-chronicle camp :decree smsg)
                    (values :subverted smsg))))
            (if (>= shield 20)
                (let ((imsg (format nil "SPY INTERCEPTED! ~a's Counter-Spy Shield (-~d%) caught ~a's agents (+45C ransom to ~a)!"
                                    (city-name tgt-c) shield (officer-name spy) (house-name rh))))
                  (incf (house-coin rh) 45)
                  (when gov (setf (officer-loyalty gov) (min 100 (+ (officer-loyalty gov) 5))))
                  (push imsg (camp-dispatch camp))
                  (record-chronicle camp :decree imsg)
                  (values :intercepted imsg))
                (let ((fmsg (format nil "Spymaster ~a slipped out of ~a quietly; rumors failed to take root."
                                    (officer-name spy) (city-name tgt-c))))
                  (push fmsg (camp-dispatch camp))
                  (values :failed fmsg))))))))

(defun recruit-regional-officer (camp city-id)
  (let* ((c (find-city camp city-id))
         (h (and c (find-house camp (city-house-id c)))))
    (when (and c h (>= (house-coin h) 80))
      (decf (house-coin h) 80)
      (let* ((acad-p (city-academy-p c))
             (o (spawn-officer camp (house-id h) :role (if acad-p :astrologer :general))))
        ;; Physical Court Academy graduates Imperial Laureates (+7 stats, +6 loyalty, guaranteed 2nd distinct trait!)
        (when acad-p
          (setf (officer-cmd o) (min 96 (+ (officer-cmd o) 7))
                (officer-val o) (min 96 (+ (officer-val o) 7))
                (officer-gui o) (min 96 (+ (officer-gui o) 7))
                (officer-stw o) (min 96 (+ (officer-stw o) 7))
                (officer-loyalty o) (min 96 (+ (officer-loyalty o) 6)))
          (when (< (length (officer-traits o)) 2)
            (let ((pool (remove-if (lambda (tr) (member tr (officer-traits o)))
                                   '(:omen-reader :disciplined :siege-master :river-rat
                                     :iron-wall :shock-rider :ambusher :logistician))))
              (when pool
                (push (d:rng-pick (camp-rng camp) pool) (officer-traits o))))))
        (when (house-has-tech-p h :regional-academies)
          (setf (officer-cmd o) (min 96 (+ (officer-cmd o) 8))
                (officer-val o) (min 96 (+ (officer-val o) 8))
                (officer-gui o) (min 96 (+ (officer-gui o) 8))
                (officer-stw o) (min 96 (+ (officer-stw o) 8))))
        (let ((msg (if acad-p
                       (format nil "ACADEMY LAUREATE! ~a (C~d V~d G~d S~d · 2 Traits) graduated from ~a Academy!"
                               (officer-name o) (officer-cmd o) (officer-val o) (officer-gui o) (officer-stw o) (city-name c))
                       (format nil "Recruited ~a (CMD ~d · VAL ~d · GUI ~d · STW ~d) at ~a."
                               (officer-name o) (officer-cmd o) (officer-val o) (officer-gui o) (officer-stw o) (city-name c)))))
          (push msg (camp-dispatch camp))
          (when (and acad-p (house-player-p h))
            (record-chronicle camp :court msg)))
        o))))

(defun resolve-captive (camp officer-id decision)
  (let* ((o (find-officer camp officer-id))
         (captor-id (and o (officer-captive-by o)))
         (captor (and captor-id (find-house camp captor-id))))
    (when (and o captor)
      ;; Cipher Translation tech: interrogating captives reveals Lost Archive nodes!
      (when (and (house-has-tech-p captor :scholar-interrogation) (member decision '(:recruit :ransom)))
        (let ((undisc (remove-if (lambda (td) (member (d:tech-id td) (house-discovered-archives captor))) d:*archive-techs*)))
          (when undisc
            (let ((rev (d:rng-pick (camp-rng camp) undisc)))
              (pushnew (d:tech-id rev) (house-discovered-archives captor))
              (when (house-player-p captor)
                (push (format nil "Cipher Translation! Interrogation of ~a revealed Lost Archive: ~a!"
                              (officer-name o) (d:tech-name rev))
                      (camp-dispatch camp)))))))
      (ecase decision
        (:recruit
         (setf (officer-house-id o) captor-id (officer-captive-by o) nil
               (officer-loyalty o) (if (house-has-tech-p captor :officer-stipends) 68 58))
         (push (format nil "~a swore fealty to ~a!" (officer-name o) (house-name captor)) (camp-dispatch camp)))
        (:ransom
         (incf (house-coin captor) 180)
         (setf (officer-captive-by o) nil)
         (push (format nil "Ransomed ~a for +180 Coin." (officer-name o)) (camp-dispatch camp)))
        (:release
         (let* ((ohid (officer-house-id o))
                (oh (find-house camp ohid))
                (tr (and oh (house-treaty-with camp captor-id ohid)))
                (new-tr (cond ((eq tr :war) :peace) ((eq tr :peace) :trade) (t nil))))
           (setf (officer-captive-by o) nil)
           (incf (house-lore captor) 35)
           (dolist (fo (house-officers camp captor-id))
             (setf (officer-loyalty fo) (min 100 (+ (officer-loyalty fo) 5))))
           (when (and oh new-tr)
             (set-treaty camp captor-id ohid new-tr))
           (let ((rmsg (format nil "MAGNANIMOUS RELEASE! Freed ~a to ~a (+35 Lore, +5 Court Loy~a)!"
                               (officer-name o) (if oh (house-name oh) "their clan")
                               (if new-tr (format nil ", ~a Signed" (string-capitalize (symbol-name new-tr))) ""))))
             (push rmsg (camp-dispatch camp))
             (when (house-player-p captor) (record-chronicle camp :diplo rmsg))
             rmsg)))
        (:interrogate
         (let* ((has-sage (or (house-has-tech-p captor :scholar-interrogation)
                              (some (lambda (fo) (>= (officer-gui fo) 75)) (house-officers camp captor-id))))
                (undisc (remove-if (lambda (td)
                                     (or (eq (d:tech-id td) :crown-of-silent-star)
                                         (member (d:tech-id td) (house-discovered-archives captor))))
                                   d:*archive-techs*)))
           (unless has-sage
             (return-from resolve-captive nil))
           (incf (house-lore captor) 40)
           (setf (officer-captive-by o) nil)
           (if undisc
               (let* ((rev (d:rng-pick (camp-rng camp) undisc))
                      (imsg (format nil "CIPHER TRANSLATED! Interrogating ~a revealed Lost Archive: ~a (+40 Lore)!"
                                    (officer-name o) (d:tech-name rev))))
                 (pushnew (d:tech-id rev) (house-discovered-archives captor))
                 (push imsg (camp-dispatch camp))
                 (record-chronicle camp :archive imsg)
                 (d:tech-name rev))
               (let ((imsg (format nil "Interrogated ~a for ancient cipher charts (+40 Lore)." (officer-name o))))
                 (push imsg (camp-dispatch camp))
                 "Cipher Charts (+40 Lore)"))))
        (:imprison
         (push (format nil "~a remains held in the citadel." (officer-name o)) (camp-dispatch camp)))
        (:execute
         (setf (camp-officers camp) (remove o (camp-officers camp)))
         (dolist (fo (house-officers camp captor-id))
           (decf (officer-loyalty fo) 3))
         (push (format nil "Executed captive ~a. Humane officers lose -3 Loyalty." (officer-name o)) (camp-dispatch camp))
         t)))))

;;; ==================== GOVERNOR & AI AUTONOMY ====================
(defun pick-tile-for-build (camp c build-id)
  "Zero-alloc selection of the first valid commandery tile for BUILD-ID in exact HEX-RING-WITHIN order."
  (let ((wm (camp-map camp))
        (cid (city-id c))
        (cq (city-q c))
        (cr (city-r c)))
    (w:do-hex-ring-within (hx wm cq cr 2)
      (when (and (eql (w:hex-city-id hx) cid)
                 (not (and (= (w:hex-q hx) cq) (= (w:hex-r hx) cr)))
                 (null (w:hex-improvement hx))
                 (case build-id
                   (:terraced-farm (eq (w:hex-terrain hx) :plain))
                   (:iron-mine (member (w:hex-terrain hx) '(:hill :mountain)))
                   (:river-port
                    (block adj-w
                      (w:do-hex-neighbors (nq nr wm (w:hex-q hx) (w:hex-r hx))
                        (when (member (w:hex-terrain (w:hex-at wm nq nr)) '(:river :sea))
                          (return-from adj-w t)))))
                   (t (member (w:hex-terrain hx) '(:plain :hill :forest)))))
        (return-from pick-tile-for-build hx)))))

(defun predict-governor-build (camp c)
  "Purely evaluate the delegated Governor's S-expression Mandate (custom or built-in) and return next build-id."
  (when (and c (city-governor-id c))
    (let* ((h (find-house camp (city-house-id c)))
           (enemy-dist (loop for a in (camp-armies camp)
                             when (not (eql (army-house-id a) (house-id h)))
                               minimize (w:hex-distance (city-q c) (city-r c) (army-q a) (army-r a)) into best
                             finally (return (if (> best 0) best nil))))
           (enemy-near (and enemy-dist (<= enemy-dist 4)))
           (custom (doc:find-custom-mandate-rules (city-mandate c))))
      (or (and custom
               (doc:eval-mandate-rules custom
                                       :grain (house-grain h)
                                       :granary-p (city-granary-p c)
                                       :academy-p (city-academy-p c)
                                       :port-p (city-port-p c)
                                       :wall-level (city-wall-level c)
                                       :season (camp-season camp)
                                       :enemy-dist enemy-dist))
          (ecase (city-mandate c)
            (:grow
             (cond ((< (house-grain h) 180) :terraced-farm)
                   ((not (city-granary-p c)) :granary)
                   ((not (city-academy-p c)) :academy)
                   (t :stone-road)))
            (:fortify
             (cond ((< (house-grain h) 140) :terraced-farm)
                   ((and (eq (camp-season camp) :autumn) (< (city-wall-level c) 2)) :citadel-walls)
                   (enemy-near :levy-infantry)
                   (t :watchtower)))
            (:supply-hub
             (cond ((not (city-port-p c)) :river-port)
                   ((not (city-granary-p c)) :granary)
                   (t :terraced-farm)))
            (:frontier-war
             (if enemy-near :levy-cavalry :levy-siege)))))))

(defun run-governor-mandate (camp c)
  "Evaluate delegated Governor's S-expression Mandate policy (custom or built-in) when queue is empty."
  (when (and (city-governor-id c) (null (city-queue c)))
    (let ((pick (predict-governor-build camp c)))
      (when pick
        (let ((tile (when (member pick '(:terraced-farm :iron-mine :stone-road :river-port :watchtower :frontier-fort))
                      (pick-tile-for-build camp c pick))))
          (queue-city-build camp (city-id c) pick (and tile (w:hex-q tile)) (and tile (w:hex-r tile))))))))

(declaim (type (simple-array t (32)) *turn-bandits* *turn-monoliths*))
(defparameter *turn-bandits*   (make-array 32 :initial-element nil))
(defparameter *turn-monoliths* (make-array 32 :initial-element nil))

(defun run-rival-ai (camp h &optional bandit-n mono-n)
  "Procedural cultural WeGo AI: settles frontier cities, builds culture-themed armies & ports,
   conducts continental diplomacy/warfare, relieves sieges, and contests Ancient Monoliths."
  (let* ((hid (house-id h))
         (wm (camp-map camp))
         (rng (camp-rng camp))
         (cdef (d:find-culture (house-culture-id h)))
         (cid (house-culture-id h))
         (cities (house-cities camp hid))
         (armies (house-armies camp hid))
         (banners (remove-if-not (lambda (a) (eq (army-kind a) :banner)) armies))
         (settlers (remove-if-not (lambda (a) (eq (army-kind a) :settler)) armies)))
    ;; 1. Cultural Rival Diplomacy: bold houses declare war on nearby exposed rivals (or player after Turn 16)
    (when (and (>= (camp-turn camp) 12) (= (mod (+ (camp-turn camp) hid) 7) 0) cities)
      (let* ((my-c (first cities))
             (others (remove-if (lambda (oh)
                                  (or (eql (house-id oh) hid)
                                      (null (house-cities camp (house-id oh)))
                                      (and (house-player-p oh) (< (camp-turn camp) 16))))
                                (camp-houses camp)))
             (nearest (car (sort (copy-list others) #'<
                                 :key (lambda (oh)
                                        (let ((oc (first (house-cities camp (house-id oh)))))
                                          (w:hex-distance (city-q my-c) (city-r my-c) (city-q oc) (city-r oc))))))))
        (when nearest
          (let* ((oid (house-id nearest))
                 (tr (house-treaty-with camp hid oid))
                 (agg (case cid (:steppe-horselords 48) (:mountain-smiths 36) (:marsh-starseers 28) (t 24))))
            (cond
              ((and (eq tr :peace) (>= (length banners) 2) (d:rng-chance rng agg))
               (set-treaty camp hid oid :war)
               (when (house-player-p nearest)
                 (push (format nil "WAR DECLARED! ~a (~a) mobilized banners against your frontier!"
                               (house-name h) (d:culture-name cdef))
                       (camp-dispatch camp))))
              ((and (eq tr :war) (null banners) (d:rng-chance rng 45))
               (set-treaty camp hid oid :peace)))))))

    ;; 2. Settler Expansion: rival settlers march to unclaimed valleys and found frontier cities!
    (dolist (sa (copy-list settlers))
      (let ((near-c (some (lambda (c) (< (w:hex-distance (army-q sa) (army-r sa) (city-q c) (city-r c)) 5))
                          (camp-cities camp))))
        (if (or (null cities) (not near-c))
            (found-city camp (army-id sa))
            (when (null (army-target-q sa))
              (let ((spot (w:find-good-start-hex wm (mapcar (lambda (c) (cons (city-q c) (city-r c))) (camp-cities camp)) :min-dist 5)))
                (when spot (order-army-march camp (army-id sa) (car spot) (cdr spot))))))))

    ;; 3. Cultural City Production Queues (expand to 4-5 cities, fortify, build ports, levy armies, Wonder!)
    (setf cities (house-cities camp hid))
    (let ((at-war-p (some (lambda (oh)
                            (and (not (eql (house-id oh) hid))
                                 (eq (house-treaty-with camp hid (house-id oh)) :war)))
                          (camp-houses camp))))
      (dolist (c cities)
        ;; 3a-0. Rival Dynamic Tribute Stance (War Taxation when low Coin & loyal Gov; Light Tribute to calm unrest!)
        (let* ((gov (and (city-governor-id c) (find-officer camp (city-governor-id c))))
               (gloy (if gov (officer-loyalty gov) 78)))
          (setf (city-tax-rate c)
                (cond ((< gloy 64) :light)
                      ((and at-war-p (< (house-coin h) 140) (>= gloy 74)) :heavy)
                      (t :standard))))
        ;; 3a. Rival Siege Emergency Garrison Levy when besieged with >= 220 Coin!
        (when (and (plusp (city-besieged-turns c)) (>= (house-coin h) 220))
          (let ((def-b (find-if (lambda (a)
                                  (and (eql (army-house-id a) hid)
                                       (eq (army-kind a) :banner)
                                       (= (army-q a) (city-q c)) (= (army-r a) (city-r c))))
                                (camp-armies camp))))
            (when (or (null def-b) (< (length (army-squads def-b)) 5))
              (levy-emergency-squad camp (city-id c)))))
        (when (null (city-queue c))
          (let* ((want-settler (and (< (length cities) 4)
                                    (null settlers)
                                    (>= (camp-turn camp) 6)
                                    (= (mod (+ (camp-turn camp) (city-id c)) 9) 0)))
                 (want-wonder (and (house-has-tech-p h :imperial-foundry)
                                   (>= (length cities) 3)
                                   (not (some (lambda (ec)
                                                (or (city-wonder-p ec)
                                                    (assoc :grand-wonder (city-queue ec))))
                                              (camp-cities camp)))
                                   (>= (city-wall-level c) 3)))
                 (want-fort (and at-war-p
                                 (house-has-tech-p h :signal-watchtowers)
                                 (not (block fort-scan
                                        (w:do-hex-ring-within (hx wm (city-q c) (city-r c) 2)
                                          (when (and (eq (w:hex-improvement hx) :frontier-fort)
                                                     (eql (w:hex-owner hx) hid))
                                            (return-from fort-scan t)))
                                        nil))
                                 (pick-tile-for-build camp c :frontier-fort)))
                 (want-army (< (length banners) (min 6 (+ 1 (length cities)))))
                 (pick (cond
                         (want-settler :settler-expedition)
                         (want-wonder :grand-wonder)
                         ((not (city-granary-p c)) :granary)
                         (want-fort :frontier-fort)
                         ((and (eq cid :river-bureaucrats) (not (city-port-p c)) (pick-tile-for-build camp c :river-port)) :river-port)
                         ((and (member cid '(:mountain-smiths :river-bureaucrats)) (< (city-wall-level c) 2) (>= (camp-turn camp) 14)) :citadel-walls)
                         ((and (member cid '(:marsh-starseers :river-bureaucrats)) (not (city-academy-p c))) :academy)
                         (want-army
                          (case cid
                            (:steppe-horselords (if (d:rng-chance rng 60) :levy-cavalry :levy-ranged))
                            (:mountain-smiths   (if (d:rng-chance rng 35) :levy-siege :levy-infantry))
                            (:marsh-starseers   (if (d:rng-chance rng 35) :levy-ritualist :levy-ranged))
                            (t                  (if (d:rng-chance rng 55) :levy-infantry :levy-ranged))))
                         ((and (< (city-wall-level c) 3) (house-has-tech-p h :star-fortifications)) :citadel-walls)
                         (t nil))))
            (if pick
                (let ((tile (when (member pick '(:terraced-farm :iron-mine :stone-road :river-port :watchtower :frontier-fort))
                              (pick-tile-for-build camp c pick))))
                  (queue-city-build camp (city-id c) pick (and tile (w:hex-q tile)) (and tile (w:hex-r tile))))
                (run-governor-mandate camp c))))))

    ;; 3b. Rival Veteran Banner Armory Refit (upgrade Era I-III veteran Banners when wealthy!)
    (when (and (>= (house-coin h) 180) (>= (house-stone h) 90) (zerop (mod (+ (camp-turn camp) hid) 5)))
      (dolist (ba banners)
        (when (plusp (the fixnum (banner-refit-count camp (army-id ba))))
          (refit-banner-arms camp (army-id ba))
          (return))))

    ;; 3c. Allied & Vassal Houses share border scouting vision with the Player!
    (let ((ph (player-house camp)))
      (when (and ph (member (house-treaty-with camp (house-id ph) hid) '(:alliance :vassal)))
        (dolist (c cities) (reveal-around camp (house-id ph) (city-q c) (city-r c) 4))))

    ;; 4. Banner Army Campaign Orders (Relieve Besieged Home/Allied Cities, Excavate Monoliths, Storm War Targets!)
    (when banners
      (let* ((besieged-home (dolist (c cities nil) (when (plusp (city-besieged-turns c)) (return c))))
             (besieged-ally (dolist (c (camp-cities camp) nil)
                              (when (and (plusp (city-besieged-turns c))
                                         (not (eql (city-house-id c) hid))
                                         (member (house-treaty-with camp hid (city-house-id c)) '(:alliance :vassal)))
                                (return c))))
             (wonder-threat (dolist (ec (camp-cities camp) nil)
                              (when (and (city-wonder-p ec)
                                         (not (eql (city-house-id ec) hid))
                                         (not (member (house-treaty-with camp hid (city-house-id ec))
                                                      '(:vassal :alliance))))
                                (return ec))))
             (war-enemy-cities nil))
        (when (and wonder-threat (not (eq (house-treaty-with camp hid (city-house-id wonder-threat)) :war)))
          (set-treaty camp hid (city-house-id wonder-threat) :war)
          (push (format nil "ANTI-WONDER COALITION! ~a marches to contest ~a's Mandate Grand Wonder!"
                        (house-name h) (city-name wonder-threat))
                (camp-dispatch camp)))
        (dolist (ec (camp-cities camp))
          (when (and (not (eql (city-house-id ec) hid))
                     (eq (house-treaty-with camp hid (city-house-id ec)) :war))
            (push ec war-enemy-cities)))
        (setf war-enemy-cities (nreverse war-enemy-cities))
        (dolist (a banners)
          (setf (army-formation a) (d:culture-formation cdef))
          (when (and (null (army-ritual a)) (house-has-tech-p h :wind-calling))
            (setf (army-ritual a) (if (eq cid :marsh-starseers) :battle-fog :wind-fire)))
          (let ((aq (army-q a)) (ar (army-r a)))
            (cond
              (besieged-home
               (setf (army-target-q a) (city-q besieged-home) (army-target-r a) (city-r besieged-home)))
              ((and besieged-ally (>= (army-morale a) 60))
               (setf (army-target-q a) (city-q besieged-ally) (army-target-r a) (city-r besieged-ally)))
              (t
               (let* ((bandit-hx (when (and (>= (army-morale a) 55) (>= (length (army-squads a)) 2))
                                   (if bandit-n
                                       (let ((bvec *turn-bandits*)
                                             (bn (the (integer 0 32) bandit-n)))
                                         (dotimes (bi bn nil)
                                           (let ((bhx (svref bvec bi)))
                                             (when (and (eq (w:hex-improvement bhx) :bandit-camp)
                                                        (<= (w:hex-distance aq ar (w:hex-q bhx) (w:hex-r bhx)) 6))
                                               (return bhx)))))
                                       (block bandit-scan
                                         (w:do-hex-ring-within (hx wm aq ar 6)
                                           (when (eq (w:hex-improvement hx) :bandit-camp)
                                             (return-from bandit-scan hx)))
                                         nil))))
                      (target-ec (when (null bandit-hx)
                                   (or wonder-threat
                                       (let ((best nil) (best-d 999999))
                                         (dolist (ec war-enemy-cities best)
                                           (let ((d (w:hex-distance aq ar (city-q ec) (city-r ec))))
                                             (when (< d best-d) (setf best-d d best ec)))))))))
                 (cond
                   (bandit-hx
                    (setf (army-target-q a) (w:hex-q bandit-hx) (army-target-r a) (w:hex-r bandit-hx)))
                   ((and target-ec
                         (>= (army-morale a) (if (>= (city-wall-level target-ec) 2) 68 62))
                         (>= (army-supply a) 50)
                         (if (>= (city-wall-level target-ec) 2)
                             (or (>= (length (army-squads a)) 4)
                                 (some (lambda (uid) (let ((u (d:find-unit uid))) (and u (eq (d:unit-arm u) :siege))))
                                       (army-squads a)))
                             (>= (length (army-squads a)) 3)))
                    (setf (army-target-q a) (city-q target-ec) (army-target-r a) (city-r target-ec)))
                   ((and cities (< (army-morale a) 62))
                    ;; Rally shaken banner back to nearest friendly city to recover morale & supply!
                    (let ((home nil) (best-d 999999))
                      (dolist (c cities)
                        (let ((d (w:hex-distance aq ar (city-q c) (city-r c))))
                          (when (< d best-d) (setf best-d d home c))))
                      (if (and (= aq (city-q home)) (= ar (city-r home)))
                          (unless (army-embarked-p a)
                            (setf (army-target-q a) nil (army-target-r a) nil (army-entrenched-p a) t))
                          (setf (army-target-q a) (city-q home) (army-target-r a) (city-r home)))))
                   ((null (army-target-q a))
                    (let ((monolith (if mono-n
                                        (let ((mvec *turn-monoliths*)
                                              (mn (the (integer 0 32) mono-n)))
                                          (dotimes (mi mn nil)
                                            (let ((mhx (svref mvec mi)))
                                              (when (and (eq (w:hex-ruin-state mhx) :unexcavated)
                                                         (<= (w:hex-distance aq ar (w:hex-q mhx) (w:hex-r mhx)) 9))
                                                (return mhx)))))
                                        (block mono-scan
                                          (w:do-hex-ring-within (hx wm aq ar 9)
                                            (when (and (eq (w:hex-deposit hx) :monolith)
                                                       (eq (w:hex-ruin-state hx) :unexcavated))
                                              (return-from mono-scan hx)))
                                          nil))))
                      (cond
                        (monolith
                         (setf (army-target-q a) (w:hex-q monolith) (army-target-r a) (w:hex-r monolith)))
                        ((and (not (army-embarked-p a)) (city-at camp aq ar)
                              (or war-enemy-cities (< (army-morale a) 88)))
                         ;; Dig in to guard commandery city with +20% Defensive HP & boosted morale recovery!
                         (setf (army-entrenched-p a) t))
                        (t
                         (let ((step (d:rng-pick rng (w:hex-neighbors wm aq ar))))
                           (when step (setf (army-target-q a) (car step) (army-target-r a) (cdr step))))))))))))))))))

;;; ==================== WEGO TURN RESOLUTION ====================
(defun excavate-monolith (camp a hx)
  (let* ((h (find-house camp (army-house-id a)))
         (rng (camp-rng camp))
         (undisc (remove-if (lambda (td)
                              (or (eq (d:tech-id td) :crown-of-silent-star)
                                  (member (d:tech-id td) (house-discovered-archives h))))
                            d:*archive-techs*))
         (found-tech (and undisc (d:rng-pick rng undisc)))
         (found-relic (d:rng-pick rng d:*relics*)))
    (setf (w:hex-ruin-state hx) :excavated)
    (when (house-has-tech-p h :ruin-surveying)
      (incf (house-lore h) 15) (incf (house-coin h) 40))
    (when found-tech
      (pushnew (d:tech-id found-tech) (house-discovered-archives h)))
    (when found-relic
      (pushnew (d:relic-id found-relic) (house-relics h))
      (when (army-general-id a)
        (let ((g (find-officer camp (army-general-id a))))
          (when (and g (null (officer-relic g))) (setf (officer-relic g) (d:relic-id found-relic))))))
    (when (house-player-p h)
      (let ((msg (format nil "Monolith Excavated! Revealed Lost Archive: ~a · Recovered Relic: ~a!"
                         (if found-tech (d:tech-name found-tech) "Ancient Lore")
                         (if found-relic (d:relic-name found-relic) "Bronze Seal"))))
        (push msg (camp-dispatch camp))
        (record-chronicle camp :archive msg)))))

(defun count-bandit-camps (camp)
  "Count active Frontier Bandit Encampments on the continent map (zero-alloc)."
  (let ((n 0) (hexes (w:wmap-hexes (camp-map camp))))
    (declare (type fixnum n) (type (simple-array t (*)) hexes))
    (dotimes (i (length hexes) n)
      (when (eq (w:hex-improvement (aref hexes i)) :bandit-camp)
        (incf n)))))

(defun maybe-spawn-bandit-camp (camp &key force)
  "Deterministically spawn a Frontier Bandit Encampment on unclaimed border wilderness (max 4 active)."
  (when (and (camp-cities camp)
             (or force (and (>= (camp-turn camp) 5) (zerop (mod (camp-turn camp) 6))))
             (< (count-bandit-camps camp) 4))
    (let* ((wm (camp-map camp))
           (rng (camp-rng camp))
           (hexes (w:wmap-hexes wm))
           (len (length hexes))
           (start (d:rng-range rng 0 (max 0 (1- len)))))
      (dotimes (k len nil)
        (let* ((idx (mod (+ start (* k 17)) len))
               (hx (aref hexes idx))
               (ter (w:hex-terrain hx)))
          (when (and (member ter '(:forest :hill :plain))
                     (null (w:hex-owner hx))
                     (null (w:hex-improvement hx))
                     (null (w:hex-deposit hx))
                     (null (city-at camp (w:hex-q hx) (w:hex-r hx)))
                     (null (army-at camp (w:hex-q hx) (w:hex-r hx))))
            (let ((near-city nil) (near-dist 99))
              (dolist (c (camp-cities camp))
                (let ((dist (w:hex-distance (w:hex-q hx) (w:hex-r hx) (city-q c) (city-r c))))
                  (when (< dist near-dist) (setf near-dist dist near-city c))))
              (when (and near-city (>= near-dist 2) (<= near-dist 4))
                (setf (w:hex-improvement hx) :bandit-camp)
                (let ((ph (player-house camp)))
                  (when (and ph (some (lambda (pc) (<= (w:hex-distance (w:hex-q hx) (w:hex-r hx) (city-q pc) (city-r pc)) 5))
                                      (house-cities camp (house-id ph))))
                    (let ((msg (format nil "OUTLAWS! Frontier Bandit Camp sighted near ~a (~d,~d) — march a Banner for +95C bounty!"
                                       (city-name near-city) (w:hex-q hx) (w:hex-r hx))))
                      (push msg (camp-dispatch camp))
                      (record-chronicle camp :battle msg))))
                (return-from maybe-spawn-bandit-camp hx)))))))))

(defun suppress-bandit-camp (camp a hx)
  "Storm a Frontier Bandit Encampment with Banner A, clearing it for +95C/+50G/+15L bounty & +1 General Win."
  (let ((h (find-house camp (army-house-id a))))
    (setf (w:hex-improvement hx) nil)
    (when h
      (incf (house-coin h) 95)
      (incf (house-grain h) 50)
      (incf (house-lore h) 15)
      (setf (army-morale a) (min 100 (+ (army-morale a) 8)))
      (let ((g (and (army-general-id a) (find-officer camp (army-general-id a)))))
        (when g
          (incf (officer-wins g))
          (setf (officer-loyalty g) (min 100 (+ (officer-loyalty g) 4)))))
      (when (house-player-p h)
        (let ((msg (format nil "OUTLAWS CRUSHED! ~a stormed the Frontier Bandit Camp (~d,~d) (+95C, +50G, +15L, +1 Win)!"
                           (army-name a) (w:hex-q hx) (w:hex-r hx))))
          (push msg (camp-dispatch camp))
          (record-chronicle camp :battle msg))))
    t))

(defun resolve-bandit-raids (camp)
  "Active Frontier Bandit Camps raid ungarrisoned cities within 3 hexes (-8 Grain, -6 Coin/season)."
  (declare (optimize (speed 3) (safety 1)))
  (let* ((wm (camp-map camp))
         (bcnt (w:wmap-bandit-cnt wm)))
    (declare (type fixnum bcnt))
    (when (plusp bcnt)
      (let ((hexes (w:wmap-hexes wm))
            (codes (w:wmap-imp-codes wm))
            (seen 0))
        (declare (type (simple-array t (*)) hexes)
                 (type (or null (simple-array (unsigned-byte 8) (*))) codes)
                 (type fixnum seen))
        (when codes
          (dotimes (i (length codes))
            (when (= (aref codes i) 2)
              (incf seen)
              (let* ((hx (aref hexes i))
                     (bq (w:hex-q hx)) (br (w:hex-r hx)) (victim nil) (best-d 4))
                (declare (type fixnum bq br best-d))
                (dolist (c (camp-cities camp))
                  (let ((d (w:hex-distance bq br (city-q c) (city-r c))))
                    (declare (type fixnum d))
                    (when (and (<= d 3) (< d best-d)
                               (let ((ga (army-at camp (city-q c) (city-r c))))
                                 (not (and ga (= (army-house-id ga) (city-house-id c)) (eq (army-kind ga) :banner)))))
                      (setf best-d d victim c))))
                (when victim
                  (let ((vh (find-house camp (city-house-id victim))))
                    (when vh
                      (setf (house-grain vh) (max 0 (- (house-grain vh) 8))
                            (house-coin vh)  (max 0 (- (house-coin vh) 6)))
                      (when (house-player-p vh)
                        (push (format nil "BANDIT RAID! Outlaws at (~d,~d) raided ~a trade roads (-8G, -6C)! Suppress with a Banner."
                                      bq br (city-name victim))
                              (camp-dispatch camp)))))))
              (when (>= seen bcnt) (return)))))))))

(defun officer-veteran-tier (o)
  "Return battle-hardened Veteran Command Tier from career victories:
   0 (<3 wins), 1 (3-5 wins: +4% ATK), or 2 (6+ wins: +8% ATK & +4% HP)."
  (let ((w (if o (officer-wins o) 0)))
    (cond ((>= w 6) 2)
          ((>= w 3) 1)
          (t 0))))

(defun officer-rank-title (o)
  "Return the ceremonial RotK X Imperial Court Rank title for officer O, or NIL at base Rank 0."
  (let ((rk (officer-rank o))
        (civic-p (or (officer-city-id o) (> (officer-stw o) (officer-val o)))))
    (cond
      ((>= rk 2) (if civic-p "Grand Tutor" "Grand Marshal"))
      ((= rk 1)  (if civic-p "Imperial Minister" "Vanguard General"))
      (t nil))))

(defun promote-officer (camp officer-id)
  "Confer an Imperial Court Rank Seal (Rank 0->1: -75C; Rank 1->2: -130C), granting permanent stats, Loyalty, 3D Bust Regalia & Rank-2 Auras."
  (let* ((ph (player-house camp))
         (pid (and ph (house-id ph)))
         (o (find-officer camp officer-id)))
    (cond
      ((or (null o) (null ph) (not (eql (officer-house-id o) pid)) (officer-captive-by o))
       (values nil "Select a loyal officer in your court to confer an Imperial Rank Seal."))
      ((>= (officer-rank o) 2)
       (values nil (format nil "~a already holds the supreme Imperial Seal of ~a."
                           (officer-name o) (officer-rank-title o))))
      ((zerop (officer-rank o))
       (let ((merit (or (>= (officer-wins o) 1)
                        (>= (max (officer-cmd o) (officer-val o) (officer-gui o) (officer-stw o)) 78)
                        (>= (officer-age o) 32))))
         (cond
           ((not merit)
            (values nil "Tier I Promotion requires 1+ Win, any Stat >= 78, or Age >= 32."))
           ((< (house-coin ph) 75)
            (values nil "Tier I Imperial Seal Promotion requires 75 Coin."))
           (t
            (decf (house-coin ph) 75)
            (setf (officer-rank o) 1
                  (officer-cmd o) (min 99 (+ (officer-cmd o) 4))
                  (officer-val o) (min 99 (+ (officer-val o) 3))
                  (officer-stw o) (min 99 (+ (officer-stw o) 3))
                  (officer-loyalty o) (min 100 (+ (officer-loyalty o) 10)))
            (let ((msg (format nil "COURT PROMOTION! Conferred ~a seal upon ~a (+4C/+3V/+3S, +10 Loy, -75C)!"
                               (officer-rank-title o) (officer-name o))))
              (push msg (camp-dispatch camp))
              (record-chronicle camp :court msg)
              (values 1 msg))))))
      (t
       (let ((merit (or (>= (officer-wins o) 3)
                        (>= (max (officer-cmd o) (officer-val o) (officer-gui o) (officer-stw o)) 86))))
         (cond
           ((not merit)
            (values nil "Supreme Tier II Seal requires 3+ Wins or any Stat >= 86."))
           ((< (house-coin ph) 130)
            (values nil "Supreme Tier II Imperial Seal Promotion requires 130 Coin."))
           (t
            (decf (house-coin ph) 130)
            (setf (officer-rank o) 2
                  (officer-cmd o) (min 99 (+ (officer-cmd o) 5))
                  (officer-val o) (min 99 (+ (officer-val o) 4))
                  (officer-gui o) (min 99 (+ (officer-gui o) 4))
                  (officer-stw o) (min 99 (+ (officer-stw o) 4))
                  (officer-loyalty o) (min 100 (+ (officer-loyalty o) 12)))
            (let ((msg (format nil "IMPERIAL SEAL! Elevated ~a to ~a (+5C/+4V/+4G/+4S, +6%% Battle/+3C+2L Aura, -130C)!"
                               (officer-name o) (officer-rank-title o))))
              (push msg (camp-dispatch camp))
              (record-chronicle camp :court msg)
              (values 2 msg)))))))))

(defun officer-epithet (o)
  "Derive a classic antiquity honor epithet from an officer's real career honors and attributes."
  (cond
    ((officer-captive-by o) "Prisoner of War")
    ((or (officer-has-trait-p o :peerless-duelist) (>= (officer-duels o) 3)) "Peerless Blade")
    ((or (officer-has-trait-p o :siege-breaker) (>= (officer-sieges o) 2)) "Wall-Breaker")
    ((officer-has-trait-p o :grand-steward) "Grand Steward")
    ((>= (officer-wins o) 5) "Grand Marshal")
    ((>= (officer-wins o) 2) "Tiger General")
    ((>= (officer-duels o) 1) "Duelist Champion")
    ((and (officer-city-id o) (>= (officer-stw o) 84)) "Grand Chancellor")
    ((>= (officer-gui o) 84) "Imperial Star-Seer")
    ((>= (officer-age o) 56) "Elder Statesman")
    ((>= (officer-val o) 84) "Fierce Vanguard")
    ((officer-city-id o) "Commandery Governor")
    ((officer-army-id o) "Banner Commander")
    (t "Court Retainer")))

(defun officer-has-trait-p (o trait)
  (declare (optimize (speed 3) (safety 1)))
  (when o
    (dolist (tr (officer-traits o) nil)
      (when (eq tr trait) (return t)))))

(defun maybe-evolve-officer-mastery (camp o &optional context)
  "RotK X Organic Officer Trait Mastery Evolution: awaken rare Mastery Traits from heroic deeds.
- :peerless-duelist (2+ Duels Won): +4 VAL, +6 Loy, +6 Battle Duel Valor & +5% ATK.
- :siege-breaker    (2+ Sieges Won): +4 CMD, +6 Loy, +8% Siege ATK & -12% Foe Gate HP.
- :grand-steward    (Pop 9 Metropolis w/ STW >= 76): +4 STW, +8 Loy, +4C/+4P/+2L Commandery Aura.
Returns newly awakened trait keyword or NIL."
  (when (and o (null (officer-captive-by o)))
    (let ((h (find-house camp (officer-house-id o)))
          (gained nil))
      (cond
        ((and (>= (officer-duels o) 2) (not (officer-has-trait-p o :peerless-duelist)))
         (push :peerless-duelist (officer-traits o))
         (setf (officer-val o) (min 99 (+ (officer-val o) 4))
               (officer-loyalty o) (min 100 (+ (officer-loyalty o) 6))
               gained :peerless-duelist)
         (let ((msg (format nil "TRAIT MASTERY! ~a awakens Peerless Duelist (+4 VAL, +6 Duel Val, +5% ATK)!" (officer-name o))))
           (when (and h (house-player-p h)) (push msg (camp-dispatch camp)))
           (record-chronicle camp :duel msg)))
        ((and (>= (officer-sieges o) 2) (not (officer-has-trait-p o :siege-breaker)))
         (push :siege-breaker (officer-traits o))
         (setf (officer-cmd o) (min 99 (+ (officer-cmd o) 4))
               (officer-loyalty o) (min 100 (+ (officer-loyalty o) 6))
               gained :siege-breaker)
         (let ((msg (format nil "TRAIT MASTERY! ~a awakens Siege Breaker (+4 CMD, +8% Siege ATK, -12% Gate)!" (officer-name o))))
           (when (and h (house-player-p h)) (push msg (camp-dispatch camp)))
           (record-chronicle camp :battle msg)))
        ((and (eq context :metropolis) (>= (officer-stw o) 76) (not (officer-has-trait-p o :grand-steward)))
         (push :grand-steward (officer-traits o))
         (setf (officer-stw o) (min 99 (+ (officer-stw o) 4))
               (officer-loyalty o) (min 100 (+ (officer-loyalty o) 8))
               gained :grand-steward)
         (let ((msg (format nil "TRAIT MASTERY! ~a awakens Grand Steward (+4 STW, +4C/+4P/+2L Metropolis Aura)!" (officer-name o))))
           (when (and h (house-player-p h)) (push msg (camp-dispatch camp)))
           (record-chronicle camp :city msg))))
      gained)))

(defun officers-nemesis-p (o1 o2)
  "T when O1 and O2 are linked as Sworn Nemesis Rivals (+8% Battle ATK & +8 Duel VAL when clashing)."
  (and o1 o2 (officer-rival-id o1) (eql (officer-rival-id o1) (officer-id o2)) t))

(defun forge-officer-rivalry (camp o1-id o2-id)
  "Link two opposing-house officers as RotK X Sworn Nemesis Rivals after a dramatic clash or duel."
  (let ((o1 (find-officer camp o1-id))
        (o2 (find-officer camp o2-id)))
    (when (and o1 o2
               (not (eql o1-id o2-id))
               (not (eql (officer-house-id o1) (officer-house-id o2)))
               (not (eql (officer-rival-id o1) o2-id)))
      (setf (officer-rival-id o1) o2-id
            (officer-rival-id o2) o1-id)
      (let* ((h1 (find-house camp (officer-house-id o1)))
             (h2 (find-house camp (officer-house-id o2)))
             (msg (format nil "NEMESIS RIVALRY! ~a & ~a swore a blood-feud across the lines (+8% ATK & +8 Duel VAL)!"
                          (officer-name o1) (officer-name o2))))
        (when (or (and h1 (house-player-p h1)) (and h2 (house-player-p h2)))
          (push msg (camp-dispatch camp))
          (record-chronicle camp :duel msg))
        t))))

(defun forge-sworn-oath (camp o1-id o2-id)
  "Forge a Sworn Brotherhood Oath between two same-house officers (+6 Loyalty each, +10% battle cohesion)."
  (let ((o1 (find-officer camp o1-id))
        (o2 (find-officer camp o2-id)))
    (when (and o1 o2 (not (eql o1-id o2-id))
               (eql (officer-house-id o1) (officer-house-id o2))
               (not (member o2-id (officer-oath-ids o1))))
      (pushnew o2-id (officer-oath-ids o1))
      (pushnew o1-id (officer-oath-ids o2))
      (setf (officer-loyalty o1) (min 100 (+ (officer-loyalty o1) 6))
            (officer-loyalty o2) (min 100 (+ (officer-loyalty o2) 6)))
      (let* ((h (find-house camp (officer-house-id o1)))
             (msg (format nil "SWORN OATH! ~a & ~a swore brotherhood on the field (+10% ATK/HP cohesion when paired)!"
                          (officer-name o1) (officer-name o2))))
        (record-chronicle camp :court msg)
        (when (and h (house-player-p h))
          (push msg (camp-dispatch camp))))
      t)))

(defun host-oath-banquet (camp officer-id)
  "Hold a Peach-Garden Sworn Oath Banquet (-60C) uniting OFFICER-ID (Loy >= 75) with an eligible loyal comrade."
  (let* ((ph (player-house camp))
         (pid (and ph (house-id ph)))
         (o1 (find-officer camp officer-id)))
    (cond
      ((or (null ph) (null o1) (not (eql (officer-house-id o1) pid)) (officer-captive-by o1))
       (values nil "Select a free officer of your court."))
      ((< (house-coin ph) 60)
       (values nil "Need 60 Coin to host a Peach-Garden Sworn Oath Banquet."))
      ((< (officer-loyalty o1) 75)
       (values nil (format nil "~a needs Loyalty >= 75 before swearing an Oath (now ~d)."
                           (officer-name o1) (officer-loyalty o1))))
      ((>= (length (officer-oath-ids o1)) 3)
       (values nil (format nil "~a already shares 3 Sworn Brotherhood Oaths." (officer-name o1))))
      (t
       (let ((partner nil) (best-score -1))
         (dolist (cand (camp-officers camp))
           (when (and (eql (officer-house-id cand) pid)
                      (null (officer-captive-by cand))
                      (not (eql (officer-id cand) officer-id))
                      (>= (officer-loyalty cand) 75)
                      (< (length (officer-oath-ids cand)) 3)
                      (not (member (officer-id cand) (officer-oath-ids o1))))
             (let ((sc (+ (officer-loyalty cand) (officer-cmd cand)
                          (if (and (officer-army-id o1) (eql (officer-army-id o1) (officer-army-id cand))) 200 0))))
               (when (> sc best-score)
                 (setf best-score sc partner cand)))))
         (if (null partner)
             (values nil "No unsworn court comrade with Loyalty >= 75 available.")
             (progn
               (decf (house-coin ph) 60)
               (forge-sworn-oath camp officer-id (officer-id partner))
               (values partner
                       (format nil "PEACH-GARDEN OATH! ~a & ~a swore Brotherhood (-60C, +6 Loy, +10% Battle ATK/HP)!"
                               (officer-name o1) (officer-name partner))))))))))

(defun officer-mentor-eligible-p (o)
  (and o (null (officer-captive-by o))
       (or (>= (officer-age o) 38)
           (>= (officer-wins o) 2)
           (>= (max (officer-cmd o) (officer-val o) (officer-gui o) (officer-stw o)) 84))))

(defun mentor-officer (camp officer-id)
  "RotK X Elder Officer Mentorship (-45C): pair a seasoned Veteran (Age>=38 / 2+ Wins / 84+ Stat)
with a younger officer (Age<=34), passing +4 to the mentor's top stat, +2 to their 2nd stat,
+4 Loyalty each, and transferring a rare Trait when the protégé has < 2 traits."
  (let* ((ph (player-house camp))
         (pid (and ph (house-id ph)))
         (sel (find-officer camp officer-id)))
    (cond
      ((or (null ph) (null sel) (not (eql (officer-house-id sel) pid)) (officer-captive-by sel))
       (values nil "Select a free officer of your court."))
      ((< (house-coin ph) 45)
       (values nil "Need 45 Coin to sponsor a Court Mentorship session."))
      (t
       (let ((mentor nil) (protege nil))
         (if (<= (officer-age sel) 34)
             (let ((best-m nil) (best-sc -1))
               (dolist (cand (camp-officers camp))
                 (when (and (eql (officer-house-id cand) pid)
                            (not (eql (officer-id cand) officer-id))
                            (officer-mentor-eligible-p cand))
                   (let ((sc (+ (officer-cmd cand) (officer-val cand) (officer-gui cand) (officer-stw cand)
                                (* 12 (officer-wins cand)))))
                     (when (> sc best-sc) (setf best-sc sc best-m cand)))))
               (setf mentor best-m protege sel))
             (when (officer-mentor-eligible-p sel)
               (let ((best-p nil) (best-age 999))
                 (dolist (cand (camp-officers camp))
                   (when (and (eql (officer-house-id cand) pid)
                              (null (officer-captive-by cand))
                              (not (eql (officer-id cand) officer-id))
                              (<= (officer-age cand) 34)
                              (< (officer-age cand) best-age))
                     (setf best-age (officer-age cand) best-p cand)))
                 (setf mentor sel protege best-p))))
         (cond
           ((null mentor)
            (values nil "Requires a seasoned Mentor (Age >= 38, 2+ Wins, or any Stat >= 84)."))
           ((null protege)
            (values nil "No young protégé (Age <= 34) available in your court."))
           (t
            (decf (house-coin ph) 45)
            (let* ((stats (sort (list (cons :cmd (officer-cmd mentor))
                                      (cons :val (officer-val mentor))
                                      (cons :gui (officer-gui mentor))
                                      (cons :stw (officer-stw mentor)))
                                #'> :key #'cdr))
                   (top-k (car (first stats)))
                   (sec-k (car (second stats)))
                   (gained-trait nil))
              (flet ((bump (k amt)
                       (ecase k
                         (:cmd (setf (officer-cmd protege) (min 99 (+ (officer-cmd protege) amt))))
                         (:val (setf (officer-val protege) (min 99 (+ (officer-val protege) amt))))
                         (:gui (setf (officer-gui protege) (min 99 (+ (officer-gui protege) amt))))
                         (:stw (setf (officer-stw protege) (min 99 (+ (officer-stw protege) amt)))))))
                (bump top-k 4)
                (bump sec-k 2))
              (setf (officer-loyalty mentor)  (min 100 (+ (officer-loyalty mentor) 4))
                    (officer-loyalty protege) (min 100 (+ (officer-loyalty protege) 4)))
              (when (< (length (officer-traits protege)) 2)
                (let ((tr (find-if (lambda (tk) (not (member tk (officer-traits protege)))) (officer-traits mentor))))
                  (when tr
                    (setf (officer-traits protege) (append (officer-traits protege) (list tr))
                          gained-trait tr))))
              (let ((msg (format nil "COURT MENTORSHIP! ~a tutored ~a (+4 ~a, +2 ~a~a, -45C)!"
                                 (officer-name mentor) (officer-name protege)
                                 (symbol-name top-k) (symbol-name sec-k)
                                 (if gained-trait
                                     (format nil ", learned ~a" (string-capitalize (substitute #\Space #\- (symbol-name gained-trait))))
                                     ""))))
                (push msg (camp-dispatch camp))
                (record-chronicle camp :court msg)
                (values protege msg))))))))))

(defun army-oath-bonus-p (camp a)
  "T when Army A's General shares a Sworn Brotherhood Oath with at least one Lieutenant in the same Banner."
  (let ((gid (and a (army-general-id a))))
    (when gid
      (let ((g (find-officer camp gid)))
        (and g
             (or (and (army-lt1-id a) (member (army-lt1-id a) (officer-oath-ids g)))
                 (and (army-lt2-id a) (member (army-lt2-id a) (officer-oath-ids g))))
             t)))))

(defun choose-tactical-formation (h arena opponent-formation &key general-gui default-formation rng)
  "Select a smart tactical battle formation for an AI house based on arena, tech, officer guile, and counter-triangle."
  (let* ((cdef (d:find-culture (house-culture-id h)))
         (base (or default-formation (and cdef (d:culture-formation cdef)) :crane-wing))
         (counter-def (and opponent-formation (find opponent-formation d:*formations* :key #'d:formation-counters)))
         (scout-p (or (>= (or general-gui 60) 74) (house-has-tech-p h :signal-watchtowers))))
    (cond
      ((and (member arena '(:water :ford)) (house-has-tech-p h :port-embarkation)
            (or (null rng) (d:rng-chance rng 70)))
       :river-barge)
      ((and (eq arena :siege) (house-has-tech-p h :composite-bows) (>= (or general-gui 60) 78)
            (or (null rng) (d:rng-chance rng 45)))
       :fire-arrow)
      ((and counter-def scout-p (or (null rng) (d:rng-chance rng 55)))
       (d:formation-id counter-def))
      (t base))))

(defun army-guard-tier (a)
  "Return RotK X Banner Battle Honor tier: 0 (<3 wins), 1 (Veteran Banner: 3–5 wins, +4% ATK), 2 (Imperial Guard: 6+ wins, +6% ATK/+6% HP)."
  (cond ((or (null a) (not (eq (army-kind a) :banner))) 0)
        ((>= (army-wins a) 6) 2)
        ((>= (army-wins a) 3) 1)
        (t 0)))

(defun army-ambush-ready-p (camp a)
  "True when Banner A is staged in :forest or :hill cover under an :ambusher or GUI>=82 commander (or :ambusher lieutenant)."
  (when (and a (eq (army-kind a) :banner))
    (let* ((hx (w:hex-at (camp-map camp) (army-q a) (army-r a)))
           (tr (and hx (w:hex-terrain hx))))
      (when (or (eq tr :forest) (eq tr :hill))
        (let ((g   (and (army-general-id a) (find-officer camp (army-general-id a))))
              (lt1 (and (army-lt1-id a) (find-officer camp (army-lt1-id a))))
              (lt2 (and (army-lt2-id a) (find-officer camp (army-lt2-id a)))))
          (and (or (and g (or (officer-has-trait-p g :ambusher) (>= (officer-gui g) 82)))
                   (officer-has-trait-p lt1 :ambusher)
                   (officer-has-trait-p lt2 :ambusher))
               t))))))

(defun make-clash-battle (camp att-a def-a def-c q r)
  (let* ((hx (w:hex-at (camp-map camp) q r))
         (ah (find-house camp (army-house-id att-a)))
         (dh (find-house camp (if def-a (army-house-id def-a) (city-house-id def-c))))
         (ag (and (army-general-id att-a) (find-officer camp (army-general-id att-a))))
         (alt1 (and (army-lt1-id att-a) (find-officer camp (army-lt1-id att-a))))
         (alt2 (and (army-lt2-id att-a) (find-officer camp (army-lt2-id att-a))))
         (dg (or (and def-a (army-general-id def-a) (find-officer camp (army-general-id def-a)))
                 (and def-c (city-governor-id def-c) (find-officer camp (city-governor-id def-c)))))
         (dlt1 (and def-a (army-lt1-id def-a) (find-officer camp (army-lt1-id def-a))))
         (dlt2 (and def-a (army-lt2-id def-a) (find-officer camp (army-lt2-id def-a))))
         (lt-cmd-a (+ (if alt1 (floor (officer-cmd alt1) 6) 0) (if alt2 (floor (officer-cmd alt2) 6) 0)))
         (lt-val-a (+ (if alt1 (floor (officer-val alt1) 6) 0) (if alt2 (floor (officer-val alt2) 6) 0)))
         (lt-gui-a (+ (if alt1 (floor (officer-gui alt1) 6) 0) (if alt2 (floor (officer-gui alt2) 6) 0)))
         (lt-cmd-d (+ (if dlt1 (floor (officer-cmd dlt1) 6) 0) (if dlt2 (floor (officer-cmd dlt2) 6) 0)))
         (lt-val-d (+ (if dlt1 (floor (officer-val dlt1) 6) 0) (if dlt2 (floor (officer-val dlt2) 6) 0)))
         (lt-gui-d (+ (if dlt1 (floor (officer-gui dlt1) 6) 0) (if dlt2 (floor (officer-gui dlt2) 6) 0)))
         (arena (cond
                  (def-c :siege)
                  ((or (army-embarked-p att-a) (eq (w:hex-terrain hx) :sea)) :water)
                  ((eq (w:hex-terrain hx) :river) :ford)
                  (t :field)))
         ;; Garrison scales with city walls & population!
         (def-sq (if def-a
                     (army-squads def-a)
                     (let* ((inf (d:unit-id (d:best-unit-for-arm :infantry (house-techs dh))))
                            (rng (d:unit-id (d:best-unit-for-arm :ranged (house-techs dh)))))
                       (append (list inf inf rng)
                               (when (>= (city-wall-level def-c) 2) (list inf))
                               (when (>= (city-pop def-c) 6) (list rng))))))
         ;; Apply Canon, Lost Archive, Officer Trait, Ambush Surprise, Watchtower Beacon, Nemesis Rivalry & Sworn Oath modifiers!
         (att-oath-p (army-oath-bonus-p camp att-a))
         (def-oath-p (and def-a (army-oath-bonus-p camp def-a)))
         (nemesis-p  (officers-nemesis-p ag dg))
         (def-beacon-p (hex-watchtower-beacon-p camp (house-id dh) q r))
         (ambush-p (and (not def-c) (not def-beacon-p) (army-ambush-ready-p camp att-a)))
         (att-hp-m (* (if (house-has-tech-p ah :blood-bronze-plates) 1.15f0 1.0f0)
                      (if (house-has-tech-p ah :imperial-drills) 1.10f0 1.0f0)
                      (if (eq (house-culture-id ah) :mountain-smiths) 1.06f0 1.0f0)
                      (if (officer-has-trait-p ag :disciplined) 1.10f0 1.0f0)
                      (if (house-has-deposit-p camp (house-id ah) :iron) 1.08f0 1.0f0)
                      (if (and ag (>= (officer-rank ag) 2)) 1.06f0 1.0f0)
                      (if (>= (officer-veteran-tier ag) 2) 1.04f0 1.0f0)
                      (if (>= (army-guard-tier att-a) 2) 1.06f0 1.0f0)
                      (if (plusp (army-fire-scorched-turns att-a)) 0.85f0 1.0f0)
                      (if att-oath-p 1.10f0 1.0f0)))
         (near-fort-p (some (lambda (fhx)
                              (and (eq (w:hex-improvement fhx) :frontier-fort)
                                   (eql (w:hex-owner fhx) (house-id dh))))
                            (w:hex-ring-within (camp-map camp) q r 1)))
         (def-hp-m (* (if (house-has-tech-p dh :blood-bronze-plates) 1.15f0 1.0f0)
                      (if (house-has-tech-p dh :imperial-drills) 1.10f0 1.0f0)
                      (if (eq (house-culture-id dh) :mountain-smiths) 1.06f0 1.0f0)
                      (if (officer-has-trait-p dg :disciplined) 1.10f0 1.0f0)
                      (if (officer-has-trait-p dg :iron-wall) 1.15f0 1.0f0)
                      (if near-fort-p 1.15f0 1.0f0)
                      (if (and def-a (army-entrenched-p def-a)) 1.20f0 1.0f0)
                      (if (house-has-deposit-p camp (house-id dh) :iron) 1.08f0 1.0f0)
                      (if (and dg (>= (officer-rank dg) 2)) 1.06f0 1.0f0)
                      (if (>= (officer-veteran-tier dg) 2) 1.04f0 1.0f0)
                      (if (>= (army-guard-tier def-a) 2) 1.06f0 1.0f0)
                      (if (and def-a (plusp (army-fire-scorched-turns def-a))) 0.85f0 1.0f0)
                      (if def-oath-p 1.10f0 1.0f0)))
         (att-atk-m (* (if (and (eq arena :water) (house-has-tech-p ah :deep-water-fleets)) 1.15f0 1.0f0)
                       (if (and (eq arena :ford) (house-has-tech-p ah :river-ambush-lore)) 1.10f0 1.0f0)
                       (if (and (eq arena :ford) (officer-has-trait-p ag :ford-warden)) 1.12f0 1.0f0)
                       (if (and (eq arena :water) (officer-has-trait-p ag :river-rat)) 1.12f0 1.0f0)
                       (if (officer-has-trait-p ag :shock-rider) 1.10f0 1.0f0)
                       (if (officer-has-trait-p ag :peerless-duelist) 1.05f0 1.0f0)
                       (if (and (eq arena :siege) (officer-has-trait-p ag :siege-breaker)) 1.08f0 1.0f0)
                       (if (house-has-deposit-p camp (house-id ah) :horses) 1.08f0 1.0f0)
                       (if (and ag (>= (officer-rank ag) 2)) 1.06f0 1.0f0)
                       (case (officer-veteran-tier ag) (2 1.08f0) (1 1.04f0) (t 1.0f0))
                       (case (army-guard-tier att-a) (2 1.06f0) (1 1.04f0) (t 1.0f0))
                       (if ambush-p 1.10f0 1.0f0)
                       (if nemesis-p 1.08f0 1.0f0)
                       (if (plusp (army-remount-turns att-a)) 1.08f0 1.0f0)
                       (if att-oath-p 1.10f0 1.0f0)))
         (def-atk-m (* (if (and (eq arena :water) (house-has-tech-p dh :deep-water-fleets)) 1.15f0 1.0f0)
                       (if (and (eq arena :ford) (house-has-tech-p dh :river-ambush-lore)) 1.10f0 1.0f0)
                       (if (and (eq arena :ford) (officer-has-trait-p dg :ford-warden)) 1.12f0 1.0f0)
                       (if (and (eq arena :water) (officer-has-trait-p dg :river-rat)) 1.12f0 1.0f0)
                       (if (officer-has-trait-p dg :shock-rider) 1.10f0 1.0f0)
                       (if (officer-has-trait-p dg :peerless-duelist) 1.05f0 1.0f0)
                       (if (house-has-deposit-p camp (house-id dh) :horses) 1.08f0 1.0f0)
                       (if (and dg (>= (officer-rank dg) 2)) 1.06f0 1.0f0)
                       (case (officer-veteran-tier dg) (2 1.08f0) (1 1.04f0) (t 1.0f0))
                       (case (army-guard-tier def-a) (2 1.06f0) (1 1.04f0) (t 1.0f0))
                       (if def-beacon-p 1.08f0 1.0f0)
                       (if nemesis-p 1.08f0 1.0f0)
                       (if (and def-a (plusp (army-remount-turns def-a))) 1.08f0 1.0f0)
                       (if def-oath-p 1.10f0 1.0f0)))
         (att-shock (+ (if (house-has-tech-p ah :eclipsed-banners) 10f0 0f0)
                       (if (house-has-tech-p ah :star-cartography) 4f0 0f0)
                       (if (and (eq (army-ritual att-a) :wind-fire) (house-has-tech-p ah :ashen-wind-sails)) 6f0 0f0)
                       (if (house-has-deposit-p camp (house-id ah) :ley-stone) 5f0 0f0)
                       (if (officer-has-trait-p ag :wind-caller) 8f0 0f0)))
         (def-shock (+ (if (house-has-tech-p dh :eclipsed-banners) 10f0 0f0)
                       (if (house-has-tech-p dh :star-cartography) 4f0 0f0)
                       (if (house-has-deposit-p camp (house-id dh) :ley-stone) 5f0 0f0)
                       (if (officer-has-trait-p dg :wind-caller) 8f0 0f0)))
         (siege-starv (if def-c (max 0.45f0 (- 1.0f0 (* 0.15f0 (float (city-besieged-turns def-c) 1f0)))) 1.0f0))
         (gate-m (* siege-starv
                    (if (eq (house-culture-id dh) :mountain-smiths) 1.12f0 1.0f0)
                    (if (house-has-tech-p dh :star-fortifications) 1.45f0 1.0f0)
                    (if (officer-has-trait-p dg :iron-wall) 1.25f0 1.0f0)
                    (if (officer-has-trait-p ag :siege-breaker) 0.88f0 1.0f0))))
    (b:make-battle*
     :seed (d:next-u32 (camp-rng camp))
     :arena arena :terrain (w:hex-terrain hx) :season (camp-season camp) :omen (camp-omen camp)
     :att-name (army-name att-a) :def-name (if def-a (army-name def-a) (city-name def-c))
     :att-gen-name (if ag (officer-name ag) (army-name att-a))
     :def-gen-name (if dg (officer-name dg) (if def-c (format nil "~a Captain" (city-name def-c)) "Garrison Captain"))
     :att-color (d:culture-color (d:find-culture (house-culture-id ah)))
     :def-color (d:culture-color (d:find-culture (house-culture-id dh)))
     :att-formation (if (house-player-p ah)
                        (army-formation att-a)
                        (choose-tactical-formation ah arena (if def-a (army-formation def-a) :tortoise-shell)
                                                   :general-gui (if ag (officer-gui ag) 60)
                                                   :default-formation (army-formation att-a)
                                                   :rng (camp-rng camp)))
     :def-formation (if (house-player-p dh)
                        (if def-a (army-formation def-a) :tortoise-shell)
                        (choose-tactical-formation dh arena (army-formation att-a)
                                                   :general-gui (if dg (officer-gui dg) 60)
                                                   :default-formation (if def-a (army-formation def-a) :tortoise-shell)
                                                   :rng (camp-rng camp)))
     :att-squads (or (army-squads att-a) '(:bronze-spear))
     :def-squads def-sq
     :att-cmd (min 115 (+ (if ag (officer-cmd ag) 60) lt-cmd-a))
     :def-cmd (min 115 (+ (if dg (officer-cmd dg) 62) lt-cmd-d))
     :att-val (min 115 (+ (if ag (officer-val ag) 60) lt-val-a (if (officer-has-trait-p ag :proud) 8 0) (if (officer-has-trait-p ag :peerless-duelist) 6 0) (if nemesis-p 8 0)))
     :def-val (min 115 (+ (if dg (officer-val dg) 60) lt-val-d (if (officer-has-trait-p dg :proud) 8 0) (if (officer-has-trait-p dg :peerless-duelist) 6 0) (if nemesis-p 8 0)))
     :att-gui (min 115 (+ (if ag (officer-gui ag) 58) lt-gui-a))
     :def-gui (min 115 (+ (if dg (officer-gui dg) 58) lt-gui-d))
     :att-supply (army-supply att-a) :def-supply (if def-a (army-supply def-a) (if (and def-c (>= (city-besieged-turns def-c) 2)) 65 100))
     :att-ritual (army-ritual att-a) :def-ritual (and def-a (army-ritual def-a))
     :att-hp-mult att-hp-m :def-hp-mult def-hp-m
     :att-atk-mult att-atk-m :def-atk-mult def-atk-m
     :att-ritual-shock att-shock :def-ritual-shock def-shock
     :gate-hp-mult gate-m
     :wall-level (if def-c (city-wall-level def-c) 0)
     :ambush-p ambush-p :nemesis-p nemesis-p
     :att-guard-p (>= (army-guard-tier att-a) 2)
     :def-guard-p (>= (army-guard-tier def-a) 2)
     :att-scorched-p (plusp (army-fire-scorched-turns att-a))
     :def-scorched-p (and def-a (plusp (army-fire-scorched-turns def-a)))
     :att-remount-p (plusp (army-remount-turns att-a))
     :def-remount-p (and def-a (plusp (army-remount-turns def-a)))
     :att-canal-p (and (house-player-p ah) (plusp (camp-canal-turns camp)))
     :def-canal-p (and (house-player-p dh) (plusp (camp-canal-turns camp))))))

(defun build-battle-report (camp clash)
  "Build a deterministic After-Action Battle Report plist for CLASH (works for both Watch & Instant Skip)."
  (let* ((bat (clash-battle clash))
         (att-f (d:find-formation (b:battle-att-formation bat)))
         (def-f (d:find-formation (b:battle-def-formation bat)))
         (att (find-army camp (clash-att-army-id clash)))
         (dc (and (clash-city-id clash) (find-city camp (clash-city-id clash))))
         (def (and (clash-def-army-id clash) (find-army camp (clash-def-army-id clash))))
         (att-o (and att (army-general-id att) (find-officer camp (army-general-id att))))
         (def-o (or (and def (army-general-id def) (find-officer camp (army-general-id def)))
                    (and dc (city-governor-id dc) (find-officer camp (city-governor-id dc)))))
         (cap-o (when (and (eq (b:battle-winner bat) :attacker) (b:battle-captured-p bat))
                  def-o))
         (loot-rid (when (and (eq (b:battle-winner bat) :attacker) (b:battle-looted-relic-p bat))
                     (or (and cap-o (officer-relic cap-o))
                         (let* ((dhid (or (and def (army-house-id def)) (and dc (city-house-id dc))))
                                (dh (and dhid (find-house camp dhid))))
                           (and dh (first (house-relics dh)))))))
         (att-all (count :att (b:battle-squads bat) :key #'b:bsquad-side))
         (def-all (count :def (b:battle-squads bat) :key #'b:bsquad-side))
         (att-srv (length (b:battle-surviving-squads bat :att)))
         (def-srv (length (b:battle-surviving-squads bat :def)))
         (win-p (eq (b:battle-winner bat) :attacker))
         (ctr (cond ((eq (d:formation-counters att-f) (d:formation-id def-f)) :win)
                    ((eq (d:formation-counters def-f) (d:formation-id att-f)) :lose)
                    (t :even)))
         (duel-done (eq (b:battle-duel-state bat) :done))
         (gate-br (and (eq (b:battle-arena bat) :siege) (<= (b:battle-gate-hp bat) 0f0)))
         (medals
           (remove nil
                   (list (when (and duel-done (eq (b:battle-duel-winner bat) :attacker)) :duel-champion)
                         (when (and win-p gate-br) :gate-breaker)
                         (when (and win-p (= att-srv (max 1 att-all))) :flawless-line)
                         (when (and win-p (eq ctr :win)) :tactical-master)
                         (when (and win-p (b:battle-ambush-p bat)) :ambush-strike)
                         (when (if win-p (b:battle-att-rally-fired bat) (b:battle-def-rally-fired bat)) :heroic-rally)
                         (when cap-o :captive-seized)
                         (when loot-rid :relic-trophy)
                         (when (not win-p) :iron-defense)))))
    (list :winner (b:battle-winner bat)
          :arena (b:battle-arena bat)
          :att-name (b:battle-att-name bat) :def-name (b:battle-def-name bat)
          :att-gen (b:battle-att-gen-name bat) :def-gen (b:battle-def-gen-name bat)
          :att-gen-id (and att-o (officer-id att-o)) :def-gen-id (and def-o (officer-id def-o))
          :att-formation (d:formation-name att-f) :def-formation (d:formation-name def-f)
          :counter ctr
          :medals medals
          :att-morale (round (b:battle-att-morale bat)) :def-morale (round (b:battle-def-morale bat))
          :att-surviving att-srv :att-total (max 1 att-all)
          :def-surviving def-srv :def-total (max 1 def-all)
          :duel-done-p duel-done
          :duel-winner (b:battle-duel-winner bat)
          :gate-breached-p gate-br
          :captured-city (and win-p dc (city-name dc))
          :captured-officer (and cap-o (officer-name cap-o))
          :looted-relic (let ((rd (and loot-rid (d:find-relic loot-rid)))) (and rd (d:relic-name rd)))
          :highlights (subseq (b:battle-log bat) 0 (min 3 (length (b:battle-log bat)))))))

(defun apply-battle-outcome (camp clash &key (refresh-supply-p t))
  "Apply finished battle result to armies, cities, officer captives, and relics."
  (let* ((bat (clash-battle clash))
         (att (find-army camp (clash-att-army-id clash)))
         (def (and (clash-def-army-id clash) (find-army camp (clash-def-army-id clash))))
         (dc  (and (clash-city-id clash) (find-city camp (clash-city-id clash)))))
    (unless (b:battle-done-p bat) (b:resolve-battle-instant bat))
    ;; Record memorable 1v1 Officer Duels into Court Dispatch & Dynasty History!
    (when (eq (b:battle-duel-state bat) :done)
      (let ((msg (format nil "OFFICER DUEL: ~a ~a ~a at (~d,~d)!"
                         (b:battle-att-gen-name bat)
                         (if (eq (b:battle-duel-winner bat) :attacker) "bested" "fell to")
                         (b:battle-def-gen-name bat) (clash-q clash) (clash-r clash))))
        (push (list :duel (camp-turn camp) msg (clash-q clash) (clash-r clash)) (camp-history camp))
        (record-chronicle camp :duel msg)
        (when (or (and att (house-player-p (find-house camp (army-house-id att))))
                  (and def (house-player-p (find-house camp (army-house-id def))))
                  (and dc  (house-player-p (find-house camp (city-house-id dc)))))
          (push msg (camp-dispatch camp)))))
    ;; Engrave Historic War-Memorial Stele on land battlefields (especially 1v1 Officer Duels!)
    (let ((bhx (and (w:in-bounds-p (camp-map camp) (clash-q clash) (clash-r clash))
                    (w:hex-at (camp-map camp) (clash-q clash) (clash-r clash)))))
      (when (and bhx (not (member (w:hex-terrain bhx) '(:sea :river)))
                 (null (w:hex-battle-memorial bhx))
                 (or (eq (b:battle-duel-state bat) :done) (null dc)))
        (setf (w:hex-battle-memorial bhx)
              (if (eq (b:battle-duel-state bat) :done)
                  (format nil "Y~d ~a: Duel of ~a vs ~a"
                          (camp-year camp) (d:season-label (camp-season camp))
                          (b:battle-att-gen-name bat) (b:battle-def-gen-name bat))
                  (format nil "Y~d ~a: Clash of ~a & ~a"
                          (camp-year camp) (d:season-label (camp-season camp))
                          (b:battle-att-name bat) (b:battle-def-name bat))))))
    ;; Organic RotK X Nemesis Rivalry forged when opposing Generals cross blades in a 1v1 Officer Duel!
    (when (and (eq (b:battle-duel-state bat) :done) att def
               (army-general-id att) (army-general-id def))
      (forge-officer-rivalry camp (army-general-id att) (army-general-id def)))
    (if (eq (b:battle-winner bat) :attacker)
        (progn
          (when att
            (setf (army-squads att) (or (b:battle-surviving-squads bat :att) '(:bronze-spear))
                  (army-q att) (clash-q clash) (army-r att) (clash-r clash))
            (incf (army-wins att))
            (when (and (house-player-p (find-house camp (army-house-id att)))
                       (member (army-wins att) '(3 6)))
              (let ((hmsg (if (= (army-wins att) 6)
                              (format nil "IMPERIAL GUARD BANNER! ~a earned Dragon-Banner Honors (+6% ATK & +6% HP)!" (army-name att))
                              (format nil "VETERAN BANNER! ~a earned Veteran Battle Honors (+4% ATK)!" (army-name att)))))
                (push hmsg (camp-dispatch camp))
                (record-chronicle camp :battle hmsg)))
            ;; Battlefield Veteran XP: victorious General & Lieutenants grow stronger over their mortal arc!
            (let ((ag (and (army-general-id att) (find-officer camp (army-general-id att))))
                  (l1 (and (army-lt1-id att) (find-officer camp (army-lt1-id att))))
                  (l2 (and (army-lt2-id att) (find-officer camp (army-lt2-id att)))))
              (when ag
                (incf (officer-wins ag))
                (let ((duel-win (and (eq (b:battle-duel-state bat) :done)
                                     (eq (b:battle-duel-winner bat) :attacker))))
                  (when duel-win (incf (officer-duels ag)))
                  (when dc (incf (officer-sieges ag)))
                  (setf (officer-cmd ag) (min 99 (+ (officer-cmd ag) 2))
                        (officer-val ag) (min 99 (+ (officer-val ag) (if duel-win 4 2)))
                        (officer-loyalty ag) (min 100 (+ (officer-loyalty ag) (if (or duel-win dc) 6 4))))
                  (maybe-evolve-officer-mastery camp ag)))
              (when l1 (incf (officer-wins l1)) (setf (officer-cmd l1) (min 99 (+ (officer-cmd l1) 1)) (officer-gui l1) (min 99 (+ (officer-gui l1) 1)) (officer-loyalty l1) (min 100 (+ (officer-loyalty l1) 3))))
              (when l2 (incf (officer-wins l2)) (setf (officer-cmd l2) (min 99 (+ (officer-cmd l2) 1)) (officer-gui l2) (min 99 (+ (officer-gui l2) 1)) (officer-loyalty l2) (min 100 (+ (officer-loyalty l2) 3))))
              ;; Organic RotK Sworn Brotherhood Oath when General & Lt triumph together!
              (when (and ag (or (>= (officer-wins ag) 2) (plusp (officer-duels ag))))
                (cond
                  ((and l1 (not (member (officer-id l1) (officer-oath-ids ag))))
                   (forge-sworn-oath camp (officer-id ag) (officer-id l1)))
                  ((and l2 (not (member (officer-id l2) (officer-oath-ids ag))))
                   (forge-sworn-oath camp (officer-id ag) (officer-id l2)))))))
          (when def
            (when (and (b:battle-captured-p bat) (army-general-id def) att)
              (let ((g (find-officer camp (army-general-id def))))
                (when g
                  (setf (officer-captive-by g) (army-house-id att) (officer-army-id g) nil)
                  (when (and (b:battle-looted-relic-p bat) (officer-relic g))
                    (let* ((rid (officer-relic g))
                           (ah (find-house camp (army-house-id att)))
                           (dh (find-house camp (army-house-id def))))
                      (setf (officer-relic g) nil)
                      (when dh (setf (house-relics dh) (remove rid (house-relics dh))))
                      (when ah (pushnew rid (house-relics ah)))
                      (let ((rmsg (format nil "RELIC SEIZED! ~a claimed ~a from ~a!"
                                          (army-name att) (d:relic-name (d:find-relic rid)) (officer-name g))))
                        (push rmsg (camp-dispatch camp))
                        (record-chronicle camp :archive rmsg))))
                  (push (format nil "Captured rival General ~a after routing ~a!" (officer-name g) (army-name def))
                        (camp-dispatch camp)))))
            (setf (camp-armies camp) (remove def (camp-armies camp))))
          (when (and dc att)
            (let ((old-hid (city-house-id dc))
                  (old-gov (and (city-governor-id dc) (find-officer camp (city-governor-id dc)))))
              (when (and old-gov (b:battle-captured-p bat))
                (setf (officer-captive-by old-gov) (army-house-id att) (officer-city-id old-gov) nil)
                (when (house-player-p (find-house camp (army-house-id att)))
                  (push (format nil "Captured Governor ~a when ~a fell!" (officer-name old-gov) (city-name dc))
                        (camp-dispatch camp))))
              (setf (city-house-id dc) (army-house-id att)
                    (city-governor-id dc) nil
                    (city-besieged-turns dc) 0
                    (city-wonder-turns dc) 0)
              (claim-commandery camp dc)
              (let* ((ah (find-house camp (army-house-id att)))
                     (oh (find-house camp old-hid))
                     (plunder (max 35 (min (if oh (house-coin oh) 60) (+ 45 (* 15 (city-pop dc))))))
                     (fell-dynasty-p (and oh (null (house-cities camp old-hid)))))
                (when ah
                  (incf (house-coin ah) plunder)
                  (when oh (setf (house-coin oh) (max 0 (- (house-coin oh) plunder))))
                  (when fell-dynasty-p
                    (incf (house-coin ah) 120)
                    (incf (house-grain ah) 60)
                    (incf (house-lore ah) 20)
                    ;; Absorb any remaining unequipped vault Relics from the fallen Dynasty!
                    (dolist (rid (copy-list (house-relics oh)))
                      (pushnew rid (house-relics ah))
                      (setf (house-relics oh) (remove rid (house-relics oh))))))
                (let ((cmsg (cond
                              ((city-wonder-p dc)
                               (format nil "WONDER SEIZED! ~a captured ~a's Mandate Grand Wonder (+~dC) — countdown reset!"
                                       (army-name att) (city-name dc) plunder))
                              (fell-dynasty-p
                               (format nil "DYNASTY FALLEN! ~a seized ~a, ending ~a (+~dC imperial spoils)!"
                                       (army-name att) (city-name dc) (house-name oh) (+ plunder 120)))
                              (t
                               (format nil "~a captured the walled city of ~a (+~dC war indemnity)!"
                                       (army-name att) (city-name dc) plunder)))))
                  (push cmsg (camp-dispatch camp))
                  (record-chronicle camp :battle cmsg))
                ;; Vassal Oaths: weakened rival down to 1 city may swear vassalage!
                (when (and ah (house-has-tech-p ah :vassal-oaths)
                           (= (length (house-cities camp old-hid)) 1)
                           (null (house-armies camp old-hid)))
                  (set-treaty camp (army-house-id att) old-hid :vassal)
                  (when (house-player-p ah)
                    (push (format nil "~a swore Fealty & Vassalage to your throne!" (house-name (find-house camp old-hid)))
                          (camp-dispatch camp))))))))
        ;; Defender won
        (progn
          (when def
            (setf (army-squads def) (or (b:battle-surviving-squads bat :def) '(:bronze-spear)))
            (incf (army-wins def))
            (when (and (house-player-p (find-house camp (army-house-id def)))
                       (member (army-wins def) '(3 6)))
              (let ((hmsg (if (= (army-wins def) 6)
                              (format nil "IMPERIAL GUARD BANNER! ~a earned Dragon-Banner Honors (+6% ATK & +6% HP)!" (army-name def))
                              (format nil "VETERAN BANNER! ~a earned Veteran Battle Honors (+4% ATK)!" (army-name def)))))
                (push hmsg (camp-dispatch camp))
                (record-chronicle camp :battle hmsg)))
            (let ((dg (and (army-general-id def) (find-officer camp (army-general-id def)))))
              (when dg
                (incf (officer-wins dg))
                (when (and (eq (b:battle-duel-state bat) :done) (eq (b:battle-duel-winner bat) :defender))
                  (incf (officer-duels dg)))
                (setf (officer-loyalty dg) (min 100 (+ (officer-loyalty dg) 4)))
                (maybe-evolve-officer-mastery camp dg))))
          (when dc (incf (city-besieged-turns dc)))
          (when att
            (setf (army-q att) (army-prev-q att) (army-r att) (army-prev-r att)
                  (army-target-q att) nil (army-target-r att) nil
                  (army-morale att) (max 25 (- (army-morale att) 30)))
            (let ((ag (and (army-general-id att) (find-officer camp (army-general-id att)))))
              (when ag
                (setf (officer-loyalty ag)
                      (max 10 (- (officer-loyalty ag) (if (officer-has-trait-p ag :proud) 6 3))))))
            (push (format nil "~a was repulsed at (~d,~d) and fell back." (army-name att) (clash-q clash) (clash-r clash))
                  (camp-dispatch camp)))))
    (setf (camp-pending-clashes camp) (remove clash (camp-pending-clashes camp)))
    (when refresh-supply-p (refresh-supply-tethers camp))
    bat))

(defun levy-emergency-squad (camp city-id &key (cost 140))
  "Spend COST Coin to immediately rally an Era-appropriate Infantry squad into a garrison Banner at CITY-ID."
  (let* ((c (find-city camp city-id))
         (h (and c (find-house camp (city-house-id c)))))
    (when (and c h (>= (house-coin h) cost))
      (let* ((hid (house-id h))
             (udef (or (d:best-unit-for-arm :infantry (house-techs h)) (d:find-unit :bronze-spear)))
             (existing (find-if (lambda (a)
                                  (and (eql (army-house-id a) hid)
                                       (eq (army-kind a) :banner)
                                       (< (length (army-squads a)) 6)
                                       (<= (w:hex-distance (city-q c) (city-r c) (army-q a) (army-r a)) 1)))
                                (camp-armies camp))))
        (decf (house-coin h) cost)
        (if existing
            (progn
              (setf (army-squads existing) (append (army-squads existing) (list (d:unit-id udef)))
                    (army-morale existing) (min 100 (+ (army-morale existing) 10)))
              existing)
            (let* ((g (spawn-officer camp hid :role :general))
                   (na (make-army :id (fresh-id camp)
                                  :name (format nil "~a Garrison" (city-name c))
                                  :house-id hid :kind :banner
                                  :q (city-q c) :r (city-r c) :prev-q (city-q c) :prev-r (city-r c)
                                  :general-id (officer-id g)
                                  :squads (list (d:unit-id udef) :bronze-spear)
                                  :formation (d:culture-formation (d:find-culture (house-culture-id h))))))
              (setf (officer-army-id g) (army-id na))
              (push na (camp-armies camp))
              (refresh-supply-tethers camp)
              na))))))

(defun complete-city-build (camp c item &key (refresh-supply-p t))
  (let* ((bid (car item)) (coords (cdr item))
         (h (find-house camp (city-house-id c)))
         (wm (camp-map camp))
         (hx (and coords (w:hex-at wm (car coords) (cdr coords)))))
    (case bid
      ((:terraced-farm :iron-mine :river-port :watchtower :frontier-fort)
       (let ((target (or hx (pick-tile-for-build camp c bid))))
         (when target
           (setf (w:hex-improvement target) bid)
           (when (eq bid :river-port) (setf (city-port-p c) t))
           (when (eq bid :watchtower) (reveal-around camp (house-id h) (w:hex-q target) (w:hex-r target) 5))
           (when (and refresh-supply-p (eq bid :frontier-fort)) (refresh-supply-tethers camp)))))
      (:stone-road
       (let ((target (or hx (pick-tile-for-build camp c bid))))
         (when target
           (if (eq (w:hex-terrain target) :river)
               (setf (w:hex-bridge-p target) t)
               (progn
                 (setf (w:hex-road-p target) t)
                 (when (or (house-has-tech-p h :timber-bridges) (house-has-tech-p h :sunken-pilings))
                   (dolist (nb (w:hex-neighbors wm (w:hex-q target) (w:hex-r target)))
                     (let ((nhx (w:hex-at wm (car nb) (cdr nb))))
                       (when (eq (w:hex-terrain nhx) :river) (setf (w:hex-bridge-p nhx) t)))))))
           (when refresh-supply-p (refresh-supply-tethers camp)))))
      (:granary (setf (city-granary-p c) t))
      (:academy (setf (city-academy-p c) t))
      (:citadel-walls (setf (city-wall-level c) (min 3 (1+ (city-wall-level c)))))
      (:grand-wonder
       (setf (city-wonder-p c) t (city-wonder-turns c) 0)
       (let ((wmsg (if (house-player-p h)
                       (format nil "MANDATE WONDER! ~a completed the Grand Wonder — hold 12 Seasons for Victory!" (city-name c))
                       (format nil "WARNING! Rival ~a raised a Mandate Grand Wonder at ~a (~d,~d) — contest it!"
                               (house-name h) (city-name c) (city-q c) (city-r c)))))
         (push wmsg (camp-dispatch camp))
         (record-chronicle camp :wonder (format nil "~a raised the Mandate Grand Wonder at ~a!" (house-name h) (city-name c))))
       ;; Continental Anti-Wonder Coalition: independent Rival Houses rally to contest the Mandate!
       (let ((coalition-names nil))
         (dolist (rh (camp-houses camp))
           (let ((rhid (house-id rh)))
             (when (and (not (house-player-p rh))
                        (not (eql rhid (house-id h)))
                        (house-cities camp rhid)
                        (not (member (house-treaty-with camp rhid (house-id h)) '(:vassal :alliance :war))))
               (set-treaty camp rhid (house-id h) :war)
               (push (house-name rh) coalition-names))))
         (when coalition-names
           (let ((cmsg (format nil "ANTI-WONDER COALITION! ~{~a~^, ~} declared war to contest ~a!"
                               (nreverse coalition-names) (city-name c))))
             (push cmsg (camp-dispatch camp))
             (record-chronicle camp :war cmsg)))))
      (:settler-expedition
       (push (make-army :id (fresh-id camp) :name "Settler Expedition" :house-id (house-id h) :kind :settler
                        :q (city-q c) :r (city-r c) :prev-q (city-q c) :prev-r (city-r c)
                        :squads '(:bronze-spear) :formation :tortoise-shell)
             (camp-armies camp)))
      ((:levy-infantry :levy-ranged :levy-cavalry :levy-siege :levy-ritualist)
       (let* ((arm-kw (ecase bid
                        (:levy-infantry :infantry) (:levy-ranged :ranged)
                        (:levy-cavalry :cavalry) (:levy-siege :siege) (:levy-ritualist :ritualist)))
              (udef (d:best-unit-for-arm arm-kw (house-techs h)))
              (existing (find-if (lambda (a) (and (eql (army-house-id a) (house-id h))
                                                  (eq (army-kind a) :banner)
                                                  (< (length (army-squads a)) 6)
                                                  (<= (w:hex-distance (city-q c) (city-r c) (army-q a) (army-r a)) 2)))
                                 (camp-armies camp)))
              (banner-cnt (count-house-banners camp (house-id h))))
         (when udef
           (cond
             (existing
              (setf (army-squads existing) (append (army-squads existing) (list (d:unit-id udef)))))
             ((< banner-cnt (min 6 (+ 1 (count-house-cities camp (house-id h)))))
              (let ((g (spawn-officer camp (house-id h) :role :general)))
                (push (make-army :id (fresh-id camp) :name (format nil "~a Banner" (city-name c))
                                 :house-id (house-id h) :kind :banner
                                 :q (city-q c) :r (city-r c) :prev-q (city-q c) :prev-r (city-r c)
                                 :general-id (officer-id g) :squads (list (d:unit-id udef) :bronze-spear)
                                 :formation (d:culture-formation (d:find-culture (house-culture-id h))))
                      (camp-armies camp)))))))))
    (when (house-player-p h)
      (push (format nil "~a completed ~a." (city-name c) (d:build-name (d:find-build bid)))
            (camp-dispatch camp)))))

(defun house-min-city-distance (camp hid-a hid-b)
  "Nearest hex distance between any city of HID-A and any city of HID-B (999 if either has none; zero-alloc)."
  (declare (optimize (speed 3) (safety 1)) (type fixnum hid-a hid-b))
  (let ((best 999)
        (cities (camp-cities camp)))
    (declare (type fixnum best))
    (dolist (a cities best)
      (when (= (city-house-id a) hid-a)
        (let ((aq (city-q a)) (ar (city-r a)))
          (dolist (b cities)
            (when (= (city-house-id b) hid-b)
              (let ((d (w:hex-distance aq ar (city-q b) (city-r b))))
                (declare (type fixnum d))
                (when (< d best) (setf best d))))))))))

(defun house-diplomacy-summary (camp hid)
  "Return (values war-names pact-names) for living houses relative to HID."
  (let ((wars nil) (pacts nil))
    (dolist (oh (camp-houses camp))
      (let ((ohid (house-id oh)))
        (when (and (not (= ohid hid)) (house-has-cities-p camp ohid))
          (let ((tr (house-treaty-with camp hid ohid)))
            (cond
              ((eq tr :war) (push (house-name oh) wars))
              ((member tr '(:alliance :trade :vassal)) (push (house-name oh) pacts)))))))
    (values (nreverse wars) (nreverse pacts))))

(defun run-continental-diplomacy (camp)
  "Emergent AI-vs-AI continental diplomacy: border wars, peace accords, trade pacts & alliances.
   At most one headline diplomatic event per 6-turn cycle so Dispatch & Chronicle remain crisp."
  (let* ((rng (camp-rng camp))
         (rivals (remove-if (lambda (h)
                              (or (house-player-p h)
                                  (null (house-cities camp (house-id h)))
                                  (some (lambda (other)
                                          (and (not (eql (house-id other) (house-id h)))
                                               (eq (house-treaty-with camp (house-id other) (house-id h)) :vassal)))
                                        (camp-houses camp))))
                            (camp-houses camp))))
    (loop for tail on rivals
          for ha = (car tail) do
      (dolist (hb (cdr tail))
        (let* ((ida (house-id ha)) (idb (house-id hb))
               (tr (house-treaty-with camp ida idb))
               (ca (house-cities camp ida)) (cb (house-cities camp idb))
               (ba (count-if (lambda (a) (eq (army-kind a) :banner)) (house-armies camp ida)))
               (bb (count-if (lambda (a) (eq (army-kind a) :banner)) (house-armies camp idb)))
               (dist (house-min-city-distance camp ida idb)))
          (cond
            ;; 1. Exhaustion or Stalemate Peace Accord (:war -> :peace)
            ((and (eq tr :war)
                  (not (some #'city-wonder-p ca))
                  (not (some #'city-wonder-p cb))
                  (or (<= (length ca) 1) (<= (length cb) 1)
                      (zerop ba) (zerop bb) (d:rng-chance rng 18)))
             (set-treaty camp ida idb :peace)
             (let ((msg (format nil "CONTINENT WIRE: ~a and ~a signed a Border Peace Accord."
                                (house-name ha) (house-name hb))))
               (push msg (camp-dispatch camp))
               (record-chronicle camp :decree msg))
             (return-from run-continental-diplomacy :peace))
            ;; 2. Emergent Frontier Border War (:peace/:trade -> :war)
            ((and (member tr '(:peace :trade))
                  (<= dist 13))
             (let* ((pa (house-military-power camp ida))
                    (pb (house-military-power camp idb))
                    (wars-a (count :war (house-treaties ha) :key #'cdr))
                    (wars-b (count :war (house-treaties hb) :key #'cdr))
                    (agg (cond
                           ((and (>= ba 2) (< wars-a 2)
                                 (or (eq (house-culture-id ha) :steppe-horselords)
                                     (>= (* pa 100) (* pb 112))))
                            (cons ha hb))
                           ((and (>= bb 2) (< wars-b 2)
                                 (or (eq (house-culture-id hb) :steppe-horselords)
                                     (>= (* pb 100) (* pa 112))))
                            (cons hb ha))
                           (t nil))))
               (when (and agg
                          (d:rng-chance rng (if (eq (house-culture-id (car agg)) :steppe-horselords) 32 22)))
                 (set-treaty camp (house-id (car agg)) (house-id (cdr agg)) :war)
                 (let ((msg (format nil "CONTINENT WIRE: ~a declared WAR on ~a over frontier commanderies!"
                                    (house-name (car agg)) (house-name (cdr agg)))))
                   (push msg (camp-dispatch camp))
                   (record-chronicle camp :war msg))
                 (return-from run-continental-diplomacy :war))))
            ;; 3. Common-Enemy Coalition or Regional Trade/Alliance Accord
            ((member tr '(:peace :trade))
             (let ((shared-foe
                     (some (lambda (third)
                             (let ((id3 (house-id third)))
                               (and (not (eql id3 ida)) (not (eql id3 idb))
                                    (eq (house-treaty-with camp ida id3) :war)
                                    (eq (house-treaty-with camp idb id3) :war))))
                           (camp-houses camp))))
               (when (and (or shared-foe (<= dist 16))
                          (d:rng-chance rng (if shared-foe 38 22)))
                 (let ((next-tr (if (eq tr :peace) :trade :alliance)))
                   (set-treaty camp ida idb next-tr)
                   (let ((msg (format nil "CONTINENT WIRE: ~a & ~a ~a!"
                                      (house-name ha) (house-name hb)
                                      (if (eq next-tr :alliance) "swore a Mutual Alliance" "forged a Trade Pact"))))
                     (push msg (camp-dispatch camp))
                     (record-chronicle camp :decree msg))
                   (return-from run-continental-diplomacy next-tr)))))))))
    nil))

(defun check-victories (camp)
  (let* ((total-cities (max 1 (length (camp-cities camp))))
         (ph (player-house camp))
         (pid (house-id ph))
         (p-cities (count-house-cities camp pid))
         (vassal-cities (loop for h in (camp-houses camp)
                              when (eq :vassal (cdr (assoc (house-id h) (house-treaties ph))))
                                sum (count-house-cities camp (house-id h))))
         (thresh (if (house-has-tech-p ph :mandate-charter) 0.55f0 0.65f0)))
    (cond
      ((and (>= total-cities 6) (>= (/ (float (+ p-cities vassal-cities) 1f0) total-cities) thresh))
       (setf (camp-victory camp) :hegemony
             (camp-victory-reason camp) "Hegemony Victory: The realm bows beneath your Imperial Seal!"))
      ((some (lambda (c) (and (= (city-house-id c) pid) (city-wonder-p c) (>= (city-wonder-turns c) 12)))
             (camp-cities camp))
       (setf (camp-victory camp) :mandate
             (camp-victory-reason camp) "Mandate of Heaven: You held the Grand Imperial Wonder for 12 seasons!"))
      ((house-has-tech-p ph :crown-of-silent-star)
       (setf (camp-victory camp) :ascendancy
             (camp-victory-reason camp) "Lost Archive Ascendancy: You united the Imperial Canon and the Crown of the Silent Star!"))
      ((some (lambda (c)
               (and (not (= (city-house-id c) pid))
                    (city-wonder-p c)
                    (>= (city-wonder-turns c) 24)
                    (>= (count-house-cities camp (city-house-id c)) 3)
                    (not (member (house-treaty-with camp pid (city-house-id c)) '(:vassal :alliance)))))
             (camp-cities camp))
       (let* ((wc (find-if (lambda (c)
                             (and (not (= (city-house-id c) pid))
                                  (city-wonder-p c) (>= (city-wonder-turns c) 24)
                                  (>= (count-house-cities camp (city-house-id c)) 3)
                                  (not (member (house-treaty-with camp pid (city-house-id c)) '(:vassal :alliance)))))
                           (camp-cities camp)))
              (wh (and wc (find-house camp (city-house-id wc)))))
         (setf (camp-victory camp) :defeat
               (camp-victory-reason camp)
               (format nil "Rival Mandate Fall: ~a held the Grand Imperial Wonder at ~a for 24 seasons!"
                       (if wh (house-name wh) "A Rival House") (if wc (city-name wc) "their capital")))))
      ((and (> (camp-turn camp) 1) (= p-cities 0)
            (not (dolist (a (camp-armies camp) nil)
                   (when (and (= (army-house-id a) pid) (eq (army-kind a) :settler)) (return t)))))
       (setf (camp-victory camp) :defeat
             (camp-victory-reason camp) "Dynastic Fall: Every Commandery seat of your house has fallen — study the Annals & Era Replay to forge a new Dynasty!"))
      ((>= (camp-turn camp) 160)
       (setf (camp-victory camp) :score
             (camp-victory-reason camp) (format nil "Era Cap (Year 40): Dynastic Reign concluded with Score ~d (~d Cities, ~d Techs)."
                                                (house-score camp ph) p-cities (length (house-techs ph))))))))

(defun end-turn-wego (camp)
  "Execute one complete simultaneous WeGo seasonal turn."
  ;; Resolve any leftover pending clashes before advancing
  (dolist (cl (copy-list (camp-pending-clashes camp)))
    (apply-battle-outcome camp cl))
  (when (plusp (camp-census-cd camp))
    (decf (camp-census-cd camp)))
  (when (plusp (camp-banquet-cd camp))
    (decf (camp-banquet-cd camp)))
  (when (plusp (camp-jubilee-cd camp))
    (decf (camp-jubilee-cd camp)))
  (when (plusp (camp-exam-cd camp))
    (decf (camp-exam-cd camp)))
  (when (plusp (camp-foundry-cd camp))
    (decf (camp-foundry-cd camp)))
  (when (plusp (camp-remount-cd camp))
    (decf (camp-remount-cd camp)))
  (when (plusp (camp-conclave-cd camp))
    (decf (camp-conclave-cd camp)))
  (when (plusp (camp-canal-cd camp))
    (decf (camp-canal-cd camp)))
  (when (plusp (camp-canal-turns camp))
    (decf (camp-canal-turns camp)))
  (when (plusp (camp-sweep-cd camp))
    (decf (camp-sweep-cd camp)))
  (when (plusp (camp-sweep-turns camp))
    (decf (camp-sweep-turns camp)))
  (when (plusp (camp-fortify-cd camp))
    (decf (camp-fortify-cd camp)))
  (dolist (c (camp-cities camp))
    (when (plusp (city-fire-ship-cd c))
      (decf (city-fire-ship-cd c))))
  (dolist (a (camp-armies camp))
    (when (plusp (army-fire-scorched-turns a))
      (decf (army-fire-scorched-turns a)))
    (when (plusp (army-remount-turns a))
      (decf (army-remount-turns a))))
  (setf (camp-dispatch camp) nil)
  (let ((wm (camp-map camp))
        (season (camp-season camp))
        (omen-def (d:find-omen (camp-omen camp)))
        (battle-refreshed-p nil)
        (build-supply-dirty-p nil))
    ;; 1. Collect active Bandit Camps & Unexcavated Monoliths ONCE in exact row-major order, then run AI & Governors
    (let ((bvec *turn-bandits*) (mvec *turn-monoliths*)
          (bn 0) (mn 0)
          (hexes (w:wmap-hexes wm)))
      (declare (type (simple-array t (32)) bvec mvec)
               (type (simple-array t (*)) hexes)
               (type (integer 0 32) bn mn))
      (loop for i of-type fixnum from (1- (length hexes)) downto 0 do
        (let ((hx (aref hexes i)))
          (when (and (eq (w:hex-improvement hx) :bandit-camp) (< bn 32))
            (setf (svref bvec bn) hx) (incf bn))
          (when (and (eq (w:hex-deposit hx) :monolith) (eq (w:hex-ruin-state hx) :unexcavated) (< mn 32))
            (setf (svref mvec mn) hx) (incf mn))))
      (dolist (h (camp-houses camp))
        (if (house-player-p h)
            (dolist (c (house-cities camp (house-id h))) (run-governor-mandate camp c))
            (run-rival-ai camp h bn mn))))

    ;; 2. Simultaneous WeGo Army Movement & Collision Detection (only engage hostile houses at WAR or defending!)
    (dolist (a (copy-list (camp-armies camp)))
      (setf (army-prev-q a) (army-q a) (army-prev-r a) (army-r a))
      (when (and (army-target-q a) (army-target-r a)
                 (not (and (= (army-q a) (army-target-q a)) (= (army-r a) (army-target-r a)))))
        (let* ((h (find-house camp (army-house-id a)))
               (fm-ok (and (army-forced-march-p a)
                           (>= (army-morale a) 40)
                           (>= (house-grain h) 20)))
               (base-steps (if (and (eq season :spring) (not (house-has-tech-p h :stone-causeways))) 1 2))
               (steps (+ base-steps
                         (if fm-ok 1 0)
                         (if (plusp (army-remount-turns a)) 1 0)
                         (if (house-has-tech-p h :dynastic-highways) 1 0)
                         (if (and (army-embarked-p a) (or (house-has-tech-p h :deep-water-fleets) (house-has-tech-p h :ashen-wind-sails))) 1 0)))
               (eriv (house-can-embark-river-p camp h))
               (esea (house-can-embark-sea-p camp h)))
          (cond
            (fm-ok
             (decf (house-grain h) 20)
             (setf (army-morale a) (max 25 (- (army-morale a) 10)))
             (when (house-player-p h)
               (push (format nil "FORCED MARCH! ~a pressed double-time (+1 Hex, -20 Grain, -10 Morale)."
                             (army-name a))
                     (camp-dispatch camp))))
            ((army-forced-march-p a)
             (setf (army-forced-march-p a) nil)))
          (let ((rem steps)
                (hwy-used nil))
            (loop while (plusp rem) do
              (let ((next (w:find-step-toward wm (army-q a) (army-r a) (army-target-q a) (army-target-r a)
                                              (if (rivers-frozen-p camp) :winter season)
                                              :can-embark-river eriv :can-embark-sea esea)))
                (unless next (return))
                (let* ((from-hx (w:hex-at wm (army-q a) (army-r a)))
                       (nq (car next)) (nr (cdr next))
                       (other (army-at camp nq nr))
                       (ecity (city-at camp nq nr))
                       (foe-hid (or (and other (not (eql (army-house-id other) (house-id h))) (army-house-id other))
                                    (and ecity (not (eql (city-house-id ecity) (house-id h))) (city-house-id ecity))))
                       (at-war-p (and foe-hid (eq (house-treaty-with camp (house-id h) foe-hid) :war))))
                  (cond
                    ;; Hostile collision! Player marching into a neutral/peace target declares war; AI respects Peace/Alliance!
                    ((and foe-hid (or at-war-p (house-player-p h)))
                     (unless at-war-p
                       (set-treaty camp (house-id h) foe-hid :war)
                       (when (house-player-p h)
                         (push (format nil "WAR DECLARED on ~a as ~a crossed the frontier!"
                                       (house-name (find-house camp foe-hid)) (army-name a))
                               (camp-dispatch camp))))
                     (let* ((bat (make-clash-battle camp a other ecity nq nr))
                            (cl (make-pending-clash :att-army-id (army-id a)
                                                    :def-army-id (and other (army-id other))
                                                    :city-id (and ecity (city-id ecity))
                                                    :q nq :r nr :battle bat)))
                       (if (or (house-player-p h)
                               (and other (house-player-p (find-house camp (army-house-id other))))
                               (and ecity (house-player-p (find-house camp (city-house-id ecity)))))
                           (push cl (camp-pending-clashes camp))
                           (progn
                             (apply-battle-outcome camp cl :refresh-supply-p nil)
                             (setf battle-refreshed-p t))))
                     (return))
                    ;; Peaceful/Allied foreign army or city blocks passage without fighting
                    (foe-hid
                     (setf (army-target-q a) nil (army-target-r a) nil)
                     (return))
                    ;; Clear move (Civ II / RotK Imperial Highway: +1 free step per turn when marching Road/Bridge -> Road/Bridge!)
                    (t
                     (setf (army-q a) nq (army-r a) nr (army-entrenched-p a) nil)
                     (let ((hx (w:hex-at wm nq nr)))
                       (if (and (not hwy-used)
                                from-hx (or (w:hex-road-p from-hx) (w:hex-bridge-p from-hx))
                                hx (or (w:hex-road-p hx) (w:hex-bridge-p hx)))
                           (setf hwy-used t)
                           (decf rem))
                       (setf (army-embarked-p a) (and (member (w:hex-terrain hx) '(:river :sea)) t))
                       (when (and (eq (w:hex-deposit hx) :monolith) (eq (w:hex-ruin-state hx) :unexcavated))
                         (excavate-monolith camp a hx))
                       (when (and (eq (army-kind a) :banner) (eq (w:hex-improvement hx) :bandit-camp))
                         (suppress-bandit-camp camp a hx)))
                     (when (house-player-p h)
                       (reveal-around camp (house-id h) nq nr (house-vision-range h)))
                     (when (and (= nq (army-target-q a)) (= nr (army-target-r a)))
                       (setf (army-target-q a) nil (army-target-r a) nil)
                       (return)))))))))))

    ;; Refresh supply tethers ONCE after all Step 2 AI-vs-AI clashes (exact match before Step 2b raid check!)
    (when battle-refreshed-p (refresh-supply-tethers camp))

    ;; 2b. Active Enemy Supply-Caravan Raiding: Banner standing on a warring foe's Grain Tether plunders +35 Grain!
    (dolist (a (camp-armies camp))
      (when (eq (army-kind a) :banner)
        (let ((h (find-house camp (army-house-id a)))
              (aq (army-q a)) (ar (army-r a)))
          (declare (type fixnum aq ar))
          (when h
            (let ((hid (house-id h)))
              (declare (type fixnum hid))
              (dolist (ea (camp-armies camp))
                (let ((spath (army-supply-path ea)))
                  (when (and spath
                             (/= (army-house-id ea) hid)
                             (eq (army-kind ea) :banner)
                             (dolist (p spath nil)
                               (when (and (= (the fixnum (car p)) aq) (= (the fixnum (cdr p)) ar))
                                 (return t)))
                             (eq (house-treaty-with camp hid (army-house-id ea)) :war))
                    (let* ((steppe-p (eq (house-culture-id h) :steppe-horselords))
                           (g-loot (if steppe-p 50 35))
                           (c-loot (if steppe-p 20 0)))
                      (incf (house-grain h) g-loot)
                      (when (plusp c-loot) (incf (house-coin h) c-loot))
                      (setf (army-morale ea) (max 20 (- (army-morale ea) 10)))
                      (when (or (house-player-p h) (house-player-p (find-house camp (army-house-id ea))))
                        (push (format nil "SUPPLY RAID! ~a intercepted ~a's grain wagons (+~d Grain~a, -10 Morale)!"
                                      (army-name a) (army-name ea) g-loot
                                      (if (plusp c-loot) (format nil ", +~d Coin" c-loot) ""))
                              (camp-dispatch camp))))
                    (return)))))))))

    ;; 2c. Frontier Bandit Encampments: raid unprotected border cities & spawn new wilderness camps
    (resolve-bandit-raids camp)
    (maybe-spawn-bandit-camp camp)

    ;; 3. Multi-Turn Siege Starvation (WARRING enemies only — never Peaceful/Allied relief armies!) + Supply Tethers
    (dolist (c (camp-cities camp))
      (let ((chid (city-house-id c))
            (cq (city-q c)) (cr (city-r c))
            (besieger nil))
        (declare (type fixnum chid cq cr))
        (dolist (a (camp-armies camp))
          (when (and (eq (army-kind a) :banner)
                     (/= (army-house-id a) chid)
                     (<= (w:hex-distance cq cr (army-q a) (army-r a)) 1)
                     (eq (house-treaty-with camp (army-house-id a) chid) :war))
            (setf besieger a)
            (return)))
        (if besieger
            (progn
              (incf (city-besieged-turns c))
              (when (house-player-p (find-house camp chid))
                (push (format nil "SIEGE: ~a is besieged by ~a (Turn ~d — send a Relief Army!)."
                              (city-name c) (army-name besieger) (city-besieged-turns c))
                      (camp-dispatch camp))))
            (setf (city-besieged-turns c) 0))))
    (unless battle-refreshed-p (refresh-supply-tethers camp))
    (dolist (a (camp-armies camp))
      (let ((h (find-house camp (army-house-id a))))
        (if (zerop (army-supply a))
            (let* ((raw-loss (+ (if (eq season :winter) (if (house-has-tech-p h :frost-invocations) 8 15) 9)
                                (if (eq (camp-omen camp) :early-frost) 4 0)))
                   (loss (if (house-has-tech-p h :whispering-granaries) (max 3 (floor raw-loss 2)) raw-loss)))
              (setf (army-morale a) (max 20 (- (army-morale a) loss)))
              (when (house-player-p h)
                (push (format nil "SUPPLY CUT: ~a is starving (-~d Morale)!" (army-name a) loss) (camp-dispatch camp))))
            (setf (army-morale a) (min 100 (+ (army-morale a) (if (army-entrenched-p a) 14 6)))))))

    ;; 4. Economy (All 56 Canon Techs Wired!), City Pop Growth, Queues & Dual Tech Research
    (dolist (h (camp-houses camp))
      (let* ((hid (house-id h))
             (g 6) (s 6) (co 8) (lo 6)
             (banners (count-house-banners camp hid))
             (has-tg (house-has-tech-p h :terraced-granaries))
             (has-ip (house-has-tech-p h :iron-plows))
             (has-sm (house-has-tech-p h :salt-monopoly))
             (has-lq (house-has-tech-p h :ley-quarrying))
             (has-me (house-has-tech-p h :merit-exams))
             (has-gc (house-has-tech-p h :grand-chancellery))
             (has-rs (house-has-tech-p h :relic-sanctuaries))
             (has-wj (house-has-tech-p h :war-junks))
             (has-salt-silk nil)
             (tw-season-p (and (or (eq season :spring) (eq season :summer)) (not (rivers-frozen-p camp))))
             (tw-ports 0))
        (declare (type fixnum hid g s co lo banners tw-ports))
        (dolist (c (camp-cities camp))
          (when (= (city-house-id c) hid)
            (when (city-wonder-p c)
              (incf (city-wonder-turns c))
              (when (and (not (house-player-p h))
                         (or (= (city-wonder-turns c) 12) (= (city-wonder-turns c) 18))
                         (let ((ptr (house-treaty-with camp (house-id (player-house camp)) hid)))
                           (not (or (eq ptr :vassal) (eq ptr :alliance)))))
                (push (format nil "RIVAL MANDATE ALERT! ~a held the Grand Wonder at ~a for ~d/24 seasons — storm it!"
                              (house-name h) (city-name c) (city-wonder-turns c))
                      (camp-dispatch camp))))
            (let ((cprod (floor (* (+ 10 (* 2 (city-pop c))) (if (plusp (city-besieged-turns c)) 50 100)) 100))
                  (cid (city-id c)))
              (declare (type fixnum cprod cid))
              (locally (declare (optimize (speed 3) (safety 1)))
                (w:do-hex-ring-within (hx wm (city-q c) (city-r c) 2)
                  (let ((hcid (w:hex-city-id hx))
                        (dep (w:hex-deposit hx)))
                    (when (and (not has-salt-silk) (eq dep :salt-silk))
                      (let ((ho (w:hex-owner hx)))
                        (when (and ho (= (the fixnum ho) hid)) (setf has-salt-silk t))))
                    (when (and hcid (= (the fixnum hcid) cid))
                      (multiple-value-bind (hg hs hc hl) (w:hex-yields hx season)
                        (declare (type fixnum hg hs hc hl))
                        (incf g hg) (incf s hs) (incf co hc) (incf lo hl))
                      (when (eq (w:hex-improvement hx) :terraced-farm)
                        (when has-tg (incf g 2))
                        (when has-ip (incf g 1) (incf s 1)))
                      (when (and has-sm (eq dep :salt-silk)) (incf co 12))
                      (when (and has-lq (eq dep :ley-stone)) (incf lo 6))))))
              (when (city-granary-p c) (incf g 6))
              (when (city-academy-p c) (incf lo (if has-me 7 5)))
              (case (city-tax-rate c)
                (:light (incf g 4) (setf co (max 0 (- co 2))))
                (:heavy (incf co 7)))
              (when (city-festival-p camp c) (incf co 4) (incf lo 2))
              (if (city-port-blockaded-p camp c)
                  (progn
                    (setf co (max 0 (- co 3)))
                    (when (house-player-p h)
                      (push (format nil "PORT BLOCKADE! Hostile war-junks choke maritime trade at ~a (-3 Coin)!" (city-name c))
                            (camp-dispatch camp))))
                  (when (and tw-season-p (city-port-p c) (zerop (city-besieged-turns c)))
                    (incf tw-ports)))
              (multiple-value-bind (rnc rng rnl) (city-road-network-bonus camp c)
                (declare (type fixnum rnc rng rnl))
                (incf co rnc) (incf g rng) (incf lo rnl))
              (when (zerop (city-besieged-turns c))
                (multiple-value-bind (pt pl ptag pco ppr plo) (city-prosperity-tier c)
                  (declare (ignore pt pl ptag) (type fixnum pco ppr plo))
                  (incf co pco) (incf cprod ppr) (incf lo plo)))
              (when (city-governor-id c)
                (let ((gov (find-officer camp (city-governor-id c))))
                  (when has-gc (incf co 4) (incf g 4))
                  (when (and gov (>= (officer-rank gov) 2)) (incf co 3) (incf lo 2))
                  (when (officer-has-trait-p gov :master-builder) (incf cprod 6))
                  (when (officer-has-trait-p gov :grand-steward)  (incf co 4) (incf cprod 4) (incf lo 2))
                  (when (officer-has-trait-p gov :disciplined)    (incf cprod 3))
                  (when (officer-has-trait-p gov :silver-tongue)  (incf co 6))
                  (when (officer-has-trait-p gov :omen-reader)    (incf lo 4))
                  (when (and (officer-has-trait-p gov :river-rat)
                             (or (city-port-p c)
                                 (block has-w
                                   (w:do-hex-ring-within (hx wm (city-q c) (city-r c) 1)
                                     (when (or (eq (w:hex-terrain hx) :river) (eq (w:hex-terrain hx) :sea))
                                       (return-from has-w t))))))
                    (incf g 5))
                  (when (and gov (officer-relic gov) has-rs)
                    (incf g 5) (incf co 5) (incf lo 4)
                    (when (member (officer-relic gov) (house-reforged-relics h))
                      (incf co 3) (incf lo 2))
                    (setf (officer-loyalty gov) (min 100 (1+ (officer-loyalty gov)))))
                  (when gov
                    (case (city-tax-rate c)
                      (:light (setf (officer-loyalty gov) (min 100 (+ (officer-loyalty gov) 2))))
                      (:heavy (setf (officer-loyalty gov) (max 0 (- (officer-loyalty gov) 2))))))))
              ;; City Population Growth from surplus Grain (accelerated during Imperial Festival!)
              (when (and (zerop (city-besieged-turns c))
                         (< (city-pop c) 12)
                         (>= (house-grain h) (+ 140 (* 25 (city-pop c))))
                         (= (mod (+ (camp-turn camp) cid)
                                 (if (city-festival-p camp c) 4 (if has-ip 5 7)))
                            0))
                (let ((np (incf (city-pop c))))
                  (declare (type fixnum np))
                  (cond
                    ((= np 7)
                     (let ((msg (format nil "GRAND PREFECTURE! ~a expands to Pop 7 (+4C/+3P/+1L/T)!" (city-name c))))
                       (when (house-player-p h) (push msg (camp-dispatch camp)))
                       (record-chronicle camp :city msg)))
                    ((= np 9)
                     (let ((msg (format nil "IMPERIAL METROPOLIS! ~a rises to Pop 9 (+7C/+5P/+2L/T)!" (city-name c))))
                       (when (house-player-p h) (push msg (camp-dispatch camp)))
                       (record-chronicle camp :city msg))
                     (when (city-governor-id c)
                       (maybe-evolve-officer-mastery camp (find-officer camp (city-governor-id c)) :metropolis))))))
              ;; Progress city build queue
              (when (city-queue c)
                (incf (city-prod-bank c) cprod)
                (let* ((head (first (city-queue c)))
                       (bdef (d:find-build (car head))))
                  (when (and bdef (>= (city-prod-bank c) (d:build-cost bdef)))
                    (decf (city-prod-bank c) (d:build-cost bdef))
                    (pop (city-queue c))
                    (when (or (eq (car head) :frontier-fort) (eq (car head) :stone-road))
                      (setf build-supply-dirty-p t))
                    (complete-city-build camp c head :refresh-supply-p nil)))))))
        ;; Trade Pact & Alliance Diplomatic Dividends!
        (dolist (tr (house-treaties h))
          (case (cdr tr)
            (:trade    (incf co 10))
            (:alliance (incf co 8) (incf lo 4))
            (:vassal   (incf co 14) (incf g 12))))
        ;; Seasonal & Tech Economy Multipliers + Cultural Heritage Passives + Standing Banner Upkeep
        (when (and (eq season :autumn) (house-has-tech-p h :crop-rotation)) (setf g (floor (* g 125) 100)))
        (when (eq (camp-omen camp) :jade-rain) (setf g (floor (* g 115) 100)))
        (when (and (house-player-p h) (plusp (camp-canal-turns camp))) (setf g (floor (* g 115) 100)))
        (when (plusp tw-ports)
          (incf co (the fixnum (* tw-ports (if (or has-wj has-salt-silk) 6 4))))
          (incf lo (the fixnum (* tw-ports 2))))
        (case (house-culture-id h)
          (:river-bureaucrats (setf g  (floor (* g  110) 100)))
          (:mountain-smiths   (setf s  (floor (* s  115) 100)))
          (:marsh-starseers   (setf lo (floor (* lo 115) 100))))
        (when (house-has-tech-p h :coin-minting) (setf co (floor (* co 120) 100)))
        (when (house-has-tech-p h :imperial-bureaucracy) (setf co (floor (* co 120) 100)))
        (when has-salt-silk (setf co (floor (* co 110) 100)))
        (let* ((upkeep-per (if (house-has-tech-p h :war-commissariat) 6 8))
               (upkeep (* banners upkeep-per)))
          (setf co (max 2 (- co upkeep))))
        (incf (house-grain h) g) (incf (house-stone h) s)
        (incf (house-coin h) co) (incf (house-lore h) lo)
        ;; Unlock Crown of the Silent Star once Archive Synthesis + 3 Lost Archives discovered!
        (when (and (house-has-tech-p h :archive-synthesis)
                   (>= (length (house-discovered-archives h)) 3))
          (pushnew :crown-of-silent-star (house-discovered-archives h)))
        ;; Advance Active Research (Canon or Lost Archive — balanced 4-Era Lore pacing!)
        (when (house-active-tech h)
          (let ((td (d:find-tech (house-active-tech h)))
                (research-lore (max 6 (floor (* lo 56) 100))))
            (when td
              (incf (house-tech-progress h) research-lore)
              (when (>= (house-tech-progress h) (d:tech-cost td))
                (decf (house-tech-progress h) (d:tech-cost td))
                (pushnew (d:tech-id td) (house-techs h))
                (when (house-player-p h)
                  (let ((bmsg (format nil "Breakthrough! ~a (~a) — ~a" (d:tech-name td) (d:tech-tree td) (d:tech-summary td))))
                    (push bmsg (camp-dispatch camp))
                    (when (or (eq (d:tech-tree td) :archive) (>= (d:tech-era td) 3))
                      (record-chronicle camp :tech (format nil "Mastered ~a (~a)." (d:tech-name td) (d:tech-tree td))))))
                ;; Auto-select next available Canon tech (or discovered Archive capstone!)
                (let ((next (or (when (and (member :crown-of-silent-star (house-discovered-archives h))
                                           (not (house-has-tech-p h :crown-of-silent-star)))
                                  (d:find-tech :crown-of-silent-star))
                                (find-if (lambda (nt)
                                           (and (not (house-has-tech-p h (d:tech-id nt)))
                                                (every (lambda (pr) (house-has-tech-p h pr)) (d:tech-prereqs nt))))
                                         d:*canon-techs*))))
                  (setf (house-active-tech h) (and next (d:tech-id next))))))))))
    (when build-supply-dirty-p (refresh-supply-tethers camp))

    ;; 5. Mortal Officer Aging, Loyalty/Ambition Revolt Rumors & Protégés
    (let ((new-year-p (eq season :winter)))
      (dolist (o (copy-list (camp-officers camp)))
        (let ((oh (find-house camp (officer-house-id o))))
          (when new-year-p
            (incf (officer-age o))
            (when (officer-has-trait-p o :proud)
              (setf (officer-ambition o) (min 100 (1+ (officer-ambition o))))))
          ;; Omen & Relic loyalty/ambition drift (shielded by Omen Warding / blessed by Jade Spring Rain!)
          (when (and oh (null (officer-captive-by o)) (eq (camp-omen camp) :jade-rain))
            (setf (officer-loyalty o) (min 100 (+ (officer-loyalty o) 2))))
          (when (and oh (> (officer-ambition o) 65) (minusp (d:omen-loyalty-mod omen-def))
                     (not (house-has-tech-p oh :omen-warding)))
            (let* ((mod (d:omen-loyalty-mod omen-def))
                   (adj (if (or (house-has-tech-p oh :officer-stipends)
                                (house-has-tech-p oh :imperial-bureaucracy)
                                (officer-has-trait-p o :omen-reader))
                            (min -1 (floor mod 2))
                            mod)))
              (setf (officer-loyalty o) (max 10 (+ (officer-loyalty o) adj)))))
          (when (officer-relic o)
            (let ((rd (d:find-relic (officer-relic o))))
              (when (and rd (plusp (d:relic-ambition-drift rd)))
                (setf (officer-ambition o) (min 100 (+ (officer-ambition o) (d:relic-ambition-drift rd)))))))
          ;; Governor revolt warning / secession
          (when (and (officer-city-id o) (null (officer-captive-by o)))
            (let ((c (find-city camp (officer-city-id o))))
              (when (and c (> (officer-ambition o) 65) (< (officer-loyalty o) 55))
                (if (< (officer-loyalty o) 28)
                    (let ((rebel-h (find-if (lambda (rh) (not (eql (house-id rh) (city-house-id c)))) (camp-houses camp))))
                      (when rebel-h
                        (setf (city-house-id c) (house-id rebel-h) (officer-house-id o) (house-id rebel-h)
                              (city-wonder-turns c) 0
                              (officer-loyalty o) 72)
                        (claim-commandery camp c)
                        (let ((rmsg (format nil "REVOLT! Governor ~a defected with ~a to ~a!"
                                            (officer-name o) (city-name c) (house-name rebel-h))))
                          (push rmsg (camp-dispatch camp))
                          (record-chronicle camp :revolt rmsg))))
                    (when (and oh (house-player-p oh))
                      (push (format nil "COURT RUMOR: Gov. ~a at ~a (Loyalty ~d, High Ambition) is restless! Bestow Stipend."
                                    (officer-name o) (city-name c) (officer-loyalty o))
                            (camp-dispatch camp)))))))
          ;; Mortal retirement / seamless Veteran Protégé inheritance (zero dangling IDs!)
          (when (>= (officer-age o) (officer-max-age o))
            (let ((prot (and oh (spawn-officer camp (house-id oh) :age 21
                                               :role (cond ((officer-city-id o) :governor)
                                                           ((> (officer-gui o) (officer-cmd o)) :astrologer)
                                                           (t :general))))))
              (when prot
                ;; Inherit mentor's legacy: blended stats, signature trait, and equipped Relic!
                (setf (officer-cmd prot) (max (officer-cmd prot) (floor (* (officer-cmd o) 82) 100))
                      (officer-val prot) (max (officer-val prot) (floor (* (officer-val o) 82) 100))
                      (officer-gui prot) (max (officer-gui prot) (floor (* (officer-gui o) 82) 100))
                      (officer-stw prot) (max (officer-stw prot) (floor (* (officer-stw o) 82) 100))
                      (officer-traits prot) (or (copy-list (officer-traits o)) (officer-traits prot))
                      (officer-relic prot) (officer-relic o)))
              ;; Hand off Governorship or Army Command cleanly so no dangling IDs remain
              (when (officer-city-id o)
                (let ((ct (find-city camp (officer-city-id o))))
                  (when (and ct (eql (city-governor-id ct) (officer-id o)))
                    (setf (city-governor-id ct) (and prot (officer-id prot)))
                    (when prot (setf (officer-city-id prot) (city-id ct))))))
              (when (officer-army-id o)
                (let ((ar (find-army camp (officer-army-id o))))
                  (when ar
                    (cond
                      ((eql (army-general-id ar) (officer-id o))
                       (setf (army-general-id ar) (and prot (officer-id prot)))
                       (when prot (setf (officer-army-id prot) (army-id ar))))
                      ((eql (army-lt1-id ar) (officer-id o))
                       (setf (army-lt1-id ar) (and prot (officer-id prot)))
                       (when prot (setf (officer-army-id prot) (army-id ar))))
                      ((eql (army-lt2-id ar) (officer-id o))
                       (setf (army-lt2-id ar) (and prot (officer-id prot)))
                       (when prot (setf (officer-army-id prot) (army-id ar))))))))
              (when (and oh (house-player-p oh) prot)
                (let* ((hon (if (plusp (officer-wins o))
                                (format nil " (~dW/~dD/~dS)" (officer-wins o) (officer-duels o) (officer-sieges o))
                                ""))
                       (pmsg (format nil "Veteran ~a~a passed at age ~d; protégé ~a inherited their post~a."
                                     (officer-name o) hon (officer-age o) (officer-name prot)
                                     (if (officer-relic prot) " & Relic" ""))))
                  (push pmsg (camp-dispatch camp))
                  (record-chronicle camp :decree pmsg))))
            (setf (camp-officers camp) (remove o (camp-officers camp)))))))

    ;; 6. Advance Season, Year & Promote Forecasted Celestial Omen
    (incf (camp-turn camp))
    (setf (camp-season camp) (d:next-season season))
    (when (eq (camp-season camp) :spring)
      (incf (camp-year camp))
      (record-map-snapshot camp))
    (let* ((cur-oid (or (camp-next-omen camp) :clear-heavens))
           (cur-omen (or (d:find-omen cur-oid) (first d:*omens*)))
           (future-season (d:next-season (camp-season camp)))
           (future-oid (roll-omen-for-season (camp-rng camp) future-season)))
      (setf (camp-omen camp) (d:omen-id cur-omen)
            (camp-next-omen camp) future-oid)
      (push (format nil "Year ~d ~a · Omen: ~a — ~a"
                    (camp-year camp) (d:season-label (camp-season camp))
                    (d:omen-name cur-omen) (d:omen-dispatch cur-omen))
            (camp-dispatch camp))
      (when (player-can-forecast-omen-p camp)
        (let ((fdef (d:find-omen future-oid)))
          (when fdef
            (push (format nil "ASTROLABE FORECAST (~a): ~a — ~a"
                          (d:season-label future-season) (d:omen-name fdef) (d:omen-dispatch fdef))
                  (camp-dispatch camp))))))
    (when (eq (camp-season camp) :winter)
      (push "WINTER FREEZE: Rivers have frozen solid—armies may cross ice hexes!" (camp-dispatch camp)))
    (when (and (not (eq (camp-season camp) :winter)) (eq (camp-omen camp) :early-frost))
      (push "EARLY FROST OMEN: Autumn rivers have frozen solid—armies may cross ice early!" (camp-dispatch camp)))
    ;; Dynamic Rival Peace/Vassal Overtures when outmatched, else periodic Imperial Court Dilemma (every 8 turns)
    (when (and (>= (camp-turn camp) 10) (= (mod (camp-turn camp) 6) 0))
      (run-continental-diplomacy camp))
    (when (and (null (camp-dilemma camp))
               (>= (camp-turn camp) 6)
               (= (mod (camp-turn camp) 4) 0))
      (check-rival-overtures camp))
    (when (and (null (camp-dilemma camp))
               (>= (camp-turn camp) 6)
               (= (mod (camp-turn camp) 8) 0)
               (house-cities camp (house-id (player-house camp))))
      (roll-court-dilemma camp))
    (check-dynastic-accession camp)
    (setf (camp-dispatch camp) (nreverse (camp-dispatch camp)))
    (check-victories camp)
    camp))

;;; ==================== UI HELPERS (ACTIONABLE QUEUE & INSPECT X) ====================
(defun actionable-items (camp)
  "Priority-ordered list of (q r kind id label) for LB/RB controller cycling (Urgent Besieged/Cut/Rumors first!)."
  (let ((pid (house-id (player-house camp))) (urgent nil) (normal nil))
    (dolist (c (house-cities camp pid))
      (let* ((gov (and (city-governor-id c) (find-officer camp (city-governor-id c))))
             (rumor-p (and gov (< (officer-loyalty gov) 55))))
        (cond
          ((plusp (city-besieged-turns c))
           (push (list (city-q c) (city-r c) :city (city-id c)
                       (format nil "BESIEGED: ~a (T~d)!" (city-name c) (city-besieged-turns c)))
                 urgent))
          (rumor-p
           (push (list (city-q c) (city-r c) :city (city-id c)
                       (format nil "Gov Rumor: ~a!" (city-name c)))
                 urgent))
          ((null (city-queue c))
           (push (list (city-q c) (city-r c) :city (city-id c)
                       (format nil "~a (Empty Queue)" (city-name c)))
                 normal)))))
    (dolist (a (house-armies camp pid))
      (cond
        ((and (eq (army-kind a) :banner) (zerop (army-supply a)))
         (push (list (army-q a) (army-r a) :banner (army-id a)
                     (format nil "SUPPLY CUT: ~a!" (army-name a)))
               urgent))
        ((or (eq (army-kind a) :settler)
             (and (null (army-target-q a)) (not (army-entrenched-p a))))
         (push (list (army-q a) (army-r a) (army-kind a) (army-id a)
                     (format nil "~a (~a)" (army-name a) (if (eq (army-kind a) :settler) "Found City" "Idle")))
               normal))))
    (append (nreverse urgent) (nreverse normal))))

(defun inspect-pages-for-hex (camp q r)
  "Return a list of (title . sexpr-string) pages for rich Press X Inspect on hex (Q,R)."
  (let* ((a (army-at camp q r))
         (c (city-at camp q r))
         (hx (w:hex-at (camp-map camp) q r))
         (pages nil))
    (when a
      (let* ((fdef (d:find-formation (army-formation a)))
             (h (find-house camp (army-house-id a)))
             (g (and (army-general-id a) (find-officer camp (army-general-id a))))
             (rdef (and (army-ritual a) (d:find-ritual (army-ritual a)))))
        (push (cons (format nil "Formation Doctrine · ~a (~a)" (army-name a) (d:formation-name fdef))
                    (d:formation-sexpr fdef))
              pages)
        (push (cons (format nil "Live Banner State · ~a" (army-name a))
                    (format nil ";; LIVE BANNER ARMY TELEMETRY~%(banner-army ~s~%  (:house ~s :kind ~s :hex (~d ~d))~%  (:general ~s :cmd ~d :val ~d :gui ~d)~%  (:formation ~s :ritual ~s)~%  (:supply ~d :tether-hexes ~d :morale ~d :embarked ~s)~%  (:squads ~s))"
                            (army-name a) (house-name h) (army-kind a) q r
                            (if g (officer-name g) "None") (if g (officer-cmd g) 0) (if g (officer-val g) 0) (if g (officer-gui g) 0)
                            (army-formation a) (army-ritual a)
                            (army-supply a) (length (army-supply-path a)) (army-morale a) (army-embarked-p a)
                            (army-squads a)))
              pages)
        (when rdef
          (push (cons (format nil "Prepared Battle Ritual · ~a" (d:ritual-name rdef))
                      (d:ritual-sexpr rdef))
                pages))))
    (when c
      (let* ((mdef (d:find-mandate (city-mandate c)))
             (h (find-house camp (city-house-id c)))
             (cdef (d:find-culture (house-culture-id h)))
             (gov (and (city-governor-id c) (find-officer camp (city-governor-id c)))))
        (push (cons (format nil "Governor Mandate · ~a (~a)" (city-name c) (d:mandate-name mdef))
                    (d:mandate-sexpr mdef))
              pages)
        (push (cons (format nil "Live Commandery State · ~a" (city-name c))
                    (format nil ";; LIVE COMMANDERY & GOVERNOR STATE~%(commandery ~s~%  (:house ~s :hex (~d ~d) :pop ~d :wall-lv ~d)~%  (:granary ~s :academy ~s :port ~s :wonder ~s :besieged ~d)~%  (:governor ~s :loyalty ~d :ambition ~d :stw ~d)~%  (:mandate ~s :tribute-rate ~s :queue ~s))"
                            (city-name c) (house-name h) q r (city-pop c) (city-wall-level c)
                            (city-granary-p c) (city-academy-p c) (city-port-p c) (city-wonder-p c) (city-besieged-turns c)
                            (if gov (officer-name gov) "None") (if gov (officer-loyalty gov) 0)
                            (if gov (officer-ambition gov) 0) (if gov (officer-stw gov) 0)
                            (city-mandate c) (city-tax-rate c) (mapcar #'car (city-queue c))))
              pages)
        (push (cons (format nil "Warlord Culture Doctrine · ~a (~a)" (house-name h) (d:culture-name cdef))
                    (d:culture-doctrine-sexpr cdef))
              pages)))
    (when (and hx (eq (w:hex-deposit hx) :monolith))
      (let ((rdef (first d:*relics*)))
        (push (cons (format nil "Ancient Monolith · ~a" (d:relic-name rdef))
                    (d:relic-sexpr rdef))
              pages)))
    (let ((odef (d:find-omen (camp-omen camp))))
      (push (cons (format nil "Celestial Omen · ~a" (d:omen-name odef))
                  (d:omen-sexpr odef))
            pages))
    (when hx
      (multiple-value-bind (yg ys yc yl) (w:hex-yields hx (camp-season camp))
        (push (cons (format nil "Hex Geography · (~d,~d)" q r)
                    (format nil ";; HEX TILE DATA~%(hex (~d ~d)~%  (:terrain ~s :elevation ~d :season ~s)~%  (:deposit ~s :improvement ~s :road ~s :bridge ~s)~%  (:yields (:grain ~d :stone ~d :coin ~d :lore ~d)))"
                            q r (w:hex-terrain hx) (w:hex-elev hx) (camp-season camp)
                            (w:hex-deposit hx) (w:hex-improvement hx) (w:hex-road-p hx) (w:hex-bridge-p hx)
                            yg ys yc yl))
              pages)))
    (nreverse pages)))

(defun inspect-sexpr-for-hex (camp q r)
  "Return (values title sexpr-string) for Press X Inspect on hex (Q,R)."
  (let ((first-page (first (inspect-pages-for-hex camp q r))))
    (values (car first-page) (cdr first-page))))

;;; ==================== S-EXPRESSION SAVE & LOAD ====================
(defun save-campaign (camp path)
  "Persist campaign as a clean readable S-expression file (including hex improvements, roads, bridges & fog)."
  (ensure-directories-exist path)
  (let* ((wm (camp-map camp))
         (hex-deltas
           (loop for hx across (w:wmap-hexes wm)
                 when (or (w:hex-improvement hx) (w:hex-road-p hx) (w:hex-bridge-p hx)
                          (not (eq (w:hex-ruin-state hx) :unexcavated))
                          (plusp (w:hex-explored hx))
                          (w:hex-battle-memorial hx)
                          (w:hex-owner hx))
                   collect (list (w:hex-q hx) (w:hex-r hx)
                                 (w:hex-improvement hx) (w:hex-road-p hx) (w:hex-bridge-p hx)
                                 (w:hex-ruin-state hx) (w:hex-explored hx)
                                 (w:hex-battle-memorial hx) (w:hex-owner hx)))))
    (with-open-file (out path :direction :output :if-exists :supersede :external-format :utf-8)
      (with-standard-io-syntax
        (let ((*print-pretty* t))
          (prin1
           (list :defreign-save 2
                 :seed (camp-seed camp) :rng-state (d:rng-state (camp-rng camp))
                 :year (camp-year camp) :season (camp-season camp) :turn (camp-turn camp)
                 :omen (camp-omen camp) :next-omen (camp-next-omen camp) :next-id (camp-next-id camp)
                 :chronicle (camp-chronicle camp) :snapshots (camp-snapshots camp)
                 :dispatch (camp-dispatch camp)
                 :dilemma (camp-dilemma camp)
                 :census-cd (camp-census-cd camp)
                 :banquet-cd (camp-banquet-cd camp)
                 :jubilee-cd (camp-jubilee-cd camp)
                 :exam-cd (camp-exam-cd camp)
                 :foundry-cd (camp-foundry-cd camp)
                 :remount-cd (camp-remount-cd camp)
                 :conclave-cd (camp-conclave-cd camp)
                 :canal-cd (camp-canal-cd camp)
                 :canal-turns (camp-canal-turns camp)
                 :sweep-cd (camp-sweep-cd camp)
                 :sweep-turns (camp-sweep-turns camp)
                 :fortify-cd (camp-fortify-cd camp)
                 :victory (camp-victory camp) :victory-reason (camp-victory-reason camp)
                 :hex-deltas hex-deltas
                 :houses (mapcar (lambda (h)
                                   (list :id (house-id h) :name (house-name h) :culture (house-culture-id h)
                                         :player (house-player-p h) :grain (house-grain h) :stone (house-stone h)
                                         :coin (house-coin h) :lore (house-lore h) :techs (house-techs h)
                                         :active (house-active-tech h) :progress (house-tech-progress h)
                                         :archives (house-discovered-archives h) :treaties (house-treaties h)
                                         :relics (house-relics h)
                                         :reforged-relics (house-reforged-relics h)
                                         :kinship-ids (house-kinship-ids h)
                                         :title-tier (house-title-tier h)))
                                 (camp-houses camp))
                 :cities (mapcar (lambda (c)
                                   (list :id (city-id c) :name (city-name c) :house (city-house-id c)
                                         :q (city-q c) :r (city-r c) :pop (city-pop c) :wall (city-wall-level c)
                                         :granary (city-granary-p c) :academy (city-academy-p c) :port (city-port-p c)
                                         :wonder (city-wonder-p c) :wturns (city-wonder-turns c)
                                         :besieged (city-besieged-turns c)
                                         :fire-ship-cd (city-fire-ship-cd c)
                                         :gov (city-governor-id c) :mandate (city-mandate c) :tax-rate (city-tax-rate c)
                                         :queue (city-queue c) :bank (city-prod-bank c)))
                                 (camp-cities camp))
                 :armies (mapcar (lambda (a)
                                   (list :id (army-id a) :name (army-name a) :house (army-house-id a)
                                         :kind (army-kind a) :q (army-q a) :r (army-r a)
                                         :tq (army-target-q a) :tr (army-target-r a)
                                         :gen (army-general-id a) :lt1 (army-lt1-id a) :lt2 (army-lt2-id a)
                                         :squads (army-squads a) :form (army-formation a) :rit (army-ritual a)
                                         :morale (army-morale a) :supply (army-supply a)
                                         :embarked (army-embarked-p a) :entrenched (army-entrenched-p a)
                                         :forced-march (army-forced-march-p a) :wins (army-wins a)
                                         :scorched (army-fire-scorched-turns a)
                                         :remount (army-remount-turns a)))
                                 (camp-armies camp))
                 :officers (mapcar (lambda (o)
                                     (list :id (officer-id o) :name (officer-name o) :house (officer-house-id o)
                                           :age (officer-age o) :max-age (officer-max-age o)
                                           :cmd (officer-cmd o) :val (officer-val o) :gui (officer-gui o) :stw (officer-stw o)
                                           :loyalty (officer-loyalty o) :amb (officer-ambition o) :traits (officer-traits o)
                                           :relic (officer-relic o) :city (officer-city-id o) :army (officer-army-id o)
                                           :captive (officer-captive-by o) :bust (officer-bust-seed o)
                                           :wins (officer-wins o) :duels (officer-duels o) :sieges (officer-sieges o)
                                           :rank (officer-rank o)
                                           :oaths (officer-oath-ids o)
                                           :rival (officer-rival-id o)))
                                   (camp-officers camp)))
           out)))))
  path)

(defun load-campaign (path)
  "Reload a DEFREIGN S-expression save file safely (*READ-EVAL* strictly NIL; v1 and v2 compatible)."
  (let* ((form (with-open-file (in path :direction :input :external-format :utf-8)
                 (with-standard-io-syntax
                   (let ((*read-eval* nil)) (read in)))))
         (pl (cddr form))
         (seed (getf pl :seed))
         (wm (w:make-world-map* seed))
         (rng (d:make-rng* seed)))
    (setf (d:rng-state rng) (getf pl :rng-state))
    ;; Restore modified hex improvements, roads, bridges, ruin excavation & fog of war
    (dolist (hd (getf pl :hex-deltas))
      (let ((hx (and (w:in-bounds-p wm (first hd) (second hd))
                     (w:hex-at wm (first hd) (second hd)))))
        (when hx
          (setf (w:hex-improvement hx) (third hd)
                (w:hex-road-p hx)      (fourth hd)
                (w:hex-bridge-p hx)    (fifth hd)
                (w:hex-ruin-state hx)  (or (sixth hd) :unexcavated)
                (w:hex-explored hx)    (or (seventh hd) 0)
                (w:hex-battle-memorial hx) (eighth hd)))))
    (let ((camp (make-campaign
                 :seed seed :rng rng :map wm
                 :year (getf pl :year) :season (getf pl :season) :turn (getf pl :turn)
                 :omen (getf pl :omen) :next-omen (or (getf pl :next-omen) :clear-heavens) :next-id (getf pl :next-id)
                 :chronicle (getf pl :chronicle) :snapshots (getf pl :snapshots)
                 :dispatch (getf pl :dispatch)
                 :dilemma (getf pl :dilemma)
                 :census-cd (or (getf pl :census-cd) 0)
                 :banquet-cd (or (getf pl :banquet-cd) 0)
                 :jubilee-cd (or (getf pl :jubilee-cd) 0)
                 :exam-cd (or (getf pl :exam-cd) 0)
                 :foundry-cd (or (getf pl :foundry-cd) 0)
                 :remount-cd (or (getf pl :remount-cd) 0)
                 :conclave-cd (or (getf pl :conclave-cd) 0)
                 :canal-cd (or (getf pl :canal-cd) 0)
                 :canal-turns (or (getf pl :canal-turns) 0)
                 :sweep-cd (or (getf pl :sweep-cd) 0)
                 :sweep-turns (or (getf pl :sweep-turns) 0)
                 :fortify-cd (or (getf pl :fortify-cd) 0)
                 :victory (getf pl :victory) :victory-reason (getf pl :victory-reason)
                 :houses (mapcar (lambda (h)
                                   (make-house :id (getf h :id) :name (getf h :name) :culture-id (getf h :culture)
                                               :player-p (getf h :player) :grain (getf h :grain) :stone (getf h :stone)
                                               :coin (getf h :coin) :lore (getf h :lore) :techs (getf h :techs)
                                               :active-tech (getf h :active) :tech-progress (getf h :progress)
                                               :discovered-archives (getf h :archives) :treaties (getf h :treaties)
                                               :relics (getf h :relics)
                                              :reforged-relics (getf h :reforged-relics)
                                              :kinship-ids (getf h :kinship-ids)
                                              :title-tier (or (getf h :title-tier) 1)))
                                 (getf pl :houses))
                 :cities (mapcar (lambda (c)
                                   (make-city :id (getf c :id) :name (getf c :name) :house-id (getf c :house)
                                              :q (getf c :q) :r (getf c :r) :pop (getf c :pop) :wall-level (getf c :wall)
                                              :granary-p (getf c :granary) :academy-p (getf c :academy) :port-p (getf c :port)
                                              :wonder-p (getf c :wonder) :wonder-turns (getf c :wturns)
                                              :besieged-turns (or (getf c :besieged) 0)
                                              :fire-ship-cd (or (getf c :fire-ship-cd) 0)
                                              :governor-id (getf c :gov) :mandate (getf c :mandate)
                                              :tax-rate (or (getf c :tax-rate) :standard)
                                              :queue (getf c :queue) :prod-bank (getf c :bank)))
                                 (getf pl :cities))
                 :armies (mapcar (lambda (a)
                                   (make-army :id (getf a :id) :name (getf a :name) :house-id (getf a :house)
                                              :kind (getf a :kind) :q (getf a :q) :r (getf a :r)
                                              :prev-q (getf a :q) :prev-r (getf a :r)
                                              :target-q (getf a :tq) :target-r (getf a :tr)
                                              :general-id (getf a :gen) :lt1-id (getf a :lt1) :lt2-id (getf a :lt2)
                                              :squads (getf a :squads) :formation (getf a :form) :ritual (getf a :rit)
                                              :morale (getf a :morale) :supply (or (getf a :supply) 100)
                                              :embarked-p (getf a :embarked)
                                              :entrenched-p (and (getf a :entrenched) t)
                                              :forced-march-p (and (getf a :forced-march) t)
                                              :wins (or (getf a :wins) 0)
                                              :fire-scorched-turns (or (getf a :scorched) 0)
                                              :remount-turns (or (getf a :remount) 0)))
                                 (getf pl :armies))
                 :officers (mapcar (lambda (o)
                                     (make-officer :id (getf o :id) :name (getf o :name) :house-id (getf o :house)
                                                   :age (getf o :age) :max-age (getf o :max-age)
                                                   :cmd (getf o :cmd) :val (getf o :val) :gui (getf o :gui) :stw (getf o :stw)
                                                   :loyalty (getf o :loyalty) :ambition (getf o :amb) :traits (getf o :traits)
                                                   :relic (getf o :relic) :city-id (getf o :city) :army-id (getf o :army)
                                                   :captive-by (getf o :captive) :bust-seed (getf o :bust)
                                                   :wins (or (getf o :wins) 0) :duels (or (getf o :duels) 0)
                                                   :sieges (or (getf o :sieges) 0)
                                                   :rank (or (getf o :rank) 0)
                                                   :oath-ids (getf o :oaths)
                                                   :rival-id (getf o :rival)))
                                   (getf pl :officers)))))
      ;; Populate O(1) treaty LUT from loaded house-treaties
      (let ((lut (camp-treaty-lut camp)))
        (dolist (h (camp-houses camp))
          (let ((fa (house-id h)))
            (when (and (>= fa 0) (< fa 8))
              (dolist (tr (house-treaties h))
                (let ((fb (car tr)))
                  (when (and (>= fb 0) (< fb 8))
                    (setf (svref lut (logior (ash fa 3) fb)) (cdr tr)))))))))
      (dolist (c (camp-cities camp)) (claim-commandery camp c))
      ;; Re-apply exact saved hex ownership (for overlapping borders & forward Frontier Forts)
      (dolist (hd (getf pl :hex-deltas))
        (when (and (>= (length hd) 9) (ninth hd) (w:in-bounds-p wm (first hd) (second hd)))
          (setf (w:hex-owner (w:hex-at wm (first hd) (second hd))) (ninth hd))))
      (refresh-supply-tethers camp :preserve-supply-p t)
      camp)))

(defun inspect-save-file (path)
  "Safely read lightweight metadata plist from a DEFREIGN S-expr save file without eval."
  (when (probe-file path)
    (ignore-errors
      (let* ((*read-eval* nil)
             (form (with-open-file (in path :direction :input :external-format :utf-8)
                     (with-standard-io-syntax
                       (let ((*read-eval* nil)) (read in nil nil))))))
        (when (and (consp form) (eq (first form) :defreign-save))
          (let* ((pl (cddr form))
                 (houses (getf pl :houses))
                 (ph (find-if (lambda (h) (getf h :player)) houses))
                 (pid (and ph (getf ph :id)))
                 (cities (getf pl :cities)))
            (list :year (or (getf pl :year) 1)
                  :season (or (getf pl :season) :spring)
                  :turn (or (getf pl :turn) 1)
                  :seed (or (getf pl :seed) 0)
                  :dynasty (or (and ph (getf ph :name)) "Imperial House")
                  :cities (count-if (lambda (c) (eql (getf c :house) pid)) cities)
                  :total-cities (length cities)
                  :techs (length (and ph (getf ph :techs))))))))))

(defun export-dynasty-annals (camp path)
  "Export a human-readable Imperial Annals Scroll summarizing reign standings, hero officers & full Chronicle."
  (ensure-directories-exist path)
  (let* ((ph (player-house camp))
         (pid (house-id ph))
         (cdef (d:find-culture (house-culture-id ph))))
    (with-open-file (out path :direction :output :if-exists :supersede)
      (format out "====================================================================~%")
      (format out "  IMPERIAL ANNALS OF ~a (~a)~%" (string-upcase (house-name ph)) (d:culture-name cdef))
      (format out "  Year ~d ~a (Turn ~d) · Seed ~d · Dynastic Score ~d~%"
              (camp-year camp) (d:season-label (camp-season camp)) (camp-turn camp)
              (camp-seed camp) (house-score camp ph))
      (format out "====================================================================~%~%")
      (format out "CONTINENTAL POWER RANKINGS:~%")
      (let ((ranked (sort (copy-list (camp-houses camp)) #'> :key (lambda (h) (house-score camp h)))))
        (loop for rh in ranked for rk from 1 do
          (format out "  ~d. ~22a | ~2d Cities | Power ~4d | Techs ~2d | Score ~4d~%"
                  rk (house-name rh) (length (house-cities camp (house-id rh)))
                  (house-military-power camp (house-id rh)) (length (house-techs rh))
                  (house-score camp rh))))
      (format out "~%MORTAL COURT & DISTINGUISHED OFFICERS:~%")
      (dolist (o (house-officers camp pid))
        (format out "  - ~a, ~a (Age ~d · CMD ~d VAL ~d GUI ~d STW ~d · ~dW/~dD/~dS)~%"
                (officer-name o) (officer-epithet o) (officer-age o)
                (officer-cmd o) (officer-val o) (officer-gui o) (officer-stw o)
                (officer-wins o) (officer-duels o) (officer-sieges o)))
      (format out "~%DYNASTY CHRONICLE (~d entries):~%" (length (camp-chronicle camp)))
      (dolist (ent (reverse (camp-chronicle camp)))
        (format out "  [Y~2d ~6a | ~7a] ~a~%"
                (first ent) (d:season-label (second ent)) (string-upcase (symbol-name (third ent))) (fourth ent))))
    path))

(defun load-hall-of-fame (path)
  "Safely read top Dynastic Reigns from S-expr Hall of Fame file (*read-eval* NIL)."
  (when (probe-file path)
    (ignore-errors
      (let* ((*read-eval* nil)
             (form (with-open-file (in path :direction :input :external-format :utf-8)
                     (with-standard-io-syntax
                       (let ((*read-eval* nil)) (read in nil nil))))))
        (when (and (consp form) (eq (first form) :defreign-hall-of-fame))
          (sort (copy-list (second form)) #'> :key (lambda (e) (or (getf e :score) 0))))))))

(defun record-hall-of-fame (camp path)
  "Record a completed Dynastic Reign into the persistent S-expr Hall of Fame (top 10 by Score)."
  (ensure-directories-exist path)
  (let* ((ph (player-house camp))
         (pid (house-id ph))
         (entry (list :dynasty (house-name ph)
                      :culture (d:culture-name (d:find-culture (house-culture-id ph)))
                      :victory (or (camp-victory camp) :score)
                      :year (camp-year camp)
                      :cities (length (house-cities camp pid))
                      :total-cities (length (camp-cities camp))
                      :techs (length (house-techs ph))
                      :score (house-score camp ph)
                      :seed (camp-seed camp)))
         (prev (remove-if (lambda (e)
                            (and (eql (getf e :seed) (camp-seed camp))
                                 (eql (getf e :year) (camp-year camp))
                                 (eq  (getf e :victory) (getf entry :victory))))
                          (or (load-hall-of-fame path) nil)))
         (merged (subseq (sort (cons entry prev) #'> :key (lambda (e) (or (getf e :score) 0)))
                         0 (min 10 (1+ (length prev))))))
    (with-open-file (out path :direction :output :if-exists :supersede :external-format :utf-8)
      (with-standard-io-syntax
        (let ((*print-pretty* t))
          (prin1 (list :defreign-hall-of-fame merged) out))))
    merged))
