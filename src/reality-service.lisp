(in-package #:reality-engine-lsp)

;; GET /api/arbitration's window, SURFACE_SPEC.md "Arbitration retention". The
;; default is declared there; the ceiling matches the trajectory capacity, the
;; memory envelope every runtime already carries for per-step records.
(defconstant +arbitration-window-default+ 1)
(defconstant +arbitration-window-max+ 1024)

(defstruct reality-state
  dimension machines machine-dir perceptual-space history history-limit include-machine-results-p include-active-regions-p
  ;; Audit trail for POST /api/engine/process — what GET /api/engine/history
  ;; serves, here and on every other runtime.
  ;;
  ;; These records used to be pushed onto `history` alongside step records, and
  ;; both endpoints served that one list. So /api/engine/history returned step
  ;; records this runtime alone put there, and /api/perceptual-simulation/history
  ;; returned engine-process envelopes interleaved with the steps. Two surfaces,
  ;; one list, neither meaning what it does on C++ (RealityEngine_CI#148).
  ;; `history` is now the step history only, and this is the audit trail.
  engine-history
  ;; Trajectory histories — see SURFACE_SPEC.md, "Trajectory histories".
  ;; Oldest-first, capped at +trajectory-capacity+.
  isre-history osre-history
  include-perceptual-space-p vector-store sequences qdrant-url collection-name started-at
  event-bus-subscriptions latched-event-bits step-count mapping-version
  ;; Output cells each machine has presented since the last reset, keyed by
  ;; (machineId . region offset) (SURFACE_SPEC "Latched and single-shot
  ;; outputs", 1.6.3): (machineName transformation length values latched).
  held-outputs
  ;; CES coverage counters — mirror the canonical CesCoverageRegistry and
  ;; RealityEngine_CPP/CesCoverageRegistry so the same Prometheus scrape
  ;; config covers all three runtimes.  Keyed by tab-joined identifiers.
  cov-matched cov-activated cov-outputs cov-steps cov-paging cov-deprecated
  ;; Semantic audit trail — re:SequenceObservation records emitted while
  ;; machines process input (RealityEngine_Machines
  ;; docs/SEMANTIC_AUDIT_CONTRACT.md, milestone M5).  Newest-last list,
  ;; truncated to +semantic-audit-capacity+.
  semantic-audit
  checkpoints
  match-threshold
  sampler-running-p sampler-strategy sampler-interval-ms sampler-sample-count
  sim-buffer sim-buffered-region sim-buffered-delay sim-buffered-max-steps
  ;; GET /api/perceptual-simulation/state: currentStep counts
  ;; /perceptual-simulation/step calls since reset; isRunning is the start/stop
  ;; flag.  Same fields as C++ PerceptualSpaceRuntime::state_json and the Scala
  ;; route (RealityEngine_CI#453).
  sim-current-step sim-running-p
  ;; The committed simulation (RealityEngine_LSP#141): the input sequence a
  ;; /perceptual-simulation/step walks, the region each Reality Event is written to,
  ;; and its bounds. Configuration rather than run state, so
  ;; reset-reality-state leaves it alone, as C++ PerceptualSpaceRuntime::reset
  ;; leaves `configured`.
  sim-sequence sim-region sim-delay sim-max-steps sim-configured-p
  ;; Auto-play (RealityEngine_CI#489): each start takes a new generation, so a
  ;; loop left from an earlier start exits instead of stepping alongside it.
  sim-autoplay-generation
  ;; Arbitration records for the most recent step (ARBITER_CONTRACT.md 6).
  ;; A resolution nobody can observe is indistinguishable from no resolution,
  ;; and a suppressed contribution has to stay attributable.
  arbitration
  ;; Arbitration retention keyed by step (RealityEngine_CI#296). Off by default:
  ;; GET /api/arbitration then answers in its legacy shape and nothing is kept
  ;; per step. On, each committed step's records are kept under its step number
  ;; in ARBITRATION-STEPS, for the ARBITRATION-WINDOW steps ending at the latest.
  ;; A hash keyed by step rather than a ring of the latest n, so the window's
  ;; anchor can later move (K-line histories).
  (arbitration-retention-p nil)
  (arbitration-window +arbitration-window-default+)
  (arbitration-steps (make-hash-table :test #'eql))
  ;; Step phase timing (SURFACE_SPEC.md, "phaseDetail"): the five universal step
  ;; phases, each the span between two declared boundaries (B0 step start, B1
  ;; ISRE captured, B2 every composer joined, B3 OSRE resolved, B4 pair
  ;; committed, B5 completion published), accumulated in seconds over the steps
  ;; measured while PHASE-DETAIL-P is on. STEP-PHASE-ACTIVE-P is decided at B0 so
  ;; a toggle mid-step cannot split one step's phases.
  (phase-detail-p nil)
  ;; Domain fail-safe vector (s_safe, GOV-R25; SURFACE_SPEC.md).
  (failsafe-vector (make-hash-table :test #'eql))
  (failsafe-trigger-cells nil)
  (failsafe-active-p nil)
  (failsafe-reason nil)
  (failsafe-activated-at-step nil)
  ;; GET /api/machines/json/:name serves the list form instead of the full
  ;; form (RealityEngine_CI#886).
  (machine-json-summary-p nil)
  (step-phase-seconds (make-array 5 :element-type 'double-float :initial-element 0d0))
  (step-detail-steps 0)
  (step-phase-active-p nil)
  (step-phase-mark 0)
  ;; The Lamport clock (RealityEngine_CI#296): this instance's UUID and a
  ;; counter that ticks once per committed step and is NEVER reset, so
  ;; (instance, lamport) names one step uniquely. The step count beside it is
  ;; reset; the clock is not. A UUID belongs to an instance -- cpp-1, lsp-2 --
  ;; never to an engine type or image, so it is set at boot by
  ;; boot-instance-clock and never at load time, where a saved image would
  ;; carry one UUID into every instance launched from it.
  ;;
  ;; An allocated UUID (INSTANCE_UUID) outlives the process, so its counter must
  ;; too: LAMPORT-FILE holds a reserved high-water mark and LAMPORT-RESERVED is
  ;; the value it holds. No tick above the persisted mark is ever issued, and a
  ;; boot starts from the mark, so a restart can never reissue a tick. NIL for a
  ;; minted UUID, which is a new instance on every boot and needs no memory.
  instance-uuid
  ;; Live clones and block generations (SURFACE_SPEC.md, "Cloneable machines").
  ;; A restart loses them all, and every generation starts again at 0.
  (clone-space (make-clone-space-state))
  ;; The id this engine instance was launched as (INSTANCE_ID, e.g. lsp-1): the
  ;; middle segment of every clone id. Without it nothing can be cloned.
  (engine-instance (or (uiop:getenv "INSTANCE_ID") ""))
  ;; The participant clock (RealityEngine_CI#296, #600): lamport, commit, their
  ;; marks and lock. One implementation for the RE and the PE.
  (clock (make-participant-clock))
  ;; K-lines (RealityEngine_CI#603): the tracker, and the resident corpus's
  ;; fingerprint cached by mapping version.
  (klines nil)
  (kline-fingerprint "")
  (kline-fingerprint-version -1)
  ;; Re-deployment (SURFACE_SPEC "Re-deployment", #972): prepared forms by
  ;; machine id, ((digest . machine) ...) in arrival order, and the swaps the
  ;; next committed step reports.
  (prepared (make-hash-table :test #'equal))
  ;; Each machine's notification cell (#972): read once from
  ;; <machine-dir>/../domains/mutation-bus-allocation.json; :none without it.
  (notification-band nil)
  (notification-cells (make-hash-table :test #'equal))
  (notification-used (make-hash-table))
  (pending-redeployed nil)
  (redeployed-at-step nil)
  (redeployed-step -2)
  ;; Runtime snapshots (RealityEngine_CI#287): what each retained step needs,
  ;; and the store.
  (snapshot-retention (make-snapshot-retention))
  (snapshot-store (snapshot-store-from-environment))
  ;; The step completion point (RealityEngine_CI#375): signalled when a step's
  ;; (ISRE, OSRE) pair is committed, waited on by GET /api/engine/steps/:n/pair.
  (step-signal (make-step-signal)))

;; Step completion, published through bordeaux-threads synchronisation
;; (RealityEngine_CI#375). OSRE(n) resolves atomically once every composer has
;; joined; the pair is committed in the actor, and COMPLETED then names the
;; newest step whose pair exists. A reader waits on CV, under LOCK, for COMPLETED
;; to reach its step, within a window — on its own thread, never the actor's,
;; which must stay free to run the step being waited for. Steps are numbered
;; from 0 on every runtime, so -1 means no step has completed.
(defstruct (step-signal (:constructor make-step-signal))
  (lock (bt2:make-lock :name "step-signal"))
  (cv (bt2:make-condition-variable :name "step-signal"))
  (completed -1))

(defconstant +step-pair-default-timeout-ms+ 5000)
(defconstant +step-pair-max-timeout-ms+ 60000)

(defun signal-step-completed (state step-number)
  "Publish that STEP-NUMBER's (ISRE, OSRE) pair is committed; wake every waiter."
  (let ((signal (reality-state-step-signal state)))
    (bt2:with-lock-held ((step-signal-lock signal))
      (setf (step-signal-completed signal) step-number)
      (bt2:condition-broadcast (step-signal-cv signal)))))

(defun reset-step-signal (state)
  (let ((signal (reality-state-step-signal state)))
    (bt2:with-lock-held ((step-signal-lock signal))
      (setf (step-signal-completed signal) -1)
      (bt2:condition-broadcast (step-signal-cv signal)))))

(defun await-step-completed (state step-number timeout-ms)
  "Block until STEP-NUMBER's pair is committed or TIMEOUT-MS elapses. True if reached."
  (let* ((signal (reality-state-step-signal state))
         (deadline (+ (get-internal-real-time)
                      (ceiling (* timeout-ms internal-time-units-per-second) 1000))))
    (bt2:with-lock-held ((step-signal-lock signal))
      (loop
        (when (>= (step-signal-completed signal) step-number)
          (return t))
        (let ((remaining (- deadline (get-internal-real-time))))
          (when (<= remaining 0)
            (return nil))
          (bt2:condition-wait (step-signal-cv signal) (step-signal-lock signal)
                              :timeout (/ remaining internal-time-units-per-second)))))))

(defun latest-committed-step (state)
  "The newest step whose (ISRE, OSRE) pair is committed; -1 before the first."
  (let ((signal (reality-state-step-signal state)))
    (bt2:with-lock-held ((step-signal-lock signal))
      (step-signal-completed signal))))

;; ── Lamport clock: instance UUID + a counter that never resets ──────────────
;; (RealityEngine_CI#296, the K-line notes on #518.) The clock reads
;; {instance, lamport, step}: `lamport` ticks once per committed step and keeps
;; ticking through every reset and, for an allocated instance, every restart,
;; so (instance, lamport) is unique; `step` is the step count, which a reset
;; restarts. Wall-clock time never orders anything; this does.
;;
;; UUIDs are instance allocations, not engine or image allocations, and no two
;; instances of any engine type may share one. The instance registry allocates
;; them (startUniverse.sh passes INSTANCE_UUID) and refuses a duplicate there;
;; here the instance holds an exclusive lock for its whole life, so a second
;; live process presenting the same UUID refuses to boot. An instance launched
;; without an allocation mints its own version-7 UUID, which is unique by
;; construction.

(defun canonical-uuid-p (string)
  (and (stringp string)
       (= (length string) 36)
       (loop for ch across string
             for i from 0
             always (if (member i '(8 13 18 23))
                        (char= ch #\-)
                        (digit-char-p ch 16)))))

(defun boot-instance-uuid ()
  "This instance's UUID, and whether it was allocated (INSTANCE_UUID)."
  (let ((allocated (env "INSTANCE_UUID" nil)))
    (cond ((canonical-uuid-p allocated) (values (string-downcase allocated) t))
          (t (when (and allocated (plusp (length allocated)))
               (format *error-output*
                       "~&INSTANCE_UUID ~s is not a canonical UUID; minting one~%" allocated))
             (values (make-uuid) nil)))))

;; Ticks reserved per write. One write per this many steps; a restart skips at
;; most this many values, which a Lamport clock permits -- it must increase,
;; not be dense.
(defconstant +lamport-reservation+ 1024)

(defun lamport-file-for (uuid)
  "Where an allocated instance's clock is kept: INSTANCE_CLOCK_DIR, by default
~/.reality-engine/clock/, one <uuid>.lamport file per instance."
  (merge-pathnames (format nil "~a.lamport" uuid)
                   (uiop:ensure-directory-pathname
                    (or (env "INSTANCE_CLOCK_DIR" nil)
                        (merge-pathnames ".reality-engine/clock/" (user-homedir-pathname))))))

(defvar *instance-locks* (make-hash-table :test #'equal)
  "Lock file namestring -> the open descriptor holding its lock. Held until the
process exits, when the kernel releases it -- a crashed instance never leaves a
stale lock behind.")

(defun lock-instance (file)
  "Take the exclusive lock beside FILE (<uuid>.lock) for the life of the
process, or refuse: another live process holding it is a second instance
presenting the same UUID. A separate file, because the clock file is replaced
by rename and a lock on a replaced inode guards nothing."
  (let* ((lock (make-pathname :type "lock" :defaults file))
         (key (namestring lock)))
    (unless (gethash key *instance-locks*)
      (ensure-directories-exist lock)
      (let ((fd (sb-posix:open key (logior sb-posix:o-rdwr sb-posix:o-creat) #o644)))
        (handler-case (sb-posix:lockf fd sb-posix:f-tlock 0)
          (sb-posix:syscall-error ()
            (sb-posix:close fd)
            (error "Instance ~a is already live: another process holds ~a. ~
Two instances may not share a UUID (RealityEngine_CI#296)."
                   (pathname-name file) key)))
        (setf (gethash key *instance-locks*) fd)))
    key))

(defun read-lamport-reservation (file)
  "The high-water mark persisted in FILE; 0 when the instance has never run."
  (if (probe-file file)
      (let ((text (string-trim '(#\Space #\Tab #\Newline #\Return)
                               (uiop:read-file-string file))))
        (or (and (plusp (length text)) (every #'digit-char-p text) (parse-integer text))
            (error "Lamport clock file ~a does not hold a whole number: ~s" file text)))
      0))

(defun write-lamport-reservation (file value)
  "Persist VALUE as FILE's high-water mark: written beside it, then renamed
over it, so a crash leaves the old mark or the new one and never a torn one."
  (ensure-directories-exist file)
  (let ((tmp (make-pathname :type "lamport-tmp" :defaults file)))
    (with-open-file (out tmp :direction :output :if-exists :supersede)
      (format out "~d~%" value)
      (finish-output out))
    (uiop:rename-file-overwriting-target tmp file)))

(defstruct participant-clock
  "A participant's clock (RealityEngine_CI#600): `lamport` is the full Lamport
clock (a committed step, a send, a receive), `commit` counts committed steps.
Neither resets. For an allocated participant each has a mark reserved
+lamport-reservation+ ahead (<uuid>.lamport, <uuid>.commit), and a tick past a
mark -- a receive jumping past it included -- persists the next mark first.
LAST-COMMIT is (lamport . commit) of the newest commit since boot. Receives and
sends arrive on request threads while commits run elsewhere, hence LOCK."
  uuid
  (lamport 0) (commit 0)
  (lamport-reserved 0) (commit-reserved 0)
  (lamport-file nil) (commit-file nil)
  (lock (bt2:make-lock :name "participant-clock"))
  (last-commit (cons 0 0))
  ;; Inbound RE-Clock headers since boot: well-formed, absent, refused.
  (headers-received 0) (headers-missing 0) (headers-rejected 0))

(defun pclock-start (clock file)
  "Lock the participant, then resume the clock persisted in FILE (<uuid>.lamport)
and its commit mark beside it (<uuid>.commit): start from each mark and reserve
the next block before issuing any tick. A directory from before #600 holds only
<uuid>.lamport, which counted committed steps; it seeds both marks, which keeps
lamport >= commit. A lock held elsewhere, or a file that cannot be read or
written, is an error, not a fallback -- either way ticks could be issued twice,
which is the one thing the clock must not do."
  (lock-instance file)
  (let* ((commit-file (make-pathname :type "commit" :defaults file))
         (migrating (not (probe-file commit-file)))
         (lamport (read-lamport-reservation file))
         (commit (if migrating lamport (read-lamport-reservation commit-file))))
    (setf lamport (max lamport commit))
    (setf (participant-clock-lamport-file clock) file
          (participant-clock-commit-file clock) commit-file
          (participant-clock-lamport clock) lamport
          (participant-clock-commit clock) commit
          (participant-clock-lamport-reserved clock) (+ lamport +lamport-reservation+)
          (participant-clock-commit-reserved clock) (+ commit +lamport-reservation+)
          (participant-clock-last-commit clock) (cons lamport commit))
    (write-lamport-reservation commit-file (participant-clock-commit-reserved clock))
    (write-lamport-reservation file (participant-clock-lamport-reserved clock))
    clock))

(defun boot-participant-clock (variable)
  "The participant's clock for this boot, from VARIABLE (INSTANCE_UUID for an RE,
PE_INSTANCE_UUID for a PE): an allocated UUID resumes its persisted clock; a
minted one starts at 0, being a new participant."
  (let ((allocated (env variable nil)))
    (cond ((canonical-uuid-p allocated)
           (let ((uuid (string-downcase allocated)))
             (pclock-start (make-participant-clock :uuid uuid) (lamport-file-for uuid))))
          (t (when (and allocated (plusp (length allocated)))
               (format *error-output* "~&~a ~s is not a canonical UUID; minting one~%" variable allocated))
             (make-participant-clock :uuid (make-uuid))))))

(defun pclock-advance (clock next)
  "Set lamport to NEXT, persisting the next block first when NEXT passes the
reserved mark. Caller holds the clock's lock."
  (let ((file (participant-clock-lamport-file clock)))
    (when (and file (> next (participant-clock-lamport-reserved clock)))
      (let ((reserved (+ next +lamport-reservation+)))
        (write-lamport-reservation file reserved)
        (setf (participant-clock-lamport-reserved clock) reserved)))
    (setf (participant-clock-lamport clock) next)))

(defun pclock-commit-step (clock)
  "A committed step: tick commit and lamport together, each persisted before it
is issued. Returns (values lamport commit)."
  (bt2:with-lock-held ((participant-clock-lock clock))
    (let ((commit (1+ (participant-clock-commit clock)))
          (file (participant-clock-commit-file clock)))
      (when (and file (> commit (participant-clock-commit-reserved clock)))
        (let ((reserved (+ commit +lamport-reservation+)))
          (write-lamport-reservation file reserved)
          (setf (participant-clock-commit-reserved clock) reserved)))
      (setf (participant-clock-commit clock) commit)
      (let ((lamport (pclock-advance clock (1+ (participant-clock-lamport clock)))))
        (setf (participant-clock-last-commit clock) (cons lamport commit))
        (values lamport commit)))))

(defun pclock-send (clock)
  "A send -- a response or an outbound call: tick lamport; return it."
  (bt2:with-lock-held ((participant-clock-lock clock))
    (pclock-advance clock (1+ (participant-clock-lamport clock)))))

(defun pclock-receive (clock received)
  "A receive: max(local, RECEIVED) + 1, or local + 1 when RECEIVED is NIL."
  (bt2:with-lock-held ((participant-clock-lock clock))
    (pclock-advance clock (1+ (max (participant-clock-lamport clock) (or received 0))))))

(defun pclock-last-commit (clock)
  "(lamport . commit) of the newest commit since boot."
  (bt2:with-lock-held ((participant-clock-lock clock))
    (participant-clock-last-commit clock)))

(defun pclock-count-header (clock kind)
  "Count an inbound request's RE-Clock header: :received, :missing or :rejected."
  (bt2:with-lock-held ((participant-clock-lock clock))
    (ecase kind
      (:received (incf (participant-clock-headers-received clock)))
      (:missing (incf (participant-clock-headers-missing clock)))
      (:rejected (incf (participant-clock-headers-rejected clock))))))

(defun pclock-headers-json (clock)
  "`headers` on a clock route: {received, missing, rejected} since boot."
  (bt2:with-lock-held ((participant-clock-lock clock))
    (obj "received" (participant-clock-headers-received clock)
         "missing" (participant-clock-headers-missing clock)
         "rejected" (participant-clock-headers-rejected clock))))

(defun pclock-event-json (clock)
  "`clock` on a message the participant stores or forwards: a tick, as
{instance, lamport} (SURFACE_SPEC \"The instance clock\", body fields)."
  (obj "instance" (participant-clock-uuid clock) "lamport" (pclock-send clock)))

(defun pclock-header (clock lamport)
  (format nil "instance=~a; lamport=~d" (participant-clock-uuid clock) lamport))

;; The RE's names for its clock, kept so call sites read as before.
(defun state-clock (state)
  "STATE's participant clock, given the state's instance UUID."
  (let ((clock (reality-state-clock state)))
    (unless (participant-clock-uuid clock)
      (setf (participant-clock-uuid clock) (state-instance-uuid state)))
    clock))

(defun start-lamport-clock (state file)
  "Resume STATE's clock from FILE (see PCLOCK-START). Returns STATE."
  (pclock-start (state-clock state) file)
  state)

(defun boot-instance-clock (state)
  "Give STATE its instance UUID and clock at boot (INSTANCE_UUID)."
  (let ((clock (boot-participant-clock "INSTANCE_UUID")))
    (setf (reality-state-clock state) clock
          (reality-state-instance-uuid state) (participant-clock-uuid clock))
    state))

(defun state-instance-uuid (state)
  "This instance's UUID, minted on first use for a state built without one."
  (or (reality-state-instance-uuid state)
      (setf (reality-state-instance-uuid state) (make-uuid))))

(defun commit-step (state) (pclock-commit-step (state-clock state)))

(defun kline-failed (state condition)
  "A store that cannot be written stops capture, not the engine, and says so."
  (format *error-output* "~&K-line capture stopped: ~a~%" condition)
  (setf (klt-capture (reality-state-klines state)) nil))

(defun refresh-corpus-fingerprint (state)
  "The resident corpus fingerprint, recomputed when the mapping version moves.
Every step reports it, whatever K-line capture says (RealityEngine_CI#972)."
  (unless (eql (reality-state-kline-fingerprint-version state) (reality-state-mapping-version state))
    (let ((tracker (reality-state-klines state))
          (pairs nil))
      (maphash (lambda (_ m)
                 (declare (ignore _))
                 (push (cons (machine-name m) (or (machine-declared m) (obj "name" (machine-name m)))) pairs))
               (reality-state-machines state))
      (setf (reality-state-kline-fingerprint state) (corpus-fingerprint pairs)
            (reality-state-kline-fingerprint-version state) (reality-state-mapping-version state))
      (when tracker
        (setf (klt-longest-path tracker) (kline-longest-path (reality-state-machines state)))))))

(defun capture-klines (state step commit composed merge-batch isre osre)
  (handler-case (refresh-corpus-fingerprint state)
    (error (e) (kline-failed state e)))
  ;; The re-deployments swapped in before this step, which it reports (#972).
  (setf (reality-state-redeployed-step state) step
        (reality-state-redeployed-at-step state)
        (stable-sort (reverse (reality-state-pending-redeployed state)) #'octets< :key (lambda (r) (jstring r "machine" "")))
        (reality-state-pending-redeployed state) nil)
  (let ((tracker (reality-state-klines state)))
    (when (and tracker (klt-capture tracker) composed)
      (handler-case
          (progn
            (kline-on-step tracker step commit composed merge-batch isre osre
                           (reality-state-machines state) (reality-state-kline-fingerprint state)
                           (held-snapshot state)))
        (error (e) (kline-failed state e))))))
(defun snapshot-store-op (actor fn)
  "FN of the snapshot store, answering (status body): on the actor for memory and
file, whose tables are the actor's; on this thread for qdrant, so a Qdrant round
trip never holds up a step (#900). Off is 503, and so is a store that cannot answer."
  (let ((st (actor-ask actor (lambda (state) (reality-state-snapshot-store state)))))
    (if (not (snapshot-store-enabled-p st))
        (list 503 (obj "error" "snapshots are disabled"))
        (handler-case (if (snapshot-store-qdrant-p st)
                          (funcall fn st)
                          (actor-ask actor (lambda (state) (declare (ignore state)) (funcall fn st))))
          (snapshot-store-unavailable (c) (list 503 (obj "error" (format nil "~a" c))))))))

(defun snapshot-response (result)
  "RESULT is (status body)."
  (if (= (first result) 200) (json-response (second result)) (json-response (second result) (first result))))

(defun refresh-corpus-fingerprint (state)
  (unless (eql (reality-state-kline-fingerprint-version state) (reality-state-mapping-version state))
    (let (pairs)
      (maphash (lambda (_ m)
                 (declare (ignore _))
                 (push (cons (machine-name m) (or (machine-declared m) (obj "name" (machine-name m)))) pairs))
               (reality-state-machines state))
      (setf (reality-state-kline-fingerprint state) (corpus-fingerprint pairs))
      (when (reality-state-klines state)
        (setf (klt-longest-path (reality-state-klines state)) (kline-longest-path (reality-state-machines state))))
      (setf (reality-state-kline-fingerprint-version state) (reality-state-mapping-version state))))
  (reality-state-kline-fingerprint state))

(defun snapshot-state-parts (state from to)
  "(values controls machine-controls overrides arbitration), by corpus machine name."
  (let ((controls (obj)) (machine-controls (obj)) (overrides (obj)))
    (dolist (c (engine-controls))
      (destructuring-bind (name scope reader &rest _) c
        (declare (ignore _))
        (let ((read (funcall reader state)))
          (if (string= scope "engine")
              (setf (gethash name controls) (jget read "value"))
              (let ((v (jget read "value")))
                (when (hash-table-p v)
                  (maphash (lambda (id val)
                             (let ((m (gethash id (reality-state-machines state))))
                               (when m
                                 (let ((per (or (gethash (machine-name m) machine-controls)
                                                (setf (gethash (machine-name m) machine-controls) (obj)))))
                                   (setf (gethash name per) val)))))
                           v)))))))
    (maphash (lambda (_ m)
               (declare (ignore _))
               (let ((j (machine-json m)))
                 (setf (gethash (machine-name m) overrides)
                       (obj "arbiterRule" (jget j "arbiterRule")
                            "outputMergeTransformation" (jget j "outputMergeTransformation")
                            "outputMergeLocked" (json-bool (machine-output-merge-locked m))))))
             (reality-state-machines state))
    (values controls machine-controls overrides
            (if (reality-state-arbitration-retention-p state)
                (let (steps)
                  (maphash (lambda (n entry) (when (<= from n to) (push (cons n entry) steps)))
                           (reality-state-arbitration-steps state))
                  (vectorize (mapcar (lambda (p) (arbitration-step-json state (car p) (cdr p)))
                                     (sort steps #'< :key #'car))))
                +json-null+))))

(defun snapshot-route-capture (state body)
  (let ((st (reality-state-snapshot-store state)))
    (unless (snapshot-store-enabled-p st) (return-from snapshot-route-capture (list 503 (obj "error" "snapshots are disabled"))))
    (let* ((scope-j (jget body "scope"))
           (names (let (n) (maphash (lambda (_ m) (declare (ignore _)) (push (machine-name m) n)) (reality-state-machines state)) n))
           (scope (cond ((vectorp scope-j) (coerce scope-j 'list))
                        ((or (null scope-j) (eq scope-j +json-null+) (equal scope-j "corpus")) nil)
                        (t (return-from snapshot-route-capture
                             (list 422 (obj "error" "scope is \"corpus\" or a list of machine names")))))))
      (dolist (n scope)
        (unless (member n names :test #'string=)
          (return-from snapshot-route-capture (list 422 (obj "error" (format nil "no machine ~a" n))))))
      (flet ((step-arg (k)
               (let ((v (jget body k)))
                 (cond ((or (null v) (eq v +json-null+)) nil)
                       ((and (realp v) (>= v 0) (= v (truncate v))) (truncate v))
                       (t :bad)))))
        (let ((from (step-arg "from")) (to (step-arg "to")))
          (when (or (eq from :bad) (eq to :bad))
            (return-from snapshot-route-capture (list 422 (obj "error" "from and to are step numbers"))))
          (let* ((steps (sret-steps (reality-state-snapshot-retention state)))
                 (newest (if steps (sst-step (car (last steps))) -1))
                 (to* (or to from newest)) (from* (or from to*)))
            (multiple-value-bind (controls machine-controls overrides arbitration)
                (snapshot-state-parts state from* to*)
              (multiple-value-bind (snap status err)
                  (snapshot-capture (reality-state-snapshot-retention state)
                                    :scope scope :from from :to to
                                    :scope-given (or (vectorp scope-j) (equal scope-j "corpus"))
                                    :fingerprint (refresh-corpus-fingerprint state)
                                    :machine-count (hash-table-count (reality-state-machines state))
                                    :controls controls :machine-controls machine-controls :overrides overrides
                                    :arbitration arbitration :machines (reality-state-machines state))
                (if (null snap)
                    (list status err)
                    (let ((id (snapshot-id snap)))
                      ;; A Qdrant store is written by the route, off the actor (#900).
                      (unless (snapshot-store-qdrant-p st) (snapshot-store-put st id snap))
                      (list 200 (obj "id" id "digest" (jget snap "digest") "span" (jget (jget snap "kline") "span"))
                            snap)))))))))))

(defun snapshot-route-restore (state body)
  (let ((st (reality-state-snapshot-store state)))
    (unless (snapshot-store-enabled-p st) (return-from snapshot-route-restore (list 503 (obj "error" "snapshots are disabled"))))
    (let ((snap (cond ((hash-table-p (jget body "snapshot")) (jget body "snapshot"))
                      ((stringp (jget body "id"))
                       (or (snapshot-store-get st (jget body "id"))
                           (return-from snapshot-route-restore
                             (list 404 (obj "error" (format nil "no snapshot ~a" (jget body "id")))))))
                      (t (return-from snapshot-route-restore (list 422 (obj "error" "body is {id} or {snapshot}")))))))
      (unless (equal (jstring snap "format" "") "re-snapshot/1")
        (return-from snapshot-route-restore (list 422 (obj "error" "unknown format"))))
      (unless (equal (jstring snap "digest" "") (snapshot-digest snap))
        (return-from snapshot-route-restore (list 422 (obj "error" "the digest does not match the body"))))
      (let ((expected (jstring (jget snap "corpus") "fingerprint" ""))
            (actual (refresh-corpus-fingerprint state)))
        (unless (string= expected actual)
          (return-from snapshot-route-restore
            (list 409 (obj "error" "corpus mismatch" "expected" expected "actual" actual)))))
      (let ((by-name (make-hash-table :test #'equal)))
        (maphash (lambda (_ m) (declare (ignore _)) (setf (gethash (machine-name m) by-name) m)) (reality-state-machines state))
        ;; Controls first: historyLimit bounds what follows.
        (let ((controls (jget snap "controls")))
          (when (hash-table-p controls)
            (dolist (c (engine-controls))
              (destructuring-bind (name scope reader writer &rest _) c
                (declare (ignore reader _))
                (multiple-value-bind (v present) (gethash name controls)
                  (when (and present (string= scope "engine"))
                    (let ((r (funcall writer state (obj "value" v))))
                      (when (and (consp r) (eq (first r) :refused))
                        (return-from snapshot-route-restore (list 422 (obj "error" (second r))))))))))))
        (let ((mc (jget snap "machineControls")))
          (when (hash-table-p mc)
            (maphash (lambda (name per)
                       (let ((m (gethash name by-name)) (v (and (hash-table-p per) (gethash "transitionsInhibited" per))))
                         (when (and m (member v (list t +json-false+)))
                           (setf (machine-transitions-inhibited m) (eq v t)))))
                     mc)))
        (let ((ov (jget snap "machineOverrides")))
          (when (hash-table-p ov)
            (maphash (lambda (name o)
                       (let ((m (gethash name by-name)))
                         (when (and m (hash-table-p o))
                           (when (stringp (jget o "outputMergeTransformation"))
                             (setf (machine-output-merge-transformation m)
                                   (output-merge-name (jget o "outputMergeTransformation"))))
                           (multiple-value-bind (lk present) (gethash "outputMergeLocked" o)
                             (when present (setf (machine-output-merge-locked m) (eq lk t)))))))
                     ov)))
        (let* ((kl (jget snap "kline"))
               (corpus (stringp (jget kl "scope")))
               (scope (if corpus
                          (loop for n being the hash-keys of by-name collect n)
                          (coerce (jget kl "scope") 'list)))
               (after (map 'list (lambda (e) (list (jstring e "machine" "") (jstring e "sequence" "") (jstring e "event" "")
                                                    (eq (jget e "justMatched") t)))
                           (jget kl "activeAfter"))))
          ;; A restore replaces the held output cells of the machines it restores,
          ;; as it replaces their active lists (SURFACE_SPEC 1.6.3, #1108).
          (let ((held (reality-state-held-outputs state)))
            (when held
              (dolist (name scope)
                (let ((m (gethash name by-name)))
                  (when m
                    (loop for key in (loop for k being the hash-keys of held collect k)
                          when (string= (car key) (machine-id m)) do (remhash key held)))))))
;; The held output cells come back with the active lists (#1108).
          (restore-held state scope (jget kl "heldAfter"))
          ;; Each scoped machine's events take exactly the listed state; restored
          ;; events start a fresh predecessor chain (a snapshot carries none).
          (dolist (name scope)
            (let ((m (gethash name by-name)))
              (when m
                (maphash (lambda (_ seq)
                           (declare (ignore _))
                           (maphash (lambda (_ ev)
                                      (declare (ignore _))
                                      (setf (reality-event-active-p ev) nil (reality-event-just-matched-p ev) nil
                                            (reality-event-predecessor-chain ev) nil))
                                    (sequence-vectors seq)))
                         (machine-sequences m)))))
          (dolist (e after)
            (destructuring-bind (mname sid eid jm) e
              (let* ((m (and (member mname scope :test #'string=) (gethash mname by-name)))
                     (seq (and m (gethash sid (machine-sequences m))))
                     (ev (and seq (gethash eid (sequence-vectors seq)))))
                (when ev (setf (reality-event-active-p ev) t (reality-event-just-matched-p ev) jm)))))
          ;; Any restore is a retention boundary (#904): the next step starts
          ;; from the live list, and until it the restored snapshot is what a
          ;; capture returns.
          (snapshot-retention-restore (reality-state-snapshot-retention state)
                                      (snapshot-all-actives (reality-state-machines state))
                                      kl (or (jget snap "arbitration") +json-null+))
          (when corpus
            (let ((to (truncate (jnumber (jget kl "span") "to" 0))))
              (setf (reality-state-isre-history state) (map 'list (lambda (p) (jget p "isre")) (jget kl "pairs"))
                    (reality-state-osre-history state) (map 'list (lambda (p) (jget p "osre")) (jget kl "pairs"))
                    (reality-state-step-count state) (1+ to))
              (clrhash (reality-state-arbitration-steps state))
              (signal-step-completed state to)))
          ;; A restore is a reset for K-line capture: open K-lines close
          ;; interrupted/reset. It commits no step, so lamport does not tick.
          (when (and (reality-state-klines state) (klt-capture (reality-state-klines state)))
            (handler-case (progn (kline-on-reset (reality-state-klines state))
                                 ;; The paths it restored in flight open `entry` K-lines.
                                 (kline-set-baseline (reality-state-klines state) (reality-state-machines state) (held-snapshot state)))
              (error (e) (kline-failed state e))))
          (list 200 (obj "digest" (jget snap "digest")
                         "step" (if corpus (truncate (jnumber (jget kl "span") "to" 0))
                                    (1- (reality-state-step-count state))))))))))

(defun clock-send (state) (pclock-send (state-clock state)))
(defun clock-receive (state received) (pclock-receive (state-clock state) received))
(defun last-commit (state) (pclock-last-commit (state-clock state)))

(defun lamport-tick-json (state lamport commit step-number)
  "The clock as every surface reports it: {instance, lamport, commit, step}."
  (obj "instance" (state-instance-uuid state) "lamport" lamport "commit" commit "step" step-number))

;; ── The RE-Clock header (SURFACE_SPEC "The header", RealityEngine_CI#600) ──
(defconstant +max-lamport+ 9007199254740991
  "2^53 - 1: the largest lamport an RE-Clock header may carry.")

(defun lower-uuid-p (string)
  (and (canonical-uuid-p string) (notany #'upper-case-p string)))

(defun re-clock-json (value)
  "{instance, lamport} from a well-formed RE-Clock VALUE, or NIL (CI#603)."
  (let ((lamport (and (stringp value) (parse-re-clock value))))
    (when lamport
      (obj "instance" (subseq (string-trim " " (subseq value 0 (position #\; value))) 9)
           "lamport" lamport))))

(setf *request-clock-parser* 're-clock-json)

(defun parse-re-clock (value)
  "The sender's lamport from an RE-Clock value, or NIL when it is malformed:
`instance=<lower-case uuid>; lamport=<n>`, both once and in that order, N an
integer in [0, 2^53 - 1] with no sign or leading zeros."
  (let ((semi (and (stringp value) (position #\; value))))
    (when (and semi (null (position #\; value :start (1+ semi))))
      (let ((first (string-trim " " (subseq value 0 semi)))
            (second (string-trim " " (subseq value (1+ semi)))))
        (when (and (> (length first) 9) (string= "instance=" first :end2 9)
                   (> (length second) 8) (string= "lamport=" second :end2 8))
          (let ((uuid (subseq first 9))
                (digits (subseq second 8)))
            (when (and (lower-uuid-p uuid)
                       (<= (length digits) 16)
                       (every #'digit-char-p digits)
                       (or (= (length digits) 1) (char/= (char digits 0) #\0)))
              (let ((n (parse-integer digits)))
                (when (<= n +max-lamport+) n)))))))))

(defun install-participant-clock (clock)
  "The participant clock on this process's HTTP boundaries (#600), for the RE
and the PE alike. Server: every request is a receive, applied before it is
handled, a malformed or repeated RE-Clock refused with 400 (still a receive),
and every response a send stamped RE-Clock. Client: every call to an internal
peer a send (stamped) and its response a receive; an external party is never
stamped."
  (setf *request-receive*
        (lambda ()
          (let ((values (loop for (name . value) in (hunchentoot:headers-in*)
                              when (eq name :re-clock) collect value)))
            (cond ((null values)
                   (pclock-count-header clock :missing)
                   (pclock-receive clock nil) nil)
                  ((and (null (cdr values)) (parse-re-clock (car values)))
                   (pclock-count-header clock :received)
                   (pclock-receive clock (parse-re-clock (car values))) nil)
                  (t (pclock-count-header clock :rejected)
                     (pclock-receive clock nil)
                     (error-response "malformed RE-Clock header" 400)))))
        *response-send*
        (lambda ()
          (setf (hunchentoot:header-out "RE-Clock")
                (pclock-header clock (pclock-send clock))))
        *client-clock-stamp*
        (lambda () (pclock-header clock (pclock-send clock)))
        *client-clock-receive*
        (lambda (header) (pclock-receive clock (and header (parse-re-clock header))))))

(defun install-request-clock (state)
  "The RE's participant clock on its HTTP boundaries."
  (install-participant-clock (state-clock state)))

;; ── Arbitration retention keyed by step (RealityEngine_CI#296) ───────────────
;; Every function here runs on the actor thread, which is what serialises the
;; table: the commit, the reads and the control writes are all actor messages.

(defun prune-arbitration-steps (state latest)
  "Drop every retained step outside the window ending at LATEST."
  (let ((steps (reality-state-arbitration-steps state))
        (floor (1+ (- latest (reality-state-arbitration-window state))))
        (dead nil))
    (maphash (lambda (step entry)
               (declare (ignore entry))
               (when (< step floor) (push step dead)))
             steps)
    (dolist (step dead) (remhash step steps))))

(defun retain-arbitration (state step-number clock records)
  "Keep STEP-NUMBER's records, stamped with the CLOCK, (lamport . commit), it
committed at, when retention is on and the window is non-empty."
  (when (and (reality-state-arbitration-retention-p state)
             (plusp (reality-state-arbitration-window state)))
    (setf (gethash step-number (reality-state-arbitration-steps state)) (cons clock records))
    (prune-arbitration-steps state step-number)))

(defun compose-key (producer-machine-id producer-sequence-id)
  (format nil "~a|~a" producer-machine-id producer-sequence-id))

(defun semantics-key-for-rel (rel)
  "Manifest keys are <domain>/<stem>: domains/<d>/X.json -> d/X, else core/X."
  (let ((no-ext (if (uiop:string-suffix-p rel ".json")
                    (subseq rel 0 (- (length rel) 5))
                    rel)))
    (if (uiop:string-prefix-p "domains/" no-ext)
        (subseq no-ext 8)
        (format nil "core/~a" no-ext))))

(defun machine-json-list-rows (machine-dir &optional semantics-by-key)
  "Rows for GET /api/machines/json/list — recursive so files in domain
subdirectories (machines/domains/<name>/) are included. SEMANTICS-BY-KEY,
when provided, is the \"machines\" object of the corpus OWL semantics
manifest; matching rows gain semanticsIri/semanticsHash (roadmap M4)."
  (let ((dir (uiop:ensure-directory-pathname machine-dir))
        (rows nil))
    (when (uiop:directory-exists-p dir)
      ;; Relativize truename against truename. `collect-json-files-recursive`
      ;; walks with `uiop:directory-files`, which does NOT resolve symlinks --
      ;; the comment that once stood here claimed it returned truenames, and
      ;; that claim is what made this look correct.
      ;;
      ;; On macOS /tmp is a symlink to /private/tmp, and the harness serves the
      ;; corpus from /tmp/realityengine-<profile>-corpus/machines. So `full` was
      ;; /tmp/... while `dir-name` was /private/tmp/..., the prefix test failed,
      ;; and every row fell back to `(file-namestring path)` -- a bare basename.
      ;;
      ;; Two things broke silently. relFile stopped being path-aware, against
      ;; the corpus addressing contract every engine is held to. And
      ;; `semantics-key-for-rel` then derived core/<stem> instead of
      ;; <domain>/<stem>, matched nothing in the manifest, and dropped
      ;; semanticsIri/semanticsHash from every row -- measured 0 of 21 here
      ;; against 18 of 21 on cpp and scala, which is roadmap M4's open item.
      (let ((dir-name (namestring (truename dir))))
        (dolist (path (collect-json-files-recursive dir))
          (let* ((full (namestring (truename path)))
                 (rel (if (and (> (length full) (length dir-name))
                               (string= dir-name full :end2 (length dir-name)))
                          (subseq full (length dir-name))
                          (file-namestring path)))
                 (rel-clean (substitute #\/ #\\ rel))
                 ;; A catalog of files, never opened (SURFACE_SPEC "The corpus
                 ;; file catalog", RealityEngine_CI#677, option C). The
                 ;; placeholders name/description/version/metadata/sequenceCount
                 ;; are gone: Scala read real values, a 2-1 split on all five.
                 (row (obj "filename" (file-namestring path)
                           "relFile" rel-clean)))
            (when semantics-by-key
              (let ((entry (jget semantics-by-key (semantics-key-for-rel rel-clean))))
                (when (jobject-p entry)
                  (setf (jget row "semanticsIri") (jstring entry "iri" +json-null+))
                  (setf (jget row "semanticsHash") (jstring entry "sha256" +json-null+)))))
            (push row rows)))))
    (nreverse rows)))

(defun resolve-machine-json-path (machine-dir name)
  "Resolve NAME to a machine JSON file under MACHINE-DIR. Tries the flat
path first, then falls back to a recursive basename search so files in
domain subdirectories load by filename (corpus filenames are unique)."
  (when (search ".." name)
    (error "Invalid machine name: ~a" name))
  (let* ((dir (uiop:ensure-directory-pathname machine-dir))
         (filename (if (and (>= (length name) 5)
                            (string= ".json" name :start2 (- (length name) 5)))
                       name
                       (format nil "~a.json" name)))
         (flat (merge-pathnames filename dir)))
    (if (probe-file flat)
        flat
        (or (find filename (collect-json-files-recursive dir)
                  :key #'file-namestring :test #'string=)
            flat))))

(defun ensure-space-length (state length)
  "Grow the perceptual space so [0, LENGTH) is addressable.

Regression guard for #24: a machine whose perceptualMapping runs past the
configured dimension must still receive input.  The growth path is
GROW-PERCEPTUAL-SPACE (doubling, amortised O(1)) rather than the old
append + make-list, which allocated a fresh full-length list and measured it
with two more O(n) LENGTH calls."
  (setf (reality-state-perceptual-space state)
        (grow-perceptual-space (reality-state-perceptual-space state) length))
  (when (> length (reality-state-dimension state))
    (setf (reality-state-dimension state) length)))

(defun register-compose-subscriptions (state machine)
  (let* ((compose (jget (machine-metadata machine) "compose"))
         (subscriptions (and (jobject-p compose) (jget compose "subscriptions"))))
    (when (jarray-p subscriptions)
      (dolist (sub (jarray-list subscriptions))
        (let ((producer-machine-id (jstring sub "producerMachineId" nil))
              (producer-sequence-id (jstring sub "producerSequenceId" nil))
              (bit-offset (jnumber sub "bitOffset" nil)))
          (when (and producer-machine-id producer-sequence-id bit-offset (>= bit-offset 0))
            (let* ((bit (truncate bit-offset))
                   (key (compose-key producer-machine-id producer-sequence-id))
                   (row (obj "producerMachineId" producer-machine-id
                             "producerSequenceId" producer-sequence-id
                             "subscriberMachineId" (machine-id machine)
                             "bitOffset" bit)))
              (push row (gethash key (reality-state-event-bus-subscriptions state)))
              (ensure-space-length state (1+ bit)))))))))

(defun unregister-compose-subscriptions (state machine-id)
  (let ((updates nil)
        (deletes nil))
    (maphash
     (lambda (key rows)
       (let ((remaining (remove-if (lambda (row)
                                     (string= (jstring row "subscriberMachineId" "") machine-id))
                                   rows)))
         (if remaining
             (push (cons key remaining) updates)
             (push key deletes))))
     (reality-state-event-bus-subscriptions state))
    (dolist (update updates)
      (setf (gethash (car update) (reality-state-event-bus-subscriptions state))
            (cdr update)))
    (dolist (key deletes)
      (remhash key (reality-state-event-bus-subscriptions state)))))

(defun event-bus-subscription-count (state)
  (let ((count 0))
    (maphash (lambda (_ rows)
               (declare (ignore _))
               (incf count (length rows)))
             (reality-state-event-bus-subscriptions state))
    count))

(defun version-on-conflict (state machine)
  "Resolve a name conflict by versioning MACHINE and reallocating its regions.

Returns T when it versioned. SURFACE_SPEC, \"POST /api/machines always
ingests\" (RealityEngine_CI#357): the route must never reject a resident name
and never replace the machine holding it — it used to mint a fresh id and keep
the requested name, so two resident machines answered to one name and a caller's
bad retry became corrupted engine state.

\"Resident\" is runtime state: a machine previously ingested and still held in
THIS engine's machine corpus. DELETE frees the name, and the next POST of it is
not a conflict — no suffix, declared mapping honoured.

The allocation is fixed rather than free because regions are NOT engine-scoped
the way ids are: mergeBatch carries region.offset, activeRegions is ordered on
it, and the merge batch is ordered by (machineName, region.offset). An allocator
choosing differently per runtime would place every conflicted machine's output
somewhere different on each engine, and every comparison over those fields would
report an allocation difference as an engine divergence.

The RESIDENT machine is never touched, renamed or moved."
  (let ((resident (make-hash-table :test #'equal)))
    (maphash (lambda (_ m) (declare (ignore _))
               (setf (gethash (machine-name m) resident) t))
             (reality-state-machines state))
    (when (gethash (machine-name machine) resident)
      ;; The requested name's BASE — its trailing " v<n>" removed, if it has
      ;; one. Appending to the requested name verbatim would give "Foo v2 v2"
      ;; and then "Foo v2 v2 v2", so a caller re-posting what it received would
      ;; drift further from the base on every attempt. Recovering the base keeps
      ;; one version sequence per machine name however the caller addresses it.
      (let ((base (let* ((name (machine-name machine))
                         (marker (search " v" name :from-end t)))
                    (if (and marker
                             (> (length name) (+ marker 2))
                             (every #'digit-char-p (subseq name (+ marker 2))))
                        (subseq name 0 marker)
                        name))))
        (loop for n from 2
              for candidate = (format nil "~a v~d" base n)
              unless (gethash candidate resident)
                do (setf (machine-name machine) candidate)
                   (return))
        ;; The declared mapping is DISCARDED. A machine with no mapping cannot
        ;; be given one — it never enters the perceptual space — so it is
        ;; ingested under the versioned name with nothing allocated.
        (let ((mapping (machine-mapping machine)))
          (when mapping
            (let* ((base (reality-state-dimension state))
                   (in-len (region-length (mapping-input mapping)))
                   (out-len (region-length (mapping-output mapping))))
              (setf (mapping-input mapping) (make-region :offset base :length in-len)
                    (mapping-output mapping) (make-region :offset (+ base in-len)
                                                          :length out-len)))))
        t))))

(defun corpus-document (machine)
  "MACHINE as a corpus document: the internal form converted back to the shape
machine.schema.json declares (RealityEngine_CI#436).

Two conversions, both undoing a normalisation applied at load:

  - `arbiterRule` upper-cased, because the schema's enum is (\"PASSTHROUGH\")
    and ARBITER-NAME lower-cases on the way in;
  - `inputSequences` lifted out of `metadata` to machine level, where the schema
    declares it. All three runtimes store it in metadata internally; exporting
    it there exports the storage rather than the document.

Everything else is carried through unchanged, including the runtime state the
schema does not declare — isActive, state, wasJustMatched — which
`additionalProperties: true` permits and the Manager's live layer reads."
  (let* ((doc (machine-json machine :full t))
         (metadata (jget doc "metadata"))
         (sequences (and (jobject-p metadata) (jget metadata "inputSequences"))))
    (setf (jget doc "arbiterRule") (string-upcase (or (jget doc "arbiterRule") "passthrough")))
    (when sequences
      (setf (jget doc "inputSequences") sequences)
      ;; A COPY of the metadata table, without inputSequences.
      ;;
      ;; MACHINE-JSON returns the machine's own metadata hash table rather than
      ;; a copy of it, so REMHASH here mutated the stored machine: the first
      ;; export lifted the sequences out and every export after it returned
      ;; none. Measured before the fix — export #1 carried 3, #2 and #3 carried
      ;; 0 — and the damage outlived the request, because the machine in the
      ;; corpus had lost them.
      ;;
      ;; The round-trip check did not catch it: it exports, re-ingests, and
      ;; exports the NEW machine, which has its own metadata. Only exporting the
      ;; SAME machine twice shows it.
      (let ((trimmed (obj)))
        (maphash (lambda (k v)
                   (unless (string= k "inputSequences")
                     (setf (gethash k trimmed) v)))
                 metadata)
        (setf (jget doc "metadata") trimmed)))
    doc))

(defun notification-band (state)
  "(offset . length) of the notification band, loading the allocation once;
NIL without one (SURFACE_SPEC \"Re-deployment\", #972)."
  (let ((band (reality-state-notification-band state)))
    (when (null band)
      (setf band :none)
      (handler-case
          (let* ((dir (uiop:ensure-directory-pathname (reality-state-machine-dir state)))
                 (file (uiop:merge-pathnames* "../domains/mutation-bus-allocation.json" dir)))
            (when (probe-file file)
              (let* ((alloc (parse-json (safe-read-file file)))
                     (b (jget alloc "band")))
                (setf band (cons (truncate (jnumber b "offset" -1)) (truncate (jnumber b "length" 0))))
                (when (jobject-p (jget alloc "cells"))
                  (maphash (lambda (name cell)
                             (setf (gethash name (reality-state-notification-cells state)) (truncate cell)
                                   (gethash (truncate cell) (reality-state-notification-used state)) t))
                           (jget alloc "cells")))
                (format *error-output* "~&Reality Engine notification cells — ~d allocated~%"
                        (hash-table-count (reality-state-notification-cells state))))))
        (error (e)
          (setf band :none)
          (format *error-output* "~&Reality Engine notification cells — allocation unreadable, none added: ~a~%" e)))
      (setf (reality-state-notification-band state) band))
    (and (consp band) (>= (car band) 0) band)))

(defun add-notification (state machine)
  "Add MACHINE's notification edge and its clearer CES, R = a -> !a, from the
corpus allocation (owner, 2026-12-04; #972). A machine that declares its own
notification edge, or a clone, gets nothing. Never in the declared form."
  (let ((band (notification-band state)))
    (when (and band (not (machine-clone-of machine)) (not (machine-notification-bus machine)))
      (let* ((name (machine-name machine))
             (cell (or (gethash name (reality-state-notification-cells state))
                       (loop for c from (car band) below (+ (car band) (cdr band))
                             unless (gethash c (reality-state-notification-used state))
                               do (setf (gethash name (reality-state-notification-cells state)) c
                                        (gethash c (reality-state-notification-used state)) t)
                                  (return c)))))
        (when cell
          (let* ((bus (format nil "mutation/~a" name))
                 (region (obj "offset" cell "length" 1))
                 (edge (obj "id" bus "type" "mutation-bus" "role" "notification"
                            "busInputRegion" region "busOutputRegion" (obj "offset" cell "length" 1)
                            "synthesized" t))
                 (metadata (or (machine-metadata machine) (obj)))
                 (clearer (parse-sequence
                           (obj "id" "mutation-notify-clear" "name" "R = a -> !a" "bus" bus
                                "metadata" (obj "synthesized" t)
                                "events" (vectorize
                                          (list (obj "id" "mutation-notify-a" "isInitial" t
                                                     "elements" (vectorize (list (obj "value" 1 "threshold" 0.5)))
                                                     "outputEvents" (vectorize
                                                                     (list (obj "id" "mutation-notify-not-a"
                                                                                "vector" (vectorize (list 0)))))))))
                           (machine-match-algorithm machine))))
            (unless (machine-buses machine) (setf (machine-buses machine) (make-hash-table :test #'equal)))
            (setf (gethash bus (machine-buses machine))
                  (cons (make-region :offset cell :length 1) (make-region :offset cell :length 1))
                  (machine-notification-bus machine) bus
                  (jget metadata "interconnections")
                  (vectorize (append (jarray-list (or (jget metadata "interconnections") (arr))) (list edge)))
                  (machine-metadata machine) metadata
                  (gethash "mutation-notify-clear" (machine-sequences machine)) clearer)))))))

(defun put-machine (state machine)
  (add-notification state machine)
  (unregister-compose-subscriptions state (machine-id machine))
  (setf (gethash (machine-id machine) (reality-state-machines state)) machine)
  (incf (reality-state-mapping-version state))
  (when (machine-mapping machine)
    (ensure-space-length state (max (+ (region-offset (mapping-input (machine-mapping machine)))
                                      (region-length (mapping-input (machine-mapping machine))))
                                   (+ (region-offset (mapping-output (machine-mapping machine)))
                                      (region-length (mapping-output (machine-mapping machine)))))))
  (when (machine-buses machine)
    (maphash (lambda (_ regions)
               (declare (ignore _))
               (ensure-space-length state (max (+ (region-offset (car regions)) (region-length (car regions)))
                                               (+ (region-offset (cdr regions)) (region-length (cdr regions))))))
             (machine-buses machine)))
  (register-compose-subscriptions state machine)
  machine)

;; A query value read as a number (RealityEngine_CI#674): the whole string must
;; be a decimal number, read without reader evaluation, and finite. Anything
;; else is NIL, so the route answers 400 and changes nothing.
(defun parse-finite-number (text)
  (let ((n (length text)) (i 0) (digits 0))
    (labels ((peek () (and (< i n) (char text i)))
             (digits ()
               (loop while (and (peek) (digit-char-p (peek)))
                     do (incf i) (incf digits))))
      (when (member (peek) '(#\+ #\-)) (incf i))
      (digits)
      (when (eql (peek) #\.) (incf i) (digits))
      (when (zerop digits) (return-from parse-finite-number nil))
      (when (member (peek) '(#\e #\E))
        (incf i)
        (when (member (peek) '(#\+ #\-)) (incf i))
        (let ((start i))
          (loop while (and (peek) (digit-char-p (peek))) do (incf i))
          (when (= start i) (return-from parse-finite-number nil))))
      (unless (= i n) (return-from parse-finite-number nil))
      (let ((value (handler-case
                       (let ((*read-eval* nil)
                             (*read-default-float-format* 'double-float))
                         ;; "1." reads as an integer in CL; every value is
                         ;; coerced below.
                         (read-from-string (substitute #\d #\E (substitute #\d #\e text))))
                     (error () nil))))
        (and (realp value)
             (let ((d (coerce value 'double-float)))
               (unless (or (sb-ext:float-infinity-p d) (sb-ext:float-nan-p d)) d)))))))

;; GET /api/config (SURFACE_SPEC.md): matchThreshold is the state's value,
;; which PUT /api/config/threshold writes, never a constant.
(defun config-object (state)
  (obj "eventDimension" (reality-state-dimension state)
       "matchThreshold" (reality-state-match-threshold state)
       "qdrantUrl" (reality-state-qdrant-url state)
       "collectionName" (reality-state-collection-name state)))

;; THRESHOLD is a parsed number, or NIL for "no parameter": nothing changes.
(defun write-match-threshold (state threshold)
  (when threshold
    (setf (reality-state-match-threshold state) threshold))
  (obj "success" t "threshold" (reality-state-match-threshold state)))

(defun make-reality-state-from-config (&key machine-dir dimension)
  (let ((state
          (make-reality-state
           :dimension dimension
           :machines (make-hash-table :test #'equal)
           :machine-dir machine-dir
           :perceptual-space (make-perceptual-space dimension)
           :history nil
           :engine-history nil
           :isre-history nil
           :osre-history nil
           :history-limit (env-int "RE_HISTORY_LIMIT" 250)
           :include-machine-results-p (env-bool "RE_INCLUDE_MACHINE_RESULTS" t)
           ;; Defaults stay full so no existing caller changes shape and the
           ;; parity gates keep comparing identical key sets (SURFACE_SPEC.md).
           :include-active-regions-p (env-bool "RE_INCLUDE_ACTIVE_REGIONS" t)
           :include-perceptual-space-p (env-bool "RE_INCLUDE_PERCEPTUAL_SPACE" t)
           :vector-store (make-hash-table :test #'equal)
           :sequences (make-hash-table :test #'equal)
           :qdrant-url (env "QDRANT_URL" "http://localhost:4333")
           :collection-name (env "COLLECTION_NAME"
                                 ;; The other engines read COLLECTION_NAME
                                 ;; (SURFACE_SPEC.md § GET /api/config); this
                                 ;; engine's own older name stays a fallback.
                                 (env "QDRANT_REALITY_COLLECTION" "reality-events"))
           :started-at (now-ms)
           :event-bus-subscriptions (make-hash-table :test #'equal)
           :latched-event-bits (make-hash-table :test #'equal)
           :step-count 0
           :mapping-version 0
           :cov-matched    (make-hash-table :test #'equal)
           :cov-activated  (make-hash-table :test #'equal)
           :cov-outputs    (make-hash-table :test #'equal)
           :cov-steps      (make-hash-table :test #'equal)
           :cov-paging     (make-hash-table :test #'equal)
           :cov-deprecated (make-hash-table :test #'equal)
           :checkpoints    (make-hash-table :test #'equal)
           :match-threshold 0.5d0
           :sampler-running-p nil
           :sampler-strategy "manual"
           :sampler-interval-ms 0
           :sampler-sample-count 0
           :sim-buffer nil
           :sim-buffered-region nil
           :sim-buffered-delay 100
           :sim-current-step 0
           :sim-running-p nil
           :sim-autoplay-generation 0)))
    ;; Before the corpus loads: an allocated instance that cannot keep its
    ;; clock, or whose UUID another live process holds, fails here rather than
    ;; after minutes of loading.
    (boot-instance-clock state)
    (setf (reality-state-klines state)
          (make-engine-kline-tracker (state-instance-uuid state) (lambda () (clock-send state))))
    ;; Nothing here reads the store: it is read on demand, after the corpus has
    ;; loaded, by the first K-line route, captured step or budget change (owner
    ;; ruling 2026-12-02, SURFACE_SPEC "The K-line store"). Its budget warning
    ;; reaches /api/health once it has been read.
    (dolist (machine (load-machines-from-directory machine-dir))
      (put-machine state machine))
    state))

(defun record-history (state item)
  (push item (reality-state-history state))
  (when (> (length (reality-state-history state)) (reality-state-history-limit state))
    (setf (reality-state-history state)
          (subseq (reality-state-history state) 0 (reality-state-history-limit state)))))

;; Newest-first and capped at 256, matching C++'s record_engine_history.
(defconstant +engine-history-capacity+ 256)

(defun record-engine-history (state item)
  (push item (reality-state-engine-history state))
  (when (> (length (reality-state-engine-history state)) +engine-history-capacity+)
    (setf (reality-state-engine-history state)
          (subseq (reality-state-engine-history state) 0 +engine-history-capacity+))))

(defconstant +trajectory-capacity+ 1024)

;; Dense vector -> sparse trajectory entry. A cell absent from `nonZero` is
;; zero; `length` keeps the dense width so the reconstruction is exact.
(defun begin-step-phases (state)
  "B0: the step starts. Measured only while phaseDetail is on."
  (setf (reality-state-step-phase-active-p state) (reality-state-phase-detail-p state))
  (when (reality-state-step-phase-active-p state)
    (setf (reality-state-step-phase-mark state) (get-internal-real-time))))

(defun tick-step-phase (state phase)
  "Close universal step phase PHASE (0-4) at the boundary just crossed."
  (when (reality-state-step-phase-active-p state)
    (let ((now (get-internal-real-time)))
      (incf (aref (reality-state-step-phase-seconds state) phase)
            (/ (coerce (- now (reality-state-step-phase-mark state)) 'double-float)
               internal-time-units-per-second))
      (setf (reality-state-step-phase-mark state) now))))

(defun end-step-phases (state)
  (when (reality-state-step-phase-active-p state)
    (incf (reality-state-step-detail-steps state))
    (setf (reality-state-step-phase-active-p state) nil)))

(defun sparse-trajectory (step-number dense)
  ;; MAP NIL rather than DOLIST: DENSE is the perceptual space, now a vector.
  (let ((cells nil)
        (index 0))
    (map nil (lambda (value)
               (unless (zerop value)
                 (push (obj "index" index "value" value) cells))
               (incf index))
         dense)
    (obj "stepNumber" step-number
         "length" (length dense)
         "nonZero" (vectorize (nreverse cells)))))

;; Appends ISRE(n) and OSRE(n) together. They are captured at their own
;; observation points inside the step and recorded in one action, so no observer
;; can see a step whose trajectories are half-written.
;;
;; Oldest-first. The step history is newest-first because it is read as "what
;; just happened"; these are read as sequences to be compared element by element,
;; and the index of the first disagreement is the answer they exist to give.
(defun record-trajectory (state isre osre)
  (setf (reality-state-isre-history state)
        (last (append (reality-state-isre-history state) (list isre)) +trajectory-capacity+)
        (reality-state-osre-history state)
        (last (append (reality-state-osre-history state) (list osre)) +trajectory-capacity+)))

;; Ascending stepNumber. `from` is the first stepNumber to include; `limit` caps
;; the entries returned from there (0 or nil = all).
(defun trajectory-window (entries from limit)
  (let ((selected (remove-if (lambda (entry) (< (jnumber entry "stepNumber" 0) from)) entries)))
    (vectorize (if (and limit (> limit 0))
                   (subseq selected 0 (min limit (length selected)))
                   selected))))

(defun required-dimension (state)
  "The furthest cell any resident machine declares, over input and output.

This seeded from REALITY-STATE-DIMENSION, so it reported
max(current width, corpus requirement) and a caller could not tell the two
apart. They are different facts: one is what this engine happens to hold, the
other is what its corpus needs. C++ folds machines only and SURFACE_SPEC
defines the field that way, so seeding from the current width also made this
runtime's `requiredDimension` a different quantity from the other two under the
same name.

Zero for an engine holding no mapped machine, which is what C++ reports for the
same state — an engine with nothing loaded requires nothing."
  (let ((required 0))
    (maphash
     (lambda (_ machine)
       (declare (ignore _))
       (when (machine-mapping machine)
         (let* ((mapping (machine-mapping machine))
                (input-end (+ (region-offset (mapping-input mapping))
                              (region-length (mapping-input mapping))))
                (output-end (+ (region-offset (mapping-output mapping))
                               (region-length (mapping-output mapping)))))
           (setf required (max required input-end output-end)))))
     (reality-state-machines state))
    required))

(defun stats-json (state)
  (let ((machine-count (hash-table-count (reality-state-machines state)))
        (sequence-count 0)
        (vector-count 0))
    (maphash
     (lambda (_ machine)
       (declare (ignore _))
       (incf sequence-count (hash-table-count (machine-sequences machine)))
       (dolist (sequence (machine-sequence-list machine))
         (incf vector-count (hash-table-count (sequence-vectors sequence)))))
     (reality-state-machines state))
    (obj "machineCount" machine-count
         "sequenceCount" sequence-count
         "vectorCount" vector-count
         "dimension" (reality-state-dimension state)
         "requiredDimension" (required-dimension state)
         "historySize" (length (reality-state-history state))
         "mappingVersion" (reality-state-mapping-version state)
         "eventBusSubscriptionCount" (event-bus-subscription-count state)
         "latchedEventBitCount" (hash-table-count (reality-state-latched-event-bits state)))))

(defun reset-reality-state (state)
  ;; A reset releases every prepared re-deployment (#972).
  (clrhash (reality-state-prepared state))
  ;; Open K-lines close `interrupted` (reset) at the last committed step (#603).
  (when (reality-state-klines state)
    (handler-case (kline-on-reset (reality-state-klines state))
      (error (e) (kline-failed state e))))
  ;; Step numbers restart, so the completion point does too (#375).
  (reset-step-signal state)
  ;; Arbitration records belong to a step, and a reset ends every step there
  ;; was. GET /api/arbitration kept answering with the step before the reset
  ;; until the next one ran (RealityEngine_CI#296, baseline finding B). The
  ;; retained steps go too; the instance UUID stays, so the Lamport clock
  ;; restarts its count under the same engine.
  (setf (reality-state-arbitration state) nil)
  (clrhash (reality-state-arbitration-steps state))
  (snapshot-retention-reset (reality-state-snapshot-retention state))
  (maphash (lambda (_ machine)
             (declare (ignore _))
             (dolist (sequence (machine-sequence-list machine))
               (reset-sequence sequence)))
           (reality-state-machines state))
  (setf (reality-state-perceptual-space state)
        (make-perceptual-space (reality-state-dimension state))
        (reality-state-history state) nil
        (reality-state-engine-history state) nil
        (reality-state-isre-history state) nil
        (reality-state-osre-history state) nil
        (reality-state-latched-event-bits state) (make-hash-table :test #'equal)
        (reality-state-held-outputs state) nil
        (reality-state-step-count state) 0
        (reality-state-sim-current-step state) 0
        (reality-state-sim-running-p state) nil
        (reality-state-failsafe-active-p state) nil
        (reality-state-failsafe-reason state) nil
        (reality-state-failsafe-activated-at-step state) nil)
  ;; CES coverage deliberately survives the reset.
  ;;
  ;; It answers "has this sequence EVER emitted output" — the help text says
  ;; "never emitted output", and C++ agrees by construction: CesCoverageRegistry
  ;; has a reset() and nothing calls it, so its counters are cumulative for the
  ;; life of the process.
  ;;
  ;; Clearing them here made the metric useless under any harness that resets
  ;; between iterations, which is what the corpus parity loop does. Coverage
  ;; started empty every iteration, only the sequences firing within that
  ;; iteration's steps were recorded, and `ces_unfired_sequences` climbed toward
  ;; the sequence total as the corpus grew — 1661 of 1661 at 372 machines, while
  ;; C++ held at 33. On "Unfired Critical Event Sequences by runtime" that is a
  ;; line rising monotonically with corpus size against a flat one
  ;; (RealityEngine_CI#218).
  ;;
  ;; Reset clears what a run accumulates — step count, histories, the perceptual
  ;; space, per-vector activation. Coverage is not that: it is a record of what
  ;; the corpus has been shown to do, and a reset does not un-show it.
  state)

;; ── Domain fail-safe vector (s_safe, GOV-R25; SURFACE_SPEC.md) ───────────────

(defun failsafe-configured-p (state)
  (> (hash-table-count (reality-state-failsafe-vector state)) 0))

(defun failsafe-max-cell (state)
  (let ((m 0))
    (maphash (lambda (cell _)
               (declare (ignore _))
               (when (> (1+ cell) m) (setf m (1+ cell))))
             (reality-state-failsafe-vector state))
    m))

(defun failsafe-reset-active (state)
  (setf (reality-state-failsafe-active-p state) nil
        (reality-state-failsafe-reason state) nil
        (reality-state-failsafe-activated-at-step state) nil))

(defun failsafe-json (state)
  (let ((vec-obj (make-hash-table :test #'equal))
        (configured (failsafe-configured-p state))
        (active (reality-state-failsafe-active-p state)))
    (maphash (lambda (cell val)
               (setf (gethash (format nil "~d" cell) vec-obj) val))
             (reality-state-failsafe-vector state))
    (obj "configured" (json-bool configured)
         "active" (json-bool active)
         "reason" (if (and active (reality-state-failsafe-reason state))
                      (reality-state-failsafe-reason state)
                      +json-null+)
         "triggerCells" (vectorize (reality-state-failsafe-trigger-cells state))
         "failSafeVector" vec-obj
         "activatedAtStep" (if (and active (reality-state-failsafe-activated-at-step state))
                               (reality-state-failsafe-activated-at-step state)
                               +json-null+)
         "engineFailSafeVectorAsserted" (json-bool (and active configured)))))

(defun parse-nonneg-cell-key (k)
  (when (and (stringp k)
             (> (length k) 0)
             (every #'digit-char-p k))
    (handler-case
        (let ((n (parse-integer k)))
          (when (>= n 0) n))
      (error () nil))))

(defun set-failsafe-in-state (state body)
  (unless (jobject-p body)
    (return-from set-failsafe-in-state (values 400 (obj "error" "JSON object required"))))
  (let ((raw-vec (jget body "failSafeVector" :missing)))
    (unless (and (not (eq raw-vec :missing)) (jobject-p raw-vec))
      (return-from set-failsafe-in-state (values 400 (obj "error" "failSafeVector object is required"))))
    (let ((parsed-vec (make-hash-table :test #'eql))
          (trigger-set (make-hash-table :test #'eql)))
      (maphash
       (lambda (k v)
         (let ((cell (parse-nonneg-cell-key k)))
           (unless cell
             (return-from set-failsafe-in-state
               (values 400 (obj "error" (format nil "invalid cell index ~a" k)))))
           (unless (and (numberp v) (not (complexp v)))
             (return-from set-failsafe-in-state
               (values 400 (obj "error" (format nil "failSafeVector[~a] must be a finite number" k)))))
           (let ((dv (coerce v 'double-float)))
             (when (or (sb-ext:float-nan-p dv) (sb-ext:float-infinity-p dv))
               (return-from set-failsafe-in-state
                 (values 400 (obj "error" (format nil "failSafeVector[~a] must be a finite number" k)))))
             (setf (gethash cell parsed-vec) dv))))
       raw-vec)
      (let ((raw-triggers (jget body "triggerCells" :missing)))
        (unless (or (eq raw-triggers :missing) (null raw-triggers) (eq raw-triggers +json-null+))
          (unless (jarray-p raw-triggers)
            (return-from set-failsafe-in-state
              (values 400 (obj "error" "triggerCells must be an array of non-negative integers"))))
          (dolist (item (jarray-list raw-triggers))
            (unless (and (integerp item) (>= item 0))
              (return-from set-failsafe-in-state
                (values 400 (obj "error" "triggerCells entries must be non-negative integers"))))
            (setf (gethash item trigger-set) t))))
      (let ((triggers nil))
        (maphash (lambda (c _) (declare (ignore _)) (push c triggers)) trigger-set)
        (setf triggers (sort triggers #'<))
        (setf (reality-state-failsafe-vector state) parsed-vec
              (reality-state-failsafe-trigger-cells state) triggers)
        (if (not (failsafe-configured-p state))
            (failsafe-reset-active state)
            (let ((need (failsafe-max-cell state)))
              (when (> need (length (reality-state-perceptual-space state)))
                (ensure-space-length state need))))
        (values 200 (failsafe-json state))))))

(defun activate-failsafe-in-state (state body)
  (unless (failsafe-configured-p state)
    (return-from activate-failsafe-in-state
      (values 409 (obj "error" "failSafeVector is not configured"))))
  (let* ((raw-reason (and (jobject-p body) (jstring body "reason" nil)))
         (reason (if (and raw-reason (> (length raw-reason) 0)) raw-reason "manual"))
         (need (failsafe-max-cell state)))
    (setf (reality-state-failsafe-active-p state) t
          (reality-state-failsafe-reason state) reason
          (reality-state-failsafe-activated-at-step state) (reality-state-step-count state))
    (when (> need (length (reality-state-perceptual-space state)))
      (ensure-space-length state need))
    (maphash (lambda (cell val)
               (setf (reality-state-perceptual-space state)
                     (merge-region (reality-state-perceptual-space state)
                                   (make-region :offset cell :length 1)
                                   (list val))))
             (reality-state-failsafe-vector state))
    (values 200 (failsafe-json state))))

(defun apply-failsafe-on-commit (state step-number cells)
  (if (not (failsafe-configured-p state))
      cells
      (let ((osre-map (make-hash-table :test #'eql)))
        (dolist (c cells)
          (setf (gethash (jnumber c "index" 0) osre-map) (jnumber c "value" 0d0)))
        (when (and (not (reality-state-failsafe-active-p state))
                   (reality-state-failsafe-trigger-cells state))
          (dolist (tc (reality-state-failsafe-trigger-cells state))
            (when (> (gethash tc osre-map 0d0) 0d0)
              (setf (reality-state-failsafe-active-p state) t
                    (reality-state-failsafe-reason state) (format nil "trigger-cell:~d" tc)
                    (reality-state-failsafe-activated-at-step state) step-number)
              (return))))
        (if (not (reality-state-failsafe-active-p state))
            cells
            (let ((need (failsafe-max-cell state))
                  (keys nil)
                  (out nil))
              (when (> need (length (reality-state-perceptual-space state)))
                (ensure-space-length state need))
              (maphash (lambda (c _) (declare (ignore _)) (push c keys))
                       (reality-state-failsafe-vector state))
              (setf keys (sort keys #'<))
              (dolist (cell keys)
                (let ((val (gethash cell (reality-state-failsafe-vector state))))
                  (setf (reality-state-perceptual-space state)
                        (merge-region (reality-state-perceptual-space state)
                                      (make-region :offset cell :length 1)
                                      (list val)))
                  (if (zerop val)
                      (remhash cell osre-map)
                      (setf (gethash cell osre-map) val))))
              (maphash (lambda (cell val)
                         (unless (zerop val)
                           (push (obj "index" cell "value" val) out)))
                       osre-map)
              out)))))

;; ── CES coverage helpers ────────────────────────────────────────────────────
;; Mirror AI's CesCoverageRegistry / CPP's CesCoverageRegistry: every step
;; bumps a small set of tab-joined hash counters that the /api/metrics route
;; later renders as Prometheus text.

(defun coverage-bump (table key)
  (setf (gethash key table) (1+ (or (gethash key table) 0))))

(defun coverage-key (&rest parts)
  ;; Tab-joined identifier — mirrors the AI/CPP CesCoverageRegistry which
  ;; uses tab-joined hash keys to avoid nested-map allocation on the hot
  ;; path.  `~c` consumes a character, hence `code-char 9` rather than a
  ;; literal string containing a tab.
  (with-output-to-string (out)
    (loop for p in parts
          for first = t then nil
          do (unless first (write-char (code-char 9) out))
             (princ p out))))

(defun record-machine-coverage (state machine transition-json)
  "Walk one machine's transition result and bump the per-vector / per-sequence
counters.  Called once per machine per step from process-perceptual-input."
  (let ((mid (machine-id machine))
        (mname (machine-name machine)))
    (coverage-bump (reality-state-cov-steps state) (coverage-key mid mname))
    (let ((seq-results (jget transition-json "sequenceResults")))
      (when (jobject-p seq-results)
        (dolist (sid (object-keys-sorted seq-results))
          (let ((sr (jget seq-results sid)))
            (let ((matched (jget sr "matchedEvents")))
              (when (jarray-p matched)
                (dolist (vid (jarray-list matched))
                  (when (stringp vid)
                    (coverage-bump (reality-state-cov-matched state)
                                   (coverage-key mid mname sid vid))))))
            (let ((activated (jget sr "activatedEvents")))
              (when (jarray-p activated)
                (dolist (vid (jarray-list activated))
                  (when (stringp vid)
                    (coverage-bump (reality-state-cov-activated state)
                                   (coverage-key mid mname sid vid))))))
            (let ((asserted (jget sr "assertedOutputs")))
              (when (and (jarray-p asserted) (> (length (jarray-list asserted)) 0))
                (setf (gethash (coverage-key mid mname sid)
                               (reality-state-cov-outputs state))
                      (+ (or (gethash (coverage-key mid mname sid)
                                      (reality-state-cov-outputs state)) 0)
                         (length (jarray-list asserted))))))))))))

(defparameter +semantic-audit-capacity+ 1000)

(defun record-semantic-audit (state machine transition-json)
  "Append one re:SequenceObservation per matched step of every sequence in
TRANSITION-JSON.  Determination fields come from the first asserted output;
IRIs are attached at read time by the /api/audit/semantics route."
  (let ((mid (machine-id machine))
        (mname (machine-name machine))
        (seq-results (jget transition-json "sequenceResults"))
        (new nil))
    (when (jobject-p seq-results)
      (dolist (sid (object-keys-sorted seq-results))
        (let* ((sr (jget seq-results sid))
               (matched (jget sr "matchedEvents"))
               (asserted (jget sr "assertedOutputs"))
               (outputs (and (jarray-p asserted) (jarray-list asserted)))
               (first-output (car outputs))
               (completed (and first-output t))
               (out-meta (and first-output (jget first-output "metadata"))))
          (when (jarray-p matched)
            (dolist (vid (jarray-list matched))
              (when (stringp vid)
                (push (obj "at" (now-ms)
                           "machineId" mid
                           "machineName" mname
                           "sequenceId" sid
                           "stepId" vid
                           "completed" (json-bool completed)
                           "determinationId" (if first-output
                                                 (jstring first-output "id" +json-null+)
                                                 +json-null+)
                           "actionCode" (if (jobject-p out-meta)
                                            (jstring out-meta "action" +json-null+)
                                            +json-null+)
                           "ragStatus" (if (jobject-p out-meta)
                                           (jstring out-meta "ragStatusCode" +json-null+)
                                           +json-null+))
                      new)))))))
    (when new
      (let ((combined (append (reality-state-semantic-audit state) (nreverse new))))
        (setf (reality-state-semantic-audit state)
              (if (> (length combined) +semantic-audit-capacity+)
                  (last combined +semantic-audit-capacity+)
                  combined))))))

(defun record-merge-coverage (state operation)
  "Bump paging-decision and deprecated-fire counters from one merge-batch
entry.  Called for each operation in the sorted merge batch.

The two counters move differently now that an operation covers a whole machine.
The paging decision is recorded ONCE per operation, with the joined governance:
its totals drop from per-firing to per-machine-per-step, which is expected and
not a regression — dashboards reading it will step down. The deprecated-fire
counter is bumped once per deprecated CONTRIBUTOR, which keeps it counting
firings exactly as it did before the fold moved."
  (let ((gov (jget operation "governance"))
        (mid (jstring operation "machineId" ""))
        (mname (jstring operation "machineName" "")))
    (when (jobject-p gov)
      (coverage-bump (reality-state-cov-paging state)
                     (coverage-key (jstring gov "ownerTeam" "unrouted")
                                   (jstring gov "processStatus" "unknown")
                                   (jstring gov "ragStatusCode" "unknown")
                                   mid)))
    (dolist (fire (jarray-list (jget operation "%deprecatedFires")))
      (coverage-bump (reality-state-cov-deprecated state)
                     (coverage-key mid mname
                                   (jstring fire "sequenceId" "")
                                   (jstring fire "replacedBy" ""))))))

;; ── Prometheus text exposition ──────────────────────────────────────────────
;; Render the coverage counters in the standard Prometheus text-format so the
;; same scrape config covers AI + CPP + LSP.  Every metric line is stamped
;; with runtime="lsp"; metric names + labels match AI's
;; CesCoverageRegistry.toPrometheusText byte-for-byte.

(defun prom-escape-label (value)
  (with-output-to-string (out)
    (loop for c across (or value "") do
      (cond ((char= c #\\) (write-string "\\\\" out))
            ((char= c #\") (write-string "\\\"" out))
            ((char= c #\Newline) (write-string "\\n" out))
            (t (write-char c out))))))

(defun prom-labels (pairs)
  "Render a label set as {k=\"v\",...}.  Empty set returns empty string."
  (if (null pairs)
      ""
      (with-output-to-string (out)
        (write-char #\{ out)
        (loop for (k . v) in pairs
              for first = t then nil
              do (unless first (write-char #\, out))
                 (write-string k out)
                 (write-string "=\"" out)
                 (write-string (prom-escape-label v) out)
                 (write-char #\" out))
        (write-char #\} out))))

(defun split-coverage-key (key)
  (let (parts (current (make-string-output-stream)))
    (loop for c across key do
      (if (char= c (code-char 9))
          (progn (push (get-output-stream-string current) parts)
                 (setf current (make-string-output-stream)))
          (write-char c current)))
    (push (get-output-stream-string current) parts)
    (nreverse parts)))

(defun prom-metric-totals (state)
  "Compute machine/sequence/vector totals for the gauges."
  (let ((machines (hash-table-count (reality-state-machines state)))
        (sequences 0) (vectors 0))
    (maphash (lambda (_ m)
               (declare (ignore _))
               (dolist (seq (machine-sequence-list m))
                 (incf sequences)
                 (incf vectors (hash-table-count (sequence-vectors seq)))))
             (reality-state-machines state))
    (values machines sequences vectors)))

(defun prom-per-machine-unfired (state)
  "For each machine: (machineId, machineName, sequenceCount, vectorCount,
unfiredSequences, unfiredVectors).  Mirrors AI snapshot.perMachine."
  (let ((rows nil))
    (maphash
     (lambda (_ m)
       (declare (ignore _))
       (let ((mid (machine-id m)) (mname (machine-name m))
             (seq-total 0) (seq-fired 0) (vec-total 0) (vec-fired 0))
         (dolist (seq (machine-sequence-list m))
           (incf seq-total)
           (let ((seq-key (coverage-key mid mname (sequence-id seq))))
             (when (gethash seq-key (reality-state-cov-outputs state))
               (incf seq-fired)))
           (maphash
            (lambda (_ v)
              (declare (ignore _))
              (incf vec-total)
              (let ((vk (coverage-key mid mname (sequence-id seq) (reality-event-id v))))
                (when (or (gethash vk (reality-state-cov-matched state))
                          (gethash vk (reality-state-cov-activated state)))
                  (incf vec-fired))))
            (sequence-vectors seq)))
         (push (list mid mname seq-total vec-total
                     (- seq-total seq-fired) (- vec-total vec-fired)) rows)))
     (reality-state-machines state))
    (nreverse rows)))

(defun prometheus-text-of (state &optional (runtime-tag "lsp"))
  "Render the CES coverage telemetry as Prometheus text-format exposition.
Every metric line — including the global gauges — is stamped with
runtime=runtime-tag so a single scrape target identifies the source runtime."
  (let ((base `(("runtime" . ,runtime-tag))))
    (multiple-value-bind (machines sequences vectors) (prom-metric-totals state)
      (with-output-to-string (out)
        (flet ((emit-help (name help type)
                 (format out "# HELP ~a ~a~%# TYPE ~a ~a~%" name help name type))
               (emit (name labels value)
                 (format out "~a~a ~a~%" name (prom-labels labels) value)))
          (emit-help "ces_machines_total"  "Number of machines loaded into the reality engine." "gauge")
          (emit "ces_machines_total" base machines)
          (emit-help "ces_sequences_total" "Number of sequences across all registered machines." "gauge")
          (emit "ces_sequences_total" base sequences)
          (emit-help "ces_vectors_total"   "Number of event vectors across all registered machines." "gauge")
          (emit "ces_vectors_total" base vectors)

          (emit-help "ces_vector_matched_total"
                     "Number of times a vector matched its input during a transition phase." "counter")
          (maphash (lambda (k count)
                     (let ((parts (split-coverage-key k)))
                       (when (= (length parts) 4)
                         (emit "ces_vector_matched_total"
                               (append base
                                       `(("machine" . ,(nth 1 parts))
                                         ("machine_id" . ,(nth 0 parts))
                                         ("sequence" . ,(nth 2 parts))
                                         ("vector" . ,(nth 3 parts))))
                               count))))
                   (reality-state-cov-matched state))

          (emit-help "ces_vector_activated_total"
                     "Number of times a vector was activated as a successor in a transition." "counter")
          (maphash (lambda (k count)
                     (let ((parts (split-coverage-key k)))
                       (when (= (length parts) 4)
                         (emit "ces_vector_activated_total"
                               (append base
                                       `(("machine" . ,(nth 1 parts))
                                         ("machine_id" . ,(nth 0 parts))
                                         ("sequence" . ,(nth 2 parts))
                                         ("vector" . ,(nth 3 parts))))
                               count))))
                   (reality-state-cov-activated state))

          (emit-help "ces_sequence_outputs_total"
                     "Number of asserted outputs emitted by a sequence." "counter")
          (maphash (lambda (k count)
                     (let ((parts (split-coverage-key k)))
                       (when (= (length parts) 3)
                         (emit "ces_sequence_outputs_total"
                               (append base
                                       `(("machine" . ,(nth 1 parts))
                                         ("machine_id" . ,(nth 0 parts))
                                         ("sequence" . ,(nth 2 parts))))
                               count))))
                   (reality-state-cov-outputs state))

          (emit-help "ces_machine_steps_total"
                     "Number of process_input calls observed for this machine." "counter")
          (maphash (lambda (k count)
                     (let ((parts (split-coverage-key k)))
                       (when (= (length parts) 2)
                         (emit "ces_machine_steps_total"
                               (append base
                                       `(("machine" . ,(nth 1 parts))
                                         ("machine_id" . ,(nth 0 parts))))
                               count))))
                   (reality-state-cov-steps state))

          ;; `machine` (name) label is derived from machine_id so the
          ;; dashboard `machine=~"$machine"` filter resolves; the event
          ;; hash keys carry only machine_id because owner_team /
          ;; process_status are the partitioning axes.
          (emit-help "ces_paging_decisions_total"
                     "Number of governance-resolved paging decisions issued by the engine." "counter")
          (maphash (lambda (k count)
                     (let ((parts (split-coverage-key k)))
                       (when (= (length parts) 4)
                         (let* ((mid (nth 3 parts))
                                (m (gethash mid (reality-state-machines state)))
                                (mname (if m (machine-name m) "")))
                           (emit "ces_paging_decisions_total"
                                 (append base
                                         `(("owner_team" . ,(nth 0 parts))
                                           ("process_status" . ,(nth 1 parts))
                                           ("rag_status_code" . ,(nth 2 parts))
                                           ("machine_id" . ,mid)
                                           ("machine" . ,mname)))
                                 count)))))
                   (reality-state-cov-paging state))

          (emit-help "ces_deprecated_fires_total"
                     "Number of times a deprecated sequence emitted output." "counter")
          (maphash (lambda (k count)
                     (let ((parts (split-coverage-key k)))
                       (when (= (length parts) 4)
                         (emit "ces_deprecated_fires_total"
                               (append base
                                       `(("machine" . ,(nth 1 parts))
                                         ("machine_id" . ,(nth 0 parts))
                                         ("sequence" . ,(nth 2 parts))
                                         ("replaced_by" . ,(nth 3 parts))))
                               count))))
                   (reality-state-cov-deprecated state))

          ;; One corpus walk per scrape.  The five families below each select a
          ;; different column out of the *same* rows, so this used to call
          ;; prom-per-machine-unfired five times — five maphashes over every
          ;; machine, sequence and vector, and ~3,500 freshly consed
          ;; coverage-key strings per walk.  Bind it once and reuse.
          ;;
          ;; The per-machine label set is identical across all five families
          ;; too, so it is built once here rather than re-appended per family.
          ;; Emission order and label order are unchanged, which matters: this
          ;; payload is byte-compared against the C++ and Scala runtimes
          ;; (RealityEngine_Machines/docs/PE_METRICS_CONTRACT.md), so only the
          ;; traversal count may change, never the text.
          (let* ((unfired-rows (prom-per-machine-unfired state))
                 (unfired-labels (mapcar (lambda (row)
                                           (append base `(("machine" . ,(nth 1 row))
                                                          ("machine_id" . ,(nth 0 row)))))
                                         unfired-rows)))
            (emit-help "ces_unfired_sequences"
                       "Number of sequences in this machine that have never emitted output." "gauge")
            (loop for row in unfired-rows for labels in unfired-labels
                  do (emit "ces_unfired_sequences" labels (nth 4 row)))

            (emit-help "ces_unfired_vectors"
                       "Number of vectors in this machine that have never matched or activated." "gauge")
            (loop for row in unfired-rows for labels in unfired-labels
                  do (emit "ces_unfired_vectors" labels (nth 5 row)))

            (emit-help "ces_machine_sequence_count"
                       "Total sequences declared by this machine." "gauge")
            (loop for row in unfired-rows for labels in unfired-labels
                  do (emit "ces_machine_sequence_count" labels (nth 2 row)))

            (emit-help "ces_machine_vector_count"
                       "Total vectors declared by this machine." "gauge")
            (loop for row in unfired-rows for labels in unfired-labels
                  do (emit "ces_machine_vector_count" labels (nth 3 row)))

            ;; Zero-baseline counter series so dashboards plot rate() /
            ;; by(machine) before any events fire.  Event-keyed series
            ;; above carry sequence / vector sub-labels (distinct Prom
            ;; label sets) so they coexist with these baselines;
            ;; ces_machine_steps_total shares its baseline label shape,
            ;; so we skip machines already seen in cov-steps.
            (let ((seen-steps (make-hash-table :test #'equal)))
              (maphash (lambda (k v)
                         (declare (ignore v))
                         (let ((parts (split-coverage-key k)))
                           (when (= (length parts) 2)
                             (setf (gethash (nth 0 parts) seen-steps) t))))
                       (reality-state-cov-steps state))
              (loop for row in unfired-rows for labels in unfired-labels
                    do (emit "ces_vector_matched_total"   labels 0)
                       (emit "ces_vector_activated_total" labels 0)
                       (emit "ces_sequence_outputs_total" labels 0)
                       (emit "ces_deprecated_fires_total" labels 0)
                       (unless (gethash (nth 0 row) seen-steps)
                         (emit "ces_machine_steps_total"  labels 0)))))

          (let ((uptime-ms (- (now-ms) (reality-state-started-at state))))
            (emit-help "ces_registry_uptime_seconds"
                       "Seconds since the coverage registry was instantiated." "gauge")
            (emit "ces_registry_uptime_seconds" base
                  (format nil "~,3f" (/ uptime-ms 1000.0))))

          ;; Step phase timing (SURFACE_SPEC.md, "phaseDetail"): the five
          ;; universal phases, absent while the gate is off; the gauge always.
          (when (reality-state-phase-detail-p state)
            (emit-help "re_step_phase_seconds_total"
                       "Wall-clock seconds per step phase, summed over measured steps." "counter")
            (loop for name in '("step.isre_capture" "step.compose" "step.resolve" "step.commit" "step.publish")
                  for k from 0
                  do (emit "re_step_phase_seconds_total" (append base (list (cons "phase" name)))
                           (format nil "~,9f" (aref (reality-state-step-phase-seconds state) k))))
            (emit-help "re_step_phase_detail_steps_total"
                       "Steps the universal step phases were measured over." "counter")
            (emit "re_step_phase_detail_steps_total" base (reality-state-step-detail-steps state)))
          (emit-help "re_step_phase_detail" "Whether step phase timing (phaseDetail) is on." "gauge")
          (emit "re_step_phase_detail" base (if (reality-state-phase-detail-p state) 1 0))

          ;; re_runtime_* gauges — same shape as AI/CPP for cross-runtime
          ;; vector-space + mapping monitoring.
          (emit-help "re_runtime_dimension"
                     "Current dimension of the shared perceptual space." "gauge")
          (emit "re_runtime_dimension" base (reality-state-dimension state))
          (emit-help "re_runtime_required_dimension"
                     "Max(offset+length) across all registered machine mappings." "gauge")
          (emit "re_runtime_required_dimension" base (required-dimension state))
          (emit-help "re_runtime_mapping_version"
                     "Monotonic version bumped on every put-machine/remove-machine." "gauge")
          (emit "re_runtime_mapping_version" base (reality-state-mapping-version state)))))))

(defun assemble-input-vector (state body)
  ;; Each branch must test key *presence*, not `jarray-p' of a possibly-absent
  ;; value — see `jarray-present-p'.  With plain `jarray-p' the "vector" branch
  ;; matched every request and the sparse/domain forms were unreachable.
  (cond
    ((jarray-present-p body "vector")
     (numbers-from-json (jget body "vector")))
    ((jarray-present-p body "sparseVector")
     (let ((length (reality-state-dimension state)))
       (dolist (entry (jarray-list (jget body "sparseVector")))
         (setf length (max length (1+ (truncate (jnumber entry "index" 0))))))
       (let ((values (make-list length :initial-element 0.0d0)))
         (dolist (entry (jarray-list (jget body "sparseVector")))
           (setf (nth (truncate (jnumber entry "index" 0)) values)
                 (or (jnumber entry "value" 0.0d0) 0.0d0)))
         values)))
    ((jarray-present-p body "domainVectors")
     (let ((length (reality-state-dimension state)))
       (dolist (entry (jarray-list (jget body "domainVectors")))
         (let ((offset (truncate (jnumber entry "offset" 0)))
               (values (numbers-from-json (jget entry "values"))))
           (setf length (max length (+ offset (length values))))))
       (let ((out (make-list length :initial-element 0.0d0)))
         (dolist (entry (jarray-list (jget body "domainVectors")))
           (loop for value in (numbers-from-json (jget entry "values"))
                 for i from (truncate (jnumber entry "offset" 0))
                 do (setf (nth i out) value)))
         out)))
    (t nil)))

(defun sequence-by-id (machine sequence-id)
  (gethash sequence-id (machine-sequences machine)))

(defun parse-comma-values (value)
  (remove nil
          (mapcar (lambda (part)
                    (handler-case
                        (let ((parsed (read-from-string part)))
                          (when (numberp parsed) parsed))
                      (error () nil)))
                  (split-string (or value "") #\,))))

(defun compact-query-p (query)
  (let ((value (and (hash-table-p* query) (gethash "compact" query))))
    (and value (member value '("true" "1") :test #'string=))))

(defparameter +cell-packing-base64-alphabet+
  "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")

(defun allowed-bits-per-element-p (bits)
  (member bits '(1 2 4 8)))

(defun cell-integer (value bits index)
  (let ((max-value (1- (ash 1 bits))))
    (unless (and (realp value)
                 (<= 0 value)
                 (<= value max-value)
                 (= value (truncate value)))
      (error "cell[~a]=~a does not fit in ~a-bit cell (range 0..~a)"
             index value bits max-value))
    (truncate value)))

(defun validate-cell-range (values bits)
  (unless (allowed-bits-per-element-p bits)
    (error "bitsPerElement must be one of 1, 2, 4, 8"))
  (loop for value in values
        for index from 0
        collect (cell-integer value bits index)))

(defun pack-cells (values bits)
  (let* ((cells (validate-cell-range values bits))
         (bytes (make-array (ceiling (* (length cells) bits) 8)
                            :element-type '(unsigned-byte 8)
                            :initial-element 0)))
    (if (= bits 8)
        (loop for cell in cells
              for index from 0
              do (setf (aref bytes index) cell))
        (let ((mask (1- (ash 1 bits))))
          (loop for cell in cells
                for index from 0
                for bit-index = (* index bits)
                for byte-index = (floor bit-index 8)
                for shift = (- 8 bits (mod bit-index 8))
                do (setf (aref bytes byte-index)
                         (logior (aref bytes byte-index)
                                 (ash (logand cell mask) shift))))))
    bytes))

(defun unpack-cells (bytes length bits)
  (unless (allowed-bits-per-element-p bits)
    (error "bitsPerElement must be one of 1, 2, 4, 8"))
  (let ((required (ceiling (* length bits) 8)))
    (when (< (length bytes) required)
      (error "bytes too small for packed cell payload")))
  (if (= bits 8)
      (loop for index below length collect (aref bytes index))
      (let ((mask (1- (ash 1 bits))))
        (loop for index below length
              for bit-index = (* index bits)
              for byte-index = (floor bit-index 8)
              for shift = (- 8 bits (mod bit-index 8))
              collect (logand (ash (aref bytes byte-index) (- shift)) mask)))))

(defun encode-packed-base64 (values bits)
  (let ((bytes (pack-cells values bits)))
    (with-output-to-string (stream)
      (loop for index from 0 below (length bytes) by 3
            for b0 = (aref bytes index)
            for b1-present = (< (1+ index) (length bytes))
            for b2-present = (< (+ index 2) (length bytes))
            for b1 = (if b1-present (aref bytes (1+ index)) 0)
            for b2 = (if b2-present (aref bytes (+ index 2)) 0)
            for triple = (logior (ash b0 16) (ash b1 8) b2)
            do (progn
                 (write-char (char +cell-packing-base64-alphabet+
                                   (ldb (byte 6 18) triple))
                             stream)
                 (write-char (char +cell-packing-base64-alphabet+
                                   (ldb (byte 6 12) triple))
                             stream)
                 (write-char (if b1-present
                                 (char +cell-packing-base64-alphabet+
                                       (ldb (byte 6 6) triple))
                                 #\=)
                             stream)
                 (write-char (if b2-present
                                 (char +cell-packing-base64-alphabet+
                                       (ldb (byte 6 0) triple))
                                 #\=)
                             stream))))))

(defun storage-footprint (length bits)
  (unless (allowed-bits-per-element-p bits)
    (error "bitsPerElement must be one of 1, 2, 4, 8"))
  (let* ((float64-bytes (* length 8))
         (packed-bytes (ceiling (* length bits) 8))
         (shrink-factor (if (zerop packed-bytes) 0.0d0 (/ float64-bytes packed-bytes))))
    (obj "float64Bytes" float64-bytes
         "packedBytes" packed-bytes
         "shrinkFactor" shrink-factor)))

(defun machine-bits-per-element (machine)
  (let ((bits (and (machine-mapping machine)
                   (mapping-bits-per-element (machine-mapping machine)))))
    (if (allowed-bits-per-element-p bits) bits 8)))

(defun values-packed-json (values bits)
  (let ((out (obj "bitsPerElement" bits
                  "length" (length values))))
    (handler-case
        (setf (jget out "base64") (encode-packed-base64 values bits))
      (error (e)
        (setf (jget out "error") (princ-to-string e))))
    out))

(defun add-packed-merge-values (state merge-batch)
  ;; A hold entry carries -1, which no packing encodes (1.6.3).
  (dolist (operation (remove-if (lambda (op) (eq (jget op "hold") t)) merge-batch))
    (let* ((machine (gethash (jstring operation "machineId" "")
                             (reality-state-machines state)))
           (bits (if machine (machine-bits-per-element machine) 8))
           (values (numbers-from-json (jget operation "values"))))
      (setf (jget operation "valuesPacked") (values-packed-json values bits))))
  merge-batch)

(defun storage-footprint-json (state)
  (let ((per-machine nil)
        (width-histogram (obj "1" 0 "2" 0 "4" 0 "8" 0))
        (total-cells 0)
        (total-float64-bytes 0)
        (total-packed-bytes 0))
    (dolist (machine (object-values-sorted (reality-state-machines state)))
      (when (machine-mapping machine)
        (let* ((mapping (machine-mapping machine))
               (bits (machine-bits-per-element machine))
               (cells (+ (region-length (mapping-input mapping))
                         (region-length (mapping-output mapping))))
               (footprint (storage-footprint cells bits)))
          (incf total-cells cells)
          (incf total-float64-bytes (jnumber footprint "float64Bytes" 0))
          (incf total-packed-bytes (jnumber footprint "packedBytes" 0))
          (setf (jget width-histogram (write-to-string bits))
                (1+ (or (jnumber width-histogram (write-to-string bits) 0) 0)))
          (push (obj "machineId" (machine-id machine)
                     "machineName" (machine-name machine)
                     "bitsPerElement" bits
                     "inputCells" (region-length (mapping-input mapping))
                     "outputCells" (region-length (mapping-output mapping))
                     "float64Bytes" (jnumber footprint "float64Bytes" 0)
                     "packedBytes" (jnumber footprint "packedBytes" 0)
                     "shrinkFactor" (jnumber footprint "shrinkFactor" 0))
                per-machine))))
    (obj "machinesRegistered" (hash-table-count (reality-state-machines state))
         "totalCells" total-cells
         "totalFloat64Bytes" total-float64-bytes
         "totalPackedBytes" total-packed-bytes
         "cumulativeShrinkFactor" (if (zerop total-packed-bytes)
                                      0.0d0
                                      (/ total-float64-bytes total-packed-bytes))
         "widthHistogram" width-histogram
         "perMachine" (vectorize (nreverse per-machine)))))

(defun join-governance (machine pending-outputs)
  "The PagingDecision for a folded contribution: the join over its contributors'
severity ranks.

Governance is resolved per contributing sequence against THAT sequence's own
asserted values, exactly as it was when each asserted output was its own merge
operation. It is deliberately NOT resolved against the folded value: a
triggerConfig rule is written for one CES's output and need not match the fold,
and changing the matching semantics is not part of moving the fold. 135 of 1328
corpus machines have an `outputMatches` pattern that maps to more than one RAG
code, so the sequence filter is doing real work — matching on the folded values
alone would be genuinely ambiguous for them.

Selection is by highest `severity-rank`, ties broken by lexicographically
smallest sequence id. `severity-rank` is an ordered chain
(GREEN/absent 0 < AMBER 1 < RED 2 < life-safety 3), so the maximum over it is
the same lattice join the fold vocabulary already defines — deterministic,
symmetric (a maximum over a set does not depend on enumeration order), closed
(it returns a contributor's rank rather than inventing one) and
safety-preserving: a RED-governed firing cannot be hidden by a GREEN one that
folded alongside it. That last property is what SEVERITY arbitration exists to
guarantee, so taking the join preserves its intent rather than approximating it.

The winner's decision travels WHOLE. Composing one from the ragStatusCode of one
rule and the ownerTeam of another would describe no rule that exists, and would
page a team for a status it never declared.

Note the fold and this join can disagree by construction — `meet` can select a
value from a low-severity contributor while a high-severity one also fired. That
is intended: the value is the machine's, the severity is the evidence's."
  (let ((best nil)
        (best-rank -1)
        (best-sequence-id nil))
    (dolist (po pending-outputs)
      (let ((decision (resolve-governance machine
                                          (pending-output-sequence-id po)
                                          (pending-output-values po))))
        (when decision
          (let ((rank (severity-rank (jstring decision "ragStatusCode" nil)))
                (sequence-id (pending-output-sequence-id po)))
            (when (or (> rank best-rank)
                      (and (= rank best-rank)
                           (string< sequence-id best-sequence-id)))
              ;; The winning decision takes the action of the output that won
              ;; with it, not of whichever was examined last. The decision
              ;; travels WHOLE, and an action from another contributor would
              ;; describe a determination that never happened.
              (setf (jget decision "actionCode")
                    (or (pending-output-action-code po) +json-null+))
              (setf best decision
                    best-rank rank
                    best-sequence-id sequence-id))))))
    best))

(defun deprecated-contributor-fires (machine pending-outputs)
  "One entry per contributing output whose sequence is deprecated.

Per contributing OUTPUT rather than per distinct sequence: a sequence that
asserted twice in a step bumped `ces_deprecated_fires_total` twice before the
fold moved, and the counter is a count of firings. Collapsing it to the
sequence set would quietly halve it for those machines."
  (let ((fires nil))
    (dolist (po pending-outputs)
      (let ((sequence (sequence-by-id machine (pending-output-sequence-id po))))
        (when (and sequence (sequence-deprecated-at sequence))
          (push (obj "sequenceId" (sequence-id sequence)
                     "replacedBy" (or (sequence-replaced-by sequence) ""))
                fires))))
    (nreverse fires)))

(defun machine-contribution-record (machine pending-outputs)
  "What MACHINE's completed Reality Events amount to, before any fold.

Deliberately separate from the merge operation, because the two answer different
questions and one of them can be absent while the other is not. This record says
WHICH CESs completed; the merge operation says WHAT VALUE the machine presents
because of them. A fold refusal withdraws the value without retracting the
firings, so the event bus is driven from this record and arbitration from the
operation.

Without the split the two contract clauses cannot both hold: a refusing machine
emits no operation, so a bus reading the batch would silently stop delivering
every subscription that machine feeds — and those subscriptions write into the
perceptual space, so meta machines downstream of a refusing producer would go
quiet with nothing in the response to show it."
  (obj "machineId" (machine-id machine)
       ;; Corpus-declared and globally unique, and the reason it is here: the
       ;; batch is ordered by it. `machineId` is minted per runtime for any
       ;; machine the corpus does not declare an id for, so sorting on that gave
       ;; three runtimes three orders over identical content
       ;; (RealityEngine_CI#374).
       "machineName" (or (machine-name machine) "")
       "sequenceIds"
       (vectorize (sort (remove-duplicates (mapcar #'pending-output-sequence-id pending-outputs)
                                           :test #'string= :from-end t)
                        #'string<))
       ;; Order-preserved union: first occurrence wins, in the contributor order
       ;; PROCESS-MACHINE-INPUT enumerated. The provenance chain is the evidence
       ;; trail, and reordering it would make the same step render differently
       ;; for no reason.
       "provenance"
       (vectorize (remove-duplicates (loop for po in pending-outputs
                                           append (jarray-list (pending-output-provenance po)))
                                     :test #'equal :from-end t))))

(defun joined-ces-id (sequence-ids)
  "The arbitration key for a folded contribution: SEQUENCE-IDS joined with
commas, no spaces — \"aihr-hw-degradation,aihr-net-fault\".

This is an OPAQUE KEY, not a sequence identifier. Nothing may look a sequence up
by it, and nothing in this runtime does: both SEQUENCE-BY-ID call sites take a
`pending-output-sequence-id`, which is always one real id. Its readers are the
MEAN tie-order key and the `/api/arbitration` serialisation, both of which treat
it as an opaque string (FOLD_PLACEMENT.md A3).

SEQUENCE-IDS arrives sorted and deduplicated from MACHINE-CONTRIBUTION-RECORD,
so the join inherits both properties and is stable across runtimes. A one-element
set renders as the bare id, which is what keeps single-contributor machines
unchanged on the wire; an empty set renders as the empty string, which
ARBITRATION-CONTRIBUTION-JSON already reports as null.

Taking one member instead — the smallest, say — would render identically for the
overwhelming majority and silently discard the rest exactly where the evidence
matters most: a cell contested by a machine that reached its value from several
CESs. C++ joins, so a runtime that picked would disagree with it on precisely
those contributions."
  (format nil "~{~a~^,~}" sequence-ids))

(defun merge-operation-json (machine contribution pending-outputs values)
  "One merge operation: MACHINE's whole contribution to its output region.

The batch used to carry one entry per asserted output, so a machine with seven
completed Reality Events put seven values into the same cell and the per-cell
arbiter resolved contention that belonged to the machine. FallDetection made
that concrete — its seven sequences assert 0,1,2,3,4,4,0 on output index 0, and
the resolved value was 2.0 on C++/LSP and 0.0 on Scala, neither the maximum nor
the minimum, because only a subset fires on any step and the answer depended on
which subset plus each runtime's tie-break. Folding first leaves one determinate
value per cell, so no arbiter rule, tie-break or shard ordering can make the
runtimes differ on it (RealityEngine_CI#154, #158).

VALUES is the folded vector, computed once in PROCESS-MACHINE-INPUT and shared
with the PE-facing `mergedOutputVector`. `sequenceIds` replaces the scalar
`sequenceId`: the machine presents one output and the evidence for it is the set
of CESs that completed."
  (let* ((governance (join-governance machine pending-outputs))
         (fires (deprecated-contributor-fires machine pending-outputs))
         ;; Attached when ANY contributor is deprecated, reported from the
         ;; lexicographically smallest deprecated sequence so the choice is
         ;; deterministic rather than dependent on which one happened to fire
         ;; first.
         (deprecation
           (when fires
             (sequence-deprecation-json
              (sequence-by-id machine
                              (first (sort (mapcar (lambda (fire) (jstring fire "sequenceId" ""))
                                                   fires)
                                           #'string<))))))
         ;; The identity and evidence fields are taken from CONTRIBUTION rather
         ;; than recomputed, so the set the event bus fans out over and the set
         ;; the batch reports are the same set by construction.
         (out (obj "region" (region-json (mapping-output (machine-mapping machine)))
                   "machineId" (jstring contribution "machineId" "")
                   ;; Taken from CONTRIBUTION like the other identity fields, so
                   ;; the batch and the event-bus fan-out name the machine the
                   ;; same way. The batch is ordered by it (SURFACE_SPEC.md,
                   ;; "Merge batch") — machineId is minted per runtime and
                   ;; cannot order a batch the same way on each
                   ;; (RealityEngine_CI#374).
                   "machineName" (jstring contribution "machineName" "")
                   ;; The transformation the fold applied, so a PE folds without
                   ;; a copy of the machine catalog (SURFACE_SPEC "What each
                   ;; entry reports about its fold"; RealityEngine_CI#972).
                   "outputMergeTransformation" (output-merge-name (machine-output-merge-transformation machine))
                   "sequenceIds" (jget contribution "sequenceIds")
                   "values" (vectorize values)
                   "provenance" (jget contribution "provenance")
                   ;; Filled from the K-line tracker when the step is stamped
                   ;; (STAMP-STEP-CLOCK); empty with capture off.
                   "klines" (vectorize nil))))
    (when governance
      (setf (jget out "governance") governance))
    (when deprecation
      (setf (jget out "deprecation") deprecation))
    ;; Internal, stripped before the batch is serialised — same `%`-prefixed
    ;; idiom TRANSITION-SEQUENCE uses for `%outputs`. The deprecated-fire
    ;; counter is per firing and the reported `deprecation` block is one record,
    ;; so the counter cannot be driven from the wire shape.
    (setf (jget out "%deprecatedFires") fires)
    out))

;;; Latched and single-shot outputs (SURFACE_SPEC 1.6.3, RealityEngine_CI#1028
;;; part 2), the port of C++ apply_output_latches.

(defun machine-output-latched-p (machine sequence-id event-id)
  "Whether the output a final event presents is latched: the event's
latchedOutput, else its CES's, else the machine's, else single-shot."
  (flet ((by-id (list id)
           (find id (jarray-list list)
                 :key (lambda (o) (and (hash-table-p o) (jget o "id"))) :test #'equal)))
    (let* ((declared (machine-declared machine))
           (seq (and (hash-table-p declared) (by-id (jget declared "sequences") sequence-id)))
           (ev (and seq (by-id (jget seq "events") event-id))))
      (loop for o in (list ev seq declared)
            when (hash-table-p o)
              do (multiple-value-bind (v present) (gethash "latchedOutput" o)
                   (when present
                     (cond ((eq v t) (return t))
                           ((eq v +json-false+) (return nil)))))
            finally (return nil)))))

(defun note-latched (writes machine offset po)
  "Record in WRITES which cells of MACHINE's region at OFFSET the pending output
PO wrote, when the event that presented it is latched. The firing event is the
last of its provenance."
  (let* ((prov (pending-output-provenance po))
         (event-id (or (car (last (if (listp prov) prov (coerce prov 'list)))) "")))
    (when (machine-output-latched-p machine (pending-output-sequence-id po) event-id)
      (let* ((key (cons (machine-id machine) offset))
             (vals (coerce (pending-output-values po) 'list))
             (cells (gethash key writes)))
        (setf (gethash key writes)
              (loop for i from 0 below (max (length cells) (length vals))
                    collect (or (nth i cells)
                                (and (< i (length vals)) (/= (nth i vals) -1)))))))))

(defun apply-output-latches (state merge-batch writes)
  "Record this step's presentations, append the hold entries, and return
(values MERGE-BATCH DONT-CARE): DONT-CARE is the unlatched cells to commit -1
where no entry writes them."
  (let ((held (or (reality-state-held-outputs state)
                  (setf (reality-state-held-outputs state) (make-hash-table :test #'equal))))
        (presented (make-hash-table :test #'equal))
        (dont-care nil))
    (dolist (op merge-batch)
      (let* ((region (jget op "region"))
             (key (cons (jstring op "machineId" "") (round (jnumber region "offset" 0))))
             (vals (numbers-from-json (jget op "values")))
             (lw (gethash key writes)))
        (setf (gethash key presented) t
              (gethash key held)
              (list (jstring op "machineName" "") (jget op "outputMergeTransformation")
                    (round (jnumber region "length" 0)) vals
                    (loop for v in vals for i from 0
                          collect (and (/= v -1) (nth i lw) t))))))
    (dolist (key (sort (loop for k being the hash-keys of held collect k)
                       (lambda (a b) (or (string< (car a) (car b))
                                         (and (string= (car a) (car b)) (< (cdr a) (cdr b)))))))
      (cond
        ((not (gethash (car key) (reality-state-machines state))) (remhash key held))
        ((gethash key presented))
        (t
         (destructuring-bind (name transformation length vals latched) (gethash key held)
           (let ((new (loop for v in vals for l in latched collect (if l v -1.0d0))))
             (setf (gethash key held) (list name transformation length new latched))
             (if (some #'identity latched)
                 (push (obj "region" (obj "offset" (cdr key) "length" length)
                            "machineId" (car key)
                            "machineName" name
                            "outputMergeTransformation" transformation
                            "sequenceIds" (vectorize nil)
                            "values" (vectorize new)
                            "provenance" (vectorize nil)
                            "klines" (vectorize nil)
                            "hold" t)
                       merge-batch)
                 (loop for i from 0 below (length new)
                       do (push (+ (cdr key) i) dont-care))))))))
    (values merge-batch dont-care)))

;; A snapshot keeps the held output cells and a restore re-instantiates them
;; (SURFACE_SPEC "The snapshot body", `heldAfter`; RealityEngine_CI#1108).
(defun held-snapshot (state)
  "One (machine-name offset length latched) per region a resident machine has
presented into since the last reset; LATCHED is its latched cells as absolute
(cell value) pairs, ascending."
  (let ((held (reality-state-held-outputs state)) out)
    (when held
      (maphash (lambda (key entry)
                 (when (gethash (car key) (reality-state-machines state))
                   (destructuring-bind (name transformation length vals latched) entry
                     (declare (ignore transformation))
                     (push (list name (cdr key) length
                                 (loop for v in vals for l in latched for i from 0
                                       when l collect (list (+ (cdr key) i) v)))
                           out))))
               held))
    out))

(defun restore-held (state names held-json)
  "Install HELD-JSON (a snapshot's `heldAfter`) for the machines named in NAMES."
  (let ((by-name (make-hash-table :test #'equal))
        (held (or (reality-state-held-outputs state)
                  (setf (reality-state-held-outputs state) (make-hash-table :test #'equal)))))
    (maphash (lambda (_ m) (declare (ignore _)) (setf (gethash (machine-name m) by-name) m))
             (reality-state-machines state))
    (loop for e across (if (vectorp held-json) held-json #())
          for name = (jstring e "machine" "")
          for m = (and (member name names :test #'string=) (gethash name by-name))
          for region = (jget e "region")
          for offset = (and region (round (jnumber region "offset" 0)))
          for length = (and region (round (jnumber region "length" 0)))
          when (and m length (plusp length))
            do (let ((vals (make-list length :initial-element -1.0d0))
                     (latched (make-list length :initial-element nil)))
                 (loop for p across (or (jget e "latched") #())
                       for i = (- (round (aref p 0)) offset)
                       when (< -1 i length)
                         do (setf (nth i vals) (coerce (aref p 1) 'double-float)
                                  (nth i latched) t))
                 (setf (gethash (cons (machine-id m) offset) held)
                       (list name (output-merge-name (machine-output-merge-transformation m))
                             length vals latched))))))

(defun bus-merge-operation-json (machine bus pending-outputs)
  "The merge entry of MACHINE's CESs bound to BUS: their outputs folded under
`or` onto the bus's output region (SURFACE_SPEC \"Re-deployment\", #972)."
  (let* ((regions (and (machine-buses machine) (gethash bus (machine-buses machine))))
         (values (and regions pending-outputs
                      (fold-output-vectors (mapcar #'pending-output-values pending-outputs) "or"))))
    (when values
      (obj "region" (region-json (cdr regions))
           "machineId" (machine-id machine)
           "machineName" (or (machine-name machine) "")
           "outputMergeTransformation" "or"
           "sequenceIds" (vectorize (sort (remove-duplicates (mapcar #'pending-output-sequence-id pending-outputs)
                                                             :test #'string=)
                                          #'string<))
           "values" (vectorize values)
           "provenance" (vectorize (remove-duplicates
                                    (loop for po in pending-outputs
                                          append (let ((p (pending-output-provenance po)))
                                                   (if (listp p) (copy-list p) (coerce p 'list))))
                                    :test #'equal :from-end t))
           "klines" (vectorize nil)))))

(defun sorted-event-bus-writes (writes)
  (sort writes
        (lambda (left right)
          (let ((ls (jstring left "subscriberMachineId" ""))
                (rs (jstring right "subscriberMachineId" ""))
                (lb (or (jnumber left "bitOffset" 0) 0))
                (rb (or (jnumber right "bitOffset" 0) 0))
                (lm (jstring left "producerMachineId" ""))
                (rm (jstring right "producerMachineId" ""))
                (lq (jstring left "producerSequenceId" ""))
                (rq (jstring right "producerSequenceId" "")))
            (cond
              ((not (string= ls rs)) (string< ls rs))
              ((/= lb rb) (< lb rb))
              ((not (string= lm rm)) (string< lm rm))
              (t (string< lq rq)))))))

(defun apply-event-bus (state contributions)
  "Fan the step's CONTRIBUTIONS out to compose/meta subscriptions.

Subscriptions are keyed on (producer machine, producer sequence), so this is the
one consumer of per-sequence identity whose behaviour must be IDENTICAL after
the fold moved rather than merely analogous: it writes into the perceptual
space, and a meta machine that quietly stops firing is a corpus change, not a
reporting difference.

Driven from the contributor records, NOT from the merge batch. The bus asks
which CESs completed, and that is independent of whether the machine's fold
produced a presentable value: a machine whose declared transformation refuses
contributes no merge operation, and a bus reading the batch would then drop
every subscription that machine feeds. Withdrawing a value must not retract the
firings that produced it.

Each record carries the contributing SET, so the lookup iterates it and keys per
element. Every (producer machine, producer sequence) subscription that would
have fired before still fires; reading one arbitrarily chosen member would leave
meta machines observing a producer they never subscribed to. The dedup key
already included the sequence, so it needs no change — two asserted outputs from
one sequence collapsed to a single write before, and the set is deduplicated, so
they still do."
  (let ((writes nil)
        (seen (make-hash-table :test #'equal)))
    (dolist (operation contributions)
      (dolist (sequence-id (jarray-list (jget operation "sequenceIds")))
        (let* ((key (compose-key (jstring operation "machineId" "") sequence-id))
               (subscriptions (gethash key (reality-state-event-bus-subscriptions state))))
          (dolist (subscription subscriptions)
            (let* ((bit (truncate (or (jnumber subscription "bitOffset" 0) 0)))
                   (dedup (format nil "~a|~a|~a|~a"
                                  (jstring subscription "subscriberMachineId" "")
                                  bit
                                  (jstring operation "machineId" "")
                                  sequence-id)))
              (unless (gethash dedup seen)
                (setf (gethash dedup seen) t)
                (push (obj "producerMachineId" (jstring operation "machineId" "")
                           "producerSequenceId" sequence-id
                           "subscriberMachineId" (jstring subscription "subscriberMachineId" "")
                           "bitOffset" bit
                           "value" 1.0d0
                           "provenance" (jget operation "provenance"))
                      writes)
                (setf (gethash bit (reality-state-latched-event-bits state)) t)))))))
    (let ((sorted (sorted-event-bus-writes writes)))
      (dolist (write sorted)
        (let ((bit (truncate (or (jnumber write "bitOffset" 0) 0))))
          (ensure-space-length state (1+ bit))
          (setf (aref (reality-state-perceptual-space state) bit)
                (coerce (or (jnumber write "value" 1.0d0) 1.0d0) 'double-float))))
      sorted)))

(defun apply-latched-event-bits (state)
  (maphash (lambda (bit _)
             (declare (ignore _))
             (ensure-space-length state (1+ bit))
             (setf (aref (reality-state-perceptual-space state) bit) 1.0d0))
           (reality-state-latched-event-bits state)))

(defun active-region-sort-key (r)
  "Canonical sort key for one active region: offset, length, machineId, type."
  (list (jnumber r "offset" 0)
        (jnumber r "length" 0)
        (jstring r "machineId" "")
        (jstring r "type" "")))

(defun active-region-key< (a b)
  "Lexicographic compare of two ACTIVE-REGION-SORT-KEY lists."
  (loop for x in a
        for y in b
        do (cond
             ((and (numberp x) (/= x y)) (return (< x y)))
             ((and (stringp x) (string/= x y)) (return (string< x y))))
        finally (return nil)))

(defun sort-active-regions (regions)
  "Canonical ordering — offset, length, machineId, type (SURFACE_SPEC.md,
\"Active regions\").

The regions are accumulated by walking the machine table, and each runtime walks
its own in its own order: all three reported the same fifteen regions in three
different orders (#197). Because no two agreed byte-for-byte, the clustering in
the universal-vectors stage never found a majority, and every divergence there
reported as \"runtimes split evenly\" whatever the engines had actually done.

`machineId' is in the key so the order is total. offset+length+type alone is
not: two machines may share a region, which is precisely the contended case the
arbiter exists for.

Replaces an NREVERSE, which only undid the push order and carried no meaning."
  (sort (copy-list regions)
        #'active-region-key<
        :key #'active-region-sort-key))

;; include-active-regions defaults to the runtime option rather than to nil.
;;
;; A plain &key defaults to nil, which for an omission flag means "omit" — so
;; every call site that forgot to pass it would silently drop the field from the
;; response, and there are five of them. That is not a failure anything raises:
;; the step is well formed, the key is simply gone, and a consumer walking the
;; response sees a runtime that reports no active regions. Defaulting to the
;; declared option makes the correct behaviour the one you get by saying
;; nothing, so a future call site cannot omit the field by omission.
(defun step-selector-keeps-p (only-sequence-ids only-machine-names selected-ids
                              sequence-ids machine-id)
  "True when this entry belongs to the caller's requested subset.

RealityEngine_CI#367. Selection is by sequence id, not by region: a region can
have more than one writer, a sequence id cannot. Machine *names* rather than
ids, because ids are minted per runtime and a caller cannot know them --
SELECTED-IDS is the set this runtime's ids resolve to.

Whether a selector exists at all is ONLY-PRESENT, decided by the caller and
passed in; this function is the membership test and nothing else. It used to
answer T when both lists were empty, which made `only: {}` keep the whole
universe. That is the behaviour #367 rules out in the same breath as the
unknown-sequence-id case: a caller that built `sequenceIds` from a list that
happened to be empty was handed everything and had no way to tell. C++ has
always treated presence as activation; this runtime is the one that differed."
  (or (some (lambda (sid) (member sid only-sequence-ids :test #'string=))
            (coerce (or sequence-ids #()) 'list))
      (and machine-id (member machine-id selected-ids :test #'string=))))

;; Composition: phase one of a step (RealityEngine_CI#375, SURFACE_SPEC.md
;; "Trajectory histories"). Every mapped machine reads its input region of ISRE(n)
;; and processes it, all at once, through lparallel (`pmap-machines`). The pmap is
;; the synchronisation: it returns only when every composer has completed, so
;; OSRE(n) cannot begin to resolve while any composition is in flight.
;;
;; Safe to run concurrently because, at this boundary, a machine touches only its
;; own sequences, and ISRE(n) is only read here (`extract-region` copies). Shared
;; effects — coverage, the semantic audit, folding into the merge batch — stay in
;; the actor, in canonical order, after the join. Returns machine id -> (input .
;; transition-result).
(defun compose-machines (state override)
  (let* ((space (reality-state-perceptual-space state))
         (machines (remove-if-not #'machine-mapping
                                  (object-values-sorted (reality-state-machines state))))
         (results (pmap-machines
                   (lambda (machine)
                     (let ((input (extract-region space (mapping-input (machine-mapping machine))))
                           (bus-inputs (when (machine-buses machine)
                                         (let ((h (make-hash-table :test #'equal)))
                                           (maphash (lambda (id regions) (setf (gethash id h) (extract-region space (car regions))))
                                                    (machine-buses machine))
                                           h))))
                       (cons input (process-machine-input machine input :override override :bus-inputs bus-inputs))))
                   machines))
         (composed (make-hash-table :test #'equal)))
    (loop for machine in machines
          for result in results
          do (setf (gethash (machine-id machine) composed) result))
    composed))

(defun process-perceptual-input (state input &key override include-machine-results include-perceptual-space
                                                  (include-active-regions (reality-state-include-active-regions-p state))
                                                  compact only-sequence-ids only-machine-names
                                                  only-present)
  ;; include-perceptual-space is accepted and ignored: SURFACE_SPEC.md makes
  ;; perceptualSpace unconditional in the push response. Kept in the lambda list
  ;; so existing callers (and RE_INCLUDE_PERCEPTUAL_SPACE) do not become errors.
  (declare (ignore include-perceptual-space))
  (begin-step-phases state)                                 ; B0
  (ensure-space-length state (max (reality-state-dimension state) (length input)))
  ;; Seed the space from INPUT in place and zero the tail, rather than
  ;; rebuilding it with append + make-list, which allocated a fresh
  ;; ~17k-cons structure (~271 KB) before any machine ran (#60).
  ;;
  ;; INPUT is sometimes the space itself — /api/simulation/step and the MCP
  ;; step tool feed the current space straight back in. Copying then would be
  ;; a self-overwrite; there is also nothing to copy, since it is already the
  ;; state being seeded.
  (let ((space (reality-state-perceptual-space state)))
    (unless (eq input space)
      (let ((i 0)
            (limit (length space)))
        (map nil (lambda (value)
                   (when (< i limit)
                     (setf (aref space i) (coerce (or value 0) 'double-float))
                     (incf i)))
             input)
        (when (< i limit)
          (fill space 0.0d0 :start i)))))
  (apply-latched-event-bits state)
  ;; A -1 the previous commit left is a don't-care output cell, never an
  ;; input: the ISRE reads it as 0 (SURFACE_SPEC 1.6.2, 1.6.3).
  (let ((space (reality-state-perceptual-space state)))
    (dotimes (i (length space))
      (when (= (aref space i) -1)
        (setf (aref space i) 0.0d0))))
  ;; ISRE(n) observation point. This is the input space reality event the corpus
  ;; is about to be presented with: every extract-region below reads exactly this
  ;; state, so capturing it here — after the latched bits are re-applied and
  ;; before the first extract — records what the corpus read rather than an
  ;; approximation of it. The arbitration feedback from step n-1 is already
  ;; merged in; the gap between this and the seed is what arbitration did.
  (let ((isre (sparse-trajectory (reality-state-step-count state)
                                 (reality-state-perceptual-space state)))
        (osre nil)
        (machine-results (make-hash-table :test #'equal))
        (merge-batch nil)
        ;; One record per machine that completed at least one Reality Event,
        ;; whether or not its fold produced a value. Kept separate from
        ;; MERGE-BATCH because a refusal removes the machine from the batch and
        ;; must not remove it from the event bus.
        (contributions nil)
        (active-regions nil)
        ;; What the K-line tracker reads at the completion point (#603): the
        ;; compositions and the unfiltered batch, before a selective reply
        ;; shadows MERGE-BATCH.
        (kline-composed nil)
        (kline-ops nil)
        ;; Per (machineId . offset), the cells a latched final event wrote, and
        ;; the unlatched cells to commit -1 (SURFACE_SPEC 1.6.3).
        (latched-writes (make-hash-table :test #'equal))
        (dont-care nil))
    ;; Composition, in parallel (RealityEngine_CI#375). Every machine composes
    ;; its Reality Event from ISRE(n) at once, through lparallel; `pmap` is the
    ;; join, so nothing below runs until every composer has completed. Only then
    ;; are the results folded — in the actor, in canonical (sorted) order — and
    ;; OSRE(n) resolved atomically. This loop used to compose machine after
    ;; machine in the actor thread: the order was canonical but nothing ran in
    ;; parallel, and the join the contract requires did not exist.
    (tick-step-phase state 0)                               ; B1: ISRE captured
    (let ((composed (compose-machines state override)))
    (setf kline-composed composed)
    (tick-step-phase state 1)                               ; B2: every composer joined
    (dolist (machine (object-values-sorted (reality-state-machines state)))
      (let ((id (machine-id machine)))
       (when (machine-mapping machine)
         (let* ((mapping (machine-mapping machine))
                (composition (gethash id composed))
                (machine-input (car composition))
                (result (cdr composition)))
           ;; Coverage tracking — once per machine per step, regardless of
           ;; whether the caller wanted machine-results in the response.
           (record-machine-coverage state machine (transition-result-json result))
           (record-semantic-audit state machine (transition-result-json result))
           (when include-machine-results
             ;; Canonical entry shape, matching C++ and Scala:
             ;;   {machineId, machineName, inputRegion, inputVector,
             ;;    outputRegion, outputVector, transitionResult}
             ;;
             ;; This used to emit the transition result *itself* as the entry, so
             ;; the object carried arbiterMetadata/sequenceResults/machineOutput
             ;; at the top level and had no machineName, no outputRegion and no
             ;; outputVector at all. Two consequences, both silent:
             ;;
             ;;   * `machineResults` had a different key set per runtime on a
             ;;     surface SURFACE_SPEC.md governs as uniform.
             ;;   * This runtime's own PE aggregator reads
             ;;     transitionResult.arbiterMetadata.shouldOutput, outputRegion
             ;;     and outputVector to merge machine outputs into the next
             ;;     InputSpaceVector. None of those keys existed here, so the
             ;;     aggregator matched nothing and merged nothing — machine
             ;;     outputs never fed back into the perceptual space, and the
             ;;     divergence showed up as a cell where two machines' outputs
             ;;     disagreed (cell 3969, AgHarvestReadinessAssessor [3967:3971]
             ;;     vs AGX055 [3959:3971] — RealityEngine_CI corpus parity
             ;;     sweep, 2026-08-19).
             ;; Presenting the machine's output is the Reality Engine's job and
             ;; the last thing it does in the step. Folded here, inside the
             ;; actor, so it runs once the machine's own work has completed and
             ;; nothing concurrent is in flight.
             ;;
             ;; `pending-outputs` is the collection: one entry per completed
             ;; Reality Event. `machine-output` is a single member of it chosen
             ;; by the arbiter, and which member that is has differed per
             ;; runtime — the same corpus presented one runtime's pick to its PE
             ;; and another's to its own (RealityEngine_CI#154). The fold
             ;; replaces the pick; outputVector keeps the pick so nothing that
             ;; reads it today changes.
             ;;
             ;; `merged` below is read straight off the transition result and is
             ;; the SAME value the merge operation carries — one computation
             ;; feeding both the PE-facing field and arbitration. Recomputing it
             ;; here would let the value the PE reads drift from the value the
             ;; corpus resolved, and nothing in a single step would show it.
             (let* ((out-mapping (mapping-output mapping))
                    (machine-out (transition-result-machine-output result))
                    (out-values  (and machine-out (output-vector-vector machine-out)))
                    (transformation (output-merge-name
                                     (machine-output-merge-transformation machine)))
                    (merged (transition-result-merged-output result)))
               (setf (gethash id machine-results)
                     (obj "machineId"        id
                          "machineName"      (or (machine-name machine) "")
                          "inputRegion"      (region-json (mapping-input mapping))
                          "inputEvent"      (vectorize machine-input)
                          ;; Absence is NULL, in all three of these, because
                          ;; they describe one thing: the output this step
                          ;; produced. A machine that completed no Reality Event
                          ;; produced none, so there is no vector and no region
                          ;; it was written to.
                          ;;
                          ;; `outputRegion` used to report the machine's
                          ;; *declared* region whenever it had one, and
                          ;; `outputVector` used to report `[]` — while
                          ;; `mergedOutputVector` beside them reported NULL for
                          ;; the very same condition. One object, one condition,
                          ;; two encodings (RealityEngine_CI#409).
                          ;;
                          ;; `[]` is not a neutral stand-in for absence. It is a
                          ;; positive claim that an output vector exists and is
                          ;; empty, which is the same error as the vector of
                          ;; zeros the note below rejects: "zeros would be a
                          ;; positive claim about every cell in the region". A
                          ;; consumer asking "did this machine produce output?"
                          ;; got yes-but-empty here and no from CPP and Scala.
                          ;;
                          ;; The machine's declared output region is still
                          ;; reachable — it is a property of the machine, and
                          ;; `GET /api/machines/:id` is where a caller asks for
                          ;; one. This field answers a narrower question.
                          ;; `(or out-values merged)`, not `out-values` alone:
                          ;; this runtime's own PE aggregator merges using
                          ;; `outputRegion` and prefers `mergedOutputVector` over
                          ;; `outputVector`, so a region nulled while a merged
                          ;; output existed would silently drop that machine's
                          ;; contribution to the next InputSpaceVector. That is
                          ;; the 2026-08-19 defect described above, and it showed
                          ;; up only as a single divergent cell.
                          "outputRegion"     (if (and out-mapping (or out-values merged))
                                                (region-json out-mapping)
                                                +json-null+)
                          "mergedOutputVector" (if merged (vectorize merged) +json-null+)
                          "outputMergeTransformation" transformation
                          "outputVector"     (if out-values (vectorize out-values) +json-null+)
                          "transitionResult" (transition-result-json result)))))
           (push (obj "offset" (region-offset (mapping-input mapping))
                      "length" (region-length (mapping-input mapping))
                      "machineId" id
                      "type" "input")
                 active-regions)
           ;; ONE operation per machine per output region. The machine's fold is
           ;; its single contribution: the arbiter now resolves only genuine
           ;; contention — between machines, and between machines and
           ;; integrations — which is what SEVERITY was for. Intra-machine cell
           ;; contention was never contention at all; two CESs share a position
           ;; only where the constructor established that the position is
           ;; identical across every fold configuration, so the arbiter
           ;; resolving it was the defect (RealityEngine_CI#154).
           ;;
           ;; A NIL merged output contributes no VALUE, and that covers two cases
           ;; that mean the same thing for arbitration: the machine completed no
           ;; Reality Event, and the machine's declared transformation refused
           ;; because no chain top was supplied. Neither is a vector of zeros —
           ;; zeros would be a positive claim about every cell in the region.
           ;;
           ;; The contributor record is collected regardless, because a refusal
           ;; withdraws the value without retracting the firings: the event bus
           ;; asks which CESs completed, and every subscription that would have
           ;; fired before must still fire.
           ;; A bus-bound CES presents on its bus's output region, as an entry of
           ;; its own folded under `or`, whatever the machine's own CESs did
           ;; (SURFACE_SPEC "Re-deployment", #972).
           (dolist (cell (transition-result-bus-outputs result))
             (let ((op (bus-merge-operation-json machine (car cell) (cdr cell))))
               (when op
                 (dolist (po (cdr cell))
                   (note-latched latched-writes machine (jnumber (jget op "region") "offset" 0) po))
                 (push op merge-batch))))
           (let ((pending (transition-result-pending-outputs result))
                 (merged (transition-result-merged-output result)))
             (when pending
               (let ((contribution (machine-contribution-record machine pending)))
                 (push contribution contributions)
                 (when merged
                   (dolist (po pending)
                     (note-latched latched-writes machine (region-offset (mapping-output mapping)) po))
                   (push (merge-operation-json machine contribution pending merged)
                         merge-batch))))))))))
    (multiple-value-setq (merge-batch dont-care)
      (apply-output-latches state merge-batch latched-writes))
    (setf merge-batch (sorted-merge-operations merge-batch)
          ;; Sorted on the same key for the same reason: the bus dedups and
          ;; re-sorts its writes, so this cannot change the result, but a step
          ;; whose intermediate order depends on hash iteration is one whose
          ;; determinism has to be argued rather than read.
          contributions (sorted-merge-operations contributions))
    ;; Paging + deprecation coverage is per-merge-entry; counted after sort
    ;; so the bump order matches AI/CPP exactly.  `%deprecatedFires` is the
    ;; internal per-firing detail the counter needs and the wire must not see,
    ;; so it is stripped in the same pass that consumes it.
    ;; A hold entry asserts nothing (SURFACE_SPEC 1.6.3).
    (setf kline-ops (remove-if (lambda (op) (eq (jget op "hold") t)) merge-batch))
    (dolist (op merge-batch)
      (unless (eq (jget op "hold") t)
        (record-merge-coverage state op))
      (remhash "%deprecatedFires" op))
    (when compact
      (add-packed-merge-values state merge-batch))
    ;; GATHER -> RESOLVE -> COMMIT (ARBITER_CONTRACT.md 2).
    ;;
    ;; merge-batch is canonically sorted, which made the previous
    ;; apply-each-in-order loop deterministic — but determinism is not
    ;; resolution. On a contended cell the last operation still won, and a stable
    ;; wrong value reproduces perfectly and reads as correct. Gather turns each
    ;; operation into per-cell contributions carrying the governance severity
    ;; already resolved from triggerConfig (the 4.3.1 join), resolve reduces per
    ;; cell under the declared rule, and commit writes exactly once per cell.
    (let ((by-cell (make-hash-table :test #'eql)))
      (dolist (operation merge-batch)
        (let* ((region (make-region-from-json (jget operation "region")))
               (values (numbers-from-json (jget operation "values")))
               (governance (jget operation "governance"))
               (rag (and governance (jstring governance "ragStatusCode" nil))))
          (loop for i from 0 below (min (region-length region) (length values))
                for cell = (+ (region-offset region) i)
                do (push (make-contribution
                          :cell cell
                          :value (nth i values)
                          :provider "machine"
                          :origin-id (jstring operation "machineId" "")
                          ;; A folded contribution has no single CES, so `cesId`
                          ;; carries the whole set as an opaque comma-joined key
                          ;; (FOLD_PLACEMENT.md A3). One contributor renders as
                          ;; the bare id, so nothing changes for the machines
                          ;; that have one. `outputIndex` is gone, so the id it
                          ;; used to render is pinned at its single remaining
                          ;; value; both fields feed the MEAN tie-order and the
                          ;; arbitration record's attribution, and `origin-id`
                          ;; alone is now unique per cell per machine, so
                          ;; neither can affect a resolution.
                          :ces-id (joined-ces-id (jarray-list (jget operation "sequenceIds")))
                          :output-vector-id "0"
                          :rag-status-code rag)
                         (gethash cell by-cell)))
          ;; A hold entry is read only by the arbiter and the fold (SURFACE_SPEC
          ;; 1.6.3): the machine presented nothing this step, so its held region
          ;; is not an active region (RealityEngine_CI#1108).
          (unless (eq (jget operation "hold") t)
            (push (obj "offset" (region-offset region)
                       "length" (region-length region)
                       "machineId" (jstring operation "machineId" "")
                       "type" "output")
                  active-regions))))
      (multiple-value-bind (resolved records)
          (resolve-all by-cell (reality-state-step-count state))
        ;; OSRE(n) observation point. The corpus's output for this step exists as
        ;; a single-valued vector at exactly one instant: after resolution, as it
        ;; is committed. Recording it in the same loop as the writes is what makes
        ;; the entry and the space agree by construction rather than by a later
        ;; read that could observe a different state.
        (let ((cells nil))
          (dolist (pair resolved)
            (setf (reality-state-perceptual-space state)
                  (merge-region (reality-state-perceptual-space state)
                                (make-region :offset (car pair) :length 1)
                                (list (cdr pair))))
            (unless (zerop (cdr pair))
              (push (obj "index" (car pair) "value" (cdr pair)) cells)))
          ;; An unlatched cell no entry wrote at this step holds the don't-care
          ;; (SURFACE_SPEC "Latched and single-shot outputs", 1.6.3).
          (dolist (cell (sort (remove-duplicates dont-care) #'<))
            (unless (or (gethash cell by-cell)
                        (>= cell (length (reality-state-perceptual-space state))))
              (setf (aref (reality-state-perceptual-space state) cell) -1.0d0)
              (push (obj "index" cell "value" -1.0d0) cells)))
          (setf cells (apply-failsafe-on-commit state (reality-state-step-count state) cells))
          (setf osre (obj "stepNumber" (reality-state-step-count state)
                          "length" (length (reality-state-perceptual-space state))
                          "nonZero" (vectorize (sort (nreverse cells) #'<
                                                     :key (lambda (c) (jnumber c "index" 0)))))))
        (setf (reality-state-arbitration state) records)))
    (tick-step-phase state 2)                               ; B3: OSRE resolved
    (let* ((event-bus (apply-event-bus state contributions))
           (step-number (reality-state-step-count state))
           ;; No "success" inside the step. Every caller already wraps this as
           ;; (obj "success" t "step" step), so it was a duplicate one level
           ;; down, and neither the C++ nor the Scala step object carries it.
           ;; It made the universal-vector parity signature differ from C++ on
           ;; every event: the harness collects any object holding mergeBatch,
           ;; so the step itself contributed a spurious {"success": true}.
           ;; Key set fixed by SURFACE_SPEC.md, "POST /api/push response shape".
           ;;
           ;; No "inputEvent": this was the only runtime that emitted one. The
           ;; Perception Engine assembled that vector and sent it, so echoing it
           ;; back is redundant, and C++'s SimulationStep has no step-level
           ;; input vector to echo.
           ;;
           ;; machineResults is omitted under compact rather than emitted empty.
           ;; An empty object is not the same as an absent key to a consumer
           ;; walking the response, and the other two omit it.
           ;; Subset selection (RealityEngine_CI#367). Applied here, before the
           ;; vectors are built, so the entries the caller did not ask for are
           ;; never allocated -- filtering a fully-built batch would leave the
           ;; allocation cost, which is the whole defect. Measured before this:
           ;; a single push answered ~600 KB with 187 machines resident and
           ;; exhausted the 4 GB heap mid-sweep.
           (selected-ids
             (when only-present
               (loop for mid being the hash-keys of machine-results using (hash-value mr)
                     when (member (jstring mr "machineName" "") only-machine-names :test #'string=)
                       collect mid)))
           ;; machineResults is filtered too, and it is the term that matters.
           ;; At the full corpus it is 1422 KB of a 1637 KB response -- 1328
           ;; entries where the caller asked about one. This runtime honoured
           ;; the selector for mergeBatch, eventBus and activeRegions and still
           ;; answered 1.36 MB, which satisfies the shape of the selector and
           ;; none of its purpose: the allocation *is* the defect, and it is
           ;; this field (RealityEngine_CI#367).
           ;;
           ;; Attribution is by merge operation, not by the machine's own
           ;; declared sequences: a machine is kept when an operation it
           ;; actually produced this step carries a requested sequence id. That
           ;; is what C++ `keepResult` does, and the acceptance criterion is a
           ;; byte-identical payload across the quorum, so the rule cannot be
           ;; approximated -- a machine whose sequence is declared but did not
           ;; fire has no operation and is not kept.
           ;;
           ;; Read off the UNFILTERED merge-batch, before the binding below
           ;; shadows it. Filtering the already-filtered batch happens to give
           ;; the same set, but only by an argument about how the two
           ;; predicates overlap; taking it from the batch C++ reads needs no
           ;; such argument.
           (selected-result-ids
             (when only-present
               (loop for op in merge-batch
                     when (some (lambda (sid) (member sid only-sequence-ids :test #'string=))
                                (coerce (or (jget op "sequenceIds") #()) 'list))
                       collect (jstring op "machineId" ""))))
           (merge-batch
             (if only-present
                 (remove-if-not (lambda (op)
                                  (step-selector-keeps-p only-sequence-ids only-machine-names
                                                         selected-ids
                                                         (jget op "sequenceIds")
                                                         (jstring op "machineId" nil)))
                                merge-batch)
                 merge-batch))
           (event-bus
             (if only-present
                 (remove-if-not (lambda (w)
                                  (or (member (jstring w "producerSequenceId" "") only-sequence-ids
                                              :test #'string=)
                                      (member (jstring w "producerMachineId" "") selected-ids
                                              :test #'string=)
                                      (member (jstring w "subscriberMachineId" "") selected-ids
                                              :test #'string=)))
                                event-bus)
                 event-bus))
           (step (obj "stepNumber" step-number
                     "timestamp" (now-ms)
                     "mergeBatch" (vectorize merge-batch)
                     "eventBus" (vectorize event-bus))))
      (setf (reality-state-step-count state) (1+ step-number))
      ;; activeRegions is omitted, not emptied, when not requested
      ;; (SURFACE_SPEC.md, "Requesting less than the full step"). An empty array
      ;; is the claim that no regions were active, which is a different
      ;; statement from "not asked for" — and the parity stage compares key
      ;; sets, so emptying it would read as agreement between a runtime with
      ;; nothing to report and one that was never asked.
      (when include-active-regions
        (setf (jget step "activeRegions")
              (vectorize (sort-active-regions
                          (if only-present
                              (remove-if-not (lambda (r)
                                               (member (jstring r "machineId" "") selected-ids
                                                       :test #'string=))
                                             active-regions)
                              active-regions)))))
      (when include-machine-results
        ;; SELECTED-IDS is exactly the set of ids whose machineName the caller
        ;; named, so testing membership in it is the machineName test.
        (setf (jget step "machineResults")
              (if only-present
                  (let ((kept (make-hash-table :test #'equal)))
                    (loop for mid being the hash-keys of machine-results using (hash-value mr)
                          when (or (member mid selected-ids :test #'string=)
                                   (member mid selected-result-ids :test #'string=))
                            do (setf (gethash mid kept) mr))
                    kept)
                  machine-results)))
      ;; Always present, compact or not. This was gated on
      ;; include-perceptual-space, so a compact push returned no Reality Event
      ;; at all — the engine computed the right answer and did not report it,
      ;; which is what the cross-runtime parity stage read as divergence
      ;; (RealityEngine_Scala#43).
      (setf (jget step "perceptualSpace") (perceptual-space-snapshot (reality-state-perceptual-space state))
            (jget step "perceptualSpaceIsDebugProjection") t)
      (record-trajectory state isre osre)
      ;; Retained before the completion point is signalled, so an observer woken
      ;; for step n finds n's arbitration records already there (#296).
      (multiple-value-bind (lamport commit) (commit-step state)
        (retain-arbitration state (jnumber isre "stepNumber" 0) (cons lamport commit)
                            (reality-state-arbitration state))
        ;; K-lines that closed at this step are stored before its completion is
        ;; published (#603), the same place arbitration retention commits.
        (capture-klines state (jnumber isre "stepNumber" 0) commit kline-composed kline-ops isre osre)
        ;; Snapshot retention (#287): every retained step's active list,
        ;; contributions and clock, whether or not K-line capture is on.
        (snapshot-retain (reality-state-snapshot-retention state) (jnumber isre "stepNumber" 0)
                         (state-instance-uuid state) lamport isre osre
                         kline-ops (reality-state-machines state) (or (reality-state-history-limit state) 250)
                         :held (held-snapshot state)))
      (tick-step-phase state 3)                             ; B4: pair committed
      ;; The pair is committed: the step's completion point (#375).
      (signal-step-completed state (jnumber isre "stepNumber" 0))
      (tick-step-phase state 4)                             ; B5: completion published
      (end-step-phases state)
      (record-history state step)
      step)))

(defun active-vectors-json (state)
  (let (rows)
    (dolist (machine (object-values-sorted (reality-state-machines state)))
      (dolist (sequence (machine-sequence-list machine))
        (dolist (vector (object-values-sorted (sequence-vectors sequence)))
          (when (reality-event-active-p vector)
            (push (obj "machineId" (machine-id machine)
                       "sequenceId" (sequence-id sequence)
                       "vector" (active-vector-json vector))
                  rows)))))
    (vectorize (nreverse rows))))

(defun active-vector-json (vector)
  (obj "elements" (vectorize (mapcar #'vector-element-json (reality-event-elements vector)))
       "id" (reality-event-id vector)
       "isActive" (json-bool (reality-event-active-p vector))
       "isInitial" (json-bool (reality-event-initial-p vector))
       "matchAlgorithm" (reality-event-match-algorithm vector)
       "metadata" (or (reality-event-metadata vector) (obj))
       "nextEventIds" (vectorize (reality-event-next-ids vector))
       "outputEvents" (vectorize
                        (mapcar (lambda (output)
                                  (obj "id" (output-vector-id output)
                                       "metadata" (or (output-vector-metadata output) (obj))
                                       "vector" (vectorize (output-vector-vector output))))
                                (reality-event-output-vectors vector)))
       "state" (if (reality-event-active-p vector) "active" "inactive")
       "wasJustMatched" (json-bool (reality-event-just-matched-p vector))))

(defun semantic-bus-registry-path (machine-dir)
  (let ((explicit (env "SEMANTIC_BUS_REGISTRY" nil)))
    (when (and explicit (> (length explicit) 0))
      (return-from semantic-bus-registry-path explicit)))
  (let ((cursor (uiop:ensure-directory-pathname machine-dir)))
    (loop repeat 6
          while cursor
          for candidate = (merge-pathnames "domains/semantic-bus-registry.json" cursor)
          when (probe-file candidate)
            do (return (namestring candidate))
          do (let ((parent (uiop:pathname-parent-directory-pathname cursor)))
               (setf cursor (and parent (not (equal parent cursor)) parent)))
          finally (return (namestring (merge-pathnames "../domains/semantic-bus-registry.json"
                                                        (uiop:ensure-directory-pathname machine-dir)))))))

(defun semantic-bus-registry-json (state)
  (let* ((path (semantic-bus-registry-path (reality-state-machine-dir state)))
         (registry (parse-json (safe-read-file path))))
    (unless (jarray-present-p registry "semanticBuses")
      (error "invalid registry shape at ~a" path))
    registry))

;; OWL semantics manifest (RealityEngine_Machines semantics/abox-manifest.json):
;; per-machine semantic identity — ABox IRI + content hash — for the
;; cross-engine semantic-equivalence surface (roadmap milestone M4).
(defun semantics-manifest-path (machine-dir)
  (let ((explicit (env "SEMANTICS_MANIFEST" nil)))
    (when (and explicit (> (length explicit) 0))
      (return-from semantics-manifest-path explicit)))
  (let ((cursor (uiop:ensure-directory-pathname machine-dir)))
    (loop repeat 6
          while cursor
          for candidate = (merge-pathnames "semantics/abox-manifest.json" cursor)
          when (probe-file candidate)
            do (return (namestring candidate))
          do (let ((parent (uiop:pathname-parent-directory-pathname cursor)))
               (setf cursor (and parent (not (equal parent cursor)) parent)))
          finally (return (namestring (merge-pathnames "../semantics/abox-manifest.json"
                                                        (uiop:ensure-directory-pathname machine-dir)))))))

(defun semantics-manifest-json (state)
  (let* ((path (semantics-manifest-path (reality-state-machine-dir state)))
         (manifest (parse-json (safe-read-file path))))
    (unless (jobject-p (jget manifest "machines"))
      (error "invalid semantics manifest shape at ~a" path))
    manifest))

(defun sanitize-iri-local (local)
  "Restrict an ABox IRI local name to the generator's PN_LOCAL subset
(scripts/generate-owl.py sanitize()) so runtime IRIs match the corpus."
  (if (or (null local) (zerop (length local)))
      "unnamed"
      (map 'string
           (lambda (c)
             (if (or (alphanumericp c) (char= c #\_) (char= c #\-)) c #\_))
           local)))

(defun semantic-audit-json (state limit)
  "Records for GET /api/audit/semantics — the newest LIMIT observations with
IRIs joined from the corpus semantics manifest."
  (let* ((bases (make-hash-table :test #'equal))
         (manifest (ignore-errors (semantics-manifest-json state)))
         (ontology-known (and manifest t))
         (all (reality-state-semantic-audit state))
         (bounded (max 0 (min limit +semantic-audit-capacity+)))
         (records (if (> (length all) bounded) (last all bounded) all)))
    (declare (ignore ontology-known))
    (when manifest
      (maphash (lambda (key entry)
                 (declare (ignore key))
                 (let ((iri (jstring entry "iri" nil))
                       (name (jstring entry "name" nil)))
                   (when (and iri name)
                     (let ((hash (position #\# iri)))
                       (when hash
                         (setf (gethash name bases) (subseq iri 0 hash)))))))
               (jget manifest "machines")))
    (obj "records"
         (vectorize
          (mapcar
           (lambda (r)
             (let* ((mname (jstring r "machineName" ""))
                    (base (gethash mname bases))
                    (det (jstring r "determinationId" nil)))
               (flet ((iri (prefix local)
                        (if (and base local)
                            (format nil "~a#~a-~a" base prefix (sanitize-iri-local local))
                            +json-null+)))
                 (obj "type" "re:SequenceObservation"
                      "at" (jnumber r "at" 0)
                      "machineId" (jstring r "machineId" "")
                      "machineName" mname
                      "machineIri" (if base (format nil "~a#machine" base) +json-null+)
                      "sequenceId" (jstring r "sequenceId" "")
                      "sequenceIri" (iri "seq" (jstring r "sequenceId" nil))
                      "stepId" (jstring r "stepId" "")
                      "stepIri" (iri "step" (jstring r "stepId" nil))
                      "completed" (jget r "completed" +json-false+)
                      "determinationIri" (if det (iri "out" det) +json-null+)
                      "actionCode" (jget r "actionCode" +json-null+)
                      "ragStatus" (jget r "ragStatus" +json-null+)))))
           records))
         "count" (length records))))

(defun find-semantics-entry (manifest name)
  "Return (values key entry) for the manifest machine named NAME, else nil."
  (maphash (lambda (key entry)
             (when (and (jobject-p entry) (string= (jstring entry "name" "") name))
               (return-from find-semantics-entry (values key entry))))
           (jget manifest "machines"))
  nil)

(defun percent-decode (s)
  "Percent-decode a path parameter (machine names contain spaces)."
  (with-output-to-string (out)
    (loop with i = 0
          while (< i (length s))
          do (let ((c (char s i)))
               (if (and (char= c #\%) (< (+ i 2) (length s))
                        (digit-char-p (char s (+ i 1)) 16)
                        (digit-char-p (char s (+ i 2)) 16))
                   (progn
                     (write-char (code-char (parse-integer s :start (+ i 1) :end (+ i 3) :radix 16)) out)
                     (incf i 3))
                   (progn (write-char c out) (incf i)))))))

(defun find-semantic-bus-json (registry id)
  (find id
        (jarray-list (jget registry "semanticBuses"))
        :test #'string=
        :key (lambda (bus) (jstring bus "id" ""))))

(defun arbitration-contribution-json (c)
  "One contributor as GET /api/arbitration reports it.

`cesId` is emitted verbatim and is an OPAQUE KEY: since the fold moved into the
machine's atomic step a machine contributes the fold of every CES that
completed, so the field carries their comma-joined, sorted, deduplicated set —
`\"a,b\"` — and reduces to a bare id only when one CES contributed
(FOLD_PLACEMENT.md A3). A reader wanting the individual CESs must split on the
comma; it must not pass this value anywhere a sequence id is expected. Machines
with a single contributing sequence, which is nearly all of them, are unchanged
on this surface."
  (obj "provider" (contribution-provider c)
       "determinism" (determinism-name (determinism-of (contribution-provider c)))
       "originId" (contribution-origin-id c)
       "cesId" (if (string= (contribution-ces-id c) "") :null (contribution-ces-id c))
       "outputVectorId" (if (string= (contribution-output-vector-id c) "")
                            :null (contribution-output-vector-id c))
       "ragStatusCode" (or (contribution-rag-status-code c) :null)
       "value" (contribution-value c)))

(defun contribution-canonical< (a b)
  "Ascending (provider, originId, cesId, outputVectorId) — §4's MEAN order,
led by provider so a record lists the same contributions in the same order on
every runtime (RealityEngine_CI#296)."
  (loop for key in (list #'contribution-provider #'contribution-origin-id
                         #'contribution-ces-id #'contribution-output-vector-id)
        for x = (or (funcall key a) "")
        for y = (or (funcall key b) "")
        do (cond ((string< x y) (return t))
                 ((string< y x) (return nil)))
        finally (return nil)))

(defun arbitration-records-json (records &key canonical)
  "RECORDS as GET /api/arbitration lists them. CANONICAL orders records by cell
and each contribution list by contribution-canonical<, as the retention mode
must; without it the legacy order is kept unchanged."
  (flet ((contributions (list)
           (apply #'arr (mapcar #'arbitration-contribution-json
                                (if canonical
                                    (sort (copy-list list) #'contribution-canonical<)
                                    list)))))
    (apply #'arr
           (mapcar (lambda (r)
                     (obj "instant" (arbitration-record-instant r)
                          "cell" (arbitration-record-cell r)
                          "rule" (arbitration-record-rule r)
                          "resolved" (arbitration-record-resolved r)
                          "contributors" (contributions (arbitration-record-contributors r))
                          "suppressed" (contributions (arbitration-record-suppressed r))))
                   (if canonical
                       (sort (copy-list records) #'< :key #'arbitration-record-cell)
                       records)))))

(defun arbitration-json (state)
  "GET /api/arbitration with retention off (the legacy shape) — records from
the most recent step."
  (let ((records (reality-state-arbitration state)))
    (obj "registryEntries" (arbitration-registry-size)
         "registrySource" (or *arbitration-source* :null)
         "shards" (arbiter-shards)
         "count" (length records)
         "records" (arbitration-records-json records))))

(defun arbitration-step-json (state step-number entry)
  "One retained step: its records, canonically ordered, under its clock.
ENTRY is ((lamport . commit) . records) as retain-arbitration stored it."
  (destructuring-bind ((lamport . commit) . records) entry
    (obj "clock" (lamport-tick-json state lamport commit step-number)
         "registryEntries" (arbitration-registry-size)
         "registrySource" (or *arbitration-source* :null)
         "shards" (arbiter-shards)
         "count" (length records)
         "records" (arbitration-records-json records :canonical t))))

(defun arbitration-window-json (state)
  "GET /api/arbitration with retention on: the retained steps in the window
ending at the latest committed step, oldest first. Fewer than the window when
fewer exist; [] at window 0."
  (let* ((latest (latest-committed-step state))
         (window (reality-state-arbitration-window state))
         (steps (reality-state-arbitration-steps state)))
    (vectorize
     (loop for step from (max 0 (1+ (- latest window))) to latest
           for (entry found) = (multiple-value-list (gethash step steps))
           when found
             collect (arbitration-step-json state step entry)))))

(defun arbitration-step-read (state step-number)
  "GET /api/arbitration?step=N. A refusal comes back as (:refused message status)
for the route to answer, since error-response cannot run on the actor thread."
  (cond ((not (reality-state-arbitration-retention-p state))
         (list :refused
               "arbitration retention is off; GET /api/arbitration?step=N needs arbitrationRetention true"
               409))
        ((> step-number (latest-committed-step state))
         (list :refused (format nil "step ~d has not resolved" step-number) 404))
        (t
         (multiple-value-bind (entry found)
             (gethash step-number (reality-state-arbitration-steps state))
           (if found
               (arbitration-step-json state step-number entry)
               (list :refused (format nil "step ~d is no longer retained" step-number) 410))))))

(defun engine-clock-json (state)
  "GET /api/engine/clock — this engine's clock at the newest committed step: its
UUID, that step's lamport and commit (never reset; the clock as booted before
the first since boot) and its number (-1 before the first since boot or reset)."
  (let ((committed (last-commit state))
        (out nil))
    (setf out (lamport-tick-json state (car committed) (cdr committed) (latest-committed-step state)))
    (setf (gethash "headers" out) (pclock-headers-json (state-clock state)))
    out))

(defun stamp-step-clock (state step)
  "Put the committed step's clock in its reply, so a PE can key what it records
by the RE's (instance, commit) (SURFACE_SPEC \"Identity, clock and parity\"),
and beside it what the step reports about its corpus, its K-lines and what was
re-deployed before it (SURFACE_SPEC 1.3.0; RealityEngine_CI#972)."
  (let ((committed (last-commit state)))
    (setf (jget step "clock")
          (lamport-tick-json state (car committed) (cdr committed) (jnumber step "stepNumber" 0)))
    (stamp-step-facts state step)
    step))

(defun stamp-step-facts (state step)
  (let* ((tracker (reality-state-klines state))
         (capture (and tracker (klt-capture tracker)))
         (delta (and capture (klt-delta tracker)
                     (eql (first (klt-delta tracker)) (jnumber step "stepNumber" -1))
                     (klt-delta tracker)))
         (asserted (and delta (fifth delta))))
    (setf (jget step "corpus") (obj "algorithm" "sha256/resident-declared-v1"
                                    "fingerprint" (or (reality-state-kline-fingerprint state) ""))
          (jget step "klines") (if capture
                                   (obj "opened" (vectorize (second delta))
                                        "closed" (vectorize (third delta))
                                        "sustainEnded" (vectorize (fourth delta)))
                                   +json-null+)
          (jget step "redeployed") (vectorize (when (eql (reality-state-redeployed-step state)
                                                         (jnumber step "stepNumber" -1))
                                                (reality-state-redeployed-at-step state))))
    (let ((batch (jget step "mergeBatch")))
      (when (vectorp batch)
        (loop for op across batch
              when (hash-table-p op)
                do (let ((ids nil)
                         (machine (jstring op "machineName" "")))
                     (when asserted
                       (let ((sids (jget op "sequenceIds")))
                         (when (vectorp sids)
                           (loop for sid across sids
                                 for id = (gethash (list machine sid) asserted)
                                 when id do (pushnew id ids :test #'string=)))))
                     (setf (jget op "klines") (vectorize (sort ids #'octets<)))))))))

(defun machine-graph-json (state)
  (let (nodes edges)
    ;; nodes are collected with push and the function ends with (nreverse
    ;; nodes), so iterate in canonical order — reversing here too would undo it.
    (dolist (machine (machines-in-canonical-order (reality-state-machines state)))
      (let ((id (machine-id machine)))
       (push (obj "id" id
                  "name" (machine-name machine)
                  "description" (machine-description machine)
                  "inputMapping" (if (machine-mapping machine)
                                      (region-json (mapping-input (machine-mapping machine)))
                                      +json-null+)
                  "outputMapping" (if (machine-mapping machine)
                                       (region-json (mapping-output (machine-mapping machine)))
                                       +json-null+)
                  "metadata" (or (machine-metadata machine) (obj)))
             nodes)))
    ;; Edges: source output region overlaps target input region.
    ;; Mirrors Scala PerceptualSpaceRuntime.rebuildEdgeCache — interval
    ;; intersection test, one directed edge per overlapping (source, target) pair.
    ;; Canonical order here too — edges are pushed, so iterate reversed to end
    ;; up ordered, and the (source, target) pair order becomes deterministic
    ;; across runtimes rather than following hash iteration.
    ;; Same here — edges are pushed and nreversed at the end.
    (let ((machine-list (machines-in-canonical-order (reality-state-machines state))))
      (dolist (source machine-list)
        (when (machine-mapping source)
          (dolist (target machine-list)
            (when (and (machine-mapping target)
                       (not (string= (machine-id source) (machine-id target))))
              (let* ((src-out (mapping-output (machine-mapping source)))
                     (tgt-in  (mapping-input  (machine-mapping target)))
                     (src-end (+ (region-offset src-out) (region-length src-out)))
                     (tgt-end (+ (region-offset tgt-in)  (region-length tgt-in))))
                (unless (or (<= src-end (region-offset tgt-in))
                            (>= (region-offset src-out) tgt-end))
                  (push (obj "source"       (machine-id source)
                             "target"       (machine-id target)
                             "sourceRegion" (region-json src-out)
                             "targetRegion" (region-json tgt-in)
                             "overlap"      t)
                        edges))))))))
    ;; perceptualSpaceDimension mirrors C++ (Json::Object{..., {"perceptualSpaceDimension",
    ;; space.dimension()}}), which is the canonical shape.  LSP omitted it, and
    ;; that field was the entire remaining difference on GET /api/machine-graph
    ;; once the solidus fix landed (RealityEngine_CI#91).
    (obj "nodes" (vectorize (nreverse nodes))
         "edges" (vectorize (nreverse edges))
         "perceptualSpaceDimension" (reality-state-dimension state))))

(defun runtime-options-json (state)
  "The flat view of the engine-scoped controls.

   Built from the control table so this shape and /api/engine/config cannot
   disagree about which controls exist. `projectionControls` is deliberately
   absent: it was prose describing request-body fields, emitted by C++ and Scala
   with different key sets and by this runtime not at all, and read by nothing.
   Documentation of a request field belongs in SURFACE_SPEC, where there is one
   copy."
  (let ((options (obj)))
    (dolist (control (engine-controls) options)
      (when (string= (second control) "engine")
        (setf (jget options (first control))
              (jget (funcall (third control) state) "value"))))))

(defun control-json (name scope value declared-default)
  "A control in the five-field shape SURFACE_SPEC declares.

   DECLARED-DEFAULT is the specification's value, restated in the response so a
   reader can see what this runtime is supposed to hold as well as what it does
   hold. Those are different questions, and /api/runtime/options answers only
   the second — which is how a runtime someone had written to became
   indistinguishable from one shipped that way."
  (obj "name" name
       "scope" scope
       "value" value
       "default" declared-default
       "mutable" (json-bool t)))

(defun transitions-inhibited-control (state)
  "The transitionsInhibited control, in the shape SURFACE_SPEC declares."
  (let ((value (obj)))
    (maphash (lambda (id machine)
               (setf (jget value id) (json-bool (machine-transitions-inhibited machine))))
             (reality-state-machines state))
    (control-json "transitionsInhibited" "machine" value (json-bool nil))))

;; Every control on the pathway, in one table (SURFACE_SPEC.md,
;; "/api/engine/config").
;;
;; Phase 1 carried its single control as `(string/= name "transitionsInhibited")`
;; in each of four route handlers. A branch per control is how a runtime ends up
;; implementing four of five and answering 404 for the rest — and this surface
;; exists to be compared, so a control missing from one runtime is the defect
;; rather than a difference.
;;
;; Each entry is (name scope reader writer resetter). READER takes state.
;; WRITER takes state and the request body and returns the control on success,
;; or a refusal `(:refused message status)` — a write that lands nowhere and
;; answers 200 is the shape this pathway removes.
;;
;; The refusal is one value, not `(values nil message status)`, because writers
;; run inside `actor-ask`, which returns `(second outcome)` and drops every
;; other value. Secondary values would arrive as NIL and the route would answer
;; with an empty error message. A control object is a hash table and a refusal
;; is a list, so the two are told apart without a sentinel field.
(defun engine-controls ()
  "The control table, sorted by name (SURFACE_SPEC \"/api/engine/config\"). A
list of (NAME SCOPE READER WRITER RESETTER). Declaration order listed
phaseDetail before the include* controls, where C++ sorts, so the compared
list differed by order alone."
  (sort (declared-engine-controls) #'string< :key #'first))

(defun declared-engine-controls ()
  "The control table in declaration order; ENGINE-CONTROLS sorts it."
  ;; READ and WRITE are passed explicitly rather than derived from the accessor
  ;; name. `(fdefinition (list 'setf accessor))` would be shorter, but whether a
  ;; defstruct slot has a setf *function* as opposed to only a setf expander is
  ;; implementation-dependent, and a control whose writer fails to resolve would
  ;; fail at request time rather than at load time.
  (flet ((boolean-control (name read write declared-default)
           ;; An engine-scoped boolean, written once rather than four times so
           ;; the four cannot drift apart the way the runtimes they mirror did.
           (flet ((current (state)
                    (control-json name "engine"
                                  (json-bool (funcall read state))
                                  (json-bool declared-default))))
             (list name "engine"
                   #'current
                   (lambda (state body)
                     (if (eq (jget body "value" :missing) :missing)
                         (list :refused (format nil "~a requires a boolean `value`" name) 400)
                         (progn (funcall write state (jbool body "value" nil))
                                (current state))))
                   (lambda (state)
                     (funcall write state declared-default)
                     (current state)))))
         (set-arbitration-window (state window)
           ;; Narrowing takes effect at once rather than at the next step, so
           ;; the next read already answers for the new window.
           (setf (reality-state-arbitration-window state) window)
           (prune-arbitration-steps state (latest-committed-step state))
           (control-json "arbitrationWindow" "engine" window +arbitration-window-default+)))
    (list
     ;; Retention off is the legacy escape (#296): the legacy response, and
     ;; nothing kept per step. Turning it off drops what was kept, so the escape
     ;; restores the memory profile as well as the shape; turning it on starts
     ;; with the next committed step.
     (boolean-control "arbitrationRetention"
                      #'reality-state-arbitration-retention-p
                      (lambda (state v)
                        (unless v (clrhash (reality-state-arbitration-steps state)))
                        (setf (reality-state-arbitration-retention-p state) v))
                      nil)
     (list "arbitrationWindow" "engine"
           (lambda (state)
             (control-json "arbitrationWindow" "engine"
                           (reality-state-arbitration-window state)
                           +arbitration-window-default+))
           (lambda (state body)
             (let ((v (jget body "value" :missing)))
               (if (or (eq v :missing) (not (realp v)) (/= v (truncate v))
                       (minusp v) (> v +arbitration-window-max+))
                   (list :refused
                         (format nil "arbitrationWindow requires a whole-number `value` in [0, ~d]"
                                 +arbitration-window-max+)
                         400)
                   (set-arbitration-window state (truncate v)))))
           (lambda (state)
             (set-arbitration-window state +arbitration-window-default+)))
     ;; The bound on live clones of one template on this engine instance
     ;; (SURFACE_SPEC.md, "The clone space"). Lowering it below the live count
     ;; refuses new clones of that template until the count falls; it never
     ;; recycles one.
     (flet ((current (state)
              (control-json "clone.maxActive" "engine"
                            (clone-space-max-active (reality-state-clone-space state))
                            +clone-max-active-default+)))
       (list "clone.maxActive" "engine"
             #'current
             (lambda (state body)
               (let ((v (jget body "value" :missing)))
                 (if (or (eq v :missing) (not (realp v)) (/= v (truncate v))
                         (minusp v) (> v +clone-blocks+))
                     (list :refused
                           (format nil "clone.maxActive requires a whole-number `value` in [0, ~d]" +clone-blocks+)
                           400)
                     (progn (setf (clone-space-max-active (reality-state-clone-space state)) (truncate v))
                            (current state)))))
             (lambda (state)
               (setf (clone-space-max-active (reality-state-clone-space state)) +clone-max-active-default+)
               (current state))))
     (list "historyLimit" "engine"
           (lambda (state)
             (control-json "historyLimit" "engine"
                           (reality-state-history-limit state) 250))
           (lambda (state body)
             ;; A negative or fractional limit is refused rather than truncated
             ;; into a bound that no longer bounds anything.
             (let ((v (jget body "value" :missing)))
               (if (or (eq v :missing) (not (realp v)) (minusp v) (/= v (truncate v)))
                   (list :refused "historyLimit requires a non-negative whole-number `value`" 400)
                   (progn (setf (reality-state-history-limit state) (truncate v))
                          (control-json "historyLimit" "engine"
                                        (reality-state-history-limit state) 250)))))
           (lambda (state)
             (setf (reality-state-history-limit state) 250)
             (control-json "historyLimit" "engine"
                           (reality-state-history-limit state) 250)))
     ;; Step phase timing on every runtime (SURFACE_SPEC.md, "phaseDetail").
     (boolean-control "phaseDetail"
                      #'reality-state-phase-detail-p
                      (lambda (state v) (setf (reality-state-phase-detail-p state) v))
                      nil)
     (boolean-control "includeActiveRegions"
                      #'reality-state-include-active-regions-p
                      (lambda (state v) (setf (reality-state-include-active-regions-p state) v))
                      t)
     (boolean-control "includeMachineResults"
                      #'reality-state-include-machine-results-p
                      (lambda (state v) (setf (reality-state-include-machine-results-p state) v))
                      t)
     (boolean-control "includePerceptualSpace"
                      #'reality-state-include-perceptual-space-p
                      (lambda (state v) (setf (reality-state-include-perceptual-space-p state) v))
                      t)
     ;; K-lines (#603; SURFACE_SPEC "Controls"). Off stops capture and leaves
     ;; the store untouched; on starts afresh, closing what the checkpoint holds.
     (flet ((current (state)
              (control-json "klineCapture" "engine"
                            (json-bool (klt-capture (reality-state-klines state))) +json-false+)))
       (list "klineCapture" "engine"
             #'current
             (lambda (state body)
               (let ((v (jget body "value" :missing)))
                 (if (not (or (eq v t) (eq v +json-false+)))
                     (list :refused "klineCapture requires a boolean `value`" 400)
                     (let ((tracker (reality-state-klines state)))
                       (cond ((and (eq v t) (not (klt-capture tracker)))
                              (handler-case (progn (kline-start-capture tracker)
                                                   ;; Mid-drive: the paths in flight open `entry` K-lines.
                                                   (kline-set-baseline tracker (reality-state-machines state) (held-snapshot state)))
                                (error (e) (kline-failed state e))))
                             ((eq v +json-false+) (setf (klt-capture tracker) nil)))
                       (current state)))))
             (lambda (state)
               (setf (klt-capture (reality-state-klines state)) nil)
               (current state))))
     (kline-number-control "klineFeedbackHops" 3 16
                           (lambda (state) (klt-feedback-hops (reality-state-klines state)))
                           (lambda (state v) (setf (klt-feedback-hops (reality-state-klines state)) v)))
     ;; klineMaxSpan, applied to K-lines that open after it changes (SURFACE_SPEC "Windows").
     (kline-number-control "klineMaxSpan" 256 65536
                           (lambda (state) (klt-max-span (reality-state-klines state)))
                           (lambda (state v) (setf (klt-max-span (reality-state-klines state)) v))
                           :min 1)
     ;; Phase 2, flow windows (SURFACE_SPEC "Flow windows"): new flow K-lines,
     ;; and the quiet steps that close one; both apply at open.
     (boolean-control "klineFlowCapture"
                      (lambda (state) (klt-flow-capture (reality-state-klines state)))
                      (lambda (state v) (setf (klt-flow-capture (reality-state-klines state)) v))
                      nil)
     (kline-number-control "klineQuietSteps" 3 1024
                           (lambda (state) (klt-quiet-steps (reality-state-klines state)))
                           (lambda (state v) (setf (klt-quiet-steps (reality-state-klines state)) v))
                           :min 1)
     (kline-number-control "klineStoreMaxBytes" 2147483648 9007199254740991
                           (lambda (state) (klt-store-max-bytes (reality-state-klines state)))
                           (lambda (state v)
                             (let ((tr (reality-state-klines state)))
                               (setf (klt-store-max-bytes tr) v)
                               (kstore-refresh-warnings (klt-store tr) (klt-controls tr)))))
     (boolean-control "machineJsonSummary"
                      #'reality-state-machine-json-summary-p
                      (lambda (state v) (setf (reality-state-machine-json-summary-p state) v))
                      nil)
     (list "transitionsInhibited" "machine"
           #'transitions-inhibited-control
           (lambda (state body)
             (if (eq (jget body "value" :missing) :missing)
                 (list :refused "transitionsInhibited requires a boolean `value`" 400)
                 (let ((result (set-transitions-inhibited state
                                                          (jstring body "machine" nil)
                                                          (jbool body "value" nil))))
                   (if (eq result :missing)
                       (list :refused (format nil "Machine not found: ~a"
                                              (jstring body "machine" nil)) 404)
                       result))))
           (lambda (state) (set-transitions-inhibited state nil nil))))))

(defun kline-number-control (name declared-default max read write &key (min 0))
  "An engine-scoped whole number in [MIN, MAX], as arbitrationWindow is written."
  (flet ((current (state) (control-json name "engine" (funcall read state) declared-default)))
    (list name "engine"
          #'current
          (lambda (state body)
            (let ((v (jget body "value" :missing)))
              (if (or (eq v :missing) (not (realp v)) (/= v (truncate v)) (< v min) (> v max))
                  (list :refused (format nil "~a requires a whole-number `value` in [~d, ~d]" name min max) 400)
                  (progn (funcall write state (truncate v)) (current state)))))
          (lambda (state) (funcall write state declared-default) (current state)))))

(defun find-engine-control (name)
  "The table entry for NAME, or NIL."
  (find name (engine-controls) :key #'first :test #'string=))

(defun set-transitions-inhibited (state machine-id value)
  "Set the control for one machine, or for every machine when MACHINE-ID is NIL.

   Returns :MISSING when a named machine does not exist, so the route can answer
   404 rather than accepting a write that lands nowhere."
  (if machine-id
      (let ((machine (gethash machine-id (reality-state-machines state))))
        (if (null machine)
            :missing
            (progn (setf (machine-transitions-inhibited machine) value)
                   (transitions-inhibited-control state))))
      (progn
        (maphash (lambda (id machine)
                   (declare (ignore id))
                   (setf (machine-transitions-inhibited machine) value))
                 (reality-state-machines state))
        (transitions-inhibited-control state))))

(defun perceptual-simulation-state-json (state)
  "GET /api/perceptual-simulation/state: {\"state\": {...}}, as C++
   PerceptualSpaceRuntime::state_json and the Scala route (RealityEngine_CI#453).
   The fields used to be returned flat, so every consumer reading
   state.perceptualSpace saw nothing from this runtime."
  (obj "state"
       (obj "perceptualSpace" (perceptual-space-snapshot (reality-state-perceptual-space state))
            "currentStep" (or (reality-state-sim-current-step state) 0)
            "isRunning" (json-bool (reality-state-sim-running-p state))
            "machines" (vectorize
                        (mapcar #'machine-json
                                (machines-in-canonical-order (reality-state-machines state)))))))

;; ── Perceptual simulation (RealityEngine_LSP#141) ──────────────────────────
;; The configured-sequence simulation C++ PerceptualSpaceRuntime and the Scala
;; runtime implement: commit stores the buffered sequence, step applies
;; sequence[currentStep] to the configured region and runs the phases, and an
;; unconfigured simulation refuses to start or step. This runtime used to
;; discard the buffer at commit and step the current perceptual space, so a
;; harness driving a configured simulation got different evolution here.

(defun commit-perceptual-simulation (state)
  "POST /api/perceptual-simulation/configure/commit. As C++
   PerceptualSpaceRuntime::configure: the buffered vectors become the
   configured sequence and the runtime resets, so the walk starts at step 0.
   Returns :no-config when no inputRegion has been buffered: there is nowhere
   to write the sequence (RealityEngine_CI#489). It used to configure it on
   cell 0."
  (let ((sequence (coerce (reverse (reality-state-sim-buffer state)) 'vector))
        (region (reality-state-sim-buffered-region state)))
    (unless region
      (return-from commit-perceptual-simulation :no-config))
    (reset-reality-state state)
    (setf (reality-state-sim-sequence state) sequence
          (reality-state-sim-region state) region
          (reality-state-sim-delay state) (reality-state-sim-buffered-delay state)
          (reality-state-sim-max-steps state) (reality-state-sim-buffered-max-steps state)
          (reality-state-sim-configured-p state) t
          (reality-state-sim-buffer state) nil
          ;; A bound belongs to the sequence it was sent with; the next
          ;; configuration does not inherit it (Scala clears its buffered
          ;; config at commit for the same reason).
          (reality-state-sim-buffered-max-steps state) nil
          (reality-state-sim-buffered-region state) nil)
    state))

(defun start-perceptual-simulation (state)
  "POST /api/perceptual-simulation/start. Returns :not-configured when nothing
   has been committed; otherwise marks the run live and returns the new
   auto-play generation the route's loop is bound to (RealityEngine_CI#489)."
  (if (reality-state-sim-configured-p state)
      (progn
        (setf (reality-state-sim-running-p state) t)
        (setf (reality-state-sim-autoplay-generation state)
              (1+ (or (reality-state-sim-autoplay-generation state) 0))))
      :not-configured))

(defun autoplay-tick (state generation)
  "One auto-play step, on the actor. Returns the delay in ms before the next
   tick, or NIL when the loop should exit: a newer start took over, the run
   was stopped, reset or recommitted, or the walk is done."
  (when (and (eql generation (reality-state-sim-autoplay-generation state))
             (reality-state-sim-running-p state))
    (let ((step (step-perceptual-simulation state)))
      (and (not (member step '(:done :not-configured)))
           (reality-state-sim-running-p state)
           (max 1 (or (reality-state-sim-delay state) 100))))))

(defun start-perceptual-autoplay (actor generation)
  "Step the committed sequence every stepDelayMs while the run is live, as Scala
   did alone and the settled contract now requires of every runtime
   (RealityEngine_CI#489). Each step goes through the actor, so it is
   serialised with every route; the sleep happens off the actor."
  (bt:make-thread
   (lambda ()
     (loop
       (let ((delay (handler-case (actor-ask actor (lambda (state) (autoplay-tick state generation)))
                      (error () nil))))
         (unless delay (return))
         (sleep (/ delay 1000.0)))))
   :name "perceptual-simulation-autoplay"))

(defun step-perceptual-simulation (state)
  "POST /api/perceptual-simulation/step. Returns the step record, :done once the
   sequence or maxSteps is exhausted (which also stops the run), or
   :not-configured."
  (let ((current (or (reality-state-sim-current-step state) 0))
        (sequence (reality-state-sim-sequence state))
        (max-steps (reality-state-sim-max-steps state)))
    (cond
      ((not (reality-state-sim-configured-p state)) :not-configured)
      ((or (>= current (length sequence))
           (and max-steps (>= current max-steps)))
       (setf (reality-state-sim-running-p state) nil)
       :done)
      (t
       (let* ((vector (aref sequence current))
              (offset (region-offset (reality-state-sim-region state))))
         ;; space.update_region(offset, event): write the configured Reality Event at
         ;; the region and leave every other cell as the last step left it.
         (ensure-space-length state (+ offset (length vector)))
         (let ((space (reality-state-perceptual-space state)))
           (loop for value in vector
                 for i from offset
                 do (setf (aref space i) (coerce (or value 0) 'double-float))))
         ;; The space itself is the input, so process-perceptual-input steps it
         ;; in place rather than reseeding it.
         (let ((step (process-perceptual-input state (reality-state-perceptual-space state)
                                               :include-machine-results t
                                               :include-perceptual-space t)))
           (stamp-step-clock state step)
           (setf (reality-state-sim-current-step state) (1+ current))
           ;; A live run ends on the step that finishes the walk, not on the
           ;; call after, so isRunning reads false as soon as the last Reality Event
           ;; is applied, as Scala's runtime does (RealityEngine_CI#489).
           (when (and (reality-state-sim-running-p state)
                      (or (>= (1+ current) (length sequence))
                          (and max-steps (>= (1+ current) max-steps))))
             (setf (reality-state-sim-running-p state) nil))
           step))))))

;;; Clone and recycle, run on the actor thread. They answer (:respond STATUS
;;; BODY), which RESPOND turns into the HTTP response on the request thread:
;;; ERROR-RESPONSE reads HUNCHENTOOT:*REPLY*, which is unbound on the actor.
(defun clone-refusal (status message &rest extra)
  (let ((body (apply #'obj extra)))
    (setf (jget body "error") message)
    (list :respond status body)))

(defun resolve-machine-id (state key)
  "A route's :id is a machine id or its corpus name, percent-decoded (#972)."
  (let ((key (hunchentoot:url-decode key)))
    (cond ((gethash key (reality-state-machines state)) key)
          (t (loop for m being the hash-values of (reality-state-machines state)
                   when (equal (machine-name m) key) return (machine-id m))))))

(defun declared-digest (machine)
  "The machine's line hash in sha256/resident-declared-v1."
  (sha256-hex (jcs (or (machine-declared machine) (obj "name" (machine-name machine))))))

(defun prepare-redeployment (state key body)
  "POST /api/machines/:id/prepare: the new form, parsed, interned and checked
off the step path, held under its digest."
  (let* ((id (resolve-machine-id state key))
         (live (and id (gethash id (reality-state-machines state)))))
    (cond ((null live) (list :respond 404 (obj "error" "Machine not found")))
          ((machine-clone-of live) (clone-refused))
          ((not (jobject-p (jget body "form"))) (list :respond 400 (obj "error" "body needs a form")))
          (t
           (handler-case
               (let ((next (machine-from-json (jget body "form") id)))
                 (cond ((not (equal (machine-name next) (machine-name live)))
                        (list :respond 422 (obj "error" "a re-deployment keeps the machine's name")))
                       ((null (machine-mapping next))
                        (list :respond 400 (obj "error" "a re-deployed machine needs a perceptualMapping")))
                       (t
                        ;; The same notification cell as the live machine: the name is unchanged.
                        (add-notification state next)
                        (let ((digest (declared-digest next))
                              (held (gethash id (reality-state-prepared state))))
                          (unless (assoc digest held :test #'string=)
                            (setf (gethash id (reality-state-prepared state)) (append held (list (cons digest next)))))
                          (list :respond 200 (obj "success" t "machine" (machine-name live)
                                                  "from" (declared-digest live) "digest" digest))))))
             (ces-not-disjoint (c)
               (list :respond 422 (obj "error" (ces-not-disjoint-error c) "machine" (ces-not-disjoint-machine c)
                                       "events" (vectorize (ces-not-disjoint-events c)))))
             (error (e) (list :respond 400 (obj "error" (princ-to-string e)))))))))

(defun prepared-redeployments (state key)
  (let* ((id (resolve-machine-id state key))
         (live (and id (gethash id (reality-state-machines state)))))
    (if (null live)
        (list :respond 404 (obj "error" "Machine not found"))
        (list :respond 200 (obj "machine" (machine-name live) "id" id
                                "notificationCell" (let ((r (and (machine-notification-bus live) (machine-buses live)
                                                                 (gethash (machine-notification-bus live) (machine-buses live)))))
                                                     (if r (region-offset (car r)) +json-null+))
                                "live" (declared-digest live)
                                "prepared" (vectorize (mapcar #'car (gethash id (reality-state-prepared state)))))))))

(defun declared-sequence-forms (machine)
  "Sequence id -> its declared form in JCS."
  (let ((h (make-hash-table :test #'equal)))
    (dolist (sj (jarray-list (or (jget (or (machine-declared machine) (obj)) "sequences") (arr))))
      (setf (gethash (jstring sj "id" "") h) (jcs sj)))
    h))

(defun swap-redeployment (state key body)
  "POST /api/machines/:id/swap: synchronize the prepared form's activity with
the live machine by sequence and event id (new ones at rest), then replace the
machine in one assignment, on the actor, between steps."
  (let* ((id (resolve-machine-id state key))
         (live (and id (gethash id (reality-state-machines state))))
         (digest (jstring body "digest" "")))
    (cond ((null live) (list :respond 404 (obj "error" "Machine not found")))
          ((string= digest "") (list :respond 400 (obj "error" "body needs a digest")))
          (t
           (let* ((held (gethash id (reality-state-prepared state)))
                  (entry (assoc digest held :test #'string=)))
             (if (null entry)
                 (list :respond 409 (obj "error" (format nil "no prepared form ~a" digest)))
                 (let* ((next (cdr entry))
                        (from (declared-digest live))
                        (live-forms (declared-sequence-forms live))
                        (next-forms (declared-sequence-forms next))
                        (changed nil) (removed nil))
                   (setf (gethash id (reality-state-prepared state)) (remove entry held))
                   (maphash (lambda (sid form)
                              (let ((old (gethash sid live-forms)))
                                (when (and old (string/= old form)) (push sid changed))))
                            next-forms)
                   (maphash (lambda (sid form)
                              (declare (ignore form))
                              (unless (gethash sid next-forms) (push sid changed) (push sid removed)))
                            live-forms)
                   ;; Synchronize with the current internment.
                   (maphash (lambda (sid seq)
                              (let ((old-seq (gethash sid (machine-sequences live))))
                                (maphash (lambda (eid ev)
                                           (let ((old (and old-seq (gethash eid (sequence-vectors old-seq)))))
                                             (if old
                                                 (setf (reality-event-active-p ev) (reality-event-active-p old)
                                                       (reality-event-just-matched-p ev) (reality-event-just-matched-p old)
                                                       (reality-event-predecessor-chain ev) (reality-event-predecessor-chain old))
                                                 (setf (reality-event-active-p ev) (reality-event-initial-p ev)
                                                       (reality-event-just-matched-p ev) nil
                                                       (reality-event-predecessor-chain ev) nil))))
                                         (sequence-vectors seq))))
                            (machine-sequences next))
                   (setf (machine-source-file next) (machine-source-file live)
                         (machine-output-merge-locked next) (machine-output-merge-locked live))
                   (when (and (reality-state-klines state) (klt-capture (reality-state-klines state)))
                     (handler-case (kline-on-machine-redeployed (reality-state-klines state) (machine-name live) changed removed)
                       (error (e) (kline-failed state e))))
                   ;; The pointer swap: one assignment, on the actor, between steps.
                   (put-machine state next)
                   (let ((to (declared-digest next)))
                     (push (obj "machine" (machine-name next) "from" from "to" to)
                           (reality-state-pending-redeployed state))
                     (list :respond 200 (obj "success" t "machine" (machine-name next) "from" from "to" to))))))))))

(defun clone-refused ()
  "A clone changes only through recycle: PUT, PATCH or DELETE on one would leave
its block held by a machine that no longer exists."
  (clone-refusal 409 "a clone changes only through POST /api/engine/recycle/machine/:cloneId"))

(defun not-disjoint-response (c)
  "SURFACE_SPEC \"CESs are disjoint\": nothing is interned."
  (json-response (obj "error" (ces-not-disjoint-error c) "machine" (ces-not-disjoint-machine c)
                      "events" (vectorize (ces-not-disjoint-events c)))
                 422))

(defmacro refusing-not-disjoint (&body body)
  `(handler-case (progn ,@body)
     (ces-not-disjoint (c) (not-disjoint-response c))))

(defun respond (result)
  (destructuring-bind (tag status body) result
    (declare (ignore tag))
    (json-response body status)))

(defun replica-clone-in-state (state machine-id)
  "The replica clone (SURFACE_SPEC \"Replica clone: no asset, no envelope\";
RealityEngine_CI#935): MACHINE-ID cloned for another instance, a sandbox
replica. Nothing is registered, allocated or counted, and no cloneable gate
applies. The answer is the declared form exactly as the corpus fingerprint
hashes it (refresh-corpus-fingerprint), with its line hash."
  (let ((m (gethash machine-id (reality-state-machines state)))
        (instance (reality-state-engine-instance state)))
    (if (null m)
        (clone-refusal 404 "Machine not found")
        (let* ((declared (or (machine-declared m) (obj "name" (machine-name m))))
               (body (obj "replica" t
                          "machineId" machine-id
                          "engineInstance" (if (zerop (length instance)) +json-null+ instance)
                          "name" (machine-name m)
                          "sha256" (sha256-hex (jcs declared))
                          "declared" declared)))
          (when (machine-clone-of m)
            (let ((held (obj "assetId" (machine-asset-id m)
                             "envelopeId" (machine-envelope-id m)
                             "cloneOf" (machine-clone-of m)
                             "cloneId" machine-id))
                  (c (clone-space-find (reality-state-clone-space state) #'clone-clone-id machine-id)))
              (when c (setf (jget held "generation") (clone-generation c)))
              (setf (jget body "asset") held)))
          (list :respond 200 body)))))

(defun clone-machine-in-state (state machine-id asset envelope)
  (let* ((machines (reality-state-machines state))
         (space (reality-state-clone-space state))
         (instance (reality-state-engine-instance state))
         (template (gethash machine-id machines)))
    (cond
      ((null template) (clone-refusal 404 "Machine not found"))
      ((machine-clone-of template) (clone-refusal 400 "a clone is not cloneable" "reason" "clone"))
      (t
       (multiple-value-bind (ok reason n folded) (assess-cloneable template (bus-target-files machines))
         (declare (ignore n))
         (let ((held (clone-space-find space #'clone-envelope-id envelope)))
           (cond
             ((not ok) (clone-refusal 400 "machine is not cloneable" "reason" reason))
             ((zerop (length instance)) (clone-refusal 409 "engine launched without an INSTANCE_ID"))
             ((and held (equal (clone-machine-id held) machine-id)) (list :respond 200 (clone-json held)))
             (held (clone-refusal 409 (format nil "envelope ~a holds a clone of another machine" envelope)))
             ((>= (clone-space-live-of space machine-id) (clone-space-max-active space))
              (clone-refusal 409 "template is at clone.maxActive"))
             (t
              (let ((free (clone-space-lowest-free space)))
                (if (null free)
                    (clone-refusal 409 "the clone band has no free block")
                    (let* ((mapping (machine-mapping template))
                           (clone (make-clone :clone-id (format nil "~a.~a.~a" machine-id instance envelope)
                                              :machine-id machine-id :engine-instance instance
                                              :envelope-id envelope :asset-id asset
                                              :block free :generation (clone-space-generation space free)
                                              :input-length (region-length (mapping-input mapping))
                                              :output-length (region-length (mapping-output mapping))
                                              :fanout-length folded)))
                      (put-machine state (make-clone-machine template clone))
                      (clone-space-add space clone)
                      (list :respond 201 (clone-json clone)))))))))))))

(defun recycle-clone-in-state (state clone-id generation)
  (let* ((space (reality-state-clone-space state))
         (clone (clone-space-find space #'clone-clone-id clone-id)))
    (cond
      ((null clone) (clone-refusal 404 (format nil "No live clone ~a" clone-id)))
      ((/= generation (clone-generation clone))
       (clone-refusal 409 "generation is not the clone's" "generation" (clone-generation clone)))
      (t
       (unregister-compose-subscriptions state clone-id)
       (remhash clone-id (reality-state-machines state))
       (incf (reality-state-mapping-version state))
       (let ((next (clone-space-recycle space clone-id)))
         (list :respond 200 (obj "cloneId" clone-id "block" (clone-block-json clone) "generation" next)))))))

(defun demo-machine-response (state machine-name file-name display-name)
  "Locate a demo machine by name and return its full payload, or (:error . msg)
when absent (matches C++ demo_machine_response, RealityEngine_LSP#243)."
  (let ((machine (find machine-name (object-values-sorted (reality-state-machines state))
                       :key #'machine-name :test #'string=)))
    (unless machine
      (return-from demo-machine-response
        (cons :error (format nil "~a machine not found. Please ensure ~a is loaded."
                             display-name file-name))))
    (let* ((sequences (machine-sequence-list machine))
           (sequence-names (mapcar #'sequence-name sequences))
           (raw-meta (machine-metadata machine))
           (input-sequences (and (hash-table-p* raw-meta) (jget raw-meta "inputSequences")))
           (first-seq (and (jarray-p input-sequences)
                           (plusp (length input-sequences))
                           (elt input-sequences 0)))
           (events (and (hash-table-p* first-seq) (jget first-seq "events")))
           (input-vector-count (if (jarray-p events) (length events) 0))
           (metadata (make-hash-table :test #'equal)))
      (when (hash-table-p* raw-meta)
        (maphash (lambda (k v) (setf (gethash k metadata) v)) raw-meta))
      (setf (gethash "name" metadata) (machine-name machine)
            (gethash "description" metadata) (or (machine-description machine) "")
            (gethash "machineId" metadata) (machine-id machine)
            (gethash "totalSequences" metadata) (length sequences)
            (gethash "sequenceNames" metadata) (vectorize sequence-names)
            (gethash "totalInputVectors" metadata) input-vector-count)
      (obj "success" t
           "machine" (machine-json machine :full t)
           "metadata" metadata
           "sequencesLoaded" (length sequences)
           "inputVectorsLoaded" input-vector-count))))

(defun reality-routes (actor)
  ;; The ACS vote's policy and key (SURFACE_SPEC 1.7.0, RealityEngine_CI#1175),
  ;; read once, at the first vote: the instance UUID is the booted clock's.
  (let ((acs-voter nil) (acs-voter-error nil) (acs-voter-loaded nil) (acs-voter-lock (bt:make-lock "acs-voter")))
  (labels ((acs-voter ()
             (bt:with-lock-held (acs-voter-lock)
               (unless acs-voter-loaded
                 (multiple-value-setq (acs-voter acs-voter-error)
                   (acs-voter-from-env (actor-ask actor #'state-instance-uuid)))
                 (setf acs-voter-loaded t))
               (values acs-voter acs-voter-error)))
           (acs-vote-response (body)
             ;; A vote commits nothing: it never reaches the engine actor's state.
             (dolist (k '("vector" "sparseVector" "domainVectors"))
               (when (nth-value 1 (gethash k body))
                 (return-from acs-vote-response
                   (error-response (format nil "a vote (acsVote) carries no ~A" k) 400))))
             (multiple-value-bind (voter why) (acs-voter)
               (if (null voter)
                   (error-response (format nil "this instance cannot vote: ~A" why) 503)
                   (multiple-value-bind (verdict status message) (acs-vote voter (gethash "acsVote" body))
                     (if verdict
                         (json-response (obj "result" (obj "acsVerdict" verdict)))
                         (error-response message status))))))
           (state-json (fn)
             (json-response (actor-ask actor fn)))
           (clone-state-json (body fn)
             (let ((answer (actor-ask actor
                 (lambda (state)
                 (block guarded-step
                   (when (nth-value 1 (gethash "cloneGenerations" body))
                     (let* ((g (jget body "cloneGenerations"))
                            (live (clone-space-live (reality-state-clone-space state))))
                       (unless (hash-table-p g)
                         (return-from guarded-step (list :respond 400 (obj "error" "invalid clone generation snapshot"))))
                       (when (or (/= (hash-table-count g) (length live))
                                 (some (lambda (c) (let ((n (jget g (clone-clone-id c))))
                                     (not (and (realp n) (= n (clone-generation c)))))) live))
                         (return-from guarded-step (list :respond 409 (obj "error" "stale clone generation snapshot"))))))
                   (funcall fn state))))))
               (if (and (consp answer) (eq (car answer) :respond))
                   (json-response (third answer) (second answer))
                   (json-response answer)))))
    (list
     (make-route "GET" "/" (lambda (_ body query)
                             (declare (ignore _ body query))
                             (json-response (obj "name" "Reality Engine" "version" "0.1.0-lsp" "status" "running"))))
     (make-route "GET" "/api" (lambda (_ body query)
                                (declare (ignore _ body query))
                                (json-response (obj "name" "Reality Engine" "version" "0.1.0-lsp" "status" "running"))))
     (make-route "GET" "/api/health" (lambda (_ body query)
                                       (declare (ignore _ body query))
                                       ;; The K-line store's budget warnings, when there are
                                       ;; any (SURFACE_SPEC "The K-line store"), read from the
                                       ;; store's cache, never through the actor.
                                       (let* ((tr (ignore-errors (reality-state-klines (actor-state actor))))
                                              (w (and tr (kstore-cached-warnings (klt-store tr))))
                                              (body (obj "status" "healthy"
                                                         "timestamp" (now-ms)
                                                         "version" "0.1.0")))
                                         (when w (setf (gethash "warnings" body) (vectorize w)))
                                         (json-response body))))
     (make-route "GET" "/api/config" (lambda (_ body query)
                                       (declare (ignore _ body query))
                                       (state-json (lambda (state)
                                                     (config-object state)))))
     ;; Read-only downward (SURFACE_SPEC, "PUT /api/config/dimension is read-only
     ;; downward"; RealityEngine_CI#425).
     ;;
     ;; This SETF'd the state dimension unconditionally, so a caller could shrink
     ;; the perceptual space below what the resident corpus needs and the engine
     ;; would agree — machines mapped past the new width become unaddressable and
     ;; the route answers success. Of the three runtimes this was the only one
     ;; whose write took effect at all, which made it the only one that could do
     ;; damage: C++ assigned a seed member nothing reads and Scala assigned
     ;; nothing whatsoever.
     ;;
     ;; The floor is max(corpus requirement, current width). Refused rather than
     ;; clamped, and refused rather than accepted-and-ignored: answering success
     ;; for a write that did not take effect is indistinguishable from one that
     ;; did.
     (make-route "PUT" "/api/config/dimension"
                 (lambda (_ body query)
                   (declare (ignore _ body))
                   (let ((raw (gethash "dimension" query)))
                     (if (null raw)
                         ;; It defaulted to the current dimension, so a caller
                         ;; omitting the parameter was told a write had
                         ;; succeeded when none was requested.
                         (error-response "dimension query parameter is required" 400)
                         (let ((requested (parse-integer raw :junk-allowed t)))
                           (if (null requested)
                               (error-response "dimension must be an integer" 400)
                               ;; The decision runs inside the actor because it
                               ;; reads and writes state, and the refusal comes
                               ;; back as a value: `error-response` reads
                               ;; HUNCHENTOOT:*REPLY*, unbound on the actor
                               ;; thread, so the route converts it here.
                               (let ((result
                                       (actor-ask
                                        actor
                                        (lambda (state)
                                          (let* ((required (required-dimension state))
                                                 (current (reality-state-dimension state)))
                                            (if (< requested (max required current))
                                                (list :refused
                                                      (format nil "dimension ~a is below ~a; the perceptual space is read-only downward"
                                                              requested
                                                              (if (< requested required)
                                                                  (format nil "the ~a the resident corpus requires" required)
                                                                  (format nil "the ~a this engine already holds" current)))
                                                      400)
                                                (progn
                                                  (ensure-space-length state requested)
                                                  (obj "success" t
                                                       ;; The width the engine
                                                       ;; actually has, never the
                                                       ;; value asked for.
                                                       "dimension" (reality-state-dimension state)
                                                       "requiredDimension" required))))))))
                                 (if (and (consp result) (eq (first result) :refused))
                                     (error-response (second result) (third result))
                                     (json-response result)))))))))
     ;; SURFACE_SPEC.md § PUT /api/config/threshold (RealityEngine_CI#674,
     ;; RealityEngine_LSP#176). A missing parameter changes nothing and answers
     ;; the current value; a value that is not wholly a finite number is a 400
     ;; and changes nothing. It stored 0.5 for both, and read the value with
     ;; READ-FROM-STRING, which also evaluates reader syntax.
     (make-route "PUT" "/api/config/threshold" (lambda (_ body query)
                                                 (declare (ignore _ body))
                                                 (let* ((raw (gethash "threshold" query))
                                                        (given (and raw (plusp (length raw))))
                                                        (threshold (and given (parse-finite-number raw))))
                                                   (if (and given (null threshold))
                                                       (error-response "threshold must be a number" 400)
                                                       (state-json (lambda (state)
                                                                     (write-match-threshold state threshold)))))))
     ;; ── Vectors ──────────────────────────────────────────────────────────────
     (make-route "POST" "/api/vectors/search" (lambda (_ body query)
                                               (declare (ignore _ query))
                                               (state-json (lambda (state)
                                                             (let* ((query-vector (numbers-from-json (jget body "vector")))
                                                                    (limit (truncate (or (jnumber body "limit" 10) 10)))
                                                                    (threshold (jnumber body "threshold" nil))
                                                                    (rows nil))
                                                               (maphash
                                                                (lambda (_ vector-json)
                                                                  (declare (ignore _))
                                                                  (when (< (length rows) limit)
                                                                    ;; `elements` is the third branch, and the one that matters:
                                                                    ;; a document posted to /api/vectors usually carries its
                                                                    ;; numbers there, not in a top-level `vector` array. Without
                                                                    ;; it this scored against an empty list -- cosine 0 -- while
                                                                    ;; C++ (`searchable_vector_values`) and Scala
                                                                    ;; (`searchableValues`) both scored ~1.0 for the same
                                                                    ;; document and query. Surfaced by RealityEngine_CI#288 once
                                                                    ;; Scala stored documents and the three could be compared.
                                                                    ;; `numbers-from-json` already reads `value` out of array
                                                                    ;; entries that are objects, so `elements` needs no
                                                                    ;; special-casing beyond being looked at.
                                                                    (let ((score (cosine query-vector (numbers-from-json (or (jget vector-json "vector")
                                                                                                                             (jget vector-json "values")
                                                                                                                             (jget vector-json "elements")
                                                                                                                             (arr))))))
                                                                      (when (or (null threshold) (>= score threshold))
                                                                        (push (obj "vector" vector-json "score" score) rows)))))
                                                                (reality-state-vector-store state))
                                                               (obj "results" (vectorize (nreverse rows))))))))
     (make-route "POST" "/api/vectors" (lambda (_ body query)
                                        (declare (ignore _ query))
                                        (state-json (lambda (state)
                                                      (let ((id (or (jstring body "id" nil) (make-id "vector"))))
                                                        (setf (jget body "id") id
                                                              (gethash id (reality-state-vector-store state)) body)
                                                        (obj "success" t "vector" body))))))
     ;; Reads this runtime's own store. Vector ids are engine-scoped -- a
     ;; document posted here exists here and on no other engine -- so 404 means
     ;; "this engine does not hold it", which is the only thing this engine can
     ;; honestly say about an id. This used to answer 200 with a fixed message
     ;; for every id, including ids that existed nowhere, so a caller read
     ;; "not found" as "found" (RealityEngine_CI#397).
     ;;
     ;; Internal surface. External callers reach it through the Manager's
     ;; engine-qualified route, /api/engines/:id/vectors/:vid, so that an id is
     ;; always used in the context of the engine that minted it.
     (make-route "GET" "/api/vectors/:id" (lambda (params body query)
                                           (declare (ignore body query))
                                           ;; actor-ask to pull the document out, then decide the
                                           ;; response OUT HERE. `state-json` always wraps its result
                                           ;; as a 200 body, so returning an `error-response` from
                                           ;; inside it yields a 500 with HUNCHENTOOT:*REPLY* unbound
                                           ;; rather than a 404. Same shape as GET /api/sequences/:id.
                                           (let ((doc (actor-ask actor
                                                                 (lambda (state)
                                                                   (gethash (gethash "id" params)
                                                                            (reality-state-vector-store state))))))
                                             (if doc
                                                 (json-response (obj "vector" doc))
                                                 (error-response "Vector not found" 404)))))
     (make-route "DELETE" "/api/vectors/:id" (lambda (params body query)
                                              (declare (ignore body query))
                                              (state-json (lambda (state)
                                                            (remhash (gethash "id" params) (reality-state-vector-store state))
                                                            (obj "success" t "id" (gethash "id" params))))))
     (make-route "GET" "/api/engine/stats" (lambda (_ body query)
                                             (declare (ignore _ body query))
                                             (state-json (lambda (state) (obj "stats" (stats-json state))))))
     ;; JSON runtime stats — same payload as /api/engine/stats plus a
     ;; domainWorkerPool marker.  Kept for parity with the older route table.
     (make-route "GET" "/api/runtime/metrics" (lambda (_ body query)
                                               (declare (ignore _ body query))
                                               (state-json (lambda (state)
                                                             (obj "stats" (stats-json state)
                                                                  "domainWorkerPool" (obj "semantics" "actor-mailbox"))))))
     ;; Prometheus text-format exposition.  Metric names + labels match AI's
     ;; /api/metrics so a single Prometheus scrape config covers all three
     ;; runtimes.  Every line carries runtime="lsp" for cross-runtime filtering.
     (make-route "GET" "/api/metrics" (lambda (_ body query)
                                       (declare (ignore _ body query))
                                       (text-response
                                        (actor-ask actor (lambda (state) (prometheus-text-of state "lsp")))
                                        200
                                        "text/plain; version=0.0.4; charset=utf-8")))
     ;; The flat view of the same state /api/engine/config enumerates. Two views,
     ;; one store — a runtime holding two copies that can disagree does not
     ;; conform (SURFACE_SPEC.md).
     (make-route "GET" "/api/runtime/options" (lambda (_ body query)
                                                (declare (ignore _ body query))
                                                (state-json #'runtime-options-json)))
     ;; This handler used to set includeMachineResults and includePerceptualSpace
     ;; and then echo includeActiveRegions back unchanged, so a PATCH asking for
     ;; includeActiveRegions:false answered 200 with the old value and nothing
     ;; recorded the refusal. Writing through the control table removes the
     ;; possibility: a field this runtime does not carry is not silently
     ;; dropped, it is absent from the table and therefore absent from the
     ;; response.
     (make-route "PATCH" "/api/runtime/options" (lambda (_ body query)
                                                   (declare (ignore _ query))
                                                   (state-json
                                                    (lambda (state)
                                                      (dolist (control (engine-controls))
                                                        (let ((name (first control)))
                                                          (when (and (string/= name "transitionsInhibited")
                                                                     (not (eq (jget body name :missing) :missing)))
                                                            (funcall (fourth control) state
                                                                     (obj "value" (jget body name))))))
                                                      (runtime-options-json state)))))
     (make-route "GET" "/api/runtime/vector-space" (lambda (_ body query)
                                                     (declare (ignore _ body query))
                                                     (state-json (lambda (state)
                                                                   (obj "dimension" (reality-state-dimension state)
                                                                        "requiredDimension" (required-dimension state)
                                                                        "encoding" "dense-float64-clamped-0-1"
                                                                        "mappingVersion" (reality-state-mapping-version state)
                                                                        "eventBusSubscriptionCount" (event-bus-subscription-count state)))))
     (make-route "GET" "/api/runtime/storage-footprint" (lambda (_ body query)
                                                          (declare (ignore _ body query))
                                                          (state-json #'storage-footprint-json)))
     (make-route "GET" "/api/governance/route" (lambda (_ body query)
                                                 (declare (ignore _ body))
                                                 (let ((machine-id (gethash "machineId" query))
                                                       (sequence-id (gethash "sequenceId" query))
                                                       (values-text (gethash "values" query)))
                                                   (cond
                                                     ((or (null machine-id) (null sequence-id) (null values-text))
                                                      (error-response "machineId, sequenceId, and values query parameters are required" 400))
                                                     (t
                                                      (let ((result (actor-ask actor
                                                                               (lambda (state)
                                                                                 (let ((machine (gethash machine-id (reality-state-machines state))))
                                                                                   (cond
                                                                                     ((null machine) :missing)
                                                                                     (t (resolve-governance machine sequence-id
                                                                                                            (parse-comma-values values-text)))))))))
                                                        (cond
                                                          ((eq result :missing)
                                                           (error-response (format nil "Machine not found: ~a" machine-id) 404))
                                                          ((null result)
                                                           (error-response
                                                            (format nil "No triggerConfig rule matches (sequenceId=~a, values=~a)"
                                                                    sequence-id values-text)
                                                            404))
                                                          (t
                                                           (json-response (obj "success" t "decision" result))))))))))
     ;; clearAudit -- opt-in, default NIL (SURFACE_SPEC.md "Already-settled
     ;; instances", 2026-09-12).  Absent or false, the re:SequenceObservation
     ;; ring buffer SURVIVES the reset, which is what every runtime already did,
     ;; so the default changes nothing: the audit trail is evidence, and a
     ;; rewind of run state is not a reason to discard it.
     ;;
     ;; Read from the query string or the JSON body, because the resets are
     ;; called both ways across the harness and a caller should not have to know
     ;; which.
     (make-route "POST" "/api/engine/reset"
                 (lambda (_ body query)
                   (declare (ignore _))
                   (let* ((q (and query (jget query "clearAudit")))
                          (b (and body (jget body "clearAudit")))
                          (clear-audit (or (eq q t) (equal q "true") (equal q "1")
                                           (eq b t) (equal b "true"))))
                     (state-json (lambda (state)
                                   (reset-reality-state state)
                                   (when clear-audit
                                     (setf (reality-state-semantic-audit state) nil))
                                   (obj "success" t
                                        "auditCleared" (if clear-audit t :false)))))))
     ;; Domain fail-safe vector (s_safe, GOV-R25; SURFACE_SPEC.md).
     (make-route "GET" "/api/engine/failsafe"
                 (lambda (_ body query)
                   (declare (ignore _ body query))
                   (state-json (lambda (state) (failsafe-json state)))))
     (make-route "PUT" "/api/engine/failsafe"
                 (lambda (_ body query)
                   (declare (ignore _ query))
                   (respond
                    (actor-ask actor
                               (lambda (state)
                                 (multiple-value-bind (status out)
                                     (set-failsafe-in-state state body)
                                   (list :respond status out)))))))
     (make-route "POST" "/api/engine/failsafe/activate"
                 (lambda (_ body query)
                   (declare (ignore _ query))
                   (respond
                    (actor-ask actor
                               (lambda (state)
                                 (multiple-value-bind (status out)
                                     (activate-failsafe-in-state state body)
                                   (list :respond status out)))))))
     (make-route "POST" "/api/engine/failsafe/release"
                 (lambda (_ body query)
                   (declare (ignore _ body query))
                   (state-json (lambda (state)
                                 (failsafe-reset-active state)
                                 (failsafe-json state)))))
     ;; ── Clone and recycle (SURFACE_SPEC.md, "Cloneable machines") ─────────
     ;;
     ;; One clone per dispatch envelope, at the template's initial state, in the
     ;; lowest free 64-cell block of the clone band. The checks run in the
     ;; specification's order, so the voting engines refuse a request alike.
     (make-route "POST" "/api/engine/clone/machine/:machineId"
                 (lambda (params body query)
                   (declare (ignore body))
                   (let ((machine-id (percent-decode (gethash "machineId" params)))
                         (asset (gethash "asset" query))
                         (envelope (gethash "envelope" query)))
                     (let ((no-asset (or (null asset) (zerop (length asset))))
                           (no-envelope (or (null envelope) (zerop (length envelope)))))
                       (cond
                         ;; Neither driver: a replica clone (CI#935).
                         ((and no-asset no-envelope)
                          (respond (actor-ask actor (lambda (state) (replica-clone-in-state state machine-id)))))
                         ((or no-asset no-envelope)
                          (error-response "asset and envelope go together: give both, or neither for a replica clone" 400))
                         (t
                          (respond
                           (actor-ask actor
                                      (lambda (state)
                                        (clone-machine-in-state state machine-id asset envelope))))))))))
     (make-route "POST" "/api/engine/recycle/machine/:cloneId"
                 (lambda (params body query)
                   (declare (ignore body))
                   (let* ((clone-id (percent-decode (gethash "cloneId" params)))
                          (raw (gethash "generation" query))
                          (generation (and raw (plusp (length raw)) (<= (length raw) 18)
                                           (every (lambda (c) (or (digit-char-p c) (char= c #\-))) raw)
                                           (ignore-errors (parse-integer raw)))))
                     (if (null generation)
                         (error-response "generation is required, as an integer" 400)
                         (respond
                          (actor-ask actor
                                     (lambda (state)
                                       (recycle-clone-in-state state clone-id generation))))))))
     (make-route "GET" "/api/engine/clones"
                 (lambda (_ body query)
                   (declare (ignore _ body query))
                   (state-json (lambda (state)
                                 (obj "clones" (vectorize (mapcar #'clone-json
                                                                  (clone-space-live (reality-state-clone-space state)))))))))
     (make-route "POST" "/api/engine/process" (lambda (_ body query)
                                                (declare (ignore _ query))
                                                (if (and (hash-table-p body) (nth-value 1 (gethash "acsVote" body)))
                                                    (acs-vote-response body)
                                                (state-json (lambda (state)
                                                              ;; Map across MACHINES, in parallel, over one atomic
                                                              ;; collection of the active Reality Event space
                                                              ;; (SURFACE_SPEC.md, "POST /api/engine/process";
                                                              ;; RealityEngine_CI#254).
                                                              ;;
                                                              ;; This was a `maphash`, which had two defects and not
                                                              ;; one: it is serial, and its order is unspecified. The
                                                              ;; snapshot fixes both — it is the unit a worker can be
                                                              ;; handed, and it is sorted by machine id, so `pmap`
                                                              ;; returns results in a canonical order rather than in
                                                              ;; completion order.
                                                              ;;
                                                              ;; Safe to fan out because machines are independent at
                                                              ;; this boundary: `process-machine-input` touches only
                                                              ;; its own machine's sequences. The one piece of shared
                                                              ;; mutable state it reaches is `*random-state*` via
                                                              ;; `make-id`, and each kernel worker is given its own —
                                                              ;; see `ensure-kernel`.
                                                              ;; A Universal Reality Event is decomposed; anything else
                                                              ;; is applied whole. Length decides, against the declared
                                                              ;; dimension (SURFACE_SPEC.md). The route used to hand the
                                                              ;; raw vector to every machine, so a universal event met a
                                                              ;; machine whose input region is a handful of cells,
                                                              ;; matched nothing, and returned a well-formed empty
                                                              ;; result (RealityEngine_CI#267).
                                                              (let* ((input (numbers-from-json (jget body "vector")))
                                                                     (universal (= (length input)
                                                                                   (reality-state-dimension state)))
                                                                     (snapshot (machine-snapshot (reality-state-machines state)))
                                                                     (results (pmap-machines
                                                                               (lambda (machine)
                                                                                 (process-machine-input
                                                                                  machine
                                                                                  (if universal
                                                                                      (machine-slice machine input)
                                                                                      input)))
                                                                               snapshot))
                                                                     (outputs (loop for r in results
                                                                                    for out = (transition-result-machine-output r)
                                                                                    for merged = (transition-result-merged-output r)
                                                                                    when out collect
                                                                                      (let ((entry (output-vector-json out)))
                                                                                        (setf (jget entry "mergedOutput")
                                                                                              (if merged (vectorize merged) +json-null+))
                                                                                        entry))))
                                                                (let ((result (obj "inputEvent" (vectorize input)
                                                                                   "timestamp" (now-ms)
                                                                                   "outputs" (vectorize outputs))))
                                                                  (record-engine-history state (obj "type" "engine-process" "result" result))
                                                                  (obj "result" result))))))))
     ;; ── /api/engine/config — one pathway for every runtime control ─────
     ;;
     ;; SURFACE_SPEC.md, "/api/engine/config". The control's name, scope and
     ;; default come from that document, not from here: three runtimes each
     ;; choosing a reasonable value is how historyLimit became 256/250/1000.
     (make-route "GET" "/api/engine/config" (lambda (_ body query)
                                              (declare (ignore _ body query))
                                              (json-response
                                               (actor-ask actor
                                                          (lambda (state)
                                                            (obj "controls"
                                                                 (vectorize
                                                                  (mapcar (lambda (c) (funcall (third c) state))
                                                                          (engine-controls)))))))))
     (make-route "GET" "/api/engine/config/:control" (lambda (params body query)
                                                       (declare (ignore body query))
                                                       (let* ((name (gethash "control" params))
                                                              (control (find-engine-control name)))
                                                         (if (null control)
                                                             (error-response (format nil "Unknown control: ~a" name) 404)
                                                             (json-response
                                                              (actor-ask actor (third control)))))))
     ;; The write path decides outside the actor closure. `error-response` reads
     ;; HUNCHENTOOT:*REPLY*, which is unbound on the actor thread, so the closure
     ;; returns a refusal as values and the route turns it into a response here.
     (make-route "PUT" "/api/engine/config/:control" (lambda (params body query)
                                                       (declare (ignore query))
                                                       (let* ((name (gethash "control" params))
                                                              (control (find-engine-control name)))
                                                         (if (null control)
                                                             (error-response (format nil "Unknown control: ~a" name) 404)
                                                             (let ((result (actor-ask actor
                                                                                       (lambda (state)
                                                                                         (funcall (fourth control) state body)))))
                                                               (if (and (consp result) (eq (first result) :refused))
                                                                   (error-response (second result) (third result))
                                                                   (json-response result)))))))
     (make-route "DELETE" "/api/engine/config/:control" (lambda (params body query)
                                                          (declare (ignore body query))
                                                          (let* ((name (gethash "control" params))
                                                                 (control (find-engine-control name)))
                                                            (if (null control)
                                                                (error-response (format nil "Unknown control: ~a" name) 404)
                                                                ;; "Restore the declared default", not "remove the
                                                                ;; control" — controls are fixed by the specification.
                                                                (json-response
                                                                 (actor-ask actor (fifth control)))))))
     (make-route "GET" "/api/engine/history" (lambda (_ body query)
                                               (declare (ignore _ body query))
                                               (state-json (lambda (state) (obj "history" (vectorize (reality-state-engine-history state)))))))
     ;; Trajectory histories — SURFACE_SPEC.md, "Trajectory histories".
     (make-route "GET" "/api/engine/osre-history" (lambda (_ body query)
                                                    (declare (ignore _ body))
                                                    (state-json (lambda (state)
                                                                  (obj "history" (trajectory-window
                                                                                  (reality-state-osre-history state)
                                                                                  (or (parse-integer (or (gethash "from" query) "0") :junk-allowed t) 0)
                                                                                  (parse-integer (or (gethash "limit" query) "0") :junk-allowed t)))))))
     (make-route "GET" "/api/engine/isre-history" (lambda (_ body query)
                                                    (declare (ignore _ body))
                                                    (state-json (lambda (state)
                                                                  (obj "history" (trajectory-window
                                                                                  (reality-state-isre-history state)
                                                                                  (or (parse-integer (or (gethash "from" query) "0") :junk-allowed t) 0)
                                                                                  (parse-integer (or (gethash "limit" query) "0") :junk-allowed t)))))))
     ;; The step completion point (RealityEngine_CI#375, SURFACE_SPEC.md
     ;; "Step completion"): the (ISRE, OSRE) pair for step n, waiting up to
     ;; timeoutMs for it. The wait is on this request's thread, on the step
     ;; signal's condition variable — never in the actor, which must stay free
     ;; to run the step being waited for — and the pair is then read from the
     ;; actor, where it was committed in one action.
     (make-route "GET" "/api/engine/steps/:n/pair"
                 (lambda (params body query)
                   (declare (ignore body))
                   (let ((n (parse-integer (or (gethash "n" params) "") :junk-allowed t))
                         (timeout-ms (let ((raw (and (hash-table-p* query) (gethash "timeoutMs" query))))
                                       (if raw (parse-integer raw :junk-allowed t) +step-pair-default-timeout-ms+))))
                     (cond
                       ((or (null n) (< n 0))
                        (error-response "step must be a non-negative integer" 400))
                       ((or (null timeout-ms) (< timeout-ms 0) (> timeout-ms +step-pair-max-timeout-ms+))
                        (error-response (format nil "timeoutMs must be an integer in [0, ~d]"
                                                +step-pair-max-timeout-ms+)
                                        400))
                       ((not (await-step-completed (actor-state actor) n timeout-ms))
                        (error-response (format nil "step ~d not resolved within ~d ms" n timeout-ms) 408))
                       (t
                        (let ((pair (actor-ask actor
                                               (lambda (state)
                                                 (flet ((entry (history)
                                                          (find n history :key (lambda (e) (jnumber e "stepNumber" 0)))))
                                                   (let ((isre (entry (reality-state-isre-history state)))
                                                         (osre (entry (reality-state-osre-history state))))
                                                     (and isre osre (obj "stepNumber" n "isre" isre "osre" osre))))))))
                          (if pair
                              (json-response pair)
                              (error-response (format nil "step ~d is no longer retained" n) 410))))))))
     (make-route "GET" "/api/engine/active" (lambda (_ body query)
                                              (declare (ignore _ body query))
                                              (state-json (lambda (state) (obj "activeEvents" (active-vectors-json state))))))
     (make-route "GET" "/api/machines" (lambda (_ body query)
                                         (declare (ignore _ body))
                                         (let ((summary-p (and (hash-table-p* query)
                                                               (member (gethash "summary" query)
                                                                       '("true" "1") :test #'string=))))
                                           (state-json (lambda (state)
                                                         (obj "machines" (vectorize
                                                                          (mapcar (if summary-p
                                                                                      #'machine-summary-json
                                                                                      #'machine-json)
                                                                                  (machines-in-canonical-order (reality-state-machines state))))))))))
     (make-route "GET" "/api/buses/semantic" (lambda (_ body query)
                                                     (declare (ignore _ body query))
                                                     (handler-case
                                                         (state-json #'semantic-bus-registry-json)
                                                       (error (e)
                                                         (error-response (format nil "semantic bus registry unavailable: ~a" e) 404)))))
     (make-route "GET" "/api/buses/semantic/:id" (lambda (params body query)
                                                         (declare (ignore body query))
                                                         (handler-case
                                                             (let* ((registry (actor-ask actor #'semantic-bus-registry-json))
                                                                    (bus (find-semantic-bus-json registry (gethash "id" params))))
                                                               (if bus
                                                                   (json-response (obj "bus" bus))
                                                                   (error-response "Semantic bus not found" 404)))
                                                           (error (e)
                                                             (error-response (format nil "semantic bus registry unavailable: ~a" e) 404)))))
     ;; Semantic audit trail (SEMANTIC_AUDIT_CONTRACT.md, milestone M5):
     ;; re:SequenceObservation records emitted while machines process input,
     ;; IRI-enriched from the corpus semantics manifest at read time.
     (make-route "GET" "/api/audit/semantics" (lambda (_ body query)
                                                (declare (ignore _ body))
                                                (let ((limit (or (ignore-errors
                                                                   (parse-integer (or (gethash "limit" query) "100")))
                                                                 100)))
                                                  (json-response
                                                   (actor-ask actor
                                                              (lambda (state)
                                                                (semantic-audit-json state limit)))))))
     ;; OWL semantic identity (roadmap M4): IRI + ABox content hash from the
     ;; corpus semantics/abox-manifest.json, keyed by machine name. Contract
     ;; mirrors the C++, Scala, and TypeScript engines.
     (make-route "GET" "/api/machines/semantics/:name" (lambda (params body query)
                                                         (declare (ignore body query))
                                                         (handler-case
                                                             (let ((manifest (actor-ask actor #'semantics-manifest-json))
                                                                   (name (percent-decode (gethash "name" params))))
                                                               (multiple-value-bind (key entry) (find-semantics-entry manifest name)
                                                                 (if entry
                                                                     (json-response (obj "name" name
                                                                                         "machineKey" key
                                                                                         "semanticsIri" (jstring entry "iri" +json-null+)
                                                                                         "semanticsHash" (jstring entry "sha256" +json-null+)
                                                                                         "sourceFile" (jstring entry "sourceFile" +json-null+)
                                                                                         "ontology" (jstring manifest "ontology" +json-null+)))
                                                                     (error-response (format nil "No semantics manifest entry for machine: ~a" name) 404))))
                                                           (error (e)
                                                             (error-response (format nil "semantics manifest unavailable: ~a" e) 404)))))
     ;; Cloneable machines (SURFACE_SPEC.md, "Cloneable machines"). Registered
     ;; ahead of /api/machines/:id: routes match in registration order, and
     ;; "cloneable" would otherwise be read as a machine id. Assessed on every
     ;; read against the machines registered now — the specification's
     ;; reassessment after every POST, PUT and DELETE.
     (make-route "GET" "/api/machines/cloneable" (lambda (_ body query)
                                                   (declare (ignore _ body query))
                                                   (state-json (lambda (state)
                                                                 (cloneable-listing-json (reality-state-machines state))))))
     (make-route "GET" "/api/machines/:id" (lambda (params body query)
                                             (declare (ignore body query))
                                             ;; Same empty-LET defect as the other machines/:id
                                             ;; handler above (#42).
                                             (let ((machine (actor-ask actor (lambda (state)
                                                                               (gethash (gethash "id" params)
                                                                                        (reality-state-machines state))))))
                                               (if machine
                                                   (json-response (obj "machine" (machine-json machine :full t)))
                                                   (error-response "Machine not found" 404)))))
     ;; Always ingests. A resident name is versioned and reallocated rather than
     ;; rejected or replaced (SURFACE_SPEC, "POST /api/machines always ingests";
     ;; RealityEngine_CI#357). The reply carries the machine AS INGESTED —
     ;; versioned name, minted id, allocated regions — plus `versioned`, because
     ;; a caller has no other way to learn what it received.
     (make-route "POST" "/api/machines" (lambda (_ body query)
                                          (declare (ignore _ query))
                                          (refusing-not-disjoint (state-json (lambda (state)
                                                        ;; A declared id is kept only when no resident machine holds
                                                        ;; it (SURFACE_SPEC, "POST /api/machines keeps a declared id";
                                                        ;; owner decision 2026-10-18). Reusing a held one made PUT-MACHINE
                                                        ;; replace the resident machine with the versioned copy, which the
                                                        ;; route promises never to do; a held id is minted instead.
                                                        (let* ((root (if (jobject-p (jget body "machine")) (jget body "machine") body))
                                                               (declared (jstring root "id" nil))
                                                               (held (and declared (gethash declared (reality-state-machines state))))
                                                               (machine (machine-from-json body (when held (make-id "machine"))))
                                                               (versioned (version-on-conflict state machine)))
                                                          (put-machine state machine)
                                                          (obj "success" t
                                                               "versioned" (json-bool versioned)
                                                               "machine" (machine-json machine :full t))))))))
     (make-route "PUT" "/api/machines/:id" (lambda (params body query)
                                             (declare (ignore query))
                                             (refusing-not-disjoint (respond (actor-ask actor
                                                         (lambda (state)
                                                           (let* ((id (gethash "id" params))
                                                                  (old (gethash id (reality-state-machines state))))
                                                             (if (and old (machine-clone-of old))
                                                                 (clone-refused)
                                                                 (let ((machine (machine-from-json body id)))
                                                                   ;; A replaced corpus machine keeps its file.
                                                                   (when old (setf (machine-source-file machine) (machine-source-file old)))
                                                                   (put-machine state machine)
                                                                   (list :respond 200 (obj "success" t "machine" (machine-json machine :full t))))))))))))
     (make-route "PATCH" "/api/machines/:id" (lambda (params body query)
                                               (declare (ignore query))
                                               (let ((result (actor-ask actor
                                                                        (lambda (state)
                                                                         (block patch-machine
                                                                          (let ((machine (gethash (gethash "id" params)
                                                                                                  (reality-state-machines state))))
                                                                            (when (and machine (machine-clone-of machine))
                                                                              (return-from patch-machine (clone-refused)))
                                                                            (when machine
                                                                              (when (jstring body "name" nil)
                                                                                (setf (machine-name machine) (jstring body "name" nil)))
                                                                              (when (jstring body "description" nil)
                                                                                (setf (machine-description machine) (jstring body "description" nil)))
                                                                              (when (jobject-p (jget body "metadata"))
                                                                                (let ((existing (or (machine-metadata machine) (obj))))
                                                                                  (maphash (lambda (k v) (setf (gethash k existing) v))
                                                                                           (jget body "metadata"))
                                                                                  (setf (machine-metadata machine) existing)))
                                                                              (put-machine state machine)
                                                                              (obj "success" t "machine" (machine-json machine :full t)))))))))
                                                 (cond ((and (consp result) (eq (first result) :respond)) (respond result))
                                                       (result (json-response result))
                                                       (t (error-response "Machine not found" 404))))))
     ;; Re-deployment (SURFACE_SPEC "Re-deployment", #972).
     (make-route "POST" "/api/machines/:id/prepare" (lambda (params body query)
                                                      (declare (ignore query))
                                                      (respond (actor-ask actor (lambda (state) (prepare-redeployment state (gethash "id" params) body))))))
     (make-route "GET" "/api/machines/:id/prepared" (lambda (params body query)
                                                      (declare (ignore body query))
                                                      (respond (actor-ask actor (lambda (state) (prepared-redeployments state (gethash "id" params)))))))
     (make-route "POST" "/api/machines/:id/swap" (lambda (params body query)
                                                   (declare (ignore query))
                                                   (respond (actor-ask actor (lambda (state) (swap-redeployment state (gethash "id" params) body))))))
     (make-route "DELETE" "/api/machines/:id" (lambda (params body query)
                                               (declare (ignore body query))
                                               (respond (actor-ask actor
                                                         (lambda (state)
                                                           (let ((existing (gethash (gethash "id" params) (reality-state-machines state))))
                                                             (if (and existing (machine-clone-of existing))
                                                                 (clone-refused)
                                                                 (progn
                                                                   (when (and existing (reality-state-klines state))
                                                                     (handler-case (kline-on-machine-removed (reality-state-klines state)
                                                                                                             (machine-name existing))
                                                                       (error (e) (kline-failed state e))))
                                                                   (unregister-compose-subscriptions state (gethash "id" params))
                                                                   (let ((removed (remhash (gethash "id" params)
                                                                                           (reality-state-machines state))))
                                                                     (when removed
                                                                       (incf (reality-state-mapping-version state)))
                                                                     (list :respond 200 (obj "success" (json-bool removed))))))))))))
     (make-route "POST" "/api/machines/:id/process-universal" (lambda (params body query)
                                                               (declare (ignore query))
                                                               (let ((result (actor-ask actor
                                                                                        (lambda (state)
                                                                                          (let ((machine (gethash (gethash "id" params)
                                                                                                                  (reality-state-machines state))))
                                                                                            (when (and machine (machine-mapping machine))
                                                                                              (transition-result-json
                                                                                               (process-machine-input machine
                                                                                                                      (extract-region
                                                                                                                       (numbers-from-json (jget body "universalInputSpace"))
                                                                                                                       (mapping-input (machine-mapping machine)))))))))))
                                                                 (if result (json-response result) (error-response "Machine not found" 404)))))
     (make-route "POST" "/api/machines/process-universal/all" (lambda (_ body query)
                                                               (declare (ignore _ query))
                                                               (state-json (lambda (state)
                                                                             (let ((universal (numbers-from-json (jget body "universalInputSpace")))
                                                                                   (results (make-hash-table :test #'equal)))
                                                                               (maphash (lambda (id machine)
                                                                                          (when (machine-mapping machine)
                                                                                            (setf (gethash id results)
                                                                                                  (transition-result-json
                                                                                                   (process-machine-input machine
                                                                                                                          (extract-region universal
                                                                                                                                          (mapping-input (machine-mapping machine))))))))
                                                                                        (reality-state-machines state))
                                                                               (obj "results" results))))))
     (make-route "POST" "/api/machines/:id/whatif" (lambda (params body query)
                                                    (declare (ignore query))
                                                    (let ((result (actor-ask actor
                                                                             (lambda (state)
                                                                               (let ((machine (gethash (gethash "id" params)
                                                                                                       (reality-state-machines state))))
                                                                                 (when machine
                                                                                   (transition-result-json
                                                                                    (process-machine-input
                                                                                     (machine-from-json (machine-json machine :full t) nil :warn nil)
                                                                                     (numbers-from-json (jget body "inputEvent"))))))))))
                                                      (if result (json-response result) (error-response "Machine not found" 404)))))
     (make-route "POST" "/api/machines/:id/whatif-universal" (lambda (params body query)
                                                              (declare (ignore query))
                                                              (let ((result (actor-ask actor
                                                                                       (lambda (state)
                                                                                         (let ((machine (gethash (gethash "id" params)
                                                                                                                 (reality-state-machines state))))
                                                                                           (when (and machine (machine-mapping machine))
                                                                                             (let* ((copy (machine-from-json (machine-json machine :full t) nil :warn nil))
                                                                                                    (input (extract-region
                                                                                                            (numbers-from-json (jget body "universalInputSpace"))
                                                                                                            (mapping-input (machine-mapping copy)))))
                                                                                               (transition-result-json (process-machine-input copy input)))))))))
                                                                (if result (json-response result) (error-response "Machine not found" 404)))))
     (make-route "GET" "/api/machines/json/list" (lambda (_ body query)
                                                  (declare (ignore _ body query))
                                                  (state-json (lambda (state)
                                                                (obj "machines" (vectorize (machine-json-list-rows
                                                                                            (reality-state-machine-dir state)
                                                                                            (ignore-errors (jget (semantics-manifest-json state) "machines")))))))))
     (make-route "GET" "/api/machines/json/:name" (lambda (params body query)
                                                   (declare (ignore body query))
                                                   (handler-case
                                                       (state-json (lambda (state)
                                                                     (let* ((name (gethash "name" params))
                                                                            (path (resolve-machine-json-path (reality-state-machine-dir state) name))
                                                                            (machine (load-machine-from-file path)))
                                                                       (put-machine state machine)
                                                                       ;; The full form, as GET /api/machines/:id serves
                                                                       ;; it; with machineJsonSummary on, the list form,
                                                                       ;; as GET /api/machines lists it (CI#886).
                                                                       (obj "success" t
                                                                            "machine" (machine-json machine :full (not (reality-state-machine-json-summary-p state)))
                                                                            "message" "Machine loaded successfully"))))
                                                     (ces-not-disjoint (c) (not-disjoint-response c))
                                                     (error (c) (error-response (princ-to-string c) 404)))))
     (make-route "POST" "/api/machines/json/import" (lambda (_ body query)
                                                     (declare (ignore _ query))
                                                     (refusing-not-disjoint
                                                       (state-json (lambda (state)
                                                                     (let ((machine (machine-from-json body)))
                                                                       (put-machine state machine)
                                                                       (obj "success" t "machine" (machine-json machine :full t))))))))
     ;; The export is a CORPUS DOCUMENT and must satisfy the corpus schema.
     ;;
     ;; It declares `version: "1.0.0"` in the `{version, machine}` envelope,
     ;; which is exactly RealityEngine_Machines/schemas/machine.schema.json — so
     ;; the payload claims to be a corpus file and ought to validate as one. It
     ;; did not, in two ways, both from exporting this engine's INTERNAL form
     ;; rather than the document (RealityEngine_CI#436):
     ;;
     ;;   arbiterRule "passthrough"  against  enum: ["PASSTHROUGH"]
     ;;   inputSequences inside metadata, where the schema declares it at
     ;;   machine level — `machine-from-json` stores it there at load
     ;;
     ;; Scala converts back to the corpus form on export and its payload
     ;; validates; this runtime and C++ did not, which is the opposite of how
     ;; #436 was first written.
     ;;
     ;; Scoped to the export rather than to MACHINE-JSON, which also serves
     ;; GET /api/machines. That listing is a runtime view, makes no claim to be
     ;; a corpus document, and consumers read its lower-case arbiterRule today.
     (make-route "GET" "/api/machines/:id/export" (lambda (params body query)
                                                   (declare (ignore body query))
                                                   (let ((machine (actor-ask actor
                                                                             (lambda (state)
                                                                               (gethash (gethash "id" params)
                                                                                        (reality-state-machines state))))))
                                                     (if machine
                                                         (json-response (obj "version" "1.0.0"
                                                                             "machine" (corpus-document machine)))
                                                         (error-response "Machine not found" 404)))))
     ;; The merge knob, readable always and settable only while unlocked.
     ;;
     ;; Declared on the machine (`outputMergeTransformation`, default "or") so it
     ;; is carried from the moment the machine is interned, and mutable here so a
     ;; run can be retuned between steps without reloading the corpus. It is a
     ;; training variable; both properties are needed.
     ;;
     ;; The interlock starts LOCKED. Retuning a training variable by accident
     ;; produces a run whose results mean nothing and which nothing
     ;; distinguishes from a valid one, so unlocking is a separate act.
     (make-route "GET" "/api/machines/:id/output-merge"
                 (lambda (params body query)
                   (declare (ignore body query))
                   (json-response
                    (actor-ask actor
                               (lambda (state)
                                 (let ((machine (gethash (gethash "id" params)
                                                         (reality-state-machines state))))
                                   (if machine
                                       (obj "machineId" (machine-id machine)
                                            "machineName" (or (machine-name machine) "")
                                            "outputMergeTransformation"
                                            (output-merge-name
                                             (machine-output-merge-transformation machine))
                                            "locked" (json-bool (machine-output-merge-locked machine))
                                            ;; Advertised from the same list the
                                            ;; PUT validates against, so the two
                                            ;; cannot drift as transformations
                                            ;; are added.
                                            "available" (vectorize +output-merge-transformations+))
                                       +json-null+)))))))
     (make-route "PUT" "/api/machines/:id/output-merge"
                 (lambda (params body query)
                   (declare (ignore query))
                   (let ((outcome
                           (actor-ask actor
                                      (lambda (state)
                                        (let* ((machine (gethash (gethash "id" params)
                                                                 (reality-state-machines state)))
                                               (requested (jstring body "outputMergeTransformation" nil)))
                                          (cond
                                            ((null machine) (obj "%status" 404 "error" "Machine not found"))
                                            ((null requested)
                                             (obj "%status" 400 "error" "outputMergeTransformation must be a string"))
                                            ((not (member (string-downcase requested)
                                                          +output-merge-transformations+ :test #'string=))
                                             (obj "%status" 400 "error"
                                                  (format nil "Unknown output merge transformation: ~a" requested)))
                                            ;; 423 rather than 403: the refusal is about the
                                            ;; resource's current state and is cleared by
                                            ;; unlocking, not about who is asking.
                                            ((machine-output-merge-locked machine)
                                             (obj "%status" 423 "error"
                                                  "outputMergeTransformation is locked; unlock it before changing a training variable"))
                                            (t
                                             (setf (machine-output-merge-transformation machine)
                                                   (output-merge-name requested))
                                             (obj "%status" 200 "success" t
                                                  "machineId" (machine-id machine)
                                                  "outputMergeTransformation"
                                                  (machine-output-merge-transformation machine)
                                                  "locked" (json-bool (machine-output-merge-locked machine))))))))))
                     (let ((status (jnumber outcome "%status" 200)))
                       (remhash "%status" outcome)
                       (if (= status 200)
                           (json-response outcome)
                           (error-response (jstring outcome "error" "error") status))))))
     (make-route "PUT" "/api/machines/:id/output-merge/lock"
                 (lambda (params body query)
                   (declare (ignore query))
                   (let ((outcome
                           (actor-ask actor
                                      (lambda (state)
                                        (let ((machine (gethash (gethash "id" params)
                                                                (reality-state-machines state))))
                                          (if (null machine)
                                              (obj "%status" 404 "error" "Machine not found")
                                              (let ((locked (jbool body "locked" t)))
                                                (setf (machine-output-merge-locked machine) locked)
                                                (obj "%status" 200 "success" t
                                                     "machineId" (machine-id machine)
                                                     "locked" (json-bool locked)))))))))
                     (let ((status (jnumber outcome "%status" 200)))
                       (remhash "%status" outcome)
                       (if (= status 200)
                           (json-response outcome)
                           (error-response (jstring outcome "error" "error") status))))))
     (make-route "GET" "/api/machines/:id/checkpoints" (lambda (params body query)
                                                         (declare (ignore body query))
                                                         (state-json (lambda (state)
                                                                       (let* ((mid (gethash "id" params))
                                                                              (sub (gethash mid (reality-state-checkpoints state))))
                                                                         (obj "checkpoints"
                                                                              (vectorize
                                                                               (let (rows)
                                                                                 (when sub
                                                                                   (maphash (lambda (_ cp)
                                                                                              (declare (ignore _))
                                                                                              (push (obj "id" (gethash "id" cp)
                                                                                                         "label" (gethash "label" cp)
                                                                                                         "timestamp" (gethash "timestamp" cp))
                                                                                                    rows))
                                                                                            sub))
                                                                                 (nreverse rows)))))))))
     (make-route "POST" "/api/machines/:id/checkpoints" (lambda (params body query)
                                                          (declare (ignore query))
                                                          (let ((result (actor-ask actor
                                                                                   (lambda (state)
                                                                                     (let* ((mid (gethash "id" params))
                                                                                            (machine (gethash mid (reality-state-machines state))))
                                                                                       (when machine
                                                                                         (let* ((cp-id (make-id "checkpoint"))
                                                                                                (label (or (jstring body "label" nil) "checkpoint"))
                                                                                                (clone (machine-from-json (machine-json machine :full t) nil :warn nil))
                                                                                                (cp (obj "id" cp-id "label" label
                                                                                                         "timestamp" (now-ms) "machine" clone))
                                                                                                (cps (reality-state-checkpoints state))
                                                                                                (sub (or (gethash mid cps)
                                                                                                         (setf (gethash mid cps)
                                                                                                               (make-hash-table :test #'equal)))))
                                                                                           (setf (gethash cp-id sub) cp)
                                                                                           (obj "success" t "checkpointId" cp-id))))))))
                                                            (if result (json-response result) (error-response "Machine not found" 404)))))
     (make-route "POST" "/api/machines/:machineId/checkpoints/:cpId/restore" (lambda (params body query)
                                                                               (declare (ignore body query))
                                                                               (let ((result (actor-ask actor
                                                                                                        (lambda (state)
                                                                                                          (let* ((mid (gethash "machineId" params))
                                                                                                                 (cp-id (gethash "cpId" params))
                                                                                                                 (sub (gethash mid (reality-state-checkpoints state)))
                                                                                                                 (cp (when sub (gethash cp-id sub))))
                                                                                                            (when cp
                                                                                                              (unregister-compose-subscriptions state mid)
                                                                                                              (remhash mid (reality-state-machines state))
                                                                                                              (put-machine state (gethash "machine" cp))
                                                                                                              (obj "success" t)))))))
                                                                                 ;; Inside the LET, not after it. One closing paren too many above
                                                                                 ;; ended the LET at the binding, so RESULT here was outside its own
                                                                                 ;; scope and every restore answered 500 "RESULT is unbound" — while
                                                                                 ;; the restore itself had already been applied by the actor (#57).
                                                                                 (if result (json-response result) (error-response "Checkpoint not found" 404))))))
     (make-route "DELETE" "/api/machines/:machineId/checkpoints/:cpId" (lambda (params body query)
                                                                         (declare (ignore body query))
                                                                         (state-json (lambda (state)
                                                                                       (let* ((mid (gethash "machineId" params))
                                                                                              (cp-id (gethash "cpId" params))
                                                                                              (sub (gethash mid (reality-state-checkpoints state)))
                                                                                              (removed (when sub (remhash cp-id sub))))
                                                                                         (obj "success" (json-bool removed)))))))
     ;; ── Sequences ────────────────────────────────────────────────────────────
     (make-route "GET" "/api/sequences" (lambda (_ body query)
                                          (declare (ignore _ body query))
                                          (state-json (lambda (state)
                                                        (obj "sequences" (vectorize
                                                                          (mapcar (lambda (s) (sequence-json s :full t))
                                                                                  (object-values (reality-state-sequences state)))))))))
     (make-route "POST" "/api/sequences" (lambda (_ body query)
                                           (declare (ignore _ query))
                                           (state-json (lambda (state)
                                                         (let ((sequence (parse-sequence body)))
                                                           (setf (gethash (sequence-id sequence) (reality-state-sequences state)) sequence)
                                                           (obj "success" t "sequence" (sequence-json sequence :full t)))))))
     (make-route "GET" "/api/sequences/:id" (lambda (params body query)
                                              (declare (ignore body query))
                                              (let ((result (actor-ask actor
                                                                       (lambda (state)
                                                                         (gethash (gethash "id" params) (reality-state-sequences state))))))
                                                (if result
                                                    (json-response (obj "sequence" (sequence-json result :full t)))
                                                    (error-response "Sequence not found" 404)))))
     (make-route "POST" "/api/sequences/persist" (lambda (_ body query)
                                                   (declare (ignore _ body query))
                                                   (json-response (obj "success" t))))
     (make-route "DELETE" "/api/sequences/:id" (lambda (params body query)
                                                 (declare (ignore body query))
                                                 (let ((result (actor-ask actor
                                                                          (lambda (state)
                                                                            (let ((sid (gethash "id" params)))
                                                                              (when (gethash sid (reality-state-sequences state))
                                                                                (remhash sid (reality-state-sequences state))
                                                                                t))))))
                                                   (if result (json-response (obj "success" t)) (error-response "Sequence not found" 404)))))
     (make-route "POST" "/api/sequences/:id/reset" (lambda (params body query)
                                                     (declare (ignore body query))
                                                     (let ((result (actor-ask actor
                                                                              (lambda (state)
                                                                                (let ((seq (gethash (gethash "id" params)
                                                                                                    (reality-state-sequences state))))
                                                                                  (when seq (reset-sequence seq) t))))))
                                                       (if result (json-response (obj "success" t)) (error-response "Sequence not found" 404)))))
     (make-route "POST" "/api/sequences/:id/vectors" (lambda (params body query)
                                                       (declare (ignore query))
                                                       (let ((result (actor-ask actor
                                                                                (lambda (state)
                                                                                  (let ((seq (gethash (gethash "id" params)
                                                                                                      (reality-state-sequences state))))
                                                                                    (when seq
                                                                                      (let ((vector (parse-reality-event body)))
                                                                                        (setf (gethash (reality-event-id vector)
                                                                                                       (sequence-vectors seq))
                                                                                              vector)
                                                                                        (obj "success" t "vector" (reality-event-json vector)))))))))
                                                         (if result (json-response result) (error-response "Sequence not found" 404)))))
     (make-route "POST" "/api/machines/:id/process" (lambda (params body query)
                                                      (declare (ignore query))
                                                      (let ((result (actor-ask actor
                                                                               (lambda (state)
                                                                                 (let ((machine (gethash (gethash "id" params)
                                                                                                         (reality-state-machines state))))
                                                                                   (when machine
                                                                                     (transition-result-json
                                                                                      (process-machine-input machine (numbers-from-json (jget body "inputEvent"))))))))))
                                                        (if result (json-response result) (error-response "Machine not found" 404)))))
     (make-route "GET" "/api/machine-graph" (lambda (_ body query)
                                              (declare (ignore _ body query))
                                              (state-json #'machine-graph-json)))
     ;; Arbitration records for the most recent step (ARBITER_CONTRACT.md 6).
     ;;
     ;; Registered in the *live* reality-routes. The function is defined twice
     ;; and the second shadows the first; #48's addition went into the shadowed
     ;; one, so the endpoint 404'd while looking present in the source. The
     ;; hosted arbiter stage caught it:
     ;;   FAIL lsp:lsp-1: GET /api/arbitration -> 404 No route for GET /api/arbitration
     ;;
     ;; A suppressed contribution has to stay attributable — "the agent's answer
     ;; was discarded" is the operational fact the domain bus exists to surface.
     ;; Wire shape matches the Scala, C++ and TS runtimes exactly; byte
     ;; equivalence is this contract's acceptance test.
     ;;
     ;; Retention keyed by step (RealityEngine_CI#296): with arbitrationRetention
     ;; off this is the legacy object above; on, it is the list of retained
     ;; steps in the window, and `?step=N` addresses one of them.
     (make-route "GET" "/api/arbitration"
                 (lambda (_ body query)
                   (declare (ignore _ body))
                   (let ((raw (and (hash-table-p* query) (gethash "step" query))))
                     (if (null raw)
                         (state-json (lambda (state)
                                       (if (reality-state-arbitration-retention-p state)
                                           (arbitration-window-json state)
                                           (arbitration-json state))))
                         (let ((n (and (plusp (length raw))
                                       (every #'digit-char-p raw)
                                       (parse-integer raw))))
                           (if (null n)
                               (error-response "step must be a non-negative integer" 400)
                               (let ((result (actor-ask actor
                                                        (lambda (state)
                                                          (arbitration-step-read state n)))))
                                 (if (and (consp result) (eq (first result) :refused))
                                     (error-response (second result) (third result))
                                     (json-response result)))))))))
     ;; K-lines (#603; SURFACE_SPEC "Routes"). The fixed paths come before
     ;; /api/klines/:id, which would otherwise take "open" and "stats" as ids.
     (make-route "GET" "/api/klines/open" (lambda (_ body query)
                                            (declare (ignore _ body query))
                                            (json-response (actor-ask actor (lambda (state) (progn (kline-begin-if-pending (reality-state-klines state)) (kline-open-json (reality-state-klines state))))))))
     (make-route "GET" "/api/klines/stats" (lambda (_ body query)
                                             (declare (ignore _ body query))
                                             (json-response (actor-ask actor (lambda (state) (progn (kline-begin-if-pending (reality-state-klines state)) (kline-stats (reality-state-klines state))))))))
     ;; ── Runtime snapshots (RealityEngine_CI#287; SURFACE_SPEC "Routes") ──
     (make-route "POST" "/api/runtime/snapshot"
                 (lambda (_ body query)
                   (declare (ignore _ query))
                   (let ((result (actor-ask actor (lambda (state) (snapshot-route-capture state body)))))
                     (when (and (= (first result) 200) (third result))
                       (let ((put (snapshot-store-op actor (lambda (st) (snapshot-store-put st (jget (second result) "id") (third result))
                                                             (list 200 nil)))))
                         (unless (= (first put) 200) (setf result put))))
                     (snapshot-response result))))
     (make-route "GET" "/api/runtime/snapshots"
                 (lambda (_ body query)
                   (declare (ignore _ body query))
                   (snapshot-response (snapshot-store-op actor (lambda (st) (list 200 (snapshot-store-list st)))))))
     (make-route "GET" "/api/runtime/snapshot/:id"
                 (lambda (params body query)
                   (declare (ignore body query))
                   (let ((id (gethash "id" params)))
                     (snapshot-response
                      (snapshot-store-op actor (lambda (st)
                                                 (let ((got (snapshot-store-get st id)))
                                                   (if got (list 200 got)
                                                       (list 404 (obj "error" (format nil "no snapshot ~a" id)))))))))))
     (make-route "DELETE" "/api/runtime/snapshot/:id"
                 (lambda (params body query)
                   (declare (ignore body query))
                   (let ((id (gethash "id" params)))
                     (snapshot-response
                      (snapshot-store-op actor (lambda (st)
                                                 (if (snapshot-store-remove st id)
                                                     (list 200 (obj "deleted" id))
                                                     (list 404 (obj "error" (format nil "no snapshot ~a" id))))))))))
     (make-route "POST" "/api/runtime/restore"
                 (lambda (_ body query)
                   (declare (ignore _ query))
                   ;; Restore by id from a Qdrant store: fetched here, off the actor (#900).
                   (let ((pre (snapshot-store-op
                               actor (lambda (st)
                                       (if (and (snapshot-store-qdrant-p st) (not (hash-table-p (jget body "snapshot")))
                                                (stringp (jget body "id")))
                                           (let ((got (snapshot-store-get st (jget body "id"))))
                                             (if got (list 200 (obj "snapshot" got))
                                                 (list 404 (obj "error" (format nil "no snapshot ~a" (jget body "id"))))))
                                           (list 200 body))))))
                     (snapshot-response
                      (if (= (first pre) 200)
                          (actor-ask actor (lambda (state) (snapshot-route-restore state (second pre))))
                          pre)))))
     (make-route "POST" "/api/runtime/snapshots/nearest"
                 (lambda (_ body query)
                   (declare (ignore _ query))
                   (let ((q (snapshot-parse-state (jget body "isre")))
                         (limit (jget body "limit" 5)))
                     (snapshot-response
                      (cond ((null q) (list 422 (obj "error" "isre is {length, nonZero: [{index, value}]}")))
                            ((not (and (realp limit) (= limit (truncate limit)) (<= 1 limit 100)))
                             (list 422 (obj "error" "limit is a whole number from 1 to 100")))
                            (t (snapshot-store-op actor (lambda (st) (list 200 (snapshot-store-nearest st q (truncate limit)))))))))))
     (make-route "POST" "/api/klines/export"
                 (lambda (_ body query)
                   (declare (ignore _ query))
                   (let* ((outcomes (coerce (or (jget body "outcome") #()) 'list))
                          (machines (coerce (or (jget body "machines") #()) 'list))
                          (since (let ((v (jget body "since"))) (if (numberp v) (truncate v) 0))))
                     (text-response (actor-ask actor (lambda (state)
                                                       (kline-begin-if-pending (reality-state-klines state))
                                                       (kline-export (reality-state-klines state) outcomes since machines)))
                                    200 "application/x-ndjson"))))
     (make-route "GET" "/api/klines/:id" (lambda (params body query)
                                           (declare (ignore body query))
                                           (let* ((id (hunchentoot:url-decode (gethash "id" params)))
                                                  (rec (actor-ask actor (lambda (state) (progn (kline-begin-if-pending (reality-state-klines state)) (kline-get (reality-state-klines state) id))))))
                                             (if rec
                                                 (json-response rec)
                                                 (error-response (format nil "no K-line ~a" id) 404)))))
     (make-route "GET" "/api/klines"
                 (lambda (_ body query)
                   (declare (ignore _ body))
                   (flet ((q (key) (let ((v (and (hash-table-p* query) (gethash key query))))
                                     (and v (plusp (length v)) v)))
                          (non-negative (raw default)
                            (if (null raw) default
                                (and (every #'digit-char-p raw) (parse-integer raw)))))
                     (let ((since (non-negative (q "since") 0))
                           (limit (non-negative (q "limit") 100)))
                       (if (or (null since) (null limit))
                           (error-response "since and limit are non-negative integers" 400)
                           (json-response (actor-ask actor (lambda (state)
                                                             (kline-begin-if-pending (reality-state-klines state))
                                                             (kline-list (reality-state-klines state) (q "outcome") (q "machine")
                                                                         (q "sequence") since limit
                                                                         :kind (q "kind") :open-reason (q "openReason"))))))))))
     ;; The Lamport clock (#296): instance UUID, Lamport value, newest step.
     (make-route "GET" "/api/engine/clock" (lambda (_ body query)
                                             (declare (ignore _ body query))
                                             (state-json #'engine-clock-json)))
     ;; ── Perceptual simulation ─────────────────────────────────────────────────
     (make-route "POST" "/api/perceptual-simulation/step" (lambda (_ body query)
                                                            (declare (ignore _ body query))
                                                            ;; The refusal comes back from the actor as a
                                                            ;; value: error-response reads HUNCHENTOOT:*REPLY*,
                                                            ;; which is unbound on the actor thread.
                                                            (let ((step (actor-ask actor #'step-perceptual-simulation)))
                                                              (case step
                                                                ;; A caller precondition, so 400 (RealityEngine_CI#489).
                                                                (:not-configured (error-response "Simulation not configured" 400))
                                                                (:done (json-response (obj "done" t "success" t)))
                                                                (t (json-response (obj "success" t "step" step)))))))
     (make-route "POST" "/api/perceptual-simulation/reset" (lambda (_ body query)
                                                             (declare (ignore _ body query))
                                                             (state-json (lambda (state) (reset-reality-state state) (obj "success" t)))))
     (make-route "POST" "/api/perceptual-simulation/start" (lambda (_ body query)
                                                             (declare (ignore _ body query))
                                                             (let ((generation (actor-ask actor #'start-perceptual-simulation)))
                                                               (if (eq generation :not-configured)
                                                                   (error-response "Simulation not configured" 400)
                                                                   (progn
                                                                     (start-perceptual-autoplay actor generation)
                                                                     (json-response (obj "success" t)))))))
     (make-route "POST" "/api/perceptual-simulation/stop" (lambda (_ body query)
                                                            (declare (ignore _ body query))
                                                            (state-json (lambda (state)
                                                                          (setf (reality-state-sim-running-p state) nil)
                                                                          (obj "success" t)))))
     (make-route "GET" "/api/perceptual-simulation/state" (lambda (_ body query)
                                                            (declare (ignore _ body query))
                                                            ;; {"state": {...}}, as C++ and Scala (RealityEngine_CI#453).
                                                            ;; This returned the fields flat, so every consumer
                                                            ;; reading state.perceptualSpace saw nothing on LSP.
                                                            (state-json #'perceptual-simulation-state-json)))
     (make-route "GET" "/api/perceptual-simulation/history" (lambda (_ body query)
                                                              (declare (ignore _ body query))
                                                              (state-json (lambda (state)
                                                                            (obj "history" (vectorize (reality-state-history state)))))))
     (make-route "POST" "/api/perceptual-simulation/configure/chunk" (lambda (_ body query)
                                                                       (declare (ignore _ query))
                                                                       (state-json (lambda (state)
                                                                                     (when (jbool body "reset" nil)
                                                                                       (setf (reality-state-sim-buffer state) nil))
                                                                                     ;; The input sequence's Reality Events, under `events`
                                                                                     ;; (RealityEngine_CI#489).
                                                                                     (dolist (e (jarray-list (or (jget body "events") (arr))))
                                                                                       (push (numbers-from-json e) (reality-state-sim-buffer state)))
                                                                                     (let ((cfg (or (and (jobject-p (jget body "config")) (jget body "config")) body)))
                                                                                       (when (jobject-p (jget cfg "inputRegion"))
                                                                                         (setf (reality-state-sim-buffered-region state)
                                                                                               (make-region-from-json (jget cfg "inputRegion"))))
                                                                                       (when (jnumber cfg "stepDelayMs" nil)
                                                                                         (setf (reality-state-sim-buffered-delay state)
                                                                                               (truncate (jnumber cfg "stepDelayMs" 100))))
                                                                                       (when (jnumber cfg "maxSteps" nil)
                                                                                         (setf (reality-state-sim-buffered-max-steps state)
                                                                                               (truncate (jnumber cfg "maxSteps" 0)))))
                                                                                     (obj "success" t "bufferedEvents" (length (reality-state-sim-buffer state)))))))
     (make-route "POST" "/api/perceptual-simulation/configure/commit" (lambda (_ body query)
                                                                        (declare (ignore _ body query))
                                                                        (if (eq (actor-ask actor #'commit-perceptual-simulation) :no-config)
                                                                            (error-response "No config buffered. Send a chunk with config first." 400)
                                                                            (json-response (obj "success" t)))))
     ;; ── Sampler ───────────────────────────────────────────────────────────────
     (make-route "POST" "/api/sampler/start" (lambda (_ body query)
                                               (declare (ignore _ query))
                                               (state-json (lambda (state)
                                                             (setf (reality-state-sampler-running-p state) t
                                                                   (reality-state-sampler-strategy state)    (or (jstring body "strategy" nil) "manual")
                                                                   (reality-state-sampler-interval-ms state) (truncate (or (jnumber body "intervalMs" 0) 0)))
                                                             (obj "success" t
                                                                  "stats" (obj "isRunning" t
                                                                               "sampleCount" (reality-state-sampler-sample-count state)
                                                                               "strategy" (reality-state-sampler-strategy state)
                                                                               "intervalMs" (reality-state-sampler-interval-ms state)))))))
     (make-route "POST" "/api/sampler/stop" (lambda (_ body query)
                                              (declare (ignore _ body query))
                                              (state-json (lambda (state)
                                                            (setf (reality-state-sampler-running-p state) nil)
                                                            (obj "success" t)))))
     (make-route "POST" "/api/sampler/sample" (lambda (_ body query)
                                                (declare (ignore _ query))
                                                (state-json (lambda (state)
                                                              (incf (reality-state-sampler-sample-count state))
                                                              (let ((result (obj "inputEvent" (vectorize (numbers-from-json (jget body "data")))
                                                                                 "processingTimestamp" (now-ms))))
                                                                (obj "success" t "result" result))))))
     (make-route "GET" "/api/sampler/stats" (lambda (_ body query)
                                              (declare (ignore _ body query))
                                              (state-json (lambda (state)
                                                            (obj "stats" (obj "isRunning" (json-bool (reality-state-sampler-running-p state))
                                                                              "sampleCount" (reality-state-sampler-sample-count state)
                                                                              "lastSampleTimestamp" +json-null+
                                                                              "strategy" (or (reality-state-sampler-strategy state) "manual")
                                                                              "intervalMs" (or (reality-state-sampler-interval-ms state) 0)))))))
     ;; ── Perception ────────────────────────────────────────────────────────────
     (make-route "POST" "/api/perception/observe" (lambda (_ body query)
                                                    (declare (ignore _ query))
                                                    (let ((data (numbers-from-json (jget body "data"))))
                                                      (json-response (obj "success" t
                                                                          "inputEvent" (vectorize data)
                                                                          "transformations" (arr)
                                                                          "processingTimestamp" (now-ms))))))
     (make-route "POST" "/api/perception/diagnostic" (lambda (_ body query)
                                                       (declare (ignore _ query))
                                                       (json-response (obj "universalInputSpace" (jget body "universalInputSpace")
                                                                           "resolvedInputs" (obj)))))
     ;; ── Demos ────────────────────────────────────────────────────────────────
     (make-route "GET" "/api/demo/multi-step" (lambda (_ body query)
       (declare (ignore _ body query))
       (let ((r (actor-ask actor (lambda (state)
                                   (demo-machine-response state
                                     "Multi-Step State Machine"
                                     "MultiStep.json"
                                     "Multi-Step State Machine")))))
         (if (and (consp r) (eq (car r) :error))
             (error-response (cdr r) 404)
             (json-response r)))))
     (make-route "GET" "/api/demo/data-center" (lambda (_ body query)
       (declare (ignore _ body query))
       (let ((r (actor-ask actor (lambda (state)
                                   (demo-machine-response state
                                     "Data Center Monitoring"
                                     "DataCenterMonitoring.json"
                                     "Data Center Monitoring")))))
         (if (and (consp r) (eq (car r) :error))
             (error-response (cdr r) 404)
             (json-response r)))))
     (make-route "GET" "/api/demo/kleene-star" (lambda (_ body query)
       (declare (ignore _ body query))
       (let ((r (actor-ask actor (lambda (state)
                                   (demo-machine-response state
                                     "Kleene Star Operator"
                                     "KleeneStar.json"
                                     "Kleene Star Operator")))))
         (if (and (consp r) (eq (car r) :error))
             (error-response (cdr r) 404)
             (json-response r)))))
     (make-route "POST" "/api/perceive" (lambda (_ body query)
                                          (declare (ignore _))
                                          (clone-state-json body (lambda (state)
                                                        (let ((input (assemble-input-vector state body)))
                                                          (if input
                                                              (let ((step (process-perceptual-input
                                                                           state input
                                                                           ;; Only an explicit override overrides
                                                                           ;; -- see the note on the other push
                                                                           ;; path (RealityEngine_CI#201).
                                                                           :override (jstring body "matchAlgorithmOverride" nil)
                                                                           :include-machine-results (jbool body "includeMachineResults"
                                                                                                           (if (jbool body "compact" nil)
                                                                                                               nil
                                                                                                               (reality-state-include-machine-results-p state)))
                                                                           :include-perceptual-space (jbool body "includePerceptualSpace"
                                                                                                            (reality-state-include-perceptual-space-p state))
                                                                           ;; Not folded into `compact`, which omits exactly
                                                                           ;; machineResults and nothing else (SURFACE_SPEC.md).
                                                                           :include-active-regions (jbool body "includeActiveRegions"
                                                                                                         (reality-state-include-active-regions-p state))
                                                                           :compact (or (jbool body "compact" nil)
                                                                                        (compact-query-p query))
                                                                           :only-sequence-ids (json-string-list (jget (jget body "only") "sequenceIds"))
                                                                           :only-machine-names (json-string-list (jget (jget body "only") "machineNames"))
                                                                           ;; Presence activates the selector, not
                                                                           ;; content (#367).
                                                                           :only-present (jobject-p (jget body "only")))))
                                                                (stamp-step-clock state step)
                                                                (re-broadcast (obj "type" "step-result" "step" step))
                                                                step)
                                                              (obj "error" "Provide exactly one of: vector, sparseVector, domainVectors")))))))))))

(defun start-reality-service (&key (port 5601) (machine-dir "../RealityEngine_Machines/machines") (dimension 7680))
  (let* ((state (make-reality-state-from-config :machine-dir machine-dir :dimension dimension))
         (actor (state-actor "reality-service" state)))
    (install-request-clock state)
    (start-http-server port (reality-routes actor) :name "reality-engine-lsp"
                       :extra-dispatchers
                       (list (hunchentoot:create-prefix-dispatcher
                              "/api/engine/stream"
                              #'re-sse-stream-handler)))))

(defun start-reality-from-environment ()
  (let ((machine-dir (env "MACHINES_DIR" "../RealityEngine_Machines/machines")))
    ;; Declares how each contended universal-vector position resolves. Loaded
    ;; before the corpus so the first step already arbitrates rather than
    ;; falling back (ARBITER_CONTRACT.md 5).
    (load-arbitration-registry machine-dir)
    (start-reality-service :port (env-int "REALITY_ENGINE_PORT" 5601)
                           :machine-dir machine-dir
                           :dimension (env-int "VECTOR_DIMENSION" 7680))))
