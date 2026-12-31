(in-package #:reality-engine-lsp)

(defstruct source
  id kind name active-p region pattern frequency amplitude dc-offset
  machine-id machine-name sequence-name sequence-metadata test-sequence inputs cursor loop-p
  sensor-id last-value last-updated ttl-ms
  ;; Provenance — which integration feeds this source ("mqtt", "openclaw",
  ;; "ollama", "healthkit", "carekit", "localai", "signal", "a2a",
  ;; "a2a.foreign.<uuid>").  NIL for manually created sources; omitted from JSON
  ;; when unset.
  origin
  ;; Cross-instance AAuth attribution (AAUTH-16): verified foreign instance URN
  ;; and isolation marker. Omitted from JSON when unset / local.
  (origin-instance nil)
  (foreign-origin-p nil)
  ;; Activation instant: the global step at which the source last became active
  ;; (ARBITER_CONTRACT.md section 4.4b). Within a composition tier the source
  ;; activated earliest keeps a contended cell. Not serialised on the listing;
  ;; reported by GET /api/sources/contention.
  (activated-at 0)
  ;; The RE-Clock {instance, lamport} of the request that last wrote this
  ;; source's value, or NIL: the composition record's causedBy (CI#603).
  (caused-by nil))

(defstruct perception-engine
  dimension sources match-algorithm last-push auto-running-p auto-interval-ms
  persistent-vector global-step
  (retired-source-cells (make-hash-table))
  ;; STT contention (section 4.4b): the contended cells of the last push
  ;; assembly, the transition it was recorded at, and per-source counters
  ;; (id -> (contended . suppressed)).
  (last-contention nil)
  ;; Source-vs-OSRE folds of the last push assembly (section 4.4b, CI#525).
  (last-folds nil)
  (contention-transition 0)
  (contention-counters (make-hash-table :test #'equal))
  ;; The OSRE cells of the last push: cell -> (machine-name . declared
  ;; outputMergeTransformation) of the machine whose output wrote it (section
  ;; 4.4b). A source on one is folded with the OSRE value: by the cell's
  ;; declared arbitration rule where the registry declares one, else by that
  ;; operator. A bare operator string (no machine name) is accepted too.
  (osre-fold (make-hash-table))
  ;; Bumped by every auto-push start and stop. A timer loop carries the
  ;; generation it was started under and exits at the first tick that sees a
  ;; different one, so a restart never leaves two loops pushing (#173).
  (auto-generation 0))

(defun fold-unit-interval (transformation s o)
  "A machine's declared fold operator over [0..1], applied to source value S and
OSRE value O (ARBITER_CONTRACT.md section 4.4b). The multi-valued form, chain top
1: the PE meets LLM-provided values in [0..1], which a Boolean gate's
first-order form would collapse. Unknown names fold as the default, `or'."
  (let ((s (coerce s 'double-float)) (o (coerce o 'double-float)))
    (cond ((member transformation '("and" "meet" "discrete-median") :test #'string=) (min s o))
          ((string= transformation "strong-disjunction") (min 1.0d0 (+ s o)))
          ((string= transformation "strong-conjunction") (max 0.0d0 (- (+ s o) 1.0d0)))
          ((string= transformation "xor") (max (min s (- 1.0d0 o)) (min (- 1.0d0 s) o)))
          ((string= transformation "nor") (- 1.0d0 (max s o)))
          ((string= transformation "nand") (- 1.0d0 (min s o)))
          (t (max s o)))))

;;; ── The provider of a source (ARBITER_CONTRACT.md section 4.4b, CI#525) ────────

;; Surface names an integration writes as its origin, mapped to the provider
;; they are: an OpenClaw completion is ACP, an Ollama or localAIStack value is
;; localAI.
(defparameter +origin-provider-aliases+
  '(("openclaw" . "acp") ("ollama" . "localai") ("localaistack" . "localai")))

(defun source-provider (source)
  "The contract provider of SOURCE (ARBITER_CONTRACT.md section 4.4b, CI#525).
The first `.' segment of its origin, lowercased and mapped through the surface
aliases (openclaw -> acp, ollama/localaistack -> localai); an empty origin or
the generic `signal' falls back to kind -- test and simulated -> synthetic,
anything else -> sensor. A provider no registry names ranks as generated
(DETERMINISM-OF), so an unknown surface can never outrank a reading. The first
segment, never a substring: a substring match lets `localai.x-mcp-y' classify
as mcp."
  (let* ((origin (string-downcase (or (source-origin source) "")))
         (head (subseq origin 0 (or (position #\. origin) (length origin))))
         (alias (cdr (assoc head +origin-provider-aliases+ :test #'string=))))
    (cond ((or (string= head "") (string= head "signal"))
           (if (member (source-kind source) '("test" "simulated") :test #'equal) "synthetic" "sensor"))
          (t (or alias head)))))

(defun fold-provider-rank (provider entry)
  "PROVIDER's rank under ENTRY: its declared providerRanks value, else its
determinism class -- the arbiter's own ranking (%provider-rank)."
  (let ((declared (and entry (arbitration-entry-provider-ranks entry)
                       (jget (arbitration-entry-provider-ranks entry) provider))))
    (if (numberp declared) declared (determinism-rank (determinism-of provider)))))

(defun provider-named-p (provider entry)
  "Whether ENTRY's providerRanks names PROVIDER explicitly."
  (let ((ranks (and entry (arbitration-entry-provider-ranks entry))))
    (and ranks (not (eq (jget ranks provider :missing) :missing)))))

(defun fold-source-osre (cell source s machine transformation o)
  "Fold source value S against OSRE value O on CELL (section 4.4b). Returns
(values resolved record). A declared PRECEDENCE that NAMES the source's provider
takes the higher-ranked provider's value whole -- a deterministic machine beats
a named generated source at any value (criterion 5a). A provider the cell does
not name keeps the machine's operator and is flagged for review (owner decision
2026-10-04, CI#525): an unnamed provider is either ranked explicitly or placed
in the unnamed-provider trustability ranking, never overridden by default."
  (let* ((s (coerce s 'double-float)) (o (coerce o 'double-float))
         (entry (arbitration-entry-for cell))
         (rule (and entry (arbitration-entry-rule entry)))
         (provider (source-provider source))
         (named (provider-named-p provider entry))
         (osre-rank (and entry (fold-provider-rank "machine" entry)))
         (source-rank (and entry (fold-provider-rank provider entry)))
         (by-rule (and (equal rule "PRECEDENCE") named (/= osre-rank source-rank)))
         (resolved (cond (by-rule (if (> osre-rank source-rank) o s))
                         (t (fold-unit-interval transformation s o))))
         (kept (cond (by-rule (if (> osre-rank source-rank) "osre" "source"))
                     ((and (= resolved o) (= resolved s)) "both")
                     ((= resolved o) "osre")
                     ((= resolved s) "source")
                     (t "combined")))
         (record (if by-rule
                     (obj "cell" cell "resolution" "declared-rule" "rule" rule)
                     (let ((r (obj "cell" cell "resolution" "osre-fold" "operator" transformation)))
                       (when rule (setf (jget r "declaredRule") rule))
                       (when (and rule (not named)) (setf (jget r "review") "provider-unranked"))
                       r))))
    (setf (jget record "osre") (obj "machine" (or machine "") "provider" "machine" "value" o)
          (jget record "source") (obj "id" (or (source-id source) "") "name" (or (source-name source) "")
                                      "kind" (or (source-kind source) "") "provider" provider "value" s)
          (jget record "resolved") resolved
          (jget record "kept") kept)
    (values resolved record)))

(defvar *perception-transition* 0
  "The engine's global step, readable where a source's activity changes.

Sources become active in paths that are handed a source but not the engine --
RECORD-SENSOR-VALUE above all -- and the activation instant is the global step
at that moment (section 4.4b). A perception service runs exactly one engine,
and this is kept equal to its global step by ADVANCE-PERCEPTION-ENGINE and
RESET-PERCEPTION-ENGINE, the only two places the step changes.")

(defun note-activation (source was-active)
  "Stamp SOURCE's activation instant when it has just gone from inactive to active."
  (when (and (not was-active) (source-active-p source))
    (setf (source-activated-at source) *perception-transition*))
  source)

(defun set-source-active (source active)
  "Set SOURCE's stored flag directly, stamping an activation."
  (let ((was (source-active-p source)))
    (setf (source-active-p source) active)
    (note-activation source was)))

(defun make-perceptual-buffer (dimension)
  "Adjustable double-float buffer of DIMENSION zeros.

Deliberately an array rather than a list.  The perceptual space grows to
cover machines whose perceptualMapping extends past the configured default —
14384 for the current deployment corpus — and the previous list
representation indexed with NTH made assembly O(n^2): a full-dimension list
per source, each element written by walking the list from the head."
  (make-array (max 0 dimension) :element-type 'double-float
                                :initial-element 0.0d0
                                :adjustable t))

(defun make-perception-engine-state (dimension)
  ;; A new engine is a boot: its transition counter starts at 0.
  (setf *perception-transition* 0)
  (make-perception-engine :dimension dimension
                          :sources (make-hash-table :test #'equal)
                          :match-algorithm "gte"
                          :last-push nil
                          :auto-running-p nil
                          :auto-interval-ms 1000
                          :persistent-vector (make-perceptual-buffer dimension)
                          :global-step 0))

(defun sensor-stale-p (source &optional (now (now-ms)))
  "Return true when a sensor source's last-updated timestamp is older than
its TTL window.  Aligns LSP staleness semantics with the C++ runtime — a
stale sensor sources contributes zeros to assembled perception vectors so
machines downstream don't keep reading a value that was supposed to expire."
  (let ((kind (source-kind source))
        (last-updated (or (source-last-updated source) 0))
        (ttl (or (source-ttl-ms source) 0)))
    (and (string= kind "sensor")
         (> last-updated 0)
         (> ttl 0)
         (> (- now last-updated) ttl))))

(defun source-validated-active-p (source &optional (now (now-ms)))
  "Recompute whether SOURCE can currently supply a value.

Activity is *validated*, never assigned (RealityEngine_CI#163 point 3): the
answer is derived from the source's own state under the rules below and never
read back from its previously stored flag, so the same source in the same
condition validates identically on every runtime.

  sensor     — holds a value inside its TTL window.  Reuses SENSOR-STALE-P,
               the predicate the assembly path already applies to zero a
               stale sensor's contribution, so the reported flag and the
               actual contribution can no longer disagree.
  test       — its interned sequence is non-empty.  A test source with no
               inputs supplies nothing, so calling it active would be an
               assignment rather than a validation.
  simulated  — generates from the global step, so it always has a value.

NOW is a parameter so a caller validating many sources reads the clock once:
two identically configured sensors must not validate differently because the
loop crossed a millisecond boundary."
  (let ((kind (source-kind source)))
    (cond
      ;; A value that *arrived*: LAST-UPDATED set, inside the TTL.  A
      ;; lastValue supplied at declaration is not ingress, and SENSOR-STALE-P
      ;; answers "not stale" for a sensor that was never updated, so without
      ;; the LAST-UPDATED term a declared-with-a-value sensor validated active
      ;; at every reset (regression reset-contract: 'acp arbitration replay',
      ;; active with lastUpdated null, lsp-1 only).
      ((string= kind "sensor")
       (and (source-last-value source)
            (source-last-updated source)
            (not (sensor-stale-p source now))
            t))
      ((string= kind "test")
       (and (source-inputs source) t))
      (t t))))

(defun record-sensor-value (source values &optional (now (now-ms)))
  "Store a sensor reading and let the value earn activity.

Every sensor ingress path funnels through here.  Before, a value arriving set
lastValue and lastUpdated but never touched the active flag, which was safe
only because nothing ever cleared it — sensors became active at registration
and stayed that way.  Now that reset validates activity, an expired sensor is
correctly deactivated, and without this a later reading would leave it
inactive forever: SAMPLE-SOURCE gates on the flag, so the source would
contribute zeros while holding a fresh value.  That would be a worse defect
than the reporting one this replaces."
  (let ((was (source-active-p source)))
    (setf (source-last-value source) values
          (source-last-updated source) now
          (source-caused-by source) *request-clock*)
    (setf (source-active-p source) (source-validated-active-p source now))
    ;; Earning activity is an activation (section 4.4b).
    (note-activation source was))
  source)

(defun reset-perception-engine (engine)
  "Reset playback state in place, keeping the registered sources.

Resets what a run accumulates — global step, the persistent vector, and the
playback cursor of every *test* source — then *validates* each source's
activity, matching C++ `PerceptionEngine::reset` and Scala
`PerceptionEngine.reset()`.

Reset does not assign activity (RealityEngine_CI#163 point 3). It used to:
every test source was forced active and every other kind was left holding
whatever flag it happened to carry, so a sensor whose TTL had expired before
the reset was still advertised `active: true` afterwards by `/api/sources` and
`/api/state` — a source contributing nothing, reported as live, on a
byte-compared payload. Now the flag is recomputed from each source's own state
by SOURCE-VALIDATED-ACTIVE-P once the run state above has been cleared.

The prior flag is deliberately not carried forward. An operator-deactivated
source is run state, not configuration, so a source paused before the reset is
re-activated by it if it validates active. The clock is read once for the whole
pass so two identically configured sensors cannot disagree.

Membership is untouched either way: reset never creates a source and never
removes one (contract point 4).

Sources deliberately survive. Replacing the engine struct wholesale (the
previous behaviour) discarded them, so `POST /api/reset` silently emptied the
PE: after a reset this runtime assembled all-zero vectors and contributed
nothing, while C++ and Scala kept replaying their sequences. Three runtimes
given the same corpus then presented three different inputs, and the trajectory
comparison reported it as engine divergence (RealityEngine_CI corpus parity
sweep, 2026-08-19).

Removing a source is a separate operation and is still supported: `DELETE
/api/sources/:id`, and the corpus-driven path that drops a machine's source when
the machine leaves the dynamic corpus. Reset means \"start this run again\",
not \"forget what is connected\".

Left alone on purpose: dimension, match algorithm, and the auto-push settings.
Those are configuration rather than run state, and C++ and Scala do not clear
them either — the previous implementation reset the match algorithm to \"gte\"
and the auto interval to 1000ms as a side effect of rebuilding the struct."
  (setf (perception-engine-global-step engine) 0)
  (setf *perception-transition* 0)
  (setf (perception-engine-last-push engine) nil)
  ;; A reset is a boot for the run: contention records and counters start
  ;; over, and every source is re-stamped to instant 0 below (section 4.4b).
  (setf (perception-engine-last-contention engine) nil
        (perception-engine-last-folds engine) nil
        (perception-engine-contention-transition engine) 0)
  (clrhash (perception-engine-contention-counters engine))
  ;; No push since the reset, so no OSRE term to fold with.
  (clrhash (perception-engine-osre-fold engine))
  (let ((pv (perception-engine-persistent-vector engine)))
    (when pv (fill pv 0.0d0)))
  (let ((sources (perception-engine-sources engine))
        (now (now-ms)))
    (when sources
      (maphash (lambda (id source)
                 (declare (ignore id))
                 ;; Rewind the playback cursor of test sources only. C++ and
                 ;; Scala rewind test cursors and re-seed RandomWalk; this
                 ;; runtime zeroed `cursor' for every kind, reaching into
                 ;; sensor and simulated sources that do not have a playback
                 ;; position (#64). The cursor is read only by the "test"
                 ;; branch of SAMPLE-SOURCE and advanced only by the "test"
                 ;; branch of ADVANCE-PERCEPTION-ENGINE, so writing it on the
                 ;; other kinds was touching a field that is not theirs.
                 ;;
                 ;; There is no RandomWalk seed to re-seed here: this
                 ;; runtime's simulated branch is a pure function of the
                 ;; global step (#200), and its random-walk serves `dcOffset'
                 ;; rather than a walk carried between steps. If a stateful
                 ;; pattern generator ever lands it re-seeds here.
                 (when (string= (source-kind source) "test")
                   (setf (source-cursor source) 0))
                 (setf (source-active-p source)
                       (source-validated-active-p source now))
                 (setf (source-activated-at source) 0))
               sources)))
  engine)

(defun ensure-perception-dimension (engine required-end &optional context)
  "Grow the perceptual space so [0, REQUIRED-END) is addressable.

The RE grows its space to fit every loaded machine's mapping, so the PE must
too — otherwise a source whose region starts past the dimension is stored,
counted and returned by /api/pe/sources, then silently dropped at assembly
and its machine never receives input."
  (let ((current (or (perception-engine-dimension engine) 0)))
    (when (> required-end current)
      (let ((pv (perception-engine-persistent-vector engine)))
        (setf (perception-engine-persistent-vector engine)
              (if (and pv (adjustable-array-p pv))
                  (adjust-array pv required-end :initial-element 0.0d0)
                  (let ((grown (make-perceptual-buffer required-end)))
                    (when pv
                      (loop for i from 0 below (min (length pv) required-end)
                            do (setf (aref grown i) (aref pv i))))
                    grown))))
      (setf (perception-engine-dimension engine) required-end)
      (format *error-output*
              "~&[PerceptionEngine] perceptionDimension grew ~a -> ~a~@[ for ~a~]~%"
              current required-end context)))
  (perception-engine-dimension engine))

(defun source-json (source)
  (let* ((now (now-ms))
         ;; `active' is what this source will actually contribute on the next
         ;; assembly, not the raw stored flag.  The flag alone went stale
         ;; between resets: nothing runs when a sensor's TTL lapses, so an
         ;; expired sensor kept advertising `active: true` on /api/sources and
         ;; /api/state while SAMPLE-SOURCE was already zeroing it.  This
         ;; runtime computed the staleness for serialization (`stale', below)
         ;; and then declined to use it for the one field that should reflect
         ;; it.  Both halves matter: the stored flag still gates, so a source
         ;; an operator paused via PATCH /api/sources/:id or a finished
         ;; non-looping test source still reports inactive.
         (active (and (source-active-p source)
                      (source-validated-active-p source now)))
         ;; `kind' was a duplicate of `type' unique to this runtime; the
         ;; canonical source shape is the C++ one (RealityEngine_CI#91).
         (out (obj "id" (source-id source)
                   "type" (source-kind source)
                   "name" (source-name source)
                   "active" (json-bool active)
                   "region" (region-json (source-region source)))))
    (cond
      ((string= (source-kind source) "test")
       (setf (jget out "machineId") (or (source-machine-id source) "")
             (jget out "machineName") (or (source-machine-name source) "")
             (jget out "sequenceName") (or (source-sequence-name source) "")
             (jget out "metadata") (or (source-sequence-metadata source) (obj))
             (jget out "sequence") (or (source-test-sequence source) (obj))
             (jget out "inputs") (vectorize (mapcar #'vectorize (source-inputs source)))
             ;; `cursor' is internal playback state, not part of the canonical
             ;; source shape — no other runtime exposes it.
             (jget out "loop") (json-bool (source-loop-p source))))
      ((string= (source-kind source) "sensor")
       ;; `ageMs' and `stale' are deliberately absent (#176). They were emitted
       ;; here and by the Manager TypeScript PE, but not by C++ or Scala, so
       ;; GET /api/sources could not be byte-compared across runtimes and
       ;; regression-reset-contract.py had to skip the comparison and say so.
       ;;
       ;; Nothing consumed them: the visualizer declared them optional in
       ;; types.ts and never read either field. And since #175 made `active'
       ;; report `stored AND validated', `active' already answers the question
       ;; `stale' was added for — a sensor past its TTL reports inactive. A
       ;; caller still wanting the arithmetic has `lastUpdated' and `ttlMs',
       ;; both of which stay on the payload.
       ;; A sensor that has never received a value reports `lastUpdated: null`,
       ;; not 0. `0` is a positive claim — the epoch — where the truth is that
       ;; there has been no update; CPP and Scala both report null, and the
       ;; difference is what made GET /api/sources fail a byte comparison on
       ;; exactly the 15 sensors with no ingress (RealityEngine_Manager#151).
       ;;
       ;; Same error as the empty array this runtime used to report for a
       ;; machine that produced no output (RealityEngine_CI#409): absence
       ;; encoded as a value rather than as absence.
       (let* ((last-updated (or (source-last-updated source) +json-null+))
              (ttl (or (source-ttl-ms source) 5000)))
         (setf (jget out "sensorId") (or (source-sensor-id source) "")
               (jget out "lastValue") (vectorize (or (source-last-value source) nil))
               (jget out "lastUpdated") last-updated
               (jget out "ttlMs") ttl)
         (when (source-origin source)
           (setf (jget out "origin") (source-origin source)))
         (when (source-origin-instance source)
           (setf (jget out "originInstance") (source-origin-instance source)))
         (when (source-foreign-origin-p source)
           (setf (jget out "foreignOrigin") (json-bool t)))))
      (t
       (setf (jget out "pattern") (or (source-pattern source) "constant")
             (jget out "frequency") (or (source-frequency source) 1.0d0)
             (jget out "amplitude") (or (source-amplitude source) 1.0d0)
             (jget out "dcOffset") (or (source-dc-offset source) 0.0d0))))
    out))

(defun source-from-json (json)
  (let* ((kind (string-downcase (or (jstring json "type" nil)
                                    (jstring json "kind" nil)
                                    "simulated")))
         (region (if (jobject-p (jget json "region"))
                     (make-region-from-json (jget json "region"))
                     (make-region :offset 0 :length 1))))
    (make-source
     :id (or (jstring json "id" nil) (make-id "source"))
     :kind kind
     :name (or (jstring json "name" nil) "source")
     :active-p (jbool json "active" t)
     :region region
     :pattern (or (jstring json "pattern" nil) "constant")
     :frequency (or (jnumber json "frequency" nil) 1.0d0)
     :amplitude (or (jnumber json "amplitude" nil) 1.0d0)
     :dc-offset (or (jnumber json "dcOffset" nil) 0.0d0)
     :machine-id (jstring json "machineId" nil)
     :machine-name (jstring json "machineName" nil)
     :sequence-name (jstring json "sequenceName" nil)
     :sequence-metadata (or (jget json "metadata") (obj))
     :test-sequence (or (jget json "sequence") (obj))
     :inputs (mapcar #'numbers-from-json (jarray-list (or (jget json "inputs") (arr))))
     :cursor 0
     :loop-p (jbool json "loop" t)
     :sensor-id (jstring json "sensorId" nil)
     :last-value (numbers-from-json (or (jget json "lastValue") (arr)))
     :caused-by *request-clock*
     ;; NIL, not 0: a source read back from JSON with no `lastUpdated` has
     ;; never been updated, and storing 0 would reintroduce the epoch claim
     ;; the emitter above removes.
     :last-updated (jnumber json "lastUpdated" nil)
     :ttl-ms (or (jnumber json "ttlMs" nil) 5000)
     :origin (jstring json "origin" nil))))

(defun derive-sensor-activity (source)
  "Refuse to let a caller assert a sensor into activity it has not earned.

An integration source's activity is always traceable to an ingress event:
registration declares the source — completely, and inactive
(RealityEngine_CI#163 point 2a) — and activity is earned by the first value
(point 2b).  This runtime accepted whatever flag it was handed, so a caller
could do what no integration could (RealityEngine_CI#199):

    POST /api/sources {\"type\":\"sensor\",\"active\":true,...}  ->  active, never fed

The rule is a conjunction, and the second term is \"has a value ever arrived\",
not \"is that value still fresh\":

    stored_active = requested_active AND (last-updated is set)

Asking for T on a sensor that has never reported yields NIL.  Asking for NIL
yields NIL whatever the value says, so a pause is honoured — activation is
earned, deactivation is not.

Freshness is deliberately not part of it.  Expiry is a read-time question:
SOURCE-VALIDATED-ACTIVE-P demotes on the way out, and that separation is
load-bearing — a sensor fed and then lapsed keeps its stored flag, so a later
value revives it without anything having to re-establish it.  The Scala and
TypeScript PEs use this same rule.  C++ derives from liveness instead and does
write the demotion back; all three refuse to originate activity, which is the
invariant, and differ only on whether storage or serialization owns expiry.

Test and simulated sources are evaluated HERE rather than deferred to the first
reset (RealityEngine_CI#358, settled in SURFACE_SPEC.md \"Already-settled
instances\" 2026-09-12).  Point 3's table is *the* activity rule, not a
reset-only rule, and a test source's term -- its interned sequence is non-empty
-- is answerable the moment the source is declared.  Point 2(a)'s \"declares
... inactive\" is scoped to integration sources, matching 2(b)'s \"a source
from an integration\".

This runtime evaluated only the sensor term at registration and left the other
two kinds holding whatever flag they arrived with, so it declared 0 of 1351
active where cpp and scala declared 1336, agreeing only after a reset.
Membership never differed -- activity did, at one observation point, and under
the quorum contract that is a disagreement whichever side is right."
  (let ((kind (source-kind source)))
    (cond
      ;; Sensor: activation is earned, never asserted.  Unchanged.
      ((string= kind "sensor")
       (setf (source-active-p source)
             (and (source-active-p source)
                  (source-last-updated source)
                  t)))
      ;; Test and simulated: validated by the same predicate the read path and
      ;; the reset already use, so one definition answers the question wherever
      ;; it is asked.  A test source with no interned sequence stays inactive --
      ;; the rule evaluating to NIL, not a caller's flag being honoured.
      (t
       (setf (source-active-p source) (source-validated-active-p source)))))
  source)

(defun patch-source-activity (source requested)
  "Apply a PATCH's `active': activation is earned, deactivation is not.

DERIVE-SENSOR-ACTIVITY refuses an unearned T (#199).  It also recomputes test
and simulated sources from the rule alone, so on its own a requested NIL on a
test source came straight back as T, and the reset controls could not be set
over the API (regression reset-contract, 'Arbitration Reader', lsp-1 only).
A pause is honoured for every kind; reset still re-validates it, because a
pause is run state (RealityEngine_CI#163 point 3)."
  (let ((was (source-active-p source)))
    (setf (source-active-p source) requested)
    (derive-sensor-activity source)
    (unless requested
      (setf (source-active-p source) nil))
    (note-activation source was))
  source)

(defun ensure-source-id (engine source)
  (unless (source-id source)
    (setf (source-id source) (make-id "source")))
  ;; Grow to cover the source's region before registering it, so a machine
  ;; whose perceptualMapping.input starts past the configured dimension still
  ;; receives input on every push.
  (let ((region (source-region source)))
    (when region
      (ensure-perception-dimension
       engine
       (+ (region-offset region) (region-length region))
       (format nil "source '~a' region [~a,~a)"
               (or (source-name source) (source-id source))
               (region-offset region)
               (+ (region-offset region) (region-length region))))))
  ;; Registration is where the invariant is enforced: every construction path
  ;; funnels through here.
  (let* ((table (perception-engine-sources engine))
         (prev (gethash (source-id source) table))
         (prev-active (and prev (source-active-p prev)))
         (prev-instant (and prev (source-activated-at prev))))
    ;; Ownership isolation (AAUTH-16): foreign-origin and locally owned sources
    ;; (or sources from distinct foreign instances) never merge or overwrite.
    (when (and prev
               (or (not (eq (not (not (source-foreign-origin-p prev)))
                            (not (not (source-foreign-origin-p source)))))
                   (not (equal (or (source-origin-instance prev) "")
                               (or (source-origin-instance source) "")))))
      (error "source_ownership_conflict: foreign-origin and locally owned sources cannot merge or overwrite"))
    (derive-sensor-activity source)
    ;; Activation instant (section 4.4b): a source that was already active and
    ;; stays active keeps its claim; any other registration is a new activation.
    (setf (source-activated-at source)
          (if (and prev-active (source-active-p source))
              prev-instant
              *perception-transition*))
    (unless prev
      (remhash (source-id source) (perception-engine-contention-counters engine)))
    (setf (gethash (source-id source) table) source))
  source)

(defun register-a2a-ingress-source (engine values ext &key origin-instance foreign-origin-p)
  "Register a sensor Source from a committed A2A message/send payload,
isolating foreign-origin Sources under foreign:<origin-uuid>:<base-id> (AAUTH-16)."
  (unless (jobject-p values)
    (return-from register-a2a-ingress-source nil))
  (let* ((keys (sort (loop for k being the hash-keys of values collect (string k)) #'string<))
         (nums nil))
    (dolist (k keys)
      (let ((v (gethash k values)))
        (cond ((numberp v) (push (coerce v 'double-float) nums))
              ((vectorp v)
               (loop for el across v
                     when (numberp el) do (push (coerce el 'double-float) nums))))))
    (setf nums (nreverse nums))
    (when (null nums)
      (return-from register-a2a-ingress-source nil))
    (let* ((ext-disp (and (jobject-p ext) (let ((d (jget ext "dispatch" nil))) (and (jobject-p d) d))))
           (ext-frame (and (jobject-p ext) (let ((f (jget ext "frame" nil))) (and (jobject-p f) f))))
           (base-id (or (let ((s (and ext-disp (jstring ext-disp "sensorId" "")))) (and s (plusp (length s)) s))
                        (let ((s (and ext-frame (jstring ext-frame "assetId" "")))) (and s (plusp (length s)) s))
                        (let ((s (and ext-disp (jstring ext-disp "dispatchId" "")))) (and s (plusp (length s)) s))
                        "a2a-ingress"))
           (reg-obj (or (and ext-disp (let ((r (jget ext-disp "region" nil))) (and (jobject-p r) r)))
                        (and ext-frame (let ((r (jget ext-frame "region" nil))) (and (jobject-p r) r)))))
           (reg-off (if reg-obj (truncate (or (jnumber reg-obj "offset" 0) 0)) 0))
           (reg-len (if reg-obj (truncate (or (jnumber reg-obj "length" 0) 0)) 0))
           (region (if (and (>= reg-off 0) (> reg-len 0))
                       (make-region :offset reg-off :length reg-len)
                       (make-region :offset 0 :length (length nums))))
           (raw-ttl (and ext-disp (jnumber ext-disp "ttlMs" nil)))
           (ttl (if (and raw-ttl (> raw-ttl 0)) (truncate raw-ttl) 30000)))
      (if (and foreign-origin-p origin-instance (plusp (length origin-instance)))
          (let* ((low (string-downcase (string-trim '(#\Space #\Tab #\Return #\Newline) origin-instance)))
                 (prefix "urn:uuid:")
                 (uuid (if (and (> (length low) (length prefix))
                                (string= prefix low :end2 (length prefix)))
                           (subseq low (length prefix))
                           low))
                 (scoped (format nil "foreign:~a:~a" uuid base-id)))
            (ensure-source-id
             engine
             (make-source :id scoped
                          :kind "sensor"
                          :name scoped
                          :active-p t
                          :region region
                          :sensor-id scoped
                          :last-value nums
                          :last-updated (now-ms)
                          :ttl-ms ttl
                          :origin (format nil "a2a.foreign.~a" uuid)
                          :origin-instance (format nil "urn:uuid:~a" uuid)
                          :foreign-origin-p t
                          :caused-by *request-clock*)))
          (ensure-source-id
           engine
           (make-source :id base-id
                        :kind "sensor"
                        :name (format nil "a2a:~a" base-id)
                        :active-p t
                        :region region
                        :sensor-id base-id
                        :last-value nums
                        :last-updated (now-ms)
                        :ttl-ms ttl
                        :origin "a2a"
                        :origin-instance nil
                        :foreign-origin-p nil
                        :caused-by *request-clock*))))))

(defun sources-in-canonical-order (engine)
  "Sources ordered by (name, id).

The sources table is keyed by id and ids are generated per runtime, so every
PE listed sources differently — C++ by id, Scala and LSP by hash order,
TypeScript by insertion order.  Four engines, four orderings, on an endpoint
under byte comparison."
  (sort (object-values (perception-engine-sources engine))
        (lambda (a b)
          (let ((na (or (source-name a) "")) (nb (or (source-name b) "")))
            (cond ((string< na nb) t)
                  ((string> na nb) nil)
                  (t (and (string< (or (source-id a) "") (or (source-id b) "")) t)))))))

(defun source-live-p (source)
  (not (string= (or (source-kind source) "") "test")))

(defun incumbent-last-p (a b)
  "Composition order within a tier: newest activation first, then descending
(name, id), so the incumbent is the last writer."
  (let ((ia (or (source-activated-at a) 0)) (ib (or (source-activated-at b) 0)))
    (if (/= ia ib)
        (> ia ib)
        (let ((na (or (source-name a) "")) (nb (or (source-name b) "")))
          (cond ((string> na nb) t)
                ((string< na nb) nil)
                (t (and (string> (or (source-id a) "") (or (source-id b) "")) t)))))))

(defun sources-in-composition-order (engine)
  "Sources in the order assembly writes them: the seed tier first, live after.

Interned test sources are ISRESeed(n), the base every live input folds over —
the direction of the OSRE->ISRE fold — so where a machine's seed and a live
source share a lane the live source wins, always (owner decision, 2026-10-02,
RealityEngine_CPP#146).

Within a tier the incumbent writer keeps the cell (ARBITER_CONTRACT.md section
4.4b, owner decision 2026-10-02): two sources on one cell in one transition
violates the single transition time constraint, and the source activated
earliest wins; equal instants -- every seed interned at boot -- fall back to
canonical (name, id), first winning. Assembly is last-writer-wins, so each tier
is written newest first in descending (name, id) and the incumbent lands last.
Listing endpoints keep using SOURCES-IN-CANONICAL-ORDER; only assembly changes."
  (let ((all (object-values (perception-engine-sources engine))))
    (append (sort (remove-if #'source-live-p all) #'incumbent-last-p)
            (sort (remove-if-not #'source-live-p all) #'incumbent-last-p))))

(defun source-canonical< (a b)
  (let ((na (or (source-name a) "")) (nb (or (source-name b) "")))
    (cond ((string< na nb) t)
          ((string> na nb) nil)
          (t (and (string< (or (source-id a) "") (or (source-id b) "")) t)))))

(defun source-contention (engine)
  "Cells written by more than one source, resolved as assembly resolves them.

A pure read: it neither records nor counts.  Returns a list, ascending by cell,
of (CELL RESOLUTION WINNER SUPPRESSED) with SUPPRESSED in canonical order."
  (let ((dimension (perception-engine-dimension engine))
        (writers (make-hash-table)))
    (dolist (source (sources-in-composition-order engine))
      (multiple-value-bind (payload offset length) (sample-source source dimension (perception-engine-global-step engine))
        (when payload
          ;; The cells assembly writes: one per payload value, up to LENGTH.
          (loop for cell from offset
                repeat (min length (length payload))
                when (and (>= cell 0) (< cell dimension))
                  do (push source (gethash cell writers))))))
    (let ((cells '()))
      (maphash (lambda (cell ws)
                 ;; WS was pushed, so its head is the last writer: the winner.
                 (when (cdr ws)
                   (let* ((winner (car ws))
                          (lost (sort (copy-list (cdr ws)) #'source-canonical<))
                          (same-tier (some (lambda (l) (eq (source-live-p l) (source-live-p winner))) lost)))
                     (push (list cell (if same-tier "incumbent" "live-over-seed") winner lost) cells))))
               writers)
      (sort cells #'< :key #'first))))

(defun record-source-contention (engine &optional folds)
  "Record the contention of the assembly a push sends, and count it: the
source-vs-source cells, and FOLDS, the Source-vs-OSRE folds that assembly
returned (section 4.4b, CI#525). Push path only."
  (let ((cells (source-contention engine))
        (contended (make-hash-table :test #'equal))
        (lost (make-hash-table :test #'equal))
        (counters (perception-engine-contention-counters engine)))
    (setf (perception-engine-last-contention engine) cells
          (perception-engine-last-folds engine) folds
          (perception-engine-contention-transition engine) (perception-engine-global-step engine))
    ;; A fold counts toward its source's `contended', and toward `suppressed'
    ;; when the OSRE side was kept.
    (dolist (f folds)
      (let ((id (jget (jget f "source") "id")))
        (setf (gethash id contended) t)
        (when (equal (jget f "kept") "osre") (setf (gethash id lost) t))))
    (dolist (c cells)
      (setf (gethash (source-id (third c)) contended) t)
      (dolist (l (fourth c))
        (setf (gethash (source-id l) contended) t
              (gethash (source-id l) lost) t)))
    (maphash (lambda (id _)
               (declare (ignore _))
               (let ((counter (or (gethash id counters) (cons 0 0))))
                 (incf (car counter))
                 (when (gethash id lost) (incf (cdr counter)))
                 (setf (gethash id counters) counter)))
             contended)
    cells))

(defun source-ref-json (source)
  (obj "id" (or (source-id source) "")
       "name" (or (source-name source) "")
       "kind" (or (source-kind source) "")
       "activatedAt" (or (source-activated-at source) 0)))

(defun source-contention-json (engine)
  "GET /api/sources/contention."
  (let ((counters (perception-engine-contention-counters engine)))
    (obj "transition" (perception-engine-contention-transition engine)
         "cells" (vectorize
                  (mapcar (lambda (c)
                            (obj "cell" (first c)
                                 "resolution" (second c)
                                 "winner" (source-ref-json (third c))
                                 "suppressed" (vectorize (mapcar #'source-ref-json (fourth c)))))
                          (perception-engine-last-contention engine)))
         "folds" (vectorize (perception-engine-last-folds engine))
         "counters" (vectorize
                     (loop for source in (sources-in-canonical-order engine)
                           for counter = (gethash (source-id source) counters)
                           when counter
                             collect (obj "id" (source-id source)
                                          "name" (or (source-name source) "")
                                          "contended" (car counter)
                                          "suppressed" (cdr counter)))))))

(defun advance-perception-engine (engine)
  "Advance playback by one step: global step, and each active test source's cursor.

Called once per push, after the vector has been assembled and sent — matching
`PerceptionEngine::advance` (C++) and `PerceptionEngine.advance()` (Scala).

The cursor used to advance inside SAMPLE-SOURCE, which is called from
ASSEMBLE-PERCEPTION-VECTOR, which is called by `/api/state` as well as by the
push path. Reading the engine therefore advanced its playback: a caller that
polled state before each push consumed two vectors per push, so this runtime
walked a machine's interned sequence at a different rate from C++ and Scala and
its trajectory diverged from theirs. Observation must not mutate the thing
observed (RealityEngine_CI corpus parity sweep, 2026-08-19)."
  (incf (perception-engine-global-step engine))
  (setf *perception-transition* (perception-engine-global-step engine))
  (let ((sources (perception-engine-sources engine)))
    (when sources
      (maphash
       (lambda (id source)
         (declare (ignore id))
         (when (and (source-active-p source)
                    (string= (source-kind source) "test"))
           (let* ((inputs (source-inputs source))
                  (count  (length inputs))
                  (cursor (or (source-cursor source) 0)))
             (when (plusp count)
               (if (< (1+ cursor) count)
                   (setf (source-cursor source) (1+ cursor))
                   (progn
                     (setf (source-cursor source) 0)
                     (unless (source-loop-p source)
                       (setf (source-active-p source) nil))))))))
       sources)))
  engine)

(defun sample-source (source dimension &optional (step 0))
  "Return (values PAYLOAD OFFSET LENGTH) for SOURCE, or NIL when inactive.
STEP is the engine's global step, which a simulated source is sampled at.

A pure read: it reports what the source currently publishes and does not
advance it. ADVANCE-PERCEPTION-ENGINE does that, once per push.

Previously returned a freshly allocated DIMENSION-length list with the
payload written at OFFSET, which cost O(dimension) allocation and O(n^2)
writes per source.  Callers now place the payload themselves."
  (declare (ignorable dimension))
  (when (source-active-p source)
    (let* ((region (source-region source))
           (offset (region-offset region))
           (length (region-length region))
           (payload
               (cond
                 ((string= (source-kind source) "test")
                  (let ((inputs (source-inputs source)))
                    (when inputs
                      (let* ((cursor (or (source-cursor source) 0))
                             (index (min cursor (1- (length inputs)))))
                        (nth index inputs)))))
                 ((string= (source-kind source) "sensor")
                  ;; TTL eviction: a sensor past its TTL still writes its
                  ;; region, with zeros, as C++ (`reality.cpp', the sample
                  ;; path returns a zero vector of the region's length) and
                  ;; Scala do. Returning nothing instead left the cells
                  ;; unwritten: the assembled values agreed (unwritten cells
                  ;; are zero), but the ISRE composition dropped the sensor
                  ;; from `sources' and the Source-vs-OSRE fold could let
                  ;; feedback win a cell the other runtimes give the sensor
                  ;; (RealityEngine_CI#906).
                  (if (sensor-stale-p source)
                      (make-list length :initial-element 0.0d0)
                      (source-last-value source)))
                 (t
                  (simulated-payload source length step)))))
      (when payload
        (values payload offset length)))))

(defun simulated-sample (pattern step-time frequency amplitude dc-offset)
  "One simulated sample at STEP-TIME, as C++ `source_values' and Scala
`computeSample' compute it (#200; SURFACE_SPEC Sources & Sensors).

RANDOM-WALK serves DC-OFFSET, the value C++ and Scala start a walk at; this
runtime carries no walk between steps. GAUSSIAN-NOISE is drawn uniformly in
[-1, 1] like C++. Neither is deterministic, so neither is a parity term."
  (let* ((period (if (> frequency 0) (/ 1.0d0 frequency) 1.0d0))
         (phase (mod (/ step-time period) 1.0d0)))
    (cond
      ((string= pattern "sine") (+ dc-offset (* amplitude (sin (* 2.0d0 pi phase)))))
      ((string= pattern "sawtooth") (+ dc-offset (* amplitude (- (* 2.0d0 phase) 1.0d0))))
      ((string= pattern "square") (+ dc-offset (* amplitude (if (< phase 0.5d0) 1.0d0 -1.0d0))))
      ((string= pattern "linear-ramp") (+ dc-offset (* amplitude phase)))
      ((string= pattern "binary") (if (< phase 0.5d0) 1.0d0 0.0d0))
      ((string= pattern "gaussian-noise") (+ dc-offset (* amplitude (- (random 2.0d0) 1.0d0))))
      (t dc-offset))))

(defun simulated-payload (source length step)
  "The LENGTH cells a simulated SOURCE serves at global STEP: cell I is sampled
at STEP + I * 0.1."
  (let ((frequency (coerce (or (source-frequency source) 1.0d0) 'double-float))
        (amplitude (coerce (or (source-amplitude source) 1.0d0) 'double-float))
        (dc-offset (coerce (or (source-dc-offset source) 0.0d0) 'double-float))
        (pattern (or (source-pattern source) "constant")))
    (loop for i from 0 below length
          collect (simulated-sample pattern
                                    (+ (coerce (or step 0) 'double-float) (* i 0.1d0))
                                    frequency amplitude dc-offset))))

(defun update-from-perceptual-space (engine ps)
  "Adopt the RE's post-merge perceptual space.

The RE grows to fit every loaded machine's mapping, so PS may be longer than
our dimension — grow to match rather than truncating to it.  PS is a
REALITY-VECTOR (any other sequence is converted once); cells past its end read
as 0."
  (let ((ps (as-reality-vector ps)))
    (ensure-perception-dimension engine (length ps)
                                 "perceptual space returned by the Reality Engine")
    (let ((pv (perception-engine-persistent-vector engine))
          (dim (perception-engine-dimension engine)))
      (replace pv ps :end1 dim)
      (when (< (length ps) dim)
        (fill pv 0d0 :start (length ps) :end dim)))))

(defun clamp-cell (value)
  "Coerce VALUE to a perceptual cell: double-float in [0,1]."
  (let ((v (coerce (or value 0) 'double-float)))
    (max 0.0d0 (min 1.0d0 v))))

(defun assemble-perception-vector (engine)
  (let* ((dimension (perception-engine-dimension engine))
         (pv (perception-engine-persistent-vector engine))
         (assembled (make-array dimension :element-type 'double-float
                                          :initial-element 0.0d0))
         ;; Which cells a source wrote this instant: only those are folded
         ;; with the OSRE term; a cell only the OSRE holds keeps its value.
         (source-wrote (make-array dimension :element-type 'bit :initial-element 0))
         ;; The source each cell's value came from -- the last writer, which the
         ;; composition order makes the source contention resolved to.
         (writer (make-array dimension :initial-element nil))
         (folds '()))
    (when pv
      (loop for i from 0 below (min dimension (length pv))
            do (setf (aref assembled i) (aref pv i))))
    (maphash (lambda (cell ignored)
               (declare (ignore ignored))
               (when (and (<= 0 cell) (< cell dimension)
                          (not (gethash cell (perception-engine-osre-fold engine))))
                 (setf (aref assembled cell) 0.0d0)))
             (perception-engine-retired-source-cells engine))
    ;; Canonical order, not hash order. Two machines may declare the same input
    ;; region — AGX032 and AGX054 both map [228:232] — and a source owns its
    ;; region, so where regions overlap the last writer wins. Iterating the
    ;; sources table with MAPHASH made that winner depend on hash order, which is
    ;; unspecified and differs per runtime; C++ walked a std::map keyed by
    ;; source id and Scala walked a Map in its own hash order, so the three
    ;; runtimes assembled different input vectors from identical corpora
    ;; (RealityEngine_CI corpus parity sweep, 2026-08-19).
    ;;
    ;; SOURCES-IN-CANONICAL-ORDER sorts by (name, id) — the same order already
    ;; used for the listing endpoints, and derived from corpus-declared names
    ;; rather than runtime-minted ids.
    ;; SOURCES-IN-COMPOSITION-ORDER puts the seed tier first so live inputs win
    ;; shared lanes (RealityEngine_CPP#146).
    (dolist (source (sources-in-composition-order engine))
     (let ()
       (multiple-value-bind (payload offset length) (sample-source source dimension (perception-engine-global-step engine))
         (when payload
           ;; Growth should make this unreachable; if a region still does not
           ;; fit, say which machine lost its input rather than dropping it
           ;; silently.
           (when (> (+ offset length) dimension)
             (format *error-output*
                     "~&[PerceptionEngine] source '~a' region [~a,~a) exceeds perceptionDimension ~a — region not written (machineId=~a, sourceId=~a)~%"
                     (or (source-name source) (source-id source))
                     offset (+ offset length) dimension
                     (or (source-machine-id source) "") (or (source-id source) "")))
           ;; Every cell of the region is written, zeros included, and clamped
           ;; to [0,1] — the same rule C++ (PerceptionEngine::assemble_vector)
           ;; and Scala (PerceptionEngine.assembleVector) apply. A source owns
           ;; its region: what it publishes is what the RE must see.
           ;;
           ;; This used to skip zero-valued cells, so a cell a source drove low
           ;; kept whatever the persistent vector held from the previous step,
           ;; and the RE was handed an input the source never published. A CES
           ;; needing a cell to go low then never matched again — silently, with
           ;; no output and no error. DLX011's req/ack handshake needs
           ;; [1,0,0,0] then [0,1,0,0]; this runtime presented [1,1,0,0] at the
           ;; second step and fired nothing across six pushes where C++ and
           ;; Scala each fired twice (#53).
           ;;
           ;; Clamping was absent for the same reason the zeros were: the write
           ;; was treated as an overlay rather than as the region's value. An
           ;; unclamped 2.0 reaching a comparator whose threshold is above 1.0
           ;; makes the same machine decide differently per runtime.
           (loop for value in payload
                 for i from offset
                 repeat length
                 when (and (>= i 0) (< i dimension))
                   do (setf (aref assembled i) (clamp-cell value)
                            (sbit source-wrote i) 1
                            (svref writer i) source))))))
    ;; A don't-care the RE committed (SURFACE_SPEC 1.6.3) never reaches the
    ;; ISRE: a cell no source wrote presents 0 (1.6.2).
    (dotimes (i dimension)
      (when (and (= (aref assembled i) -1) (zerop (sbit source-wrote i)))
        (setf (aref assembled i) 0.0d0)))
    ;; A source on an OSRE cell is folded with the OSRE value rather than
    ;; replacing it: by the cell's declared arbitration rule where the registry
    ;; declares one, else by the writing machine's operator (section 4.4b,
    ;; CI#525). Every fold is returned as a record; only a push records it.
    ;; A don't-care OSRE cell abstains: the source's value stands (1.6.3).
    (maphash (lambda (cell entry)
               (when (and (>= cell 0) (< cell dimension) (= 1 (sbit source-wrote cell)) pv (< cell (length pv))
                          (/= (aref pv cell) -1))
                 (multiple-value-bind (resolved record)
                     (fold-source-osre cell (svref writer cell) (aref assembled cell)
                                       (if (consp entry) (car entry) "")
                                       (if (consp entry) (cdr entry) entry)
                                       (aref pv cell))
                   (setf (aref assembled cell) (clamp-cell resolved))
                   (push record folds))))
             (perception-engine-osre-fold engine))
    (values (coerce assembled 'list)
            (sort folds #'< :key (lambda (r) (jget r "cell")))
            ;; The last writer of each cell: the ISRE composition (CI#603).
            writer)))

(defun perception-composition (engine writer folds)
  "Each input cell's winner, as RealityEngine_CPP PerceptionEngine::composition:
a list of (cell feedback-p id kind origin caused-by). A source wins the cells it
wrote unless the fold kept OSRE; OSRE cells no source wrote are feedback."
  (let ((kept (make-hash-table)) (osre (perception-engine-osre-fold engine)) (out nil))
    (dolist (f folds) (setf (gethash (truncate (jnumber f "cell" 0)) kept) (jstring f "kept" "")))
    (dotimes (cell (length writer))
      (let ((w (svref writer cell))
            (osre-cell (nth-value 1 (gethash cell osre))))
        (cond ((and w osre-cell (equal (gethash cell kept) "osre"))
               (push (list cell t "" "" "" nil) out))
              (w (push (list cell nil (or (source-id w) "") (or (source-kind w) "") (or (source-origin w) "")
                             (source-caused-by w))
                       out))
              (osre-cell (push (list cell t "" "" "" nil) out)))))
    (nreverse out)))

(defun perception-state-json (engine)
  (obj "perceptionDimension" (perception-engine-dimension engine)
       "matchAlgorithm" (perception-engine-match-algorithm engine)
       "globalStep" (or (perception-engine-global-step engine) 0)
       "sources" (vectorize (mapcar #'source-json (sources-in-canonical-order engine)))
       "assembledVector" (vectorize (assemble-perception-vector engine))
       "lastPush" (or (perception-engine-last-push engine) +json-null+)
       "auto" (obj "running" (json-bool (perception-engine-auto-running-p engine))
                   "intervalMs" (perception-engine-auto-interval-ms engine))))


(defun reconcile-expired-source (engine id expected)
  "Called only inside the PE actor. No reset, ingress, cursor or history mutation."
  (let* ((source (gethash id (perception-engine-sources engine)))
         (fields '("id" "sensorId" "name" "type" "origin" "ttlMs" "region" "lastUpdated" "lastValue")))
    (unless (and source (string= (source-kind source) "sensor")
                 (source-origin source) (plusp (length (source-origin source)))
                 (hash-table-p expected) (= (hash-table-count expected) 9)
                 (plusp (source-ttl-ms source)))
      (return-from reconcile-expired-source nil))
    (let* ((actual (source-json source))
           (offset (region-offset (source-region source)))
           (length (region-length (source-region source)))
           (pv (perception-engine-persistent-vector engine))
           (stamp (source-last-updated source)))
      (unless (and (<= 0 offset) (plusp length) (<= (+ offset length) (length pv))
                   (every (lambda (key)
                            (and (nth-value 1 (gethash key expected))
                                 (nth-value 1 (gethash key actual))
                                 (string= (jcs (gethash key expected)) (jcs (gethash key actual))))) fields)
                   (if stamp (and (<= 0 stamp) (> (- (now-ms) stamp) (source-ttl-ms source)))
                       (zerop (length (source-last-value source)))))
        (return-from reconcile-expired-source nil))
      (maphash (lambda (other-id other)
                 (when (and (not (string= other-id id))
                            (or (minusp (region-offset (source-region other)))
                                (minusp (region-length (source-region other)))
                                (and (string= (source-kind other) "sensor")
                                     (equal (source-sensor-id other) (source-sensor-id source)))
                                (and (plusp (region-length (source-region other)))
                                     (< (region-offset (source-region other)) (+ offset length))
                                     (< offset (+ (region-offset (source-region other)) (region-length (source-region other)))))))
                   (return-from reconcile-expired-source nil)))
               (perception-engine-sources engine))
      (loop for cell from offset below (+ offset length)
            when (gethash cell (perception-engine-osre-fold engine))
              do (return-from reconcile-expired-source nil))
      (loop for cell from offset below (+ offset length)
            do (setf (aref pv cell) 0.0d0
                     (gethash cell (perception-engine-retired-source-cells engine)) t))
      (setf (source-active-p source) nil)
      t)))
