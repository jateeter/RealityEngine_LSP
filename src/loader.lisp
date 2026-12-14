(in-package #:reality-engine-lsp)

(defparameter +sta-default-threshold+ 0.5d0)

(defun canonical-machine-id-fragment (name)
  (with-output-to-string (out)
    (loop for ch across (string-downcase name)
          do (write-char (if (alphanumericp ch) ch #\-) out))))

(defun sta-element-state (element)
  (let ((threshold (or (jnumber element "threshold" nil) +sta-default-threshold+))
        (value (or (jnumber element "value" 0.0d0) 0.0d0)))
    (if (>= value threshold) 1 0)))

(defun sta-vector-state (vector-json)
  (mapcar #'sta-element-state
          (jarray-list (or (jget vector-json "elements") (arr)))))

(defun sta-hamming-distance (left right)
  (when (= (length left) (length right))
    (loop for a in left
          for b in right
          count (/= a b))))

(defun sta-life-safety-p (machine-root)
  (string= (jstring (or (jget machine-root "metadata") (obj)) "severity" "")
           "life-safety"))

(defun sta-vector-index (machine-root)
  (let ((index (make-hash-table :test #'equal)))
    (dolist (sequence (jarray-list (or (jget machine-root "sequences") (arr))))
      (dolist (vector (jarray-list (or (jget sequence "events") (arr))))
        (when (jstring vector "id" nil)
          (setf (gethash (jstring vector "id" nil) index)
                (obj "sequenceId" (jstring sequence "id" "")
                     "vector" vector)))))
    index))

(defun compute-sta-report (json)
  (let* ((machine-root (if (jobject-p (jget json "machine")) (jget json "machine") json))
         (vector-index (sta-vector-index machine-root))
         (sequences nil)
         (intra-violations 0)
         (inter-jumps 0))
    (dolist (sequence (jarray-list (or (jget machine-root "sequences") (arr))))
      (let ((local (make-hash-table :test #'equal))
            (transitions nil)
            (max-intra 0)
            (any-violation nil))
        (dolist (vector (jarray-list (or (jget sequence "events") (arr))))
          (when (jstring vector "id" nil)
            (setf (gethash (jstring vector "id" nil) local) vector)))
        (dolist (vector (jarray-list (or (jget sequence "events") (arr))))
          (let ((from-id (jstring vector "id" ""))
                (from-state (sta-vector-state vector)))
            (dolist (next-id (mapcar #'princ-to-string
                                     (jarray-list (or (jget vector "nextEventIds") (arr)))))
              (let ((local-next (gethash next-id local)))
                (cond
                  (local-next
                   (let* ((to-state (sta-vector-state local-next))
                          (hd (sta-hamming-distance from-state to-state))
                          (violation (or (null hd) (> hd 1))))
                     (when hd (setf max-intra (max max-intra hd)))
                     (when violation
                       (setf any-violation t)
                       (incf intra-violations))
                     (push (obj "from" from-id
                                "to" next-id
                                "kind" "intra"
                                "hd" (or hd +json-null+)
                                "fromState" (vectorize from-state)
                                "toState" (vectorize to-state)
                                "violation" (json-bool violation)
                                "error" (if hd +json-null+ "element-count-mismatch"))
                           transitions)))
                  ((gethash next-id vector-index)
                   (let* ((found (gethash next-id vector-index))
                          (target (jget found "vector"))
                          (hd (sta-hamming-distance from-state (sta-vector-state target))))
                     (incf inter-jumps)
                     (push (obj "from" from-id
                                "to" next-id
                                "kind" "inter-sequence"
                                "hd" (or hd +json-null+)
                                "targetSequenceId" (jstring found "sequenceId" ""))
                           transitions)))
                  (t
                   (setf any-violation t)
                   (incf intra-violations)
                   (push (obj "from" from-id
                              "to" next-id
                              "kind" "dangling"
                              "hd" +json-null+
                              "violation" t
                              "error" "next vector id not found in machine")
                         transitions)))))))
        (push (obj "id" (jstring sequence "id" "")
                   "name" (or (jstring sequence "name" nil) +json-null+)
                   "transitions" (vectorize (nreverse transitions))
                   "maxIntraHD" max-intra
                   "anyViolation" (json-bool any-violation))
              sequences)))
    (obj "machineId" (or (jstring machine-root "id" nil) +json-null+)
         "machineName" (or (jstring machine-root "name" nil) +json-null+)
         "lifeSafety" (json-bool (sta-life-safety-p machine-root))
         "declared" (or (jget (or (jget machine-root "metadata") (obj)) "singleTransitionAssumption") +json-null+)
         "sequences" (vectorize (nreverse sequences))
         "summary" (obj "intraViolations" intra-violations
                        "interJumps" inter-jumps
                        "drift" +json-null+))))

(defun sta-offender-lines (report)
  (let (lines)
    (dolist (sequence (jarray-list (jget report "sequences")))
      (dolist (transition (jarray-list (jget sequence "transitions")))
        (when (or (jbool transition "violation" nil)
                  (not (eq (jget transition "error" +json-null+) +json-null+)))
          (push (format nil "~a: ~a -> ~a (HD=~a~a)"
                        (jstring sequence "id" "")
                        (jstring transition "from" "")
                        (jstring transition "to" "")
                        (if (eq (jget transition "hd") +json-null+)
                            "null"
                            (princ-to-string (jget transition "hd")))
                        (if (eq (jget transition "error" +json-null+) +json-null+)
                            ""
                            (format nil ", ~a" (jget transition "error"))))
                lines))))
    (nreverse lines)))

(defun assert-sta-for-life-safety (json)
  (let* ((report (compute-sta-report json))
         (summary (jget report "summary"))
         (violations (truncate (or (jnumber summary "intraViolations" 0) 0))))
    (when (and (jbool report "lifeSafety" nil) (> violations 0))
      (error "STA violation in life-safety machine \"~a\": ~a intra-sequence transition(s) with HD>1.~%~{  - ~a~%~}"
             (or (jstring report "machineName" nil)
                 (jstring report "machineId" nil)
                 "?")
             violations
             (sta-offender-lines report)))
    report))

(defun parse-vector-element (item)
  (cond
    ((numberp item) (make-vector-element :value item :comparator nil :threshold nil
                                         :dont-care (= item +dont-care-symbol+)))
    ((jobject-p item)
     (let ((value (or (jnumber item "value" 0.0d0) 0.0d0)))
       (make-vector-element :value value
                            :comparator (jstring item "comparatorType" nil)
                            :threshold (jnumber item "threshold" nil)
                            :dont-care (= value +dont-care-symbol+))))
    (t (make-vector-element :value 0.0d0))))

(defun parse-output-vector (item)
  (make-output-vector
   :id (or (jstring item "id" nil) (make-id "output"))
   :vector (numbers-from-json (or (jget item "vector") (jget item "values") (arr)))
   :metadata (or (jget item "metadata") (obj))
   ;; Stamped at ingestion, as C++ and Scala both do —
   ;; `reality.cpp:2335` passes now_ms() and `MachineLoader.scala:151`
   ;; System.currentTimeMillis(), neither reading a declared value.
   ;;
   ;; This defaulted to 0, and the corpus declares no timestamp because it is
   ;; runtime state rather than corpus data — so every output event this runtime
   ;; exported carried 0. It was the ONLY value-level difference between the LSP
   ;; and C++ export payloads, whose field sets are otherwise identical, and it
   ;; defeated byte equivalence on every machine that asserts an output
   ;; (RealityEngine_LSP#104).
   ;;
   ;; A declared timestamp is deliberately ignored rather than preferred: C++
   ;; ignores one too, and honouring it here would make this runtime differ from
   ;; the other two for exactly the corpus that supplied it.
   :timestamp (now-ms)
   :provenance (jarray-list (or (jget item "provenance") (arr)))))

(defun parse-reality-event (item &optional machine-match-algorithm)
  "Parse one Reality Event.

MACHINE-MATCH-ALGORITHM, when supplied, wins over anything on the vector
itself.  That is what C++ does -- `rv.matchAlgorithm = machine.matchAlgorithm`
is an unconditional assignment after the vector is built -- and C++ is the
canonical definition.  Reading a per-vector value here instead meant every
vector fell back to the \"gte\" default, so the two corpus machines that
declare `\"matchAlgorithm\": \"equals\"` at machine level had all their vectors
matching with the weaker predicate: LSP could advance a sequence where C++ and
Scala would not, on identical input (RealityEngine_LSP#31).

The optional argument keeps the API call sites working, which build a vector
from a request body with no machine in scope."
  (let* ((id (or (jstring item "id" nil) (make-id "vector")))
         (initial-p (jbool item "isInitial" nil))
         (elements (mapcar #'parse-vector-element (jarray-list (or (jget item "elements") (arr)))))
         (next-ids (mapcar #'princ-to-string (jarray-list (or (jget item "nextEventIds") (arr)))))
         (outputs (mapcar #'parse-output-vector (jarray-list (or (jget item "outputEvents") (arr))))))
    (make-reality-event :id id
                         :elements elements
                         :initial-p initial-p
                         ;; Honour a serialised isActive when the document
                         ;; carries one, and fall back to isInitial when it does
                         ;; not.
                         ;;
                         ;; Corpus machine JSON declares no isActive, so loading
                         ;; from the corpus is unchanged and still satisfies the
                         ;; rule that every initial RE is active. A checkpoint,
                         ;; though, round-trips the machine through
                         ;; machine-json/machine-from-json to snapshot it, and
                         ;; deriving activation from isInitial there discarded
                         ;; exactly what the checkpoint exists to preserve:
                         ;; restore returned the machine to its *initial*
                         ;; activation rather than to the step it was captured
                         ;; at, silently dropping every RE the run had armed
                         ;; (#57).
                         :active-p (jbool item "isActive" initial-p)
                         :match-algorithm (comparator-name
                                           (or machine-match-algorithm
                                               (jstring item "matchAlgorithm" "gte")))
                         :metadata (or (jget item "metadata") (obj))
                         :next-ids next-ids
                         :output-vectors outputs
                         :just-matched-p nil
                         :predecessor-chain nil)))

(defun parse-sequence (item &optional machine-match-algorithm)
  (let ((vectors (make-hash-table :test #'equal))
        (sequence (make-ces :id (or (jstring item "id" nil) (make-id "sequence"))
                            :name (or (jstring item "name" nil) "unnamed")
                            :metadata (or (jget item "metadata") (obj))
                            :schema-version (jstring item "schemaVersion" nil)
                            :deprecated-at (jstring item "deprecatedAt" nil)
                            :replaced-by (jstring item "replacedBy" nil)
                            :vectors nil
                            :bus (jstring item "bus" nil))))
    (dolist (vector-json (jarray-list (or (jget item "events") (arr))))
      (let ((vector (parse-reality-event vector-json machine-match-algorithm)))
        (setf (gethash (reality-event-id vector) vectors) vector)))
    (setf (sequence-vectors sequence) vectors)
    sequence))

(defun parse-mapping (item)
  (when (and (jobject-p item) (jobject-p (jget item "input")) (jobject-p (jget item "output")))
    (make-mapping :input (make-region-from-json (jget item "input"))
                  :output (make-region-from-json (jget item "output"))
                  :bits-per-element (let ((bits (jnumber item "bitsPerElement" nil)))
                                      (when (and bits (member (truncate bits) '(1 2 4 8)))
                                        (truncate bits)))
                  ;; k, the machine's declared alphabet top. The schema requires
                  ;; it of exactly the machines that select one of the two
                  ;; Lukasiewicz strong operations and allows it on any other;
                  ;; a value below 1 is not a chain, so it is read as undeclared
                  ;; and the fold refuses rather than folding at a nonsense k.
                  :output-alphabet-top (let ((k (jnumber item "outputAlphabetTop" nil)))
                                         (when (and k (>= (truncate k) 1))
                                           (truncate k)))
                  ;; Checked by OUTPUT-CELL-READ-ERROR before the machine is made.
                  :output-cell-read (nth-value 0 (gethash "outputCellRead" item)))))

(defun output-cell-read-error (root)
  "A refusal message when ROOT's perceptualMapping declares an outputCellRead
other than alphabet or binary; nil otherwise (docs/FOLD_PLACEMENT.md)."
  (let ((pm (jget root "perceptualMapping")))
    (when (jobject-p pm)
      (multiple-value-bind (read present) (gethash "outputCellRead" pm)
        (when (and present (not (member read '("alphabet" "binary") :test #'equal)))
          (format nil "~a: outputCellRead ~a is not alphabet or binary"
                  (or (jstring root "name" nil) "unnamed") (json-stringify read)))))))

(defun comparator-warnings (root)
  "The load's comparator warnings for the machine object ROOT (SURFACE_SPEC
1.6.0, \"The comparator names, and what a load does with any other\"): one line
per distinct (field, name) that is not one of the four implemented comparators,
matchAlgorithm first, then comparatorType names in code-point order."
  (flet ((reason (name)
           (let ((v (string-downcase name)))
             (cond ((member v '("gte" "equals" "threshold" "pattern") :test #'string=) nil)
                   ((string= v "custom") "is not implemented; matched as equals")
                   (t "is unknown; matched as gte")))))
    (let ((machine-name (or (jstring root "name" nil) "unnamed"))
          (out nil)
          (names nil))
      (let ((algo (jstring root "matchAlgorithm" nil)))
        (when (and algo (reason algo))
          (push (format nil "comparator warning: machine ~a: matchAlgorithm ~a ~a"
                        machine-name (json-stringify algo) (reason algo))
                out)))
      (dolist (sj (jarray-list (or (jget root "sequences") (arr))))
        (dolist (vj (jarray-list (or (jget sj "events") (arr))))
          (dolist (ej (jarray-list (or (jget vj "elements") (arr))))
            (let ((name (and (jobject-p ej) (jstring ej "comparatorType" nil))))
              (when (and name (reason name))
                (pushnew name names :test #'string=))))))
      (dolist (name (sort names #'octets<))
        (push (format nil "comparator warning: machine ~a: comparatorType ~a ~a"
                      machine-name (json-stringify name) (reason name))
              out))
      (nreverse out))))

;; STA strictness defaults to NIL — matches AI's MachineLoader.loadFromJSON
;; (`options.strictSta` opt-in) and C++'s `LoadOptions{strictSta=false}` so
;; the same machine corpus loads identically across all three runtimes.
;; Callers that need the hot-path STA gate (patient-safety hosts, replay
;; harnesses) pass `:strict-sta t` explicitly.
(define-condition ces-not-disjoint (error)
  ((machine :initarg :machine :reader ces-not-disjoint-machine)
   (events :initarg :events :reader ces-not-disjoint-events)
   ;; Which interning refusal: every one answers the same way (DONT-CARE-MISUSE).
   (error-text :initarg :error-text :initform "CESs are not disjoint" :reader ces-not-disjoint-error))
  (:report (lambda (c stream)
             (format stream "~a: ~a: ~{~a~^, ~}"
                     (ces-not-disjoint-machine c) (ces-not-disjoint-error c) (ces-not-disjoint-events c))))
  (:documentation "A machine is interned only if its CESs are disjoint (SURFACE_SPEC
\"CESs are disjoint\"): within one sequence an event id appears once, and every
nextEventIds entry names an event of its own sequence."))

(define-condition dont-care-misuse (ces-not-disjoint)
  ()
  (:default-initargs :error-text "don't-care symbol misused")
  (:documentation "SURFACE_SPEC \"A machine's alphabets\": an element {\"value\": -1} that
also declares threshold or comparatorType, or -1 in an outputEvents vector.
Refused exactly like a machine whose CESs are not disjoint."))

(defun dont-care-symbol-p (value)
  (and (realp value) (= value +dont-care-symbol+)))

(defun dont-care-violations (root)
  "The ids of the events that misuse the don't-care symbol, sorted and unique."
  (let ((bad nil))
    (dolist (sj (jarray-list (or (jget root "sequences") (arr))))
      (dolist (vj (jarray-list (or (jget sj "events") (arr))))
        (let ((id (jstring vj "id" "")))
          (dolist (ej (jarray-list (or (jget vj "elements") (arr))))
            (when (and (jobject-p ej)
                       (dont-care-symbol-p (jget ej "value"))
                       (or (nth-value 1 (gethash "threshold" ej))
                           (nth-value 1 (gethash "comparatorType" ej))))
              (pushnew id bad :test #'string=)))
          (dolist (oj (jarray-list (or (jget vj "outputEvents") (arr))))
            (when (and (jobject-p oj)
                       (some #'dont-care-symbol-p (jarray-list (or (jget oj "vector") (arr)))))
              (pushnew id bad :test #'string=))))))
    (sort bad #'octets<)))

(defun ces-disjoint-violations (root)
  "The event ids that break disjointness, sorted and unique; nil when ROOT's CESs are disjoint."
  (let ((bad nil))
    (dolist (sj (jarray-list (or (jget root "sequences") (arr))))
      (let ((own nil))
        (dolist (vj (jarray-list (or (jget sj "events") (arr))))
          (let ((id (jstring vj "id" "")))
            (if (member id own :test #'string=) (pushnew id bad :test #'string=) (push id own))))
        (dolist (vj (jarray-list (or (jget sj "events") (arr))))
          (dolist (n (jarray-list (or (jget vj "nextEventIds") (arr))))
            (unless (member n own :test #'string=) (pushnew n bad :test #'string=))))))
    (sort bad #'octets<)))

(defun machine-from-json (json &optional forced-id &key (strict-sta nil) (warn t))
  "WARN nil is for a copy of a machine this engine already interned, which
logged its comparator warnings when it was loaded."
  (when strict-sta
    (assert-sta-for-life-safety json))
  (let ((root (if (jobject-p (jget json "machine")) (jget json "machine") json)))
    (let ((refusal (output-cell-read-error root)))
      (when refusal (error "~a" refusal)))
    (when warn
      (dolist (line (comparator-warnings root))
        (format *error-output* "~&~a~%" line)))
    (let ((bad (ces-disjoint-violations root)))
      (when bad (error 'ces-not-disjoint :machine (or (jstring root "name" nil) "unnamed") :events bad)))
    (let ((bad (dont-care-violations root)))
      (when bad (error 'dont-care-misuse :machine (or (jstring root "name" nil) "unnamed") :events bad))))
  (let* ((root (if (jobject-p (jget json "machine")) (jget json "machine") json))
         ;; The declared form, copied before anything below writes into ROOT
         ;; (inputSequences goes into its metadata), without `id` (#603).
         (declared (let ((copy (parse-json (json-stringify root))))
                     (when (hash-table-p copy) (remhash "id" copy))
                     copy))
         (metadata (or (jget root "metadata") (obj)))
         (sequences (make-hash-table :test #'equal))
         (machine (make-machine
                   :id (or forced-id (jstring root "id" nil) (make-id "machine"))
                   :name (or (jstring root "name" nil) "unnamed")
                   :description (or (jstring root "description" nil) "")
                   :metadata metadata
                   :mapping (parse-mapping (jget root "perceptualMapping"))
                   :match-algorithm (comparator-name (jstring root "matchAlgorithm" "gte"))
                   :arbiter-rule (arbiter-name (jstring root "arbiterRule" "passthrough"))
                   ;; Read at intern time so the machine carries it from the
                   ;; moment it is loaded. Absent means "or", which is what
                   ;; every runtime already does.
                   :output-merge-transformation
                   (output-merge-name (jstring root "outputMergeTransformation" "or"))
                   :sequences nil)))
    (when (jarray-present-p root "inputSequences")
      (setf (jget metadata "inputSequences") (jget root "inputSequences")))
    ;; mutation-bus interconnections (SURFACE_SPEC "Re-deployment", #972).
    (dolist (ic (jarray-list (or (jget metadata "interconnections") (arr))))
      (when (and (jobject-p ic) (equal (jstring ic "type" nil) "mutation-bus"))
        (let ((id (jstring ic "id" nil)))
          (unless (and id (plusp (length id)) (jobject-p (jget ic "busInputRegion")) (jobject-p (jget ic "busOutputRegion")))
            (error "mutation-bus interconnection needs id, busInputRegion and busOutputRegion"))
          (unless (machine-buses machine) (setf (machine-buses machine) (make-hash-table :test #'equal)))
          (setf (gethash id (machine-buses machine))
                (cons (make-region-from-json (jget ic "busInputRegion"))
                      (make-region-from-json (jget ic "busOutputRegion"))))
          (when (equal (jstring ic "role" nil) "notification")
            (setf (machine-notification-bus machine) id)))))
    (dolist (sequence-json (jarray-list (or (jget root "sequences") (arr))))
      (let ((sequence (parse-sequence sequence-json (machine-match-algorithm machine))))
        (when (and (sequence-bus sequence)
                   (not (and (machine-buses machine) (gethash (sequence-bus sequence) (machine-buses machine)))))
          (error "sequence ~a binds unknown bus ~a" (sequence-id sequence) (sequence-bus sequence)))
        (setf (gethash (sequence-id sequence) sequences) sequence)))
    (setf (machine-sequences machine) sequences
          (machine-declared machine) declared)
    machine))

(defun load-machine-from-file (path)
  (let* ((json (parse-json (safe-read-file path)))
         (ver  (jstring json "version" nil)))
    (unless ver
      (error "~a: missing required field: version" (file-namestring path)))
    (let* ((dot   (position #\. ver))
           (major (if dot (ignore-errors (parse-integer (subseq ver 0 dot))) 0)))
      (unless (eql major 1)
        (error "~a: incompatible machine JSON version: ~a (current: 1.0.0)"
               (file-namestring path) ver)))
    (let ((machine (machine-from-json json (format nil "machine-~a" (canonical-machine-id-fragment (pathname-name path))))))
      (setf (machine-source-file machine) (file-namestring path))
      machine)))

(defun collect-json-files-recursive (dir)
  "Return all .json files under DIR sorted lexicographically."
  (let ((result '()))
    (labels ((walk (d)
               (dolist (f (uiop:directory-files d "*.json"))
                 (push f result))
               (dolist (sub (uiop:subdirectories d))
                 (walk sub))))
      (walk (uiop:ensure-directory-pathname dir)))
    (sort result #'string< :key #'namestring)))

(defun load-machines-from-directory (directory)
  (let ((dir (uiop:ensure-directory-pathname directory))
        (machines nil))
    (when (uiop:directory-exists-p dir)
      (dolist (path (collect-json-files-recursive dir))
        (handler-case
            (push (load-machine-from-file path) machines)
          (error (condition)
            (format *error-output* "~&Skipping machine ~a: ~a~%" path condition)))))
    (nreverse machines)))
