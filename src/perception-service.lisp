(in-package #:reality-engine-lsp)

;; ── Semantic guardrail metrics (docs/PE_METRICS_CONTRACT.md) ───────────────
;; The semantic_* block must stay byte-identical across PE runtimes after
;; normalizing the runtime label, so the writer below is deliberately literal:
;; fixed HELP strings, labels sorted by key, integer values, label values
;; sorted ascending. Counters are monotonic for the process lifetime and
;; bumped where records are created, so ring-buffer eviction loses no count.

(defparameter +metrics-runtime+ "lsp")
(defvar *semantic-events* (make-hash-table :test #'equal))
(defvar *semantic-events-joined* (make-hash-table :test #'equal))
(defvar *semantic-escalations* (make-hash-table :test #'equal))
(defvar *semantic-dispatch-total* 0)
(defvar *semantic-dispatch-joined* 0)
(defvar *semantic-audit-records* 0)
(defvar *semantics-bases-cache* nil)   ; (mtime . hash-table)
(defvar *push-semantics-bases* nil
  "The manifest's bases, read once for the push being dispatched, or NIL.
Bound by RECORD-DISPATCH-ENVELOPES-FROM-STEP so DISPATCH-SEMANTICS does not
re-resolve the manifest (up to six PROBE-FILEs and a FILE-WRITE-DATE) once per
dispatch record (RealityEngine_CI#1167).")

(defun semantics-manifest-file ()
  "Resolve the corpus semantics manifest the same way the RE does."
  (let ((explicit (env "SEMANTICS_MANIFEST" nil)))
    (when (and explicit (> (length explicit) 0) (probe-file explicit))
      (return-from semantics-manifest-file explicit)))
  (let ((cursor (uiop:ensure-directory-pathname
                 (env "MACHINES_DIR" "../RealityEngine_Machines/machines"))))
    (loop repeat 6
          while cursor
          for candidate = (merge-pathnames "semantics/abox-manifest.json" cursor)
          when (probe-file candidate)
            do (return (namestring candidate))
          do (let ((parent (uiop:pathname-parent-directory-pathname cursor)))
               (setf cursor (and parent (not (equal parent cursor)) parent)))
          finally (return nil))))

(defun semantics-manifest-bases ()
  "Machine name -> ABox base IRI, cached on the manifest's write date."
  (let ((path (semantics-manifest-file)))
    (if (null path)
        (make-hash-table :test #'equal)
        (let ((stamp (ignore-errors (file-write-date path))))
          (if (and *semantics-bases-cache* (eql (car *semantics-bases-cache*) stamp))
              (cdr *semantics-bases-cache*)
              (let ((bases (make-hash-table :test #'equal)))
                (ignore-errors
                 (let ((manifest (parse-json (safe-read-file path))))
                   (maphash (lambda (key entry)
                              (declare (ignore key))
                              (let ((name (jstring entry "name" nil))
                                    (iri (jstring entry "iri" nil)))
                                (when (and name iri)
                                  (let ((hash (position #\# iri)))
                                    (when hash
                                      (setf (gethash name bases) (subseq iri 0 hash)))))))
                            (jget manifest "machines"))))
                (setf *semantics-bases-cache* (cons stamp bases))
                bases))))))

(defun json-null-if-empty (value)
  "NIL or \"\" becomes JSON null: the dispatch record contract says a field with
no value is null, never the empty string."
  (if (or (null value) (and (stringp value) (string= value ""))) +json-null+ value))

(defun sanitize-iri-local (local)
  (let ((cleaned (map 'string (lambda (c) (if (or (alphanumericp c) (char= c #\_) (char= c #\-)) c #\_))
                      local)))
    (if (> (length cleaned) 0) cleaned "unnamed")))

(defun dispatch-semantics (machine-name governance sequence-ids)
  "The dispatch record's link to the corpus ABox: {machineIri, sequenceIri,
actionCode}, fields null when absent. Same derivation in every runtime
(RealityEngine_CI SURFACE_SPEC.md, Dispatch surface shapes): base IRI from the
manifest entry for the machine's name; sequence from governance's sequenceId,
else the sole contributing sequence. Also feeds semantic_dispatch_records_*,
which were exported but never incremented."
  (let* ((base (and machine-name
                    (gethash machine-name (or *push-semantics-bases* (semantics-manifest-bases)))))
         (seq (let ((g (and governance (jstring governance "sequenceId" nil))))
                (cond ((and g (> (length g) 0)) g)
                      ((= (length sequence-ids) 1) (first sequence-ids))
                      (t nil))))
         (action (and governance (jstring governance "actionCode" nil))))
    (incf *semantic-dispatch-total*)
    (when base (incf *semantic-dispatch-joined*))
    ;; Escalation guardrail, as in Scala and TypeScript: re:EscalationDetermination
    ;; requires RED. The axiom is open-world, so an unstated status is consistent
    ;; and counted apart from an explicit non-RED, which is a violation. The table
    ;; was exported but never written, so the Semantic Guardrails escalation
    ;; panels could not see this runtime.
    (when (member action '("emergency-dispatch" "urgent-intervention") :test #'equal)
      (let ((rag (and governance (jstring governance "ragStatusCode" nil))))
        (incf (gethash (if (and rag (> (length rag) 0)) rag "unstated") *semantic-escalations* 0))))
    (obj "machineIri" (if base (format nil "~a#machine" base) +json-null+)
         "sequenceIri" (if (and base seq) (format nil "~a#seq-~a" base (sanitize-iri-local seq)) +json-null+)
         "actionCode" (json-null-if-empty action))))

(defun record-perception-event (integration joined)
  (incf (gethash integration *semantic-events* 0))
  (incf (gethash integration *semantic-events-joined* 0) (if joined 1 0))
  (setf *semantic-audit-records* (min 1000 (1+ *semantic-audit-records*))))

(defun metric-line (name help kind labels value)
  "One HELP/TYPE/sample triple. LABELS is an alist; runtime is appended and
the whole set sorted by key, per the contract."
  (let ((all (sort (append labels (list (cons "runtime" +metrics-runtime+)))
                   #'string< :key #'car)))
    (format nil "# HELP ~a ~a~%# TYPE ~a ~a~%~a{~{~a~^,~}} ~d~%"
            name help name kind name
            (mapcar (lambda (kv) (format nil "~a=\"~a\"" (car kv) (cdr kv))) all)
            value)))

(defun sorted-keys (table)
  (let (keys) (maphash (lambda (k v) (declare (ignore v)) (push k keys)) table)
       (sort keys #'string<)))

(defun semantic-metrics-text (sources global-step vector-size last-push-ms)
  (let ((bases (semantics-manifest-bases))
        (out (make-string-output-stream)))
    (write-string (metric-line "perception_engine_sources_total"
                               "Total sensor/test/simulated sources registered." "gauge" nil sources) out)
    (write-string (metric-line "perception_engine_global_step"
                               "Engine globalStep counter (push count since start)." "gauge" nil global-step) out)
    (write-string (metric-line "perception_engine_vector_size"
                               "Configured vector dimension." "gauge" nil vector-size) out)
    (write-string (metric-line "perception_engine_last_push_ms"
                               "Wall-clock timestamp of the last successful push (0 if never)." "gauge" nil last-push-ms) out)
    (write-string (metric-line "semantic_manifest_available"
                               "Corpus OWL semantics manifest resolved (1/0)." "gauge" nil
                               (if (> (hash-table-count bases) 0) 1 0)) out)
    (write-string (metric-line "semantic_manifest_machines"
                               "Machines carrying a semantic identity in the manifest." "gauge" nil
                               (hash-table-count bases)) out)
    (write-string (metric-line "semantic_audit_buffer_records"
                               "re:PerceptionEvent records held in the audit ring buffer." "gauge" nil
                               *semantic-audit-records*) out)
    (dolist (k (sorted-keys *semantic-events*))
      (write-string (metric-line "semantic_perception_events_total"
                                 "re:PerceptionEvent records emitted, by originating integration." "counter"
                                 (list (cons "integration" k)) (gethash k *semantic-events* 0)) out))
    (dolist (k (sorted-keys *semantic-events-joined*))
      (write-string (metric-line "semantic_perception_events_iri_joined_total"
                                 "Perception events whose machine resolved to a corpus ABox IRI." "counter"
                                 (list (cons "integration" k)) (gethash k *semantic-events-joined* 0)) out))
    (write-string (metric-line "semantic_dispatch_records_total"
                               "Dispatch records created with a semantics link." "counter" nil
                               *semantic-dispatch-total*) out)
    (write-string (metric-line "semantic_dispatch_records_iri_joined_total"
                               "Dispatch records whose machine resolved to a corpus ABox IRI." "counter" nil
                               *semantic-dispatch-joined*) out)
    (dolist (k (sorted-keys *semantic-escalations*))
      (write-string (metric-line "semantic_escalation_dispatches_total"
                                 "Escalation-class actions dispatched, by RAG status of the determination." "counter"
                                 (list (cons "rag" k)) (gethash k *semantic-escalations* 0)) out))
    (get-output-stream-string out)))

;; MQTT bridge block, PE_METRICS_CONTRACT.md "MQTT bridge": the names, HELP
;; text and order the TypeScript PE emits, so the Semantic Guardrails MQTT
;; panels read every runtime (RealityEngine_LSP#162). A disabled bridge emits
;; the two gauges at 0 and no counters, as there.
(defun mqtt-metrics-text (bridge)
  (with-output-to-string (out)
    (flet ((line (name help kind value)
             (write-string (metric-line name help kind nil value) out)))
      (if (null bridge)
          (progn
            (line "mqtt_bridge_enabled" "MQTT bridge is configured (1) or disabled (0)." "gauge" 0)
            (line "mqtt_bridge_connected" "MQTT bridge is currently connected to the broker (1/0)." "gauge" 0))
          (let ((stats (mqtt-bridge-stats-snapshot bridge)))
            (flet ((stat (key) (or (cdr (assoc key stats :test #'string=)) 0)))
              (line "mqtt_bridge_enabled" "MQTT bridge is configured (1) or disabled (0)." "gauge" 1)
              (line "mqtt_bridge_connected" "MQTT bridge is currently connected to the broker (1/0)." "gauge"
                    (if (mqtt-bridge-connected-p bridge) 1 0))
              (line "mqtt_messages_received_total" "Total MQTT PUBLISH messages received." "counter"
                    (stat "messagesReceived"))
              (line "mqtt_messages_mapped_total" "Total messages successfully mapped to a region." "counter"
                    (stat "messagesMapped"))
              (line "mqtt_messages_rejected_total" "Total messages rejected by mapping/normalize." "counter"
                    (stat "messagesRejected"))
              (line "mqtt_messages_unmatched_total" "Total messages whose topic matched no rule." "counter"
                    (stat "messagesUnmatched"))
              (line "mqtt_pushes_triggered_total" "Total perceive pushes triggered by MQTT ingest." "counter"
                    (stat "pushesTriggered"))
              (line "mqtt_mappings_loaded" "Number of mapping rules in the registry." "gauge"
                    (length (mqtt-mapping-registry-rules (mqtt-bridge-registry bridge))))))))))

(defstruct perception-state
  clone-previous
  (clone-definitions (make-hash-table :test #'equal))
  engine reality-url localai-url localai-machine-dir push-records started-at
  integrations-config-path integrations-loaded-p integrations-load-error integrations source-mappings
  triggers-enabled-p trigger-dispatch-mode trigger-graphql-url envelopes-created replays-created dispatch-errors
  dropped-no-governance dropped-no-dispatch dropped-catalog-cold
  machine-catalog machine-catalog-lock machine-catalog-refreshed-at
  ;; MACHINE-CATALOG is the on-demand binding cache since option A (#972),
  ;; kept until invalidated per machine by mutation swap or step.redeployed.
  ;; The machines' mutation Sources by machine name (SURFACE_SPEC
  ;; "Re-deployment", #972).
  (mutation-sources (make-hash-table :test #'equal))
  catalog-cold-warned-p
  dispatch-ledger dispatch-ledger-limit
  ;; localAI/MCP invocation ledger (RealityEngine_Machines#152). Mirrors the
  ;; dispatch ledger above: newest first, bounded, so a long-running PE cannot
  ;; grow without bound and both ledgers read alike.
  localai-ledger localai-ledger-limit
  ;; The invoke allow-list: allowedOperations on the localai integration of
  ;; INTEGRATIONS_CONFIG, and the path it came from. NIL = none configured,
  ;; which allows nothing (SURFACE_SPEC.md, localAI invoke contract).
  localai-allowed-operations localai-allowed-source
  ;; HealthKit scope per bridgeId (INGEST_CONTRACT.md, Scope and resync):
  ;; bridgeId -> plist (:declared :generation :types :sensors :resync).
  healthkit-scopes
  ollama-base-url ollama-model ollama-completion-source-mapping-id
  openai-base-url openai-model openai-completion-source-mapping-id openai-api-key
  acp-enabled-p acp-platform acp-surface acp-command acp-gateway-url
  acp-session-key acp-target-agent acp-completion-source-mapping-id
  healthkit-bridge-id healthkit-default-source-mapping-id healthkit-bridge-token
  carekit-bridge-id carekit-default-source-mapping-id carekit-bridge-token
  ;; MQTT bridge — NIL when the bridge isn't configured (no MQTT_BROKER_HOST).
  ;; When non-NIL, owned by the perception service and torn down on stop.
  mqtt-bridge
  ;; The PE half of K-lines (RealityEngine_CI#603): the composition recorder.
  (isre nil)
  ;; K2 / K7 / K8 A2A Framework service (RealityEngine_CI re-a2a-v0.1, #238, #218).
  (a2a nil))

(defun make-perception-state-from-config (&key dimension reality-url localai-url localai-machine-dir)
  (make-perception-state
   :engine (make-perception-engine-state dimension)
   :reality-url reality-url
   :localai-url localai-url
   :localai-machine-dir localai-machine-dir
   :push-records (make-hash-table :test #'equal)
   :started-at (now-ms)
   :integrations-config-path nil
   :integrations-loaded-p nil
   :integrations-load-error nil
   :integrations (arr)
   :source-mappings (make-default-source-mappings)
   :triggers-enabled-p (env-bool "TRIGGERS_ENABLED" nil)
   :trigger-dispatch-mode (env "TRIGGER_DISPATCH_MODE" "dry-run")
   :trigger-graphql-url (env "TRIGGER_GRAPHQL_URL" (format nil "~a/graphql" localai-url))
   :envelopes-created 0
   :replays-created 0
   :dispatch-errors 0
   :dropped-no-governance 0
   :dropped-no-dispatch 0
   :dropped-catalog-cold 0
   :machine-catalog (make-hash-table :test #'equal)
   :machine-catalog-lock (bt:make-lock "machine-catalog")
   ;; 0 means "never successfully loaded". Only a successful fetch sets it, so
   ;; it is the authoritative cold/warm signal — see MACHINE-CATALOG-COLD-P.
   :machine-catalog-refreshed-at 0
   :catalog-cold-warned-p nil
   :dispatch-ledger nil
   ;; A diagnostic window, not an audit trail (INTEGRATION_ROADMAP.md §6 Q2):
   ;; default 256 in every runtime. It was 100 here and in Scala, 256 in C++,
   ;; so one run left different ledger histories on different engines.
   :dispatch-ledger-limit (env-int "TRIGGER_DISPATCH_LEDGER_LIMIT" 256)
   :localai-ledger nil
   :localai-ledger-limit (env-int "LOCALAI_INVOCATION_LEDGER_LIMIT" 256)
   :localai-allowed-operations nil
   :healthkit-scopes (make-hash-table :test #'equal)
   :localai-allowed-source nil
   :ollama-base-url (default-ollama-base-url)
   ;; Canonical default shared by every runtime; override per engine with
   ;; OLLAMA_MODEL. See RealityEngine_CI/docs/OLLAMA_INTEGRATION.md.
   :ollama-model (env "OLLAMA_MODEL" "nemotron-3-nano:4b-mlx")
   :ollama-completion-source-mapping-id (env "OLLAMA_COMPLETION_SOURCE_MAPPING_ID" "agent-completion-risk")
   ;; The local LLM, never a cloud provider by default (owner ruling
   ;; 2026-11-01, SURFACE_SPEC.md § Integrations; RealityEngine_CI#692): the
   ;; Ollama base URL's /v1, so on the TLS lane it follows OLLAMA_BASE_URL to
   ;; Ollama's front rather than naming a plaintext URL of its own.
   :openai-base-url (trim-trailing-slashes
                     (env "OPENAI_BASE_URL" (format nil "~a/v1" (default-ollama-base-url))))
   :openai-model (env "OPENAI_MODEL" "nemotron-3-nano:4b-mlx")
   :openai-completion-source-mapping-id (env "OPENAI_COMPLETION_SOURCE_MAPPING_ID" "agent-completion-risk")
   :openai-api-key (or (env "OPENAI_API_KEY" nil) "")
   :acp-enabled-p (env-bool "ACP_ENABLED" t)
   :acp-platform (env "ACP_PLATFORM" "OpenClaw")
   :acp-surface (env "ACP_SURFACE" "xACP")
   :acp-command (or (env "OPENCLAW_ACP_COMMAND" nil)
                    (env "ACP_COMMAND" "openclaw acp"))
   :acp-gateway-url (or (env "OPENCLAW_GATEWAY_URL" nil)
                        (env "ACP_GATEWAY_URL" "ws://127.0.0.1:18789"))
   :acp-session-key (or (env "OPENCLAW_ACP_SESSION" nil)
                        (env "ACP_SESSION_KEY" "agent:main:main"))
   :acp-target-agent (env "ACP_TARGET_AGENT" "openclaw")
   :acp-completion-source-mapping-id (env "ACP_COMPLETION_SOURCE_MAPPING_ID" "acp-openclaw-completion")
   :healthkit-bridge-id (env "HEALTHKIT_BRIDGE_ID" "healthkit-ios-bridge")
   :healthkit-default-source-mapping-id (env "HEALTHKIT_DEFAULT_SOURCE_MAPPING_ID" "healthkit-activity")
   :healthkit-bridge-token (env "HEALTHKIT_BRIDGE_TOKEN" nil)
   :carekit-bridge-id (env "CAREKIT_BRIDGE_ID" "carekit-ios-bridge")
   :carekit-default-source-mapping-id (env "CAREKIT_DEFAULT_SOURCE_MAPPING_ID" "carekit-task")
   :carekit-bridge-token (env "CAREKIT_BRIDGE_TOKEN" nil)
   :mqtt-bridge nil))

(defun trim-trailing-slashes (value)
  (let ((end (length value)))
    (loop while (and (> end 0) (char= (char value (1- end)) #\/))
          do (decf end))
    (subseq value 0 end)))

(defun default-ollama-base-url ()
  "The engine's local LLM: OLLAMA_BASE_URL, else Ollama on this host. The
OpenAI route defaults to its /v1 (RealityEngine_CI#692)."
  (trim-trailing-slashes (env "OLLAMA_BASE_URL" "http://localhost:11434")))

(defun make-default-source-mappings ()
  (let ((mappings (make-hash-table :test #'equal)))
    (setf (gethash "agent-completion-risk" mappings)
          (obj "id" "agent-completion-risk"
               "sensorIdTemplate" "agent.{agent}.completion"
               "region" (obj "offset" 4200 "length" 4)
               "extract" (obj "type" "json"
                              "pointers" (arr "/completed" "/failed" "/confidence" "/actionClass"))
               "normalize" (obj "mode" "passthrough" "clamp" t)
               "ttlMs" 300000
               "pushMode" "debounced"
               "debounceMs" 250)
          ;; healthkit mappings are keyed by "healthkit:<typeIdentifier>" — no built-in default.
          ;; Operators declare per-type mappings in the integration config.
          (gethash "acp-openclaw-completion" mappings)
          (obj "id" "acp-openclaw-completion"
               "sensorIdTemplate" "acp.openclaw.{agent}.completion"
               "region" (obj "offset" 4210 "length" 4)
               "extract" (obj "type" "json"
                              "pointers" (arr "/completed" "/failed" "/confidence" "/actionClass"))
               "normalize" (obj "mode" "passthrough" "clamp" t)
               "ttlMs" 300000
               "pushMode" "debounced"
               "debounceMs" 250)
          (gethash "carekit-task" mappings)
          (obj "id" "carekit-task"
               "sensorIdTemplate" "carekit.{sampleType}"
               "region" (obj "offset" 4310 "length" 4)
               "ttlMs" 900000
               "pushMode" "debounced"
               "debounceMs" 250))
    mappings))

(defun localai-sensor-specs ()
  (list (list "localai_rag_retrieval" "localai/rag_retrieval" 52 4 30000)
        (list "localai_rag_grading" "localai/rag_grading" 56 4 30000)
        (list "localai_agent_activity" "localai/agent_activity" 64 4 30000)))

(defun localai-machine-files ()
  '("rag_corrective_cycle.json"
    "session_rag_context.json"
    "session_agent_context.json"
    "ai_load_bridge.json"
    "agent_activity_classifier.json"))

(defun sensor-exists-p (engine sensor-id)
  (find sensor-id (object-values (perception-engine-sources engine))
        :test #'string=
        :key #'source-sensor-id))

(defun bootstrap-localai (state)
  (let ((registered nil)
        (skipped nil)
        (failed nil)
        (imported nil)
        (engine (perception-state-engine state)))
    (dolist (spec (localai-sensor-specs))
      (destructuring-bind (sensor-id name offset length ttl-ms) spec
        (if (sensor-exists-p engine sensor-id)
            (push sensor-id skipped)
            (let ((source (ensure-source-id
                           engine
                           ;; Declared complete and INACTIVE (contract 2a).
                           ;; Activity is earned by the first value: a localai
                           ;; sensor that has never been fed must report
                           ;; inactive at every observation point, and only
                           ;; RECORD-SENSOR-VALUE may originate it.
                           (make-source :id sensor-id
                                        :kind "sensor"
                                        :name name
                                        :active-p nil
                                        :region (make-region :offset offset :length length)
                                        :sensor-id sensor-id
                                        :last-value nil
                                        :last-updated 0
                                        :ttl-ms ttl-ms
                                        :origin "localai"))))
              (push (source-json source) registered)))))
    (dolist (filename (localai-machine-files))
      (let ((path (merge-pathnames filename (uiop:ensure-directory-pathname (perception-state-localai-machine-dir state)))))
        (handler-case
            (let ((raw (safe-read-file path)))
              (push (http-post-json (format nil "~a/api/machines" (perception-state-reality-url state))
                                    (parse-json raw))
                    imported))
          (error (condition)
            (push (obj "file" filename "error" (princ-to-string condition)) failed)))))
    (obj "success" t
         "registeredSensors" (vectorize (nreverse registered))
         "skippedSensors" (vectorize (nreverse skipped))
         "importedMachines" (vectorize (nreverse imported))
         "skippedMachines" (arr)
         "failedMachines" (vectorize (nreverse failed))
         "localAIBaseUrl" (perception-state-localai-url state))))

(defun consolidate-stale-test-sources (engine)
  "Migration: prior bootstrap shapes created one source per sequence;
clear any group of >1 test source for the same machineId so the
consolidated source replaces them.  Idempotent for single-source
machines."
  (let ((sources-table (perception-engine-sources engine))
        (per-machine (make-hash-table :test #'equal)))
    (maphash (lambda (id src)
               (when (and (string= (source-kind src) "test")
                          (source-machine-id src))
                 (push id (gethash (source-machine-id src) per-machine))))
             sources-table)
    (maphash (lambda (_mid ids)
               (declare (ignore _mid))
               (when (> (length ids) 1)
                 (dolist (id ids) (remhash id sources-table))))
             per-machine)))

(defun bootstrap-test-sources-from-machines (state)
  "Fetch /api/machines from the Reality Engine and materialize one
consolidated test source per machine — its `inputs` is the flat
concatenation of every authored inputSequence, so the first sequence
completes before the second begins and `loop=t` wraps the entire set.
Per-sequence boundaries live in metadata.segments for UI display."
  (consolidate-stale-test-sources (perception-state-engine state))
  (let* ((engine (perception-state-engine state))
         (sources-table (perception-engine-sources engine))
         (existing (make-hash-table :test #'equal))
         (created 0) (skipped 0) (machines-seen 0) (errors nil))
    (maphash (lambda (_ src)
               (declare (ignore _))
               (when (and (string= (source-kind src) "test")
                          (source-machine-id src))
                 (setf (gethash (source-machine-id src) existing) t)))
             sources-table)
    (let ((data (handler-case
                    (http-get-json (format nil "~a/api/machines"
                                           (perception-state-reality-url state)))
                  (error (c) (push (princ-to-string c) errors) nil))))
      (when data
        (let ((machines (jarray-list (or (jget data "machines") (arr)))))
          (setf machines-seen (length machines))
          (dolist (machine machines)
            (let* ((mid (jstring machine "id" nil))
                   (mname (or (jstring machine "name" nil) mid))
                   (mapping (jget machine "perceptualMapping"))
                   (input-region (and (jobject-p mapping) (jget mapping "input")))
                   (metadata (jget machine "metadata"))
                   (input-sequences
                    (and (jobject-p metadata)
                         (jarray-list (or (jget metadata "inputSequences") (arr))))))
              (cond
                ;; A corpus machine is (re)loaded whether or not a source
                ;; already claims to describe it. `ensure-source-id` keys on
                ;; test-<machineId>, so a reload replaces in place rather than
                ;; duplicating. Nothing in an existing source says whether its
                ;; machine still has the same CESs, interconnections or regions
                ;; — a redefined machine may replace the old one entirely — so
                ;; skipping the rebuild keeps a source describing a machine
                ;; that no longer exists. PE_SOURCE_MERGE=true restores the skip.
                ;; Default TRUE: skip a machine that already has a source.
                ;;
                ;; This defaulted to NIL, so every bootstrap rebuilt every
                ;; source — and counted each rebuild as `created`, reporting
                ;; 1336 created while the source count stayed at 1351 with no
                ;; new names and no duplicates. CPP and Scala skip and report 0
                ;; (RealityEngine_CI#413).
                ;;
                ;; The concern below is real and is why the default was NIL: a
                ;; machine redefined since its source was built keeps a source
                ;; describing the old definition. SURFACE_SPEC answers it — a
                ;; redefined corpus is reloaded rather than merged, and
                ;; PE_SOURCE_MERGE=false still forces the rebuild — and weighs
                ;; it against the cost of not skipping, which is that every
                ;; cross-runtime comparison arms its stimulus with this call and
                ;; a rebuild on one runtime is different work from a skip on two.
                ((or (null mid)
                     (and (env-bool "PE_SOURCE_MERGE" t) (gethash mid existing))
                     (not (jobject-p input-region))
                     (null input-sequences))
                 (incf skipped))
                (t
                 (let ((concat-inputs nil) (segments nil))
                   (dolist (seq input-sequences)
                     (let ((vectors (jarray-list (or (jget seq "events") (arr))))
                           (seq-name (or (jstring seq "name" nil) "Test sequence")))
                       (when vectors
                         (push (obj "name" seq-name "length" (length vectors)) segments)
                         (dolist (v vectors)
                           (push (numbers-from-json v) concat-inputs)))))
                   (if concat-inputs
                       (let* ((seg-list (nreverse segments))
                              (inputs-list (nreverse concat-inputs))
                              (label (if (= 1 (length seg-list))
                                         (jstring (first seg-list) "name" "Test")
                                         (format nil "~a sequences" (length seg-list))))
                              (src (make-source
                                    :id (format nil "test-~a" mid)
                                    :kind "test"
                                    :name (format nil "~a / ~a" mname label)
                                    ;; Inactive by default. Activating every
                                    ;; machine source made all three runtimes
                                    ;; replay their input sequences on every
                                    ;; push and the divergence went three-way
                                    ;; rather than away (RealityEngine_Scala#43).
                                    ;; PE_SOURCE_ACTIVATE_ON_LOAD=true turns it
                                    ;; on for a deliberate experiment.
                                    :active-p (env-bool "PE_SOURCE_ACTIVATE_ON_LOAD" nil)
                                    :region (make-region
                                             :offset (truncate (or (jnumber input-region "offset" 0) 0))
                                             :length (truncate (or (jnumber input-region "length" 0) 0)))
                                    :machine-id mid
                                    :machine-name mname
                                    :sequence-name label
                                    :sequence-metadata (obj "segments" (vectorize seg-list))
                                    :test-sequence (obj)
                                    :inputs inputs-list
                                    :cursor 0
                                    :loop-p t)))
                         (ensure-source-id engine src)
                         (setf (gethash mid existing) t)
                         (incf created))
                       (incf skipped))))))))))
    (obj "created" created
         "errors" (vectorize (mapcar #'identity errors))
         "machinesSeen" machines-seen
         "skipped" skipped
         "success" (json-bool t))))

(defun canonical-bootstrap-summary-json (summary)
  (format nil "{\"created\":~d,\"errors\":~a,\"machinesSeen\":~d,\"skipped\":~d,\"success\":~a}"
          (truncate (or (jnumber summary "created" 0) 0))
          (json-stringify (or (jget summary "errors" nil) (arr)))
          (truncate (or (jnumber summary "machinesSeen" 0) 0))
          (truncate (or (jnumber summary "skipped" 0) 0))
          (if (jbool summary "success" nil) "true" "false")))

(defun localai-status-json (state)
  (let ((sensors nil))
    (dolist (spec (localai-sensor-specs))
      (destructuring-bind (sensor-id name offset length ttl-ms) spec
        (declare (ignore ttl-ms))
        (push (obj "sensorId" sensor-id
                   "name" name
                   "region" (region-json (make-region :offset offset :length length))
                   "registered" (json-bool (sensor-exists-p (perception-state-engine state) sensor-id)))
              sensors)))
    (obj "localAIBaseUrl" (perception-state-localai-url state)
         "reachable" +json-false+
         "root" +json-null+
         "health" +json-null+
         "sensors" (vectorize (nreverse sensors))
         "machineDirectory" (perception-state-localai-machine-dir state))))

(defun localai-catalog-json (state)
  "Shape settled 3-of-3 (SURFACE_SPEC.md, localAI invoke contract). The allow-list
is the configured policy, verbatim; graphSchema and recentGraphQLEvents are
fetched from localAIStack, null when it does not answer."
  (let ((base (perception-state-localai-url state)))
    (obj "success" t
         "status" (localai-status-json state)
         "graphSchema" (handler-case (http-get-json (format nil "~a/graph/schema" base))
                         (error () +json-null+))
         "recentGraphQLEvents" (handler-case (http-get-json (format nil "~a/graphql/events" base))
                                 (error () +json-null+))
         "invokeEndpoint" "/api/integrations/localai/invoke"
         "allowedEndpoints" (vectorize (localai-allowed-operations state))
         "allowedEndpointsSource" (or (perception-state-localai-allowed-source state) +json-null+)
         "realityBridge" (obj "sensors" (vectorize '("localai_rag_retrieval"
                                                      "localai_rag_grading"
                                                      "localai_agent_activity"))
                              "bootstrapEndpoint" "/api/integrations/localai/bootstrap"
                              "signalEndpoint" "/api/signals"))))

(defun localai-allowed-operations (state)
  (jarray-list (perception-state-localai-allowed-operations state)))

(defun localai-operation-for-id (state method path)
  "The configured operation's id for exactly (METHOD, PATH), or NIL. No prefixes
and no \"/\" wildcard: this used to prefix-match, and allowed \"/\"."
  (loop for op in (localai-allowed-operations state)
        when (and (string-equal (jstring op "method" "") method)
                  (equal (jstring op "path" nil) path))
          return (jstring op "id" nil)))

(defun record-localai-invocation (state record)
  "Append one invocation record, newest first, bounded like the dispatch ledger."
  (push record (perception-state-localai-ledger state))
  (when (> (length (perception-state-localai-ledger state))
           (perception-state-localai-ledger-limit state))
    (setf (perception-state-localai-ledger state)
          (subseq (perception-state-localai-ledger state)
                  0
                  (perception-state-localai-ledger-limit state))))
  record)

(defun localai-ledger-json (state)
  "GET /api/integrations/localai/ledger — wire-compatible with the C++ PE.

Records are returned oldest-first to match the C++ ring, which appends; this
implementation pushes, so the stored list is reversed on the way out rather than
letting the two runtimes disagree on order for the same endpoint."
  (obj "provider" "localai"
       "endpoint" (perception-state-localai-url state)
       "records" (vectorize (reverse (perception-state-localai-ledger state)))))

(defun invoke-localai (state body)
  (let* ((endpoint (or (jstring body "endpoint" nil) (jstring body "path" nil)))
         (method nil)
         ;; The correlation id is what lets a completion write-back be joined to
         ;; the invocation that justified it. Taken from the caller when given so
         ;; an existing chain is preserved, minted otherwise so no record is left
         ;; unjoinable.
         (correlation-id (or (jstring body "correlationId" nil) (make-id "localai-invocation")))
         (invocation-id (make-id "localai-inv"))
         (started-at (now-ms)))
    ;; Returns (STATUS . BODY): SURFACE_SPEC.md, localAI invoke contract.
    (unless (and endpoint (plusp (length endpoint)))
      (return-from invoke-localai
        (cons 400 (obj "success" +json-false+ "error" "localAI invocation requires endpoint or path"))))
    (unless (char= (char endpoint 0) #\/)
      (setf endpoint (format nil "/~a" endpoint)))
    ;; METHOD defaults to the allowed operation's own method for this path.
    (let ((route-path (first (split-string endpoint #\?))))
      (setf method (string-upcase
                    (or (jstring body "method" nil)
                        (loop for op in (localai-allowed-operations state)
                              when (equal (jstring op "path" nil) route-path)
                                return (jstring op "method" nil))
                        "POST"))))
    (labels ((carry (key into)
               ;; Machine and sequence are recorded only when the caller names
               ;; them. An invocation with no authored occasion is a detectable
               ;; condition; inventing one would hide it.
               (let ((v (jstring body key nil)))
                 (if (and v (plusp (length v))) (append into (list key v)) into)))
             (record (success operation-id response error)
               (let ((fields (list "id" invocation-id
                                   "correlationId" correlation-id
                                   "provider" "localai"
                                   "endpoint" endpoint
                                   "method" method
                                   "startedAt" started-at
                                   "completedAt" (now-ms)
                                   "success" (if success t +json-false+))))
                 (when operation-id (setf fields (append fields (list "operationId" operation-id))))
                 (dolist (k '("machineName" "sequenceId" "requestClass" "resultClass"))
                   (setf fields (carry k fields)))
                 (when error (setf fields (append fields (list "error" error))))
                 ;; The response is summarised, never stored whole: a ledger
                 ;; holding every RAG passage becomes the largest object in the
                 ;; process and is read by nobody. What a trace needs is that
                 ;; evidence existed and where it came from.
                 (when response
                   (setf fields (append fields
                                        (list "evidence"
                                              (obj "uri" (format nil "~a~a" (perception-state-localai-url state) endpoint)
                                                   "shape" "object")))))
                 (record-localai-invocation state (apply #'obj fields)))))
      (let ((operation-id (localai-operation-for-id state method (first (split-string endpoint #\?)))))
        (unless (and operation-id (not (search ".." endpoint)) (not (search "//" endpoint)))
          ;; Recorded before the refusal is returned. An attempt on a forbidden
          ;; endpoint is exactly the event a runtime trace must carry, and an
          ;; unrecorded path loses it entirely.
          (record nil nil nil "endpoint is not allowed")
          (return-from invoke-localai
            (cons 403 (obj "success" +json-false+ "endpoint" endpoint "method" method
                           "correlationId" correlation-id "invocationId" invocation-id
                           "error" "localAI endpoint is not allowed"))))
        (handler-case
            (let ((response (if (string= method "GET")
                                (http-get-json (format nil "~a~a" (perception-state-localai-url state) endpoint))
                                (http-post-json (format nil "~a~a" (perception-state-localai-url state) endpoint)
                                                (or (jget body "payload") (jget body "body") (obj))))))
              (record t operation-id response nil)
              (cons 200 (obj "success" t "endpoint" endpoint "method" method
                             "correlationId" correlation-id "invocationId" invocation-id
                             "response" response)))
          (error (condition)
            ;; A call that failed is still a call that was made. A ledger of
            ;; successes cannot answer "was this attempted".
            (record nil operation-id nil (princ-to-string condition))
            (cons 502 (obj "success" +json-false+ "endpoint" endpoint "method" method
                           "correlationId" correlation-id "invocationId" invocation-id
                           "error" (princ-to-string condition)))))))))

(defun load-integrations-config (state)
  (let* ((configured (env "INTEGRATIONS_CONFIG" nil))
         (default (probe-file "config/integrations.json"))
         (path (or configured (and default (namestring default)))))
    (when path
      (setf (perception-state-integrations-config-path state) path)
      (handler-case
          (let* ((root (parse-json (safe-read-file path)))
                 (integrations (or (jget root "integrations") (arr)))
                 (source-mappings (or (jget root "sourceMappings") (arr))))
            (when (jarray-p source-mappings)
              (dolist (mapping (jarray-list source-mappings))
                (let ((id (jstring mapping "id" nil)))
                  (when id
                    (setf (gethash id (perception-state-source-mappings state)) mapping)))))
            (when (jarray-p integrations)
              (dolist (item (jarray-list integrations))
                (let ((kind (jstring item "kind" "")))
                  (cond
                    ((string= kind "localai")
                     (when (jarray-p (jget item "allowedOperations"))
                       (setf (perception-state-localai-allowed-operations state) (jget item "allowedOperations")
                             (perception-state-localai-allowed-source state) path)))
                    ((string= kind "ollama")
                     ;; The registry supplies defaults; an explicit environment
                     ;; variable outranks them. This applied the file's values
                     ;; unconditionally, so OLLAMA_BASE_URL and OLLAMA_MODEL
                     ;; were silently discarded — including from an
                     ;; integration entry marked "enabled": false. C++ and
                     ;; Scala both let the environment win, so a lane pinning
                     ;; one model across the three runtimes got two of them
                     ;; (#44).
                     (when (and (jstring item "baseUrl" nil)
                                (not (env-set-p "OLLAMA_BASE_URL")))
                       (setf (perception-state-ollama-base-url state)
                             (trim-trailing-slashes (jstring item "baseUrl"))))
                     (when (and (jstring item "model" nil)
                                (not (env-set-p "OLLAMA_MODEL")))
                       (setf (perception-state-ollama-model state) (jstring item "model")))
                     (when (jstring item "completionSourceMappingId" nil)
                       (setf (perception-state-ollama-completion-source-mapping-id state)
                             (jstring item "completionSourceMappingId"))))
                    ((string= kind "openai")
                     ;; The environment wins over the file, as for Ollama
                     ;; above and in the C++ PE.
                     (when (and (jstring item "baseUrl" nil)
                                (not (env-set-p "OPENAI_BASE_URL")))
                       (setf (perception-state-openai-base-url state)
                             (trim-trailing-slashes (jstring item "baseUrl"))))
                     (when (and (jstring item "model" nil)
                                (not (env-set-p "OPENAI_MODEL")))
                       (setf (perception-state-openai-model state) (jstring item "model")))
                     (when (jstring item "completionSourceMappingId" nil)
                       (setf (perception-state-openai-completion-source-mapping-id state)
                             (jstring item "completionSourceMappingId"))))
                    ((or (string= kind "acp") (string= kind "openclaw-acp"))
                     (setf (perception-state-acp-enabled-p state)
                           (jbool item "enabled" (perception-state-acp-enabled-p state)))
                     (when (jstring item "platform" nil)
                       (setf (perception-state-acp-platform state) (jstring item "platform")))
                     (when (jstring item "surface" nil)
                       (setf (perception-state-acp-surface state) (jstring item "surface")))
                     (when (jstring item "command" nil)
                       (setf (perception-state-acp-command state) (jstring item "command")))
                     (when (jstring item "gatewayUrl" nil)
                       (setf (perception-state-acp-gateway-url state) (jstring item "gatewayUrl")))
                     (when (jstring item "sessionKey" nil)
                       (setf (perception-state-acp-session-key state) (jstring item "sessionKey")))
                     (when (jstring item "targetAgent" nil)
                       (setf (perception-state-acp-target-agent state) (jstring item "targetAgent")))
                     (when (jstring item "completionSourceMappingId" nil)
                       (setf (perception-state-acp-completion-source-mapping-id state)
                             (jstring item "completionSourceMappingId"))))
                    ((string= kind "healthkit")
                     (when (jstring item "bridgeId" nil)
                       (setf (perception-state-healthkit-bridge-id state) (jstring item "bridgeId")))
                     (when (jstring item "defaultSourceMappingId" nil)
                       (setf (perception-state-healthkit-default-source-mapping-id state)
                              (jstring item "defaultSourceMappingId"))))
                    ((string= kind "carekit")
                     (when (jstring item "bridgeId" nil)
                       (setf (perception-state-carekit-bridge-id state) (jstring item "bridgeId")))
                     (when (jstring item "defaultSourceMappingId" nil)
                       (setf (perception-state-carekit-default-source-mapping-id state)
                              (jstring item "defaultSourceMappingId"))))))))
            (setf (perception-state-integrations state) integrations
                  (perception-state-integrations-loaded-p state) t
                  (perception-state-integrations-load-error state) nil))
        (error (condition)
          (setf (perception-state-integrations-loaded-p state) nil
                (perception-state-integrations-load-error state) (princ-to-string condition))))))
  state)

(defun source-mapping-by-id (state id)
  (when id (gethash id (perception-state-source-mappings state))))

(defun replace-all-substrings (value token replacement)
  (let ((out value)
        (start 0))
    (loop for pos = (search token out :start2 start)
          while pos
          do (setf out (concatenate 'string
                                    (subseq out 0 pos)
                                    replacement
                                    (subseq out (+ pos (length token)))))
             (setf start (+ pos (length replacement))))
    out))

(defun source-id-part (value)
  (let ((text (or value "unknown")))
    (with-output-to-string (out)
      (loop for ch across text
            do (write-char (if (or (alphanumericp ch) (member ch '(#\- #\_) :test #'char=))
                               (char-downcase ch)
                               #\-)
                           out)))))

(defun render-sensor-template (template bindings)
  (let ((out template))
    (dolist (binding bindings)
      (setf out (replace-all-substrings out
                                        (format nil "{~a}" (car binding))
                                        (source-id-part (cdr binding)))))
    out))

(defun commit-signal-source (state sensor-id name region values ttl-ms &optional origin)
  (let* ((engine (perception-state-engine state))
         (source (sensor-exists-p engine sensor-id)))
    (unless source
      (setf source (ensure-source-id
                    engine
                    ;; Declared inactive; the RECORD-SENSOR-VALUE below is
                    ;; what earns activity, so an empty signal body cannot
                    ;; provision a live-looking source (contract 2a/2b).
                    (make-source :id sensor-id
                                 :kind "sensor"
                                 :name name
                                 :active-p nil
                                 :region region
                                 :sensor-id sensor-id
                                 :last-value nil
                                 :last-updated 0
                                 :ttl-ms ttl-ms
                                 :origin origin))))
    (when origin (setf (source-origin source) origin))
    (setf (source-name source) name
          (source-region source) region
          (source-ttl-ms source) ttl-ms)
    (record-sensor-value source values)
    source))

(defun signal-body-region (body values)
  (if (jobject-p (jget body "region"))
      (make-region-from-json (jget body "region"))
      (make-region :offset 0 :length (length values))))

(defun ingest-signal-body (state body &key default-sensor-id default-name default-region default-ttl-ms)
  (let* ((values (numbers-from-json (or (jget body "values") (jget body "vector") (arr))))
         (sensor-id (or (jstring body "sensorId" nil)
                        (jstring body "id" nil)
                        default-sensor-id
                        "localai_agent_activity"))
         (name (or (jstring body "name" nil) default-name sensor-id))
         (region (or default-region (signal-body-region body values)))
         (ttl-ms (or (jnumber body "ttlMs" nil) default-ttl-ms 30000))
         (source (commit-signal-source state sensor-id name region values ttl-ms
                                       (or (jstring body "origin" nil) "signal")))
         (push-result +json-null+))
    (when (jbool body "triggerPush" nil)
      (setf push-result (push-perception state (not (jbool body "compactPush" nil)))))
    (obj "success" t
         "sensorId" sensor-id
         "source" (source-json source)
         "push" push-result
         "timestamp" (now-ms))))

(defun select-keys (object keys)
  "A new object holding only KEYS of OBJECT that are present."
  (let ((out (obj)))
    (when (hash-table-p object)
      (dolist (k keys)
        (multiple-value-bind (v found) (gethash k object)
          (when found (setf (gethash k out) v)))))
    out))

(defun integrations-status-json (state)
  "The summary of the loaded INTEGRATIONS_CONFIG, byte-compared 5-of-5
(RealityEngine_CI SURFACE_SPEC.md \"A2A Framework Surface\", owner ruling
RealityEngine_CI#1226). Each integration's sub-object is its configuration
summary; probe results and contracts stay on its own status route."
  (let* ((configured (perception-state-integrations state))
         (integrations (if (jarray-p configured)
                           (vectorize (mapcar (lambda (item)
                                                (obj "id" (jstring item "id" "")
                                                     "kind" (jstring item "kind" "")
                                                     "enabled" (json-bool (jbool item "enabled" nil))))
                                              (jarray-list configured)))
                           (arr)))
         (mappings (perception-state-source-mappings state))
         (ids (object-keys-sorted mappings)))
    (obj "loaded" (json-bool (perception-state-integrations-loaded-p state))
         "path" (or (perception-state-integrations-config-path state) +json-null+)
         "error" (or (perception-state-integrations-load-error state) +json-null+)
         "integrationCount" (length integrations)
         "sourceMappingCount" (length ids)
         "integrations" integrations
         "sourceMappings" (vectorize
                           (mapcar (lambda (id)
                                     (let ((m (gethash id mappings)))
                                       (obj "id" id
                                            "sensorId" (jstring m "sensorId" "")
                                            "sensorIdTemplate" (jstring m "sensorIdTemplate" "")
                                            "region" (let ((r (jget m "region"))) (if (jobject-p r) r +json-null+))
                                            "ttlMs" (or (jnumber m "ttlMs" nil) +json-null+))))
                                   ids))
         "completionEndpoint" "/api/integrations/completions"
         "ollama" (select-keys (ollama-status-json state nil)
                               '("baseUrl" "completionSourceMappingId" "dispatchEndpoint" "model" "statusEndpoint"))
         "openai" (select-keys (openai-status-json state nil)
                               '("baseUrl" "completionSourceMappingId" "dispatchEndpoint" "hasApiKey" "model" "statusEndpoint"))
         "acp" (acp-status-json state)
         "healthkit" (select-keys (healthkit-status-json state)
                                  '("bridgeId" "ingestEndpoint" "registryKey" "statusEndpoint" "tokenConfigured"))
         "carekit" (select-keys (carekit-status-json state)
                                '("bridgeId" "defaultSourceMappingId" "ingestEndpoint" "statusEndpoint" "tokenConfigured")))))

(defun triggers-status-json (state)
  "Shape settled 3-of-3 in RealityEngine_CI SURFACE_SPEC.md, \"Dispatch surface
shapes\": every runtime emits exactly these keys. graphqlUrl became
graphqlEndpoint and ledgerSize became records, the names consumers read."
  (let ((catalog-size (bt:with-lock-held ((perception-state-machine-catalog-lock state))
                        (hash-table-count (perception-state-machine-catalog state)))))
    (obj "participation" (if (perception-state-triggers-enabled-p state) "active" "not-active")
         "enabled" (json-bool (perception-state-triggers-enabled-p state))
         "mode" (perception-state-trigger-dispatch-mode state)
         "graphqlEndpoint" (perception-state-trigger-graphql-url state)
         "envelopesCreated" (perception-state-envelopes-created state)
         "dispatchErrors" (perception-state-dispatch-errors state)
         "droppedNoGovernance" (perception-state-dropped-no-governance state)
         "droppedNoDispatch" (perception-state-dropped-no-dispatch state)
         ;; Additive: dispatches dropped because the catalog had never loaded.
         ;; Previously these inflated droppedNoDispatch, which reads as "the
         ;; machine declares no agent/trigger" — the opposite of the truth (#63).
         "droppedCatalogCold" (perception-state-dropped-catalog-cold state)
         "replaysCreated" (perception-state-replays-created state)
         "machineCatalogSize" catalog-size
         "machineCatalogCold" (json-bool (machine-catalog-cold-p state))
         "machineCatalogRefreshedAt" (perception-state-machine-catalog-refreshed-at state)
         "records" (length (perception-state-dispatch-ledger state)))))

(defun dispatch-record-json (record)
  record)

(defun ledger-json (state)
  "{enabled, mode, records}, records oldest first (SURFACE_SPEC.md, Dispatch
surface shapes). The ledger list is kept newest first so PUSH and the ring trim
stay cheap; it is reversed here, at the wire."
  (obj "enabled" (json-bool (perception-state-triggers-enabled-p state))
       "mode" (perception-state-trigger-dispatch-mode state)
       "records" (vectorize (mapcar #'dispatch-record-json
                                    (reverse (perception-state-dispatch-ledger state))))))

(defun lookup-dispatch-record (state id)
  (find id (perception-state-dispatch-ledger state)
        :test #'string=
        :key (lambda (record) (jstring record "id" ""))))

(defun update-dispatch-record (state id body)
  "PATCH semantics settled 3-of-3 (SURFACE_SPEC.md, Dispatch surface shapes):
status, error, clearError, attempts or incrementAttempts, providerReceipt
(merged), and provider/adapter/externalRunId folded into providerReceipt. Any
other field is ignored, so the envelope cannot be rewritten."
  (let ((record (lookup-dispatch-record state id)))
    (unless record
      (return-from update-dispatch-record nil))
    (let ((status (jstring body "status" nil)))
      (when status (setf (jget record "status") status)))
    (let ((err (jstring body "error" nil)))
      (when err (setf (jget record "error") err)))
    (when (jbool body "clearError" nil)
      (setf (jget record "error") +json-null+))
    (let ((attempts (jnumber body "attempts" nil)))
      (cond (attempts (setf (jget record "attempts") attempts))
            ((jbool body "incrementAttempts" nil)
             (setf (jget record "attempts") (1+ (or (jnumber record "attempts" nil) 0))))))
    (let* ((existing (jget record "providerReceipt"))
           (receipt (if (jobject-p existing) existing (obj)))
           (changed nil))
      (when (jobject-p (jget body "providerReceipt"))
        (maphash (lambda (k v) (setf (gethash k receipt) v changed t))
                 (jget body "providerReceipt")))
      (dolist (field '("provider" "adapter" "externalRunId"))
        (let ((value (jstring body field nil)))
          (when value (setf (gethash field receipt) value changed t))))
      (when changed (setf (jget record "providerReceipt") receipt)))
    (setf (jget record "updatedAt") (now-ms))
    record))

(defun replay-dispatch-record (state dispatch-id &key fresh-ids)
  "POST /api/dispatch/records/:id/replay, settled 3-of-3 (SURFACE_SPEC.md,
\"Dispatch replay\"; INTEGRATION_ROADMAP §6 Q6). A new record re-emitting the
original's envelope: mode replay, replayOf set, delivery state reset, no
provider called. With FRESH-IDS the envelope and correlation ids are re-minted,
in the envelope too. Implemented long before any route called it (#100)."
  (let ((original (lookup-dispatch-record state dispatch-id)))
    (when original
      (let* ((now (now-ms))
             (envelope-id (if fresh-ids (make-id "trigger-envelope") (jstring original "envelopeId" "")))
             (correlation-id (if fresh-ids (make-id "trigger-correlation") (jstring original "correlationId" "")))
             (envelope (let ((e (jget original "envelope")))
                         (if (and fresh-ids (jobject-p e))
                             (let ((copy (make-hash-table :test #'equal)))
                               (maphash (lambda (k v) (setf (gethash k copy) v)) e)
                               (setf (gethash "envelopeId" copy) envelope-id
                                     (gethash "correlationId" copy) correlation-id
                                     (gethash "emittedAtMs" copy) now)
                               copy)
                             (or e +json-null+))))
             (record (obj "id" (make-id "dispatch")
                          "envelopeId" envelope-id
                          "correlationId" correlation-id
                          "status" "recorded"
                          "mode" "replay"
                          "replayOf" dispatch-id
                          "clock" (pe-event-clock)
                          "target" (or (jget original "target") +json-null+)
                          "machineId" (or (jstring original "machineId" nil) "")
                          "sequenceIds" (vectorize (jarray-list (jget original "sequenceIds")))
                          "ragStatusCode" (json-null-if-empty (jstring original "ragStatusCode" nil))
                          "processStatus" (json-null-if-empty (jstring original "processStatus" nil))
                          "providerReceipt" +json-null+ "error" +json-null+
                          "semantics" (or (jget original "semantics")
                                          (obj "machineIri" +json-null+ "sequenceIri" +json-null+
                                               "actionCode" +json-null+))
                          "attempts" 0 "createdAt" now "updatedAt" now
                          "envelope" envelope)))
        (push record (perception-state-dispatch-ledger state))
        (when (> (length (perception-state-dispatch-ledger state))
                 (perception-state-dispatch-ledger-limit state))
          (setf (perception-state-dispatch-ledger state)
                (subseq (perception-state-dispatch-ledger state)
                        0 (perception-state-dispatch-ledger-limit state))))
        (incf (perception-state-envelopes-created state))
        (incf (perception-state-replays-created state))
        record))))

(defun note-catalog-cold-drop (state machine-id)
  "Log the first dispatch dropped to a cold catalog, once per process.

The drop path is per-operation per-push, so logging every one would bury the
signal it is meant to raise.  One line names the condition and points at the
durable counter; `droppedCatalogCold` on /api/triggers/status carries the rest."
  (unless (perception-state-catalog-cold-warned-p state)
    (setf (perception-state-catalog-cold-warned-p state) t)
    (format *error-output*
            "~&[dispatch] dropping dispatch for machine ~a: machine catalog has never loaded (RE at ~a). This is not a no-binding decision. Subsequent cold drops are counted in droppedCatalogCold, not logged.~%"
            machine-id (perception-state-reality-url state))))

(defun machine-catalog-cold-p (state)
  "True until the catalog has successfully loaded at least once.

Distinct from \"loaded, and this machine is not in it\".  MACHINE-CATALOG-
REFRESHED-AT starts at 0 and is only ever written by a successful fetch, so 0
is an unambiguous never-loaded marker."
  (zerop (or (perception-state-machine-catalog-refreshed-at state) 0)))

(defun get-cached-machine (state machine-id)
  "O(1) thread-safe lookup of a machine from the local catalog.
Returns NIL when the machine is absent or the catalog is still warming up."
  (bt:with-lock-held ((perception-state-machine-catalog-lock state))
    (gethash machine-id (perception-state-machine-catalog state))))

(defun path-segment (raw)
  "RAW as one URL path segment, percent-encoded (RFC 3986 unreserved kept)."
  (with-output-to-string (out)
    (loop for byte across (sb-ext:string-to-octets raw :external-format :utf-8)
          for ch = (code-char byte)
          do (if (or (char<= #\a ch #\z) (char<= #\A ch #\Z) (char<= #\0 ch #\9) (find ch "-._~"))
                 (write-char ch out)
                 (format out "%~2,'0X" byte)))))

(defun fetch-machine-for-dispatch (state machine-id)
  "The machine record for MACHINE-ID from the binding cache, filled on demand
by GET /api/machines/:id on the RE the first time it is needed (option A,
RealityEngine_CI#972): one entry per machine that has needed one, never the
corpus. Returns (values MACHINE FAILED-P): FAILED-P when the RE could not be
asked, so the drop says nothing about the machine; MACHINE NIL with FAILED-P
NIL when the RE does not hold it."
  (let ((cached (get-cached-machine state machine-id)))
    (when cached (return-from fetch-machine-for-dispatch (values cached nil))))
  (handler-case
      (let* ((body (http-get-json (format nil "~a/api/machines/~a" (perception-state-reality-url state)
                                          (path-segment machine-id))))
             (machine (and (jobject-p body) (jget body "machine"))))
        (if (jobject-p machine)
            (progn
              (bt:with-lock-held ((perception-state-machine-catalog-lock state))
                (setf (gethash machine-id (perception-state-machine-catalog state)) machine
                      (perception-state-machine-catalog-refreshed-at state) (now-ms)))
              (values machine nil))
            (values nil nil)))
    (error () (values nil t))))

(defstruct mutation-source id machine-id cell (queue nil) (presenting nil) (swaps-refused 0))

(defun re-refusal-status (answer)
  "The status a refusal the RE answered names (the client reads bodies)."
  (let ((e (or (jstring answer "error" nil) "")))
    (cond ((string= e "Machine not found") 404)
          ((or (eql 0 (search "a clone" e)) (eql 0 (search "no prepared form" e))) 409)
          ((or (search "not disjoint" e) (search "keeps the machine's name" e)) 422)
          (t 400))))

(defun accept-mutation (state key body)
  "POST /api/machines/:id/mutation: the RE names the machine and its
notification cell, then prepares the mutation (the body, unread); the
machine's Source queues the digest and announces it at the next step."
  (let* ((seg (path-segment (hunchentoot:url-decode key)))
         (url (perception-state-reality-url state))
         (named (handler-case (http-get-json (format nil "~a/api/machines/~a/prepared" url seg))
                  (error (e) (return-from accept-mutation (list 502 (obj "error" (princ-to-string e))))))))
    (unless (jstring named "machine" nil)
      (return-from accept-mutation (list 404 (obj "error" "Machine not found"))))
    (let ((cell (jget named "notificationCell")))
      (unless (numberp cell)
        (return-from accept-mutation (list 409 (obj "error" "machine declares no notification cell"))))
      (let* ((answer (handler-case (http-post-json (format nil "~a/api/machines/~a/prepare" url seg) body)
                       (error (e) (return-from accept-mutation (list 502 (obj "error" (princ-to-string e)))))))
             (digest (jstring answer "digest" nil))
             (name (jstring named "machine" "")))
        (if (null digest)
            (list (re-refusal-status answer) answer)
            (let ((src (or (gethash name (perception-state-mutation-sources state))
                           (setf (gethash name (perception-state-mutation-sources state))
                                 (make-mutation-source :id (format nil "mutation-~a" (subseq (sha256-hex name) 0 16)))))))
              (setf (mutation-source-machine-id src) (jstring named "id" "")
                    (mutation-source-cell src) (truncate cell)
                    (mutation-source-queue src) (append (mutation-source-queue src) (list digest)))
              (list 202 (obj "success" t "machine" name "digest" digest "source" (mutation-source-id src)))))))))

(defun inject-mutations (state)
  "Once per push, after the RE answered step k and before ISRE(k+1) is
presented: a Source that presented in that step withdraws; each Source with
prepared digests asks for the swaps in acceptance order, drops its machine's
binding cache entry, and presents 1.0 on its cell in the next ISRE. It never
writes 0.0: the machine's clearer ends the notice (#972)."
  (let ((sources (perception-engine-sources (perception-state-engine state))))
    (maphash
     (lambda (name src)
       (when (mutation-source-presenting src)
         (remhash (mutation-source-id src) sources)
         (setf (mutation-source-presenting src) nil))
       (when (mutation-source-queue src)
         (let ((swapped nil) (refused 0))
           (dolist (digest (mutation-source-queue src))
             (let ((answer (ignore-errors
                            (http-post-json (format nil "~a/api/machines/~a/swap" (perception-state-reality-url state)
                                                    (path-segment name))
                                            (obj "digest" digest)))))
               (if (and answer (eq (jget answer "success") t)) (setf swapped t) (incf refused))))
           (setf (mutation-source-queue src) nil)
           (incf (mutation-source-swaps-refused src) refused)
           (when swapped
             (bt:with-lock-held ((perception-state-machine-catalog-lock state))
               (remhash (mutation-source-machine-id src) (perception-state-machine-catalog state)))
             (let ((source (source-from-json
                            (obj "id" (mutation-source-id src) "type" "sensor" "name" (format nil "mutation: ~a" name)
                                 "sensorId" (mutation-source-id src)
                                 "region" (obj "offset" (mutation-source-cell src) "length" 1)
                                 "lastValue" (vectorize (list 1)) "lastUpdated" (now-ms) "ttlMs" 86400000
                                 "origin" "mutation" "active" t))))
               (setf (gethash (mutation-source-id src) sources) source
                     (mutation-source-presenting src) t))))))
     (perception-state-mutation-sources state))))

(defun observe-corpus (state step)
  "Keep the binding cache until invalidated per machine (mutation swap or
the RE's step.redeployed notice)."
  (let ((redeployed (jget step "redeployed")))
    (when (jarray-p redeployed)
      (let ((names nil))
        (dolist (entry (jarray-list redeployed))
          (let ((name (jstring entry "machine" "")))
            (when (plusp (length name))
              (pushnew name names :test #'string=))))
        (when names
          (bt:with-lock-held ((perception-state-machine-catalog-lock state))
            (let ((catalog (perception-state-machine-catalog state))
                  (drop nil))
              (maphash (lambda (id machine)
                         (let ((cached-name (jstring machine "name" "")))
                           (when (or (member id names :test #'string=)
                                     (and (plusp (length cached-name))
                                          (member cached-name names :test #'string=)))
                             (push id drop))))
                       catalog)
              (dolist (id drop)
                (remhash id catalog)))))))))

(defun ces-semantics-from-values (values)
  "Build outputVector.semantics: [{index, label}…] matching CPP / TS helpers."
  (let ((cells nil) (i 0))
    (dolist (v (if (jarray-p values) (jarray-list values) nil))
      (declare (ignore v))
      (push (obj "index" i "label" (format nil "cell_~a" i)) cells)
      (incf i))
    (vectorize (nreverse cells))))

(defun ces-asserted-label (values)
  "Build assertedLabel: 'cell_i+cell_j' for non-zero cells, or 'none'."
  (let ((labels nil) (i 0))
    (dolist (v (if (jarray-p values) (jarray-list values) nil))
      (when (and (numberp v) (/= v 0))
        (push (format nil "cell_~a" i) labels))
      (incf i))
    (if labels (format nil "~{~a~^+~}" (nreverse labels)) "none")))

(defun ces-copy-string-array (value)
  "Return a JSON array containing only the string elements of value."
  (if (jarray-p value)
      (vectorize (remove-if-not #'stringp (jarray-list value)))
      (arr)))

(defun ces-select-agent-action (actions values)
  "Return the action aligned with the first non-zero output value, or first action."
  (let ((action-list (and (jarray-p actions) (jarray-list actions))))
    (if action-list
        (progn
          (when (jarray-p values)
            (let ((index 0))
              (dolist (value (jarray-list values))
                (when (and (numberp value) (/= value 0) (< index (length action-list)))
                  (let ((action (nth index action-list)))
                    (return-from ces-select-agent-action
                      (if (stringp action) action ""))))
                (incf index))))
          (let ((first-action (first action-list)))
            (if (stringp first-action) first-action "")))
        "")))

(defun ces-dispatch-binding (metadata &optional values)
  "Normalize first-class metadata.agentBinding with legacy dispatch fallback."
  (let* ((binding (jget metadata "agentBinding"))
         (binding-p (jobject-p binding))
         (actions (if binding-p
                      (ces-copy-string-array (jget binding "allowedActions"))
                      (ces-copy-string-array (jget metadata "agentActions")))))
    (when (and binding-p (zerop (length (jarray-list actions))))
      (setf actions (ces-copy-string-array (jget metadata "agentActions"))))
    (obj "agent" (if binding-p
                     (or (jstring binding "agent" nil)
                         (jstring metadata "dispatchableAgent" ""))
                     (jstring metadata "dispatchableAgent" ""))
         "trigger" (if binding-p
                       (or (jstring binding "trigger" nil)
                           (jstring metadata "aiTrigger" ""))
                       (jstring metadata "aiTrigger" ""))
         "action" (ces-select-agent-action actions values)
         "agentActionsCatalog" actions
         "autonomyMode" (if binding-p (jstring binding "mode" "") "")
         "writeBack" (if binding-p
                         (or (jget binding "writeBack") +json-null+)
                         +json-null+))))

(defun build-ces-envelope (op machine envelope-id correlation-id state)
  "Build a full ces.terminal.event envelope.
Wire-compatible with CPP build_trigger_envelope and TS buildTriggerEnvelope."
  (let* ((md (or (jget machine "metadata") (obj)))
         (values (or (jget op "values") (arr)))
         (trigger-config (or (jget md "triggerConfig") (obj)))
         (trigger-dispatch (or (jget trigger-config "dispatch") (obj)))
         (binding (ces-dispatch-binding md values))
         ;; A merge operation covers a whole machine now and names the SET of
         ;; CESs that contributed, so the envelope reports the set. RE and PE
         ;; move together here by necessity: a PE still reading a scalar
         ;; `sequenceId` from an updated RE would attribute every determination
         ;; to nothing at all, and no fallback is offered because a silent
         ;; fallback would hide exactly that mismatch.
         ;;
         ;; The ARRAY, deliberately, where the arbiter's `cesId` carries the same
         ;; set comma-joined (FOLD_PLACEMENT.md A3). The two are renderings of
         ;; one thing and the join is derivable from this, never the reverse:
         ;; `cesId` is an opaque key for ordering and attribution, while this is
         ;; the evidence trail a dispatch consumer walks, and a consumer that had
         ;; to split a string to find which CESs fired would be one delimiter
         ;; away from silently attributing a determination to a CES named after
         ;; a fragment of two others.
         (sequence-ids (vectorize (jarray-list (jget op "sequenceIds"))))
         (machine-id (jstring op "machineId" ""))
         (mode (perception-state-trigger-dispatch-mode state))
         (graphql-p (string= mode "graphql")))
    (obj "schemaVersion" "1.0.0"
         "envelopeType" "ces.terminal.event"
         "envelopeId" envelope-id
         "correlationId" correlation-id
         "emittedAtMs" (now-ms)
         "source" (obj "engine" "PE"
                       "observedEngine" "RE"
                       "endpoint" (perception-state-reality-url state))
         "ces" (obj "machineId" machine-id
                    "machineName" (or (jstring machine "name" nil) machine-id)
                    "machineCode" (jstring md "machineCode" "")
                    "sequenceIds" sequence-ids
                    ;; Names have always been the ids here; pluralised rather
                    ;; than dropped so a consumer reading the name side of the
                    ;; pair keeps finding it. `outputIndex` is gone: it
                    ;; identified one asserted output within a machine, and a
                    ;; machine now presents one output.
                    "sequenceNames" sequence-ids
                    "stepNumber" 0
                    "perceptualMapping" (obj "output" (or (jget op "region") +json-null+))
                    "provenance" (if (jarray-present-p op "provenance")
                                     (jget op "provenance") (arr))
                    "deprecation" (or (jget op "deprecation") +json-null+))
         "outputVector" (obj "values" values
                             "encoding" "vector"
                             "semantics" (ces-semantics-from-values values)
                             "assertedLabel" (ces-asserted-label values))
         "projection" +json-null+
         "governance" (or (jget op "governance") +json-null+)
         "dispatch" (obj "processId" (jstring trigger-config "processId" "")
                         "processName" (jstring trigger-config "processName" "")
                         "agent" (jstring binding "agent" "")
                         "action" (jstring binding "action" "")
                         "agentActionsCatalog" (or (jget binding "agentActionsCatalog") (arr))
                         "trigger" (jstring binding "trigger" "")
                         "autonomyMode" (jstring binding "autonomyMode" "")
                         "writeBack" (or (jget binding "writeBack") +json-null+)
                         "endpoint" (obj "kind" mode
                                         "url" (if graphql-p
                                                   (or (jstring trigger-config "endpoint" nil)
                                                       (perception-state-trigger-graphql-url state))
                                                   "")
                                         "mutation" (if graphql-p
                                                        (or (jstring trigger-dispatch "mutation" nil)
                                                            "updateProcessState")
                                                        "")
                                         "schemaRef" (if graphql-p
                                                         (or (jstring trigger-dispatch "schemaRef" nil)
                                                             "localAIStack/services/api/routers/graphql_endpoint.py")
                                                         ""))))))

(defun record-dispatch-envelope (state operation &optional machine-json-override)
  "Build and ledger one dispatch record for a merge operation.
Wire-compatible with CPP DispatchRecord and TS Dispatcher.recordFromEnvelope.
Optional MACHINE-JSON-OVERRIDE bypasses the catalog lookup (used in tests and
corpus-walk helpers that already hold the loaded machine object).

Returns (values RECORD NIL) on success, or (values NIL REASON) on a drop:

  :catalog-cold — the machine catalog has never loaded, so nothing can be
                  resolved and this says nothing about the machine.
  :no-dispatch  — resolved against a loaded catalog: the machine is absent, or
                  it declares no dispatch agent / trigger.

Both used to arrive at the caller as a bare NIL, which made a transient
infrastructure failure indistinguishable from a deliberate business decision
(#63).  The second value is additive — callers that want only the record are
unaffected."
  (let* ((machine-id (jstring operation "machineId" ""))
         (fill-failed nil)
         (machine (or machine-json-override
                      (multiple-value-bind (m failed) (fetch-machine-for-dispatch state machine-id)
                        (setf fill-failed failed)
                        m)))
         (md (and machine (jget machine "metadata")))
         (binding (and md (ces-dispatch-binding md (jget operation "values"))))
         (agent (and binding (jstring binding "agent" nil)))
         (trigger (and binding (jstring binding "trigger" nil))))
    ;; Drop.  A cold catalog is reported separately from a genuine no-binding
    ;; decision: with no catalog loaded, MACHINE is NIL for every machine and
    ;; the drop carries no information about this one.
    (when (and (null machine) fill-failed)
      (return-from record-dispatch-envelope (values nil :catalog-cold)))
    (when (or (null machine)
              (null agent) (string= agent "")
              (null trigger) (string= trigger ""))
      (return-from record-dispatch-envelope (values nil :no-dispatch)))
    (let* ((envelope-id (make-id "trigger-envelope"))
           (correlation-id (make-id "trigger-correlation"))
           (dispatch-id (make-id "dispatch"))
           (governance (or (jget operation "governance") (obj)))
           (now (now-ms))
           (envelope (build-ces-envelope operation machine envelope-id correlation-id state))
           (record (obj "id" dispatch-id
                        "envelopeId" envelope-id
                        "correlationId" correlation-id
                        "status" "recorded"
                        "mode" (perception-state-trigger-dispatch-mode state)
                        "target" agent
                        "machineId" machine-id
                        ;; The ledger records the contributing set for the same
                        ;; reason the envelope does — a dispatch record that
                        ;; named one CES would misattribute a determination the
                        ;; machine reached from several.
                        "sequenceIds" (vectorize (jarray-list (jget operation "sequenceIds")))
                        "ragStatusCode" (json-null-if-empty (jstring governance "ragStatusCode" nil))
                        "processStatus" (json-null-if-empty (jstring governance "processStatus" nil))
                        "providerReceipt" +json-null+
                        "error" +json-null+
                        "semantics" (dispatch-semantics (jstring machine "name" nil) governance
                                                        (jarray-list (jget operation "sequenceIds")))
                        "replayOf" +json-null+
                        ;; The PE's clock when it stored the record (#600); a
                        ;; completion names it as causedBy.
                        "clock" (pe-event-clock)
                        "attempts" 0
                        "createdAt" now
                        "updatedAt" now
                        "envelope" envelope)))
      (push record (perception-state-dispatch-ledger state))
      (when (> (length (perception-state-dispatch-ledger state))
               (perception-state-dispatch-ledger-limit state))
        (setf (perception-state-dispatch-ledger state)
              (subseq (perception-state-dispatch-ledger state)
                      0
                      (perception-state-dispatch-ledger-limit state))))
      (incf (perception-state-envelopes-created state))
      record)))

(defun record-dispatch-envelopes-from-step (state step)
  "Process mergeBatch from a RE step, applying the same drop rules as CPP
dispatch_triggers and TS Dispatcher.onStep: drop ops without governance
(droppedNoGovernance) or without dispatch binding (droppedNoDispatch)."
  (when (perception-state-triggers-enabled-p state)
    (let ((records nil)
          (*push-semantics-bases* (semantics-manifest-bases)))
      (dolist (operation (jarray-list (or (jget step "mergeBatch") (arr))))
        (cond
          ;; A hold entry asserts nothing, so it dispatches nothing (1.6.3).
          ((eq (jget operation "hold") t))
          ((not (jobject-p (jget operation "governance")))
           (incf (perception-state-dropped-no-governance state)))
          (t
           (handler-case
               (multiple-value-bind (record reason)
                   (record-dispatch-envelope state operation)
                 (cond
                   (record (push record records))
                   ((eq reason :catalog-cold)
                    (incf (perception-state-dropped-catalog-cold state))
                    (note-catalog-cold-drop state (jstring operation "machineId" "")))
                   (t (incf (perception-state-dropped-no-dispatch state)))))
             (error ()
               (incf (perception-state-dispatch-errors state)))))))
      (vectorize (nreverse records)))))

(defun completion-scalar-number (value)
  (cond
    ((numberp value) (coerce value 'double-float))
    ((eq value t) 1.0d0)
    ((eq value +json-false+) 0.0d0)
    ((stringp value) (decimal-string-number value))
    (t :invalid)))

(defun decimal-string-p (text)
  "TEXT is a plain decimal: [+-] digits [. digits] [e|E [+-] digits], with at
least one digit before the exponent."
  (let ((i 0) (n (length text)) (digits 0))
    (flet ((peek () (and (< i n) (char text i)))
           (run () (loop while (and (< i n) (digit-char-p (char text i))) do (incf i) (incf digits))))
      (when (member (peek) '(#\+ #\-)) (incf i))
      (run)
      (when (eql (peek) #\.) (incf i) (run))
      (when (zerop digits) (return-from decimal-string-p nil))
      (when (member (peek) '(#\e #\E))
        (incf i)
        (when (member (peek) '(#\+ #\-)) (incf i))
        (let ((start i))
          (loop while (and (< i n) (digit-char-p (char text i))) do (incf i))
          (when (= i start) (return-from decimal-string-p nil))))
      (= i n))))

(defun decimal-string-number (value)
  "A number from a completion value's string, as C++'s strtod reads it (leading
whitespace allowed, the rest a finite decimal), else :invalid. The string is
checked character by character before the reader sees it, and the reader runs
with *read-eval* off: this used READ-FROM-STRING on the raw string, so a value
of \"#.(form)\" was evaluated (RealityEngine_CI#916 review)."
  (let ((text (string-left-trim '(#\Space #\Tab #\Newline #\Return #\Page) value)))
    (if (decimal-string-p text)
        (handler-case
            (let ((*read-eval* nil)
                  (*read-base* 10)
                  (*read-default-float-format* 'double-float))
              (let ((parsed (read-from-string
                             ;; The reader takes "5." as an integer and "1e3" as a float, as wanted;
                             ;; an exponent on an integer needs the float format named.
                             (substitute #\d #\E (substitute #\d #\e text)))))
                (if (realp parsed) (coerce parsed 'double-float) :invalid)))
          (error () :invalid))
        :invalid)))

(defun validate-completion-values-array (values)
  (unless (jarray-p values)
    (error "provider completion values must be an array"))
  (vectorize
   (mapcar (lambda (value)
             (let ((number (completion-scalar-number value)))
               (when (eq number :invalid)
                 (error "provider completion value is not a finite number"))
               number))
           (jarray-list values))))

(defun response-values-from-content-json (content-json)
  (cond
    ((jarray-present-p content-json "values")
     (validate-completion-values-array (jget content-json "values")))
    ((and (jobject-p (jget content-json "completion"))
          (jarray-present-p (jget content-json "completion") "values"))
     (validate-completion-values-array (jget (jget content-json "completion") "values")))
    (t nil)))

(defun completion-values-from-pointer (content-json pointer)
  (let ((node (mqtt-navigate-pointer content-json pointer)))
    (when (eq node :missing)
      (error "missing required JSON pointer: ~a" pointer))
    (cond
      ((jarray-p node) (validate-completion-values-array node))
      (t
       (let ((number (completion-scalar-number node)))
         (when (eq number :invalid)
           (error "JSON pointer resolved to a non-finite value: ~a" pointer))
         (vectorize (list number)))))))

(defun extract-completion-values-for-mapping (content-json mapping)
  (let ((extract (and mapping (jget mapping "extract"))))
    (if (and (jobject-p extract)
             (string= (jstring extract "type" "") "json"))
        (cond
          ((jarray-present-p extract "pointers")
           (vectorize
            (mapcar (lambda (pointer)
                      (let ((node (mqtt-navigate-pointer content-json pointer)))
                        (when (eq node :missing)
                          (error "missing required JSON pointer: ~a" pointer))
                        (let ((number (completion-scalar-number node)))
                          (when (eq number :invalid)
                            (error "JSON pointer resolved to a non-finite value: ~a" pointer))
                          number)))
                    (jarray-list (jget extract "pointers")))))
          ((jstring extract "pointer" nil)
           (completion-values-from-pointer content-json (jstring extract "pointer")))
          (t
           (or (response-values-from-content-json content-json)
               (error "provider response did not include completion values"))))
        (or (response-values-from-content-json content-json)
            (error "provider response did not include completion values")))))

(defun normalize-completion-values (values mapping)
  (let ((normalize (and mapping (jget mapping "normalize"))))
    (if (not (jobject-p normalize))
        values
        (let ((mode (jstring normalize "mode" "passthrough"))
              (clamp (jbool normalize "clamp" nil)))
          (vectorize
           (mapcar (lambda (value)
                     (let ((n value))
                       (cond
                         ((string= mode "minmax")
                          (let* ((min (or (jnumber normalize "min" nil) 0.0d0))
                                 (max (or (jnumber normalize "max" nil) 1.0d0))
                                 (span (- max min)))
                            (setf n (if (zerop span) 0.0d0 (/ (- n min) span)))))
                         ((string= mode "linear")
                          (setf n (+ (* n (or (jnumber normalize "scale" nil) 1.0d0))
                                      (or (jnumber normalize "offset" nil) 0.0d0)))))
                       (if clamp (clamp01 n) n)))
                   (jarray-list values)))))))

(defun completion-values-from-content (content &optional mapping)
  (let ((content-json (handler-case (parse-json content)
                        (error () (error "provider response content is not valid JSON")))))
    (normalize-completion-values
     (extract-completion-values-for-mapping content-json mapping)
     mapping)))

(defun decode-json-pointer-token (token)
  (let ((out (make-array 0 :element-type 'character :fill-pointer 0 :adjustable t))
        (i 0)
        (n (length token)))
    (loop while (< i n) do
      (if (and (char= (aref token i) #\~)
               (< (1+ i) n)
               (member (aref token (1+ i)) '(#\0 #\1)))
          (progn
            (vector-push-extend (if (char= (aref token (1+ i)) #\1) #\/ #\~) out)
            (incf i 2))
          (progn
            (vector-push-extend (aref token i) out)
            (incf i))))
    out))

(defun json-pointer-top-level-key (pointer)
  (if (or (zerop (length pointer)) (char/= (aref pointer 0) #\/))
      "value"
      (let* ((end (or (position #\/ pointer :start 1) (length pointer)))
             (raw (subseq pointer 1 end)))
        (decode-json-pointer-token raw))))

(defun completion-schema-for-mapping (mapping)
  (let* ((extract (and mapping (jget mapping "extract")))
         (pointers (cond
                     ((and (jobject-p extract) (jarray-present-p extract "pointers"))
                      (jarray-list (jget extract "pointers")))
                     ((and (jobject-p extract) (jstring extract "pointer" nil))
                      (list (jstring extract "pointer")))
                     (t nil))))
    (if pointers
        (let ((properties (obj))
              (required nil))
          (dolist (pointer pointers)
            (let ((key (json-pointer-top-level-key pointer)))
              (setf (jget properties key)
                    (obj "type" (arr "number" "boolean")))
              (push key required)))
          (obj "type" "object"
               "additionalProperties" +json-false+
               "properties" properties
               "required" (vectorize (nreverse required))))
        (obj "type" "object"
             "additionalProperties" +json-false+
             "properties" (obj "values" (obj "type" "array"
                                             "items" (obj "type" "number")))
             "required" (arr "values")))))

(defun completion-contract-prompt (mapping)
  "For a model Ollama will not constrain with `format`: the keys that
COMPLETION-SCHEMA-FOR-MAPPING would require, as plain words plus an example
shape, appended to the system prompt.  Built from the mapping's pointers in
declaration order so the text is byte-identical in the C++, Scala and
TypeScript PEs (RealityEngine_CI docs/OLLAMA_INTEGRATION.md, \"Structured
output\"): the same model must see the same prompt from every engine."
  (let* ((extract (and mapping (jget mapping "extract")))
         (pointers (cond
                     ((and (jobject-p extract) (jarray-present-p extract "pointers"))
                      (jarray-list (jget extract "pointers")))
                     ((and (jobject-p extract) (jstring extract "pointer" nil))
                      (list (jstring extract "pointer")))
                     (t nil)))
         (keys (remove-duplicates (mapcar #'json-pointer-top-level-key pointers)
                                  :test #'string= :from-end t))
         (lead (format nil "~%~%Respond with ONLY one JSON object, with no prose and no markdown fences, that has exactly ")))
    (if (null keys)
        (concatenate 'string lead "this key, an array of numbers: values. For example: {\"values\": [0]}")
        (format nil "~athese keys, each a number or boolean: ~{~a~^, ~}. For example: {~{\"~a\": 0~^, ~}}"
                lead keys keys))))

(defun openai-text-format-for-mapping (mapping)
  (obj "format" (obj "type" "json_schema"
                     "name" "reality_engine_completion"
                     "strict" t
                     "schema" (completion-schema-for-mapping mapping))))

(defvar *pe-clock* nil
  "The PE's participant clock (RealityEngine_CI#600): its own UUID
(PE_INSTANCE_UUID), lock and marks, booted with the service. A completed push
is its commit.")

(defun pe-event-clock ()
  "The PE's clock on a message it stores or forwards (#600): a tick, as
{instance, lamport}. A PE without a booted clock (tests) mints one."
  (unless *pe-clock*
    (setf *pe-clock* (make-participant-clock :uuid (make-uuid))))
  (pclock-event-json *pe-clock*))

(defun completion-caused-by (state body)
  "A completion's causedBy (#600): the clock of the dispatch it completes. The
PE's own record wins -- dispatchId naming a record still in the ledger -- else
the sender's echo, a well-formed {instance, lamport} in the body, else null."
  (let* ((dispatch-id (jstring body "dispatchId" nil))
         (record (and dispatch-id (lookup-dispatch-record state dispatch-id)))
         (own (and record (jget record "clock")))
         (echo (jget body "causedBy")))
    (cond ((jobject-p own) own)
          ((and (jobject-p echo)
                (stringp (jget echo "instance"))
                (lower-uuid-p (jget echo "instance"))
                (integerp (jget echo "lamport"))
                (<= 0 (jget echo "lamport") +max-lamport+))
           (obj "instance" (jget echo "instance") "lamport" (jget echo "lamport")))
          (t +json-null+))))

;;; Clone-only composition: explicit numeric rules, never normalizedElements prose.
(define-condition clone-composition-error (error)
  ((status :initarg :status :reader clone-composition-status)
   (message :initarg :message :reader clone-composition-message))
  (:report (lambda (c s) (write-string (clone-composition-message c) s))))
(defun clone-composition-fail (status message)
  (error 'clone-composition-error :status status :message message))
(defun clone-whole (v &optional (status 502))
  (unless (and (realp v) (<= 0 v 9007199254740991) (= v (floor v)))
    (clone-composition-fail status "invalid clone integer")) (floor v))
(defun pe-clone-key (c) (format nil "~a/~d" (jget c "cloneId") (clone-whole (jget c "generation"))))
(defun pe-load-clone-rules (state c)
          (let* ((raw (http-get-json (format nil "~a/api/machines/~a/export" (perception-state-reality-url state) (path-segment (jget c "cloneId")))))
                 (m (or (jget raw "machine") raw)) (rules nil))
            (dolist (e (jarray-list (jget (jget m "metadata") "interconnections")))
              (when (equal (jget e "type") "published-domain-bus-producer")
                (let ((rs (jget e "fanoutNormalization")) (targets (jget e "targetInputElements")))
                  (unless (and (vectorp rs) (vectorp targets) (= (length rs) (length targets)))
                    (clone-composition-fail 422 "missing or invalid fanoutNormalization"))
                  (dolist (r (jarray-list rs))
                    (let ((op (jget r "op")) (n (clone-whole (jget r "outputElement") 422)))
                      (unless (and (< n (jget (jget c "output") "length"))
                                   (member op '("copy" "eq" "ne" "lt" "lte" "gt" "gte") :test #'equal)
                                   (or (equal op "copy") (realp (jget r "value"))))
                        (clone-composition-fail 422 "invalid fanout normalization rule")))
                    (push r rules)))))
            (unless (= (length rules) (jget (jget c "fanout") "length"))
              (clone-composition-fail 422 "fanout normalization width mismatch"))
            (vectorize (nreverse rules))))
(defun pe-live-clones (state &optional definitions)
  (let* ((base (perception-state-reality-url state))
         (body (http-get-json (format nil "~a/api/engine/clones" base)))
         (seen (make-hash-table :test #'equal)))
    (unless (vectorp (jget body "clones")) (clone-composition-fail 502 "invalid clone allocation response"))
    (let ((cs (jarray-list (jget body "clones"))))
      (when definitions
        (let ((live (mapcar #'pe-clone-key cs)) (cache (perception-state-clone-definitions state)))
          (maphash (lambda (key _) (declare (ignore _))
                     (unless (member key live :test #'equal) (remhash key cache))) cache)))
      (dolist (c cs)
        (let ((id (jget c "cloneId")) (block (clone-whole (jget (jget c "block") "offset"))))
          (unless (and (stringp id) (plusp (length id)) (not (gethash id seen))
                       (<= 20480 block 85952) (zerop (mod (- block 20480) 64))
                       (= 64 (clone-whole (jget (jget c "block") "length"))))
            (clone-composition-fail 502 "invalid clone allocation"))
          (setf (gethash id seen) t) (clone-whole (jget c "generation"))
          (loop for role in '("input" "output" "fanout") for delta from 0 by 16
                for r = (jget c role) do
                  (unless (and (= (+ block delta) (clone-whole (jget r "offset")))
                               (<= (clone-whole (jget r "length")) 16))
                    (clone-composition-fail 502 "invalid clone region"))))
        (when definitions
          (let* ((key (pe-clone-key c)) (cache (perception-state-clone-definitions state)))
            (multiple-value-bind (rules present) (gethash key cache)
              (unless present (setf rules (pe-load-clone-rules state c) (gethash key cache) rules))
              (setf (gethash "peNormalizationRules" c) rules)))))
      cs)))
(defun pe-clone-generations (cs)
  (let ((out (make-hash-table :test #'equal)))
    (dolist (c cs out) (setf (gethash (jget c "cloneId") out) (jget c "generation")))))
(defun pe-clone-fold (space cs)
  (let* ((end (reduce #'max cs :key (lambda (c) (if (zerop (jget (jget c "fanout") "length")) 0 (+ (jget (jget c "fanout") "offset") (jget (jget c "fanout") "length")))) :initial-value (length space)))
         (space (as-reality-vector space))
         (out (make-array end :element-type 'double-float :initial-element 0d0)))
    (replace out space)
    (dolist (c cs)
      (loop for r across (jget c "peNormalizationRules") for i from 0
            for at = (+ (jget (jget c "output") "offset") (jget r "outputElement"))
            for x = (if (< at (length space)) (aref space at) 0d0)
            for v = (jget r "value") for op = (jget r "op")
            do (setf (aref out (+ (jget (jget c "fanout") "offset") i))
                     (if (equal op "copy") x
                         (if (cond ((equal op "eq") (= x v)) ((equal op "ne") (/= x v))
                                   ((equal op "lt") (< x v)) ((equal op "lte") (<= x v))
                                   ((equal op "gt") (> x v)) (t (>= x v))) 1d0 0d0)))))
    out))
(defun pe-prepare-clones (state cs)
  (let* ((engine (perception-state-engine state)) (previous (perception-state-clone-previous state))
         (live (mapcar #'pe-clone-key cs)) (prior (mapcar #'pe-clone-key previous)))
    (maphash (lambda (sid source)
      (let ((sensor (source-sensor-id source)))
        (when (and (stringp sensor) (<= 17 (length sensor)) (string= "clone-completion:" sensor :end2 17)
                   (not (member (subseq sensor 17) live :test #'equal)))
          (remhash sid (perception-engine-sources engine))))) (perception-engine-sources engine))
    (dolist (c (append previous cs))
      (unless (and (member (pe-clone-key c) live :test #'equal) (member (pe-clone-key c) prior :test #'equal))
        (let ((block (jget (jget c "block") "offset")) (pv (perception-engine-persistent-vector engine)))
          (loop for i from block below (+ block 64) do
            (when (< i (length pv)) (setf (aref pv i) 0d0))
            (remhash i (perception-engine-osre-fold engine))))))))
(defun pe-route-clone-completion (state body)
  (unless (or (nth-value 1 (gethash "cloneId" body)) (nth-value 1 (gethash "generation" body)))
    (return-from pe-route-clone-completion body))
  (let* ((id (jget body "cloneId")) (g (clone-whole (jget body "generation") 400)))
    (unless (and (stringp id) (plusp (length id))) (clone-composition-fail 400 "cloneId and generation are required"))
    (let ((c (find id (pe-live-clones state) :key (lambda (c) (jget c "cloneId")) :test #'equal)))
      (unless c (clone-composition-fail 404 "no live clone"))
      (unless (= g (jget c "generation")) (clone-composition-fail 409 "stale clone generation"))
      (when (and (nth-value 1 (gethash "envelopeId" body)) (not (equal (jget body "envelopeId") (jget c "envelopeId")))) (clone-composition-fail 409 "clone envelope mismatch"))
      (let ((r (jget c "input")) (supplied (jget body "region")) (values (jget body "values")))
        (when (and (nth-value 1 (gethash "region" body))
                   (not (and (equal (jget supplied "offset") (jget r "offset")) (equal (jget supplied "length") (jget r "length")))))
          (clone-composition-fail 409 "clone input region mismatch"))
        (unless (and (vectorp values) (= (length values) (jget r "length")) (every #'realp values))
          (clone-composition-fail 400 "clone completion width or values invalid"))
        (let ((out (make-hash-table :test #'equal)) (sid (concatenate 'string "clone-completion:" (pe-clone-key c))))
          (maphash (lambda (k v) (setf (gethash k out) v)) body)
          (setf (gethash "region" out) r (gethash "sensorId" out) sid
                (gethash "triggerPush" out) +json-false+ (gethash "active" out) t) out)))))

(defun ingest-completion (state body)
  (handler-case (ingest-completion-base state (pe-route-clone-completion state body))
    (clone-composition-error (e) (cons (clone-composition-status e) (obj "error" (clone-composition-message e))))
    (error (e) (cons 502 (obj "error" (princ-to-string e))))))

(defun ingest-completion-base (state body)
  ;; Returns (cons http-status body-hash) — route handler unpacks it.
  (let* ((provider (or (jstring body "provider" nil) "agent"))
         (agent (or (jstring body "agent" nil)
                    (jstring body "agentId" nil)
                    provider))
         ;; sourceMappingId / mappingId alias — empty string means no registry lookup.
         (mapping-id-raw (or (jstring body "sourceMappingId" nil)
                             (jstring body "mappingId" nil)))
         (mapping (when mapping-id-raw (source-mapping-by-id state mapping-id-raw))))
    ;; 404 when an explicit ID was given but is not in the registry — matches CPP / AI.
    (when (and mapping-id-raw (not mapping))
      (return-from ingest-completion-base
        (cons 404 (obj "error" (format nil "Unknown sourceMappingId \"~a\"" mapping-id-raw)))))
    ;; Inline sourceMapping merged on top of registry entry — matches CPP / AI.
    (when (jobject-p (jget body "sourceMapping"))
      (unless mapping (setf mapping (make-hash-table :test #'equal)))
      (maphash (lambda (k v) (setf (gethash k mapping) v))
               (jget body "sourceMapping")))
    (let* ((mapping-id (or mapping-id-raw ""))
           (values (or (jget body "values")
                       (jget body "vector")
                       (and (jobject-p (jget body "completion"))
                            (jget (jget body "completion") "values"))))
           (numbers (numbers-from-json values))
           (template (or (and mapping (jstring mapping "sensorIdTemplate" nil))
                         "agent.{agent}.completion"))
           (sensor-id (or (jstring body "sensorId" nil)
                          (render-sensor-template
                           template
                           (list (cons "provider" provider)
                                 (cons "agent" agent)
                                 (cons "correlationId" (or (jstring body "correlationId" nil) ""))
                                 (cons "envelopeId"    (or (jstring body "envelopeId"    nil) ""))))))
           ;; Body before mapping, as C++ ingest_completion (and Scala since
           ;; RealityEngine_Scala#158): a self-describing completion places its
           ;; own signal.  Both used to read the mapping alone, so the MCP
           ;; smoke's ttlMs 60000 was declared as 300000 here, lsp-1 only
           ;; (regression reset-contract, run 20260924T213725Z), and a body
           ;; region was honoured only when it happened to equal the default.
           (region (make-region-from-json
                    (or (and (jobject-p (jget body "region")) (jget body "region"))
                        (and mapping (jget mapping "region"))
                        (obj "offset" 4200 "length" (length numbers)))))
           (ttl-ms (or (jnumber body "ttlMs" nil)
                       (and mapping (jnumber mapping "ttlMs" nil))
                       300000))
           (name (or (jstring body "name" nil)
                     (and mapping (jstring mapping "name" nil))
                     (format nil "agent:~a/~a/completion" provider agent)))
           (source (commit-signal-source state sensor-id name region numbers ttl-ms provider))
           (received-at (now-ms))
           ;; Build a signal result matching the shape ingest-signal-body returns,
           ;; so callers see "signal" not "source" — parity with CPP / AI.
           (signal-result (obj "success" t
                               "source" (source-json source)
                               "push" +json-null+
                               "timestamp" received-at))
           (mapping-id (or mapping-id-raw ""))
           (caused-by (completion-caused-by state body))
           (completion-clock (pe-event-clock)))
      (broadcast (obj "type" "agent.completion.received"
                      "provider" provider
                      "agent" agent
                      "sourceMappingId" mapping-id
                      "correlationId" (or (jstring body "correlationId" nil) +json-null+)
                      "envelopeId" (or (jstring body "envelopeId" nil) +json-null+)
                      "clock" completion-clock
                      "causedBy" caused-by
                      "timestamp" received-at))
      (obj "success" t
           "completion" (obj "provider" provider
                             "agent" agent
                             "sensorId" sensor-id
                             "sourceMappingId" mapping-id
                             "correlationId" (or (jstring body "correlationId" nil) +json-null+)
                             "envelopeId"    (or (jstring body "envelopeId"    nil) +json-null+)
                             "completionId"  (or (jstring body "completionId" nil)
                                                 (jstring body "id" nil)
                                                 +json-null+)
                             "receivedAt" received-at
                             "clock" completion-clock
                             "causedBy" caused-by)
           "signal" signal-result))))

;;; Per-source client certificates on the device routes (owner, 2026-11-12;
;;; RealityEngine_CI docs/TRANSPORT_SECURITY.md). The same rule in C++, Scala,
;;; Rust and the TypeScript PE.

(defun healthkit-certificate-sources ()
  "HEALTHKIT_CLIENT_CERTIFICATE_REQUIRED: the sources that must present a client
certificate on the device routes."
  (remove "" (mapcar (lambda (s) (string-trim '(#\Space #\Tab) s))
                     (split-string (or (env "HEALTHKIT_CLIENT_CERTIFICATE_REQUIRED" "") "") #\,))
          :test #'string=))

(defun healthkit-certificate-refusal (actor named)
  "A 403 when the request's source (NAMED, else the configured bridge) must present
a client certificate and, over TLS, did not. Nil otherwise."
  (when (and *tls-connection* (not *tls-peer-verified*))
    (let ((source (if (and (stringp named) (plusp (length named)))
                      named
                      (actor-ask actor #'perception-state-healthkit-bridge-id))))
      (when (member source (healthkit-certificate-sources) :test #'string=)
        (error-response "client certificate required" 403)))))

(defun healthkit-status-json (state)
  (obj "bridgeId" (perception-state-healthkit-bridge-id state)
       "enabled" t
       "tokenConfigured" (json-bool (perception-state-healthkit-bridge-token state))
       "nativeAppRequired" t
       "nativeWorkOutsideRepo" t
       "registryKey" "healthkit:<typeIdentifier>"
       "statusEndpoint" "/api/integrations/healthkit/status"
       "ingestEndpoint" "/api/integrations/healthkit/ingest"
       "contract" (obj "transport" "https"
                       "singleSample" (arr "type" "value" "sourceName")
                       "batchSamples" (arr "bridgeId" "samples[]")
                       "auth" (if (perception-state-healthkit-bridge-token state) "bridgeToken|bearer" "none"))
       "scope" (healthkit-scope-json state (perception-state-healthkit-bridge-id state))))

;; ── HealthKit scope and resync (localHealthkitBridge INGEST_CONTRACT.md,
;;    "Scope and resync") ────────────────────────────────────────────────────
;; The data scope changes through an authorization workflow tied to the
;; owner's Solid pod. The PE is the scope authority: a bridge is open until its
;; first scope message, then only active types are ingested. Resync runs the
;; other way -- a consumer asks, through the PE, for a re-send.

(defun healthkit-scope-of (state bridge-id)
  (or (gethash bridge-id (perception-state-healthkit-scopes state))
      (setf (gethash bridge-id (perception-state-healthkit-scopes state))
            (list :declared nil :generation 0
                  :types (make-hash-table :test #'equal)
                  :sensors (make-hash-table :test #'equal)
                  :resync nil))))

(defun healthkit-scope-json (state bridge-id)
  (let* ((scope (healthkit-scope-of state bridge-id))
         (types (make-hash-table :test #'equal)))
    (maphash (lambda (k v) (setf (gethash k types) v)) (getf scope :types))
    (obj "declared" (json-bool (getf scope :declared))
         "generation" (getf scope :generation)
         "types" types
         "resyncRequests" (vectorize (getf scope :resync)))))

(defun healthkit-scope-refusal (state bridge-id type)
  "NIL when TYPE may be ingested, otherwise the refusal reason."
  (let ((scope (healthkit-scope-of state bridge-id)))
    (when (getf scope :declared)
      (let ((entry (gethash type (getf scope :types))))
        (cond ((null entry) "not-in-scope")
              ((equal (jstring entry "state" "") "active") nil)
              ((equal (jstring entry "state" "") "locked") "locked")
              (t "not-in-scope"))))))

(defun healthkit-authorized-p (state body bearer-token)
  (let ((required (perception-state-healthkit-bridge-token state)))
    (or (null required)
        (string= required (or (jstring body "token" nil) (jstring body "bridgeToken" nil) ""))
        (equal required bearer-token))))

(defun healthkit-scope-change (state body &optional bearer-token)
  "Returns (STATUS . BODY)."
  (unless (healthkit-authorized-p state body bearer-token)
    (return-from healthkit-scope-change
      (cons 401 (obj "success" +json-false+ "error" "invalid HealthKit bridge token"))))
  (let* ((bridge-id (or (jstring body "bridgeId" nil) (perception-state-healthkit-bridge-id state)))
         (action (jstring body "action" ""))
         (target (cdr (assoc action '(("add" . "active") ("lock" . "locked") ("remove" . "removed"))
                             :test #'string=)))
         (types (remove-if-not #'stringp (jarray-list (jget body "types"))))
         (source (jstring body "source" nil))
         (now (now-ms)))
    (unless target
      (return-from healthkit-scope-change (cons 400 (obj "error" "scope action must be add, lock or remove"))))
    (unless types
      (return-from healthkit-scope-change (cons 400 (obj "error" "scope requires a non-empty types array"))))
    (let* ((scope (healthkit-scope-of state bridge-id))
           (applied nil))
      (setf (getf scope :declared) t)
      (dolist (type types)
        (let ((prev (gethash type (getf scope :types))))
          (setf (gethash type (getf scope :types))
                (obj "state" target "source" (or source +json-null+) "updatedAt" now))
          (when (string= action "remove")
            ;; Removed means absent, not zero: the type's sources leave the PE.
            (let ((sensors (gethash type (getf scope :sensors)))
                  (sources (perception-engine-sources (perception-state-engine state))))
              (dolist (sid sensors)
                (let ((doomed nil))
                  (maphash (lambda (id src) (when (equal (source-sensor-id src) sid) (push id doomed))) sources)
                  (dolist (id doomed) (remhash id sources))))
              (remhash type (getf scope :sensors))))
          (push (obj "type" type "state" target
                     "previous" (if prev (jstring prev "state" nil) +json-null+))
                applied)))
      (incf (getf scope :generation))
      (setf (gethash bridge-id (perception-state-healthkit-scopes state)) scope)
      (broadcast (obj "type" "healthkit.scope.changed" "bridgeId" bridge-id "action" action
                      "types" (vectorize types) "generation" (getf scope :generation)))
      (cons 200 (obj "success" t "bridgeId" bridge-id "action" action
                     "generation" (getf scope :generation)
                     "applied" (vectorize (nreverse applied)))))))

(defun healthkit-resync-request (state body &optional bearer-token)
  "Returns (STATUS . BODY)."
  (unless (healthkit-authorized-p state body bearer-token)
    (return-from healthkit-resync-request
      (cons 401 (obj "success" +json-false+ "error" "invalid HealthKit bridge token"))))
  (let* ((bridge-id (or (jstring body "bridgeId" nil) (perception-state-healthkit-bridge-id state)))
         (requested-by (jstring body "requestedBy" nil))
         (requested (remove-if-not #'stringp (jarray-list (jget body "types"))))
         (scope (healthkit-scope-of state bridge-id)))
    (unless (and requested-by (plusp (length requested-by)))
      (return-from healthkit-resync-request (cons 400 (obj "error" "resync requires requestedBy"))))
    (unless requested
      (if (getf scope :declared)
          (maphash (lambda (k v) (when (equal (jstring v "state" "") "active") (push k requested)))
                   (getf scope :types))
          (maphash (lambda (k v) (declare (ignore v)) (push k requested)) (getf scope :sensors)))
      (setf requested (sort requested #'string<)))
    (let ((accepted nil) (refused nil))
      (dolist (type requested)
        (let ((reason (when (getf scope :declared)
                        (let ((entry (gethash type (getf scope :types))))
                          (cond ((null entry) "not-in-scope")
                                ((equal (jstring entry "state" "") "locked") "locked")
                                ((equal (jstring entry "state" "") "active") nil)
                                (t "not-in-scope"))))))
          (if reason (push (obj "type" type "reason" reason) refused) (push type accepted))))
      (setf accepted (nreverse accepted) refused (nreverse refused))
      (if (null accepted)
          (cons 409 (obj "success" +json-false+ "request" +json-null+ "refused" (vectorize refused)))
          (let ((request (obj "id" (make-id "hk-resync") "bridgeId" bridge-id
                              "types" (vectorize accepted) "requestedBy" requested-by
                              "requestedAt" (now-ms) "state" "pending" "fulfilledAt" +json-null+)))
            (setf (getf scope :resync) (last (append (getf scope :resync) (list request)) 32))
            (setf (gethash bridge-id (perception-state-healthkit-scopes state)) scope)
            (cons 202 (obj "success" t "request" request "refused" (vectorize refused))))))))

;; ── HealthKit AI-model helpers ────────────────────────────────────────────

(defun compact-hk-identifier (type)
  "Collapse 'HKQuantityTypeIdentifierHeartRate' → 'heartrate' for sensorId slugs.
Mirrors compactHKIdentifier in AI HealthKitBridge.ts."
  (let* ((prefixes '("HKQuantityTypeIdentifier"
                     "HKCategoryTypeIdentifier"
                     "HKWorkoutTypeIdentifier"
                     "HKCorrelationTypeIdentifier"
                     "HKDocumentTypeIdentifier"
                     "HKClinicalTypeIdentifier"
                     "HKSeriesTypeIdentifier"
                     "HKTypeIdentifier"))
         (stripped (or (loop for p in prefixes
                             when (and (>= (length type) (length p))
                                       (string= (subseq type 0 (length p)) p))
                               return (subseq type (length p)))
                       type))
         (cleaned (with-output-to-string (out)
                    (loop for ch across stripped
                          when (alphanumericp ch) do (write-char (char-downcase ch) out)))))
    (if (string= cleaned "") "unknown" cleaned)))

(defun derive-hk-sensor-id (type source-name mapping)
  "Build a deterministic sensorId for one HK sample.
Priority: mapping.sensorId > mapping.sensorIdTemplate > compact-slug fallback.
Tokens: {type}, {sampleType} (alias), {source}, {provider}, {agent}."
  (let ((fixed (jstring mapping "sensorId" nil)))
    (when (and fixed (not (string= fixed "")))
      (return-from derive-hk-sensor-id fixed)))
  (let ((tpl (jstring mapping "sensorIdTemplate" nil)))
    (when (and tpl (not (string= tpl "")))
      (return-from derive-hk-sensor-id
        (render-sensor-template tpl
                                (list (cons "type"       type)
                                      (cons "sampleType" type)
                                      (cons "source"     (or source-name ""))
                                      (cons "provider"   "healthkit")
                                      (cons "agent"      (or source-name "")))))))
  (let* ((slug   (compact-hk-identifier type))
         (suffix (if (and source-name (not (string= source-name "")))
                     (format nil ".~a" (source-id-part source-name))
                     "")))
    (format nil "hk.~a~a" slug suffix)))

(defun lookup-hk-mapping (state type source-name)
  "Inferred registry lookup: healthkit:<type>:<sourceName> wins over healthkit:<type>."
  (when (and source-name (not (string= source-name "")))
    (let ((specific (source-mapping-by-id state
                                          (format nil "healthkit:~a:~a" type source-name))))
      (when specific (return-from lookup-hk-mapping specific))))
  (source-mapping-by-id state (format nil "healthkit:~a" type)))

(defun explicit-hk-source-mapping-id (body)
  "Explicit HealthKit source mapping id, honoring sourceMappingId before mappingId."
  (let ((source-mapping-id (jstring body "sourceMappingId" nil)))
    (when (and source-mapping-id (not (string= source-mapping-id "")))
      (return-from explicit-hk-source-mapping-id source-mapping-id)))
  (let ((mapping-id (jstring body "mappingId" nil)))
    (when (and mapping-id (not (string= mapping-id "")))
      mapping-id)))

(defun ingest-healthkit-one (state body)
  "Resolve one HK sample against the registry.
Returns an obj with 'resolved' t on success, or 'unmapped' t + 'reason' on failure.
Callers accumulate results into resolved/unmapped lists."
  (let* ((type        (or (jstring body "type" nil) (jstring body "sampleType" nil) ""))
         (source-name (jstring body "sourceName" nil))
         (raw-value   (jnumber body "value" nil))
         (values      (cond
                        ((jarray-present-p body "values") (numbers-from-json (jget body "values")))
                        (raw-value                       (list (coerce raw-value 'double-float)))
                        (t                               nil))))
    (when (string= type "")
      (return-from ingest-healthkit-one
        (obj "unmapped" t "type" "" "sourceName" (or source-name +json-null+)
             "reason" "sample.type is required")))
    (unless values
      (return-from ingest-healthkit-one
        (obj "unmapped" t "type" type "sourceName" (or source-name +json-null+)
             "reason" "sample.value must be a finite number")))
    (let* ((explicit-id (explicit-hk-source-mapping-id body))
           (mapping (if explicit-id
                        (source-mapping-by-id state explicit-id)
                        (lookup-hk-mapping state type source-name))))
      (unless mapping
        (return-from ingest-healthkit-one
          (obj "unmapped" t "type" type "sourceName" (or source-name +json-null+)
               "reason" (if explicit-id
                            (format nil "unknown sourceMappingId \"~a\"" explicit-id)
                            (format nil "no registry mapping (declare healthkit:~a[:<sourceName>])" type)))))
      (let* ((region-json (jget mapping "region"))
             (region (when (and region-json
                                (not (eq region-json +json-null+)))
                       (handler-case (make-region-from-json region-json)
                         (error () nil)))))
        (unless region
          (return-from ingest-healthkit-one
            (obj "unmapped" t "type" type "sourceName" (or source-name +json-null+)
                 "reason" "mapping is missing region.offset/region.length")))
        (let* ((sensor-id (derive-hk-sensor-id type source-name mapping))
               (ttl-ms    (or (jnumber mapping "ttlMs" nil) (* 60 60000)))
               (name      (or (jstring mapping "name" nil)
                              (format nil "healthkit:~a" type)))
               (source    (commit-signal-source state sensor-id name region values ttl-ms "healthkit")))
          (obj "resolved"       t
               "sensorId"       sensor-id
               "name"           name
               "type"           type
               "sourceName"     (or source-name +json-null+)
               "sourceMappingId" (or (jstring mapping "id" nil) +json-null+)
               "region"         (obj "offset" (region-offset region) "length" (region-length region))
               "values"         (vectorize values)
               "ttlMs"          ttl-ms
               "source"         (source-json source)))))))

(defun ingest-healthkit (state body &optional bearer-token)
  "Returns (cons http-status obj) — callers use json-response with both.
BEARER-TOKEN must be captured on the request thread (see request-bearer-token);
it is accepted as an alternative to the body bridgeToken/token fields."
  (let ((required-token (perception-state-healthkit-bridge-token state)))
    (when (and required-token
               (not (string= required-token (or (jstring body "token" nil)
                                                (jstring body "bridgeToken" nil)
                                                "")))
               (not (equal required-token bearer-token)))
      (return-from ingest-healthkit
        (cons 401 (obj "success" +json-false+ "error" "invalid HealthKit bridge token")))))
  (let* ((resolved nil) (unmapped nil)
         (bridge-id (or (jstring body "bridgeId" nil) (perception-state-healthkit-bridge-id state)))
         (scope (healthkit-scope-of state bridge-id))
         (resync-id (jstring body "resyncId" nil)))
    (flet ((one (sample)
             (let* ((type (or (jstring sample "type" nil) (jstring sample "sampleType" nil) ""))
                    (refusal (healthkit-scope-refusal state bridge-id type)))
               (if refusal
                   (push (obj "unmapped" t "type" type "sourceName" (jstring sample "sourceName" "")
                              "reason" refusal)
                         unmapped)
                   (let ((r (ingest-healthkit-one state sample)))
                     (if (jget r "resolved")
                         (progn
                           (pushnew (jstring r "sensorId" "") (gethash type (getf scope :sensors)) :test #'equal)
                           (push r resolved))
                         (push r unmapped)))))))
      (if (jget body "samples")
          (dolist (sample (jarray-list (jget body "samples"))) (one sample))
          (one body)))
    (when resync-id
      (dolist (req (getf scope :resync))
        (when (and (equal (jstring req "id" "") resync-id) (equal (jstring req "state" "") "pending"))
          (setf (jget req "state") "fulfilled" (jget req "fulfilledAt") (now-ms)))))
    (setf (gethash bridge-id (perception-state-healthkit-scopes state)) scope)
    (let* ((resolved-list (nreverse resolved))
           (unmapped-list (nreverse unmapped))
           (status (cond ((and unmapped-list (null resolved-list)) 400)
                         (unmapped-list 207)
                         (t 200))))
      (broadcast (obj "type" "healthkit.ingest"
                      "bridgeId" (perception-state-healthkit-bridge-id state)
                      "samples"  (+ (length resolved-list) (length unmapped-list))
                      "resolved" (length resolved-list)
                      "unmapped" (length unmapped-list)
                      "timestamp" (now-ms)))
      (let ((out (obj "success"  (json-bool (null unmapped-list))
                      "bridgeId" (perception-state-healthkit-bridge-id state)
                      "resolved" (vectorize resolved-list)
                      "unmapped" (vectorize unmapped-list))))
        (when resync-id (setf (jget out "resyncId") resync-id))
        (cons status out)))))

(defun carekit-status-json (state)
  (let ((token-set (perception-state-carekit-bridge-token state)))
    (obj "bridgeId" (perception-state-carekit-bridge-id state)
         "enabled" t
         "defaultSourceMappingId" (perception-state-carekit-default-source-mapping-id state)
         "tokenConfigured" (json-bool token-set)
         "nativeAppRequired" t
         "nativeWorkOutsideRepo" t
         "registryKey" "carekit:<sampleType>"
         "statusEndpoint" "/api/integrations/carekit/status"
         "ingestEndpoint" "/api/integrations/carekit/ingest"
         "contract" (obj "transport" "https"
                         "singleSample" (arr "bridgeId" "sampleType" "sourceMappingId" "values")
                         "batchSamples" (arr "bridgeId" "samples[]")
                         "auth" (if token-set "bridgeToken" "external-transport")))))

(defun ingest-carekit-one (state body)
  (handler-case
    (let* ((bridge-id (or (jstring body "bridgeId" nil)
                          (perception-state-carekit-bridge-id state)))
           (sample-type (or (jstring body "sampleType" nil)
                            (jstring body "type" nil)
                            "task-event"))
           (mapping-id (or (jstring body "sourceMappingId" nil)
                           (perception-state-carekit-default-source-mapping-id state)))
           (mapping (source-mapping-by-id state mapping-id))
           (values (numbers-from-json (or (jget body "values") (jget body "vector") (arr))))
           (sensor-id (or (jstring body "sensorId" nil)
                          (render-sensor-template
                           (or (jstring mapping "sensorIdTemplate" nil) "carekit.{sampleType}")
                           (list (cons "bridgeId" bridge-id)
                                 (cons "sampleType" sample-type)
                                 (cons "type" sample-type)
                                 (cons "taskId" (or (jstring body "taskId" nil) sample-type))
                                 (cons "carePlanId" (or (jstring body "carePlanId" nil) "care-plan"))))))
           (region (make-region-from-json (or (jget mapping "region")
                                              (obj "offset" 4310 "length" (length values)))))
           (ttl-ms (or (jnumber mapping "ttlMs" nil) 900000))
           (source (commit-signal-source state
                                         sensor-id
                                         (or (jstring body "name" nil) (format nil "carekit:~a" sample-type))
                                         region
                                         values
                                         ttl-ms
                                         "carekit")))
      (obj "success" t
           "sourceMappingId" mapping-id
           "sampleType" sample-type
           "taskId" (or (jstring body "taskId" nil) +json-null+)
           "carePlanId" (or (jstring body "carePlanId" nil) +json-null+)
           "sensorId" sensor-id
           "source" (source-json source)))
    (error (condition)
      (obj "success" +json-false+
           "sampleType" (or (jstring body "sampleType" nil) (jstring body "type" nil) "task-event")
           "taskId" (or (jstring body "taskId" nil) +json-null+)
           "carePlanId" (or (jstring body "carePlanId" nil) +json-null+)
           "reason" (princ-to-string condition)))))

(defun ingest-carekit (state body)
  ;; Returns (cons http-status body-hash) so the route handler can set the correct status.
  (let ((required-token (perception-state-carekit-bridge-token state)))
    (when (and required-token
               (not (string= required-token (or (jstring body "token" nil)
                                                (jstring body "bridgeToken" nil)
                                                ""))))
      (return-from ingest-carekit
        (cons 401 (obj "success" +json-false+ "error" "invalid CareKit bridge token")))))
  (let ((results nil)
        (all-ok t)
        (reserved-keys '("samples" "bridgeToken" "token")))
    (if (jarray-present-p body "samples")
        (dolist (sample (jarray-list (jget body "samples")))
          ;; Merge top-level fields into sample (sample keys win); strip reserved keys.
          (let ((merged (make-hash-table :test #'equal)))
            (maphash (lambda (k v)
                       (unless (member k reserved-keys :test #'string=)
                         (setf (gethash k merged) v)))
                     body)
            (when (hash-table-p* sample)
              (maphash (lambda (k v) (setf (gethash k merged) v)) sample))
            (let ((r (ingest-carekit-one state merged)))
              (unless (eq (gethash "success" r) t) (setf all-ok nil))
              (push r results))))
        (let ((r (ingest-carekit-one state body)))
          (unless (eq (gethash "success" r) t) (setf all-ok nil))
          (push r results)))
    (let ((ts (now-ms)))
      (broadcast (obj "type" "carekit.ingest"
                      "bridgeId" (perception-state-carekit-bridge-id state)
                      "samples" (length results)
                      "success" (json-bool all-ok)
                      "timestamp" ts))
      (cons (if all-ok 200 207)
            (obj "success" (json-bool all-ok)
                 "bridgeId" (perception-state-carekit-bridge-id state)
                 "results" (vectorize (nreverse results))
                 "timestamp" ts)))))

(defun ollama-status-json (state &optional (probe t))
  (let ((reachable nil)
        (tags +json-null+)
        (error +json-null+))
    (when probe
      (handler-case
          (progn
            (setf tags (http-get-json (format nil "~a/api/tags" (perception-state-ollama-base-url state))))
            (setf reachable t))
        (error (condition)
          (setf error (princ-to-string condition)))))
    (obj "baseUrl" (perception-state-ollama-base-url state)
         "model" (perception-state-ollama-model state)
         "completionSourceMappingId" (perception-state-ollama-completion-source-mapping-id state)
         "reachable" (json-bool reachable)
         "tags" tags
         "error" error
         "statusEndpoint" "/api/integrations/ollama/status"
         "dispatchEndpoint" "/api/integrations/ollama/dispatch")))

;; The bearer only when OPENAI_API_KEY is set; its absence is not an error
;; (RealityEngine_CI#692).
(defun openai-auth-headers (state)
  (let ((key (or (perception-state-openai-api-key state) "")))
    (when (plusp (length key))
      (list (cons "Authorization" (format nil "Bearer ~a" key))))))

(defun openai-status-json (state &optional (probe t))
  (let ((reachable nil)
        (models +json-null+)
        (error +json-null+))
    ;; The key is optional (RealityEngine_CI#692): ask the endpoint either way.
    (when probe
      (handler-case
          (progn
            (setf models (http-request-json
                          (format nil "~a/models" (perception-state-openai-base-url state))
                          :method :get
                          :headers (openai-auth-headers state)))
            (setf reachable t))
        (error (condition)
          (setf error (princ-to-string condition)))))
    (obj "baseUrl" (perception-state-openai-base-url state)
         "model" (perception-state-openai-model state)
         "hasApiKey" (json-bool (> (length (or (perception-state-openai-api-key state) "")) 0))
         "completionSourceMappingId" (perception-state-openai-completion-source-mapping-id state)
         "reachable" (json-bool reachable)
         "models" models
         "error" error
         "statusEndpoint" "/api/integrations/openai/status"
         "dispatchEndpoint" "/api/integrations/openai/dispatch")))

(defun dispatch-record-prompt (record)
  (json-stringify (or (jget record "envelope") record)))

(defparameter *ollama-no-structured-output-models* '("nemotron-3-nano")
  "Model families Ollama refuses `format` for (\"structured output is
unavailable\").  The same list and rule are in the C++, Scala and TypeScript
PEs: all engines must send or omit `format` identically for a model
(RealityEngine_CI docs/OLLAMA_INTEGRATION.md, \"Structured output\").")

(defun ollama-model-supports-structured-output-p (model)
  (let* ((colon (position #\: model))
         (family (if colon (subseq model 0 colon) model)))
    (not (member family *ollama-no-structured-output-models* :test #'string=))))

(defun caller-values-p (body)
  "BODY carries its own completion values: a JSON array. A Lisp string is a
vector too, and JARRAY-P takes it for one, but C++ reads the caller's values
only when they are an array and the reply's content otherwise (#916 review)."
  (let ((values (jget body "values" :missing)))
    ;; JSON null parses as NIL, which is a list, so it is excluded by name; an
    ;; empty array parses as an empty vector and stays the caller's.
    (and (not (eq values :missing)) values (not (stringp values)) (jarray-p values))))

(defun committed-completion (state body)
  "Commit a provider completion through the completions path and return its
reply body. `ingest-completion' answers the body on success and (status . body)
when it refuses; a refused pair went into the dispatch reply as it was, which
the encoder cannot write, and the record was marked delivered. A refused commit
now fails the dispatch, as on C++ (RealityEngine_CI#916, LSP#213)."
  (let ((result (ingest-completion state body)))
    (if (consp result)
        (if (<= 200 (car result) 299)
            (cdr result)
            (error "completion ingest failed: ~a" (json-stringify (cdr result))))
        result)))

(defun dispatch-ollama (state body)
  (let* ((id (or (jstring body "dispatchId" nil) (jstring body "id" nil)))
         (record (and id (lookup-dispatch-record state id))))
    (unless record
      (return-from dispatch-ollama (obj "success" +json-false+ "error" "dispatch record not found")))
    (update-dispatch-record state id (obj "status" "delivering" "adapter" "ollama" "provider" "ollama" "incrementAttempts" t))
    (handler-case
        (let* ((model (or (jstring body "model" nil) (perception-state-ollama-model state)))
               (mapping-id (or (jstring body "sourceMappingId" nil)
                               (perception-state-ollama-completion-source-mapping-id state)))
               (mapping (and mapping-id (source-mapping-by-id state mapping-id)))
               ;; As C++: commit only when asked (the default) and a mapping names
               ;; where the values go (RealityEngine_CI#916 review).
               (commit-p (and mapping-id (plusp (length mapping-id))
                              (jbool body "commitCompletion" t)))
               (supports-structured (ollama-model-supports-structured-output-p model))
               (send-format (and mapping (jbool body "formatJson" supports-structured)))
               (payload (obj "model" model
                             "stream" +json-false+
                             "messages" (vectorize
                                         (list (obj "role" "system"
                                                    "content" (concatenate
                                                               'string
                                                               "Return concise JSON. If committing a PE completion, include numeric values."
                                                               ;; No `format` to constrain the reply: say what it must contain.
                                                               (if send-format "" (completion-contract-prompt mapping))))
                                               (obj "role" "user"
                                                    "content" (dispatch-record-prompt record))))))
               (response nil)
               (content "")
               (values nil)
               (completion +json-null+))
          (when (and mapping-id (plusp (length mapping-id)) (not mapping))
            (error "Unknown sourceMappingId \"~a\"" mapping-id))
          (when send-format
            (setf (jget payload "format") (completion-schema-for-mapping mapping)))
          ;; Reasoning adds nothing to filling in named fields and made replies
          ;; slower and less reliable on the models that cannot take `format`
          ;; (nemotron-3-nano: 8/8 valid at 0.4 s with thinking off, 6/8 at 2-8 s on).
          (unless supports-structured
            (setf (jget payload "think") +json-false+))
          (setf response (http-request-json (format nil "~a/api/chat" (perception-state-ollama-base-url state))
                                            :method :post
                                            :payload payload))
          (setf content (or (jstring (jget response "message") "content" nil) ""))
          ;; The caller's values when given, as C++, Rust and Go take them;
          ;; else what the reply's content carries for the mapping.
          (when commit-p
           (setf values (if (caller-values-p body)
                           (validate-completion-values-array (jget body "values"))
                           (completion-values-from-content content mapping)))
           (setf completion (committed-completion
                            state
                            (obj "provider" "ollama"
                                 "agent" (jstring record "target" "ollama")
                                 "sourceMappingId" mapping-id
                                 ;; dispatchId names the record, so the completion is
                                 ;; caused by it; correlationId is the record's own
                                 ;; (RealityEngine_CI#916, LSP#213).
                                 "dispatchId" id
                                 "correlationId" (jstring record "correlationId" "")
                                 "envelopeId" (jstring record "envelopeId" "")
                                 "values" values))))
          (update-dispatch-record state id (obj "status" "delivered"
                                                "adapter" "ollama"
                                                "provider" "ollama"
                                                "externalRunId" (or (jstring response "created_at" nil)
                                                                    (make-id "ollama-run"))
                                                "providerReceipt" (obj "model" model
                                                                       "completionCommitted" (if commit-p t +json-false+))))
          (obj "success" t
               "dispatchId" id
               "provider" "ollama"
               "model" model
               "response" response
               "completionCommitted" (if commit-p t +json-false+)
               "completion" completion
               "receipt" (obj "provider" "ollama"
                              "adapter" "ollama"
                              "status" "sent"
                              "externalRunId" (or (jstring response "created_at" nil)
                                                  (make-id "ollama-run"))
                              "providerReceipt" (obj "model" model
                                                     "completionCommitted" (if commit-p t +json-false+)))))
      (error (condition)
        (update-dispatch-record state id (obj "status" "failed"
                                              "adapter" "ollama"
                                              "provider" "ollama"
                                              "error" (princ-to-string condition)
                                              "providerReceipt" (obj "model" (or (jstring body "model" nil)
                                                                                 (perception-state-ollama-model state)))))
        (obj "success" +json-false+
             "dispatchId" id
             "provider" "ollama"
             "error" (princ-to-string condition)
             "receipt" (obj "provider" "ollama"
                            "adapter" "ollama"
                            "status" "failed"
                            "error" (princ-to-string condition)))))))

(defun openai-response-text (response)
  (or (jstring response "output_text" nil)
      (let ((out nil))
        (dolist (item (jarray-list (or (jget response "output") (arr))))
          (dolist (content (jarray-list (or (jget item "content") (arr))))
            (when (and (null out) (jstring content "text" nil))
              (setf out (jstring content "text")))))
        out)
      ""))

(defun assert-openai-response-ready (response)
  (let ((status (jstring response "status" nil)))
    (when (and status (not (string= status "completed")))
      (error "OpenAI response status is ~a" status)))
  (when (jobject-p (jget response "error"))
    (error "OpenAI response error: ~a"
           (or (jstring (jget response "error") "message" nil)
               (json-stringify (jget response "error")))))
  (dolist (item (jarray-list (or (jget response "output") (arr))))
    (when (string= (jstring item "type" "") "refusal")
      (error "OpenAI response was refused"))
    (dolist (content (jarray-list (or (jget item "content") (arr))))
      (when (or (string= (jstring content "type" "") "refusal")
                (jstring content "refusal" nil))
        (error "OpenAI response was refused")))))

;; A request's own `text`, or an explicit `responseFormatMode`, wins. A model
;; that cannot take a schema gets no `text` and the completion contract in its
;; instructions instead, byte for byte the text the Ollama route appends (owner
;; ruling 2026-11-01, SURFACE_SPEC.md § Integrations; RealityEngine_CI#693).
(defun build-openai-payload (record body model mapping)
  (let* ((instructions "Return concise JSON. If committing a PE completion, include numeric values.")
         (payload (obj "model" model
                       "instructions" instructions
                       "input" (dispatch-record-prompt record)))
         (mode (jstring body "responseFormatMode" nil)))
    (cond ((jobject-p (jget body "text"))
           (setf (jget payload "text") (jget body "text")))
          (mode
           (setf (jget payload "text")
                 (if (string= mode "json-object")
                     (obj "format" (obj "type" "json_object"))
                     (openai-text-format-for-mapping mapping))))
          ((ollama-model-supports-structured-output-p model)
           (setf (jget payload "text") (openai-text-format-for-mapping mapping)))
          (t
           (setf (jget payload "instructions")
                 (concatenate 'string instructions (completion-contract-prompt mapping)))))
    payload))

(defun dispatch-openai (state body)
  (let* ((id (or (jstring body "dispatchId" nil) (jstring body "id" nil)))
         (record (and id (lookup-dispatch-record state id))))
    (unless record
      (return-from dispatch-openai (obj "success" +json-false+ "error" "dispatch record not found")))
    (update-dispatch-record state id (obj "status" "delivering" "adapter" "openai" "provider" "openai" "incrementAttempts" t))
    (handler-case
        (let* ((model (or (jstring body "model" nil) (perception-state-openai-model state)))
               (mapping-id (or (jstring body "sourceMappingId" nil)
                               (perception-state-openai-completion-source-mapping-id state)))
               (mapping (and mapping-id (source-mapping-by-id state mapping-id)))
               ;; As C++: commit only when asked (the default) and a mapping names
               ;; where the values go (RealityEngine_CI#916 review).
               (commit-p (and mapping-id (plusp (length mapping-id))
                              (jbool body "commitCompletion" t)))
               (payload nil)
               (response nil)
               (content "")
               (values nil)
               (completion +json-null+))
          (when (and mapping-id (plusp (length mapping-id)) (not mapping))
            (error "Unknown sourceMappingId \"~a\"" mapping-id))
          (setf payload (build-openai-payload record body model mapping))
          (setf response (http-request-json
                          (format nil "~a/responses" (perception-state-openai-base-url state))
                          :method :post
                          :payload payload
                          :headers (openai-auth-headers state)))
          (assert-openai-response-ready response)
          (setf content (openai-response-text response))
          ;; The caller's values when given, as C++, Rust and Go take them;
          ;; else what the reply's content carries for the mapping.
          (when commit-p
           (setf values (if (caller-values-p body)
                           (validate-completion-values-array (jget body "values"))
                           (completion-values-from-content content mapping)))
           (setf completion (committed-completion
                            state
                            (obj "provider" "openai"
                                 "agent" (jstring record "target" "openai")
                                 "sourceMappingId" mapping-id
                                 ;; dispatchId names the record, so the completion is
                                 ;; caused by it; correlationId is the record's own
                                 ;; (RealityEngine_CI#916, LSP#213).
                                 "dispatchId" id
                                 "correlationId" (jstring record "correlationId" "")
                                 "envelopeId" (jstring record "envelopeId" "")
                                 "completionId" (or (jstring response "id" nil) +json-null+)
                                 "values" values))))
          (update-dispatch-record state id (obj "status" "delivered"
                                                "adapter" "openai"
                                                "provider" "openai"
                                                "externalRunId" (or (jstring response "id" nil)
                                                                    (make-id "openai-run"))
                                                "providerReceipt" (obj "model" model
                                                                       "completionCommitted" (if commit-p t +json-false+))))
          (obj "success" t
               "dispatchId" id
               "provider" "openai"
               "model" model
               "response" response
               "completionCommitted" (if commit-p t +json-false+)
               "completion" completion
               "receipt" (obj "provider" "openai"
                              "adapter" "openai"
                              "status" "sent"
                              "externalRunId" (or (jstring response "id" nil)
                                                  (make-id "openai-run"))
                              "providerReceipt" (obj "model" model
                                                     "completionCommitted" (if commit-p t +json-false+)))))
      (error (condition)
        (update-dispatch-record state id (obj "status" "failed"
                                              "adapter" "openai"
                                              "provider" "openai"
                                              "error" (princ-to-string condition)
                                              "providerReceipt" (obj "model" (or (jstring body "model" nil)
                                                                                 (perception-state-openai-model state)))))
        (obj "success" +json-false+
             "dispatchId" id
             "provider" "openai"
             "error" (princ-to-string condition)
             "receipt" (obj "provider" "openai"
                            "adapter" "openai"
                            "status" "failed"
                            "error" (princ-to-string condition)))))))

(defun acp-status-json (state)
  (obj "enabled" (json-bool (perception-state-acp-enabled-p state))
       "platform" (perception-state-acp-platform state)
       "surface" (perception-state-acp-surface state)
       "adapter" "openclaw-xacp"
       "command" (perception-state-acp-command state)
       "gatewayUrl" (or (perception-state-acp-gateway-url state) +json-null+)
       "sessionKey" (or (perception-state-acp-session-key state) +json-null+)
       "targetAgent" (perception-state-acp-target-agent state)
       "completionSourceMappingId" (perception-state-acp-completion-source-mapping-id state)
       "dispatchEndpoint" "/api/integrations/acp/dispatch"
       "completionEndpoint" "/api/integrations/completions"
       "noWaitDispatch" t
       "contract" (obj "dispatch" "Record an ACP/OpenClaw handoff receipt only; do not run or wait for the harness in the PE cycle."
                       "completion" "External ACP/OpenClaw adapters commit finished results through /api/integrations/completions.")))

(defun dispatch-acp (state body)
  (let* ((id (or (jstring body "dispatchId" nil) (jstring body "id" nil)))
         (record (and id (lookup-dispatch-record state id))))
    ;; A missing id is a bad request, not an unknown record -- as in C++.
    (unless id
      (return-from dispatch-acp (cons 400 (obj "error" "ACP dispatch requires dispatchId"))))
    (unless record
      (return-from dispatch-acp (cons 404 (obj "error" "Dispatch record not found"))))
    (let* ((target-agent (or (jstring body "targetAgent" nil)
                             (jstring body "agent" nil)
                             (jstring record "target" nil)
                             (perception-state-acp-target-agent state)))
           (session-key (or (jstring body "sessionKey" nil)
                            (perception-state-acp-session-key state)))
           (mapping-id (or (jstring body "sourceMappingId" nil)
                           (perception-state-acp-completion-source-mapping-id state)))
           (external-run-id (or (jstring body "externalRunId" nil)
                                (make-id "acp-handoff")))
           (prompt (or (jstring body "prompt" nil)
                       "Handle this RealityEngine trigger envelope through the configured OpenClaw ACP session and return a PE completion values array."))
           (handoff (obj "protocol" "ACP"
                         "surface" (perception-state-acp-surface state)
                         "platform" (perception-state-acp-platform state)
                         "adapter" "openclaw-xacp"
                         "command" (or (jstring body "command" nil)
                                       (perception-state-acp-command state))
                         "gatewayUrl" (or (jstring body "gatewayUrl" nil)
                                          (perception-state-acp-gateway-url state))
                         "sessionKey" (or session-key +json-null+)
                         "targetAgent" target-agent
                         "completionEndpoint" "/api/integrations/completions"
                         "completionSourceMappingId" mapping-id
                         "noWaitDispatch" t
                         "prompt" prompt
                         "dispatchId" id
                         "envelopeId" (or (jstring record "envelopeId" nil) +json-null+)
                         "correlationId" (or (jstring record "correlationId" nil) +json-null+))))
      (when (jobject-p (jget body "metadata"))
        (setf (jget handoff "metadata") (jget body "metadata")))
      ;; The handoff travels as the record's providerReceipt, as in C++. It was
      ;; passed as "metadata", which the 3-of-3 PATCH semantics (SURFACE_SPEC.md,
      ;; Dispatch surface shapes) no longer accept -- so the handoff stopped
      ;; reaching the record, and test-openclaw-integration.sh's
      ;; providerReceipt.dispatchId check would fail.
      (update-dispatch-record state id
                              (obj "status" (or (jstring body "status" nil) "accepted")
                                   "adapter" "openclaw-xacp"
                                   "provider" "acp"
                                   "externalRunId" external-run-id
                                   "incrementAttempts" (if (eq (jget body "incrementAttempts") +json-false+) +json-false+ t)
                                   "clearError" t
                                   "providerReceipt" handoff))
      (cons 202 (obj "success" t
                     "accepted" t
                     "dispatchId" id
                     "provider" "acp"
                     "platform" (perception-state-acp-platform state)
                     "surface" (perception-state-acp-surface state)
                     "externalRunId" external-run-id
                     "noWaitDispatch" t
                     "handoff" handoff)))))

(defun apply-step-selector (step only)
  "Narrow STEP to the caller's requested subset, in place (RealityEngine_CI#367).

The Reality Engine applies the same selector to the step it builds, and this
must produce the identical payload: the acceptance criterion is tri-runtime
byte equivalence, and a caller cannot be expected to know whether it reached
the engine directly or through here.

Applied to the reply, never to the request this service makes. The RE filters
`machineResults` by the selector like every other field, and
`aggregate-machine-outputs` reads that field to build the next input vector --
so asking the engine for a subset would change what a push *does*, which is the
rule the comment on the request payload above already records.

ONLY being a present object is what activates the selector; an object naming
nothing then selects nothing. Every array test goes through `jarray-present-p':
a missing key is NIL, NIL satisfies `listp', and `jarray-p' alone would
therefore answer true for a key that is not there."
  (when (and (jobject-p step) (jobject-p only))
    (let* ((want-seq  (json-string-list (jget only "sequenceIds")))
           (want-name (json-string-list (jget only "machineNames")))
           (results   (jget step "machineResults"))
           ;; Both sets are read from the UNFILTERED step, so the order the
           ;; fields are rewritten in below cannot change the answer.
           (selected-ids
             (when (jobject-p results)
               (loop for mid being the hash-keys of results using (hash-value mr)
                     when (member (jstring mr "machineName" "") want-name :test #'string=)
                       collect mid)))
           (batch (when (jarray-present-p step "mergeBatch")
                    (jarray-list (jget step "mergeBatch"))))
           ;; Machines carrying a requested sequence id on an operation they
           ;; actually produced this step. Declared membership is not enough: a
           ;; machine whose sequence did not fire produced no operation, and the
           ;; engine keeps it out.
           (sequence-machines
             (loop for op in batch
                   when (some (lambda (sid) (member sid want-seq :test #'string=))
                              (jarray-list (jget op "sequenceIds")))
                     collect (jstring op "machineId" ""))))
      (flet ((keep-id (id)
               (or (member id selected-ids :test #'string=)
                   (member id sequence-machines :test #'string=))))
        (when (jobject-p results)
          (let ((kept (make-hash-table :test #'equal)))
            (loop for mid being the hash-keys of results using (hash-value mr)
                  when (keep-id mid)
                    do (setf (gethash mid kept) mr))
            (setf (jget step "machineResults") kept)))
        (when batch
          (setf (jget step "mergeBatch")
                (vectorize
                 (remove-if-not
                  (lambda (op)
                    (or (member (jstring op "machineId" "") selected-ids :test #'string=)
                        (some (lambda (sid) (member sid want-seq :test #'string=))
                              (jarray-list (jget op "sequenceIds")))))
                  batch))))
        (when (jarray-present-p step "eventBus")
          (setf (jget step "eventBus")
                (vectorize
                 (remove-if-not
                  (lambda (w)
                    (or (member (jstring w "producerSequenceId" "") want-seq :test #'string=)
                        (member (jstring w "producerMachineId" "") selected-ids :test #'string=)
                        (member (jstring w "subscriberMachineId" "") selected-ids :test #'string=)))
                  (jarray-list (jget step "eventBus"))))))
        (when (jarray-present-p step "activeRegions")
          (setf (jget step "activeRegions")
                (vectorize
                 (remove-if-not
                  (lambda (r)
                    (member (jstring r "machineId" "") selected-ids :test #'string=))
                  (jarray-list (jget step "activeRegions")))))))))
  step)

(defun osre-fold-cells (state step)
  "Every cell of every mergeBatch output region in STEP, mapped to
(machine-name . declared outputMergeTransformation) of the writing machine
(default \"or\"); the name goes into the fold's record (CI#525). Where several
machines' outputs cover one cell, the first by machine NAME decides: ids are
minted per runtime, so id order would differ between runtimes
(ARBITER_CONTRACT.md section 4.4b)."
  (let ((by-cell (make-hash-table))
        (cells (make-hash-table)))
    (dolist (op (jarray-list (or (jget step "mergeBatch") (arr))))
      (let* ((machine-id (jstring op "machineId" ""))
             (region (jget op "region"))
             (name (jstring op "machineName" machine-id))
             ;; The entry carries the transformation its fold applied (SURFACE_SPEC
             ;; 1.3.0, #972). An RE that predates it is read through the cache.
             (transformation
               (or (jstring op "outputMergeTransformation" nil)
                   (let ((m (and (plusp (length machine-id)) (fetch-machine-for-dispatch state machine-id))))
                     (and m (jstring m "outputMergeTransformation" nil)))
                   "or")))
        (when (and (plusp (length machine-id)) (jobject-p region))
          (let ((offset (truncate (or (jget region "offset") -1)))
                (len (truncate (or (jget region "length") 0))))
            (loop for c from (max 0 offset) below (+ offset len)
                  for prior = (gethash c by-cell)
                  when (or (null prior) (string< name (car prior)))
                    do (setf (gethash c by-cell) (cons name transformation)))))))
    (maphash (lambda (c entry) (setf (gethash c cells) entry)) by-cell)
    cells))

(defvar *pe-clone-context* nil)
(defun push-perception (state include-machine-results &key compact only)
  (handler-case
      (let ((*pe-clone-context* (pe-live-clones state t)))
        (pe-prepare-clones state *pe-clone-context*)
        (let ((result (push-perception-base state include-machine-results :compact compact :only only)))
          (when (eq (jget result "success") t)
            (setf (perception-state-clone-previous state) *pe-clone-context*)) result))
    (error (e) (obj "success" +json-false+ "error" (princ-to-string e) "timestamp" (now-ms)))))
(defun push-perception-base (state include-machine-results &key compact only)
  (let* ((engine (perception-state-engine state))
         ;; The push is the transition: record what this assembly resolved. A
         ;; read of /api/state assembles too, and must not count (section 4.4b).
         (isre-cells nil)
         (isre-folds #())
         (vector (multiple-value-bind (assembled folds writer) (assemble-perception-vector engine)
                   (record-source-contention engine folds)
                   ;; The step's ISRE composition, from the assembly just resolved;
                   ;; recorded once the RE answers with its clock (CI#603).
                   (let ((rec (perception-state-isre state)))
                     (when (and rec (isr-capture rec))
                       (setf isre-cells (perception-composition engine writer folds)
                             isre-folds (vectorize folds))))
                   assembled))
         ;; Always ask the Reality Engine for the perceptual space and the
         ;; machine results. The PE needs both to compute the next input
         ;; vector, so what the caller wants *reported* must not decide what
         ;; the engine gets to *know*.
         ;;
         ;; Gating the request on these flags made the state update below
         ;; unreachable: with neither field returned, next-ps came out empty,
         ;; the dimension guard rejected it, and the PE's perceptual space
         ;; never advanced. Under compact — which is what the regression
         ;; suite and the MQTT bridge both use — the PE was frozen at its
         ;; initial state while C++ carried its space forward, so the two
         ;; runtimes agreed on the first push and diverged on every one
         ;; after it.  The response is trimmed after the fact instead.
         (payload (obj "cloneGenerations" (pe-clone-generations *pe-clone-context*) "vector" (vectorize vector)
                       "matchAlgorithm" (perception-engine-match-algorithm engine)
                       "includeMachineResults" t
                       "includePerceptualSpace" t
                       "compact" (json-bool compact))))
    (handler-case
        (let* ((step      (http-post-json (format nil "~a/api/perceive" (perception-state-reality-url state))
                                          payload))
               (raw-ps    (reality-vector-from-json (jget step "perceptualSpace")))
               (next-ps   (pe-clone-fold (aggregate-machine-outputs raw-ps (jget step "machineResults")) *pe-clone-context*))
               (ts        (now-ms)))
          (when (>= (length next-ps) (perception-engine-dimension engine))
            (update-from-perceptual-space engine next-ps))
          ;; The OSRE cells this push produced, read before the reply is
          ;; narrowed (section 4.4b).
          (observe-corpus state step)
          ;; Step k has committed: the mutation Sources inject here (#972).
          (inject-mutations state)
          ;; The step's K-line facts go to the frame starter, off the push path (#972).
          (starter-enqueue step)
          (setf (perception-engine-osre-fold engine) (osre-fold-cells state step))
          ;; Advance playback once per push, after the vector was assembled and
          ;; sent. This also increments global-step. Cursors used to advance
          ;; inside assembly, which made `/api/state` advance them too — see
          ;; advance-perception-engine.
          (advance-perception-engine engine)
          ;; A completed push is the PE's commit (RealityEngine_CI#600).
          (when *pe-clock* (pclock-commit-step *pe-clock*))
          ;; The composition record: a stored message, a tick of its own,
          ;; flushed before the push is answered (CI#603).
          (let ((rec (perception-state-isre state)))
            (when (and rec (isr-capture rec) (hash-table-p (jget step "clock")) *pe-clock*)
              (handler-case
                  (isre-record rec (jget step "clock")
                               (obj "instance" (participant-clock-uuid *pe-clock*) "lamport" (pclock-send *pe-clock*))
                               isre-cells isre-folds)
                (error (e)
                  (format *error-output* "~&ISRE composition capture stopped: ~a~%" e)
                  (setf (isr-capture rec) nil)))))
          ;; Semantic audit (SEMANTIC_AUDIT_CONTRACT.md): one re:PerceptionEvent
          ;; per active source region written this push, attributed to the
          ;; integration feeding it and joined to the corpus ABox when the
          ;; source names a machine.
          (let ((bases (semantics-manifest-bases)))
            (maphash (lambda (id source)
                       (declare (ignore id))
                       (when (source-active-p source)
                         (record-perception-event
                          (or (source-origin source) (source-kind source) "unattributed")
                          (and (source-machine-name source)
                               (gethash (source-machine-name source) bases)
                               t))))
                     (perception-engine-sources engine)))
          (record-dispatch-envelopes-from-step state step)
          ;; Trim the reported step to what was asked for.  Done here, after
          ;; the state update and the dispatch pass, so asking for less never
          ;; means the engine does less.
          ;;
          ;; Shape fixed by SURFACE_SPEC.md, "POST /api/push response shape":
          ;; compact omits machineResults and nothing else. This used to empty
          ;; machineResults rather than remove it — an empty object is not an
          ;; absent key to a consumer walking the response — and to drop
          ;; perceptualSpace entirely, so a compact push returned no reality
          ;; vector at all. The engine computed the right answer and did not
          ;; report it, which the cross-runtime parity stage read as engine
          ;; divergence (RealityEngine_Scala#43).
          ;; Narrowed before the machineResults removal, because the selector
          ;; is defined in terms of that field: SELECTED-IDS resolves the
          ;; caller's machine *names* to this runtime's minted ids, and there
          ;; is nowhere else in the step those two are carried together.
          (apply-step-selector step only)
          (when (jobject-p step)
            (when (or compact (not include-machine-results))
              (remhash "machineResults" step)))
          (setf (perception-engine-last-push engine) step)
          (let ((result (obj "success" t
                             "step" step
                             "timestamp" ts
                             "globalStep" (perception-engine-global-step engine))))
            (broadcast (obj "type" "push-result"
                            "success" t
                            "step" step
                            "timestamp" ts
                            "globalStep" (perception-engine-global-step engine)))
            result))
      (error (condition)
        (obj "success" +json-false+ "error" (princ-to-string condition) "timestamp" (now-ms))))))

;;; ── Auto-push (POST /api/auto/start, /api/auto/stop) ─────────────────────────
;;;
;;; While auto.running is true the PE pushes every intervalMs through the same
;;; path as POST /api/push, as the C++ and Scala PEs do: wait one interval, push
;;; with machine results, repeat (C++ start_auto → do_push(true, false)).
;;;
;;; Until RealityEngine_LSP#173 the routes only set the flag. GET /api/state
;;; reported running: true and nothing ever pushed, so the Manager's Play
;;; advanced cpp and scala and left lsp where it was.
;;;
;;; Each tick runs on the actor, serialised with every route exactly as a manual
;;; push is; the sleep happens off it. The loop carries the generation it was
;;; started under (perception-engine-auto-generation) and exits at the first
;;; tick that sees another, so stop ends it and a second start replaces it
;;; rather than adding a second loop. The RE's perceptual-simulation auto-play
;;; uses the same shape (start-perceptual-autoplay).

(defparameter *auto-push-function*
  (lambda (state) (push-perception state t))
  "One auto-push. A variable so the tests can count ticks without an RE.")

(defun auto-push-interval (interval-ms)
  "intervalMs as the loop uses it: a positive whole number of ms, else 1000,
which is what C++ substitutes for a non-positive interval."
  (let ((ms (and (realp interval-ms) (truncate interval-ms))))
    (if (and ms (plusp ms)) ms 1000)))

(defun begin-auto-push (state interval-ms)
  "On the actor: mark auto-push running at INTERVAL-MS and return the new
generation, which the caller's loop is bound to."
  (let ((engine (perception-state-engine state)))
    (setf (perception-engine-auto-running-p engine) t
          (perception-engine-auto-interval-ms engine) (auto-push-interval interval-ms))
    (incf (perception-engine-auto-generation engine))))

(defun end-auto-push (state)
  "On the actor: mark auto-push stopped; the running loop exits at its next tick."
  (let ((engine (perception-state-engine state)))
    (setf (perception-engine-auto-running-p engine) nil)
    (incf (perception-engine-auto-generation engine))))

(defun auto-push-tick (state generation)
  "One tick, on the actor. Pushes and returns the ms to wait before the next
tick, or NIL when the loop should exit: auto-push was stopped, or a newer start
took over. A failed push does not end the loop; push-perception reports it in
lastPush, and the next tick tries again, as C++ does."
  (let ((engine (perception-state-engine state)))
    (when (and (eql generation (perception-engine-auto-generation engine))
               (perception-engine-auto-running-p engine))
      (funcall *auto-push-function* state)
      (perception-engine-auto-interval-ms engine))))

(defun run-auto-push-loop (actor generation interval-ms)
  "The timer thread for one start."
  (bt:make-thread
   (lambda ()
     (let ((delay interval-ms))
       (loop
         (sleep (/ delay 1000.0))
         ;; An actor that does not answer in time is not a stop: keep the
         ;; cadence, and let the generation check on a later tick end the loop.
         (let ((next (handler-case
                         (actor-ask actor (lambda (state) (auto-push-tick state generation))
                                    :timeout 120)
                       (error () delay))))
           (unless next (return))
           (setf delay next)))))
   :name "perception-auto-push"))

(defun start-auto-push (actor interval-ms)
  "POST /api/auto/start and the MCP perception_start_auto tool. Supersedes any
running loop, starts one timer, and returns the interval it runs at."
  (destructuring-bind (generation . interval)
      (actor-ask actor (lambda (state)
                         (cons (begin-auto-push state interval-ms)
                               (perception-engine-auto-interval-ms (perception-state-engine state)))))
    (run-auto-push-loop actor generation interval)
    interval))

(defun stop-auto-push (actor)
  "POST /api/auto/stop and the MCP perception_stop_auto tool."
  (actor-ask actor (lambda (state) (end-auto-push state)))
  t)

;; Bundled yuma-agriculture demo mapping registry for GET /api/mqtt/example.
;; Mirrors RealityEngine_CPP/config/mqtt-mappings.yuma-agriculture.json.
;; Band normalization emits 1.0 (in nominal range) or 0.0 (out of range),
;; producing the 4-bit status patterns the AGX001/005/026/032 machines expect.
(defparameter +mqtt-example-mappings+
  (parse-json "{\"version\":\"1.0\",\"defaults\":{\"ttlMs\":60000,\"qos\":0,\"acceptRetained\":true,\"pushMode\":\"debounced\",\"debounceMs\":500},\"mappings\":[
    {\"id\":\"agx001-ph-ok\",        \"topicFilter\":\"LATERAL/WaterSuite/DEV0000001/SensorReadings/v1\",     \"sensorIdTemplate\":\"agx001.water.ph.ok\",        \"region\":{\"offset\":40, \"length\":1},\"extract\":{\"type\":\"json\",\"pointer\":\"/data/wpH\"},        \"normalize\":{\"mode\":\"band\",\"min\":6.5,  \"max\":8.5}},
    {\"id\":\"agx001-ec-ok\",        \"topicFilter\":\"LATERAL/WaterSuite/DEV0000001/SensorReadings/v1\",     \"sensorIdTemplate\":\"agx001.water.ec.ok\",        \"region\":{\"offset\":41, \"length\":1},\"extract\":{\"type\":\"json\",\"pointer\":\"/data/wEC\"},         \"normalize\":{\"mode\":\"band\",\"min\":0.5,  \"max\":3.0}},
    {\"id\":\"agx001-orp-ok\",       \"topicFilter\":\"LATERAL/WaterSuite/DEV0000001/SensorReadings/v1\",     \"sensorIdTemplate\":\"agx001.water.orp.ok\",       \"region\":{\"offset\":42, \"length\":1},\"extract\":{\"type\":\"json\",\"pointer\":\"/data/wORP\"},        \"normalize\":{\"mode\":\"band\",\"min\":200,  \"max\":600}},
    {\"id\":\"agx001-turbidity-ok\", \"topicFilter\":\"LATERAL/WaterSuite/DEV0000001/SensorReadings/v1\",     \"sensorIdTemplate\":\"agx001.water.turbidity.ok\", \"region\":{\"offset\":43, \"length\":1},\"extract\":{\"type\":\"json\",\"pointer\":\"/data/wTurbidity\"}, \"normalize\":{\"mode\":\"band\",\"min\":0,    \"max\":100}},
    {\"id\":\"agx005-do-ok\",        \"topicFilter\":\"LATERAL/DOSuite/DEV0000017/SensorReadings/v1\",        \"sensorIdTemplate\":\"agx005.do.level.ok\",        \"region\":{\"offset\":84, \"length\":1},\"extract\":{\"type\":\"json\",\"pointer\":\"/data/wDO\"},         \"normalize\":{\"mode\":\"band\",\"min\":5,    \"max\":25}},
    {\"id\":\"agx005-do-temp-ok\",   \"topicFilter\":\"LATERAL/DOSuite/DEV0000017/SensorReadings/v1\",        \"sensorIdTemplate\":\"agx005.do.temp.ok\",         \"region\":{\"offset\":85, \"length\":1},\"extract\":{\"type\":\"json\",\"pointer\":\"/data/wDOTemp\"},     \"normalize\":{\"mode\":\"band\",\"min\":60,   \"max\":85}},
    {\"id\":\"agx005-do-watch\",     \"topicFilter\":\"LATERAL/DOSuite/DEV0000017/SensorReadings/v1\",        \"sensorIdTemplate\":\"agx005.do.watch\",           \"region\":{\"offset\":86, \"length\":1},\"extract\":{\"type\":\"json\",\"pointer\":\"/data/wDO\"},         \"normalize\":{\"mode\":\"band\",\"min\":3,    \"max\":5}},
    {\"id\":\"agx005-temp-watch\",   \"topicFilter\":\"LATERAL/DOSuite/DEV0000017/SensorReadings/v1\",        \"sensorIdTemplate\":\"agx005.do.temp.watch\",      \"region\":{\"offset\":87, \"length\":1},\"extract\":{\"type\":\"json\",\"pointer\":\"/data/wDOTemp\"},     \"normalize\":{\"mode\":\"band\",\"min\":85,   \"max\":95}},
    {\"id\":\"agx026-temp-ok\",      \"topicFilter\":\"LATERAL/AmbientSuite/DEV0000009/SensorReadings/v1\",   \"sensorIdTemplate\":\"agx026.temp.ok\",            \"region\":{\"offset\":184,\"length\":1},\"extract\":{\"type\":\"json\",\"pointer\":\"/data/aTemp\"},       \"normalize\":{\"mode\":\"band\",\"min\":65,   \"max\":85}},
    {\"id\":\"agx026-humidity-ok\",  \"topicFilter\":\"LATERAL/AmbientSuite/DEV0000009/SensorReadings/v1\",   \"sensorIdTemplate\":\"agx026.humidity.ok\",        \"region\":{\"offset\":185,\"length\":1},\"extract\":{\"type\":\"json\",\"pointer\":\"/data/aHum\"},        \"normalize\":{\"mode\":\"band\",\"min\":40,   \"max\":70}},
    {\"id\":\"agx026-temp-watch\",   \"topicFilter\":\"LATERAL/AmbientSuite/DEV0000009/SensorReadings/v1\",   \"sensorIdTemplate\":\"agx026.temp.watch\",         \"region\":{\"offset\":186,\"length\":1},\"extract\":{\"type\":\"json\",\"pointer\":\"/data/aTemp\"},       \"normalize\":{\"mode\":\"band\",\"min\":85,   \"max\":95}},
    {\"id\":\"agx026-humidity-watch\",\"topicFilter\":\"LATERAL/AmbientSuite/DEV0000009/SensorReadings/v1\",  \"sensorIdTemplate\":\"agx026.humidity.watch\",     \"region\":{\"offset\":187,\"length\":1},\"extract\":{\"type\":\"json\",\"pointer\":\"/data/aHum\"},        \"normalize\":{\"mode\":\"band\",\"min\":20,   \"max\":40}},
    {\"id\":\"agx032-co2-ok\",       \"topicFilter\":\"LATERAL/AmbientSuite/DEV0000009/SensorReadings/v1\",   \"sensorIdTemplate\":\"agx032.co2.ok\",             \"region\":{\"offset\":228,\"length\":1},\"extract\":{\"type\":\"json\",\"pointer\":\"/data/aCO2\"},        \"normalize\":{\"mode\":\"band\",\"min\":600,  \"max\":1500}},
    {\"id\":\"agx032-co2-watch\",    \"topicFilter\":\"LATERAL/AmbientSuite/DEV0000009/SensorReadings/v1\",   \"sensorIdTemplate\":\"agx032.co2.watch\",          \"region\":{\"offset\":229,\"length\":1},\"extract\":{\"type\":\"json\",\"pointer\":\"/data/aCO2\"},        \"normalize\":{\"mode\":\"band\",\"min\":1500, \"max\":3000}},
    {\"id\":\"agx032-co2-danger\",   \"topicFilter\":\"LATERAL/AmbientSuite/DEV0000009/SensorReadings/v1\",   \"sensorIdTemplate\":\"agx032.co2.danger\",         \"region\":{\"offset\":230,\"length\":1},\"extract\":{\"type\":\"json\",\"pointer\":\"/data/aCO2\"},        \"normalize\":{\"mode\":\"band\",\"min\":3000, \"max\":5000}},
    {\"id\":\"agx032-temp-ok\",      \"topicFilter\":\"LATERAL/AmbientSuite/DEV0000009/SensorReadings/v1\",   \"sensorIdTemplate\":\"agx032.temp.ok\",            \"region\":{\"offset\":231,\"length\":1},\"extract\":{\"type\":\"json\",\"pointer\":\"/data/aTemp\"},       \"normalize\":{\"mode\":\"band\",\"min\":65,   \"max\":85}}
  ]}"))

(defun perception-routes (actor)
  (list
   ;; GET /api/clock: {instance, lamport, commit, step} at the newest completed
   ;; push, commit counting completed pushes and step the globalStep (#600).
   (make-route "GET" "/api/clock" (lambda (_ body query)
                                    (declare (ignore _ body query))
                                    (let ((clock (or *pe-clock* (make-participant-clock :uuid (make-uuid))))
                                          (step (actor-ask actor (lambda (state)
                                                                   (or (perception-engine-global-step
                                                                        (perception-state-engine state))
                                                                       0)))))
                                      (destructuring-bind (lamport . commit) (pclock-last-commit clock)
                                        (json-response (obj "instance" (participant-clock-uuid clock)
                                                            "lamport" lamport "commit" commit "step" step
                                                            "headers" (pclock-headers-json clock)))))))
   (make-route "GET" "/" (lambda (_ body query)
                           (declare (ignore _ body query))
                           (json-response (obj "service" "Perception Engine (LSP)" "status" "running"))))
   (make-route "GET" "/api/health" (lambda (_ body query)
                                     (declare (ignore _ body query))
                                     ;; The ISRE composition store's budget warnings, when
                                     ;; there are any, from its cache, never through the actor.
                                     (let* ((rec (ignore-errors (perception-state-isre (actor-state actor))))
                                            (w (and rec (kstore-cached-warnings (isr-store rec))))
                                            (body (obj "status" "healthy"
                                                       "timestamp" (now-ms)
                                                       "version" "0.1.0")))
                                       (when w (setf (gethash "warnings" body) (vectorize w)))
                                       (json-response body))))
   (make-route "GET" "/api/state" (lambda (_ body query)
                                    (declare (ignore _ body query))
                                    (json-response (actor-ask actor (lambda (state)
                                                                      (perception-state-json (perception-state-engine state)))))))
   ;; Prometheus exposition — docs/PE_METRICS_CONTRACT.md.
   (make-route "GET" "/api/metrics" (lambda (_ body query)
                                      (declare (ignore _ body query))
                                      (text-response
                                       (actor-ask actor
                                                  (lambda (state)
                                                    (let ((engine (perception-state-engine state)))
                                                     (concatenate 'string
                                                      (semantic-metrics-text
                                                       (hash-table-count (perception-engine-sources engine))
                                                       (or (perception-engine-global-step engine) 0)
                                                       (or (perception-engine-dimension engine) 0)
                                                       ;; The last push's own timestamp, from the step
                                                       ;; this engine stores in `last-push`. It was a
                                                       ;; literal 0, so this runtime reported "never
                                                       ;; pushed" forever while CPP and Scala reported
                                                       ;; the real time — a metric that cannot change
                                                       ;; is not a measurement (RealityEngine_CI#407).
                                                       (let ((lp (perception-engine-last-push engine)))
                                                         (if (jobject-p lp)
                                                             (or (jnumber lp "timestamp" 0) 0)
                                                             0)))
                                                      (mqtt-metrics-text
                                                       (perception-state-mqtt-bridge state)))))))))
   (make-route "GET" "/api/integrations/status" (lambda (_ body query)
                                                  (declare (ignore _ body query))
                                                  (json-response (actor-ask actor #'integrations-status-json))))
   (make-route "GET" "/.well-known/agent-card.json"
               (lambda (_ body query)
                 (declare (ignore _ body query))
                 (let* ((svc (actor-ask actor #'perception-state-a2a))
                        (host (hunchentoot:header-in* :host))
                        (base-url (and host (plusp (length host)) (format nil "https://~a" host))))
                   (json-response (a2a-agent-card-json svc base-url)))))
   (make-route "POST" "/a2a"
               (lambda (_ body query)
                 (declare (ignore _ query))
                 (let* ((svc (actor-ask actor #'perception-state-a2a))
                        (headers (hunchentoot:headers-in*))
                        (cb (lambda (d-id st-str)
                              (actor-ask actor (lambda (state)
                                                 (update-dispatch-record state d-id (obj "status" st-str))))))
                        (commit-cb (lambda (vals ext origin-attr)
                                     (actor-ask actor
                                                (lambda (state)
                                                  (register-a2a-ingress-source
                                                   (perception-state-engine state)
                                                   vals ext
                                                   :origin-instance (getf origin-attr :origin-instance)
                                                   :foreign-origin-p (getf origin-attr :foreign-origin-p))))))
                        (res (a2a-handle-rpc svc headers body
                                             :on-dispatch-status cb
                                             :on-attributed-commit commit-cb)))
                   (json-response (cdr res) (car res)))))
   (make-route "GET" "/api/integrations/a2a/status"
               (lambda (_ body query)
                 (declare (ignore _ body query))
                 (let ((svc (actor-ask actor #'perception-state-a2a)))
                   (json-response (a2a-status-json svc)))))
   (make-route "GET" "/api/integrations/a2a/asks"
               (lambda (_ body query)
                 (declare (ignore _ body))
                 (let ((svc (actor-ask actor #'perception-state-a2a)))
                   (json-response (a2a-list-asks svc (gethash "status" query))))))
   (make-route "POST" "/api/integrations/a2a/asks/:id"
               (lambda (params body query)
                 (declare (ignore query))
                 (let* ((svc (actor-ask actor #'perception-state-a2a))
                        (cb (lambda (d-id st-str)
                              (actor-ask actor (lambda (state)
                                                 (update-dispatch-record state d-id (obj "status" st-str))))))
                        (res (a2a-resolve-ask svc (gethash "id" params) body :on-dispatch-status cb)))
                   (json-response (cdr res) (car res)))))
   (make-route "POST" "/api/integrations/completions" (lambda (_ body query)
                                                        (declare (ignore _ query))
                                                        (let ((result (actor-ask actor
                                                                                 (lambda (state)
                                                                                   (ingest-completion state body)))))
                                                          (if (consp result)
                                                              (json-response (cdr result) (car result))
                                                              (json-response result)))))
   (make-route "GET" "/api/triggers/status" (lambda (_ body query)
                                              (declare (ignore _ body query))
                                              (json-response (actor-ask actor #'triggers-status-json))))
   (make-route "GET" "/api/dispatch/ledger" (lambda (_ body query)
                                              (declare (ignore _ body query))
                                              (json-response (actor-ask actor #'ledger-json))))
   (make-route "GET" "/api/dispatch/records/:id" (lambda (params body query)
                                                   (declare (ignore body query))
                                                   (let ((record (actor-ask actor
                                                                            (lambda (state)
                                                                              (lookup-dispatch-record state (gethash "id" params))))))
                                                     (if record
                                                         (json-response (obj "record" record))
                                                         (error-response "Dispatch record not found" 404)))))
   (make-route "POST" "/api/dispatch/records/:id/replay"
               (lambda (params body query)
                 (declare (ignore query))
                 (let* ((id (gethash "id" params))
                        (fresh (eq (jget body "freshIds") t))
                        (record (actor-ask actor (lambda (state)
                                                   (replay-dispatch-record state id :fresh-ids fresh)))))
                   (if record
                       (progn
                         (broadcast (obj "type" "trigger.envelope.created"
                                         "envelopeId" (jget record "envelopeId")
                                         "correlationId" (jget record "correlationId")
                                         "dispatchId" (jget record "id")
                                         "target" (jget record "target")
                                         "mode" "replay"
                                         "replayOf" id))
                         (json-response (obj "success" t "record" record "replayOf" id
                                             "freshIds" (if fresh t +json-false+))))
                       (error-response "Dispatch record not found" 404)))))
   (make-route "PATCH" "/api/dispatch/records/:id" (lambda (params body query)
                                                     (declare (ignore query))
                                                     (let ((record (actor-ask actor
                                                                              (lambda (state)
                                                                                (update-dispatch-record state (gethash "id" params) body)))))
                                                       (if record
                                                           (progn
                                                             (broadcast (obj "type" "dispatch.record.updated"
                                                                             "dispatchId" (jstring record "id" "")
                                                                             "status" (jget record "status")
                                                                             "target" (jget record "target")
                                                                             "attempts" (jget record "attempts")
                                                                             "timestamp" (jget record "updatedAt")))
                                                             (json-response (obj "success" t "record" record)))
                                                           (error-response "Dispatch record not found" 404)))))
   (make-route "GET" "/api/integrations/ollama/status" (lambda (_ body query)
                                                         (declare (ignore _ body query))
                                                         (json-response (actor-ask actor #'ollama-status-json))))
   (make-route "POST" "/api/integrations/ollama/dispatch" (lambda (_ body query)
                                                            (declare (ignore _ query))
                                                            (json-response
                                                             (actor-ask actor
                                                                        (lambda (state)
                                                                          (dispatch-ollama state body))))))
   (make-route "GET" "/api/integrations/openai/status" (lambda (_ body query)
                                                         (declare (ignore _ body query))
                                                         (json-response (actor-ask actor #'openai-status-json))))
   (make-route "POST" "/api/integrations/openai/dispatch" (lambda (_ body query)
                                                            (declare (ignore _ query))
                                                            (json-response
                                                             (actor-ask actor
                                                                        (lambda (state)
                                                                          (dispatch-openai state body))))))
   (make-route "GET" "/api/integrations/acp/status" (lambda (_ body query)
                                                      (declare (ignore _ body query))
                                                      (json-response (actor-ask actor #'acp-status-json))))
   (make-route "POST" "/api/integrations/acp/dispatch" (lambda (_ body query)
                                                         (declare (ignore _ query))
                                                         (let ((result (actor-ask actor
                                                                                  (lambda (state)
                                                                                    (dispatch-acp state body)))))
                                                           (if (consp result)
                                                               (json-response (cdr result) (car result))
                                                               (json-response result)))))
   ;; Per source (owner, 2026-11-12; RealityEngine_CI TRANSPORT_SECURITY.md): a
   ;; source named in HEALTHKIT_CLIENT_CERTIFICATE_REQUIRED (PIM's scope pushes)
   ;; must present a lane certificate on these routes too.
   (make-route "GET" "/api/integrations/healthkit/status" (lambda (_ body query)
                                                            (declare (ignore _ body))
                                                            (or (healthkit-certificate-refusal actor (gethash "bridgeId" query))
                                                                (json-response (actor-ask actor #'healthkit-status-json)))))
   (make-route "POST" "/api/integrations/healthkit/scope"
               (lambda (_ body query)
                 (declare (ignore _ query))
                 (or (healthkit-certificate-refusal actor (or (let ((s (jstring body "source"))) (and (plusp (length s)) s))
                                                              (jstring body "bridgeId")))
                     (let* ((bearer (request-bearer-token))
                            (result (actor-ask actor (lambda (state) (healthkit-scope-change state body bearer)))))
                       (json-response (cdr result) (car result))))))
   (make-route "POST" "/api/integrations/healthkit/resync"
               (lambda (_ body query)
                 (declare (ignore _ query))
                 (let* ((bearer (request-bearer-token))
                        (result (actor-ask actor (lambda (state) (healthkit-resync-request state body bearer)))))
                   (json-response (cdr result) (car result)))))
   (make-route "POST" "/api/integrations/healthkit/ingest" (lambda (_ body query)
                                                             (declare (ignore _ query))
                                                             (or (healthkit-certificate-refusal actor (jstring body "bridgeId"))
                                                             (let* ((bearer (request-bearer-token))
                                                                    (result (actor-ask actor
                                                                                       (lambda (state)
                                                                                         (ingest-healthkit state body bearer)))))
                                                               (if (consp result)
                                                                   (json-response (cdr result) (car result))
                                                                   (json-response result))))))
   (make-route "GET" "/api/integrations/carekit/status" (lambda (_ body query)
                                                          (declare (ignore _ body query))
                                                          (json-response (actor-ask actor #'carekit-status-json))))
   (make-route "POST" "/api/integrations/carekit/ingest" (lambda (_ body query)
                                                           (declare (ignore _ query))
                                                           (let ((result (actor-ask actor
                                                                                    (lambda (state)
                                                                                      (ingest-carekit state body)))))
                                                             (if (consp result)
                                                                 (json-response (cdr result) (car result))
                                                                 (json-response result)))))
   (make-route "GET" "/api/integrations/localai/status" (lambda (_ body query)
                                                         (declare (ignore _ body query))
                                                         (json-response (actor-ask actor #'localai-status-json))))
   (make-route "GET" "/api/integrations/localai/catalog" (lambda (_ body query)
                                                          (declare (ignore _ body query))
                                                          (json-response (actor-ask actor #'localai-catalog-json))))
   (make-route "POST" "/api/integrations/localai/bootstrap" (lambda (_ body query)
                                                             (declare (ignore _ body query))
                                                             (json-response (actor-ask actor #'bootstrap-localai))))
   (make-route "POST" "/api/integrations/localai/invoke" (lambda (_ body query)
                                                          (declare (ignore _ query))
                                                          (let ((result (actor-ask actor (lambda (state) (invoke-localai state body)))))
                                                            (json-response (cdr result) (car result)))))
   (make-route "GET" "/api/integrations/localai/ledger" (lambda (_ body query)
                                                         (declare (ignore _ body query))
                                                         (json-response (actor-ask actor #'localai-ledger-json))))
   (make-route "POST" "/api/signals" (lambda (_ body query)
                                      (declare (ignore _ query))
                                      (json-response
                                       (actor-ask actor
                                                  (lambda (state)
                                                    (ingest-signal-body
                                                     state body
                                                     :default-sensor-id "localai_agent_activity"
                                                     :default-name "localai_agent_activity"
                                                     :default-ttl-ms 30000))))))
   (make-route "POST" "/api/push" (lambda (_ body query)
                                   (declare (ignore _ query))
                                   (json-response
                                    (actor-ask actor
                                               (lambda (state)
                                                 (push-perception state
                                                                  (jbool body "includeMachineResults"
                                                                         (not (jbool body "compact" nil)))
                                                                  :compact (jbool body "compact" nil)
                                                                  :only (jget body "only")))
                                               :timeout 120))))
   (make-route "GET" "/api/push/:id" (lambda (params body query)
                                      (declare (ignore body query))
                                      (error-response (format nil "Push record ~a not found" (gethash "id" params)) 404)))
   (make-route "POST" "/api/auto/start" (lambda (_ body query)
                                         (declare (ignore _ query))
                                         (let ((interval (start-auto-push actor (jnumber body "intervalMs" 1000))))
                                           (json-response (obj "success" t "intervalMs" interval)))))
   (make-route "POST" "/api/auto/stop" (lambda (_ body query)
                                        (declare (ignore _ body query))
                                        (stop-auto-push actor)
                                        (json-response (obj "success" t))))
   (make-route "PATCH" "/api/config" (lambda (_ body query)
                                      (declare (ignore _ query))
                                      ;; The ISRE composition controls (CI#603), validated
                                      ;; before anything changes.
                                      (let ((capture (jget body "isreCapture" :missing))
                                            (bytes (jget body "isreStoreMaxBytes" :missing))
                                            (select (let ((v (jget body "frameSelect" :missing)))
                                                      (if (member v (list :missing +json-null+) :test #'eq) :missing (starter-parse-select v))))
                                            (refused (when (or (not (eq (jget body "frameStarter" :missing) :missing))
                                                               (not (eq (jget body "frameOracle" :missing) :missing)))
                                                       (starter-set (jget body "frameStarter" :missing)
                                                                    (jget body "frameOracle" :missing)))))
                                        (cond
                                          ((eq select :invalid) (error-response "frameSelect requires an array of {machine, sequence?}" 400))
                                          ((progn (unless (eq select :missing)
                                                    (bt:with-lock-held ((starter-lock *starter*)) (setf (starter-select *starter*) select)))
                                                  nil))
                                          (refused (error-response (second refused) (first refused)))
                                          ((not (member capture (list :missing t +json-false+)))
                                           (error-response "isreCapture requires a boolean" 400))
                                          ((and (not (eq bytes :missing))
                                                (or (not (realp bytes)) (/= bytes (truncate bytes)) (minusp bytes)
                                                    (> bytes 9007199254740991)))
                                           (error-response "isreStoreMaxBytes requires a whole number in [0, 9007199254740991]" 400))
                                          (t
                                           (let ((result
                                                   (actor-ask actor
                                                              (lambda (state)
                                                                (let ((rec (perception-state-isre state)))
                                                                  (if (and (eq capture t) (null (isr-taxonomy rec)))
                                                                      :no-taxonomy
                                                                      (progn
                                                                        (when (jstring body "matchAlgorithm" nil)
                                                                          (setf (perception-engine-match-algorithm (perception-state-engine state))
                                                                                (jstring body "matchAlgorithm")))
                                                                        (unless (eq capture :missing) (setf (isr-capture rec) (eq capture t)))
                                                                        (unless (eq bytes :missing)
                                                                          (setf (isr-store-max-bytes rec) (truncate bytes))
                                                                          (kstore-refresh-warnings (isr-store rec) (isre-controls rec)))
                                                                        (obj "success" t
                                                                             "matchAlgorithm" (perception-engine-match-algorithm (perception-state-engine state))
                                                                             "isreCapture" (json-bool (isr-capture rec))
                                                                             "isreStoreMaxBytes" (isr-store-max-bytes rec)))))))))
                                             (if (eq result :no-taxonomy)
                                                 (error-response (format nil "isreCapture requires re-source-kinds/~d in the corpus"
                                                                         +isre-taxonomy-version+)
                                                                 409)
                                                 (json-response
                                                  (progn (setf (jget result "frameStarter") (starter-role *starter*)
                                                               (jget result "frameOracle") (or (starter-oracle *starter*) +json-null+)
                                                               (jget result "frameSelect") (bt:with-lock-held ((starter-lock *starter*)) (starter-select-json *starter*)))
                                                         result)))))))))
   ;; The frame starter (SURFACE_SPEC "Frame starter", #972).
   (make-route "GET" "/api/frames/started" (lambda (_ body query)
                                            (declare (ignore _ body query))
                                            (json-response (starter-started-json))))
   (make-route "POST" "/api/frames/requests" (lambda (_ body query)
                                              (declare (ignore _ query))
                                              (destructuring-bind (status answer) (starter-frame-request body)
                                                (json-response answer status))))
   ;; The PE half of K-lines (CI#603; SURFACE_SPEC "Routes (PE)").
   (make-route "GET" "/api/isre-composition/stats"
               (lambda (_ body query)
                 (declare (ignore _ body query))
                 (json-response (actor-ask actor (lambda (state) (isre-stats (perception-state-isre state)))))))
   (make-route "POST" "/api/isre-composition/export"
               (lambda (_ body query)
                 (declare (ignore _ query))
                 (let ((from (let ((v (jget body "from"))) (if (realp v) (truncate v) 0)))
                       (to (let ((v (jget body "to"))) (if (realp v) (truncate v) -1))))
                   (text-response (actor-ask actor (lambda (state) (isre-export (perception-state-isre state) from to)))
                                  200 "application/x-ndjson"))))
   (make-route "GET" "/api/isre-composition"
               (lambda (_ body query)
                 (declare (ignore _ body))
                 (flet ((whole (key default)
                          (let ((v (and (hash-table-p* query) (gethash key query))))
                            (cond ((or (null v) (zerop (length v))) default)
                                  ((every #'digit-char-p v) (parse-integer v))
                                  (t :bad)))))
                   (let ((from (whole "from" 0)) (to (whole "to" -1)) (limit (whole "limit" 100)))
                     (if (member :bad (list from to limit))
                         (error-response "from, to and limit are non-negative integers" 400)
                         (json-response (actor-ask actor (lambda (state)
                                                           (isre-list (perception-state-isre state) from to limit)))))))))
   (make-route "POST" "/api/reset" (lambda (_ body query)
                                    (declare (ignore _))
                                    ;; clearAudit -- opt-in, default NIL (SURFACE_SPEC.md;
                                    ;; RealityEngine_CI#1025). Absent or false, the dispatch
                                    ;; and localAI invocation ledgers survive the reset; true
                                    ;; clears both.
                                    (let* ((q (and query (jget query "clearAudit")))
                                           (b (and body (jget body "clearAudit")))
                                           (clear-audit (or (eq q t) (equal q "true") (equal q "1")
                                                            (eq b t) (equal b "true") (equal b "1"))))
                                      (json-response
                                       (actor-ask actor
                                                  (lambda (state)
                                                    ;; Reset run state in place. Rebuilding the engine
                                                    ;; struct here discarded every registered source,
                                                    ;; which is a different operation — see
                                                    ;; reset-perception-engine.
                                                    (reset-perception-engine
                                                     (perception-state-engine state))
                                                    (when clear-audit
                                                      (setf (perception-state-dispatch-ledger state) nil
                                                            (perception-state-localai-ledger state) nil))
                                                    (obj "success" t
                                                         "auditCleared" (if clear-audit t :false))))))))
   (make-route "GET" "/api/sources" (lambda (_ body query)
                                     (declare (ignore _ body query))
                                     (json-response
                                      (actor-ask actor
                                                 (lambda (state)
                                                   (obj "sources" (vectorize
                                                                   (mapcar #'source-json
                                                                           (sources-in-canonical-order
                                                                            (perception-state-engine state))))))))))
   (make-route "POST" "/api/sources" (lambda (_ body query)
                                      (declare (ignore _ query))
                                      (json-response
                                       (actor-ask actor
                                                  (lambda (state)
                                                    (let ((source (ensure-source-id (perception-state-engine state)
                                                                                    (source-from-json body))))
                                                      (obj "source" (source-json source))))))))
   (make-route "PATCH" "/api/sources/:id"
     (lambda (params body query)
       (declare (ignore query))
       (let ((result
               (actor-ask actor
                 (lambda (state)
                   (let* ((engine (perception-state-engine state))
                          (id (gethash "id" params))
                          (source (gethash id (perception-engine-sources engine))))
                     (when source
                       (if (not (eq (jget body "reconcileExpired" :missing) :missing))
                           (if (and (= (hash-table-count body) 1)
                                    (reconcile-expired-source engine id (jget body "reconcileExpired")))
                               (obj "source" (source-json source) "reconciliation"
                                    (obj "version" 1 "scope" "SOURCE_REGION" "cacheFence" t "sensorWritesReplayed" 0))
                               :reconciliation-conflict)
                           (progn
                             (when (jstring body "name" nil)
                               (setf (source-name source) (jstring body "name")))
                             (when (not (eq (jget body "active" :missing) :missing))
                               (patch-source-activity source (jbool body "active" t)))
                             (obj "source" (source-json source))))))))))
         (cond ((eq result :reconciliation-conflict)
                (error-response "Source reconciliation precondition failed" 409))
               (result (json-response result))
               (t (error-response "Source not found" 404))))))
   (make-route "POST" "/api/sources/bootstrap-from-machines" (lambda (_ body query)
                                                              (declare (ignore _ body query))
                                                              (text-response
                                                               (canonical-bootstrap-summary-json
                                                                (actor-ask actor #'bootstrap-test-sources-from-machines))
                                                               200
                                                               "application/json; charset=utf-8")))
   ;; STT contention (ARBITER_CONTRACT.md section 4.4b): contended cells of the
   ;; last push assembly and cumulative per-source counters.
   (make-route "GET" "/api/sources/contention" (lambda (_ body query)
                                                 (declare (ignore _ body query))
                                                 (json-response
                                                  (actor-ask actor
                                                             (lambda (state)
                                                               (source-contention-json
                                                                (perception-state-engine state)))))))
   (make-route "POST" "/api/machines/:id/mutation" (lambda (params body query)
                                                     (declare (ignore query))
                                                     (destructuring-bind (status answer)
                                                         (actor-ask actor (lambda (state) (accept-mutation state (gethash "id" params) body)))
                                                       (json-response answer status))))
   (make-route "DELETE" "/api/sources/:id" (lambda (params body query)
                                            (declare (ignore body query))
                                            (json-response
                                             (actor-ask actor
                                                        (lambda (state)
                                                          (obj "success"
                                                               (json-bool
                                                                (remhash (gethash "id" params)
                                                                         (perception-engine-sources
                                                                          (perception-state-engine state))))))))))
   (make-route "POST" "/api/sensors/:sensorId" (lambda (params body query)
                                                (declare (ignore query))
                                                (let ((result (actor-ask actor
                                                                         (lambda (state)
                                                                           (let ((source (sensor-exists-p (perception-state-engine state)
                                                                                                          (gethash "sensorId" params))))
                                                                             (when source
                                                                               (record-sensor-value source (numbers-from-json (jget body "values")))
                                                                               (obj "success" t
                                                                                    "sensorId" (gethash "sensorId" params)
                                                                                    "timestamp" (now-ms))))))))
                                                  (if result
                                                      (json-response result)
                                                      (error-response "No sensor source with requested sensorId" 404)))))
   (make-route "GET" "/api/machines" (lambda (_ body query)
                                      (declare (ignore _ body query))
                                      (handler-case
                                          (json-response (http-get-json (format nil "~a/api/machines"
                                                                                (actor-ask actor #'perception-state-reality-url))))
                                        (error (condition) (error-response (princ-to-string condition) 502)))))
   ;; MQTT bridge — same surface as AI / CPP / Scala.  Returns enabled=false when
   ;; MQTT_BROKER_HOST/MQTT_BROKER_URL was not set at PE startup; otherwise
   ;; reports connection state + bridge-level counters + the broker config.
   (make-route "GET" "/api/mqtt/status"
               (lambda (_ body query)
                 (declare (ignore _ body query))
                 (json-response
                  (actor-ask actor
                             (lambda (state)
                               (let ((b (perception-state-mqtt-bridge state)))
                                 (if (null b)
                                     (obj "enabled" (json-bool nil))
                                     (let ((stats (mqtt-bridge-stats-snapshot b))
                                           (cfg (reality-engine-lsp::%mqtt-client-config
                                                 (reality-engine-lsp::%mqtt-bridge-client b))))
                                       (let ((bridge-obj (obj)))
                                         (loop for (k . v) in stats
                                               do (setf (jget bridge-obj k) v))
                                         (let ((cs (mqtt-client-stats-snapshot
                                                    (reality-engine-lsp::%mqtt-bridge-client b))))
                                           ;; The client's own counters, as the C++ PE reports
                                           ;; them: a connection the broker keeps dropping shows
                                           ;; here, not only as missing messages (LSP#197).
                                           (setf (jget bridge-obj "connectAttempts") (mqtt-client-stats-connect-attempts cs)
                                                 (jget bridge-obj "connectSuccesses") (mqtt-client-stats-connect-successes cs)
                                                 (jget bridge-obj "reconnects") (mqtt-client-stats-reconnects cs)
                                                 (jget bridge-obj "pingsSent") (mqtt-client-stats-pings-sent cs)
                                                 (jget bridge-obj "bytesReceived") (mqtt-client-stats-bytes-received cs)
                                                 (jget bridge-obj "lastMessageAtMs") (mqtt-client-stats-last-message-at-ms cs)))
                                         (obj "enabled" (json-bool t)
                                              "connected" (json-bool (mqtt-bridge-connected-p b))
                                              "brokerHost" (mqtt-client-config-broker-host cfg)
                                              "brokerPort" (mqtt-client-config-broker-port cfg)
                                              "clientId" (mqtt-client-config-client-id cfg)
                                              "bridge" bridge-obj
                                              "mappings" (length (mqtt-mapping-registry-rules
                                                                  (mqtt-bridge-registry b)))))))))))))
   ;; Mapping registry — read-only.  Returns the canonical {mappings:[...]}
   ;; shape with per-rule counters.  Enabled=false when bridge is off.
   (make-route "GET" "/api/mqtt/mappings"
               (lambda (_ body query)
                 (declare (ignore _ body query))
                 (json-response
                  (actor-ask actor
                             (lambda (state)
                               (let ((b (perception-state-mqtt-bridge state)))
                                 (if (null b)
                                     (obj "enabled" (json-bool nil) "mappings" (arr))
                                     (let ((body (mqtt-mapping-registry-to-json
                                                  (mqtt-bridge-registry b))))
                                       (setf (jget body "enabled") (json-bool t))
                                       body))))))))
   ;; PUT /api/mqtt/mappings — replace the registry and reload the bridge.
   ;; Validates via mqtt-mapping-registry-from-json (throws on schema
   ;; error → caught + returned as 400); runs overlap validation; rebuilds
   ;; the bridge keeping the existing client config.  Returns the new
   ;; mappings count + warnings.
   (make-route "PUT" "/api/mqtt/mappings"
               (lambda (_ body query)
                 (declare (ignore _ query))
                 (let ((result (actor-ask actor
                                          (lambda (state)
                                            (mqtt-reload-bridge state body)))))
	                   (cond
	                     ((stringp result) (error-response result 400))
	                     (t (json-response result))))))
   (make-route "POST" "/api/mqtt/enable"
               (lambda (_ body query)
                 (declare (ignore _ query))
                 (let ((result (actor-ask actor
                                          (lambda (state)
                                            (mqtt-enable-bridge state actor body)))))
                   (cond
                     ((stringp result) (error-response result 400))
                     (t (json-response result))))))
   (make-route "POST" "/api/mqtt/disable"
               (lambda (_ body query)
                 (declare (ignore _ body query))
                 (actor-ask actor
                            (lambda (state)
                              (let ((b (perception-state-mqtt-bridge state)))
                                (when b
                                  (mqtt-bridge-stop b)
                                  (setf (perception-state-mqtt-bridge state) nil)
                                  (format *standard-output*
                                          "[MQTT] bridge disabled via API~%")))))
                 (json-response (obj "success" (json-bool t) "enabled" (json-bool nil)))))

   ;; GET /api/mqtt/example — bundled yuma-agriculture demo registry.
   ;; Mirrors RealityEngine_CPP/config/mqtt-mappings.yuma-agriculture.json.
   ;; Uses band normalization so cells emit 1.0/0.0, matching the 4-bit
   ;; status pattern the agriculture machines (AGX001/005/026/032) expect.
   (make-route "GET" "/api/mqtt/example"
               (lambda (_ body query)
                 (declare (ignore _ body query))
                 (json-response +mqtt-example-mappings+)))))

;; ── MQTT ingest path ────────────────────────────────────────────────────────
;;
;; Same contract as the AI ingestMqttSignal / CPP feed_mqtt_signal: every
;; accepted broker message resolves to a {sensorId, region, values, ttlMs}
;; tuple and flows through the existing sensor-source path — no special-case
;; downstream of decode.

;; Enabling the bridge is the MQTT integration registering, so it declares the
;; sources its rules fix there and then, inactive, before any message
;; (RealityEngine_CI#163 points 1 and 2a; #1199: this runtime used to create
;; them on first signal only, so its MQTT source count followed what the broker
;; happened to deliver). A rule qualifies when its topic filter has no wildcard
;; (+ or #) and its sensorIdTemplate no capture ({n}); an empty template
;; resolves to the topic. The same rule as Scala's MqttSources.declarable and
;; C++'s MappingRegistry::declarable_sources. An existing source is left alone;
;; ingest-mqtt-signal finds it by sensor id and earns its activity.
(defun mqtt-declarable-p (rule)
  (let ((filter (or (mqtt-mapping-rule-topic-filter rule) ""))
        (tpl (or (mqtt-mapping-rule-sensor-id-template rule) "")))
    (and (not (find-if (lambda (c) (member c '(#\+ #\#))) filter))
         (not (find #\{ tpl)))))

(defun declare-mqtt-sources (state registry)
  "Declare REGISTRY's declarable sources on STATE's engine, inactive. Returns
how many were declared."
  (let ((engine (perception-state-engine state))
        (declared 0))
    (loop for rule across (mqtt-mapping-registry-rules registry)
          when (mqtt-declarable-p rule)
            do (let* ((topic (mqtt-mapping-rule-topic-filter rule))
                      (tpl (or (mqtt-mapping-rule-sensor-id-template rule) ""))
                      (sensor-id (if (string= tpl "") topic tpl))
                      (ttl-ms (mqtt-mapping-rule-ttl-ms rule)))
                 (unless (sensor-exists-p engine sensor-id)
                   (ensure-source-id engine
                                     (make-source :id sensor-id
                                                  :kind "sensor"
                                                  :name (format nil "mqtt:~a" topic)
                                                  :active-p nil
                                                  :region (make-region :offset (mqtt-mapping-rule-offset rule)
                                                                       :length (mqtt-mapping-rule-length rule))
                                                  :sensor-id sensor-id
                                                  :last-value nil
                                                  :last-updated 0
                                                  :ttl-ms (if (and ttl-ms (> ttl-ms 0)) ttl-ms 30000)
                                                  :origin "mqtt"))
                   (incf declared))))
    declared))

(defun ingest-mqtt-signal (state sensor-id offset length values ttl-ms topic mapping-id)
  "Apply an MQTT-driven sensor update to the perception engine.  When a
sensor source with sensor-id already exists, update its lastValue +
lastUpdated.  Otherwise auto-create a sensor source covering the
mapping's declared region + TTL.  Mirrors ingestMqttSignal (AI) and
feed_mqtt_signal (CPP)."
  (let* ((engine (perception-state-engine state))
         (existing (sensor-exists-p engine sensor-id)))
    (cond
      (existing
       (record-sensor-value existing values))
      (t
       ;; Auto-provision declares the source inactive and lets the value that
       ;; triggered the provisioning earn its activity, exactly as it would on
       ;; any later ingest.  Hardcoding active-p t here made the MQTT path the
       ;; one place where registration originated activity.
       (record-sensor-value
        (ensure-source-id engine
                          (make-source :id sensor-id
                                       :kind "sensor"
                                       :name (format nil "mqtt:~a" topic)
                                       :active-p nil
                                       :region (make-region :offset offset :length length)
                                       :sensor-id sensor-id
                                       :last-value nil
                                       :last-updated 0
                                       :ttl-ms (if (> ttl-ms 0) ttl-ms 30000)
                                       :origin "mqtt"))
        values)))
    (broadcast (obj "type" "mqtt-ingest"
                    "payload" (obj "sensorId" sensor-id
                                   "offset" offset
                                   "length" length
                                   "values" (vectorize values)
                                   "ttlMs" ttl-ms
                                   "topic" topic
                                   "mappingId" mapping-id
                                   "timestamp" (now-ms))))))

(defun mqtt-reload-bridge (state body)
  "PUT /api/mqtt/mappings handler — validate the new registry, stop the
old bridge, build a new one preserving the existing client config, and
start it.  Returns a JSON object on success or an error string when the
operator's input is invalid."
  (let ((current (perception-state-mqtt-bridge state)))
    (when (null current)
      (return-from mqtt-reload-bridge
        "no broker config — set MQTT_BROKER_HOST at PE startup before reloading mappings"))
    (let ((new-registry nil))
      (handler-case
          (setf new-registry (mqtt-mapping-registry-from-json body))
        (error (c)
          (return-from mqtt-reload-bridge (format nil "schema: ~a" c))))
      (when (zerop (length (mqtt-mapping-registry-rules new-registry)))
        (return-from mqtt-reload-bridge
          "mappings array is empty — at least one rule is required"))
      (let* ((allow (member (env "MQTT_ALLOW_REGION_OVERLAP" "0")
                            '("1" "true" "TRUE" "yes") :test #'string=))
             (warnings (mqtt-validate-overlaps new-registry allow))
             (config (reality-engine-lsp::%mqtt-client-config
                      (reality-engine-lsp::%mqtt-bridge-client current))))
        (mqtt-bridge-stop current)
        (let ((bridge (make-mqtt-bridge config new-registry
                                        (reality-engine-lsp::%mqtt-bridge-ingest-callback current)
                                        (reality-engine-lsp::%mqtt-bridge-push-trigger current))))
          (mqtt-bridge-start bridge)
          (setf (perception-state-mqtt-bridge state) bridge)
          (declare-mqtt-sources state new-registry)
          (obj "success" (json-bool t)
               "enabled" (json-bool t)
               "mappings" (length (mqtt-mapping-registry-rules new-registry))
               "warnings" (vectorize warnings)))))))

(defun parse-mqtt-broker-url (url)
  "Parse 'mqtt://host:port' or 'host:port' into (values host port).
Port defaults to 1883 when absent or unparseable."
  (let* ((addr (let ((sep (search "://" url)))
                 (if sep (subseq url (+ sep 3)) url)))
         (colon (position #\: addr :from-end t))
         (host  (if colon (subseq addr 0 colon) addr))
         (port  (when colon
                  (parse-integer (subseq addr (1+ colon)) :junk-allowed t))))
    (values host (or port 1883))))

(defun mqtt-enable-bridge (state actor body)
  "POST /api/mqtt/enable handler — parse brokerUrl + mappings, build and
start a new MQTT bridge.  Returns a JSON object on success or an error
string when input is invalid."
  (let* ((broker-url   (jget body "brokerUrl"))
         (mappings-val (jget body "mappings"))
         (body-username (let ((v (jget body "username"))) (when (and v (string/= v "")) v)))
         (body-password (let ((v (jget body "password"))) (when (and v (string/= v "")) v))))
    (when (or (null broker-url) (string= broker-url ""))
      (return-from mqtt-enable-bridge "brokerUrl is required"))
    (multiple-value-bind (broker-host broker-port)
        (parse-mqtt-broker-url broker-url)
      (let ((new-registry nil))
        (handler-case
            (setf new-registry (mqtt-mapping-registry-from-json
                                (or mappings-val (obj "mappings" (arr)))))
          (error (c)
            (return-from mqtt-enable-bridge (format nil "schema: ~a" c))))
        (when (zerop (length (mqtt-mapping-registry-rules new-registry)))
          (return-from mqtt-enable-bridge
            "mappings array is empty — at least one rule is required"))
        (let* ((allow (member (env "MQTT_ALLOW_REGION_OVERLAP" "0")
                              '("1" "true" "TRUE" "yes") :test #'string=))
               (warnings (mqtt-validate-overlaps new-registry allow))
               (current  (perception-state-mqtt-bridge state))
               (existing-client-id (when current
                                     (mqtt-client-config-client-id
                                      (reality-engine-lsp::%mqtt-client-config
                                       (reality-engine-lsp::%mqtt-bridge-client current)))))
               (cfg (make-mqtt-client-config
                     :broker-host broker-host
                     :broker-port broker-port
                     ;; The instance's own id (MQTT_CLIENT_ID, per instance from
                     ;; startUniverse.sh): after a disable there is no current
                     ;; bridge, and the fixed default made every LSP PE on the
                     ;; shared broker one client, each connect evicting the
                     ;; others (LSP#197).
                     :client-id   (or existing-client-id
                                      (let ((v (uiop:getenv "MQTT_CLIENT_ID")))
                                        (when (and v (string/= v "")) v))
                                      "reality-engine-pe-lsp")
                     :username    body-username
                     :password    body-password))
               (ingest (lambda (sensor-id offset length values ttl-ms topic mapping-id)
                         (actor-tell actor
                                     (lambda (st)
                                       (ingest-mqtt-signal st sensor-id offset length
                                                           values ttl-ms topic mapping-id)))))
               (trigger (lambda ()
                          (actor-tell actor
                                      (lambda (st)
                                        (handler-case (push-perception st nil)
                                          (error (c)
                                            (format *error-output*
                                                    "[mqtt-bridge] push trigger error: ~a~%" c))))))))
          (when current (mqtt-bridge-stop current))
          (let ((bridge (make-mqtt-bridge cfg new-registry ingest trigger)))
            (handler-case
                (progn
                  (mqtt-bridge-start bridge)
                  (setf (perception-state-mqtt-bridge state) bridge)
                  (declare-mqtt-sources state new-registry)
                  (format *standard-output*
                          "[MQTT] bridge enabled via API — broker=~a:~a mappings=~a~%"
                          broker-host broker-port
                          (length (mqtt-mapping-registry-rules new-registry)))
                  (obj "success" (json-bool t)
                       "enabled" (json-bool t)
                       "mappings" (length (mqtt-mapping-registry-rules new-registry))
                       "warnings" (vectorize warnings)))
              (error (c)
                (setf (perception-state-mqtt-bridge state) nil)
                (format nil "MQTT bridge failed to start: ~a" c)))))))))

(defun maybe-boot-mqtt-bridge (state actor)
  "Build + start the MQTT bridge from the environment, when configured.
Stamps the bridge on STATE so PE routes can read it.  Failure during
mapping-file parse leaves the bridge disabled but doesn't fail the PE
startup — the PE still serves HTTP signals as a pure REST engine."
  (let ((env-pair (mqtt-bridge-from-environment)))
    (when env-pair
      (handler-case
          (let* ((cfg (car env-pair))
                 (reg (cdr env-pair))
                 (ingest (lambda (sensor-id offset length values ttl-ms topic mapping-id)
                           ;; Fire-and-forget into the actor — guarantees the
                           ;; engine mutation runs serialized with every other
                           ;; perception-state operation.
                           (actor-tell
                            actor
                            (lambda (st)
                              (ingest-mqtt-signal st sensor-id offset length values ttl-ms topic mapping-id)))))
                 (trigger (lambda ()
                            (actor-tell actor
                                        (lambda (st)
                                          (handler-case (push-perception st nil)
                                            (error (c)
                                              (format *error-output*
                                                      "[mqtt-bridge] push trigger error: ~a~%" c)))))))
                 (bridge (make-mqtt-bridge cfg reg ingest trigger)))
            (mqtt-bridge-start bridge)
            (setf (perception-state-mqtt-bridge state) bridge)
            (format *standard-output* "[MQTT] bridge enabled — broker=~a:~a mappings=~a declared=~a~%"
                    (mqtt-client-config-broker-host cfg)
                    (mqtt-client-config-broker-port cfg)
                    (length (mqtt-mapping-registry-rules reg))
                    (declare-mqtt-sources state reg)))
        (error (c)
          (format *error-output* "[MQTT] bridge failed to start: ~a~%" c))))))

;;; ── The frame starter (SURFACE_SPEC "Frame starter"; CONTINUATIONS_APPROVAL_CHAIN
;;; "Frames started by a Perception Engine"; RealityEngine_CI#972, C2) ──────
;;; The PE instigates and the lifecycle governs. After each push, off the push
;;; path and in step order, the starter opens a frame per opened K-line,
;;; records a governed firing and resumes k0, and closes the frame at the
;;; K-line's close. self holds its instance's sole-use key, oracle the shared
;;; key; a delegate sends the same facts to its oracle's PE. A sandbox replica
;;; (PE_SANDBOX=1) accepts only off. As C++.

(defstruct (frame-starter (:conc-name starter-))
  (lock (bt:make-lock "frame-starter"))
  (wake (bt:make-condition-variable))
  (queue nil) (thread nil)
  (role "off") (oracle nil) (reality-url nil) (instance-uuid nil)
  (kline-frames (make-hash-table :test #'equal))
  (key-frames (make-hash-table :test #'equal))
  (machine-ids (make-hash-table :test #'equal))
  (pending nil) (last nil)
  ;; Which K-lines are framed (owner, 2026-12-04): none by default; a K-line
  ;; is framed when, at its open, its machine (and sequence, when named) is
  ;; selected. A list of (machine . sequence-or-nil).
  (select nil)
  (delegated (make-hash-table :test #'equal))
  ;; frame id -> the key that opened it: a frame is followed to its close with
  ;; it, whatever the role or the selection does after (owner, 2026-12-04).
  (frame-keys (make-hash-table :test #'equal))
  (busy nil)
  (started 0) (resumed 0) (closed 0) (concurrences 0) (divergences 0) (undelivered 0) (errors 0))

(defvar *starter* (make-frame-starter))

(defun starter-secrets-dir ()
  (let ((d (env "RE_SECRETS_DIR" nil)))
    (format nil "~a/RealityEngine_CI/"
            (if (and d (plusp (length d))) d (namestring (merge-pathnames ".reality-engine/secrets" (user-homedir-pathname)))))))

(defun starter-key (name)
  (let ((file (concatenate 'string (starter-secrets-dir) name)))
    (if (probe-file file) (string-trim '(#\Space #\Newline #\Return #\Tab) (safe-read-file file)) "")))

(defun starter-lifecycle-url ()
  "LIFECYCLE_URL, else the address startUniverse.sh --assets writes beside the
keys (lifecycle-starter.url), read at use: the stack starts after the PEs."
  (let ((v (env "LIFECYCLE_URL" nil)))
    (string-right-trim "/" (if (and v (plusp (length v))) v (starter-key "lifecycle-starter.url")))))

(defun starter-re-instance (st)
  (or (starter-instance-uuid st)
      (setf (starter-instance-uuid st)
            (ignore-errors (jstring (http-get-json (format nil "~a/api/engine/clock" (starter-reality-url st))) "instance" nil)))))

(defun starter-set (role oracle)
  "Validates and applies a frameStarter / frameOracle change; (status message)
when refused, else NIL."
  (let* ((st *starter*)
         (role (if (eq role :missing) (starter-role st) role))
         (oracle (cond ((stringp oracle) oracle) ((equal role "delegate") (starter-oracle st)) (t nil))))
    (cond ((not (stringp role)) (list 400 "frameStarter requires a string"))
          ((not (member role '("off" "self" "oracle" "delegate") :test #'string=))
           (list 400 "frameStarter must be off, self, oracle or delegate"))
          ((and (member (env "PE_SANDBOX" "") '("1" "true") :test #'string=) (string/= role "off"))
           (list 409 "a sandbox replica starts no frames"))
          ((and (string= role "delegate") (null oracle)) (list 409 "a delegate needs frameOracle"))
          ((and (string= role "oracle") (string= (starter-key "lifecycle-starter-shared.token") ""))
           (list 409 "frameStarter oracle requires its key"))
          ((and (string= role "self")
                (let ((uuid (starter-re-instance st)))
                  (or (null uuid) (string= (starter-key (format nil "lifecycle-starter-~a.token" uuid)) ""))))
           (list 409 "frameStarter self requires its key"))
          (t (bt:with-lock-held ((starter-lock st))
               (setf (starter-role st) role
                     (starter-oracle st) (and (string= role "delegate") oracle))
               (when (and (string/= role "off") (null (starter-thread st)))
                 (setf (starter-thread st) (bt:make-thread #'starter-loop :name "frame-starter"))))
             nil))))

(defun starter-enqueue (step)
  "Queues the step's K-line facts for the starter, with the role, the oracle and
which opened K-lines are selected taken now: a K-line's frame is decided at its
open, however late the queue reaches it. Off with nothing open, nothing is queued;
frames still open are followed to their close after the starter is switched off."
  (let ((st *starter*))
    (bt:with-lock-held ((starter-lock st))
      (let ((role (starter-role st))
            (klines (jget step "klines")))
        ;; Queued steps may still open frames, so a step is skipped only when
        ;; nothing is open and nothing is queued.
        (when (or (string/= role "off")
                  (plusp (hash-table-count (starter-kline-frames st)))
                  (plusp (hash-table-count (starter-delegated st)))
                  (starter-queue st) (starter-busy st))
          (let ((chosen (when (and (string/= role "off") (hash-table-p klines))
                          (loop for o across (jget klines "opened")
                                for focal = (jget o "focal")
                                for m = (jstring focal "machine" "")
                                for q = (or (jstring focal "sequence" nil) "")
                                when (some (lambda (p) (and (string= (car p) m) (or (null (cdr p)) (equal (cdr p) q))))
                                           (starter-select st))
                                  collect (jget o "id")))))
            (setf (starter-queue st)
                  (append (starter-queue st)
                          (list (obj "stepNumber" (jget step "stepNumber") "corpus" (jget step "corpus")
                                     "klines" klines "mergeBatch" (jget step "mergeBatch")
                                     "role" role "oracle" (or (starter-oracle st) "")
                                     "selected" (vectorize chosen)))))
            (bt:condition-notify (starter-wake st))))))))

(defun starter-loop ()
  (let ((st *starter*))
    (loop
      (let ((step (bt:with-lock-held ((starter-lock st))
                    (loop while (null (starter-queue st)) do (bt:condition-wait (starter-wake st) (starter-lock st)))
                    (setf (starter-busy st) t)
                    (pop (starter-queue st)))))
        (handler-case (starter-step step)
          (error (e)
            (bt:with-lock-held ((starter-lock st)) (incf (starter-errors st)))
            (format *error-output* "~&frame starter: ~a~%" e)))
        (bt:with-lock-held ((starter-lock st)) (setf (starter-busy st) nil))))))

(defun starter-frame-key (fingerprint machine sequence step reason)
  (sha256-hex (format nil "re-frame-key/1~%~a~%~a~%~a~%~d~%~a~%" fingerprint machine sequence step reason)))

(defun starter-machine-id (st name)
  (or (bt:with-lock-held ((starter-lock st)) (gethash name (starter-machine-ids st)))
      (let ((id (ignore-errors (jstring (http-get-json (format nil "~a/api/machines/~a/prepared" (starter-reality-url st)
                                                               (path-segment name)))
                                        "id" nil))))
        (when id (bt:with-lock-held ((starter-lock st)) (setf (gethash name (starter-machine-ids st)) id)))
        id)))

(defun starter-lifecycle-timeout ()
  "Dedicated lifecycle timeout for frame-starter HTTP calls (SURFACE_SPEC,
RealityEngine_LSP#275): 120 s by default, matching the other voters without
raising the global RE_HTTP_TOTAL_TIMEOUT_SECONDS default."
  (max 1 (env-int "PE_FRAME_STARTER_TIMEOUT_SECONDS" 120)))

(defun starter-lifecycle (method path body key)
  (http-request-json (concatenate 'string (starter-lifecycle-url) path)
                     :method method :payload body
                     :headers (list (cons "Authorization" (format nil "Bearer ~a" key)))
                     :timeout (starter-lifecycle-timeout)))

(defun starter-parse-select (value)
  "A frameSelect value, an array of {machine, sequence?}, as a list of
(machine . sequence-or-nil); :invalid when malformed."
  (if (not (vectorp value))
      :invalid
      (let ((out '()))
        (loop for e across value
              do (let ((m (and (hash-table-p e) (jget e "machine")))
                       (q (if (hash-table-p e) (jget e "sequence" :missing) :missing)))
                   (unless (and (stringp m) (plusp (length m))
                                (or (eq q :missing) (eq q +json-null+) (stringp q)))
                     (return-from starter-parse-select :invalid))
                   (push (cons m (and (stringp q) q)) out)))
        (nreverse out))))

(defun starter-select-json (st)
  (vectorize (mapcar (lambda (p) (if (cdr p) (obj "machine" (car p) "sequence" (cdr p)) (obj "machine" (car p))))
                     (starter-select st))))

(defun starter-selected-p (st machine sequence)
  (bt:with-lock-held ((starter-lock st))
    (some (lambda (p) (and (string= (car p) machine) (or (null (cdr p)) (equal (cdr p) sequence))))
          (starter-select st))))

(defun starter-refused (what fid answer)
  "A lifecycle refusal of a firing, resume or close: counted and logged."
  (format *error-output* "~&frame starter: ~a ~a refused: ~a~%" what fid
          (let ((text (ignore-errors (json-stringify answer)))) (subseq (or text "") 0 (min 300 (length (or text ""))))))
  (bt:with-lock-held ((starter-lock *starter*)) (incf (starter-errors *starter*))))

(defun starter-step (step)
  (let* ((st *starter*)
         (role (jstring step "role" "off"))
         (oracle (let ((o (jstring step "oracle" ""))) (and (plusp (length o)) o)))
         (chosen (coerce (or (jget step "selected") #()) 'list))
         (klines (jget step "klines")))
    (when (hash-table-p klines)
      (let* ((instance (starter-re-instance st))
             (fingerprint (jstring (jget step "corpus") "fingerprint" ""))
             (key (cond ((string= role "oracle") (starter-key "lifecycle-starter-shared.token"))
                        ((string= role "self") (starter-key (format nil "lifecycle-starter-~a.token" instance)))
                        (t "")))
             (n (jnumber step "stepNumber" 0)))
        ;; New frames: only K-lines selected at their open, and only while on.
        (unless (string= role "off")
          (loop for o across (jget klines "opened")
                when (member (jget o "id") chosen :test #'equal)
                  do (let* ((focal (jget o "focal"))
                            (machine (jstring focal "machine" ""))
                            (sequence (or (jstring focal "sequence" nil) ""))
                            (open (jget o "open"))
                            (fk (starter-frame-key fingerprint machine sequence (truncate (jnumber open "step" 0))
                                                   (jstring open "reason" "departure"))))
                       (if (string= role "delegate")
                           (progn
                             (bt:with-lock-held ((starter-lock st)) (setf (gethash (jget o "id") (starter-delegated st)) t))
                             (starter-delegate "opened" fk (jget o "id") n oracle machine sequence))
                           (let* ((kline (obj "id" (jget o "id") "instance" instance
                                              "focal" (obj "machine" machine "machineId" (starter-machine-id st machine) "sequence" sequence)
                                              "open" open "continues" (jget o "continues")))
                                  (f (starter-lifecycle :post "/klines/frames" (obj "key" fk "kline" kline "corpus" (jget step "corpus")) key)))
                             (bt:with-lock-held ((starter-lock st))
                               (if (jstring f "frameId" nil)
                                   (let ((fid (jstring f "frameId")))
                                     (setf (gethash (jget o "id") (starter-kline-frames st)) fid
                                           (gethash fid (starter-frame-keys st)) key)
                                     (when (string= role "oracle") (setf (gethash fk (starter-key-frames st)) fid))
                                     (incf (starter-started st))
                                     (setf (starter-last st)
                                           (last (append (starter-last st)
                                                         (list (obj "kline" (jget o "id") "key" fk "frameId" fid "step" n)))
                                                 64)))
                                   (incf (starter-errors st))))))))
          (when (string= role "oracle") (starter-settle-pending)))
        ;; A governed firing of a K-line this PE follows: recorded, and k0
        ;; resumed at the frame's first, with the key that opened it.
        (loop for op across (or (jget step "mergeBatch") #())
              when (hash-table-p (jget op "governance"))
                do (loop for kid across (or (jget op "klines") #())
                         do (cond
                              ((bt:with-lock-held ((starter-lock st)) (gethash kid (starter-delegated st)))
                               (when (string= role "delegate") (starter-delegate "firing" "" kid n oracle)))
                              (t
                               (multiple-value-bind (fid fkey)
                                   (bt:with-lock-held ((starter-lock st))
                                     (let ((fid (gethash kid (starter-kline-frames st))))
                                       (values fid (and fid (gethash fid (starter-frame-keys st))))))
                                 (when fid
                                   (let ((fired (starter-lifecycle :post (format nil "/klines/frames/~a/firings" fid)
                                                                   (obj "step" n "op" op) fkey)))
                                     (cond
                                       ((not (jstring fired "revision" nil)) (starter-refused "firing" fid fired))
                                       ;; k0 is resumed once, at the frame's first firing;
                                       ;; later firings are recorded only.
                                       ((eql (jnumber (jget fired "frame") "firings" 0) 1)
                                        (let ((resumed (starter-lifecycle :post (format nil "/frames/~a/continuations/k0/resume" fid)
                                                                          (obj "generation" 1) fkey)))
                                          (if (jstring resumed "outcome" nil)
                                              (bt:with-lock-held ((starter-lock st)) (incf (starter-resumed st)))
                                              (starter-refused "resume" fid resumed)))))))))))))
        ;; A close of a K-line this PE follows, whatever the role is now.
        (loop for c across (jget klines "closed")
              do (multiple-value-bind (fid fkey delegated)
                     (bt:with-lock-held ((starter-lock st))
                       (let ((was (remhash (jget c "id") (starter-delegated st)))
                             (fid (gethash (jget c "id") (starter-kline-frames st))))
                         (remhash (jget c "id") (starter-kline-frames st))
                         (values fid (and fid (prog1 (gethash fid (starter-frame-keys st)) (remhash fid (starter-frame-keys st)))) was)))
                   (when (and fid (not delegated))
                     (let ((closed (starter-lifecycle :post (format nil "/klines/frames/~a/close" fid)
                                                      (obj "outcome" (jget c "outcome") "reason" (jget c "reason")
                                                           "step" (jget (jget c "close") "step") "difference" (jget c "difference")
                                                           "subsumedBy" (jget c "subsumedBy"))
                                                      fkey)))
                       (if (jstring closed "outcome" nil)
                           (bt:with-lock-held ((starter-lock st)) (incf (starter-closed st)))
                           (starter-refused "close" fid closed)))))))))

(defun starter-delegate (event fk kline step oracle-id &optional machine sequence)
  "A delegate's request to its oracle's PE, resolved through the instance
registry. Undeliverable: counted, and nothing is started."
  (let* ((st *starter*)
         (url (ignore-errors
               (loop for i across (jget (http-get-json (env "RE_REGISTRY_URL" "")) "instances")
                     when (equal (jstring i "id" nil) oracle-id) return (jstring i "pe_url" nil)))))
    (unless (and url (ignore-errors (http-post-json (format nil "~a/api/frames/requests" url)
                                                    (obj "key" fk "kline" kline "instance" (starter-re-instance st)
                                                         "machine" (or machine +json-null+) "sequence" (or sequence +json-null+)
                                                         "step" step "event" event))
                                   t))
      (bt:with-lock-held ((starter-lock st)) (incf (starter-undelivered st))))))

(defun starter-record-concurrence (fid request)
  (let* ((st *starter*)
         (r (starter-lifecycle :post (format nil "/frames/~a/concurrences" fid)
                               (obj "instance" (jget request "instance") "kline" (jget request "kline") "key" (jget request "key"))
                               (starter-key "lifecycle-starter-shared.token")))
         (verdict (jstring r "verdict" "pending")))
    (bt:with-lock-held ((starter-lock st))
      (cond ((string= verdict "concurrence") (incf (starter-concurrences st)))
            ((string= verdict "divergence") (incf (starter-divergences st)))))
    (obj "success" t "frame" fid "verdict" verdict)))

(defun starter-frame-request (body)
  "POST /api/frames/requests, on an oracle: (status body)."
  (let* ((st *starter*)
         (machine (jstring body "machine" nil))
         ;; A K-line outside this oracle's own selection is untracked here,
         ;; answered at once and never held as pending.
         (untracked (and machine (equal (jstring body "event" nil) "opened")
                         (not (starter-selected-p st machine (or (jstring body "sequence" nil) "")))))
         (fid (bt:with-lock-held ((starter-lock st))
                (cond ((string/= (starter-role st) "oracle") :not-oracle)
                      (untracked :untracked)
                      ((not (equal (jstring body "event" nil) "opened")) :later)
                      (t (or (gethash (jstring body "key" "") (starter-key-frames st))
                             (progn (setf (starter-pending st) (append (starter-pending st) (list body))) :later)))))))
    (case fid
      (:not-oracle (list 409 (obj "error" "this PE is not an oracle")))
      (:later (list 200 (obj "success" t "frame" +json-null+ "verdict" "pending")))
      (:untracked (list 200 (obj "success" t "frame" +json-null+ "verdict" "untracked")))
      (t (list 200 (starter-record-concurrence fid body))))))

(defun starter-settle-pending ()
  (let* ((st *starter*)
         (ready (bt:with-lock-held ((starter-lock st))
                  (let (now keep)
                    (dolist (p (starter-pending st))
                      (let ((fid (gethash (jstring p "key" "") (starter-key-frames st))))
                        (if fid (push (cons fid p) now) (push p keep))))
                    (setf (starter-pending st) (nreverse keep))
                    (nreverse now)))))
    (loop for (fid . p) in ready do (starter-record-concurrence fid p))))

(defun starter-started-json ()
  (let ((st *starter*))
    (bt:with-lock-held ((starter-lock st))
      (obj "role" (starter-role st) "oracle" (or (starter-oracle st) +json-null+)
           "select" (vectorize (mapcar (lambda (p) (if (cdr p) (obj "machine" (car p) "sequence" (cdr p)) (obj "machine" (car p))))
                                       (starter-select st)))
           "started" (starter-started st) "resumed" (starter-resumed st) "closed" (starter-closed st)
           "concurrences" (starter-concurrences st) "divergences" (starter-divergences st)
           "undelivered" (starter-undelivered st) "pending" (length (starter-pending st)) "errors" (starter-errors st)
           "queued" (+ (length (starter-queue st)) (if (starter-busy st) 1 0))
           "open" (hash-table-count (starter-kline-frames st))
           "last" (vectorize (starter-last st))))))

(defun start-perception-service (&key (port 5600)
                                      (reality-url "http://localhost:5601")
                                      (localai-url "http://localhost:4000")
                                      (localai-machine-dir "../localAIStack/data/machines")
                                      (dimension 7680))
  ;; The PE's participant clock, booted before it calls anyone (#600): every
  ;; request a receive, every response and call to an internal peer a send.
  (setf *pe-clock* (boot-participant-clock "PE_INSTANCE_UUID"))
  (install-participant-clock *pe-clock*)
  (let* ((state (make-perception-state-from-config :dimension dimension
                                                   :reality-url reality-url
                                                   :localai-url localai-url
                                                   :localai-machine-dir localai-machine-dir))
         (actor (state-actor "perception-service" state)))
    (setf (perception-state-isre state) (make-engine-isre-recorder (participant-clock-uuid *pe-clock*)))
    (setf (perception-state-a2a state) (make-a2a-service-from-env (participant-clock-uuid *pe-clock*) :port port))
    (let ((rec (perception-state-isre state))) (kstore-refresh-warnings (isr-store rec) (isre-controls rec)))
    (load-integrations-config state)
    ;; The frame starter's RE and its role at boot (PE_FRAME_STARTER,
    ;; PE_FRAME_ORACLE); off unless configured (#972).
    (setf (starter-reality-url *starter*) reality-url)
    (let ((sel (env "PE_FRAME_SELECT" "")))
      (when (plusp (length sel))
        (let ((parsed (handler-case (starter-parse-select (parse-json sel)) (error () :invalid))))
          (if (eq parsed :invalid)
              (format *error-output* "~&frame starter: PE_FRAME_SELECT refused: an array of {machine, sequence?} is required~%")
              (setf (starter-select *starter*) parsed)))))
    (let ((role (env "PE_FRAME_STARTER" "")))
      (when (plusp (length role))
        (let ((refused (starter-set role (let ((o (env "PE_FRAME_ORACLE" ""))) (if (plusp (length o)) o :missing)))))
          (when refused (format *error-output* "~&frame starter: PE_FRAME_STARTER=~a refused: ~a~%" role (second refused))))))
    ;; No machine catalog is copied (option A, RealityEngine_CI#972): the merge
    ;; entry carries its fold's transformation, and dispatch fills its binding
    ;; cache on demand (FETCH-MACHINE-FOR-DISPATCH).
    ;; Intern the corpus test sources — part of ingesting the machines, not an
    ;; optional extra. A machine's `inputSequences` become a test source over
    ;; its own region, and those sources are the material the ISRE seed queue is
    ;; composed from; a runtime holding a corpus but no test sources has nothing
    ;; to be presented with.
    ;;
    ;; This runtime previously had no boot path at all and only interned on
    ;; POST /api/sources/bootstrap-from-machines, so it depended on the launcher
    ;; remembering to call it. C++ read PE_SOURCE_BOOTSTRAP but defaulted off,
    ;; and Scala seeded unconditionally while ignoring the flag — three
    ;; runtimes, three post-boot source sets, before any comparison began
    ;; (RealityEngine_Scala#63).
    ;;
    ;; PE_SOURCE_BOOTSTRAP=off suppresses it, which is what a harness driving
    ;; its own per-iteration bootstrap wants (test-corpus-parity-loop.sh). The
    ;; POST route is unaffected either way. Fire-and-forget through the actor:
    ;; the RE may still be coming up, and the catalog refresher above retries.
    (unless (member (string-downcase (env "PE_SOURCE_BOOTSTRAP" "auto"))
                    '("off" "0" "false" "no") :test #'string=)
      (actor-tell actor (lambda (st)
                          (handler-case (bootstrap-test-sources-from-machines st)
                            (error (e)
                              (format *error-output*
                                      "~&[perception] boot source intern deferred: ~a~%" e))))))
    ;; Boot the bridge after the actor is alive so the ingest closure can
    ;; tell-into it safely.  The bridge boot is fire-and-forget — if MQTT
    ;; isn't configured the PE still serves HTTP signals normally.
    (actor-tell actor (lambda (st) (maybe-boot-mqtt-bridge st actor)))
    ;; SSE broadcast at GET /api/events + MCP JSON-RPC at /mcp.
    ;; Both are registered as prefix dispatchers ahead of the main route table
    ;; so they intercept their paths before the catch-all handler claims them.
    (start-http-server port (perception-routes actor)
                       :name "perception-engine-lsp"
                       ;; The HealthKit bridge on a phone reaches these with
                       ;; server TLS and its bearer token, not a client
                       ;; certificate (RealityEngine_CI docs/TRANSPORT_SECURITY.md;
                       ;; localHealthkitBridge docs/INGEST_CONTRACT.md). Every
                       ;; other route, resync included, requires one.
                       :certificate-optional-routes
                       '("/api/integrations/healthkit/ingest"
                         "/api/integrations/healthkit/status"
                         "/api/integrations/healthkit/scope")
                       :extra-dispatchers
                       (append
                        (list (hunchentoot:create-prefix-dispatcher
                               "/api/events"
                               #'sse-events-handler)
                              (hunchentoot:create-prefix-dispatcher
                               "/ws"
                               #'ws-handler))
                        (make-mcp-dispatchers actor)))))

(defun start-perception-from-environment ()
  ;; The fold applies a cell's declared arbitration rule (ARBITER_CONTRACT.md
  ;; section 4.4b, CI#525), so the PE loads the same registry the RE does.
  (load-arbitration-registry (env "MACHINES_DIR" "../RealityEngine_Machines/machines"))
  (start-perception-service :port (env-int "PERCEPTION_ENGINE_PORT" 5600)
                            :reality-url (or (env "REALITY_ENGINE_URL" nil)
                                             (format nil "http://localhost:~a" (env-int "REALITY_ENGINE_PORT" 5601)))
                            :localai-url (env "LOCAL_AI_API_URL" "http://localhost:4000")
                            :localai-machine-dir (env "LOCAL_AI_MACHINES_DIR" "../localAIStack/data/machines")
                            :dimension (env-int "VECTOR_DIMENSION" 7680)))
