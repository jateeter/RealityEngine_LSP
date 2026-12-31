(in-package #:reality-engine-lsp)

;;;; RealityEngine A2A Framework v0.1 (re-a2a-v0.1, A2A 1.0.1, OWASP ACS 0.1.5)
;;;; Mirrors RealityEngine_CPP src/a2a_framework.cpp and
;;;; RealityEngine_CI/conformance/a2a/harness/{jcs.py,policy_eval.py}.

(defparameter +re-a2a-version+ "re-a2a-v0.1")
(defparameter +a2a-version+ "1.0.1")
(defparameter +acs-version+ "0.1.5")
(defparameter +a2a-policy-version+ "re-a2a-policy-v0.1")
(defparameter +re-a2a-extension-uri+
  "https://github.com/jateeter/RealityEngine_CI/blob/re-a2a-v0.1/docs/A2A_FRAMEWORK_SPEC.md")
(defparameter +a2a-genesis-prev-hash+ (make-string 64 :initial-element #\0))

(defparameter +a2a-forbidden-policy-fields+
  '("triggerConfig" "severity" "paging" "runbook" "sla" "slaSeconds"))

(defparameter +a2a-valid-ops+
  '("eq" "ne" "in" "notIn" "prefix" "exists" "absent"))

(defparameter +a2a-immutable-modify-prefixes+
  '("values" "sourceMappingId" "region" "ttl" "ttlMs" "target" "extension"))

(defparameter +a2a-mutable-modify-prefixes+
  '("prompt" "metadata" "toolArgs"))

(defparameter +a2a-hook-allowed-dispositions+
  '(("steps/sessionStart" "allow" "deny")
    ("steps/agentTrigger" "allow" "deny" "ask" "defer")
    ("steps/userMessage" "allow" "deny" "modify" "ask")
    ("steps/turnStart" "allow" "deny" "ask" "defer")
    ("steps/toolCallRequest" "allow" "deny" "modify" "ask" "defer")
    ("steps/toolCallResult" "allow" "deny")
    ("steps/agentResponse" "allow" "deny")
    ("steps/memoryStore" "allow" "deny")
    ("steps/turnEnd" "allow")
    ("steps/sessionEnd" "allow")
    ("protocols/MCP/initialize" "allow" "deny" "ask")
    ("protocols/MCP/resources/list" "allow" "deny" "ask")
    ("protocols/MCP/resources/read" "allow" "deny" "ask")
    ("protocols/MCP/prompts/list" "allow" "deny" "ask")
    ("protocols/MCP/prompts/get" "allow" "deny" "ask")
    ("protocols/MCP/notifications/resources/updated" "allow" "deny" "ask")
    ("protocols/MCP/notifications/progress" "allow" "deny" "ask")))

;;; ── K8 Octets, SHA-256, RFC 2104 HMAC-SHA256, RFC 5869 HKDF-SHA256 ─────────

(defun octets-to-lower-hex (octets)
  (with-output-to-string (s)
    (loop for b across octets do (format s "~(~2,'0x~)" b))))

(defun hex-to-octets (hex)
  (let* ((cleaned (remove-if (lambda (c) (member c '(#\Space #\Tab #\Newline #\Return))) hex))
         (n (length cleaned)))
    (unless (evenp n) (error "Invalid hex string length"))
    (let ((out (make-array (/ n 2) :element-type '(unsigned-byte 8))))
      (loop for i from 0 below n by 2
            for j from 0
            do (setf (aref out j) (parse-integer cleaned :start i :end (+ i 2) :radix 16)))
      out)))

(defun sha256-octets (octets)
  "Compute 32-byte SHA-256 digest of OCTETS using OpenSSL EVP_Digest."
  (let* ((n (length octets))
         (out (make-array 32 :element-type '(unsigned-byte 8))))
    (cffi:with-foreign-objects ((data :unsigned-char (max 1 n))
                                (md :unsigned-char 64)
                                (len :unsigned-int))
      (dotimes (i n) (setf (cffi:mem-aref data :unsigned-char i) (aref octets i)))
      (let ((ok (cffi:foreign-funcall "EVP_Digest"
                                      :pointer data :size n :pointer md :pointer len
                                      :pointer (cffi:foreign-funcall "EVP_sha256" :pointer)
                                      :pointer (cffi:null-pointer) :int)))
        (unless (= ok 1) (error "EVP_Digest(SHA-256) failed"))
        (dotimes (i 32 out)
          (setf (aref out i) (cffi:mem-aref md :unsigned-char i)))))))

(defun sha256-utf8-octets (str)
  (sha256-octets (babel:string-to-octets str :encoding :utf-8)))

(defun sha256-jcs (value)
  (sha256-hex (jcs value)))

(defun random-octets (n)
  (let ((out (make-array n :element-type '(unsigned-byte 8))))
    (cffi:with-foreign-objects ((buf :unsigned-char (max 1 n)))
      (let ((ok (cffi:foreign-funcall "RAND_bytes" :pointer buf :int n :int)))
        (unless (= ok 1) (error "RAND_bytes failed"))
        (dotimes (i n out)
          (setf (aref out i) (cffi:mem-aref buf :unsigned-char i)))))))

(defun concat-octets (&rest chunks)
  (let* ((total (reduce #'+ chunks :key #'length))
         (out (make-array total :element-type '(unsigned-byte 8)))
         (pos 0))
    (dolist (c chunks out)
      (replace out c :start1 pos)
      (incf pos (length c)))))

(defun hmac-sha256-octets (key msg)
  "RFC 2104 HMAC-SHA256 over binary octet vectors KEY and MSG."
  (let* ((block-size 64)
         (k0 (if (> (length key) block-size) (sha256-octets key) key))
         (k-pad (make-array block-size :element-type '(unsigned-byte 8) :initial-element 0)))
    (replace k-pad k0)
    (let ((ipad (make-array block-size :element-type '(unsigned-byte 8)))
          (opad (make-array block-size :element-type '(unsigned-byte 8))))
      (dotimes (i block-size)
        (setf (aref ipad i) (logxor (aref k-pad i) #x36)
              (aref opad i) (logxor (aref k-pad i) #x5c)))
      (let ((inner (sha256-octets (concat-octets ipad msg))))
        (sha256-octets (concat-octets opad inner))))))

(defun hmac-sha256-jcs (key value)
  (octets-to-lower-hex
   (hmac-sha256-octets key (babel:string-to-octets (jcs value) :encoding :utf-8))))

(defun constant-time-hex-equal (a b)
  (let ((al (string-downcase (or a "")))
        (bl (string-downcase (or b ""))))
    (and (= (length al) (length bl))
         (let ((diff 0))
           (dotimes (i (length al) (zerop diff))
             (setf diff (logior diff (logxor (char-code (char al i))
                                             (char-code (char bl i))))))))))

(defun a2a-hkdf-sha256 (ikm info-octets &key (length 32) salt)
  "RFC 5869 HKDF-SHA256."
  (let* ((actual-salt (or salt (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0)))
         (prk (hmac-sha256-octets actual-salt ikm))
         (okm (make-array 0 :element-type '(unsigned-byte 8)))
         (prev (make-array 0 :element-type '(unsigned-byte 8)))
         (counter 1))
    (loop while (< (length okm) length)
          do (let* ((ctr (make-array 1 :element-type '(unsigned-byte 8) :initial-element counter))
                    (block (hmac-sha256-octets prk (concat-octets prev info-octets ctr))))
               (setf prev block
                     okm (concat-octets okm block)
                     counter (1+ counter))))
    (subseq okm 0 length)))

(defun a2a-derive-session-key (master-key session-id)
  (let ((info (babel:string-to-octets (format nil "~a:session:~a" +re-a2a-version+ session-id)
                                      :encoding :utf-8)))
    (a2a-hkdf-sha256 master-key info :length 32)))

(defun a2a-sign-instance-verdict (instance-key vote-payload)
  (let ((canonical (obj "voteId" (jget vote-payload "voteId" "")
                        "instanceUuid" (jget vote-payload "instanceUuid" "")
                        "corpusDigest" (jget vote-payload "corpusDigest" "")
                        "contextDigest" (jget vote-payload "contextDigest" "")
                        "verdict" (jget vote-payload "verdict" "")
                        "chainHash" (jget vote-payload "chainHash" ""))))
    (hmac-sha256-jcs instance-key canonical)))

(defun a2a-verify-instance-verdict (instance-key vote-payload sig-hex)
  (constant-time-hex-equal (a2a-sign-instance-verdict instance-key vote-payload) sig-hex))

(defun a2a-build-audit-chain (steps &key session-key)
  (let ((prev +a2a-genesis-prev-hash+)
        (out nil))
    (loop for step across steps
          for seq from 0
          do (let* ((req-hash (sha256-jcs (jget step "requestPayload" (obj))))
                    (entry-val (let ((e (jget step "entry" nil)))
                                 (if (jobject-p e) e (obj))))
                    (kline-ref (multiple-value-bind (v p) (gethash "klineRef" step)
                                 (if (and p v (not (eq v +json-null+))) v +json-null+)))
                    (rec (obj "seq" seq
                              "prevHash" prev
                              "requestHash" req-hash
                              "hook" (jget step "hook" "")
                              "disposition" (jget step "disposition" "")
                              "reason" (jstring step "reason" "")
                              "policyDigest" (jget step "policyDigest" "")
                              "klineRef" kline-ref
                              "clock" (jget step "clock" (obj))
                              "entry" entry-val))
                    (chain-hash (sha256-jcs rec))
                    (full (make-hash-table :test #'equal)))
               (maphash (lambda (k v) (setf (gethash k full) v)) rec)
               (setf (gethash "chainHash" full) chain-hash)
               (when session-key
                 (setf (gethash "signature" full) (hmac-sha256-jcs session-key rec)))
               (push full out)
               (setf prev chain-hash)))
    (vectorize (nreverse out))))

(defun a2a-verify-audit-chain (entries &key session-key)
  (let ((errors nil)
        (expected-prev +a2a-genesis-prev-hash+))
    (loop for item across entries
          for idx from 0
          do (unless (eql (jnumber item "seq" -1) idx)
               (push (format nil "entry[~d]: seq mismatch" idx) errors))
             (unless (string= (jstring item "prevHash" "") expected-prev)
               (push (format nil "entry[~d]: prevHash mismatch" idx) errors))
             (let ((core (make-hash-table :test #'equal)))
               (dolist (k '("seq" "prevHash" "requestHash" "hook" "disposition"
                            "reason" "policyDigest" "klineRef" "clock" "entry"))
                 (multiple-value-bind (v present-p) (gethash k item)
                   (when present-p (setf (gethash k core) v))))
               (let ((computed (sha256-jcs core)))
                 (unless (string= (jstring item "chainHash" "") computed)
                   (push (format nil "entry[~d]: chainHash mismatch" idx) errors))
                 (when session-key
                   (let ((sig (jstring item "signature" ""))
                         (expected-sig (hmac-sha256-jcs session-key core)))
                     (unless (constant-time-hex-equal sig expected-sig)
                       (push (format nil "entry[~d]: invalid HMAC signature" idx) errors))))
                 (setf expected-prev computed))))
    (nreverse errors)))

;;; ── K7 Governance Policy Evaluator ──────────────────────────────────────────

(defun a2a-split-dotted (dotted)
  (let ((parts nil)
        (start 0)
        (n (length dotted)))
    (loop for pos = (position #\. dotted :start start)
          do (if pos
                 (progn
                   (push (subseq dotted start pos) parts)
                   (setf start (1+ pos)))
                 (progn
                   (push (subseq dotted start n) parts)
                   (return))))
    (nreverse parts)))

(defun a2a-root-segment (dotted)
  (first (a2a-split-dotted dotted)))

(defun a2a-deep-copy (value)
  (cond
    ((hash-table-p value)
     (let ((copy (make-hash-table :test #'equal)))
       (maphash (lambda (k v) (setf (gethash k copy) (a2a-deep-copy v))) value)
       copy))
    ((stringp value) (copy-seq value))
    ((vectorp value)
     (let ((copy (make-array (length value))))
       (dotimes (i (length value) copy)
         (setf (aref copy i) (a2a-deep-copy (aref value i))))))
    (t value)))

(defun a2a-validate-predicate (node path errors)
  (cond
    ((not (and (jobject-p node) (> (hash-table-count node) 0)))
     (push (format nil "~a: predicate must be a non-empty object" path) errors))
    ((nth-value 1 (gethash "all" node))
     (let ((children (jget node "all")))
       (if (not (vectorp children))
           (push (format nil "~a.all: must be a list" path) errors)
           (dotimes (i (length children))
             (setf errors (a2a-validate-predicate (aref children i)
                                                  (format nil "~a.all[~d]" path i)
                                                  errors))))))
    ((nth-value 1 (gethash "any" node))
     (let ((children (jget node "any")))
       (if (not (vectorp children))
           (push (format nil "~a.any: must be a list" path) errors)
           (dotimes (i (length children))
             (setf errors (a2a-validate-predicate (aref children i)
                                                  (format nil "~a.any[~d]" path i)
                                                  errors))))))
    ((nth-value 1 (gethash "not" node))
     (setf errors (a2a-validate-predicate (jget node "not")
                                          (format nil "~a.not" path)
                                          errors)))
    (t
     (let ((field (jstring node "field" ""))
           (op (jstring node "op" "")))
       (if (zerop (length field))
           (push (format nil "~a.field: missing string field" path) errors)
           (progn
             (when (member (a2a-root-segment field) +a2a-forbidden-policy-fields+ :test #'string=)
               (push (format nil "~a: forbidden policy field ~s" path field) errors))
             (unless (member op +a2a-valid-ops+ :test #'string=)
               (push (format nil "~a.op: invalid operator ~s" path op) errors)))))))
  errors)

(defun a2a-validate-policy (policy &key allow-runtime-modify-check)
  (let ((errors nil))
    (unless (jobject-p policy)
      (return-from a2a-validate-policy (list "policy document must be a JSON object")))
    (unless (string= (jstring policy "policyVersion" "") +a2a-policy-version+)
      (push (format nil "policyVersion must equal ~s" +a2a-policy-version+) errors))
    (let ((def (jget policy "default" nil)))
      (if (not (jobject-p def))
          (push "missing mandatory 'default' block" errors)
          (unless (member (jstring def "disposition" "") '("allow" "deny") :test #'string=)
            (push "default.disposition must be 'allow' or 'deny'" errors))))
    (let ((rules (jget policy "rules" nil)))
      (unless (vectorp rules)
        (push "'rules' must be a list" errors)
        (return-from a2a-validate-policy (nreverse errors)))
      (dotimes (idx (length rules))
        (let* ((prefix (format nil "rules[~d]" idx))
               (rule (aref rules idx)))
          (if (not (jobject-p rule))
              (push (format nil "~a: rule must be an object" prefix) errors)
              (let* ((hook (jstring rule "hook" ""))
                     (allowed (cdr (assoc hook +a2a-hook-allowed-dispositions+ :test #'string=)))
                     (then (jget rule "then" nil)))
                (unless allowed
                  (push (format nil "~a.hook: unknown hook ~s" prefix hook) errors))
                (setf errors (a2a-validate-predicate (jget rule "when" nil)
                                                     (format nil "~a.when" prefix)
                                                     errors))
                (if (not (jobject-p then))
                    (push (format nil "~a.then: must be an object" prefix) errors)
                    (let ((disp (jstring then "disposition" "")))
                      (when (and allowed (not (member disp allowed :test #'string=)))
                        (unless (and allow-runtime-modify-check (string= disp "modify"))
                          (push (format nil "~a.then.disposition: ~s not allowed on ~s" prefix disp hook)
                                errors)))
                      (when (and (string= disp "modify") (not allow-runtime-modify-check))
                        (let ((redacts (jget then "redact" nil)))
                          (when (vectorp redacts)
                            (loop for rp across redacts
                                  for root = (a2a-root-segment (if (stringp rp) rp ""))
                                  do (when (or (member root +a2a-immutable-modify-prefixes+ :test #'string=)
                                               (not (member root +a2a-mutable-modify-prefixes+ :test #'string=)))
                                       (push (format nil "~a.then.redact: path ~s violates modify invariance"
                                                     prefix rp)
                                             errors)))))))))))))
    (nreverse errors)))

(defun a2a-policy-digest (policy)
  (sha256-jcs policy))

(defun a2a-lookup-path (payload dotted)
  (let ((cur payload))
    (dolist (part (a2a-split-dotted dotted) (values t cur))
      (unless (jobject-p cur)
        (return-from a2a-lookup-path (values nil nil)))
      (multiple-value-bind (val present-p) (gethash part cur)
        (unless present-p
          (return-from a2a-lookup-path (values nil nil)))
        (setf cur val)))))

(defun a2a-eval-predicate (pred payload)
  (unless (jobject-p pred) (error "predicate must be object"))
  (cond
    ((nth-value 1 (gethash "all" pred))
     (loop for child across (jget pred "all")
           always (a2a-eval-predicate child payload)))
    ((nth-value 1 (gethash "any" pred))
     (loop for child across (jget pred "any")
           thereis (a2a-eval-predicate child payload)))
    ((nth-value 1 (gethash "not" pred))
     (not (a2a-eval-predicate (jget pred "not") payload)))
    (t
     (let ((field (jstring pred "field" ""))
           (op (jstring pred "op" "")))
       (when (member (a2a-root-segment field) +a2a-forbidden-policy-fields+ :test #'string=)
         (error "Forbidden field ~s" field))
       (multiple-value-bind (found val) (a2a-lookup-path payload field)
         (cond
           ((string= op "exists") found)
           ((string= op "absent") (not found))
           ((not found) nil)
           (t
            (let ((target (jget pred "value" nil)))
              (cond
                ((string= op "eq") (string= (jcs val) (jcs target)))
                ((string= op "ne") (not (string= (jcs val) (jcs target))))
                ((string= op "in")
                 (and (vectorp target)
                      (let ((cv (jcs val)))
                        (loop for item across target thereis (string= (jcs item) cv)))))
                ((string= op "notIn")
                 (and (vectorp target)
                      (let ((cv (jcs val)))
                        (loop for item across target never (string= (jcs item) cv)))))
                ((string= op "prefix")
                 (and (stringp val) (stringp target)
                      (>= (length val) (length target))
                      (string= target (subseq val 0 (length target)))))
                (t (error "Unsupported operator ~s" op)))))))))))

(defun a2a-redact-path (payload dotted)
  (let* ((parts (a2a-split-dotted dotted))
         (cur payload))
    (loop for (part . rest) on parts
          do (cond
               ((null rest)
                (when (and (jobject-p cur) (nth-value 1 (gethash part cur)))
                  (setf (gethash part cur) "[REDACTED]")))
               (t
                (unless (jobject-p cur) (return))
                (multiple-value-bind (next ok) (gethash part cur)
                  (unless ok (return))
                  (setf cur next)))))))

(defun a2a-make-deny-record (hook reason digest request-id session-id clock)
  (obj "hook" hook
       "disposition" "deny"
       "reason" reason
       "policyDigest" digest
       "requestId" request-id
       "sessionId" session-id
       "clock" clock))

(defun a2a-make-replay-cache ()
  (cons (make-hash-table :test #'equal)
        (make-hash-table :test #'equal)))

(defun a2a-evaluate-policy (policy hook payload &key clock replay-cache now-ms
                                                (skew-ms 30000) (defer-max-ms 86400000)
                                                simulate-error)
  (let* ((eff-clock (or clock (obj "instance" "test-instance" "lamport" 1 "step" 0)))
         (req-sub (let ((r (jget payload "request" nil))) (if (jobject-p r) r (obj))))
         (req-id (or (let ((s (jstring req-sub "requestId" ""))) (and (plusp (length s)) s))
                     (let ((s (jstring payload "requestId" ""))) (and (plusp (length s)) s))
                     "missing-request-id"))
         (sess-id (or (let ((s (jstring req-sub "sessionId" ""))) (and (plusp (length s)) s))
                      (let ((s (jstring payload "sessionId" ""))) (and (plusp (length s)) s))
                      "missing-session-id"))
         (eff-payload (a2a-deep-copy payload)))
    (when (null policy)
      (return-from a2a-evaluate-policy
        (values (a2a-make-deny-record hook "missing_policy_fail_closed" (make-string 64 :initial-element #\0)
                                      req-id sess-id eff-clock)
                eff-payload)))
    (let ((digest (a2a-policy-digest policy)))
      (when (and simulate-error (plusp (length simulate-error)))
        (return-from a2a-evaluate-policy
          (values (a2a-make-deny-record hook simulate-error digest req-id sess-id eff-clock)
                  eff-payload)))
      (when (a2a-validate-policy policy :allow-runtime-modify-check t)
        (return-from a2a-evaluate-policy
          (values (a2a-make-deny-record hook "invalid_policy_fail_closed" digest req-id sess-id eff-clock)
                  eff-payload)))
      (when replay-cache
        (let* ((src (if (> (hash-table-count req-sub) 0) req-sub payload))
               (nonce (jstring src "nonce" ""))
               (ts-ms (jnumber src "timestampMs" nil)))
          (when (and now-ms ts-ms (> (abs (- now-ms (truncate ts-ms))) skew-ms))
            (return-from a2a-evaluate-policy
              (values (a2a-make-deny-record hook "clock_skew" digest req-id sess-id eff-clock)
                      eff-payload)))
          (let ((seen-ids (car replay-cache))
                (seen-nonces (cdr replay-cache))
                (req-key (format nil "~a:~a" sess-id req-id))
                (nonce-key (format nil "~a:~a" sess-id nonce)))
            (when (or (gethash req-key seen-ids)
                      (and (plusp (length nonce)) (gethash nonce-key seen-nonces)))
              (return-from a2a-evaluate-policy
                (values (a2a-make-deny-record hook "replay_detected" digest req-id sess-id eff-clock)
                        eff-payload)))
            (setf (gethash req-key seen-ids) t)
            (when (plusp (length nonce))
              (setf (gethash nonce-key seen-nonces) t)))))
      (let ((matched-then nil))
        (handler-case
            (loop for rule across (jget policy "rules" #())
                  when (string= (jstring rule "hook" "") hook)
                  do (when (a2a-eval-predicate (jget rule "when" nil) eff-payload)
                       (setf matched-then (jget rule "then" nil))
                       (return)))
          (error ()
            (return-from a2a-evaluate-policy
              (values (a2a-make-deny-record hook "evaluation_error_fail_closed" digest
                                            req-id sess-id eff-clock)
                      eff-payload))))
        (let* ((dec-src (or matched-then (jget policy "default")))
               (disp (jstring dec-src "disposition" ""))
               (reason (jstring dec-src "reason" ""))
               (allowed (cdr (assoc hook +a2a-hook-allowed-dispositions+ :test #'string=))))
          (when (string= disp "modify")
            (unless (and allowed (member "modify" allowed :test #'string=))
              (return-from a2a-evaluate-policy
                (values (a2a-make-deny-record hook "modify_unsupported" digest
                                              req-id sess-id eff-clock)
                        eff-payload)))
            (let ((redacts (jget dec-src "redact" nil)))
              (when (vectorp redacts)
                (loop for rp across redacts
                      for path-str = (if (stringp rp) rp "")
                      for root = (a2a-root-segment path-str)
                      do (when (or (member root +a2a-immutable-modify-prefixes+ :test #'string=)
                                   (not (member root +a2a-mutable-modify-prefixes+ :test #'string=)))
                           (return-from a2a-evaluate-policy
                             (values (a2a-make-deny-record hook "modify_immutable_field_refused" digest
                                                           req-id sess-id eff-clock)
                                     eff-payload)))
                         (a2a-redact-path eff-payload path-str)))))
          (let ((rec (obj "hook" hook
                          "disposition" disp
                          "reason" reason
                          "policyDigest" digest
                          "requestId" req-id
                          "sessionId" sess-id
                          "clock" eff-clock)))
            (when (string= disp "defer")
              (let ((raw-defer (truncate (or (jnumber dec-src "deferMs" nil) defer-max-ms))))
                (setf (gethash "deferMs" rec) (min raw-defer defer-max-ms))))
            (values rec eff-payload)))))))

;;; ── In-Process K2 A2A Service ───────────────────────────────────────────────

(defstruct a2a-service
  (lock (bt:make-lock "a2a-service"))
  (instance-uuid "")
  (listen-port 5600)
  (enabled-p t)
  (directory-path "config/integrations.json")
  (directory-agent-count 0)
  (directory-agents (make-hash-table :test #'equal))
  (policy nil)
  (policy-error nil)
  (policy-digest nil)
  (master-key nil)
  (replay-cache (a2a-make-replay-cache))
  (session-chains (make-hash-table :test #'equal))
  (asks (make-hash-table :test #'equal))
  (ask-order nil)
  (tasks (make-hash-table :test #'equal))
  (task-order nil)
  (inbound-frames (make-hash-table :test #'equal))
  (inbound-frame-order nil)
  (sequence-counter 0)
  (dispatches-total 0)
  (decisions-allow 0)
  (decisions-deny 0)
  (decisions-ask 0)
  (mcp-calls-total 0)
  (commits-allowed 0)
  (commits-denied 0)
  (dispatches-delivered 0)
  (dispatches-parked 0)
  (dispatches-failed 0)
  (ingress-total 0)
  (ingress-committed 0))

(defun a2a-default-policy ()
  (obj "policyVersion" +a2a-policy-version+
       "default" (obj "disposition" "allow" "reason" "default-allow")
       "rules" (arr (obj "id" "ask-trigger-approval"
                         "hook" "steps/agentTrigger"
                         "when" (obj "field" "extension.dispatch.requiresApproval"
                                     "op" "eq"
                                     "value" t)
                         "then" (obj "disposition" "ask"
                                     "reason" "requires-distinct-approver"))
                    (obj "id" "ask-explicit-approval"
                         "hook" "steps/userMessage"
                         "when" (obj "field" "extension.dispatch.requiresApproval"
                                     "op" "eq"
                                     "value" t)
                         "then" (obj "disposition" "ask"
                                     "reason" "requires-distinct-approver"))
                    (obj "id" "ask-explicit-tool-approval"
                         "hook" "steps/toolCallRequest"
                         "when" (obj "field" "extension.dispatch.requiresApproval"
                                     "op" "eq"
                                     "value" t)
                         "then" (obj "disposition" "ask"
                                     "reason" "requires-distinct-approver")))))

(defun read-file-octets-or-string (path)
  (with-open-file (in path :direction :input :element-type '(unsigned-byte 8))
    (let ((buf (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (read-sequence buf in)
      buf)))

(defun a2a-load-directory (service &optional explicit-path)
  (let* ((dir-env (env "RE_A2A_DIRECTORY_PATH" nil))
         (int-env (env "INTEGRATIONS_CONFIG" nil))
         (path (or (and explicit-path (plusp (length explicit-path)) explicit-path)
                   (and dir-env (plusp (length dir-env)) dir-env)
                   (and int-env (plusp (length int-env)) int-env)
                   "config/integrations.json")))
    (bt:with-lock-held ((a2a-service-lock service))
      (setf (a2a-service-directory-path service) path
            (a2a-service-directory-agent-count service) 0)
      (clrhash (a2a-service-directory-agents service))
      (handler-case
          (when (probe-file path)
            (let* ((doc (parse-json (uiop:read-file-string path)))
                   (a2a-sec (and (jobject-p doc) (jget doc "a2a" nil)))
                   (a2a-agents-nested (and (jobject-p a2a-sec) (jget a2a-sec "agents" nil)))
                   (agents (and (jobject-p doc) (jget doc "a2aAgents" nil)))
                   (ints (and (jobject-p doc) (jget doc "integrations" nil)))
                   (tbl (a2a-service-directory-agents service)))
              (when (jobject-p a2a-agents-nested)
                (maphash (lambda (k v) (when (plusp (length k)) (setf (gethash k tbl) v)))
                         a2a-agents-nested))
              (cond
                ((jobject-p agents)
                 (maphash (lambda (k v) (when (plusp (length k)) (setf (gethash k tbl) v))) agents))
                ((vectorp agents)
                 (loop for item across agents
                       when (jobject-p item)
                       do (let ((id (or (let ((s (jstring item "id" ""))) (and (plusp (length s)) s))
                                        (jstring item "name" ""))))
                            (when (plusp (length id)) (setf (gethash id tbl) item))))))
              (when (vectorp ints)
                (loop for item across ints
                      when (and (jobject-p item) (string= (jstring item "kind" "") "a2a"))
                      do (let ((id (jstring item "id" "")))
                           (when (plusp (length id)) (setf (gethash id tbl) item)))))
              (setf (a2a-service-directory-agent-count service) (hash-table-count tbl))))
        (error ()
          (clrhash (a2a-service-directory-agents service))
          (setf (a2a-service-directory-agent-count service) 0))))))

(defun a2a-resolve-agent (service agent-id)
  (bt:with-lock-held ((a2a-service-lock service))
    (gethash agent-id (a2a-service-directory-agents service))))

(defun a2a-record-disposition-metric-locked (service disposition)
  (cond
    ((string= disposition "allow") (incf (a2a-service-decisions-allow service)))
    ((string= disposition "deny") (incf (a2a-service-decisions-deny service)))
    ((string= disposition "ask") (incf (a2a-service-decisions-ask service)))))

(defun a2a-validate-frame-profile (ext)
  (unless (jobject-p ext)
    (return-from a2a-validate-frame-profile "re-a2a-v0.1 extension must be a JSON object"))
  (let* ((profile (jget ext "profile" nil))
         (has-frame-profile nil))
    (when (and profile (not (eq profile +json-null+)))
      (unless (vectorp profile)
        (return-from a2a-validate-frame-profile "Invalid extension profile list"))
      (loop for p across profile
            do (cond
                 ((and (stringp p) (string= p "frame")) (setf has-frame-profile t))
                 ((and (stringp p) (string= p "dispatch")) nil)
                 (t (return-from a2a-validate-frame-profile "Invalid extension profile list")))))
    (let ((frame (jget ext "frame" nil)))
      (when (and has-frame-profile (not (jobject-p frame)))
        (return-from a2a-validate-frame-profile "Extension profile declares 'frame' without frame object"))
      (when (jobject-p frame)
        (when (or (jget frame "assetId" nil) (jget frame "continuation" nil) has-frame-profile)
          (when (zerop (length (jstring frame "assetId" "")))
            (return-from a2a-validate-frame-profile "frame.assetId is required"))
          (let ((cont (jget frame "continuation" nil)))
            (unless (jobject-p cont)
              (return-from a2a-validate-frame-profile "frame.continuation object is required"))
            (when (zerop (length (jstring cont "continuationId" "")))
              (return-from a2a-validate-frame-profile "frame.continuation.continuationId is required"))
            (let ((gen (jget cont "generation" :missing)))
              (cond
                ((not (eq gen :missing))
                 (unless (and (integerp gen) (>= gen 0))
                   (return-from a2a-validate-frame-profile "frame.continuation.generation must be a non-negative integer")))
                (has-frame-profile
                 (return-from a2a-validate-frame-profile "frame.continuation.generation must be a non-negative integer"))))
            (dolist (rk '("documents" "upstreamRefs"))
              (let ((refs (jget frame rk nil)))
                (when (and refs (not (eq refs +json-null+)))
                  (unless (vectorp refs)
                    (return-from a2a-validate-frame-profile (format nil "frame.~a must be a list" rk)))
                  (loop for ref across refs
                        do (unless (jobject-p ref)
                             (return-from a2a-validate-frame-profile (format nil "frame.~a entry must be an object" rk)))
                           (dolist (req-k '("uri" "revision" "sha256"))
                             (when (zerop (length (jstring ref req-k "")))
                               (return-from a2a-validate-frame-profile
                                 (format nil "frame.~a entry missing required ~a" rk req-k))))))))
            (let* ((res-by (let ((c (jget cont "resumableBy" nil)))
                             (if (vectorp c) c (jget frame "resumableBy" nil))))
                   (ext-disp (jget ext "dispatch" nil))
                   (principal (if (jobject-p ext-disp) (jstring ext-disp "principal" "") ""))
                   (action (jstring frame "action" "")))
              (when (plusp (length principal))
                (when (vectorp res-by)
                  (unless (loop for r across res-by thereis (and (stringp r) (string= r principal)))
                    (return-from a2a-validate-frame-profile "principal_not_resumable")))
                (when (and (member action '("approve" "record" "publish") :test #'string=)
                           (>= (length principal) 6)
                           (string= principal "agent:" :end1 6))
                  (return-from a2a-validate-frame-profile "principal_not_resumable"))))))))
    nil))

(defun make-a2a-service-from-env (instance-uuid &key (port 5600))
  (let ((svc (make-a2a-service :instance-uuid instance-uuid :listen-port port)))
    (let ((en (string-downcase (or (env "RE_A2A_ENABLED" "true") "true"))))
      (when (member en '("false" "0" "off" "no") :test #'string=)
        (setf (a2a-service-enabled-p svc) nil)))
    (let ((key-file (env "RE_A2A_SIGNING_KEY_FILE" nil)))
      (when (and key-file (plusp (length key-file)) (probe-file key-file))
        (handler-case
            (let* ((raw (read-file-octets-or-string key-file))
                   (text (string-trim '(#\Space #\Tab #\Newline #\Return)
                                      (ignore-errors (babel:octets-to-string raw :encoding :utf-8)))))
              (cond
                ((and text (= (length text) 64)
                      (every (lambda (c) (digit-char-p c 16)) text))
                 (setf (a2a-service-master-key svc) (hex-to-octets text)))
                ((plusp (length raw))
                 (setf (a2a-service-master-key svc) (sha256-octets raw)))))
          (error () nil))))
    (unless (a2a-service-master-key svc)
      (setf (a2a-service-master-key svc) (random-octets 32)))
    (let ((pol-path (env "RE_A2A_POLICY_PATH" nil)))
      (if (and pol-path (plusp (length pol-path)))
          (handler-case
              (let* ((parsed (parse-json (uiop:read-file-string pol-path)))
                     (errs (a2a-validate-policy parsed)))
                (if errs
                    (setf (a2a-service-policy svc) nil
                          (a2a-service-policy-error svc) (first errs)
                          (a2a-service-policy-digest svc) nil)
                    (setf (a2a-service-policy svc) parsed
                          (a2a-service-policy-error svc) nil
                          (a2a-service-policy-digest svc) (a2a-policy-digest parsed))))
            (error (e)
              (setf (a2a-service-policy svc) nil
                    (a2a-service-policy-error svc) (princ-to-string e)
                    (a2a-service-policy-digest svc) nil)))
          (let ((def (a2a-default-policy)))
            (setf (a2a-service-policy svc) def
                  (a2a-service-policy-error svc) nil
                  (a2a-service-policy-digest svc) (a2a-policy-digest def)))))
    (a2a-load-directory svc)
    svc))

(defun a2a-agent-card-json (service &optional base-url)
  (let ((url (if (and base-url (plusp (length base-url)))
                 base-url
                 (format nil "https://127.0.0.1:~d" (a2a-service-listen-port service)))))
    (obj "name" "RealityEngine Perception Engine (LSP)"
         "description" "Governed RealityEngine A2A v1.0.1 / OWASP ACS 0.1.5 perception endpoint"
         "url" url
         "version" +a2a-version+
         "protocolVersion" "1.0"
         "instanceUuid" (a2a-service-instance-uuid service)
         "capabilities" (obj "streaming" +json-false+
                             "pushNotifications" +json-false+
                             "extensions" (arr (obj "uri" +re-a2a-extension-uri+
                                                    "description" "RealityEngine re-a2a-v0.1 frame, governance, and audit extension"
                                                    "required" t)))
         "defaultInputModes" (arr "application/json")
         "defaultOutputModes" (arr "application/json")
         "skills" (arr (obj "id" "perception-dispatch"
                            "name" "Perception Dispatch & Ingress"
                            "description" "Governed A2A dispatch and completion ingress")))))

(defun a2a-status-json (service)
  (bt:with-lock-held ((a2a-service-lock service))
    (let ((agent-ids nil))
      (maphash (lambda (k v) (declare (ignore v)) (push k agent-ids))
               (a2a-service-directory-agents service))
      (setf agent-ids (sort agent-ids #'string<))
      (let ((agent-vec (vectorize agent-ids)))
        (let ((status (obj "participation" (if (a2a-service-enabled-p service) "active" "not-active")
             "enabled" (json-bool (a2a-service-enabled-p service))
             "reA2aVersion" +re-a2a-version+
             "a2aVersion" +a2a-version+
             "acsVersion" +acs-version+
             "policyDigest" (or (a2a-service-policy-digest service) +json-null+)
             "directory" (obj "path" (a2a-service-directory-path service)
                              "agentCount" (a2a-service-directory-agent-count service)
                              "agents" agent-vec)
             "openSessions" (hash-table-count (a2a-service-session-chains service))
             "telemetry" (obj "dispatchesTotal" (a2a-service-dispatches-total service)
                              "decisionsAllow" (a2a-service-decisions-allow service)
                              "decisionsDeny" (a2a-service-decisions-deny service)
                              "decisionsAsk" (a2a-service-decisions-ask service)
                              "mcpCallsTotal" (a2a-service-mcp-calls-total service)
                              "commitsAllowed" (a2a-service-commits-allowed service)
                              "commitsDenied" (a2a-service-commits-denied service)
                              "dispatchesDelivered" (a2a-service-dispatches-delivered service)
                              "dispatchesParked" (a2a-service-dispatches-parked service)
                              "dispatchesFailed" (a2a-service-dispatches-failed service)
                              "ingressTotal" (a2a-service-ingress-total service)
                              "ingressCommitted" (a2a-service-ingress-committed service))
             "agbom" (obj "reA2aVersion" +re-a2a-version+
                          "a2aVersion" +a2a-version+
                          "acsVersion" +acs-version+
                          "policyDigest" (or (a2a-service-policy-digest service) +json-null+)
                          "directoryAgents" agent-vec
                          "mcpWrapped" t
                          "boundaryTlsProfile" "re-transport-2026.11"
                          ;; The negotiated protocol, beside the profile id.
                          "tlsProfile" "TLSv1.3")
             "instanceUuid" (a2a-service-instance-uuid service))))
          ;; Present only when a configured policy failed to load, never
          ;; null (RealityEngine_CI#1226).
          (when (a2a-service-policy-error service)
            (setf (gethash "policyError" status) (a2a-service-policy-error service)))
          status)))))

(defun a2a-list-asks (service &optional status-filter)
  (bt:with-lock-held ((a2a-service-lock service))
    (let ((items nil))
      (dolist (id (reverse (a2a-service-ask-order service)))
        (let ((ask (gethash id (a2a-service-asks service))))
          (when (and ask
                     (or (null status-filter)
                         (string= status-filter "")
                         (string= (jstring ask "status" "") status-filter)))
            (push ask items))))
      (obj "asks" (vectorize (nreverse items))))))

(defun a2a-append-session-audit-locked (service session-id hook req-payload decision clock)
  (let* ((chains (a2a-service-session-chains service))
         (chain (gethash session-id chains))
         (seq (length chain))
         (prev-hash (if chain (jstring (first chain) "chainHash" +a2a-genesis-prev-hash+) +a2a-genesis-prev-hash+))
         (req-hash (sha256-jcs req-payload))
         (rec (obj "seq" seq
                   "prevHash" prev-hash
                   "requestHash" req-hash
                   "hook" hook
                   "disposition" (jget decision "disposition")
                   "reason" (jstring decision "reason" "")
                   "policyDigest" (jget decision "policyDigest")
                   "klineRef" +json-null+
                   "clock" clock
                   "entry" (obj "requestId" (jget decision "requestId"))))
         (chain-hash (sha256-jcs rec))
         (session-key (a2a-derive-session-key (a2a-service-master-key service) session-id))
         (full (a2a-deep-copy rec)))
    (setf (gethash "chainHash" full) chain-hash
          (gethash "signature" full) (hmac-sha256-jcs session-key rec))
    (push full (gethash session-id chains))
    full))

(defparameter *a2a-forbidden-extension-keys*
  '("token" "bearertoken" "bearer_token" "bearer-token"
    "accesstoken" "access_token" "access-token" "authorization"
    "aauthtoken" "aauth_token" "aauth-token"
    "aauthaccess" "aauth_access" "aauth-access"
    "signature-key" "signaturekey" "signature_key"
    "signature-input" "signatureinput" "signature_input"
    "privatekey" "private_key"))

(defun a2a-word-char-p (ch)
  (let ((c (char-code ch)))
    (or (<= 65 c 90) (<= 97 c 122) (<= 48 c 57) (= c 95))))

(defun a2a-b64u-char-p (ch)
  (or (a2a-word-char-p ch) (char= ch #\-)))

(defun a2a-contains-compact-jwt-p (s)
  (let ((n (length s)))
    (loop for i from 0 below (max 0 (- n 7)) do
      (when (and (char= (char s i) #\e)
                 (char= (char s (+ i 1)) #\y)
                 (char= (char s (+ i 2)) #\J)
                 (or (= i 0) (not (a2a-word-char-p (char s (1- i))))))
        (let* ((p (+ i 3))
               (p1-start p))
          (loop while (and (< p n) (a2a-b64u-char-p (char s p))) do (incf p))
          (when (and (> p p1-start) (< p n) (char= (char s p) #\.))
            (incf p)
            (let ((p2-start p))
              (loop while (and (< p n) (a2a-b64u-char-p (char s p))) do (incf p))
              (when (and (> p p2-start) (< p n) (char= (char s p) #\.))
                (incf p)
                (let ((p3-start p))
                  (loop while (and (< p n) (a2a-b64u-char-p (char s p))) do (incf p))
                  (when (and (> p p3-start)
                             (or (= p n) (not (a2a-b64u-char-p (char s p)))))
                    (return-from a2a-contains-compact-jwt-p t)))))))))
    nil))

(defun a2a-ascii-downcase (s)
  "Fold ASCII A-Z to a-z only; leave all non-ASCII codepoints untouched (CI#1270)."
  (let* ((n (length s))
         (out (make-string n)))
    (loop for i from 0 below n do
      (let* ((ch (char s i))
             (code (char-code ch)))
        (setf (char out i)
              (if (<= 65 code 90)
                  (code-char (+ code 32))
                  ch))))
    out))

(defun a2a-string-leaks-credential-p (s)
  (or (a2a-contains-compact-jwt-p s)
      (let ((low (a2a-ascii-downcase s)))
        (or (search "bearer " low)
            (search "sig=jwt;" low)))))

(defun a2a-contains-forbidden-token-key-p (node)
  (cond
    ((stringp node) (and (a2a-string-leaks-credential-p node) t))
    ((vectorp node) (loop for item across node thereis (a2a-contains-forbidden-token-key-p item)))
    ((jobject-p node)
     (multiple-value-bind (_k has-kty) (gethash "kty" node)
       (declare (ignore _k))
       (multiple-value-bind (_d has-d) (gethash "d" node)
         (declare (ignore _d))
         (when (and has-kty has-d)
           (return-from a2a-contains-forbidden-token-key-p t))))
     (maphash (lambda (k v)
                (let ((kl (a2a-ascii-downcase k)))
                  (when (or (member kl *a2a-forbidden-extension-keys* :test #'string=)
                            (a2a-contains-forbidden-token-key-p v))
                    (return-from a2a-contains-forbidden-token-key-p t))))
              node)
     nil)
    (t nil)))

(defun a2a-jsonrpc-error (id code message &optional data)
  (let ((err (obj "code" code "message" message)))
    (when (and data (not (eq data +json-null+)))
      (setf (gethash "data" err) data))
    (obj "jsonrpc" "2.0" "id" (if id id +json-null+) "error" err)))

(defun a2a-jsonrpc-ok (id result)
  (obj "jsonrpc" "2.0" "id" (if id id +json-null+) "result" result))

(defun a2a-resolve-ask (service ask-id body &key on-dispatch-status)
  (unless (jobject-p body)
    (return-from a2a-resolve-ask (cons 400 (obj "error" "ask resolution body must be a JSON object"))))
  (let ((decision (jstring body "decision" ""))
        (approver (jstring body "approver" ""))
        (res-reason (jstring body "reason" "")))
    (when (or (not (member decision '("approve" "deny") :test #'string=))
              (zerop (length approver)))
      (return-from a2a-resolve-ask
        (cons 400 (obj "error" "decision ('approve'|'deny') and non-empty approver are required"))))
    (let ((updated-ask nil)
          (dispatch-id nil))
      (bt:with-lock-held ((a2a-service-lock service))
        (let ((ask (gethash ask-id (a2a-service-asks service))))
          (unless ask
            (return-from a2a-resolve-ask (cons 404 (obj "error" "Ask not found"))))
          (unless (string= (jstring ask "status" "") "pending")
            (return-from a2a-resolve-ask (cons 409 (obj "error" "Ask already resolved"))))
          (let ((preparer (jstring ask "preparer" "")))
            (when (string= approver preparer)
              (return-from a2a-resolve-ask
                (cons 403 (obj "error" "approver must differ from preparer")))))
          (setf (gethash "status" ask) (if (string= decision "approve") "approved" "denied")
                (gethash "approver" ask) approver
                (gethash "resolvedAt" ask) (now-ms))
          (when (plusp (length res-reason))
            (setf (gethash "resolutionReason" ask) res-reason))
          (let* ((session-id (jstring ask "sessionId" ""))
                 (seq (incf (a2a-service-sequence-counter service)))
                 (clock (obj "instance" (a2a-service-instance-uuid service) "lamport" seq "step" seq))
                 (gov-rec (obj "hook" "steps/askResolution"
                               "disposition" (if (string= decision "approve") "allow" "deny")
                               "reason" (if (plusp (length res-reason)) res-reason decision)
                               "policyDigest" (or (a2a-service-policy-digest service)
                                                  (make-string 64 :initial-element #\0))
                               "requestId" ask-id
                               "sessionId" session-id
                               "clock" clock)))
            (setf dispatch-id (jstring ask "dispatchId" ""))
            (a2a-append-session-audit-locked service session-id "steps/askResolution" body gov-rec clock)
            (setf updated-ask (a2a-deep-copy ask)))))
      (when (and on-dispatch-status dispatch-id (plusp (length dispatch-id)))
        (funcall on-dispatch-status dispatch-id (if (string= decision "approve") "unparked" "failed")))
      (cons 200 (obj "success" t "ask" updated-ask)))))

(defun a2a-header-ci (headers target-lower)
  (cdr (assoc target-lower headers :test (lambda (a b) (string-equal a (string b))))))

(defun a2a-uuid-36-p (u)
  (and (stringp u)
       (= (length u) 36)
       (loop for i from 0 below 36
             for ch = (char u i)
             always (if (member i '(8 13 18 23))
                        (char= ch #\-)
                        (or (and (char>= ch #\0) (char<= ch #\9))
                            (and (char>= ch #\a) (char<= ch #\f))
                            (and (char>= ch #\A) (char<= ch #\F)))))))

(defun a2a-resolve-origin-attribution (service headers)
  "Resolve verified X-AAuth-Origin-Instance attribution from HEADERS.
Returns plist (:foreign-origin-p BOOL :origin-instance STR-OR-NIL :origin-uuid STR-OR-NIL :agent-sub STR-OR-NIL :error STR-OR-NIL)."
  (let* ((trim-chars '(#\Space #\Tab #\Return #\Newline))
         (verified (a2a-header-ci headers "x-aauth-verified"))
         (verified-ok (and (stringp verified)
                           (string= (string-downcase (string-trim trim-chars verified)) "true"))))
    (unless verified-ok
      (return-from a2a-resolve-origin-attribution
        (list :foreign-origin-p nil :origin-instance nil :origin-uuid nil :agent-sub nil :error nil)))
    (let* ((sub-raw (a2a-header-ci headers "x-aauth-agent-sub"))
           (agent-sub (and (stringp sub-raw)
                           (let ((s (string-trim trim-chars sub-raw)))
                             (and (plusp (length s)) s))))
           (origin-raw (a2a-header-ci headers "x-aauth-origin-instance"))
           (trimmed (and (stringp origin-raw) (string-trim trim-chars origin-raw))))
      (when (or (null trimmed) (zerop (length trimmed)))
        (return-from a2a-resolve-origin-attribution
          (list :foreign-origin-p nil :origin-instance nil :origin-uuid nil :agent-sub agent-sub :error nil)))
      (let* ((low (string-downcase trimmed))
             (prefix "urn:uuid:"))
        (unless (and (= (length low) (+ (length prefix) 36))
                     (string= prefix low :end2 (length prefix)))
          (return-from a2a-resolve-origin-attribution
            (list :foreign-origin-p nil :origin-instance nil :origin-uuid nil :agent-sub agent-sub :error "invalid_origin_instance")))
        (let ((uuid (subseq low (length prefix))))
          (unless (a2a-uuid-36-p uuid)
            (return-from a2a-resolve-origin-attribution
              (list :foreign-origin-p nil :origin-instance nil :origin-uuid nil :agent-sub agent-sub :error "invalid_origin_instance")))
          (let* ((own-raw (string-downcase (string-trim trim-chars (or (a2a-service-instance-uuid service) ""))))
                 (own-uuid (if (and (> (length own-raw) (length prefix))
                                    (string= prefix own-raw :end2 (length prefix)))
                               (subseq own-raw (length prefix))
                               own-raw)))
            (if (string= uuid own-uuid)
                (list :foreign-origin-p nil :origin-instance nil :origin-uuid nil :agent-sub agent-sub :error nil)
                (list :foreign-origin-p t
                      :origin-instance (concatenate 'string prefix uuid)
                      :origin-uuid uuid
                      :agent-sub agent-sub
                      :error nil))))))))

(defun a2a-inbound-frames-json (service)
  (bt:with-lock-held ((a2a-service-lock service))
    (let ((out (obj)))
      (maphash (lambda (k v)
                 (setf (gethash k out) (a2a-deep-copy v)))
               (a2a-service-inbound-frames service))
      out)))

(defun a2a-handle-rpc (service headers body &key on-dispatch-status on-commit-ingress on-attributed-commit)
  (unless (jobject-p body)
    (return-from a2a-handle-rpc (cons 400 (a2a-jsonrpc-error +json-null+ -32600 "Invalid JSON-RPC request object"))))
  (let ((rpc-id (multiple-value-bind (v present-p) (gethash "id" body)
                  (if present-p v +json-null+)))
        (method (jstring body "method" "")))
    (when (or (not (string= (jstring body "jsonrpc" "") "2.0"))
              (zerop (length method)))
      (return-from a2a-handle-rpc (cons 400 (a2a-jsonrpc-error rpc-id -32600 "Invalid Request: expected jsonrpc '2.0' and method"))))
    (let ((ver (a2a-header-ci headers "a2a-version")))
      (when (and ver (not (or (string= ver "1.0") (string= ver +a2a-version+))))
        (return-from a2a-handle-rpc (cons 400 (a2a-jsonrpc-error rpc-id -32602 "Unsupported A2A-Version header")))))
    (let ((exts (a2a-header-ci headers "a2a-extensions")))
      (unless (and exts (search +re-a2a-extension-uri+ exts))
        (return-from a2a-handle-rpc (cons 400 (a2a-jsonrpc-error rpc-id -32602 "Missing required re-a2a-v0.1 URI in A2A-Extensions")))))
    (let ((params (or (jget body "params" nil) (obj))))
      (cond
        ((or (string= method "tasks/get") (string= method "GetTask"))
         (let ((task-id (jstring params "id" "")))
           (bt:with-lock-held ((a2a-service-lock service))
             (let ((task (gethash task-id (a2a-service-tasks service))))
               (if task
                   (cons 200 (a2a-jsonrpc-ok rpc-id (obj "task" task)))
                   (cons 404 (a2a-jsonrpc-error rpc-id -32004 "Task not found")))))))
        ((or (string= method "tasks/cancel") (string= method "CancelTask"))
         (let ((task-id (jstring params "id" "")))
           (bt:with-lock-held ((a2a-service-lock service))
             (let ((task (gethash task-id (a2a-service-tasks service))))
               (if task
                   (progn
                     (setf (gethash "status" task) (obj "state" "TASK_STATE_CANCELED"))
                     (cons 200 (a2a-jsonrpc-ok rpc-id (obj "task" task))))
                   (cons 404 (a2a-jsonrpc-error rpc-id -32004 "Task not found")))))))
        ((not (or (string= method "message/send") (string= method "SendMessage")))
         (cons 404 (a2a-jsonrpc-error rpc-id -32601 (format nil "Method not found: ~a" method))))
        ((not (a2a-service-enabled-p service))
         (cons 503 (a2a-jsonrpc-error rpc-id -32002 "A2A participation is not-active")))
        (t
         (let ((msg (jget params "message" nil)))
           (unless (jobject-p msg)
             (return-from a2a-handle-rpc (cons 400 (a2a-jsonrpc-error rpc-id -32602 "params.message object is required"))))
           (let* ((meta (jget msg "metadata" nil))
                  (ext (and (jobject-p meta) (jget meta +re-a2a-extension-uri+ nil))))
             (unless (jobject-p ext)
               (return-from a2a-handle-rpc
                 (cons 400 (a2a-jsonrpc-error rpc-id -32602 "message.metadata must include re-a2a-v0.1 extension object"))))
             (when (a2a-contains-forbidden-token-key-p ext)
               (return-from a2a-handle-rpc
                 (cons 400 (a2a-jsonrpc-error rpc-id -32602 "token_in_extension_forbidden"))))
             (let ((frame-err (a2a-validate-frame-profile ext)))
               (when frame-err
                 (return-from a2a-handle-rpc
                   (cons 400 (a2a-jsonrpc-error rpc-id -32602 frame-err)))))
             (let* ((origin-attr (a2a-resolve-origin-attribution service headers))
                    (origin-err (getf origin-attr :error))
                    (foreign-origin-p (getf origin-attr :foreign-origin-p))
                    (origin-instance (getf origin-attr :origin-instance))
                    (agent-sub (getf origin-attr :agent-sub)))
               (when origin-err
                 (return-from a2a-handle-rpc
                   (cons 400 (a2a-jsonrpc-error rpc-id -32602 origin-err))))
             (let* ((ext-ctx (let ((c (jget ext "context" nil))) (if (jobject-p c) c (obj))))
                    (ext-disp (let ((d (jget ext "dispatch" nil))) (if (jobject-p d) d (obj))))
                    (session-id (or (let ((s (jstring msg "contextId" ""))) (and (plusp (length s)) s))
                                    (let ((s (jstring ext-ctx "contextId" ""))) (and (plusp (length s)) s))
                                    "default"))
                    (audit-session-id (if foreign-origin-p
                                          (format nil "foreign:~a:~a" origin-instance session-id)
                                          session-id))
                    (dispatch-id (jstring ext-disp "dispatchId" ""))
                    (msg-id (jstring msg "messageId" ""))
                    (raw-preparer (jstring ext-disp "preparer" ""))
                    (preparer (if foreign-origin-p
                                  (if (and (plusp (length raw-preparer))
                                           (not (string= raw-preparer (a2a-service-instance-uuid service))))
                                      raw-preparer
                                      origin-instance)
                                  (or (and (plusp (length raw-preparer)) raw-preparer)
                                      (let ((s (jstring ext-disp "instanceUuid" ""))) (and (plusp (length s)) s))
                                      (a2a-service-instance-uuid service))))
                    (hook (let ((s (jstring ext "hook" "")))
                            (if (plusp (length s)) s "steps/userMessage")))
                    (commit-values (let ((parts (jget msg "parts" nil))
                                         (found nil))
                                     (when (vectorp parts)
                                       (loop for part across parts
                                             for d = (and (jobject-p part) (jget part "data" nil))
                                             for vals = (and (jobject-p d) (jget d "values" nil))
                                             when (jobject-p vals)
                                             do (setf found vals) (return)))
                                     found))
                    (decision nil)
                    (audit-entry nil)
                    (commit-decision nil)
                    (committed-p nil)
                    (ask-id nil)
                    (task-id nil)
                    (task-copy nil)
                    (disposition nil))
               (bt:with-lock-held ((a2a-service-lock service))
                 (let* ((seq (incf (a2a-service-sequence-counter service)))
                        (eff-dispatch-id (if (plusp (length dispatch-id)) dispatch-id (format nil "dispatch-~d" seq)))
                        (req-id (if (plusp (length msg-id)) msg-id (format nil "req-~d" seq)))
                        (clock (obj "instance" (a2a-service-instance-uuid service) "lamport" seq "step" seq))
                        (caller-obj (let ((c (jget params "caller" nil)))
                                      (if (jobject-p c) (a2a-deep-copy c) (obj "service" "a2a-caller"))))
                        (eval-payload (progn
                                        (when foreign-origin-p
                                          (setf (gethash "originInstance" caller-obj) origin-instance
                                                (gethash "foreignOrigin" caller-obj) (json-bool t))
                                          (when agent-sub
                                            (setf (gethash "agentSub" caller-obj) agent-sub)))
                                        (obj "request" (obj "requestId" req-id
                                                            "sessionId" session-id
                                                            "nonce" (jstring msg "nonce" "")
                                                            "timestampMs" (or (jnumber msg "timestampMs" nil) (now-ms)))
                                             "caller" caller-obj
                                             "extension" ext
                                             "message" msg))))
                   (setf decision (a2a-evaluate-policy (a2a-service-policy service)
                                                       hook
                                                       eval-payload
                                                       :clock clock
                                                       :replay-cache (a2a-service-replay-cache service)
                                                       :now-ms (now-ms)))
                   (incf (a2a-service-ingress-total service))
                   (setf audit-entry (a2a-append-session-audit-locked service audit-session-id hook eval-payload decision clock))
                   (setf disposition (jstring decision "disposition" "deny"))
                   (a2a-record-disposition-metric-locked service disposition)
                   (when (and (string= disposition "allow") commit-values)
                     (let* ((c-seq (incf (a2a-service-sequence-counter service)))
                            (c-clock (obj "instance" (a2a-service-instance-uuid service) "lamport" c-seq "step" c-seq))
                            (c-payload (obj "request" (obj "requestId" (format nil "~a:commit" req-id)
                                                           "sessionId" session-id
                                                           "nonce" (jstring msg "nonce" "")
                                                           "timestampMs" (now-ms))
                                            "caller" caller-obj
                                            "extension" ext
                                            "values" commit-values)))
                       (setf commit-decision (a2a-evaluate-policy (a2a-service-policy service)
                                                                  "steps/memoryStore"
                                                                  c-payload
                                                                  :clock c-clock
                                                                  :replay-cache (a2a-service-replay-cache service)
                                                                  :now-ms (now-ms)))
                       (setf audit-entry (a2a-append-session-audit-locked service audit-session-id "steps/memoryStore"
                                                                          c-payload commit-decision c-clock))
                       (let ((c-disp (jstring commit-decision "disposition" "deny")))
                         (a2a-record-disposition-metric-locked service c-disp)
                         (if (string= c-disp "allow")
                             (progn (setf committed-p t)
                                    (incf (a2a-service-commits-allowed service))
                                    (incf (a2a-service-ingress-committed service)))
                             (incf (a2a-service-commits-denied service))))))
                   (when (string= disposition "ask")
                     (setf ask-id (format nil "ask-~d" seq))
                     (let ((ask-obj (obj "askId" ask-id
                                         "dispatchId" eff-dispatch-id
                                         "sessionId" session-id
                                         "hook" hook
                                         "reason" (jget decision "reason" "")
                                         "requestHash" (jget audit-entry "requestHash")
                                         "policyDigest" (jget decision "policyDigest")
                                         "preparer" preparer
                                         "status" "pending")))
                       (when foreign-origin-p
                         (setf (gethash "originInstance" ask-obj) origin-instance
                               (gethash "foreignOrigin" ask-obj) (json-bool t)))
                       (setf (gethash ask-id (a2a-service-asks service)) ask-obj))
                     (push ask-id (a2a-service-ask-order service))
                     (when (> (length (a2a-service-ask-order service)) 256)
                       (let ((old (car (last (a2a-service-ask-order service)))))
                         (setf (a2a-service-ask-order service) (butlast (a2a-service-ask-order service)))
                         (remhash old (a2a-service-asks service)))))
                   (setf task-id (format nil "task-~d" seq))
                   (let* ((state-str (cond ((string= disposition "ask") "TASK_STATE_INPUT_REQUIRED")
                                           ((string= disposition "deny") "TASK_STATE_FAILED")
                                           (t "TASK_STATE_COMPLETED")))
                          (task-obj (obj "id" task-id
                                         "contextId" session-id
                                         "status" (obj "state" state-str)
                                         "artifacts" (arr (obj "artifactId" (format nil "art-~d" seq)
                                                               "parts" (arr (obj "data" (obj "accepted" (json-bool (string= disposition "allow"))
                                                                                             "disposition" disposition
                                                                                             "committed" (json-bool committed-p))))
                                                               "metadata" (obj +re-a2a-extension-uri+ ext))))))
                     (when foreign-origin-p
                       (setf (gethash "originInstance" task-obj) origin-instance
                             (gethash "foreignOrigin" task-obj) (json-bool t)))
                     (setf (gethash task-id (a2a-service-tasks service)) task-obj)
                     (push task-id (a2a-service-task-order service))
                     (when (> (length (a2a-service-task-order service)) 256)
                       (let ((old (car (last (a2a-service-task-order service)))))
                         (setf (a2a-service-task-order service) (butlast (a2a-service-task-order service)))
                         (remhash old (a2a-service-tasks service))))
                     (setf task-copy (a2a-deep-copy task-obj)))
                   (when (and (not (string= disposition "deny"))
                              (jobject-p (jget ext "frame" nil)))
                     (let* ((frame-obj (jget ext "frame" nil))
                            (asset-id (jstring frame-obj "assetId" ""))
                            (cont (jget frame-obj "continuation" nil))
                            (cont-id (if (jobject-p cont) (jstring cont "continuationId" "") ""))
                            (frame-key (if foreign-origin-p
                                           (format nil "foreign:~a:~a:~a" origin-instance asset-id cont-id)
                                           (format nil "local:~a:~a" asset-id cont-id)))
                            (frame-rec (obj "ownerInstance" (if foreign-origin-p origin-instance (a2a-service-instance-uuid service))
                                            "foreignOrigin" (json-bool foreign-origin-p)
                                            "taskId" task-id
                                            "dispatchId" eff-dispatch-id
                                            "sessionId" session-id
                                            "frame" (a2a-deep-copy frame-obj))))
                       (when foreign-origin-p
                         (setf (gethash "originInstance" frame-rec) origin-instance))
                       (unless (gethash frame-key (a2a-service-inbound-frames service))
                         (push frame-key (a2a-service-inbound-frame-order service)))
                       (setf (gethash frame-key (a2a-service-inbound-frames service)) frame-rec)
                       (when (> (length (a2a-service-inbound-frame-order service)) 256)
                         (let ((old (car (last (a2a-service-inbound-frame-order service)))))
                           (setf (a2a-service-inbound-frame-order service) (butlast (a2a-service-inbound-frame-order service)))
                           (remhash old (a2a-service-inbound-frames service))))))))
               (cond
                 ((string= disposition "deny")
                  (cons 403 (a2a-jsonrpc-error rpc-id -32001 "Policy denied request"
                                               (obj "decision" decision "audit" audit-entry))))
                 ((string= disposition "ask")
                  (when (and on-dispatch-status (plusp (length dispatch-id)))
                    (funcall on-dispatch-status dispatch-id "parked"))
                  (let ((ask-res (obj "task" task-copy
                                      "askId" ask-id
                                      "decision" decision
                                      "audit" audit-entry)))
                    (when foreign-origin-p
                      (setf (gethash "originInstance" ask-res) origin-instance
                            (gethash "foreignOrigin" ask-res) (json-bool t)))
                    (cons 200 (a2a-jsonrpc-ok rpc-id ask-res))))
                 (t
                  (when (and committed-p commit-values)
                    (when on-commit-ingress
                      (funcall on-commit-ingress commit-values ext))
                    (when on-attributed-commit
                      (funcall on-attributed-commit commit-values ext origin-attr)))
                  (let ((res (obj "task" task-copy
                                  "decision" decision
                                  "audit" audit-entry
                                  "committed" (json-bool committed-p))))
                    (when commit-decision
                      (setf (gethash "commitDecision" res) commit-decision))
                    (when foreign-origin-p
                      (setf (gethash "originInstance" res) origin-instance
                            (gethash "foreignOrigin" res) (json-bool t)))
                    (cons 200 (a2a-jsonrpc-ok rpc-id res))))))))))))))

(defun a2a-dispatch-a2a (service request &key transport on-dispatch-status)
  "Every call counts once in dispatchesTotal and once in exactly one outcome,
by the status it returns, early refusals included (SURFACE_SPEC \"A2A
Framework Surface\", telemetry; RealityEngine_CI#1226)."
  (let* ((out (a2a-dispatch-a2a-uncounted service request
                                          :transport transport
                                          :on-dispatch-status on-dispatch-status))
         (st (if (jobject-p out) (jstring out "status" "") "")))
    (bt:with-lock-held ((a2a-service-lock service))
      (incf (a2a-service-dispatches-total service))
      (cond ((string= st "delivered") (incf (a2a-service-dispatches-delivered service)))
            ((or (string= st "parked") (string= st "pending"))
             (incf (a2a-service-dispatches-parked service)))
            (t (incf (a2a-service-dispatches-failed service)))))
    out))

(defparameter +a2a-egress-pre-send-hooks+
  '("steps/sessionStart" "steps/agentTrigger" "steps/userMessage" "steps/turnStart" "steps/toolCallRequest")
  "A2A 7.3's normative pre-send order (RealityEngine_CI#1229).")

(defun a2a-dispatch-a2a-uncounted (service request &key transport on-dispatch-status)
  (unless (jobject-p request)
    (return-from a2a-dispatch-a2a-uncounted (obj "status" "failed" "error" "dispatch request must be an object")))
  (let ((dispatch-id (jstring request "dispatchId" "")))
    (when (zerop (length dispatch-id))
      (return-from a2a-dispatch-a2a-uncounted (obj "status" "failed" "error" "dispatchId is required")))
    (let* ((attempt (truncate (or (jnumber request "attempt" nil) 1)))
           (agent-id (jstring request "agentId" ""))
           (target-url (let ((explicit (jstring request "targetUrl" "")))
                         (if (plusp (length explicit))
                             explicit
                             (let ((resolved (and (plusp (length agent-id)) (a2a-resolve-agent service agent-id))))
                               (if (jobject-p resolved) (jstring resolved "url" "") ""))))))
      (when (zerop (length target-url))
        (when on-dispatch-status (funcall on-dispatch-status dispatch-id "failed"))
        (return-from a2a-dispatch-a2a-uncounted
          (obj "dispatchId" dispatch-id "status" "failed" "error" "agent_directory_unresolved")))
      (let* ((uuid (a2a-service-instance-uuid service))
             (preparer (let ((p (jstring request "preparer" ""))) (if (plusp (length p)) p uuid)))
             (skill (let ((s (jstring request "skill" ""))) (if (plusp (length s)) s "respond")))
             (prompt (let ((p (jstring request "prompt" ""))) (if (plusp (length p)) p "Execute RealityEngine step")))
             (context-id (let ((c (jstring request "contextId" "")))
                           (if (plusp (length c)) c (format nil "re:~a:~a" uuid dispatch-id))))
             (message-id (format nil "re:~a:~a:~d" uuid dispatch-id attempt))
             (ext-raw (let ((e (jget request "extension" nil))) (if (jobject-p e) (a2a-deep-copy e) (obj))))
             (disp-obj (let ((d (jget ext-raw "dispatch" nil))) (if (jobject-p d) d (obj)))))
        (unless (jget ext-raw "profile" nil)
          (setf (gethash "profile" ext-raw) (arr "dispatch")))
        (setf (gethash "instanceUuid" disp-obj) uuid
              (gethash "dispatchId" disp-obj) dispatch-id
              (gethash "skill" disp-obj) skill
              (gethash "preparer" disp-obj) preparer)
        (multiple-value-bind (ra present-p) (gethash "requiresApproval" request)
          (when present-p (setf (gethash "requiresApproval" disp-obj) ra)))
        (setf (gethash "dispatch" ext-raw) disp-obj)
        (unless (jget ext-raw "context" nil)
          (setf (gethash "context" ext-raw) (obj "scope" "dispatch" "contextId" context-id)))
        (when (a2a-contains-forbidden-token-key-p ext-raw)
          (when on-dispatch-status (funcall on-dispatch-status dispatch-id "failed"))
          (return-from a2a-dispatch-a2a-uncounted
            (obj "dispatchId" dispatch-id "status" "failed" "error" "token_in_extension_forbidden")))
        ;; A2A 7.3 (RealityEngine_CI#1229): the five pre-send hooks in order,
        ;; each decided against the same payload with requestId <messageId>:<hook>.
        ;; allow goes on, modify carries its redaction forward, and deny, ask or
        ;; defer stops the dispatch at that hook; a hook not reached is not recorded.
        (let ((pre-decision nil)
              (open-entry nil)
              (ask-id nil)
              (disp "allow")
              (stop-hook nil)
              (payload (obj "request" (obj "sessionId" dispatch-id
                                           "nonce" ""
                                           "timestampMs" (now-ms))
                            "caller" (let ((c (jget request "caller" nil)))
                                       (if (jobject-p c) c (obj "service" "perception-engine")))
                            "target" (obj "agentId" agent-id "url" target-url)
                            "prompt" (obj "text" prompt)
                            "extension" ext-raw)))
          (bt:with-lock-held ((a2a-service-lock service))
            (dolist (hook +a2a-egress-pre-send-hooks+)
              (let* ((seq (incf (a2a-service-sequence-counter service)))
                     (clock (obj "instance" uuid "lamport" seq "step" seq))
                     (eval-payload (a2a-deep-copy payload)))
                (setf (gethash "requestId" (jget eval-payload "request"))
                      (format nil "~a:~a" message-id hook))
                (multiple-value-bind (dec effective)
                    (a2a-evaluate-policy (a2a-service-policy service) hook eval-payload
                                         :clock clock :now-ms (now-ms))
                  (setf pre-decision dec
                        disp (jstring dec "disposition" "deny"))
                  (a2a-record-disposition-metric-locked service disp)
                  (setf open-entry (a2a-append-session-audit-locked service dispatch-id hook
                                                                    eval-payload dec clock))
                  (cond
                    ((string= disp "modify")
                     (when (jobject-p effective) (setf payload effective)))
                    ((member disp '("deny" "ask" "defer") :test #'string=)
                     (setf stop-hook hook)
                     (when (string= disp "ask")
                       (setf ask-id (format nil "ask-~d" seq))
                       (setf (gethash ask-id (a2a-service-asks service))
                             (obj "askId" ask-id
                                  "dispatchId" dispatch-id
                                  "sessionId" dispatch-id
                                  "hook" hook
                                  "reason" (jget dec "reason" "")
                                  "requestHash" (jget open-entry "requestHash")
                                  "policyDigest" (jget dec "policyDigest")
                                  "preparer" preparer
                                  "status" "pending"))
                       (push ask-id (a2a-service-ask-order service)))
                     (return)))))))
          (let ((p (jget payload "prompt" nil)))
            (when (jobject-p p) (setf prompt (jstring p "text" prompt))))
          (cond
            ((string= disp "deny")
             (when on-dispatch-status (funcall on-dispatch-status dispatch-id "failed"))
             (obj "dispatchId" dispatch-id
                  "status" "failed"
                  "error" (format nil "acs:deny:~a:~a" stop-hook (jstring pre-decision "reason" ""))
                  "chainHash" (jget open-entry "chainHash")
                  "decision" pre-decision))
            ((string= disp "ask")
             (when on-dispatch-status (funcall on-dispatch-status dispatch-id "parked"))
             (obj "dispatchId" dispatch-id
                  "status" "parked"
                  "askId" ask-id
                  "chainHash" (jget open-entry "chainHash")
                  "decision" pre-decision))
            ((string= disp "defer")
             (when on-dispatch-status (funcall on-dispatch-status dispatch-id "parked"))
             (obj "dispatchId" dispatch-id
                  "status" "parked"
                  "chainHash" (jget open-entry "chainHash")
                  "decision" pre-decision))
            (t
             (let* ((rpc-req (obj "jsonrpc" "2.0"
                                  "id" message-id
                                  "method" "SendMessage"
                                  "params" (obj "message" (obj "messageId" message-id
                                                               "role" "ROLE_USER"
                                                               "contextId" context-id
                                                               "parts" (arr (obj "text" prompt))
                                                               "metadata" (obj +re-a2a-extension-uri+ ext-raw))
                                                "configuration" (obj))))
                    (req-headers (list (cons "A2A-Version" "1.0")
                                       (cons "A2A-Extensions" +re-a2a-extension-uri+)))
                    (rpc-resp nil)
                    (transport-err nil))
               (if transport
                   (setf rpc-resp (funcall transport target-url req-headers rpc-req))
                   (let ((re-tls (string-downcase (or (env "RE_TLS" "") ""))))
                     (when (member re-tls '("on" "true" "1") :test #'string=)
                       (unless (and (>= (length target-url) 8)
                                    (string-equal target-url "https://" :end1 8))
                         (when on-dispatch-status (funcall on-dispatch-status dispatch-id "failed"))
                         (return-from a2a-dispatch-a2a-uncounted
                           (obj "dispatchId" dispatch-id
                                "status" "failed"
                                "error" "tls_profile_violation: RE_TLS=on refuses plaintext target URL"
                                "chainHash" (jget open-entry "chainHash"))))
                       (unless (and (tls-lane-p) (tls-serving-p))
                         (when on-dispatch-status (funcall on-dispatch-status dispatch-id "failed"))
                         (return-from a2a-dispatch-a2a-uncounted
                           (obj "dispatchId" dispatch-id
                                "status" "failed"
                                "error" "tls_profile_violation: RE_TLS=on requires RE_TLS_CA, RE_TLS_CERT, and RE_TLS_KEY"
                                "chainHash" (jget open-entry "chainHash")))))
                     (let ((rpc-url (if (and (plusp (length target-url))
                                             (char= (char target-url (1- (length target-url))) #\/))
                                        (concatenate 'string target-url "a2a")
                                        (concatenate 'string target-url "/a2a"))))
                       (handler-case
                           (setf rpc-resp (http-request-json rpc-url :method :post :payload rpc-req :headers req-headers))
                         (error (e) (setf transport-err (princ-to-string e)))))))
               (when transport-err
                 (when on-dispatch-status (funcall on-dispatch-status dispatch-id "failed"))
                 (return-from a2a-dispatch-a2a-uncounted
                   (obj "dispatchId" dispatch-id
                        "status" "failed"
                        "error" (format nil "a2a:transport:~a" transport-err)
                        "chainHash" (jget open-entry "chainHash"))))
               (let* ((res-obj (and (jobject-p rpc-resp) (jget rpc-resp "result" nil)))
                      (task-obj (and (jobject-p res-obj) (jget res-obj "task" nil)))
                      (task-id (if (jobject-p task-obj) (jstring task-obj "id" "") ""))
                      (out-ctx (if (jobject-p task-obj)
                                   (let ((c (jstring task-obj "contextId" "")))
                                     (if (plusp (length c)) c context-id))
                                   context-id))
                      (st-obj (and (jobject-p task-obj) (jget task-obj "status" nil)))
                      (st-str (if (jobject-p st-obj) (jstring st-obj "state" "") ""))
                      (ledger-status "failed")
                      (err-msg ""))
                 (cond
                   ((not (jobject-p task-obj))
                    (let ((err-obj (and (jobject-p rpc-resp) (jget rpc-resp "error" nil))))
                      (setf ledger-status "failed"
                            err-msg (if (jobject-p err-obj)
                                        (format nil "a2a:rpc:~a" (jstring err-obj "message" "error"))
                                        "a2a:invalid-response"))))
                   ((or (string= st-str "TASK_STATE_COMPLETED") (string= st-str "completed"))
                    (setf ledger-status "delivered"))
                   ((or (string= st-str "TASK_STATE_INPUT_REQUIRED") (string= st-str "input-required"))
                    (setf ledger-status "parked"))
                   ((or (string= st-str "TASK_STATE_CANCELED") (string= st-str "canceled"))
                    (setf ledger-status "failed" err-msg "a2a:canceled"))
                   ((or (string= st-str "TASK_STATE_REJECTED") (string= st-str "rejected"))
                    (setf ledger-status "failed" err-msg "a2a:rejected"))
                   (t
                    (setf ledger-status "failed" err-msg (format nil "a2a:failed:~a" st-str))))
                 (let ((seal-entry nil))
                   (bt:with-lock-held ((a2a-service-lock service))
                     (let* ((r-seq (incf (a2a-service-sequence-counter service)))
                            (r-clock (obj "instance" uuid "lamport" r-seq "step" r-seq))
                            (r-payload (obj "request" (obj "requestId" (format nil "~a:result" message-id)
                                                           "sessionId" dispatch-id
                                                           "nonce" ""
                                                           "timestampMs" (now-ms))
                                            "ledgerStatus" ledger-status))
                            (r-dec (a2a-evaluate-policy (a2a-service-policy service)
                                                        "steps/toolCallResult" r-payload
                                                        :clock r-clock :now-ms (now-ms))))
                       (a2a-record-disposition-metric-locked service (jstring r-dec "disposition" "deny"))
                       (setf seal-entry (a2a-append-session-audit-locked service dispatch-id "steps/toolCallResult"
                                                                         r-payload r-dec r-clock))
                       (unless (string= (jstring r-dec "disposition" "deny") "allow")
                         (setf ledger-status "failed" err-msg "acs:deny:steps/toolCallResult"))))
                   (when on-dispatch-status (funcall on-dispatch-status dispatch-id ledger-status))
                   (let ((out (obj "dispatchId" dispatch-id
                                   "status" ledger-status
                                   "messageId" message-id
                                   "contextId" out-ctx
                                   "taskId" task-id
                                   "chainHash" (jget seal-entry "chainHash")
                                   "providerReceipt" (obj "externalRunId" task-id
                                                          "contextId" out-ctx
                                                          "agentUrl" target-url
                                                          "chainHash" (jget seal-entry "chainHash")))))
                     (when (plusp (length err-msg)) (setf (gethash "error" out) err-msg))
                     (when (jobject-p task-obj) (setf (gethash "task" out) task-obj))
                     out)))))))))))

(defun a2a-wrap-mcp-call (service session-id mcp-method &key params executor)
  (let* ((hook (if (string= mcp-method "tools/call")
                   "steps/toolCallRequest"
                   (concatenate 'string "protocols/MCP/" mcp-method)))
         (uuid (a2a-service-instance-uuid service))
         (p-obj (or params (obj)))
         (decision nil)
         (audit-entry nil)
         (disp nil))
    (bt:with-lock-held ((a2a-service-lock service))
      (incf (a2a-service-mcp-calls-total service))
      (let* ((seq (incf (a2a-service-sequence-counter service)))
             (clock (obj "instance" uuid "lamport" seq "step" seq))
             (payload (obj "request" (obj "requestId" (format nil "mcp-~d" seq)
                                          "sessionId" session-id
                                          "nonce" ""
                                          "timestampMs" (now-ms))
                           "method" mcp-method
                           "params" p-obj)))
        (setf decision (a2a-evaluate-policy (a2a-service-policy service) hook payload :clock clock :now-ms (now-ms))
              disp (jstring decision "disposition" "deny"))
        (a2a-record-disposition-metric-locked service disp)
        (setf audit-entry (a2a-append-session-audit-locked service session-id hook payload decision clock))))
    (if (not (string= disp "allow"))
        (obj "allowed" +json-false+ "hook" hook "decision" decision "audit" audit-entry)
        (let ((exec-res (if executor (funcall executor mcp-method p-obj) (obj "ok" t))))
          (when (string= mcp-method "tools/call")
            (bt:with-lock-held ((a2a-service-lock service))
              (let* ((r-seq (incf (a2a-service-sequence-counter service)))
                     (r-clock (obj "instance" uuid "lamport" r-seq "step" r-seq))
                     (r-payload (obj "request" (obj "requestId" (format nil "mcp-res-~d" r-seq)
                                                    "sessionId" session-id
                                                    "nonce" ""
                                                    "timestampMs" (now-ms))
                                     "method" mcp-method))
                     (r-dec (a2a-evaluate-policy (a2a-service-policy service)
                                                 "steps/toolCallResult" r-payload
                                                 :clock r-clock :now-ms (now-ms))))
                (setf audit-entry (a2a-append-session-audit-locked service session-id "steps/toolCallResult"
                                                                   r-payload r-dec r-clock)))))
          (obj "allowed" t "hook" hook "decision" decision "audit" audit-entry "result" exec-res)))))
