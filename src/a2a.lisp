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
    ("steps/sessionEnd" "allow")))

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
  (sequence-counter 0))

(defun a2a-default-policy ()
  (obj "policyVersion" +a2a-policy-version+
       "default" (obj "disposition" "allow" "reason" "default-allow")
       "rules" (arr (obj "id" "ask-explicit-approval"
                         "hook" "steps/userMessage"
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

(defun a2a-load-directory (service)
  (let* ((dir-env (env "RE_A2A_DIRECTORY_PATH" nil))
         (int-env (env "INTEGRATIONS_CONFIG" nil))
         (path (or (and dir-env (plusp (length dir-env)) dir-env)
                   (and int-env (plusp (length int-env)) int-env)
                   "config/integrations.json")))
    (setf (a2a-service-directory-path service) path
          (a2a-service-directory-agent-count service) 0)
    (handler-case
        (when (probe-file path)
          (let* ((doc (parse-json (uiop:read-file-string path)))
                 (agents (jget doc "a2aAgents" nil))
                 (ints (jget doc "integrations" nil)))
            (setf (a2a-service-directory-agent-count service)
                  (cond ((jobject-p agents) (hash-table-count agents))
                        ((vectorp agents) (length agents))
                        ((vectorp ints) (length ints))
                        (t 0)))))
      (error () (setf (a2a-service-directory-agent-count service) 0)))))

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
    (obj "participation" (if (a2a-service-enabled-p service) "active" "not-active")
         "enabled" (json-bool (a2a-service-enabled-p service))
         "reA2aVersion" +re-a2a-version+
         "a2aVersion" +a2a-version+
         "acsVersion" +acs-version+
         "policyDigest" (or (a2a-service-policy-digest service) +json-null+)
         "directory" (obj "path" (a2a-service-directory-path service)
                          "agentCount" (a2a-service-directory-agent-count service))
         "openSessions" (hash-table-count (a2a-service-session-chains service))
         "instanceUuid" (a2a-service-instance-uuid service))))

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

(defun a2a-contains-forbidden-token-key-p (node)
  (cond
    ((vectorp node) (loop for item across node thereis (a2a-contains-forbidden-token-key-p item)))
    ((jobject-p node)
     (maphash (lambda (k v)
                (let ((kl (string-downcase k)))
                  (when (or (member kl '("token" "bearertoken" "accesstoken" "authorization") :test #'string=)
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

(defun a2a-handle-rpc (service headers body &key on-dispatch-status)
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
        ((string= method "tasks/get")
         (let ((task-id (jstring params "id" "")))
           (bt:with-lock-held ((a2a-service-lock service))
             (let ((task (gethash task-id (a2a-service-tasks service))))
               (if task
                   (cons 200 (a2a-jsonrpc-ok rpc-id (obj "task" task)))
                   (cons 404 (a2a-jsonrpc-error rpc-id -32004 "Task not found")))))))
        ((string= method "tasks/cancel")
         (let ((task-id (jstring params "id" "")))
           (bt:with-lock-held ((a2a-service-lock service))
             (let ((task (gethash task-id (a2a-service-tasks service))))
               (if task
                   (progn
                     (setf (gethash "status" task) (obj "state" "TASK_STATE_CANCELED"))
                     (cons 200 (a2a-jsonrpc-ok rpc-id (obj "task" task))))
                   (cons 404 (a2a-jsonrpc-error rpc-id -32004 "Task not found")))))))
        ((not (string= method "message/send"))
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
             (let* ((ext-ctx (let ((c (jget ext "context" nil))) (if (jobject-p c) c (obj))))
                    (ext-disp (let ((d (jget ext "dispatch" nil))) (if (jobject-p d) d (obj))))
                    (session-id (or (let ((s (jstring msg "contextId" ""))) (and (plusp (length s)) s))
                                    (let ((s (jstring ext-ctx "contextId" ""))) (and (plusp (length s)) s))
                                    "default"))
                    (dispatch-id (jstring ext-disp "dispatchId" ""))
                    (msg-id (jstring msg "messageId" ""))
                    (preparer (or (let ((s (jstring ext-disp "preparer" ""))) (and (plusp (length s)) s))
                                  (let ((s (jstring ext-disp "instanceUuid" ""))) (and (plusp (length s)) s))
                                  (a2a-service-instance-uuid service)))
                    (hook (let ((s (jstring ext "hook" "")))
                            (if (plusp (length s)) s "steps/userMessage")))
                    (decision nil)
                    (audit-entry nil)
                    (ask-id nil)
                    (task-id nil)
                    (task-copy nil)
                    (disposition nil))
               (bt:with-lock-held ((a2a-service-lock service))
                 (let* ((seq (incf (a2a-service-sequence-counter service)))
                        (eff-dispatch-id (if (plusp (length dispatch-id)) dispatch-id (format nil "dispatch-~d" seq)))
                        (req-id (if (plusp (length msg-id)) msg-id (format nil "req-~d" seq)))
                        (clock (obj "instance" (a2a-service-instance-uuid service) "lamport" seq "step" seq))
                        (eval-payload (obj "request" (obj "requestId" req-id
                                                          "sessionId" session-id
                                                          "nonce" (jstring msg "nonce" "")
                                                          "timestampMs" (or (jnumber msg "timestampMs" nil) (now-ms)))
                                           "caller" (let ((c (jget params "caller" nil)))
                                                      (if (jobject-p c) c (obj "service" "a2a-caller")))
                                           "extension" ext
                                           "message" msg)))
                   (setf decision (a2a-evaluate-policy (a2a-service-policy service)
                                                       hook
                                                       eval-payload
                                                       :clock clock
                                                       :replay-cache (a2a-service-replay-cache service)
                                                       :now-ms (now-ms)))
                   (setf audit-entry (a2a-append-session-audit-locked service session-id hook eval-payload decision clock))
                   (setf disposition (jstring decision "disposition" "deny"))
                   (when (string= disposition "ask")
                     (setf ask-id (format nil "ask-~d" seq))
                     (setf (gethash ask-id (a2a-service-asks service))
                           (obj "askId" ask-id
                                "dispatchId" eff-dispatch-id
                                "sessionId" session-id
                                "hook" hook
                                "reason" (jget decision "reason" "")
                                "requestHash" (jget audit-entry "requestHash")
                                "policyDigest" (jget decision "policyDigest")
                                "preparer" preparer
                                "status" "pending"))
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
                                                                                             "disposition" disposition)))
                                                               "metadata" (obj +re-a2a-extension-uri+ ext))))))
                     (setf (gethash task-id (a2a-service-tasks service)) task-obj)
                     (push task-id (a2a-service-task-order service))
                     (when (> (length (a2a-service-task-order service)) 256)
                       (let ((old (car (last (a2a-service-task-order service)))))
                         (setf (a2a-service-task-order service) (butlast (a2a-service-task-order service)))
                         (remhash old (a2a-service-tasks service))))
                     (setf task-copy (a2a-deep-copy task-obj)))))
               (cond
                 ((string= disposition "deny")
                  (cons 403 (a2a-jsonrpc-error rpc-id -32001 "Policy denied request"
                                               (obj "decision" decision "audit" audit-entry))))
                 ((string= disposition "ask")
                  (when (and on-dispatch-status (plusp (length dispatch-id)))
                    (funcall on-dispatch-status dispatch-id "parked"))
                  (cons 200 (a2a-jsonrpc-ok rpc-id
                                            (obj "task" task-copy
                                                 "askId" ask-id
                                                 "decision" decision
                                                 "audit" audit-entry))))
                 (t
                  (cons 200 (a2a-jsonrpc-ok rpc-id
                                            (obj "task" task-copy
                                                 "decision" decision
                                                 "audit" audit-entry)))))))))))))
