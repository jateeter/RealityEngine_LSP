(in-package #:reality-engine-lsp)

;;; The ACS Guardian vote on POST /api/engine/process (SURFACE_SPEC 1.7.0,
;;; RealityEngine_CI#1175): a body with `acsVote` is decided by the instance's
;;; per-call policy (a K7 decision table, A2A_FRAMEWORK_SPEC § 7.1) and answered
;;; with a CI#929 verdict signed by the instance's own key. A vote commits
;;; nothing: no step, no clock tick, no history record, no machine touched.
;;; RealityEngine_CI's config/acs-vote-golden.json holds the vectors every
;;; voter is held to.

(defparameter +acs-policy-version+ "re-a2a-policy-v0.1")
(defparameter +acs-forbidden-fields+ '("triggerConfig" "severity" "paging" "runbook" "sla" "slaSeconds"))
(defparameter +acs-ops+ '("eq" "ne" "in" "notIn" "prefix" "exists" "absent"))
(defparameter +acs-dispositions+ '("allow" "deny" "ask"))
(defparameter +acs-hooks+
  '("steps/sessionStart" "steps/agentTrigger" "steps/userMessage" "steps/turnStart"
    "steps/toolCallRequest" "steps/toolCallResult" "steps/agentResponse" "steps/memoryStore"
    "steps/turnEnd" "steps/sessionEnd"
    "protocols/MCP/initialize" "protocols/MCP/notifications/initialized" "protocols/MCP/ping"
    "protocols/MCP/tools/list" "protocols/MCP/resources/list" "protocols/MCP/prompts/list"
    "protocols/MCP/tools/call" "protocols/MCP/resources/read" "protocols/MCP/prompts/get"
    "protocols/MCP/notifications/resources/updated" "protocols/MCP/notifications/progress")
  "The hooks a per-call policy may name: A2A_FRAMEWORK_SPEC § 7's table.")

(defstruct acs-voter policy digest key instance-uuid)

(defun acs-present-p (object key)
  (and (hash-table-p object) (nth-value 1 (gethash key object))))

(defun acs-string (value)
  (and (stringp value) (plusp (length value)) value))

(defun acs-pred-errors (node path)
  (cond
    ((not (and (hash-table-p node) (plusp (hash-table-count node))))
     (list (format nil "~A: predicate must be a non-empty object" path)))
    ((or (acs-present-p node "all") (acs-present-p node "any"))
     (let* ((k (if (acs-present-p node "all") "all" "any"))
            (l (jget node k)))
       (if (vectorp l)
           (loop for ch across l for i from 0
                 append (acs-pred-errors ch (format nil "~A.~A[~D]" path k i)))
           (list (format nil "~A.~A: must be a list" path k)))))
    ((acs-present-p node "not")
     (acs-pred-errors (jget node "not") (format nil "~A.not" path)))
    (t
     (let ((field (acs-string (jget node "field")))
           (errors '()))
       (cond ((null field) (push (format nil "~A.field: missing string field" path) errors))
             ((member (subseq field 0 (or (position #\. field) (length field)))
                      +acs-forbidden-fields+ :test #'string=)
              (push (format nil "~A: forbidden policy field '~A'" path field) errors)))
       (unless (member (jget node "op") +acs-ops+ :test #'equal)
         (push (format nil "~A.op: invalid operator" path) errors))
       (nreverse errors)))))

(defun acs-policy-errors (doc)
  "Every reason DOC is refused at boot; NIL when it loads."
  (if (not (hash-table-p doc))
      (list "policy document must be a JSON object")
      (let ((errors '()))
        (unless (equal (jget doc "policyVersion") +acs-policy-version+)
          (push (format nil "policyVersion must equal '~A'" +acs-policy-version+) errors))
        (unless (member (jget (jget doc "default") "disposition") '("allow" "deny") :test #'equal)
          (push "default.disposition must be 'allow' or 'deny'" errors))
        (let ((rules (jget doc "rules")))
          (if (not (vectorp rules))
              (push "'rules' must be a list" errors)
              (loop for rule across rules for i from 0
                    do (if (not (hash-table-p rule))
                           (push (format nil "rules[~D]: rule must be an object" i) errors)
                           (progn
                             (unless (member (jget rule "hook") +acs-hooks+ :test #'equal)
                               (push (format nil "rules[~D].hook: unknown hook" i) errors))
                             (dolist (e (acs-pred-errors (jget rule "when") (format nil "rules[~D].when" i)))
                               (push e errors))
                             (unless (member (jget (jget rule "then") "disposition") +acs-dispositions+ :test #'equal)
                               (push (format nil "rules[~D].then.disposition must be one of allow, deny, ask" i)
                                     errors)))))))
        (nreverse errors))))

(defun acs-lookup (ctx dotted)
  "The value at DOTTED in CTX, and whether it is there."
  (let ((cur ctx) (start 0))
    (loop
      (let* ((dot (position #\. dotted :start start))
             (part (subseq dotted start dot)))
        (unless (acs-present-p cur part) (return (values nil nil)))
        (setf cur (gethash part cur))
        (if dot (setf start (1+ dot)) (return (values cur t)))))))

(defun acs-holds (pred ctx)
  (cond
    ((vectorp (jget pred "all")) (every (lambda (c) (acs-holds c ctx)) (jget pred "all")))
    ((vectorp (jget pred "any")) (some (lambda (c) (acs-holds c ctx)) (jget pred "any")))
    ((acs-present-p pred "not") (not (acs-holds (jget pred "not") ctx)))
    (t
     (let ((op (jget pred "op")))
       (multiple-value-bind (val found) (acs-lookup ctx (or (jget pred "field") ""))
         (cond
           ((equal op "exists") found)
           ((equal op "absent") (not found))
           ((not found) nil)
           (t
            (let ((target (jget pred "value")))
              (cond
                ((equal op "eq") (string= (jcs val) (jcs target)))
                ((equal op "ne") (string/= (jcs val) (jcs target)))
                ((member op '("in" "notIn") :test #'equal)
                 (and (vectorp target)
                      (eq (and (some (lambda (x) (string= (jcs x) (jcs val))) target) t)
                          (equal op "in"))))
                ((equal op "prefix")
                 (and (stringp val) (stringp target)
                      (<= (length target) (length val))
                      (string= target val :end2 (length target))))
                (t nil))))))))))

(defun make-acs-voter-from (policy key-hex instance-uuid)
  "A voter for POLICY, KEY-HEX and INSTANCE-UUID, or an error with why not."
  (let ((errors (acs-policy-errors policy)))
    (when errors
      (error "the ACS policy is refused: ~{~A~^; ~}" errors)))
  (unless (and (stringp key-hex) (= (length key-hex) 64)
               (every (lambda (c) (digit-char-p c 16)) key-hex))
    (error "the ACS key must be 32 bytes as 64 hex characters"))
  (unless (acs-string instance-uuid) (error "the instance has no UUID"))
  (make-acs-voter :policy policy :digest (sha256-jcs policy)
                  :key (hex-to-octets key-hex) :instance-uuid instance-uuid))

(defun acs-voter-from-env (instance-uuid)
  "The voter from RE_ACS_POLICY_PATH and INSTANCE_ACS_KEY_FILE, read once; the
   second value is why the instance cannot vote when the first is NIL."
  (handler-case
      (flet ((var (name) (string-trim '(#\Space #\Tab #\Newline #\Return) (or (uiop:getenv name) "")))
             (slurp (path what)
               (handler-case (uiop:read-file-string path)
                 (error (e) (error "~A: ~A" what e)))))
        (let ((path (var "RE_ACS_POLICY_PATH")) (key-file (var "INSTANCE_ACS_KEY_FILE")))
          (when (string= path "") (error "RE_ACS_POLICY_PATH is not set"))
          (when (string= key-file "") (error "INSTANCE_ACS_KEY_FILE is not set"))
          (let ((policy (handler-case (parse-json (slurp path "RE_ACS_POLICY_PATH"))
                          (error (e) (error "RE_ACS_POLICY_PATH: ~A" e)))))
            (values (make-acs-voter-from
                     policy
                     (string-trim '(#\Space #\Tab #\Newline #\Return) (slurp key-file "INSTANCE_ACS_KEY_FILE"))
                     instance-uuid)
                    nil))))
    (error (e) (values nil (princ-to-string e)))))

(defun acs-vote (voter acs-vote)
  "ACS-VOTE's signed acsVerdict, or (values nil status message) for a refusal."
  (unless (hash-table-p acs-vote)
    (return-from acs-vote (values nil 400 "acsVote must be an object")))
  (let ((vote-id (acs-string (jget acs-vote "voteId")))
        (hook (acs-string (jget acs-vote "hook"))))
    (unless (and vote-id hook)
      (return-from acs-vote (values nil 400 "acsVote.voteId and acsVote.hook must be non-empty strings")))
    (flet ((part (k) (let ((v (jget acs-vote k))) (if (hash-table-p v) v (obj)))))
      (let* ((ctx (obj "hook" hook "request" (part "request") "metadata" (part "metadata") "caller" (part "caller")))
             (policy (acs-voter-policy voter))
             (rule (find-if (lambda (r) (and (equal (jget r "hook") hook) (acs-holds (jget r "when") ctx)))
                            (jget policy "rules")))
             (rule-id (if rule (or (acs-string (jget rule "id")) "") ""))
             (then (if rule (jget rule "then") (jget policy "default")))
             (disposition (jget then "disposition"))
             (reason (let ((r (jget then "reason")))
                       (if (stringp r) r (if rule rule-id "default"))))
             (signed (obj "voteId" vote-id
                          "instanceUuid" (acs-voter-instance-uuid voter)
                          "corpusDigest" (acs-voter-digest voter)
                          "contextDigest" (sha256-jcs ctx)
                          "verdict" (if (equal disposition "allow") "allow" "deny")
                          "chainHash" (sha256-jcs (obj "voteId" vote-id "hook" hook
                                                       "disposition" disposition "ruleId" rule-id)))))
        (let ((signature (hmac-sha256-jcs (acs-voter-key voter) signed)))
          (setf (jget signed "signature") signature
                (jget signed "disposition") disposition
                (jget signed "ruleId") rule-id
                (jget signed "reason") reason)
          signed)))))
