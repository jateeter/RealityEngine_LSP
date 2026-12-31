(in-package #:reality-engine-lsp.tests)

;;;; Tests for A2A Framework v0.1 (re-a2a-v0.1, K2/K7/K8, CI#929 verdict signing).

(defun a2a-tests ()
  (format t "~&[a2a] JCS, HKDF/HMAC audit chain, CI#929 verdict, K7 policy, K2 routes~%")
  (a2a-default-policy-and-status-1226-tests)
  (a2a-egress-pre-send-sequence-1229-tests)
  (a2a-aauth-16-foreign-origin-attribution-285-tests)

  ;; V-C1/V-C2: JCS + SHA-256
  (let ((jcs-input (reality-engine-lsp::parse-json
                    "{\"z\":1.0,\"a\":\"café\",\"b\":-0.0,\"nested\":{\"k2\":[true,false,null],\"k1\":42}}")))
    (assert-equal
     "{\"a\":\"café\",\"b\":0,\"nested\":{\"k1\":42,\"k2\":[true,false,null]},\"z\":1}"
     (reality-engine-lsp::jcs jcs-input)
     "V-C1 JCS UTF-16 & ECMAScript numeric formatting")
    (assert-equal
     "3e6913e93d2d99c64a89dac3380ae67e749407faeabdb3d2baedde717fc19b4c"
     (reality-engine-lsp::sha256-jcs jcs-input)
     "V-C2 JCS SHA-256 matches frozen oracle"))

  ;; V-A1/V-A2/V-A4: HKDF-SHA256, audit chain, verdict signing
  (let* ((master-key (reality-engine-lsp::sha256-utf8-octets "re-a2a-v0.1-fixture-master"))
         (instance-key (reality-engine-lsp::sha256-utf8-octets "re-a2a-v0.1-fixture-instance"))
         (session-key (reality-engine-lsp::a2a-derive-session-key master-key "disp-42"))
         (steps (reality-engine-lsp::parse-json
                 "[{\"hook\":\"steps/sessionStart\",\"disposition\":\"allow\",\"reason\":\"session-open\",\"policyDigest\":\"cb61a963c6ded526ee784279f6f574760425049326c8a5331d8e4cada93861f3\",\"klineRef\":\"kline-ifrs-99\",\"clock\":{\"instance\":\"inst-cpp-1-0001\",\"lamport\":100,\"step\":1},\"requestPayload\":{\"sessionId\":\"disp-42\",\"step\":1},\"entry\":{\"event\":\"sessionStart\"}},{\"hook\":\"steps/sessionEnd\",\"disposition\":\"allow\",\"reason\":\"session-seal\",\"policyDigest\":\"cb61a963c6ded526ee784279f6f574760425049326c8a5331d8e4cada93861f3\",\"klineRef\":\"kline-ifrs-99\",\"clock\":{\"instance\":\"inst-cpp-1-0001\",\"lamport\":105,\"step\":2},\"requestPayload\":{\"sessionId\":\"disp-42\",\"step\":2},\"entry\":{\"event\":\"sessionEnd\"}}]"))
         (chain (reality-engine-lsp::a2a-build-audit-chain steps :session-key session-key)))
    (assert-equal 2 (length chain) "Audit chain length = 2")
    (assert-equal "a1b1d844757e959b534cb1efd97c1dd4544ad551bf91b17b31ca1608cc65513c"
                  (reality-engine-lsp::jstring (aref chain 0) "chainHash" "")
                  "V-A1 seq=0 chainHash")
    (assert-equal "ad12c69b15e410c3ad51921c61d91c9994fddd5c3884a68bdcc0170dddfc74b4"
                  (reality-engine-lsp::jstring (aref chain 0) "signature" "")
                  "V-A1 seq=0 HMAC signature")
    (assert-equal "b49bf9e3393a17b62849d78198f62d1aa1cb7c4e43fbdc6b7d6f48ab1a696c17"
                  (reality-engine-lsp::jstring (aref chain 1) "chainHash" "")
                  "V-A1 seq=1 chainHash")
    (assert-equal "ed40a9cfe63762a0181afd5e497d19cafaab542be4827383f806d7c2299247d4"
                  (reality-engine-lsp::jstring (aref chain 1) "signature" "")
                  "V-A1 seq=1 HMAC signature")
    (assert-true (null (reality-engine-lsp::a2a-verify-audit-chain chain :session-key session-key))
                 "verify-audit-chain accepts valid chain")

    (let ((tampered (reality-engine-lsp::a2a-deep-copy chain)))
      (setf (reality-engine-lsp::jget (aref tampered 0) "signature")
            (make-string 64 :initial-element #\f))
      (assert-true (not (null (reality-engine-lsp::a2a-verify-audit-chain tampered :session-key session-key)))
                   "V-A2 tampered audit signature rejected"))

    (let* ((vote (reality-engine-lsp::obj
                  "voteId" "vote-77"
                  "instanceUuid" "inst-cpp-1-0001"
                  "corpusDigest" (make-string 64 :initial-element #\c)
                  "contextDigest" (make-string 64 :initial-element #\d)
                  "verdict" "allow"
                  "chainHash" (reality-engine-lsp::jstring (aref chain 1) "chainHash" "")))
           (sig (reality-engine-lsp::a2a-sign-instance-verdict instance-key vote)))
      (assert-equal "2c6818d8dd9bb442fdcc2b9dd1a93ffece8209e4bdf8b89c6e6dd1476d531479"
                    sig
                    "V-A4 CI#929 verdict signature matches golden fixture")
      (assert-true (reality-engine-lsp::a2a-verify-instance-verdict instance-key vote sig)
                   "verify-instance-verdict accepts valid signature")
      (assert-true (not (reality-engine-lsp::a2a-verify-instance-verdict
                         instance-key vote (make-string 64 :initial-element #\0)))
                   "V-A2 bogus verdict signature rejected")))

  ;; V-G1..V-G5: Policy evaluation
  (let* ((clk (reality-engine-lsp::obj "instance" "inst-cpp-1-0001" "lamport" 200 "step" 3))
         (pol (reality-engine-lsp::parse-json
               "{\"policyVersion\":\"re-a2a-policy-v0.1\",\"default\":{\"disposition\":\"deny\",\"reason\":\"no-rule\"},\"rules\":[{\"id\":\"allow-reply-from-langstack\",\"hook\":\"steps/userMessage\",\"when\":{\"all\":[{\"field\":\"caller.service\",\"op\":\"eq\",\"value\":\"localLangChainStack\"},{\"field\":\"extension.dispatch.skill\",\"op\":\"in\",\"value\":[\"re.reply\"]}]},\"then\":{\"disposition\":\"allow\",\"reason\":\"langstack-reply\"}},{\"id\":\"ask-high-risk-trigger\",\"hook\":\"steps/agentTrigger\",\"when\":{\"field\":\"target.tier\",\"op\":\"eq\",\"value\":\"privileged\"},\"then\":{\"disposition\":\"ask\",\"reason\":\"requires-distinct-approver\"}},{\"id\":\"allow-commit\",\"hook\":\"steps/memoryStore\",\"when\":{\"field\":\"caller.service\",\"op\":\"eq\",\"value\":\"localLangChainStack\"},\"then\":{\"disposition\":\"allow\",\"reason\":\"commit-ok\"}}]}")))
    (assert-true (null (reality-engine-lsp::a2a-validate-policy pol))
                 "V-G2 policy validates cleanly")
    (assert-equal "cb61a963c6ded526ee784279f6f574760425049326c8a5331d8e4cada93861f3"
                  (reality-engine-lsp::a2a-policy-digest pol)
                  "V-G2 policyDigest matches frozen fixture")
    (multiple-value-bind (dec _)
        (reality-engine-lsp::a2a-evaluate-policy
         pol "steps/userMessage"
         (reality-engine-lsp::parse-json "{\"request\":{\"requestId\":\"req-1\",\"sessionId\":\"disp-42\"},\"caller\":{\"service\":\"localLangChainStack\"},\"extension\":{\"dispatch\":{\"skill\":\"re.reply\"}}}")
         :clock clk)
      (declare (ignore _))
      (assert-equal "allow" (reality-engine-lsp::jstring dec "disposition" "") "V-G2 case 1 allow")
      (assert-equal "langstack-reply" (reality-engine-lsp::jstring dec "reason" "") "V-G2 case 1 reason"))
    (multiple-value-bind (dec _)
        (reality-engine-lsp::a2a-evaluate-policy
         pol "steps/agentTrigger"
         (reality-engine-lsp::parse-json "{\"request\":{\"requestId\":\"req-2\",\"sessionId\":\"disp-42\"},\"target\":{\"tier\":\"privileged\"}}")
         :clock clk)
      (declare (ignore _))
      (assert-equal "ask" (reality-engine-lsp::jstring dec "disposition" "") "V-G2 case 2 ask"))
    (multiple-value-bind (dec _)
        (reality-engine-lsp::a2a-evaluate-policy
         pol "steps/userMessage"
         (reality-engine-lsp::parse-json "{\"request\":{\"requestId\":\"req-3\",\"sessionId\":\"disp-42\"},\"caller\":{\"service\":\"unknownExternal\"},\"extension\":{\"dispatch\":{\"skill\":\"re.reply\"}}}")
         :clock clk)
      (declare (ignore _))
      (assert-equal "deny" (reality-engine-lsp::jstring dec "disposition" "") "V-G2 case 3 default deny"))
    (multiple-value-bind (dec eff)
        (reality-engine-lsp::a2a-evaluate-policy
         pol "steps/memoryStore"
         (reality-engine-lsp::parse-json "{\"request\":{\"requestId\":\"req-4\",\"sessionId\":\"disp-42\"},\"caller\":{\"service\":\"localLangChainStack\"},\"sourceMappingId\":\"acp-openclaw-completion\",\"values\":{\"risk\":0.75}}")
         :clock clk)
      (assert-equal "allow" (reality-engine-lsp::jstring dec "disposition" "") "V-G2 case 4 commit allow")
      (assert-equal 0.75d0 (reality-engine-lsp::jnumber (reality-engine-lsp::jget eff "values") "risk" 0)
                    "V-G2 case 4 values intact"))
    ;; Fail closed
    (multiple-value-bind (dec _)
        (reality-engine-lsp::a2a-evaluate-policy nil "steps/userMessage" (reality-engine-lsp::obj))
      (declare (ignore _))
      (assert-equal "deny" (reality-engine-lsp::jstring dec "disposition" "") "V-G1 missing policy fails closed"))
    ;; Forbidden modify / slaSeconds / replay
    (let ((bad-mod (reality-engine-lsp::parse-json
                    "{\"policyVersion\":\"re-a2a-policy-v0.1\",\"default\":{\"disposition\":\"deny\",\"reason\":\"no-rule\"},\"rules\":[{\"id\":\"bad-modify-commit\",\"hook\":\"steps/memoryStore\",\"when\":{\"field\":\"caller.service\",\"op\":\"eq\",\"value\":\"localLangChainStack\"},\"then\":{\"disposition\":\"modify\",\"redact\":[\"prompt.text\"]}},{\"id\":\"bad-modify-immutable\",\"hook\":\"steps/userMessage\",\"when\":{\"field\":\"caller.service\",\"op\":\"eq\",\"value\":\"localLangChainStack\"},\"then\":{\"disposition\":\"modify\",\"redact\":[\"values.risk\"]}}]}")))
      (assert-true (not (null (reality-engine-lsp::a2a-validate-policy bad-mod))) "V-G3 invalidates immutable modify")
      (assert-equal "modify_unsupported"
                    (reality-engine-lsp::jstring
                     (reality-engine-lsp::a2a-evaluate-policy
                      bad-mod "steps/memoryStore"
                      (reality-engine-lsp::parse-json "{\"request\":{\"requestId\":\"m1\",\"sessionId\":\"s2\"},\"caller\":{\"service\":\"localLangChainStack\"}}"))
                     "reason" "")
                    "V-G3 modify_unsupported")
      (assert-equal "modify_immutable_field_refused"
                    (reality-engine-lsp::jstring
                     (reality-engine-lsp::a2a-evaluate-policy
                      bad-mod "steps/userMessage"
                      (reality-engine-lsp::parse-json "{\"request\":{\"requestId\":\"m2\",\"sessionId\":\"s2\"},\"caller\":{\"service\":\"localLangChainStack\"}}"))
                     "reason" "")
                    "V-G3 modify_immutable_field_refused"))
    (assert-true
     (not (null (reality-engine-lsp::a2a-validate-policy
                 (reality-engine-lsp::parse-json
                  "{\"policyVersion\":\"re-a2a-policy-v0.1\",\"default\":{\"disposition\":\"deny\"},\"rules\":[{\"id\":\"bad\",\"hook\":\"steps/agentTrigger\",\"when\":{\"field\":\"slaSeconds\",\"op\":\"eq\",\"value\":60},\"then\":{\"disposition\":\"allow\"}}]}"))))
     "V-G4 forbidden slaSeconds rejected")
    (let* ((rc (reality-engine-lsp::a2a-make-replay-cache))
           (rpol (reality-engine-lsp::parse-json
                  "{\"policyVersion\":\"re-a2a-policy-v0.1\",\"default\":{\"disposition\":\"deny\",\"reason\":\"no-rule\"},\"rules\":[{\"id\":\"ok\",\"hook\":\"steps/userMessage\",\"when\":{\"field\":\"caller.service\",\"op\":\"eq\",\"value\":\"localLangChainStack\"},\"then\":{\"disposition\":\"allow\",\"reason\":\"ok\"}}]}"))
           (p1 (reality-engine-lsp::parse-json "{\"request\":{\"requestId\":\"r1\",\"sessionId\":\"sr\",\"nonce\":\"n1\",\"timestampMs\":1765056000000},\"caller\":{\"service\":\"localLangChainStack\"}}"))
           (pskew (reality-engine-lsp::parse-json "{\"request\":{\"requestId\":\"r2\",\"sessionId\":\"sr\",\"nonce\":\"n2\",\"timestampMs\":1765055000000},\"caller\":{\"service\":\"localLangChainStack\"}}")))
      (assert-equal "allow"
                    (reality-engine-lsp::jstring
                     (reality-engine-lsp::a2a-evaluate-policy rpol "steps/userMessage" p1
                                                               :replay-cache rc :now-ms 1765056000000)
                     "disposition" "")
                    "V-G5 initial allowed")
      (assert-equal "replay_detected"
                    (reality-engine-lsp::jstring
                     (reality-engine-lsp::a2a-evaluate-policy rpol "steps/userMessage" p1
                                                               :replay-cache rc :now-ms 1765056000000)
                     "reason" "")
                    "V-G5 replay denied")
      (assert-equal "clock_skew"
                    (reality-engine-lsp::jstring
                     (reality-engine-lsp::a2a-evaluate-policy rpol "steps/userMessage" pskew
                                                               :replay-cache rc :now-ms 1765056000000)
                     "reason" "")
                    "V-G5 skew denied")))

  ;; K2 routes & parked/unparked dispatch flow
  (let* ((svc (reality-engine-lsp::make-a2a-service-from-env "inst-pe-lsp-test" :port 5600))
         (card (reality-engine-lsp::a2a-agent-card-json svc nil))
         (st (reality-engine-lsp::a2a-status-json svc))
         (hdrs (list (cons "A2A-Version" "1.0")
                     (cons "A2A-Extensions" reality-engine-lsp::+re-a2a-extension-uri+)))
         (events nil))
    (assert-equal "1.0.1" (reality-engine-lsp::jstring card "version" "") "Agent Card declares 1.0.1")
    (assert-equal "re-a2a-v0.1" (reality-engine-lsp::jstring st "reA2aVersion" "") "Status declares re-a2a-v0.1")
    (let* ((leak (reality-engine-lsp::obj
                  "jsonrpc" "2.0" "id" "rpc-leak" "method" "message/send"
                  "params" (reality-engine-lsp::obj
                            "message" (reality-engine-lsp::obj
                                       "messageId" "m-leak" "contextId" "s-leak"
                                       "metadata" (reality-engine-lsp::obj
                                                   reality-engine-lsp::+re-a2a-extension-uri+
                                                   (reality-engine-lsp::obj "bearerToken" "secret"))))))
           (r-leak (reality-engine-lsp::a2a-handle-rpc svc hdrs leak)))
      (assert-equal 400 (car r-leak) "Token leak rejected 400"))
    ;; Extended AAUTH-17 V-X2 credential leak checks
    (dolist (case-pair
             (list
              (cons "token key" (reality-engine-lsp::obj "frame" (reality-engine-lsp::obj "capabilityScope" (reality-engine-lsp::obj "token" "secret-bearer-leak"))))
              (cons "accessToken key" (reality-engine-lsp::obj "frame" (reality-engine-lsp::obj "accessToken" "opaque-access-leak")))
              (cons "signature-key" (reality-engine-lsp::obj "frame" (reality-engine-lsp::obj "signature-key" "sig=jwt; jwt=\"eyJhbGciOiJFZDI1NTE5In0.eyJzdWIiOiJhIn0.c2ln\"")))
              (cons "aauthAccess" (reality-engine-lsp::obj "frame" (reality-engine-lsp::obj "capabilityScope" (reality-engine-lsp::obj "aauthAccess" "eyJhbGciOiJFZDI1NTE5In0.eyJzdWIiOiJhIn0.c2ln"))))
              (cons "signature-input" (reality-engine-lsp::obj "dispatch" (reality-engine-lsp::obj "signature-input" "sig=(\"@method\")")))
              (cons "private_key" (reality-engine-lsp::obj "dispatch" (reality-engine-lsp::obj "private_key" "raw-key")))
              (cons "private JWK kty+d" (reality-engine-lsp::obj "dispatch" (reality-engine-lsp::obj "jwk" (reality-engine-lsp::obj "kty" "OKP" "crv" "Ed25519" "x" "pub" "d" "priv"))))
              (cons "Authorization header" (reality-engine-lsp::obj "headers" (reality-engine-lsp::obj "Authorization" "Bearer leaked-header")))
              (cons "compact JWT string" (reality-engine-lsp::obj "dispatch" (reality-engine-lsp::obj "note" "eyJhbGciOiJFZDI1NTE5In0.eyJzdWIiOiJhIn0.c2ln")))
              (cons "Bearer string" (reality-engine-lsp::obj "dispatch" (reality-engine-lsp::obj "note" "Bearer leaked-value")))
              (cons "sig=jwt; string" (reality-engine-lsp::obj "dispatch" (reality-engine-lsp::obj "note" "sig=jwt; jwt=\"abc\"")))
              (cons "ASCII uppercase TOKEN" (reality-engine-lsp::obj "dispatch" (reality-engine-lsp::obj "TOKEN" "secret")))
              (cons "ASCII uppercase SIG=JWT;" (reality-engine-lsp::obj "dispatch" (reality-engine-lsp::obj "note" "SIG=JWT; jwt=\"abc\"")))))
      (let* ((rpc (reality-engine-lsp::obj
                   "jsonrpc" "2.0" "id" "rpc-vx2" "method" "message/send"
                   "params" (reality-engine-lsp::obj
                             "message" (reality-engine-lsp::obj
                                        "messageId" "m-vx2" "contextId" "s-vx2"
                                        "metadata" (reality-engine-lsp::obj
                                                    reality-engine-lsp::+re-a2a-extension-uri+
                                                    (cdr case-pair))))))
             (res (reality-engine-lsp::a2a-handle-rpc svc hdrs rpc)))
        (assert-equal 400 (car res) (format nil "V-X2 rejected 400: ~A" (car case-pair)))))
    ;; CI#1270: ASCII-only case folding — non-ASCII Kelvin sign (U+212A) and
    ;; Turkish dotted-I (U+0130) must NOT fold into forbidden ASCII keys/snippets.
    (let* ((kelvin (code-char #x212A))
           (dotted-i (code-char #x0130))
           (non-ascii-cases
             (list
              (cons "Kelvin sign toKen"
                    (reality-engine-lsp::obj
                     "dispatch" (reality-engine-lsp::obj
                                 "dispatchId" "d-vx2-kelvin-tok"
                                 (format nil "to~Cen" kelvin) "not-a-credential")))
              (cons "Kelvin sign Kty+d"
                    (reality-engine-lsp::obj
                     "dispatch" (reality-engine-lsp::obj
                                 "dispatchId" "d-vx2-kelvin-jwk"
                                 "jwk" (reality-engine-lsp::obj
                                        (format nil "~Cty" kelvin) "OKP"
                                        "d" "not-a-jwk"))))
              (cons "Turkish dotted-I key and string"
                    (reality-engine-lsp::obj
                     "dispatch" (reality-engine-lsp::obj
                                 "dispatchId" "d-vx2-turkish-i"
                                 (format nil "author~Czation" dotted-i)
                                 (format nil "s~Cg=jwt; note" dotted-i)))))))
      (let ((idx 0))
        (dolist (case-pair non-ascii-cases)
          (incf idx)
          (assert-true
           (not (reality-engine-lsp::a2a-contains-forbidden-token-key-p (cdr case-pair)))
           (format nil "V-X2 ASCII-only folding allows ~A" (car case-pair)))
          (let* ((rpc (reality-engine-lsp::obj
                       "jsonrpc" "2.0" "id" (format nil "rpc-vx2-u-~D" idx) "method" "message/send"
                       "params" (reality-engine-lsp::obj
                                 "message" (reality-engine-lsp::obj
                                            "messageId" (format nil "m-vx2-u-~D" idx)
                                            "contextId" (format nil "s-vx2-u-~D" idx)
                                            "metadata" (reality-engine-lsp::obj
                                                        reality-engine-lsp::+re-a2a-extension-uri+
                                                        (cdr case-pair))))))
                 (res (reality-engine-lsp::a2a-handle-rpc svc hdrs rpc)))
            (assert-equal 200 (car res) (format nil "V-X2 ASCII-only folding returns 200 for ~A" (car case-pair)))))))
    (assert-true
     (not (reality-engine-lsp::a2a-contains-forbidden-token-key-p
           (reality-engine-lsp::obj
            "profile" #("dispatch" "frame")
            "dispatch" (reality-engine-lsp::obj "jwk" (reality-engine-lsp::obj "kty" "OKP" "crv" "Ed25519" "x" "example-public-x"))
            "frame" (reality-engine-lsp::obj "assetId" "asset-1" "capabilityScope" (reality-engine-lsp::obj "frameId" "asset-1" "scopes" #("pod:read"))))))
     "Clean extension with public JWK (no d) passes V-X2")
    (let* ((ask-rpc (reality-engine-lsp::obj
                     "jsonrpc" "2.0" "id" "rpc-ask" "method" "message/send"
                     "params" (reality-engine-lsp::obj
                               "message" (reality-engine-lsp::obj
                                          "messageId" "m-ask" "contextId" "s-ask"
                                          "metadata" (reality-engine-lsp::obj
                                                      reality-engine-lsp::+re-a2a-extension-uri+
                                                      (reality-engine-lsp::obj
                                                       "dispatch" (reality-engine-lsp::obj
                                                                   "dispatchId" "d-ask"
                                                                   "preparer" "prep-1"
                                                                   "requiresApproval" t)))))))
           (cb (lambda (d s) (push (cons d s) events)))
           (r-ask (reality-engine-lsp::a2a-handle-rpc svc hdrs ask-rpc :on-dispatch-status cb))
           (ask-id (reality-engine-lsp::jstring (reality-engine-lsp::jget (cdr r-ask) "result") "askId" "")))
      (assert-equal 200 (car r-ask) "Ask RPC returns 200")
      (assert-true (plusp (length ask-id)) "Ask RPC returns askId")
      (assert-equal "parked" (cdr (first events)) "Ask transitions dispatch status to parked")
      (assert-equal 403
                    (car (reality-engine-lsp::a2a-resolve-ask
                          svc ask-id (reality-engine-lsp::obj "decision" "approve" "approver" "prep-1")
                          :on-dispatch-status cb))
                    "Self-approval rejected 403")
      (let ((ok-res (reality-engine-lsp::a2a-resolve-ask
                     svc ask-id (reality-engine-lsp::obj "decision" "approve" "approver" "rev-2")
                     :on-dispatch-status cb)))
        (assert-equal 200 (car ok-res) "Distinct approver succeeds 200")
        (assert-equal "unparked" (cdr (first events)) "Approval transitions dispatch status to unparked"))
      (assert-equal 409
                    (car (reality-engine-lsp::a2a-resolve-ask
                          svc ask-id (reality-engine-lsp::obj "decision" "deny" "approver" "rev-2")))
                    "Duplicate ask resolution returns 409")))

  (let* ((tmp-dir (format nil "~a/lsp_a2a_k6.json" (uiop:temporary-directory)))
         (svc (reality-engine-lsp::make-a2a-service-from-env "inst-lsp-k4-0001" :port 5600)))
    (with-open-file (out tmp-dir :direction :output :if-exists :supersede)
      (write-string "{\"a2a\":{\"agents\":{\"localLangChainStack\":{\"url\":\"https://127.0.0.1:8090\",\"mtls\":true}}}}" out))
    (unwind-protect
        (progn
          (reality-engine-lsp::a2a-load-directory svc tmp-dir)
          (let ((resolved (reality-engine-lsp::a2a-resolve-agent svc "localLangChainStack")))
            (assert-true (and resolved (string= "https://127.0.0.1:8090" (reality-engine-lsp::jstring resolved "url" "")))
                         "K6 a2a-resolve-agent loads a2a.agents")
            (assert-true (null (reality-engine-lsp::a2a-resolve-agent svc "missing-agent"))
                         "K6 missing agent returns nil")))
      (when (probe-file tmp-dir) (delete-file tmp-dir)))

    (let* ((events nil)
           (seen-url nil)
           (seen-msg-id nil)
           (transport-ok (lambda (url headers rpc)
                           (declare (ignore headers))
                           (setf seen-url url
                                 seen-msg-id (reality-engine-lsp::jstring
                                              (reality-engine-lsp::jget
                                               (reality-engine-lsp::jget rpc "params") "message")
                                              "messageId" ""))
                           (reality-engine-lsp::obj
                            "jsonrpc" "2.0"
                            "id" (reality-engine-lsp::jget rpc "id")
                            "result" (reality-engine-lsp::obj
                                      "task" (reality-engine-lsp::obj
                                              "id" "remote-lsp-1"
                                              "status" (reality-engine-lsp::obj "state" "TASK_STATE_COMPLETED"))))))
           (d-res (reality-engine-lsp::a2a-dispatch-a2a
                   svc
                   (reality-engine-lsp::obj "dispatchId" "disp-k4-1" "agentId" "localLangChainStack" "skill" "ifrs-steward")
                   :transport transport-ok
                   :on-dispatch-status (lambda (d st) (push (cons d st) events)))))
      (assert-equal "delivered" (reality-engine-lsp::jstring d-res "status" "") "K4 dispatch maps COMPLETED -> delivered")
      (assert-equal "https://127.0.0.1:8090" seen-url "K4 uses resolved directory URL")
      (assert-equal "re:inst-lsp-k4-0001:disp-k4-1:1" seen-msg-id "K4 deterministic messageId")
      (assert-equal "delivered" (cdr (first events)) "K4 updates ledger delivered"))

    (let ((d-ask (reality-engine-lsp::a2a-dispatch-a2a
                  svc
                  (reality-engine-lsp::obj "dispatchId" "disp-k4-ask" "agentId" "localLangChainStack" "requiresApproval" t))))
      (assert-equal "parked" (reality-engine-lsp::jstring d-ask "status" "") "K4 K7 ask parks dispatch before send"))

    (unwind-protect
        (progn
          (sb-posix:setenv "RE_TLS" "on" 1)
          (let ((tls-fail (reality-engine-lsp::a2a-dispatch-a2a
                           svc (reality-engine-lsp::obj "dispatchId" "disp-tls-fail" "targetUrl" "http://a2a-negative.invalid:8090")))) ; insecure-transport: negative-test
            (assert-equal "failed" (reality-engine-lsp::jstring tls-fail "status" "") "K11 fails closed on plaintext URL")
            (assert-true (search "tls_profile_violation" (reality-engine-lsp::jstring tls-fail "error" ""))
                         "K11 reports tls_profile_violation")))
      (sb-posix:unsetenv "RE_TLS"))

    (let* ((headers `(("A2A-Version" . "1.0") ("A2A-Extensions" . ,reality-engine-lsp::+re-a2a-extension-uri+)))
           (bad-frame (reality-engine-lsp::obj
                       "jsonrpc" "2.0" "id" "k5-bad" "method" "SendMessage"
                       "params" (reality-engine-lsp::obj
                                 "message" (reality-engine-lsp::obj
                                            "messageId" "m-k5-bad"
                                            "metadata" (reality-engine-lsp::obj
                                                        reality-engine-lsp::+re-a2a-extension-uri+
                                                        (reality-engine-lsp::obj
                                                         "profile" (reality-engine-lsp::arr "frame")
                                                         "frame" (reality-engine-lsp::obj "assetId" "a1")))))))
           (bad-res (reality-engine-lsp::a2a-handle-rpc svc headers bad-frame))
           (commits 0)
           (good-commit (reality-engine-lsp::obj
                         "jsonrpc" "2.0" "id" "k5-good" "method" "SendMessage"
                         "params" (reality-engine-lsp::obj
                                   "message" (reality-engine-lsp::obj
                                              "messageId" "m-k5-good" "contextId" "sess-k5"
                                              "parts" (reality-engine-lsp::arr
                                                       (reality-engine-lsp::obj "data" (reality-engine-lsp::obj "values" (reality-engine-lsp::obj "risk" 0.25))))
                                              "metadata" (reality-engine-lsp::obj
                                                          reality-engine-lsp::+re-a2a-extension-uri+
                                                          (reality-engine-lsp::obj
                                                           "profile" (reality-engine-lsp::arr "dispatch" "frame")
                                                           "dispatch" (reality-engine-lsp::obj "dispatchId" "d-k5-good")
                                                           "frame" (reality-engine-lsp::obj
                                                                    "assetId" "asset-k5"
                                                                    "continuation" (reality-engine-lsp::obj "continuationId" "k1" "generation" 1))))))))
           (good-res (reality-engine-lsp::a2a-handle-rpc
                      svc headers good-commit
                      :on-commit-ingress (lambda (vals ext) (declare (ignore vals ext)) (incf commits)))))
      (assert-equal 400 (car bad-res) "K5 rejects incomplete frame profile")
      (assert-equal 200 (car good-res) "K5 accepts valid SendMessage commit")
      (assert-equal 1 commits "K5 commit gate invokes on-commit-ingress callback"))

    (let* ((mcp-res (reality-engine-lsp::a2a-wrap-mcp-call
                     svc "sess-mcp" "resources/read"
                     :params (reality-engine-lsp::obj "uri" "https://pod.test/a.ttl")
                     :executor (lambda (m p) (declare (ignore p)) (reality-engine-lsp::obj "method" m "ok" t))))
           (st (reality-engine-lsp::a2a-status-json svc))
           (tele (reality-engine-lsp::jget st "telemetry"))
           (agbom (reality-engine-lsp::jget st "agbom")))
      (assert-true (eq t (reality-engine-lsp::jget mcp-res "allowed")) "K10 MCP call allowed and audited")
      (assert-equal "protocols/MCP/resources/read" (reality-engine-lsp::jstring mcp-res "hook" "") "K10 uses protocols/MCP/* hook")
      (assert-true (>= (reality-engine-lsp::jnumber tele "dispatchesTotal" 0) 2) "K9 telemetry counts dispatches")
      (assert-true (>= (reality-engine-lsp::jnumber tele "mcpCallsTotal" 0) 1) "K9 telemetry counts MCP calls")
      (assert-true (eq t (reality-engine-lsp::jget agbom "mcpWrapped")) "K9 agbom declares mcpWrapped"))))

;;; RealityEngine_CI#1226 (owner ruling 2026-12-29): the default policy is
;;; A2A_FRAMEWORK_SPEC 7.2's document (golden vector V-G6), and a2a/status has
;;; exactly SURFACE_SPEC's key sets.
(defun a2a-default-policy-and-status-1226-tests ()
  (let ((def (reality-engine-lsp::a2a-default-policy))
        (clk (reality-engine-lsp::obj "instance" "inst-cpp-1-0001" "lamport" 300 "step" 1)))
    (assert-equal "f01637e5cc69704e65bab224499794708f55abb727ef1cdb955190055963d348"
                  (reality-engine-lsp::a2a-policy-digest def)
                  "#1226 default policy digest is A2A_FRAMEWORK_SPEC 7.2's")
    (dolist (hook '("steps/agentTrigger" "steps/userMessage" "steps/toolCallRequest" "steps/memoryStore"))
      (dolist (req '(t nil))
        (let ((payload (reality-engine-lsp::parse-json
                        (format nil "{\"request\":{\"requestId\":\"req-default\",\"sessionId\":\"disp-default\"},\"caller\":{\"service\":\"localLangChainStack\"},\"extension\":{\"dispatch\":{\"dispatchId\":\"disp-default\",\"requiresApproval\":~:[false~;true~]}}}" req))))
          (multiple-value-bind (dec _)
              (reality-engine-lsp::a2a-evaluate-policy def hook payload :clock clk)
            (declare (ignore _))
            (assert-equal (if (and req (string/= hook "steps/memoryStore")) "ask" "allow")
                          (reality-engine-lsp::jstring dec "disposition" "")
                          (format nil "#1226 default policy at ~a requiresApproval=~a" hook req)))))))
  (let* ((svc (reality-engine-lsp::make-a2a-service-from-env "inst-lsp-status-1226" :port 5600))
         (keys (lambda (o) (format nil "~{~a~^,~}" (reality-engine-lsp::object-keys-sorted o)))))
    (setf (reality-engine-lsp::a2a-service-policy-error svc) nil)
    (let ((st (reality-engine-lsp::a2a-status-json svc)))
      (assert-equal "a2aVersion,acsVersion,agbom,directory,enabled,instanceUuid,openSessions,participation,policyDigest,reA2aVersion,telemetry"
                    (funcall keys st) "#1226 status keys")
      (assert-equal "a2aVersion,acsVersion,boundaryTlsProfile,directoryAgents,mcpWrapped,policyDigest,reA2aVersion,tlsProfile"
                    (funcall keys (reality-engine-lsp::jget st "agbom")) "#1226 agbom keys")
      (assert-equal "commitsAllowed,commitsDenied,decisionsAllow,decisionsAsk,decisionsDeny,dispatchesDelivered,dispatchesFailed,dispatchesParked,dispatchesTotal,ingressCommitted,ingressTotal,mcpCallsTotal"
                    (funcall keys (reality-engine-lsp::jget st "telemetry")) "#1226 telemetry keys"))
    (setf (reality-engine-lsp::a2a-service-policy-error svc) "Cannot open RE_A2A_POLICY_PATH")
    (assert-true (stringp (reality-engine-lsp::jget (reality-engine-lsp::a2a-status-json svc) "policyError"))
                 "#1226 policyError present once a configured policy fails to load")
    (reality-engine-lsp::a2a-dispatch-a2a svc 42)
    (let ((tele (reality-engine-lsp::jget (reality-engine-lsp::a2a-status-json svc) "telemetry")))
      (assert-equal 1 (reality-engine-lsp::jnumber tele "dispatchesTotal" 0) "#1226 a refused dispatch is counted")
      (assert-equal 1 (reality-engine-lsp::jnumber tele "dispatchesFailed" 0) "#1226 ... as failed")))
  ;; integrations/status: the summary form C++, Rust and Go serve.
  (let* ((state (reality-engine-lsp::make-perception-state-from-config
                 :dimension 5000
                 :reality-url "https://localhost:3299"
                 :localai-url "https://localhost:8000"
                 :localai-machine-dir "../localAIStack/data/machines"))
         (st (reality-engine-lsp::integrations-status-json state))
         (keys (lambda (o) (format nil "~{~a~^,~}" (reality-engine-lsp::object-keys-sorted o))))
         (mappings (coerce (reality-engine-lsp::jget st "sourceMappings") 'list))
         (ids (mapcar (lambda (m) (reality-engine-lsp::jstring m "id" "")) mappings)))
    (assert-equal "acp,carekit,completionEndpoint,error,healthkit,integrationCount,integrations,loaded,ollama,openai,path,sourceMappingCount,sourceMappings"
                  (funcall keys st) "#1226 integrations/status keys")
    (assert-equal (length mappings) (reality-engine-lsp::jnumber st "sourceMappingCount" -1)
                  "#1226 sourceMappingCount counts the mappings")
    (assert-true mappings "#1226 the default config carries mappings")
    (assert-equal "id,region,sensorId,sensorIdTemplate,ttlMs" (funcall keys (first mappings))
                  "#1226 mapping summary keys")
    (assert-true (equal ids (sort (copy-list ids) #'string<)) "#1226 mappings ascending by id")
    (assert-equal "bridgeId,ingestEndpoint,registryKey,statusEndpoint,tokenConfigured"
                  (funcall keys (reality-engine-lsp::jget st "healthkit")) "#1226 healthkit summary keys")
    (assert-equal "baseUrl,completionSourceMappingId,dispatchEndpoint,model,statusEndpoint"
                  (funcall keys (reality-engine-lsp::jget st "ollama")) "#1226 ollama summary keys")))

;;; RealityEngine_CI#1229, A2A 7.3 (golden vector V-G7): the five pre-send hooks
;;; are decided in order; deny/ask/defer stop the dispatch at that hook and no
;;; later hook is decided; modify carries its redaction to later hooks.
(defun a2a-egress-pre-send-sequence-1229-tests ()
  (let* ((hooks reality-engine-lsp::+a2a-egress-pre-send-hooks+)
         (rule (lambda (disp hook &optional extra)
                 (let ((short (subseq hook 6)))
                   (format nil "{\"id\":\"~a-~a\",\"hook\":\"~a\",\"when\":{\"field\":\"extension.dispatch.skill\",\"op\":\"eq\",\"value\":\"~a@~a\"},\"then\":{\"disposition\":\"~a\",\"reason\":\"~a-at-~a\"~@[,~a~]}}"
                           disp short hook disp short disp disp short extra))))
         (rules (append (mapcar (lambda (h) (funcall rule "deny" h)) hooks)
                        (list (funcall rule "ask" "steps/agentTrigger")
                              (funcall rule "defer" "steps/turnStart" "\"deferMs\":5000")
                              (funcall rule "modify" "steps/userMessage" "\"redact\":[\"prompt.text\"]")
                              "{\"id\":\"deny-redacted-prompt\",\"hook\":\"steps/toolCallRequest\",\"when\":{\"field\":\"prompt.text\",\"op\":\"eq\",\"value\":\"[REDACTED]\"},\"then\":{\"disposition\":\"deny\",\"reason\":\"saw-redacted-prompt\"}}")))
         (policy (reality-engine-lsp::parse-json
                  (format nil "{\"policyVersion\":\"re-a2a-policy-v0.1\",\"default\":{\"disposition\":\"allow\",\"reason\":\"default-allow\"},\"rules\":[~{~a~^,~}]}" rules)))
         (svc (reality-engine-lsp::make-a2a-service-from-env "inst-lsp-1229" :port 5600))
         (n 0)
         (transport (lambda (url headers rpc)
                      (declare (ignore url headers))
                      (reality-engine-lsp::obj "jsonrpc" "2.0" "id" (reality-engine-lsp::jget rpc "id")
                                               "result" (reality-engine-lsp::obj "task" (reality-engine-lsp::obj "id" "t" "status" (reality-engine-lsp::obj "state" "TASK_STATE_COMPLETED"))))))
         (dispatch (lambda (skill)
                     (incf n)
                     (reality-engine-lsp::a2a-dispatch-a2a
                      svc (reality-engine-lsp::obj "dispatchId" (format nil "disp-1229-~d" n)
                                                   "targetUrl" "https://agent.localhost/a2a"
                                                   "agentId" "agent-1" "skill" skill)
                      :transport transport)))
         (allows (lambda () (reality-engine-lsp::a2a-service-decisions-allow svc))))
    (assert-equal "f9e51d27c0d3859f2049a94da3c1d4bdbbb7f0ea4aee2f96ba42e00f73146bb6"
                  (reality-engine-lsp::a2a-policy-digest policy) "#1229 V-G7 policy digest")
    (setf (reality-engine-lsp::a2a-service-policy svc) policy
          (reality-engine-lsp::a2a-service-policy-digest svc) (reality-engine-lsp::a2a-policy-digest policy))
    (let ((before (funcall allows)))
      (assert-equal "delivered" (reality-engine-lsp::jstring (funcall dispatch "respond") "status" "") "#1229 all-allow delivers")
      ;; 5 pre-send allows plus toolCallResult on delivery, as C++ (the post-send
      ;; split with Scala, Rust and Go is reported on RealityEngine_CI#1229).
      (assert-equal 6 (- (funcall allows) before) "#1229 all-allow decides the five pre-send hooks"))
    (loop for h in hooks for i from 0
          do (let* ((short (subseq h 6)) (before (funcall allows))
                    (out (funcall dispatch (format nil "deny@~a" short))))
               (assert-equal (format nil "acs:deny:~a:deny-at-~a" h short) (reality-engine-lsp::jstring out "error" "")
                             (format nil "#1229 deny at ~a" h))
               (assert-equal i (- (funcall allows) before) (format nil "#1229 allows before deny at ~a" h))))
    (let* ((before (funcall allows))
           (asked (funcall dispatch "ask@agentTrigger"))
           (ask (gethash (reality-engine-lsp::jstring asked "askId" "") (reality-engine-lsp::a2a-service-asks svc))))
      (assert-equal "parked" (reality-engine-lsp::jstring asked "status" "") "#1229 ask parks")
      (assert-equal "steps/agentTrigger" (and ask (reality-engine-lsp::jstring ask "hook" "")) "#1229 the ask names its hook")
      (assert-equal 1 (- (funcall allows) before) "#1229 ask at agentTrigger after one allow"))
    (let* ((before (funcall allows))
           (deferred (funcall dispatch "defer@turnStart")))
      (assert-equal "parked" (reality-engine-lsp::jstring deferred "status" "") "#1229 defer parks")
      (assert-equal "steps/turnStart" (reality-engine-lsp::jstring (reality-engine-lsp::jget deferred "decision") "hook" "") "#1229 defer at turnStart")
      (assert-equal 3 (- (funcall allows) before) "#1229 defer after three allows"))
    (assert-equal "acs:deny:steps/toolCallRequest:saw-redacted-prompt"
                  (reality-engine-lsp::jstring (funcall dispatch "modify@userMessage") "error" "")
                  "#1229 modify carries its redaction to toolCallRequest")))

(defun a2a-aauth-16-foreign-origin-attribution-285-tests ()
  (let* ((own-uuid "11111111-1111-4111-8111-111111111111")
         (foreign-uuid-a "22222222-2222-4222-8222-222222222222")
         (foreign-urn-a (concatenate 'string "urn:uuid:" foreign-uuid-a))
         (foreign-uuid-b "33333333-3333-4333-8333-333333333333")
         (foreign-urn-b (concatenate 'string "urn:uuid:" foreign-uuid-b))
         (preserved-inst "44444444-4444-4444-8444-444444444444")
         (svc (reality-engine-lsp::make-a2a-service-from-env own-uuid :port 5600))
         (pe (reality-engine-lsp::make-perception-engine-state 8)))
    (setf (reality-engine-lsp::a2a-service-policy svc) (reality-engine-lsp::a2a-default-policy)
          (reality-engine-lsp::a2a-service-policy-digest svc)
          (reality-engine-lsp::a2a-policy-digest (reality-engine-lsp::a2a-default-policy)))
    ;; Seed locally owned Source "asset-shared"
    (reality-engine-lsp::ensure-source-id
     pe
     (reality-engine-lsp::make-source
      :id "asset-shared" :kind "sensor" :name "local-asset-shared" :active-p t
      :region (reality-engine-lsp::make-region :offset 0 :length 1)
      :sensor-id "asset-shared" :last-value (list 0.9d0)
      :last-updated (reality-engine-lsp::now-ms) :ttl-ms 30000 :origin "localai"))
    (flet ((make-rpc (id asset-id cont-id gen frame-inst val &optional req-approval)
             (reality-engine-lsp::obj
              "jsonrpc" "2.0" "id" id "method" "SendMessage"
              "params" (reality-engine-lsp::obj
                        "message" (reality-engine-lsp::obj
                                   "messageId" (format nil "m-~a" id)
                                   "contextId" "sess-shared"
                                   "parts" (reality-engine-lsp::arr
                                            (reality-engine-lsp::obj "data" (reality-engine-lsp::obj "values" (reality-engine-lsp::obj "score" val))))
                                   "metadata" (reality-engine-lsp::obj
                                               reality-engine-lsp::+re-a2a-extension-uri+
                                               (reality-engine-lsp::obj
                                                "profile" (reality-engine-lsp::arr "dispatch" "frame")
                                                "dispatch" (reality-engine-lsp::obj
                                                            "dispatchId" (format nil "disp-~a" id)
                                                            "sensorId" asset-id
                                                            "requiresApproval" (reality-engine-lsp::json-bool req-approval))
                                                "frame" (reality-engine-lsp::obj
                                                         "assetId" asset-id
                                                         "instanceUuid" frame-inst
                                                         "continuation" (reality-engine-lsp::obj
                                                                         "continuationId" cont-id
                                                                         "generation" gen))))))))
           (commit-cb (vals ext origin-attr)
             (reality-engine-lsp::register-a2a-ingress-source
              pe vals ext
              :origin-instance (getf origin-attr :origin-instance)
              :foreign-origin-p (getf origin-attr :foreign-origin-p))))
      ;; 1. Own-instance ingress
      (let* ((local-hdrs `(("A2A-Version" . "1.0")
                           ("A2A-Extensions" . ,reality-engine-lsp::+re-a2a-extension-uri+)
                           ("X-AAuth-Verified" . "true")))
             (r1 (reality-engine-lsp::a2a-handle-rpc svc local-hdrs (make-rpc "local-1" "asset-local" "k-1" 1 own-uuid 0.75d0)
                                                     :on-attributed-commit #'commit-cb))
             (local-src (gethash "asset-local" (reality-engine-lsp::perception-engine-sources pe))))
        (assert-equal 200 (car r1) "#285 own-instance returns 200")
        (assert-true (null (reality-engine-lsp::jget (reality-engine-lsp::jget (cdr r1) "result") "foreignOrigin" nil))
                     "#285 own-instance omits foreignOrigin")
        (assert-true (and local-src (not (reality-engine-lsp::source-foreign-origin-p local-src))
                          (string= (reality-engine-lsp::source-origin local-src) "a2a"))
                     "#285 own-instance registers local Source")
        ;; Record local frame for asset-shared:k-1
        (let ((r-ls (reality-engine-lsp::a2a-handle-rpc svc local-hdrs (make-rpc "local-shared" "asset-shared" "k-1" 1 own-uuid 0.9d0))))
          (assert-equal 200 (car r-ls) "#285 local frame recorded")))

      ;; 2. Unverified X-AAuth-Origin-Instance ignored
      (let* ((unv-hdrs `(("A2A-Version" . "1.0")
                         ("A2A-Extensions" . ,reality-engine-lsp::+re-a2a-extension-uri+)
                         ("X-AAuth-Origin-Instance" . ,foreign-urn-a)))
             (r-unv (reality-engine-lsp::a2a-handle-rpc svc unv-hdrs (make-rpc "unv-1" "asset-unv" "k-unv" 1 own-uuid 0.5d0)
                                                        :on-attributed-commit #'commit-cb)))
        (assert-equal 200 (car r-unv) "#285 unverified returns 200")
        (assert-true (null (reality-engine-lsp::jget (reality-engine-lsp::jget (cdr r-unv) "result") "foreignOrigin" nil))
                     "#285 unverified X-AAuth-Origin-Instance ignored"))

      ;; 3. Verified self-URN treated as own-instance
      (let* ((self-hdrs `(("A2A-Version" . "1.0")
                          ("A2A-Extensions" . ,reality-engine-lsp::+re-a2a-extension-uri+)
                          ("X-AAuth-Verified" . "true")
                          ("X-AAuth-Origin-Instance" . ,(concatenate 'string "urn:uuid:" own-uuid))))
             (r-self (reality-engine-lsp::a2a-handle-rpc svc self-hdrs (make-rpc "self-1" "asset-self" "k-self" 1 own-uuid 0.4d0)
                                                         :on-attributed-commit #'commit-cb)))
        (assert-equal 200 (car r-self) "#285 self-URN returns 200")
        (assert-true (null (reality-engine-lsp::jget (reality-engine-lsp::jget (cdr r-self) "result") "foreignOrigin" nil))
                     "#285 verified self-URN treated as own-instance"))

      ;; 4. Verified malformed X-AAuth-Origin-Instance refused 400
      (let* ((bad-hdrs `(("A2A-Version" . "1.0")
                         ("A2A-Extensions" . ,reality-engine-lsp::+re-a2a-extension-uri+)
                         ("X-AAuth-Verified" . "true")
                         ("X-AAuth-Origin-Instance" . "not-a-valid-urn")))
             (r-bad (reality-engine-lsp::a2a-handle-rpc svc bad-hdrs (make-rpc "bad-1" "asset-bad" "k-bad" 1 own-uuid 0.1d0)
                                                        :on-attributed-commit #'commit-cb)))
        (assert-equal 400 (car r-bad) "#285 malformed verified origin refused 400")
        (assert-equal "invalid_origin_instance"
                      (reality-engine-lsp::jstring (reality-engine-lsp::jget (cdr r-bad) "error") "message" "")
                      "#285 malformed verified origin error message"))

      ;; 5. Verified cross-instance ingress colliding with local asset-shared & k-1
      (let* ((foreign-hdrs-a `(("A2A-Version" . "1.0")
                               ("A2A-Extensions" . ,reality-engine-lsp::+re-a2a-extension-uri+)
                               ("X-AAuth-Verified" . "true")
                               ("X-AAuth-Origin-Instance" . ,foreign-urn-a)
                               ("X-AAuth-Agent-Sub" . "aauth:peer@agents.realityengine.local")))
             (r-fa (reality-engine-lsp::a2a-handle-rpc svc foreign-hdrs-a (make-rpc "foreign-a" "asset-shared" "k-1" 9 preserved-inst 0.2d0)
                                                       :on-attributed-commit #'commit-cb))
             (f-res (reality-engine-lsp::jget (cdr r-fa) "result"))
             (f-task (reality-engine-lsp::jget f-res "task"))
             (art-ext (reality-engine-lsp::jget (reality-engine-lsp::jget (aref (reality-engine-lsp::jget f-task "artifacts") 0) "metadata")
                                                reality-engine-lsp::+re-a2a-extension-uri+))
             (art-frame (reality-engine-lsp::jget art-ext "frame"))
             (still-local (gethash "asset-shared" (reality-engine-lsp::perception-engine-sources pe)))
             (foreign-src-id (format nil "foreign:~a:asset-shared" foreign-uuid-a))
             (foreign-src-a (gethash foreign-src-id (reality-engine-lsp::perception-engine-sources pe)))
             (frames (reality-engine-lsp::a2a-inbound-frames-json svc))
             (local-rec (gethash "local:asset-shared:k-1" frames))
             (foreign-rec (gethash (format nil "foreign:~a:asset-shared:k-1" foreign-urn-a) frames)))
        (assert-equal 200 (car r-fa) "#285 verified foreign ingress returns 200")
        (assert-equal foreign-urn-a (reality-engine-lsp::jstring f-res "originInstance" "") "#285 result originInstance")
        (assert-equal foreign-urn-a (reality-engine-lsp::jstring f-task "originInstance" "") "#285 task originInstance")
        (assert-equal preserved-inst (reality-engine-lsp::jstring art-frame "instanceUuid" "") "#285 frame instanceUuid preserved unchanged")
        (assert-equal 9 (reality-engine-lsp::jnumber (reality-engine-lsp::jget art-frame "continuation") "generation" 0)
                      "#285 frame continuation generation preserved unchanged")
        (assert-true (and still-local (not (reality-engine-lsp::source-foreign-origin-p still-local))
                          (string= (reality-engine-lsp::source-origin still-local) "localai")
                          (= (first (reality-engine-lsp::source-last-value still-local)) 0.9d0))
                     "#285 local Source untouched by colliding foreign ingress")
        (assert-true (and foreign-src-a (reality-engine-lsp::source-foreign-origin-p foreign-src-a)
                          (string= (reality-engine-lsp::source-origin-instance foreign-src-a) foreign-urn-a)
                          (string= (reality-engine-lsp::source-origin foreign-src-a) (format nil "a2a.foreign.~a" foreign-uuid-a))
                          (= (first (reality-engine-lsp::source-last-value foreign-src-a)) 0.2d0))
                     "#285 foreign Source registered isolated and attributed")
        ;; Direct ownership conflict guard
        (let ((threw nil))
          (handler-case
              (reality-engine-lsp::ensure-source-id
               pe
               (reality-engine-lsp::make-source
                :id "asset-shared" :kind "sensor" :name "conflict" :active-p t
                :region (reality-engine-lsp::make-region :offset 0 :length 1)
                :sensor-id "asset-shared" :last-value (list 0.1d0)
                :last-updated (reality-engine-lsp::now-ms) :ttl-ms 30000
                :origin "a2a.foreign.conflict" :origin-instance foreign-urn-a :foreign-origin-p t))
            (error () (setf threw t)))
          (assert-true threw "#285 ensure-source-id refuses local/foreign ownership conflict"))
        ;; Frame isolation
        (assert-equal own-uuid (reality-engine-lsp::jstring local-rec "ownerInstance" "") "#285 local frame untouched")
        (assert-equal 1 (reality-engine-lsp::jnumber (reality-engine-lsp::jget (reality-engine-lsp::jget local-rec "frame") "continuation") "generation" 0)
                      "#285 local frame generation untouched")
        (assert-equal foreign-urn-a (reality-engine-lsp::jstring foreign-rec "ownerInstance" "") "#285 foreign frame ownerInstance")
        (assert-equal preserved-inst (reality-engine-lsp::jstring (reality-engine-lsp::jget foreign-rec "frame") "instanceUuid" "")
                      "#285 foreign frame preserved unchanged")
        ;; Foreign ask attribution
        (let* ((r-ask (reality-engine-lsp::a2a-handle-rpc svc foreign-hdrs-a (make-rpc "foreign-ask" "asset-ask" "k-ask" 2 preserved-inst 0.3d0 t)))
               (ask-id (reality-engine-lsp::jstring (reality-engine-lsp::jget (cdr r-ask) "result") "askId" ""))
               (ask (gethash ask-id (reality-engine-lsp::a2a-service-asks svc))))
          (assert-equal 200 (car r-ask) "#285 foreign ask returns 200")
          (assert-equal foreign-urn-a (reality-engine-lsp::jstring ask "preparer" "") "#285 ask preparer is foreign URN")
          (assert-equal foreign-urn-a (reality-engine-lsp::jstring ask "originInstance" "") "#285 ask originInstance is foreign URN"))
        ;; Second foreign instance isolated
        (let* ((foreign-hdrs-b `(("A2A-Version" . "1.0")
                                 ("A2A-Extensions" . ,reality-engine-lsp::+re-a2a-extension-uri+)
                                 ("X-AAuth-Verified" . "true")
                                 ("X-AAuth-Origin-Instance" . ,foreign-urn-b)))
               (r-fb (reality-engine-lsp::a2a-handle-rpc svc foreign-hdrs-b (make-rpc "foreign-b" "asset-shared" "k-1" 12 foreign-uuid-b 0.6d0)
                                                         :on-attributed-commit #'commit-cb)))
          (assert-equal 200 (car r-fb) "#285 foreign B returns 200")
          (assert-true (gethash (format nil "foreign:~a:asset-shared" foreign-uuid-b) (reality-engine-lsp::perception-engine-sources pe))
                       "#285 foreign B source registered separately")
          (assert-equal 0.2d0 (first (reality-engine-lsp::source-last-value (gethash foreign-src-id (reality-engine-lsp::perception-engine-sources pe))))
                        "#285 foreign A source untouched by foreign B"))))))
