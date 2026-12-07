(in-package #:reality-engine-lsp.tests)

;;;; Tests for A2A Framework v0.1 (re-a2a-v0.1, K2/K7/K8, CI#929 verdict signing).

(defun a2a-tests ()
  (format t "~&[a2a] JCS, HKDF/HMAC audit chain, CI#929 verdict, K7 policy, K2 routes~%")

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
                    "Duplicate ask resolution returns 409"))))
