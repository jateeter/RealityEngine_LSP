(in-package #:reality-engine-lsp.tests)

;;;; The ACS vote (SURFACE_SPEC 1.7.0, RealityEngine_CI#1175).
;;;; tests/data/acs-vote-golden.json is RealityEngine_CI's
;;;; config/acs-vote-golden.json, copied: every voter is held to it.

(defun acs-vote-tests ()
  (format t "~&[acs-vote] golden vectors and refusals~%")
  (let* ((golden (reality-engine-lsp::parse-json
                  (uiop:read-file-string
                   (asdf:system-relative-pathname '#:reality-engine-lsp "tests/data/acs-vote-golden.json"))))
         (voter (reality-engine-lsp::make-acs-voter-from
                 (reality-engine-lsp::jget golden "policy")
                 (reality-engine-lsp::jget golden "key")
                 (reality-engine-lsp::jget golden "instanceUuid"))))
    (assert-equal (reality-engine-lsp::jget golden "policyDigest")
                  (reality-engine-lsp::acs-voter-digest voter)
                  "ACS policy digest")
    (loop for c across (reality-engine-lsp::jget golden "cases")
          do (assert-equal (reality-engine-lsp::jcs (reality-engine-lsp::jget c "acsVerdict"))
                           (reality-engine-lsp::jcs (reality-engine-lsp::acs-vote voter (reality-engine-lsp::jget c "acsVote")))
                           (format nil "ACS golden: ~A" (reality-engine-lsp::jget c "name")))))
  (let ((good (reality-engine-lsp::parse-json
               "{\"policyVersion\":\"re-a2a-policy-v0.1\",\"default\":{\"disposition\":\"deny\"},\"rules\":[]}"))
        (key "000102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f"))
    (flet ((refused (k u) (handler-case (progn (reality-engine-lsp::make-acs-voter-from good k u) nil)
                            (error () t))))
      (assert-true (refused key "") "ACS: no instance UUID refused")
      (assert-true (refused "abcd" "u") "ACS: short key refused"))
    (assert-equal 2 (length (reality-engine-lsp::acs-policy-errors
                             (reality-engine-lsp::parse-json
                              "{\"policyVersion\":\"re-a2a-policy-v0.1\",\"default\":{\"disposition\":\"deny\"},\"rules\":[{\"hook\":\"protocols/MCP/tools/call\",\"when\":{\"field\":\"sla.x\",\"op\":\"exists\"},\"then\":{\"disposition\":\"modify\"}}]}")))
                  "ACS: forbidden field and modify refused")
    (let ((voter (reality-engine-lsp::make-acs-voter-from good key "u")))
      (dolist (body '("\"x\"" "{\"hook\":\"h\"}" "{\"voteId\":\"v\"}"))
        (assert-equal 400 (nth-value 1 (reality-engine-lsp::acs-vote voter (reality-engine-lsp::parse-json body)))
                      (format nil "ACS: 400 for ~A" body))))))
