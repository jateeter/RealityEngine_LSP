(asdf:defsystem #:reality-engine-lsp
  :description "Common Lisp black-box equivalent runtime for RealityEngine_CPP and RealityEngine_Scala."
  :author "Reality Engine contributors"
  :license "MIT"
  :version "0.1.0"
  :serial t
  :depends-on (#:alexandria
               #:babel
               #:bordeaux-threads
               ;; lparallel layers on bordeaux-threads, already required above,
               ;; so this is not a second concurrency substrate — it is the
               ;; queue, kernel and parallel-map that src/actor.lisp previously
               ;; hand-rolled from locks and condition variables
               ;; (RealityEngine_LSP#92, ARBITER_CONTRACT.md 7.4).
               #:lparallel
               ;; lockf for the instance lock (RealityEngine_CI#296); an SBCL
               ;; contrib, so nothing to fetch.
               #:sb-posix
               #:cl-base64
               #:hunchentoot
               ;; The SSE handlers' UTF-8 text stream over Hunchentoot's binary one.
               #:flexi-streams
               #:drakma
               ;; Lane TLS (src/tls.lisp, RealityEngine_CI#668): the contexts
               ;; Hunchentoot and Drakma run over. Both already load them.
               #:cl+ssl
               #:cffi
               #:puri
               #:chunga
               #:usocket
               #:yason)
  :components ((:module "src"
                :serial t
                :components
                ((:file "package")
                 (:file "json")
                 (:file "util")
                 (:file "actor")
                 (:file "model")
                 (:file "loader")
                 (:file "clones")       ; cloneable machines, the clone space (CI#713)
                 (:file "perception")
                 (:file "http")
                 (:file "tls")          ; lane TLS: serving and calling (CI#668)
                 (:file "ws")           ; SSE broadcast surface (GET /api/events)
                 (:file "arbiter")       ; output arbiter (ARBITER_CONTRACT.md)
                 (:file "kline")        ; K-line capture and store (CI#603)
                 (:file "isre")         ; ISRE composition, the PE half (CI#603)
                 (:file "snapshot")     ; runtime snapshots (CI#287)
                 (:file "a2a")          ; A2A Framework v0.1 (re-a2a-v0.1, CI#841/#928)
                 (:file "acs-vote")     ; ACS vote on /api/engine/process (CI#1175)
                 (:file "reality-service")
                 (:file "vector-aggregator") ; PE machine output aggregator
                 (:file "perception-service")
                 (:file "cli")          ; CLI shim (pe <command> mirrors _CPP reality_engine_cli)
                 (:file "mcp")          ; MCP JSON-RPC shim (POST/GET/DELETE /mcp)
                 (:file "mqtt-mapping")
                 (:file "mqtt-client")
                 (:file "mqtt-bridge")
                 (:file "main")))))

(asdf:defsystem #:reality-engine-lsp/tests
  :description "Smoke tests for RealityEngine_LSP."
  :serial t
  :depends-on (#:reality-engine-lsp)
  :components ((:module "tests"
                :components ((:file "core-tests")
                             (:file "oracle-parity-tests")
                             (:file "tls-tests")
                             (:file "clone-tests")
                             (:file "kline-tests")
                             (:file "isre-tests")
                             (:file "snapshot-tests")
                             (:file "a2a-tests")
                             (:file "acs-vote-tests"))))
  :perform (asdf:test-op (op c)
             (declare (ignore op c))
             (uiop:symbol-call '#:reality-engine-lsp.tests '#:run-tests)))

