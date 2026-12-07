> Authority: RealityEngine_CI `docs/A2A_FRAMEWORK_SPEC.md`, version
> `re-a2a-v0.1`. Where this document and the specification differ, the
> specification wins, and the difference is a defect here.

# RealityEngine_LSP A2A Framework Resolution

- **Pinned Versions:** `re-a2a-v0.1` | A2A `1.0.1` | OWASP ACS `0.1.5` | RFC 8785 JCS
- **Specification Tag:** [re-a2a-v0.1](https://github.com/jateeter/RealityEngine_CI/blob/re-a2a-v0.1/docs/A2A_FRAMEWORK_SPEC.md)
- **Conformance Verification:** `python3 ../RealityEngine_CI/conformance/a2a/harness/driver.py --pe-url <pe_url>`

## In-Process Interface Mapping (§ 3)
- **Agent directory (K6 `resolve`):** `a2a-load-directory` and `a2a-resolve-agent` in `src/a2a.lisp` reading `RE_A2A_DIRECTORY_PATH` (fallback `INTEGRATIONS_CONFIG` / `config/integrations.json`, supporting `a2a.agents`, `a2aAgents`, and `integrations[]`).
- **Outbound dispatch runner (K4 `dispatch`) & boundary mTLS (K11):** `a2a-dispatch-a2a` using `http-request-json` (`src/http.lisp` / `src/tls.lisp` TLS 1.3 + mTLS; fail-closed if `RE_TLS=on` on plaintext or incomplete certs).
- **Ingress, K3 §6.5 validation & commit gate (K5 `accept`):** `a2a-handle-rpc` (`message/send`/`SendMessage`, `tasks/get`/`GetTask`, `tasks/cancel`/`CancelTask`), enforcing K3 frame/pin/principal rules and `steps/memoryStore` commit gate, wired into `perception-routes` in `src/perception-service.lisp` (`GET /.well-known/agent-card.json`, `POST /a2a`, `GET /api/integrations/a2a/status`, `GET /api/integrations/a2a/asks`, `POST /api/integrations/a2a/asks/:id`).
- **Governance port (K7 `decide`):** `a2a-validate-policy` / `a2a-evaluate-policy` (`re-a2a-policy-v0.1` fail-closed table evaluator, replay cache, forbidden field checks, `modify_unsupported` / `modify_immutable_field_refused`).
- **Audit (K8 `open`/`append`/`seal` + verdict sign):** `a2a-derive-session-key`, `a2a-build-audit-chain`, `a2a-verify-audit-chain`, and `a2a-sign-instance-verdict` / `a2a-verify-instance-verdict` reusing `jcs` and OpenSSL `EVP_Digest` from `src/kline.lisp`.
- **Telemetry & AgBOM (K9) + MCP Wrapping (K10):** `a2a-status-json` exposes `telemetry` counters and `agbom`; `a2a-wrap-mcp-call` gates `protocols/MCP/*` and `tools/call` through K7/K8.
- **Dispatch ledger status transitions:** `update-dispatch-record` (`PATCH /api/dispatch/records/:id`) supports `parked` and `unparked` dispositions triggered by `ask`, outbound `a2a-dispatch-a2a`, and `POST /api/integrations/a2a/asks/:id`.

## Recorded Deviations (if any)
- None.
