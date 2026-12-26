(in-package #:reality-engine-lsp)

(defstruct (route (:constructor %make-route)) method pattern handler)

(defun json-response (value &optional (status 200))
  (setf (hunchentoot:content-type*) "application/json; charset=utf-8"
        (hunchentoot:return-code*) status)
  (json-stringify value))

(defun text-response (value &optional (status 200) (content-type "text/plain; charset=utf-8"))
  (setf (hunchentoot:content-type*) content-type
        (hunchentoot:return-code*) status)
  value)

(defun error-response (message &optional (status 500))
  "An error body carrying only `error`, matching C++ and Scala.

   The status belongs in the HTTP status line, and it is already there — the
   second argument to json-response. Repeating it in the body made every error
   response from this runtime differ from the other two by one field, which a
   byte-equivalence check reads as a divergence on every error path at once
   (RealityEngine_CI#397). Nothing read the field."
  (json-response (obj "error" message) status))

(defun request-body-json ()
  (parse-json (or (hunchentoot:raw-post-data :force-text t) "")))

(defun request-bearer-token ()
  "Token from an Authorization: Bearer header on the current request, or NIL.
Must be called on the request thread — the hunchentoot context is dynamic."
  (let ((auth (hunchentoot:header-in* :authorization)))
    (when (and auth
               (> (length auth) 7)
               (string-equal "bearer " (subseq auth 0 7)))
      (let ((token (string-trim " " (subseq auth 7))))
        (when (plusp (length token)) token)))))

(defun query-params ()
  (let ((out (make-hash-table :test #'equal)))
    (dolist (pair (hunchentoot:get-parameters*))
      (setf (gethash (car pair) out) (cdr pair)))
    out))

(defun split-path-components (path)
  (remove "" (split-string (or path "/") #\/) :test #'string=))

(defun raw-request-path ()
  "The request path as sent, before percent-decoding, without its query. The
route matcher splits this, so an encoded slash (%2F, a machine name such as
localai/rag_corrective_cycle) stays inside its segment (#972)."
  (let ((uri (hunchentoot:request-uri*)))
    (subseq uri 0 (or (position #\? uri) (length uri)))))

(defun match-pattern (pattern path)
  (let ((expected (split-path-components pattern))
        (actual (split-path-components path))
        (params (make-hash-table :test #'equal)))
    (when (= (length expected) (length actual))
      (loop for e in expected
            for a in (mapcar #'hunchentoot:url-decode actual)
            always (cond
                     ((and (> (length e) 0) (char= (char e 0) #\:))
                      (setf (gethash (subseq e 1) params) a)
                      t)
                     (t (string= e a)))
            finally (return params)))))

(defun flatten-routes (routes)
  (cond
    ((null routes) nil)
    ((typep routes 'route) (list routes))
    ((listp routes) (mapcan #'flatten-routes routes))
    (t nil)))

;; CORS — byte-identical to the Scala and C++ engines so a single Swagger UI
;; origin can execute against any runtime.  Without these, Swagger served from
;; http://127.0.0.1:8088 could not call LSP endpoints at all: normal responses
;; carried no Access-Control-Allow-Origin and OPTIONS preflight 404'd.
(defparameter +cors-allow-origin+ "*")
(defparameter +cors-allow-methods+ "GET, POST, PUT, PATCH, DELETE, OPTIONS")
(defparameter +cors-allow-headers+ "Content-Type, Accept, Authorization")

(defun set-cors-headers ()
  "Stamp CORS headers on the current response. Must run on the request thread."
  (setf (hunchentoot:header-out :access-control-allow-origin) +cors-allow-origin+
        (hunchentoot:header-out :access-control-allow-methods) +cors-allow-methods+
        (hunchentoot:header-out :access-control-allow-headers) +cors-allow-headers+))

;; Run around every routed request, a 404 included (RealityEngine_CI#600, the
;; participant clock): *REQUEST-RECEIVE* before it is handled, and the body it
;; returns, when it returns one, answers instead (a malformed RE-Clock);
;; *RESPONSE-SEND* on every response (stamping RE-Clock). Both run on the
;; request thread. Unset, nothing changes.
(defvar *request-receive* nil)
(defvar *response-send* nil)
;; The participant clock on outbound calls (#600): *CLIENT-CLOCK-STAMP* ticks and
;; returns the RE-Clock value for a call to an internal peer;
;; *CLIENT-CLOCK-RECEIVE* takes the response's RE-Clock, or NIL. Unset, nothing
;; is stamped; an external party never is.
(defvar *client-clock-stamp* nil)
(defvar *client-clock-receive* nil)

(defun dispatch-route (routes)
  (let* ((method (string-upcase (symbol-name (hunchentoot:request-method*))))
         (path (raw-request-path))
         (route (find-if (lambda (route)
                           (and (string= method (route-method route))
                                (match-pattern (route-pattern route) path)))
                         routes)))
    ;; Every response carries CORS headers, including errors — a 404 without
    ;; them surfaces in the browser as an opaque CORS failure rather than the
    ;; 404 it actually is.
    (set-cors-headers)
    (let* ((*request-clock* (and *request-clock-parser*
                                 (funcall *request-clock-parser* (hunchentoot:header-in* :re-clock))))
           (refused (and *request-receive* (funcall *request-receive*)))
           (body (or refused (dispatch-matched method path route))))
      (when *response-send* (funcall *response-send*))
      body)))

(defun dispatch-matched (method path route)
  "Answer a request DISPATCH-ROUTE matched (or did not)."
  (let ((route route))
    (cond
      ;; Preflight is answered for any path, matching the other runtimes:
      ;; the browser asks before it knows whether the route exists.
      ((string= method "OPTIONS")
       (setf (hunchentoot:return-code*) 204)
       (setf (hunchentoot:content-type*) nil)
       "")
      (route
       (let ((params (match-pattern (route-pattern route) path))
             (body nil))
         ;; A body that is not valid JSON is bad input: 400 with the error
         ;; envelope, never a 500 (SURFACE_SPEC.md "Error envelope", owner
         ;; ruling 2026-11-01, RealityEngine_CI#691, LSP#178). The message is
         ;; fixed: yason's condition names an SB-IMPL string stream, which is
         ;; this runtime's internals.
         (handler-case (setf body (request-body-json))
           (error ()
             (return-from dispatch-matched
               (error-response "invalid JSON body: the request body is not valid JSON" 400))))
         (handler-case
             (funcall (route-handler route) params body (query-params))
           (error (condition)
             (error-response (princ-to-string condition) 500)))))
      (t (error-response (format nil "No route for ~a ~a" method path) 404)))))

(defun make-route (method pattern handler &rest grouped-routes)
  (let ((route (%make-route :method (string-upcase method) :pattern pattern :handler handler)))
    (if grouped-routes
        (cons route grouped-routes)
        route)))

(defvar *tls-certificate-optional-routes* nil
  "Path patterns a client may reach without a client certificate (the PE's
device routes). Empty: the handshake requires one. Bound per request from the
acceptor's slot so multiple servers in one Lisp image keep independent routes.")

(defclass re-acceptor (hunchentoot:easy-acceptor)
  ((dispatch-table :initarg :dispatch-table :initform nil :reader acceptor-dispatch-table)
   (certificate-optional-routes :initarg :certificate-optional-routes :initform nil
                                :reader acceptor-certificate-optional-routes))
  (:documentation "Easy acceptor with per-instance dispatch table and TLS
certificate-optional routes, so multiple HTTP/TLS servers in one image (e.g. RE
and PE in tests) do not overwrite each other's routes (RealityEngine_LSP#190)."))

(defmethod hunchentoot:acceptor-dispatch-request ((acceptor re-acceptor) request)
  (let ((hunchentoot:*dispatch-table* (acceptor-dispatch-table acceptor))
        (*tls-certificate-optional-routes* (acceptor-certificate-optional-routes acceptor)))
    (call-next-method)))

(defun start-http-server (port routes &key (name "reality-engine-lsp") extra-dispatchers
                                          certificate-optional-routes)
  "Serve ROUTES on PORT. With RE_TLS_CERT set (src/tls.lisp) that is TLS 1.3
with mTLS and no plaintext listener; CERTIFICATE-OPTIONAL-ROUTES are the path
patterns a device may reach without a client certificate."
  (declare (ignore name))
  (setf routes (flatten-routes routes))
  (let* ((tls (tls-serving-p))
         (optional (and tls certificate-optional-routes))
         (dispatch-table
           (append (when optional (list #'tls-certificate-dispatcher))
                   extra-dispatchers
                   (list (hunchentoot:create-prefix-dispatcher
                          "/"
                          (lambda () (dispatch-route routes)))))))
    ;; A context that cannot be built signals here: the engine stops rather
    ;; than start plaintext.
    (let ((acceptor (if tls
                        (make-instance 'tls-acceptor
                                       :port port
                                       :dispatch-table dispatch-table
                                       :certificate-optional-routes optional
                                       :tls-context (make-server-tls-context (null optional)))
                        (make-instance 're-acceptor
                                       :port port
                                       :dispatch-table dispatch-table
                                       :certificate-optional-routes optional))))
      (hunchentoot:start acceptor)
      (when tls
        (format t "~&listening on ~a (TLS 1.3, client certificate ~a, groups ~a~a)~%"
                port (if optional "required except device routes" "required") *tls-server-groups*
                (if (string= *tls-server-groups* +tls-profile-groups-fallback+)
                    " - this OpenSSL has no X25519MLKEM768" ""))
        (finish-output))
      acceptor)))

(defun drakma-body-string (body)
  (if (stringp body)
      body
      (sb-ext:octets-to-string body :external-format :utf-8)))

;; Outbound HTTP must be bounded.
;;
;; Drakma defaults to a 20-second connect timeout and *no* read timeout at
;; all, so a peer that accepts a connection and then goes quiet blocks the
;; caller forever.  That is not hypothetical: with Ollama absent,
;; /api/integrations/ollama/status outlived the regression harness's request
;; budget and the client aborted, while C++ answered the same probe promptly
;; with reachable:false (#40).  A status endpoint must always answer.
;;
;; Applied to every helper rather than just the probe path — the same
;; unbounded wait is one absent service away from stalling any integration
;; call.  Override for genuinely slow providers, e.g. a local model doing a
;; long completion:
;;   RE_HTTP_CONNECT_TIMEOUT_SECONDS (default 3)
;;   RE_HTTP_TOTAL_TIMEOUT_SECONDS   (default 10)

(defun http-connect-timeout () (env-int "RE_HTTP_CONNECT_TIMEOUT_SECONDS" 3))
(defun http-total-timeout   () (env-int "RE_HTTP_TOTAL_TIMEOUT_SECONDS" 10))

;; Drakma's :connection-timeout covers the connect phase on SBCL, but its
;; :read-timeout parameter exists only on LispWorks 7.1 — passing it here is a
;; program error, not a no-op — so the read phase is bounded with
;; sb-ext:with-timeout instead.
;;
;; Two bounds can fire here and both arrive as sb-ext:timeout — SBCL
;; implements Drakma's connection-timeout as a deadline covering the whole
;; request, and sb-sys:deadline-timeout is a subtype of sb-ext:timeout. The
;; message therefore names both limits rather than claiming which one tripped.
;;
;; sb-ext:timeout is a serious-condition, not an error, so it would slip
;; straight through the handler-case (error ...) that every caller uses. It is
;; converted to a plain error here so callers keep working unchanged and a
;; stalled peer reads as an ordinary failed probe.
(defmacro with-bounded-http ((url &optional timeout) &body body)
  (let ((u (gensym "URL"))
        (total (gensym "TOTAL")))
    `(let ((,u ,url)
           (,total (or ,timeout (http-total-timeout))))
       (handler-case (sb-ext:with-timeout ,total ,@body)
         (sb-ext:timeout ()
           (error "HTTP request to ~a timed out (connect ~a s, total ~a s)"
                  ,u (http-connect-timeout) ,total))))))

(defun clocked-drakma (url drakma-args &key timeout)
  "DRAKMA:HTTP-REQUEST for URL with DRAKMA-ARGS, lane TLS or plain, bounded, the
participant clock applied (#600): a call to an internal peer carries RE-Clock
and its response's RE-Clock is received. Returns the body."
  (let* ((host (ignore-errors (puri:uri-host (puri:parse-uri url))))
         (clocked (and *client-clock-stamp* host (internal-host-p host)))
         (args (if clocked
                   (let ((extra (getf drakma-args :additional-headers)))
                     (append (list :additional-headers
                                   (acons "RE-Clock" (funcall *client-clock-stamp*) extra))
                             (loop for (key value) on drakma-args by #'cddr
                                   unless (eq key :additional-headers) append (list key value))))
                   drakma-args)))
    (with-bounded-http (url timeout)
      (multiple-value-bind (body headers)
          (if (tls-lane-url-p url)
              (tls-lane-request url args)
              (multiple-value-bind (b status hs)
                  (apply #'drakma:http-request url
                         (append args (list :close t
                                            :connection-timeout (or timeout (http-connect-timeout)))))
                (declare (ignore status))
                (values b hs)))
        (when (and clocked *client-clock-receive*)
          (funcall *client-clock-receive* (cdr (assoc :re-clock headers))))
        body))))

(defun http-get-json (url)
  (parse-json (drakma-body-string (clocked-drakma url (list :method :get)))))

;; A JSON body leaves as UTF-8 octets: drakma encodes a string body as
;; Latin-1, which refuses any character outside it (an em dash in corpus text).
(defun json-octets (payload)
  (sb-ext:string-to-octets (json-stringify payload) :external-format :utf-8))

(defun http-post-json (url payload)
  (parse-json (drakma-body-string
               (clocked-drakma url (list :method :post
                                         :content (json-octets payload)
                                         :content-type "application/json")))))

(defun http-request-json (url &key (method :get) payload headers timeout)
  (let ((args (list :method method)))
    (when payload
      (setf args (append args (list :content (json-octets payload)
                                    :content-type "application/json"))))
    (when headers
      (setf args (append args (list :additional-headers headers))))
    (parse-json (drakma-body-string (clocked-drakma url args :timeout timeout)))))
