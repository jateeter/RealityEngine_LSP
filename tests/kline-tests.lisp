(in-package #:reality-engine-lsp.tests)

;;; K-line capture (RealityEngine_CI#603, RealityEngine_LSP#172): the same cases
;;; as RealityEngine_CPP tests/kline_tests.cpp, on a state built from fixture
;;; machines and stepped through process-perceptual-input.

(defun kline-event-json (id values initial next output)
  (format nil "{\"id\":\"~a\",\"elements\":[~{{\"value\":~a,\"threshold\":0.5}~^,~}],\"isInitial\":~a~a~a}"
          id values (if initial "true" "false")
          (if next (format nil ",\"nextEventIds\":[~{\"~a\"~^,~}]" next) "")
          (if output (format nil ",\"outputEvents\":[{\"id\":\"~a-out\",\"vector\":[1,1]}]" id) "")))

(defun kline-machine-json (name in out seq events)
  (format nil "{\"version\":\"1.0.0\",\"machine\":{\"name\":\"~a\",\"description\":\"kline test\",\"arbiterRule\":\"PASSTHROUGH\",\"matchAlgorithm\":\"gte\",\"perceptualMapping\":{\"input\":{\"offset\":~d,\"length\":2},\"output\":{\"offset\":~d,\"length\":2}},\"sequences\":[{\"id\":\"~a\",\"name\":\"~a\",\"events\":[~{~a~^,~}]}]}}"
          name in out seq seq events))

(defun kline-state (machines &key dir)
  "A state stepping MACHINES (JSON strings), with K-line capture on."
  (let ((corpus (uiop:ensure-directory-pathname
                 (format nil "~a/kline-corpus-~d-~d/" (uiop:temporary-directory) (sb-posix:getpid) (random 1000000)))))
    (ensure-directories-exist corpus)
    (loop for json in machines for i from 0
          do (with-open-file (out (merge-pathnames (format nil "M~d.json" i) corpus) :direction :output :if-exists :supersede)
               (write-string json out)))
    (let ((st (reality-engine-lsp::make-reality-state-from-config :machine-dir (namestring corpus) :dimension 32))
          (lamport 1000))
      (setf (reality-engine-lsp::reality-state-klines st)
            (reality-engine-lsp::make-kline-tracker
             :instance "01a218ae-9950-76ed-aded-d4cf80228cf4" :capture t
             :tick (lambda () (incf lamport))
             :store (reality-engine-lsp::open-kline-store (and dir (namestring dir)))))
      (uiop:delete-directory-tree corpus :validate t)
      st)))

(defun kline-step (st cells)
  (let ((v (make-list (reality-engine-lsp::reality-state-dimension st) :initial-element 0)))
    (loop for (i . x) in cells do (setf (nth i v) x))
    (reality-engine-lsp::process-perceptual-input st v)))

(defun kline-records (st)
  (coerce (reality-engine-lsp::jget (reality-engine-lsp::kline-list (reality-engine-lsp::reality-state-klines st)
                                                                    nil nil nil 0 1000)
                                    "klines")
          'list))

(defun kline-find (records machine outcome open-step)
  (find-if (lambda (r)
             (and (string/= (reality-engine-lsp::jstring r "kind" "") "splice")
                  (string= (reality-engine-lsp::jstring (reality-engine-lsp::jget r "focal") "machine" "") machine)
                  (string= (reality-engine-lsp::jstring r "outcome" "") outcome)
                  (= (reality-engine-lsp::jnumber (reality-engine-lsp::jget r "open") "step" -1) open-step)))
           records))

(defun kline-path (record)
  "Path entries as event@step, a run as event@stepxN."
  (map 'list (lambda (p)
               (let ((r (truncate (reality-engine-lsp::jnumber p "repeat" 0))))
                 (format nil "~a@~d~a" (reality-engine-lsp::jstring p "event" "")
                         (truncate (reality-engine-lsp::jnumber p "step" 0))
                         (if (plusp r) (format nil "x~d" (1+ r)) ""))))
       (reality-engine-lsp::jget record "path")))

(defun kl-ev (id values initial next &optional out)
  ;; A don't-care is a bare {"value":-1}: a threshold beside it is refused.
  (format nil "{\"id\":\"~a\",\"elements\":[~{~a~^,~}],\"isInitial\":~a~a~a}"
          id (mapcar (lambda (v) (if (eql v -1) "{\"value\":-1}" (format nil "{\"value\":~a,\"threshold\":0.5}" v))) values) (if initial "true" "false")
          (if next (format nil ",\"nextEventIds\":[~{\"~a\"~^,~}]" next) "")
          (if out (format nil ",\"outputEvents\":[{\"id\":\"~a-out\",\"vector\":[~{~a~^,~}]}]" id out) "")))

(defun kl-machine (name in in-len out out-len seq events)
  (format nil "{\"version\":\"1.0.0\",\"machine\":{\"name\":\"~a\",\"description\":\"kline test\",\"arbiterRule\":\"PASSTHROUGH\",\"matchAlgorithm\":\"gte\",\"perceptualMapping\":{\"input\":{\"offset\":~d,\"length\":~d},\"output\":{\"offset\":~d,\"length\":~d}},\"sequences\":[{\"id\":\"~a\",\"name\":\"~a\",\"events\":[~{~a~^,~}]}]}}"
          name in in-len out out-len seq seq events))

(defun kline-find-splice (records from into)
  "The splice from K-line FROM into K-line INTO (SURFACE_SPEC \"Splices\")."
  (find-if (lambda (r)
             (and (string= (reality-engine-lsp::jstring r "kind" "") "splice")
                  (string= (kl-get r "splice" "from" "kline") from)
                  (string= (kl-get r "splice" "into" "kline") into)))
           records))

(defun kl-with-domain (json domain)
  (let* ((at "\"description\":\"kline test\",") (i (search at json)))
    (concatenate 'string (subseq json 0 (+ i (length at)))
                 (format nil "\"metadata\":{\"domain\":\"~a\"}," domain)
                 (subseq json (+ i (length at))))))

(defun kline-find-reason (records machine reason open-step)
  (find-if (lambda (r)
             (and (string= (reality-engine-lsp::jstring (reality-engine-lsp::jget r "focal") "machine" "") machine)
                  (string= (reality-engine-lsp::jstring (reality-engine-lsp::jget r "open") "reason" "") reason)
                  (= (reality-engine-lsp::jnumber (reality-engine-lsp::jget r "open") "step" -1) open-step)))
           records))

(defun kl-jcs (x) (reality-engine-lsp::jcs x))
(defun kl-get (o &rest keys) (reduce (lambda (o k) (reality-engine-lsp::jget o k)) keys :initial-value o))

(defparameter *kline-linear*
  (kline-machine-json "Linear" 0 10 "lin"
                      (list (kline-event-json "e0" '(1 0) t '("e1") nil)
                            (kline-event-json "e1" '(0 1) nil '("e2") nil)
                            (kline-event-json "e2" '(1 1) nil nil t))))

(defun test-kline ()
  (assert-equal "{\"a\":[true,null,\"x\\u0001\"],\"b\":1,\"c\":1.5e-7}"
                (reality-engine-lsp::jcs (reality-engine-lsp::parse-json "{\"b\":1,\"a\":[true,null,\"x\\u0001\"],\"c\":1.5e-7}"))
                "JCS orders keys and keeps the minimal escapes")
  (assert-equal "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
                (reality-engine-lsp::sha256-hex "abc") "SHA-256 of abc")
  ;; linear: completed, sustain, sustain-end, abandoned
  (let ((st (kline-state (list *kline-linear*))))
    (kline-step st '((0 . 1)))
    (kline-step st '((1 . 1)))
    (kline-step st '((0 . 1) (1 . 1)))
    (kline-step st '((0 . 1) (1 . 1)))
    (kline-step st '())
    (kline-step st '((0 . 1)))
    (kline-step st '((0 . 1) (1 . 1)))
    (let* ((recs (kline-records st))
           (c (kline-find recs "Linear" "completed" 0))
           (a (kline-find recs "Linear" "abandoned" 5)))
      (assert-true c "a completed K-line opened at step 0")
      (assert-equal '("e0@0" "e1@1" "e2@2") (kline-path c) "its path is the episode")
      ;; A matched event keeps nothing (RealityEngine_CI#1028): e2 is not
      ;; Active at step 3, so its sustain is the completing step alone.
      (assert-equal 2 (reality-engine-lsp::jnumber (reality-engine-lsp::jget c "sustain") "through" 0)
                    "the sustain is the completing step")
      (assert-true (eq (reality-engine-lsp::jget (reality-engine-lsp::jget c "sustain") "ended") t)
                   "and it has ended")
      (assert-true a "the second departure is abandoned")
      (let ((d (reality-engine-lsp::jget a "difference")))
        (assert-equal 0 (reality-engine-lsp::jnumber d "elementIndex" -1) "element 0 failed")
        (assert-equal "gte" (reality-engine-lsp::jstring d "comparator" "") "under gte"))))
  ;; one-event: open and complete on one step; consecutive matches are sustain
  (let ((st (kline-state (list (kline-machine-json "One" 2 12 "one" (list (kline-event-json "o0" '(1 1) t nil t)))))))
    (kline-step st '((2 . 1) (3 . 1)))
    (kline-step st '((2 . 1) (3 . 1)))
    (kline-step st '())
    (kline-step st '((2 . 1) (3 . 1)))
    (let ((recs (kline-records st)))
      (assert-equal 2 (length recs) "the sustain did not open a third K-line")
      (assert-true (kline-find recs "One" "completed" 3) "the next opens after a step without a match")))
  ;; heldBefore: the held output regions before the K-line opened (re-kline/4,
  ;; RealityEngine_CI#1134), the case C++ tests/kline_tests.cpp covers.
  (let ((st (kline-state (list (kline-machine-json "One" 2 12 "one" (list (kline-event-json "o0" '(1 1) t nil t)))))))
    (kline-step st '((2 . 1) (3 . 1)))  ; 0: presents into [12,14), single-shot
    (kline-step st '())                 ; 1: the region is held, its cells -1
    (kline-step st '((2 . 1) (3 . 1)))  ; 2: a new K-line, opened over the held region
    (let* ((recs (kline-records st))
           (first-k (kline-find recs "One" "completed" 0))
           (second-k (kline-find recs "One" "completed" 2)))
      (assert-equal "[]" (kl-jcs (kl-get first-k "heldBefore")) "the first K-line opened over nothing held")
      (assert-equal "[{\"latched\":[],\"machine\":\"One\",\"region\":{\"length\":2,\"offset\":12}}]"
                    (kl-jcs (kl-get second-k "heldBefore"))
                    "the second names One's held region, no cell latched")))
  ;; merge: the younger K-line is subsumed by the older. Two open K-lines pass
  ;; the same successor Active on one step: L1 on m0 m1 m1b, L2 on mY mZ. The
  ;; older claims m2; the younger's claim is refused and, holding nothing, it is
  ;; subsumed. A matched event keeps nothing (RealityEngine_CI#1028), so a merge
  ;; is two paths reaching one event on the same step.
  (let ((st (kline-state (list (kline-machine-json "Merge" 6 16 "mg"
                                                   (list (kline-event-json "m0" '(1 0) t '("m1") nil)
                                                         (kline-event-json "m1" '(0 1) nil '("m1b") nil)
                                                         (kline-event-json "m1b" '(1 1) nil '("m2") nil)
                                                         (kline-event-json "mY" '(0 1) t '("mZ") nil)
                                                         (kline-event-json "mZ" '(1 1) nil '("m2") nil)
                                                         (kline-event-json "m2" '(1 0) nil nil t)))))))
    (kline-step st '((6 . 1)))           ; 0: L1 departs on m0, holds m1
    (kline-step st '((7 . 1)))           ; 1: L1 -> m1b; L2 departs on mY, holds mZ
    (kline-step st '((6 . 1) (7 . 1)))   ; 2: both pass m2 Active: L2 is subsumed
    (kline-step st '((6 . 1)))           ; 3: L1's m2 completes
    (let* ((recs (kline-records st))
           (older (kline-find recs "Merge" "completed" 0))
           (younger (kline-find recs "Merge" "subsumed" 1)))
      (assert-true older "the older completes")
      (assert-equal '("m0@0" "m1@1" "m1b@2" "m2@3") (kline-path older) "the older keeps the event")
      (assert-true younger "the younger is subsumed")
      (assert-equal '("mY@1" "mZ@2") (kline-path younger) "on the step of the merge")
      (when (and older younger)
        (assert-equal (reality-engine-lsp::jstring older "id" "") (reality-engine-lsp::jstring younger "subsumedBy" "")
                      "subsumedBy names the older"))))
  ;; re-kline/4: kind, opening, window, interest
  (let ((st (kline-state (list *kline-linear*))))
    (kline-step st '((0 . 1)))
    (kline-step st '((1 . 1)))
    (kline-step st '((0 . 1) (1 . 1)))
    (let ((c (kline-find (kline-records st) "Linear" "completed" 0)))
      (assert-equal "re-kline/4" (kl-get c "format") "records are re-kline/4")
      (assert-equal "departure" (kl-get c "open" "reason") "an episode that departed")
      (assert-true (not (nth-value 1 (gethash "chain" c))) "no chain (RealityEngine_CI#1103)")
      (assert-equal 256 (kl-get c "window" "maxSpan") "the default window")
      (assert-equal "null" (kl-jcs (kl-get c "interest" "rest")) "no step before it: the zero pair")
      (assert-equal "[[1,2],[2,1]]" (kl-jcs (kl-get c "interest" "isre")) "ISRE deviations 1, 1, 2")
      (assert-equal "[[0,2],[2,1]]" (kl-jcs (kl-get c "interest" "osre")) "OSRE deviations 0, 0, 2")))
  ;; dwell: the identical second step folds into a run
  (let ((st (kline-state (list (kline-machine-json "Dwell" 4 14 "dw"
                                                   (list (kline-event-json "d0" '(1 0) t '("d1") nil)
                                                         (kline-event-json "d1" '(0 1) nil '("d1" "d2") nil)
                                                         (kline-event-json "d2" '(1 1) nil nil t)))))))
    (kline-step st '((4 . 1)))
    (kline-step st '((5 . 1)))
    (kline-step st '((5 . 1)))
    (kline-step st '((4 . 1) (5 . 1)))
    (assert-equal '("d0@0" "d1@1x2" "d2@3") (kline-path (kline-find (kline-records st) "Dwell" "completed" 0))
                  "the dwell repeats one identical step: one run of two"))
  ;; loops stay inside the K-line: a b b a c
  (let ((st (kline-state (list (kl-machine "Loop" 0 2 2 1 "loop"
                                           (list (kl-ev "a" '(1 1) t '("b" "c")) (kl-ev "b" '(1 0) nil '("b" "a"))
                                                 (kl-ev "c" '(0 1) nil nil '(1))))))))
    (kline-step st '((0 . 1) (1 . 1)))
    (kline-step st '((0 . 1)))
    (kline-step st '((0 . 1)))
    (kline-step st '((0 . 1) (1 . 1)))
    (kline-step st '((1 . 1)))
    (let ((recs (kline-records st)))
      (assert-equal '("a@0" "b@1x2" "a@3" "c@4") (kline-path (kline-find recs "Loop" "completed" 0))
                    "its path is the word a b b a c")
      (assert-equal 1 (length recs) "the return to the initial event opened no departure")))
  ;; entry: capture turned on mid-drive opens the path in flight
  (let* ((st (kline-state (list *kline-linear*)))
         (tr (reality-engine-lsp::reality-state-klines st)))
    (setf (reality-engine-lsp::klt-capture tr) nil)
    (kline-step st '((0 . 1)))
    (reality-engine-lsp::kline-start-capture tr)
    (reality-engine-lsp::kline-set-baseline tr (reality-engine-lsp::reality-state-machines st))
    (kline-step st '((1 . 1)))
    (kline-step st '((0 . 1) (1 . 1)))
    (let ((e (kline-find-reason (kline-records st) "Linear" "entry" 1)))
      (assert-true e "an entry opens at step 1")
      (assert-equal "completed" (kl-get e "outcome") "and completes")
      (assert-equal '("e1@1" "e2@2") (kline-path e) "its path starts in flight")))
  ;; windowed, and a contiguous continuation under a changed window
  (let* ((st (kline-state (list (kl-machine "Long" 0 2 2 1 "long"
                                            (list (kl-ev "l1" '(1 1) t '("l2")) (kl-ev "l2" '(1 0) nil '("l3"))
                                                  (kl-ev "l3" '(0 1) nil '("l4")) (kl-ev "l4" '(1 0) nil '("l5"))
                                                  (kl-ev "l5" '(0 1) nil '("l6")) (kl-ev "l6" '(0 0) nil nil '(1)))))))
         (tr (reality-engine-lsp::reality-state-klines st)))
    (setf (reality-engine-lsp::klt-max-span tr) 3)
    (kline-step st '((0 . 1) (1 . 1)))
    (setf (reality-engine-lsp::klt-max-span tr) 100)
    (kline-step st '((0 . 1)))
    (kline-step st '((1 . 1)))
    (kline-step st '((0 . 1)))
    (kline-step st '((1 . 1)))
    (kline-step st '())
    (let* ((recs (kline-records st))
           (w (kline-find recs "Long" "windowed" 0))
           (c (kline-find-reason recs "Long" "continuation" 3)))
      (assert-true w "closes windowed")
      (assert-equal 2 (kl-get w "close" "step") "at its third step")
      (assert-equal 3 (kl-get w "window" "maxSpan") "under the window it opened with")
      (assert-true c "a continuation opens at step 3")
      (assert-equal "completed" (kl-get c "outcome") "and completes the path")
      (assert-equal (kl-get w "id") (kl-get c "continues") "continues names it")
      (assert-equal (kl-jcs (kl-get w "activeAfter")) (kl-jcs (kl-get c "activeBefore")) "contiguous")
      (assert-equal 100 (kl-get c "window" "maxSpan") "the continuation opened under the changed window")
      (assert-equal 2 (kl-get c "interest" "rest") "its rest is the predecessor's close step")))
  ;; splices: RS1 into RS2, and RS2 back into RS1 (RealityEngine_CI#1103)
  (let ((st (kline-state (list (kl-machine "RS1" 0 2 2 1 "rs1"
                                           (list (kl-ev "a" '(1 0) t '("b")) (kl-ev "b" '(1 0) nil '("b" "c") '(1))
                                                 (kl-ev "c" '(0 1) nil nil '(0))))
                               (kl-machine "RS2" 2 1 1 1 "rs2"
                                           (list (kl-ev "a2" '(1) t '("b2")) (kl-ev "b2" '(1) nil nil '(1))))))))
    (kline-step st '((0 . 1)))            ; 0: RS1 departs (X)
    (kline-step st '((0 . 1)))            ; 1: X's milestone b writes cell 2 = 1
    (kline-step st '((0 . 1) (2 . 1)))    ; 2: RS2 departs on a2 (Y): X splices into Y
    (kline-step st '((0 . 1) (2 . 1)))    ; 3: Y completes on b2, writing cell 1 = 1
    (kline-step st '((1 . 1)))            ; 4: X's c reads cell 1: Y splices into X
    (let* ((recs (kline-records st))
           (x (kline-find recs "RS1" "completed" 0))
           (y (kline-find recs "RS2" "completed" 2)))
      (when (uiop:getenv "KLINE_DUMP") (dolist (r recs) (format *error-output* "~a~%" (kl-jcs r))))
      (assert-true (and x (= 4 (kl-get x "close" "step"))) "RS1's K-line runs on and completes at step 4")
      (assert-true (and y (= 3 (kl-get y "close" "step"))) "RS2's K-line completes at step 3")
      (assert-true (notany (lambda (r) (equal (reality-engine-lsp::jstring r "outcome" "") "fed-back")) recs)
                   "nothing closes fed-back")
      (assert-true (notany (lambda (r) (equal (kl-get r "open" "reason") "feedback")) recs) "nothing opens on feedback")
      (when (and x y)
        (let ((xy (kline-find-splice recs (kl-get x "id") (kl-get y "id")))
              (yx (kline-find-splice recs (kl-get y "id") (kl-get x "id"))))
          (assert-true xy "X splices into Y")
          (when xy
            (assert-equal "re-kline/4" (kl-get xy "format") "a re-kline/4 splice record")
            (assert-equal "completed" (kl-get xy "outcome") "with Y's outcome")
            (assert-equal 2 (kl-get xy "splice" "step") "at step 2")
            (assert-equal "[[2,1]]" (kl-jcs (kl-get xy "splice" "cells")) "on cell 2 = 1")
            (assert-equal 0 (kl-get xy "open" "step") "it opens with X")
            (assert-equal "splice" (kl-get xy "open" "reason") "for reason splice")
            (assert-equal 3 (kl-get xy "close" "step") "and closes with Y")
            (assert-equal '("a@0" "b@1" "a2@2" "b2@3") (kline-path xy) "X's path through step 1, then Y's")
            (assert-equal "RS2" (kl-get xy "focal" "machine") "its focal is Y's")
            (assert-equal "machine" (kl-get xy "splice" "change") "change is machine")
            (assert-equal "RS1" (kl-get xy "splice" "from" "machine") "from RS1")
            (assert-equal "rs1" (kl-get xy "splice" "from" "sequence") "from rs1")
            (assert-equal "RS2" (kl-get xy "splice" "into" "machine") "into RS2")
            (assert-equal "rs2" (kl-get xy "splice" "into" "sequence") "into rs2")
            (assert-equal "null" (kl-jcs (kl-get xy "splice" "from" "domain")) "an undeclared domain")
            (assert-equal "null" (kl-jcs (kl-get xy "splice" "into" "domain")) "on both sides"))
          (assert-true yx "Y splices back into X: feedback is another splice")
          (when yx
            (assert-equal 4 (kl-get yx "splice" "step") "at step 4")
            (assert-equal "[[1,1]]" (kl-jcs (kl-get yx "splice" "cells")) "on cell 1 = 1")
            (assert-equal '("a2@2" "b2@3" "c@4") (kline-path yx) "Y's path, then X's c")
            (assert-equal 2 (kl-get yx "open" "step") "it opens with Y")
            (assert-equal 4 (kl-get yx "close" "step") "and closes with X"))
          (assert-true (and (not (nth-value 1 (gethash "splice" x))) (not (nth-value 1 (gethash "splice" y)))
                            (equal "a@0" (first (kline-path x))) (equal "c@4" (car (last (kline-path x)))))
                       "X's and Y's own records carry no splice: the splices mutated neither")))))
  ;; splices: the machine change at the splice point (owner, 2026-12-20)
  (let ((st (kline-state
             (list (format nil "{\"version\":\"1.0.0\",\"machine\":{\"name\":\"Two\",\"description\":\"kline test\",\"metadata\":{\"domain\":\"alpha\"},\"arbiterRule\":\"PASSTHROUGH\",\"matchAlgorithm\":\"gte\",\"perceptualMapping\":{\"input\":{\"offset\":10,\"length\":2},\"output\":{\"offset\":11,\"length\":1}},\"sequences\":[{\"id\":\"p\",\"name\":\"p\",\"events\":[~a,~a]},{\"id\":\"q\",\"name\":\"q\",\"events\":[~a,~a]}]}}"
                           (kl-ev "p1" '(1 -1) t '("p2")) (kl-ev "p2" '(1 -1) nil nil '(1))
                           (kl-ev "q1" '(-1 1) t '("q2")) (kl-ev "q2" '(-1 1) nil nil '(1)))))))
    (kline-step st '((10 . 1)))
    (kline-step st '((10 . 1)))
    (kline-step st '((11 . 1)))
    (kline-step st '((11 . 1)))
    (let* ((recs (kline-records st))
           (pk (kline-find recs "Two" "completed" 0))
           (qk (kline-find recs "Two" "completed" 2))
           (sp (and pk qk (kline-find-splice recs (kl-get pk "id") (kl-get qk "id")))))
      (assert-true sp "a splice between two CESs of one machine")
      (when sp
        (assert-equal "sequence" (kl-get sp "splice" "change") "change is sequence")
        (assert-equal "p" (kl-get sp "splice" "from" "sequence") "from Two/p")
        (assert-equal "q" (kl-get sp "splice" "into" "sequence") "into Two/q")
        (assert-equal "alpha" (kl-get sp "splice" "from" "domain") "in alpha")
        (assert-equal "alpha" (kl-get sp "splice" "into" "domain") "both sides")
        (assert-equal '("p1@0" "p2@1" "q1@2" "q2@3") (kline-path sp) "P's path, then Q's"))))
  (let ((st (kline-state
             (list (kl-with-domain (kl-machine "D1" 20 1 21 1 "d1" (list (kl-ev "d1a" '(1) t '("d1b")) (kl-ev "d1b" '(1) nil nil '(1)))) "alpha")
                   (kl-with-domain (kl-machine "D2" 21 1 22 1 "d2" (list (kl-ev "d2a" '(1) t '("d2b")) (kl-ev "d2b" '(1) nil nil '(1)))) "beta")))))
    (kline-step st '((20 . 1)))
    (kline-step st '((20 . 1)))
    (kline-step st '((21 . 1)))
    (kline-step st '((21 . 1)))
    (let* ((recs (kline-records st))
           (a (kline-find recs "D1" "completed" 0))
           (b (kline-find recs "D2" "completed" 2))
           (sp (and a b (kline-find-splice recs (kl-get a "id") (kl-get b "id")))))
      (assert-true sp "D1 splices into D2")
      (when sp
        (assert-equal "domain" (kl-get sp "splice" "change") "change is domain")
        (assert-equal "alpha" (kl-get sp "splice" "from" "domain") "from alpha")
        (assert-equal "beta" (kl-get sp "splice" "into" "domain") "into beta"))))
  ;; self-feed is one member, one run
  (let ((st (kline-state (list (kl-machine "Self" 0 2 1 1 "self"
                                           (list (kl-ev "s1" '(1 0) t '("s2")) (kl-ev "s2" '(1 1) nil '("s2" "s3") '(1))
                                                 (kl-ev "s3" '(0 0) nil nil '(0))))))))
    (kline-step st '((0 . 1)))
    (kline-step st '((0 . 1) (1 . 1)))
    (kline-step st '((0 . 1) (1 . 1)))
    (kline-step st '((0 . 1) (1 . 1)))
    (kline-step st '())
    (let* ((recs (kline-records st)) (c (kline-find recs "Self" "completed" 0)))
      (assert-equal '("s1@0" "s2@1x3" "s3@4") (kline-path c) "the held s2 is one run of three")
      (assert-true (notany (lambda (r) (equal (reality-engine-lsp::jstring r "kind" "") "splice")) recs)
                   "self-feed never splices")
      (assert-equal 1 (length recs) "and no other K-line")))

  ;; flow windows: quiescent, with and without an episode; windowed and its continuation
  (flet ((flow-state ()
           (kline-state (list (kl-machine "Flow" 0 2 2 1 "flow-seq"
                                          (list (kl-ev "f1" '(1 1) t '("f2")) (kl-ev "f2" '(1 0) nil nil '(1))))))))
    (let* ((st (flow-state)) (tr (reality-engine-lsp::reality-state-klines st)))
      (setf (reality-engine-lsp::klt-flow-capture tr) t)
      (kline-step st '((0 . 1)))
      (dotimes (i 4) (kline-step st '()))
      (kline-step st '((0 . 1) (1 . 1)))
      (kline-step st '((0 . 1)))
      (dotimes (i 4) (kline-step st '()))
      (let* ((recs (kline-records st))
             (a (kline-find recs "Flow" "quiescent" 0))
             (b (kline-find recs "Flow" "quiescent" 5))
             (e (kline-find recs "Flow" "completed" 5)))
        (assert-true a "a flow K-line with no episode closes quiescent")
        (assert-equal "flow" (kl-get a "kind") "kind flow")
        (assert-equal "null" (kl-jcs (kl-get a "focal" "sequence")) "no sequence")
        (assert-equal 4 (kl-get a "close" "step") "at the third quiet step")
        (assert-equal "[]" (kl-jcs (kl-get a "episodes")) "no episode")
        (assert-equal 3 (kl-get a "window" "quietSteps") "under quietSteps 3")
        (assert-equal "{\"isre\":[[0,4],[1,1]],\"osre\":[[0,5]],\"rest\":null}" (kl-jcs (kl-get a "interest"))
                      "its interest against the zero pair")
        (assert-true (and b e) "a flow K-line holds the episode inside it")
        (assert-equal 10 (kl-get b "close" "step") "it closes quiescent at step 10")
        (assert-equal (format nil "[\"~a\"]" (kl-get e "id")) (kl-jcs (kl-get b "episodes")) "episodes names the episode")
        (assert-equal '("f1@5" "f2@6") (kline-path b) "its path holds both matches")
        (assert-equal "flow-seq" (kl-get (aref (kl-get b "path") 0) "sequence") "each naming its sequence")
        (assert-equal 4 (kl-get b "interest" "rest") "its rest is the step the machine settled at")))
    (let* ((st (flow-state)) (tr (reality-engine-lsp::reality-state-klines st)))
      (setf (reality-engine-lsp::klt-flow-capture tr) t (reality-engine-lsp::klt-max-span tr) 2)
      (kline-step st '((0 . 1)))
      (kline-step st '((1 . 1)))
      (kline-step st '((0 . 1)))
      (setf (reality-engine-lsp::klt-flow-capture tr) nil)
      (dotimes (i 4) (kline-step st '()))
      (let* ((recs (kline-records st))
             (w (kline-find recs "Flow" "windowed" 0))
             (c (kline-find-reason recs "Flow" "continuation" 2)))
        (assert-true (and w c) "a flow K-line closes windowed and a continuation carries it on")
        (assert-equal (kl-get w "id") (kl-get c "continues") "continuing it")
        (assert-equal "flow" (kl-get c "kind") "as a flow K-line")
        (assert-equal (kl-jcs (kl-get w "activeAfter")) (kl-jcs (kl-get c "activeBefore")) "contiguous"))))
  ;; CESs that are not disjoint are refused
  (assert-equal '("y")
                (handler-case
                    (progn (reality-engine-lsp::machine-from-json
                            (reality-engine-lsp::parse-json
                             (format nil "{\"version\":\"1.0.0\",\"machine\":{\"name\":\"ND\",\"perceptualMapping\":{\"input\":{\"offset\":0,\"length\":1},\"output\":{\"offset\":1,\"length\":1}},\"sequences\":[{\"id\":\"one\",\"events\":[~a]},{\"id\":\"two\",\"events\":[~a]}]}}"
                                     (kl-ev "x" '(1) t '("y")) (kl-ev "y" '(1) t nil '(1)))))
                           :loaded)
                  (reality-engine-lsp::ces-not-disjoint (c) (reality-engine-lsp::ces-not-disjoint-events c)))
                "a next-active list into another CES is refused, naming the event")
  ;; reset, and the store across a restart
  (let* ((dir (format nil "~a/kline-store-~d/" (uiop:temporary-directory) (sb-posix:getpid)))
         (st (kline-state (list *kline-linear*) :dir dir)))
    (kline-step st '((0 . 1)))
    (kline-step st '((1 . 1)))
    (kline-step st '((0 . 1) (1 . 1)))
    (kline-step st '((0 . 1)))
    (let* ((lamport 5000)
           (tr (reality-engine-lsp::make-kline-tracker
                :instance "01a218ae-9950-76ed-aded-d4cf80228cf4" :capture t :tick (lambda () (incf lamport))
                :store (reality-engine-lsp::open-kline-store dir))))
      (reality-engine-lsp::kline-recover tr)
      (let ((recs (coerce (reality-engine-lsp::jget (reality-engine-lsp::kline-list tr nil nil nil 0 1000) "klines") 'list)))
        (assert-equal 2 (length recs) "the completed K-line survived and the open one was closed")
        (assert-equal "shutdown" (reality-engine-lsp::jstring (kline-find recs "Linear" "interrupted" 3) "reason" "")
                      "closed interrupted, reason shutdown"))
      (let* ((bundle (reality-engine-lsp::kline-export tr nil 0 nil))
             (header (reality-engine-lsp::parse-json (subseq bundle 0 (position #\Newline bundle)))))
        (assert-equal "re-kline-bundle/4" (kl-get header "format") "an export is a re-kline-bundle/4")
        (assert-equal 256 (kl-get header "controls" "klineMaxSpan") "its controls carry klineMaxSpan")))
    (uiop:delete-directory-tree (uiop:ensure-directory-pathname dir) :validate t))
  (let ((st (kline-state (list *kline-linear*))))
    (kline-step st '((0 . 1)))
    (reality-engine-lsp::reset-reality-state st)
    (assert-equal "reset" (reality-engine-lsp::jstring (kline-find (kline-records st) "Linear" "interrupted" 0) "reason" "")
                  "a reset closes it interrupted"))
  ;; The budget warning reaches /api/health through the store's cache
  ;; (SURFACE_SPEC "The K-line store", budget): cached by a budget check,
  ;; cleared once the segment is exported and evicted, naming its budget.
  (let* ((dir (format nil "~a/kline-warn-~d/" (uiop:temporary-directory) (sb-posix:getpid)))
         (store (reality-engine-lsp::open-kline-store dir))
         (controls (list :store-max-bytes 0)))
    (reality-engine-lsp::kstore-append store (list (reality-engine-lsp::obj "format" "re-kline/1" "id" "a:1"
                                                    "close" (reality-engine-lsp::obj "commit" 1))) "fp-a" 1)
    (reality-engine-lsp::kstore-append store (list (reality-engine-lsp::obj "format" "re-kline/1" "id" "a:2"
                                                    "close" (reality-engine-lsp::obj "commit" 2))) "fp-b" 2)
    (assert-true (null (reality-engine-lsp::kstore-cached-warnings store)) "no warning before a budget check")
    (reality-engine-lsp::kstore-enforce-budget store controls)
    (let ((w (reality-engine-lsp::kstore-cached-warnings store)))
      (assert-true (and (= 1 (length w)) (eql 0 (search "klineStoreMaxBytes reached" (first w))))
                   "a sealed, unexported segment over budget is kept and warned about"))
    (dolist (seg (reality-engine-lsp::kstore-segments store)) (setf (reality-engine-lsp::kseg-exported seg) t))
    (reality-engine-lsp::kstore-enforce-budget store controls)
    (assert-true (null (reality-engine-lsp::kstore-cached-warnings store)) "exported and evicted, the warning clears")
    (let ((pe (reality-engine-lsp::open-kline-store (format nil "~ape/" dir))))
      (reality-engine-lsp::kstore-append pe (list (reality-engine-lsp::obj "format" "re-isre-composition/1"
                                                 "re" (reality-engine-lsp::obj "commit" 1))) "f1" 1)
      (reality-engine-lsp::kstore-append pe (list (reality-engine-lsp::obj "format" "re-isre-composition/1"
                                                 "re" (reality-engine-lsp::obj "commit" 2))) "f2" 2)
      (reality-engine-lsp::kstore-enforce-budget pe (list :store-max-bytes 0 :budget-name "isreStoreMaxBytes"))
      (assert-true (eql 0 (search "isreStoreMaxBytes reached" (first (reality-engine-lsp::kstore-cached-warnings pe))))
                   "the composition store names its own budget"))
    ;; Opening a store reads nothing; its first use does (owner ruling
    ;; 2026-12-02, SURFACE_SPEC "The K-line store", loading on demand).
    (let ((again (reality-engine-lsp::open-kline-store dir)))
      (assert-true (not (reality-engine-lsp::kstore-loaded again)) "opening a store reads none of it")
      (assert-true (plusp (length (reality-engine-lsp::kstore-metas again)))
                   "its first use reads it: the records are there")
      (assert-true (reality-engine-lsp::kstore-loaded again) "and it is loaded from then on"))
    (let ((tr (reality-engine-lsp::make-kline-tracker
               :instance "01a218ae-9950-76ed-aded-d4cf80228cf4" :tick (lambda () 1)
               :store (reality-engine-lsp::open-kline-store dir))))
      (reality-engine-lsp::kline-start-capture-on-demand tr)
      (assert-true (reality-engine-lsp::klt-capture tr) "capture on at boot reports on")
      (assert-true (not (reality-engine-lsp::kstore-loaded (reality-engine-lsp::klt-store tr)))
                   "and has read no part of the store"))
    (uiop:delete-directory-tree (pathname dir) :validate t)))
