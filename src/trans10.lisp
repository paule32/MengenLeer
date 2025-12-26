;; ------------------------------------------------------------
;; Datei:  trans10.lisp
;; Author: Jens Kallup - paule32.jk
;;         (c) 2025 kallup non-profit
;; ------------------------------------------------------------
(defstruct (counters (:constructor ctrs (inner middle outer)))
  (inner 0 :type (integer 0 *))
  (middle 0 :type (integer 0 *))
  (outer 0 :type (integer 0 *)))

(defun counters-update (ct e)
  "e ist der Exponent, der gefallen ist: 0=INNER, 1=MIDDLE, 2=OUTER, ..."
  (cond
    ((null e) ct)
    ((= e 0)
     (setf (counters-inner ct) (1+ (counters-inner ct)))
     ct)
    ((= e 1)
     (setf (counters-middle ct) (1+ (counters-middle ct))
           (counters-inner ct) 0)
     ct)
    ((= e 2)
     (setf (counters-outer ct) (1+ (counters-outer ct))
           (counters-middle ct) 0
           (counters-inner ct) 0)
     ct)
    (t
     ;; Für höhere Ebenen: setz alles darunter zurück (anschaulich)
     (setf (counters-inner ct) 0
           (counters-middle ct) 0)
     ct)))

(defun counters-show (ct)
  (format nil "cnt(inner=~d middle=~d outer=~d)"
          (counters-inner ct) (counters-middle ct) (counters-outer ct)))

(defun explain-step (s s2 m m2 ct)
  (let* ((e (cnf-loop-level m m2))
         (tag (loop-tag m m2)))
    (counters-update ct e)
    (format nil "~a ~a | ~a | Δstate: ~a | M: ~a → ~a"
            tag
            (explain-loop-step m m2)
            (counters-show ct)
            (explain-state-delta s s2)
            (ord-show m)
            (ord-show m2))))

(defun run-toy (start &key (b-reset 3) (c-reset 4) (max-steps 200)
                         (check t) (show-diff t))
  (loop with s = start
        with m = (state->measure start)
        with ct = (ctrs 0 0 0)
        for i from 0 below max-steps
        do (format t "~3d: ~a   M=~a~%"
                   i (st-show s) (ord-show m))
        when (st-done-p s)
          do (format t "STOP (terminiert)~%") (return t)
        do (let* ((s2 (step-state s :b-reset b-reset :c-reset c-reset))
                  (m2 (state->measure s2)))
             (when show-diff
               (format t "     -> ~a~%"
                       (explain-step s s2 m m2 ct)))
             (when check
               (unless (ord< m2 m)
                 (error "Measure did not decrease! ~a -> ~a, M: ~a -> ~a"
                        (st-show s) (st-show s2) (ord-show m) (ord-show m2))))
             (setf s s2
                   m m2))
        finally
          (format t "Abbruch: max-steps erreicht (Demo-Limit).~%")
          (return nil)))

(run-toy (st 1 2 3) :b-reset 2 :c-reset 3 :max-steps 80 :show-diff t)
