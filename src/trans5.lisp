;; ----------------------------------------------------------
;; Datei:  trans5.lisp
;; Author: Jens Kallup - paule32.jk
;;         (c) 2025 kallup non-profit
;; ----------------------------------------------------------

;; ----------------------------------------------------------
;; Toy State Machine + Ordinal measure: M = ω^2*a + ω*b + c
;; Requires CNF helpers: ord-normalize, ord-show, ord<, ord=
;; ----------------------------------------------------------
(defstruct (st (:constructor st (a b c)))
  (a 0 :type (integer 0 *))
  (b 0 :type (integer 0 *))
  (c 0 :type (integer 0 *)))

(defun st-show (s)
  (format nil "(a=~d b=~d c=~d)" (st-a s) (st-b s) (st-c s)))

(defun st-done-p (s)
  (and (= (st-a s) 0) (= (st-b s) 0) (= (st-c s) 0)))

(defun state->measure (s)
  "Return CNF ordinal ω^2*a + ω*b + c as list of (exp coeff)."
  (let ((terms nil))
    (when (> (st-a s) 0) (push (list 2 (st-a s)) terms))
    (when (> (st-b s) 0) (push (list 1 (st-b s)) terms))
    (when (> (st-c s) 0) (push (list 0 (st-c s)) terms))
    (ord-normalize (nreverse terms))))

(defun step-state (s &key (b-reset 3) (c-reset 4))
  "One transition. Think of it as a 3-level nested loop with resets."
  (cond
    ((> (st-c s) 0)
     (st (st-a s) (st-b s) (1- (st-c s))))
    ((> (st-b s) 0)
     (st (st-a s) (1- (st-b s)) c-reset))
    ((> (st-a s) 0)
     (st (1- (st-a s)) b-reset c-reset))
    (t
     s)))

(defun run-toy (start &key (b-reset 3) (c-reset 4) (max-steps 200) (check t))
  "Run the toy machine, log state + measure, optionally check strict decrease."
  (loop with s = start
        with m = (state->measure start)
        for i from 0 below max-steps
        do (format t "~3d: ~a   M=~a~%"
                   i (st-show s) (ord-show m))
        when (st-done-p s)
          do (format t "STOP (terminiert)~%") (return t)
        do (let* ((s2 (step-state s :b-reset b-reset :c-reset c-reset))
                  (m2 (state->measure s2)))
             (when check
               ;; strict decrease: m2 < m
               (unless (ord< m2 m)
                 (error "Measure did not decrease! ~a -> ~a, M: ~a -> ~a"
                        (st-show s) (st-show s2) (ord-show m) (ord-show m2))))
             (setf s s2
                   m m2))
        finally
          (format t "Abbruch: max-steps erreicht (Demo-Limit).~%")
          (return nil)))

(run-toy (st 1 2 3) :b-reset 2 :c-reset 3 :max-steps 80)
(run-toy (st 2 1 0) :b-reset 3 :c-reset 4 :max-steps 120)
