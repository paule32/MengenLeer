;; ------------------------------------------------------------
;; Datei:  trans9.lisp
;; Author: Jens Kallup - paule32.jk
;;         (c) 2025 kallup non-profit
;; ------------------------------------------------------------
(defun loop-tag (old new)
  "Gibt ein kurzes Tag zurück, je nachdem welcher Term gefallen ist."
  (let ((e (cnf-loop-level old new)))
    (cond
      ((null e) "[?]")
      ((= e 0) "[INNER]")
      ((= e 1) "[MIDDLE]")
      ((= e 2) "[OUTER]")
      (t (format nil "[OMEGA^~d]" e)))))

(defun explain-loop-step (old new)
  (let ((e (cnf-loop-level old new)))
    (cond
      ((null e) "kein Loop-Fortschritt")
      ((= e 0) "inner loop: c--")
      ((= e 1) "middle loop: b--, c reset")
      ((= e 2) "outer loop: a--, b/c reset")
      (t (format nil "loop level ω^~d fällt" e)))))

(defun explain-step (s s2 m m2)
  (format nil "~a ~a | Δstate: ~a | M: ~a → ~a"
          (loop-tag m m2)
          (explain-loop-step m m2)
          (explain-state-delta s s2)
          (ord-show m)
          (ord-show m2)))

(run-toy (st 1 2 3) :b-reset 2 :c-reset 3 :max-steps 80 :show-diff t)
