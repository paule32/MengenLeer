;; ------------------------------------------------------------
;; Datei:  trans7.lisp
;; Author: Jens Kallup - paule32.jk
;;         (c) 2025 kallup non-profit
;; ------------------------------------------------------------

(defun cnf-loop-level (old new)
  "Gibt den höchsten Exponenten zurück, bei dem der Koeffizient gefallen ist.
   0 => inner loop (endlich), 1 => middle loop (ω), 2 => outer loop (ω²), ..."
  (let* ((old (ord-normalize old))
         (new (ord-normalize new))
         (maxe (max (cnf-leading-exp old) (cnf-leading-exp new))))
    (loop for e from maxe downto 0
          for co = (cnf-get old e)
          for cn = (cnf-get new e)
          when (< cn co) do (return e)
          finally (return nil))))

(defun explain-loop-step (old new)
  "Gibt eine anschauliche Erklärung, welcher Loop-Level gerade 'tickt'."
  (let ((e (cnf-loop-level old new)))
    (cond
      ((null e) "kein Loop-Fortschritt erkannt")
      ((= e 0)
       (format nil "inner loop: c--  (endlich fällt)"))
      ((= e 1)
       (format nil "middle loop: b-- und c wird reset  (ω fällt)"))
      ((= e 2)
       (format nil "outer loop: a-- und b,c werden reset  (ω² fällt)"))
      (t
       (format nil "loop level ω^~d fällt" e)))))

;;(format t "     Δ: ~a~%" (cnf-diff-explain m m2))
;;(format t "     Δ: ~a~%" (explain-loop-step m m2))

(run-toy (st 1 2 3) :b-reset 2 :c-reset 3 :max-steps 80 :show-diff t)
