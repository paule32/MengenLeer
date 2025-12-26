;; ----------------------------------------------------------
;; Datei:  trans4.lisp
;; Author: Jens Kallup - paule32.jk
;;         (c) 2025 kallup non-profit
;; ----------------------------------------------------------
(defun measure-step (m &key (reset 5))
  "One step that strictly decreases the CNF ordinal measure."
  (let ((m (ord-normalize m)))
    (cond
      ((ord-zero-p m) m)
      ;; if successor: decrement finite tail
      ((ord-successor-p m)
       (ord-pred m))
      ;; if limit: move to a smaller element via fundamental sequence
      (t
       ;; jump to FS(m, reset) for a visible decrease
       (ord-fund-seq m reset)))))

(defun run-process-cnf (start &key (reset 5) (max-steps 80))
  (loop with m = (ord-normalize start)
        for i from 0 below max-steps
        do (format t "~3d: ~a~%" i (ord-show m))
        when (ord-zero-p m)
          do (format t "STOP (terminiert)~%") (return t)
        do (setf m (measure-step m :reset reset))
        finally (format t "Abbruch: max-steps erreicht (Demo-Limit).~%")
                (return nil)))

;; Beispiel 1: ω^2
(run-process-cnf '((2 1)) :reset 5 :max-steps 40)

;; Beispiel 2: ω^2 + ω*3 + 5
(run-process-cnf '((2 1) (1 3) (0 5)) :reset 7 :max-steps 60)

;; Beispiel 3: ω*2 (also ω^1*2)
(run-process-cnf '((1 2)) :reset 10 :max-steps 40)
