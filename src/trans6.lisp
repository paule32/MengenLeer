;; ------------------------------------------------------------
;; Datei:  trans6.lisp
;; Author: Jens Kallup - paule32.jk
;;         (c) 2025 kallup non-profit
;; ------------------------------------------------------------

;; ------------------------------------------------------------
;; CNF diff / Erklärung: welches "Gewicht" (ω^e) ist gefallen?
;; Erwartet normalisierte CNF-Listen: ((e c) ...)
;; ------------------------------------------------------------

(defun cnf-get (cnf exp)
  "Coeff zu exp, oder 0 wenn nicht vorhanden."
  (let ((t (find exp cnf :key #'first :test #'=)))
    (if t (second t) 0)))

(defun cnf-leading-exp (cnf)
  (if (null cnf) -1 (caar cnf)))

(defun cnf-diff-explain (old new)
  "Erklärt die erste maßgebliche Änderung von OLD -> NEW (CNF)."
  (let* ((old (ord-normalize old))
         (new (ord-normalize new))
         (maxe (max (cnf-leading-exp old) (cnf-leading-exp new))))
    (labels ((name-exp (e)
               (case e
                 (0 "endlich")
                 (1 "ω")
                 (2 "ω²")
                 (t (format nil "ω^~d" e)))))
      (loop for e from maxe downto 0 do
        (let ((co (cnf-get old e))
              (cn (cnf-get new e)))
          (when (/= co cn)
            (cond
              ((< cn co)
               (return (format nil "~a-Term: Koeffizient ~d → ~d (fällt)"
                               (name-exp e) co cn)))
              (t
               (return (format nil "~a-Term: Koeffizient ~d → ~d (steigt; sollte bei Ranking nicht passieren)"
                               (name-exp e) co cn)))))))
      ;; Falls alle Koeffizienten gleich sind:
      (if (ord= old new)
          "keine Änderung"
          "Änderung nicht erkannt (unerwartet)"))))

(defun run-toy
    (start &key (b-reset 3)
    (c-reset 4) (max-steps 200)
    (check t) (show-diff t))
  "Run the toy machine, log state + measure, and CNF-diff per step."
  (loop with s = start
        with m = (state->measure start)
        for i from 0 below max-steps
        do (format t "~3d: ~a   M=~a~%"
                   i (st-show s) (ord-show m))
        when (st-done-p s)
          do (format t "STOP (terminiert)~%") (return t)
        do (let* ((s2 (step-state s :b-reset b-reset :c-reset c-reset))
                  (m2 (state->measure s2)))
             (when show-diff
               (format t "     Δ: ~a~%"
                       (cnf-diff-explain m m2)))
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
(run-toy (st 2 1 0) :b-reset 3 :c-reset 4 :max-steps 120 :show-diff t)
