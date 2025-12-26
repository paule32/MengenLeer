;; ------------------------------------------------------------
;; Datei:  trans11.lisp
;; Author: Jens Kallup - paule32.jk
;;         (c) 2025 kallup non-profit
;; ------------------------------------------------------------
(defun pad (s width)
  "Right-pad string S to WIDTH."
  (let ((s (princ-to-string s)))
    (if (>= (length s) width)
        (subseq s 0 width)
        (concatenate 'string s (make-string (- width (length s)) :initial-element #\Space)))))

(defun fmt-row (cols widths)
  (with-output-to-string (out)
    (loop for c in cols
          for w in widths
          do (princ (pad c w) out)
             (princ " " out))))

(defun print-trace-header ()
  (let ((widths '(5 9 14 24 32)))
    (format t "~a~%"
            (fmt-row '("step" "tag" "state(a b c)" "counters(i m o)" "measure M") widths))
    (format t "~a~%"
            (make-string (+ (apply #'+ widths) (1- (length widths))) :initial-element #\-))))

(defun print-trace-row (i tag s ct m)
  (let* ((widths '(5 9 14 24 32))
         (state (format nil "~d ~d ~d" (st-a s) (st-b s) (st-c s)))
         (cnt   (format nil "~d ~d ~d" (counters-inner ct) (counters-middle ct) (counters-outer ct)))
         (meas  (ord-show m)))
    (format t "~a~%"
            (fmt-row (list (princ-to-string i) tag state cnt meas) widths))))

(defun run-toy-table (start &key (b-reset 3) (c-reset 4) (max-steps 200) (check t))
  (print-trace-header)
  (loop with s = start
        with m = (state->measure start)
        with ct = (ctrs 0 0 0)
        for i from 0 below max-steps
        do (print-trace-row i "[INIT]" s ct m)
        when (st-done-p s)
          do (format t "STOP (terminiert)~%") (return t)
        do (let* ((s2 (step-state s :b-reset b-reset :c-reset c-reset))
                  (m2 (state->measure s2))
                  (e  (cnf-loop-level m m2))
                  (tag (loop-tag m m2)))
             (counters-update ct e)
             (when check
               (unless (ord< m2 m)
                 (error "Measure did not decrease! ~a -> ~a, M: ~a -> ~a"
                        (st-show s) (st-show s2) (ord-show m) (ord-show m2))))
             ;; print next row with the transition tag
             (print-trace-row (1+ i) tag s2 ct m2)
             (setf s s2
                   m m2))
        finally (format t "Abbruch: max-steps erreicht (Demo-Limit).~%")
                (return nil)))

(run-toy-table (st 1 2 3) :b-reset 2 :c-reset 3 :max-steps 80)
