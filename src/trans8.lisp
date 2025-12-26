;; ------------------------------------------------------------
;; Datei:  trans8.lisp
;; Author: Jens Kallup - paule32.jk
;;         (c) 2025 kallup non-profit
;; ------------------------------------------------------------
(defun explain-state-delta (s s2 &key (b-reset nil) (c-reset nil))
  "Erklärt die Zustandsänderung s -> s2 als Text."
  (let ((da (- (st-a s2) (st-a s)))
        (db (- (st-b s2) (st-b s)))
        (dc (- (st-c s2) (st-c s))))
    (labels ((fmt-change (name from to)
               (format nil "~a: ~d→~d" name from to)))
      (cond
        ;; inner loop: c--
        ((and (= da 0) (= db 0) (= dc -1))
         (format nil "~a"
                 (fmt-change "c" (st-c s) (st-c s2))))

        ;; middle loop: b-- and c reset
        ((and (= da 0) (= db -1) (>= dc 0) (= (st-c s) 0))
         (format nil "~a, ~a"
                 (fmt-change "b" (st-b s) (st-b s2))
                 (fmt-change "c" (st-c s) (st-c s2))))

        ;; outer loop: a-- and b,c reset
        ((and (= da -1) (>= db 0) (>= dc 0) (= (st-b s) 0) (= (st-c s) 0))
         (format nil "~a, ~a, ~a"
                 (fmt-change "a" (st-a s) (st-a s2))
                 (fmt-change "b" (st-b s) (st-b s2))
                 (fmt-change "c" (st-c s) (st-c s2))))

        ;; fallback
        (t
         (format nil "a: ~d→~d, b: ~d→~d, c: ~d→~d"
                 (st-a s) (st-a s2) (st-b s) (st-b s2) (st-c s) (st-c s2)))))))

(defun explain-step (s s2 m m2)
  (format nil "~a | Δstate: ~a | ΔM: ~a"
          (explain-loop-step m m2)
          (explain-state-delta s s2)
          (ord-show m2)))

(defun run-toy (start &key (b-reset 3) (c-reset 4) (max-steps 200)
                         (check t) (show-diff t))
  "Run the toy machine, log state + measure, and explain each step."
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
               (format t "     -> ~a~%"
                       (explain-step s s2 m m2)))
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
