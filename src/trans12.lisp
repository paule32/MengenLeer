;; ------------------------------------------------------------
;; Datei:  trans12.lisp
;; Author: Jens Kallup - paule32.jk
;;         (c) 2025 kallup non-profit
;; ------------------------------------------------------------
(defstruct (stats (:constructor stats0 ()))
  (inner-total 0 :type (integer 0 *))
  (middle-total 0 :type (integer 0 *))
  (outer-total 0 :type (integer 0 *))
  (steps 0 :type (integer 0 *)))

(defun stats-update (st e)
  (incf (stats-steps st))
  (cond
    ((null e) st)
    ((= e 0) (incf (stats-inner-total st)))
    ((= e 1) (incf (stats-middle-total st)))
    ((= e 2) (incf (stats-outer-total st))))
  st)

(defun print-stats (st)
  (format t "~%=== Statistik ===~%")
  (format t "steps:        ~d~%" (stats-steps st))
  (format t "INNER total:  ~d~%" (stats-inner-total st))
  (format t "MIDDLE total: ~d~%" (stats-middle-total st))
  (format t "OUTER total:  ~d~%" (stats-outer-total st)))

(defun tag-keep-p (tag &key (only-middle-outer nil) (keep-init t))
  (cond
    ((string= tag "[INIT]") keep-init)
    (only-middle-outer (or (string= tag "[MIDDLE]") (string= tag "[OUTER]")))
    (t t)))

(defun run-toy-table (start &key (b-reset 3) (c-reset 4) (max-steps 200)
                         (check t)
                         (only-middle-outer nil)
                         (keep-init t)
                         (show-stats t))
  (print-trace-header)
  (loop with s = start
        with m = (state->measure start)
        with ct = (ctrs 0 0 0)
        with st = (stats0)
        for i from 0 below max-steps
        do (when (tag-keep-p "[INIT]" :only-middle-outer only-middle-outer :keep-init keep-init)
             (print-trace-row i "[INIT]" s ct m))
        when (st-done-p s)
          do (format t "STOP (terminiert)~%")
             (when show-stats (print-stats st))
             (return t)
        do (let* ((s2 (step-state s :b-reset b-reset :c-reset c-reset))
                  (m2 (state->measure s2))
                  (e  (cnf-loop-level m m2))
                  (tag (loop-tag m m2)))
             ;; update running counters (since-last) + totals
             (counters-update ct e)
             (stats-update st e)

             (when check
               (unless (ord< m2 m)
                 (error "Measure did not decrease! ~a -> ~a, M: ~a -> ~a"
                        (st-show s) (st-show s2) (ord-show m) (ord-show m2))))

             ;; print row if tag matches filter
             (when (tag-keep-p tag :only-middle-outer only-middle-outer :keep-init keep-init)
               (print-trace-row (1+ i) tag s2 ct m2))

             (setf s s2
                   m m2))
        finally
          (format t "Abbruch: max-steps erreicht (Demo-Limit).~%")
          (when show-stats (print-stats st))
          (return nil)))

(run-toy-table (st 1 2 3) :b-reset 2 :c-reset 3 :max-steps 80
               :only-middle-outer nil :show-stats t)

;;(run-toy-table (st 1 2 3) :b-reset 2 :c-reset 3 :max-steps 200
;;               :only-middle-outer t :keep-init t :show-stats t)

;;(run-toy-table (st 2 3 0) :b-reset 3 :c-reset 4 :max-steps 400
;;               :only-middle-outer t :keep-init nil :show-stats t)
