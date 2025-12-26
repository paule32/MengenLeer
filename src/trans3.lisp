;; ----------------------------------------------------------
;; Datei:  trans3.lisp
;; Author: Jens Kallup - paule32.jk
;;         (c) 2025 kallup non-profit
;; ----------------------------------------------------------

;; ----------------------------------------------------------
;; Ordinale < ω^ω in Cantor-Normalform (CNF)
;; ordinal := Liste von (exp coeff)
;;
;; exp,coeff == IN Objekte
;; NIL       == 0.
;; ----------------------------------------------------------
(defun make-term (e c) (list e c))
(defun term-exp   (term) (if (consp term) (first  term) term))
(defun term-coeff (term) (if (consp term) (second term) term))

(defun ord-zero-p (a) (null a))

;; ----------------------------------------------------------
;; Remove zero coefficients, merge equal exponents (should
;; not happen often), keep strictly descending exponents.
;; ----------------------------------------------------------
(defun ord-normalize (a)
    (let ((filtered (remove-if (lambda (term) (zerop (term-coeff term))) a)))
    (labels ((ins (term acc)
    (cond
        ((null acc) (list t))
        ((> (term-exp term) (term-exp (car acc)))
            (cons term acc))
            ((= (term-exp term) (term-exp (car acc)))
            (let* ((e (term-exp term))
                (c (+ (term-coeff term) (term-coeff (car acc)))))
                (cons (make-term e c) (cdr acc))))
        (t (cons (car acc) (ins term (cdr acc)))))))
        (reduce #'ins filtered :initial-value nil :from-end t))))

(defun ord-show (a)
    (if (ord-zero-p a) "0"
        (with-output-to-string (s)
        (loop for (e c) in a
            for firstp = t then nil
            do (unless firstp (princ " + " s))
            (cond
                ((= e 0) (format s "~d" c))
                ((= c 1) (format s "ω^~d" e))
        (t (format s "ω^~d*~d" e c)))))))

(defun ord< (a b)
  "Lexicographic compare on CNF terms."
  (labels ((cmp (x y)
             (cond
               ((and (null x) (null y)) nil)
               ((null x) (not (null y))) ; 0 < positive
               ((null y) nil)
               (t (destructuring-bind (ex cx) (car x)
                    (destructuring-bind (ey cy) (car y)
                      (cond
                        ((< ex ey) t)
                        ((> ex ey) nil)
                        ((< cx cy) t)
                        ((> cx cy) nil)
                        (t (cmp (cdr x) (cdr y))))))))))
    (cmp a b)))

(defun ord= (a b)
  (equal (ord-normalize a) (ord-normalize b)))

(defun ord-successor-p (x)
  (and (numberp x)
       (= x 0)))

(defun ord-succ (a)
  "α -> α+1"
  (cond
    ((ord-zero-p a) (list (make-term 0 1)))
    ((ord-successor-p a)
     (let* ((last (car (last a)))
            (prefix (butlast a))
            (n (term-coeff last)))
       (ord-normalize (append prefix (list (make-term 0 (1+ n)))))))
    (t
     ;; limit ordinal: add finite 1 at end
     (ord-normalize (append a (list (make-term 0 1)))))))

(defun ord-pred (a)
  "Predecessor for successor ordinals only."
  (unless (ord-successor-p a)
    (error "ord-pred only defined for successor ordinals."))
  (let* ((last (car (last a)))
         (prefix (butlast a))
         (n (term-coeff last)))
    (cond
      ((> n 1) (ord-normalize (append prefix (list (make-term 0 (1- n))))))
      (t (ord-normalize prefix)))))

;; ----------------------------------------------------------
;; Fundamental sequence (approximation for limit ordinals)
;; Works well (anschaulich) for ordinals like ω^k, ω^k*c,
;; and sums.
;; We define FS(λ, n) < λ and FS(λ, n) increases with n.
;; ----------------------------------------------------------
(defun ord-fund-seq (lam n)
  "Return the n-th element of a fundamental sequence for a LIMIT ordinal lam.
   Only intended for demo, for ordinals < ω^ω."
  (when (ord-successor-p lam)
    (error "ord-fund-seq expects a limit ordinal, got successor: ~a" (ord-show lam)))
  (when (ord-zero-p lam)
    (error "ord-fund-seq expects nonzero limit ordinal."))

  (let* ((terms (ord-normalize lam))
         (last (car (last terms)))
         (prefix (butlast terms))
         (e (term-exp last))
         (c (term-coeff last)))
    (cond
      ;; If last exponent is 0, it'd be successor, excluded above.
      ((= e 1)
       ;; λ = prefix + ω^1*c
       ;; FS: prefix + ω*(c-1) + n
       (ord-normalize
        (append prefix
                (if (> c 1) (list (make-term 1 (1- c))) nil)
                (if (> n 0) (list (make-term 0 n)) nil))))
      (t
       ;; e >= 2
       ;; λ = prefix + ω^e*c
       ;; FS: prefix + ω^e*(c-1) + ω^(e-1)*n
       (ord-normalize
        (append prefix
                (if (> c 1) (list (make-term e (1- c))) nil)
                (if (> n 0) (list (make-term (1- e) n)) nil)))))))

(defun ord-limit-p (a)
  (and (not (ord-zero-p a))
       (not (ord-successor-p a))))

;; ----------------------------------------------------------
;; Transfinite recursion driver for CNF ordinals (demo)
;; F(0)=base, F(α+1)=succfn(F(α)), F(λ)=limitfn({F(FS(λ,n))})
;; ----------------------------------------------------------
(defun transfinite-rec-cnf (alpha base succfn limitfn &key (bound 10))
  (labels ((F (a)
             (cond
               ((ord-zero-p a) base)
               ((ord-successor-p a)
                (funcall succfn (F (ord-pred a))))
               (t
                (let ((approx (loop for n from 0 to bound
                                    collect (F (ord-fund-seq a n)))))
                  (funcall limitfn a approx))))))
    (F (ord-normalize alpha))))

;; ----------------------------------------------------------
;; Demo-Funktion ...
;; ----------------------------------------------------------
(defun f-id-cnf (alpha)
  (transfinite-rec-cnf
   alpha
   nil
   (lambda (x) (ord-succ x))
   (lambda (lam approx)
     (declare (ignore approx))
     lam)
   :bound 12))
 
(ord-show (f-id-cnf '((2 1))))              ;; ω^2
(ord-show (f-id-cnf '((2 1) (1 3) (0 5))))  ;; ω^2 + ω*3 + 5
(ord-show (f-id-cnf '((1 1) (0 7))))        ;; ω + 7
