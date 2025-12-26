;; ----------------------------------------------------------
;; Datei:  trans2.lisp
;; Author: Jens Kallup - paule32.jk
;;         (c) 2025 kallup non-profit
;;
;; Ordinale bis ω*K + N  (K,N >= 0)
;; α = o(K,N) bedeutet: ω*K + N
;;
;; starten auf der Konsole mit: trans2.bat
;; ----------------------------------------------------------

(defstruct (ord (:constructor o (k n)))
  (k 0 :type (integer 0 *))
  (n 0 :type (integer 0 *)))

(defun ord= (a b)
  (and (= (ord-k a) (ord-k b))
       (= (ord-n a) (ord-n b))))

(defun ord< (a b)
  (or (< (ord-k a) (ord-k b))
      (and (= (ord-k a) (ord-k b))
           (< (ord-n a) (ord-n b)))))

(defun show (a)
  "Pretty-print ω*K + N."
  (format nil "ω*~d + ~d" (ord-k a) (ord-n a)))

;; ----------------------------------------------------------
;; Nachfolger und Grenzsprung (Limit)
;; ----------------------------------------------------------
(defun succ (a)
  "Ordinal successor: α -> α+1"
  (o (ord-k a) (1+ (ord-n a))))

(defun to-next-limit (a)
  "Grenzschritt: ω*K + n  ->  ω*(K+1).
   (anschaulich: nach allen ω*K+n kommt ω*(K+1))"
  (o (1+ (ord-k a)) 0))

;; ----------------------------------------------------------
;; Transfinite Rekursion (Schema)
;; F wird definiert über:
;;   F(0)       = base-value
;;   F(α+1)     = succ-fn(F(α))
;;   F(ω*(K+1)) = limit-fn(K, {F(ω*K+n) | n in N})
;; In unserem Modell ist ω*(K+1) genau o(K+1,0).
;;
;; Definiert F(alpha) mittels Basis-/Nachfolger-/Grenzfall
;; für Ordinale o(K,N).
;; Ergebnis kann beliebiger Lisp-Wert sein.
;; ----------------------------------------------------------
(defun transfinite-rec (alpha base-value succ-fn limit-fn)
    (labels ((F (a)
        (cond
        ;; Basis: 0
        ((and (= (ord-k a) 0) (= (ord-n a) 0))
        base-value)

        ;; Nachfolgerfall: K gleich, N>0 => o(K,N) = succ(o(K,N-1))
        ((> (ord-n a) 0)
        (funcall succ-fn (F (o (ord-k a) (1- (ord-n a))))))

        ;; Grenzfall: o(K,0) mit K>0 ist "Limit" (ω*K)
        (t  ;; Wir nähern ω*K über die Folge ω*(K-1)+n für n=0..B
            ;; (B ist ein endlicher "Anschauungs"-Bound)
            (let* ((k (ord-k a))
            (prev-k (1- k))
            (bound 10) ;; nur für Demonstration des Durchschnitts
            (approx (loop for n from 0 to bound
            collect (F (o prev-k n)))))
            (funcall limit-fn prev-k approx))))))
        (F alpha)))

;; ----------------------------------------------------------
;; Beispiel A: "Identität" f(α)=α (als Demonstration)
;; Wir lassen die Rekursion NICHT direkt α zurückgeben,
;; sondern konstruieren eine neue ord, die Schritt für
;; Schritt wächst.
;; Grenzfall nimmt als "sup" einfach ω*(K+1) an (in unserem
;; Modell).
;; ----------------------------------------------------------
(defun f-id (alpha)
    (transfinite-rec
        alpha
        (o 0 0)
        (lambda (x) (succ x))
        (lambda (prev-k approx-values)
        ;; --------------------------------------------------
        ;; approx-values sind F(o(prev-k,n)) für n=0..bound
        ;; Der echte Grenzwert wäre ω*(prev-k+1).
        ;; Wir geben das direkt zurück:
        ;; --------------------------------------------------
    (declare (ignore approx-values))
    (o (1+ prev-k) 0))))

;; ----------------------------------------------------------
;; Beispiel B (Informatik): Terminierung über Ordinalmaß
;; Wir simulieren einen Prozess, dessen Maß in o(K,N) strikt
;; füllt:
;; - Wenn N>0: N--
;; - Wenn N=0 und K>0: K-- und N wird auf eine feste Zahl
;;   gesetzt
;; Das ist ein typisches "Ranking Function"-Muster.
;; ----------------------------------------------------------
(defun step-measure (m &key (reset 5))
    (cond
        ((> (ord-n m) 0) (o (ord-k m) (1- (ord-n m))))
        ((> (ord-k m) 0) (o (1- (ord-k m)) reset))
        (t m)))

(defun run-process (start &key (reset 5) (max-steps 200))
    (loop with m = start
        for i from 0 below max-steps
        do (format t "~3d: ~a~%" i (show m))
        when (ord= m (o 0 0))
        do (format t "STOP (terminiert)~%") (return t)
        do (setf m (step-measure m :reset reset))
        finally (format t "Abbruch: max-steps erreicht (Demo-Limit).~%")
    (return nil)))

;; ----------------------------------------------------------
;; Kleine Demo-Helfer
;; ----------------------------------------------------------
(defun demo ()
    (format t "=== Transfinite Rekursion: f-id ===~%")
    (dolist (a (list (o 0 7) (o 1 0) (o 1 3) (o 2 0)))
        (format t "f-id(~a) = ~a~%" (show a) (show (f-id a))))
        (format t "~%=== Terminierung via Ordinalmaß ===~%")
    (run-process (o 2 0) :reset 5 :max-steps 60))

(demo)

;;(show (succ (o 1 0)))          ;; ω -> ω+1
;;(show (to-next-limit (o 1 999))) ;; ω+999 -> ω*2 (Grenzsprung)
;;(show (f-id (o 1 3)))          ;; f(ω+3) = ω+3
;;(run-process (o 2 0) :reset 5 :max-steps 80)

;; ----------------------------------------------------------
;; Ende der Datei.
;; ----------------------------------------------------------
