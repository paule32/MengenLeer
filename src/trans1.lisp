;; ----------------------------------------------------------
;; Datei:  trans1.lisp
;; Author: Jens Kallup - paule32.jk
;;         (c) 2025 kallup non-profit
;;
;; starten auf der Konsole mit: trans1.bat
;; ----------------------------------------------------------

;; ----------------------------------------------------------
;; wir wollen unser eigenes STEP (CL/SBCL benutzen es üblich
;; für Debug-Zwecke). Ist vieleicht etwas unsauber, aber wir
;; wollen ja nicht Debugen ...
;; ----------------------------------------------------------
(defpackage :mengenleer
    (:use :cl)
    (:shadow :step))
(in-package :mengenleer)

;; ----------------------------------------------------------
;; Ordinal o(K,N) = ω*K + N
;; ----------------------------------------------------------
(defstruct ord k n)

(defun ord< (a b)
    (or (< (ord-k a) (ord-k b))
        (and (= (ord-k a) (ord-k b))
            (< (ord-n a) (ord-n b)))))

(defun succ (a)
    (make-ord :k (ord-k a) :n (+ 1 (ord-n a))))

;; ----------------------------------------------------------
;; Begrenzung, um den nächsten w-Block zu erreichen: w*(K+n)
;; ----------------------------------------------------------
(defun to-next-limit (a)
    (make-ord :k (+ 1 (ord-k a)) :n 0))

;; ----------------------------------------------------------
;; Darstellung - pretty printing ~a -> neue Zeile.
;; ----------------------------------------------------------
(defun show (a)
    (format nil "ω*~a + ~a" (ord-k a) (ord-n a)))

;; ----------------------------------------------------------
;; Transfinite Rekursion (in diesem Modell Identität)
;; ----------------------------------------------------------
(defun f (a) a)

;; ----------------------------------------------------------
;; Termination demo: abzählend N; wenn N=0, heraufzählen K
;; und N zurücksetzen auf 5
;; ----------------------------------------------------------
(defun step (a)
    (cond ((> (ord-n a) 0)
        (make-ord :k (ord-k a) :n (- (ord-n a) 1)))
        ((> (ord-k a) 0)
            (format t "<-- Sprung~%")
        (make-ord :k (- (ord-k a) 1) :n 5))
        (t a)))

(defun run (a)
    (format t "~a  " (show a))
    (if (and (= (ord-k a) 0) (= (ord-n a) 0))
        (format t "STOP~%")
        (run (step a))))

(show (succ (make-ord :k 1 :n 0)))            ;; ω -> ω+1
(show (to-next-limit (make-ord :k 1 :n 999))) ;; ω+999 -> ω*2

;; ----------------------------------------------------------
;; Terminierung sichtbar
;; ----------------------------------------------------------
(run (make-ord :k 2 :n 0))

;; ----------------------------------------------------------
;; Ende der Datei.
;; ----------------------------------------------------------
