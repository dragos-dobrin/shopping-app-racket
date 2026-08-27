#lang racket
(require racket/match)

(provide (all-defined-out))

(define ITEMS 5)

;; C1, C2, C3, C4 sunt case într-un magazin.
;; C1 acceptă doar clienți care au cumpărat maxim ITEMS produse
;; (ITEMS este definit mai sus).
;; C2 - C4 nu au restricții.
;; Considerăm că procesarea fiecărui produs la casă durează un minut.
;; Casele pot suferi întârzieri (delay).
;; La un moment dat, la fiecare casă există
;; 0 sau mai mulți clienți care stau la coadă.
;; Timpul total (tt) al unei case reprezintă
;; timpul de procesare al celor aflați la coadă,
;; adică numărul de produse cumpărate de ei +
;; întârzierile suferite de casa respectivă (dacă există).
;; Ex:
;; la C3 sunt Ana cu 3 produse și Geo cu 7 produse,
;; și C3 nu are întârzieri => tt pentru C3 este 10.


; Definim o structură care descrie o casă prin:
; - index (de la 1 la 4)
; - tt (timpul total descris mai sus)
; - queue (coada cu persoanele care așteaptă)
(define-struct counter (index tt queue) #:transparent)


; TODO 1 (10p)
; Implementați o funcție care întoarce o structură counter goală.
; tt este 0 si coada este vidă.
; Obs: la definirea structurii counter se creează automat
; o funcție make-counter pentru a construi date de acest tip
(define (empty-counter index)
  (make-counter index 0 '()))


; TODO 2 (10p)
; Implementați o funcție care crește tt-ul unei case
; cu un număr dat de minute.
(define (tt+ C minutes)
  (struct-copy counter C [tt (+ (counter-tt C) minutes)]))


; TODO 3 (20p)
; Implementați o funcție care primește o listă nevidă 
; de case și întoarce o pereche dintre:
; - indexul casei (din listă) care are cel mai mic tt
; - tt-ul acesteia
; Obs: când mai multe case au același tt,
; este preferată casa cu indexul cel mai mic
; RESTRICȚII (20p):
;  - Folosiți recursivitate pe coadă.

(define (min-tt counters)
  (min-tt-helper counters (car counters)))


(define (min-tt-helper counters min-cnt)
  (cond
       [(null? counters) (cons (counter-index min-cnt) (counter-tt min-cnt))]
       [(> (counter-tt min-cnt) (counter-tt (car counters))) (min-tt-helper (cdr counters) (car counters))]
       [(= (counter-tt min-cnt) (counter-tt (car counters))) (min-tt-helper (cdr counters) (if (< (counter-index min-cnt) (counter-index (car counters)))
                                                                                           min-cnt
                                                                                           (car counters)))]
       [else (min-tt-helper (cdr counters) min-cnt)]))

  
; TODO 4 (20p)
; Implementați aceeași funcționalitate de mai sus,
; cu recursivitate pe stivă.
; RESTRICȚII (20p):
;  - Folosiți recursivitate pe stivă.

(define (min-tt-stack counters)
  (cons (counter-index (min-tt-stack-helper counters)) (counter-tt (min-tt-stack-helper counters))))

(define (min-tt-stack-helper counters)
   (if (null? (cdr counters))
     (car counters)
     (match (min-tt-stack-helper (cdr counters))
       [(counter index tt queue)
        (cond
          [(< tt (counter-tt (car counters))) (counter index tt queue)]
          [(> tt (counter-tt (car counters))) (car counters)]
          [else (if (< index (counter-index (car counters)))
                       (make-counter index tt queue)
                       (car counters))])])))
  
      
; TODO 5 (10p)
; Implementați o funcție care adaugă o persoană la o casă.
; C = casa, name = numele persoanei,
; n-items = numărul de produse cumpărate
; Veți întoarce o nouă structură obținută prin așezarea perechii
; (name . n-items) la sfârșitul cozii de așteptare.
(define (add-to-counter C name n-items)
  (match C [(counter idx time q)
            (struct-copy counter C [queue (append q (list (cons name n-items)))] [tt (+ time n-items)])]))


; TODO 6 (50p)
; Implementați funcția care simulează fluxul clienților pe la case.
; requests = listă de cereri care pot fi de 2 tipuri:
; - (<name> <n-items>) - așază persoana <name> la coadă la o casă
; - (delay <index> <minutes>) - întârzie casa <index> cu <minutes> minute
; C1, C2, C3, C4 = structuri corespunzătoare celor 4 case
; Sistemul procesează cererile în ordine, astfel:
; - așază persoana la casa cu tt minim la care are voie
;   (conform logicii implementate de min-tt)
; - când o casă suferă o întârziere, tt-ul ei crește
(define (serve requests C1 C2 C3 C4)

  (define (deal-with-delay C index minutes)
    (if (equal? (counter-index C) index)
       (tt+ C minutes)
       C))

  (define (deal-with-client C name n-items)
    (if (> n-items 5)
        (if (equal? (counter-index C) (car (min-tt (list C2 C3 C4))))
            (add-to-counter C name n-items)
            C)
        (if (equal? (counter-index C) (car (min-tt (list C1 C2 C3 C4))))
            (add-to-counter C name n-items)
            C)))

  ; Puteți să vă definiți aici funcții ajutătoare (define în define)
  ; - avantaj: aveți acces la variabilele
  ;   requests, C1, C2, C3, C4 fără a le retrimite ca parametri
  ; Puteți să vă definiți funcții ajutătoare în exteriorul lui "serve"
  ; - avantaj: puteți testa fiecare funcție imediat ce ați implementat-o
  ; Nu este obligatoriu să definiți funcții ajutătoare.

  (if (null? requests)
      (list C1 C2 C3 C4)
      (match (car requests)
        [(list 'delay index minutes)
         (serve (cdr requests)
                (deal-with-delay C1 index minutes)
                (deal-with-delay C2 index minutes)
                (deal-with-delay C3 index minutes)
                (deal-with-delay C4 index minutes))]
        [(list name n-items)
         (serve (cdr requests)
                (deal-with-client C1 name n-items)
                (deal-with-client C2 name n-items)
                (deal-with-client C3 name n-items)
                (deal-with-client C4 name n-items))])))
