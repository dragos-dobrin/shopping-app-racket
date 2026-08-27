#lang racket
(require racket/match)
(require "queue.rkt")

(provide (all-defined-out))

(define ITEMS 5)

;; ATENȚIE: Este necesar să implementați întâi
;;          TDA-ul queue în fișierul queue.rkt.
;; Reveniți la acest fișier după ce ați implementat tipul 
;; queue și ați verificat implementarea folosind checker-ul.


; Structura counter nu se modifică.
; Se modifică însă implementarea câmpului queue:
; - în loc de listă, acesta va fi o structură de tip queue
; - modificarea nu este vizibilă în definiția structurii,
;   ci în implementarea operațiilor tipului counter
(define-struct counter (index tt et queue) #:transparent)


; TODO 6 (20p)
; Actualizați funcțiile de mai jos conform cu 
; noua reprezentare a cozii de persoane.
; Elementele cozii rămân perechi (nume . nr_produse).
; RESTRICȚII (5p per abatere)
;  - Respectați "bariera de abstractizare", adică 
;    operați cu coada folosind exclusiv interfața:
;    - empty-queue
;    - queue-empty?
;    - enqueue
;    - dequeue
;    - top
; Obs: Doar câteva funcții necesită actualizări.
(define (empty-counter index)           ; testată de checker
  (make-counter index 0 0 empty-queue))

(define (update f counters index)
  (map (λ(x) (update-counter f x index)) counters))

(define (update-counter f C index)
  (if (equal? (counter-index C) index)
      (f C)
      C))

(define (tt+ minutes)
  (λ(C)
    (struct-copy counter C [tt (+ (counter-tt C) minutes)])))

(define (et+ minutes)
  (λ(C)
    (struct-copy counter C [et (+ (counter-et C) minutes)])))

(define ((add-to-counter name items) C) ; testată de checker
  (match C [(counter idx time etime q)
            (if (queue-empty? q)
                (struct-copy counter C [queue (enqueue (cons name items) q)] [tt (+ time items)] [et (+ etime items)])
                (struct-copy counter C [queue (enqueue (cons name items) q)] [tt (+ time items)]))]))
; nu modificați signatura!

; pt min-tt si min-et
(define (comparator-tt C1 C2)
  (cond
    [(< (counter-tt C1) (counter-tt C2)) C1]
    [(> (counter-tt C1) (counter-tt C2)) C2]
    [else (if (< (counter-index C1) (counter-index C2))
              C1
              C2)]))

(define (comparator-et C1 C2)
  (cond
    [(< (counter-et C1) (counter-et C2)) C1]
    [(> (counter-et C1) (counter-et C2)) C2]
    [else (if (< (counter-index C1) (counter-index C2))
              C1
              C2)]))

(define (min-counter counters)
  (λ(Comp) (foldl Comp (car counters) (cdr counters))))

(define min-tt
  (λ (counters) (match ((min-counter counters) comparator-tt)
                  [(counter idx time etime q)
                   (cons idx time)])))

(define min-et (λ (counters) (match ((min-counter counters) comparator-et)
                               [(counter idx time etime q)
                                (cons idx etime)])))

(define (queue-time q)
  (if (queue-empty? q)
      0
      (+ (cdr (top q)) (queue-time (dequeue q))))) 

(define (remove-first-from-counter C)   ; testată de checker
  (match C [(counter idx time etime q)
            (let ([q-rest (dequeue q)])
              (if (queue-empty? q-rest)
                  (struct-copy counter C [tt 0] [et 0] [queue empty-queue])
                  (struct-copy counter C [tt (queue-time q-rest)] [et (cdr (top q-rest))] [queue q-rest])))]))

; TODO 7 (10p)
; Implementați o funcție care calculează starea
; unei case după un număr dat de minute.
; Funcția presupune, fără să verifice, că în acest timp
; nu iese nimeni din coadă, deci se modifică
; doar câmpurile tt și et.
; Este responsabilitatea utilizatorului să nu apeleze
; funcția cu minutes > et și coadă nevidă.
; La casele fără clienți, este responsabilitatea
; voastră să nu produceți timpi negativi.
(define ((pass-time-through-counter minutes) C)
  (match C [(counter idx time etime q)
            (struct-copy counter C [tt (if (< time minutes) 0 (- time minutes))] [et (if (< etime minutes) 0 (- etime minutes))])]))
  
; TODO 8 (60p)
; Implementați funcția care simulează fluxul clienților pe la case.
; ATENȚIE: Față de etapa 2, apar modificări în:
; - formatul listei de cereri (requests)
; - formatul rezultatului funcției (explicat mai jos)
; requests conține 4 tipuri de cereri:
;   3 moștenite din etapa 2:
;   - (<name> <n-items>) - așază persoana <name> la coadă la o casă
;   - (delay <index> <minutes>) - întârzie casa <index> cu <minutes> minute
;   - (ensure <average>) - cât timp tt-ul mediu al tuturor caselor depășește 
;                          <average>, adaugă case fără restricții (case slow)
;   plus noutatea:
;   - <x> - actualizează starea caselor conform cu trecerea a <x> minute
;           de la ultima cerere (afectează câmpurile tt, et, queue
; Obs: Cererile (remove-first) din etapa 2 sunt înlocuite de un mecanism  
; mai sofisticat de a scoate clienții din coadă (pe măsură ce trece timpul).
; Sistemul procesează cererile în ordine, astfel:
; - nicio modificare pentru cererile moștenite din etapa 2
; - când timpul prin sistem avansează cu <x> minute, starea caselor
;   se actualizează pentru a reflecta trecerea timpului;
;   ieșirile clienților din coadă se rețin în ordine cronologică.
; Funcția serve întoarce o pereche cu punct între:
; - lista clienților care au părăsit magazinul, sortată cronologic
;   - elementele listei au forma (index_casă . nume)
;   - când mai mulți clienți ies simultan, sortați după indexul casei
; - lista caselor în starea finală (ca rezultatul din etapele 1 și 2)
; Sugestii:
; - gestionați cronologia folosind în mod repetat funcția min-et 
; - pentru a menține lista clienților plecați, definiți o funcție ajutătoare
; (cu un parametru în plus față de serve), pe care serve doar o apelează.
; RESTRICȚII (5p per abatere)
;  - Folosiți minim un let și un let* (care nu ar putea fi let). (2*5p)
;  - Respectați "bariera de abstractizare" oricând operați cu tipul queue.


(define (serve requests fast-counters slow-counters)
  (serve-helper requests fast-counters slow-counters '()))

(define (serve-helper requests fast-counters slow-counters served-clients)

  ;pentru (ensure <average>)
  (define (last-counter-index counters)
    (counter-index (car (reverse counters))))

  (define (total-time counters)
    (foldl (λ(C acc) (+ acc (counter-tt C))) 0 counters))

  (define (handle-ensure average counters TT)
    (if (<= (/ TT (last-counter-index counters)) average)
        counters
        (handle-ensure average (append counters (list (empty-counter (+ (last-counter-index counters) 1)))) TT)))

  ; pentru (<name> <n-items>) 
  (define (handle-client name n-items)
    (λ(C) ((add-to-counter name n-items) C)))

  ; pentru (delay <index> <minutes>)
  (define (handle-delay minutes)
    (λ(C) ((tt+ minutes) ((et+ minutes) C))))

  ; pentru <x>
  ; functie care transforma un counter pe parcursul a <minutes> min
  (define (remove-client?-helper minutes C)
    (if (<= minutes 0)
        C
        (if (or (< minutes (counter-et C)) (queue-empty? (counter-queue C)))
            ((pass-time-through-counter minutes) C)
            (remove-client?-helper (- minutes (counter-et C)) (remove-first-from-counter C)))))

  (define (remove-client? minutes)
    (λ(C) (remove-client?-helper minutes C)))

  (define (served-clients-list counters)
    (map (λ(C) (cons (counter-index C) (car (top (counter-queue C))))) counters))

  ; rezolvare propriu-zisa
  (let ([all-counters (append fast-counters slow-counters)])
    (if (null? requests)
        (cons served-clients all-counters)
        (match (car requests)
          [(list 'ensure average)
           (let* ([TT (total-time all-counters)] [new-slow-counters (handle-ensure average slow-counters TT)])
             (serve-helper (cdr requests) fast-counters new-slow-counters served-clients))]
          [(list name n-items)
           (if (> n-items 5)
               ; daca sunt n-items > 5 -> mergem la slow direct (index-ul cautat este printre slow-counters)
               (let ([index (car (min-tt slow-counters))])
                 (serve-helper (cdr requests)
                               (update (handle-client name n-items) fast-counters index)
                               (update (handle-client name n-items) slow-counters index)
                               served-clients))
               ; altfel, indexul poate fi la oricare 
               (let ([index (car (min-tt all-counters))])
                 (serve-helper (cdr requests)
                               (update (handle-client name n-items) fast-counters index)
                               (update (handle-client name n-items) slow-counters index)
                               served-clients)))]
          [(list 'delay index minutes)
           (serve-helper (cdr requests)
                         (update (handle-delay minutes) fast-counters index)
                         (update (handle-delay minutes) slow-counters index)
                         served-clients)]
          [x (let ([target-counters (filter (λ (C) (not (queue-empty? (counter-queue C)))) all-counters)])   ;countere care au clienti in coada
               (if (null? target-counters)
                   ; daca nu sunt, doar trec timpul, nu modific served-clients
                   (serve-helper (cdr requests)                                                   
                                 (map (remove-client? x) fast-counters) 
                                 (map (remove-client? x) slow-counters) 
                                 served-clients)
                   ; daca sunt, folosesc min-et sa gasesc counter ul cu cel mai mic exit time
                   (let* ([best (min-et target-counters)] [best-et (cdr best)])
                     (if (<= best-et x)
                         ; cineva pleaca
                         (let* ([exiting-counters (filter (λ (C) (= (counter-et C) best-et)) target-counters)]   ; counters care au acelasi et
                                [exiting-clients (served-clients-list exiting-counters)])                        ; clientii careu au iesit de la counters
                           ; am scurs doar <best-et> min, deci mai trebuie sa vad ce se intampla dupa <x - best-et> min
                           (serve-helper (cons (- x best-et) (cdr requests))
                                         (map (remove-client? best-et) fast-counters)
                                         (map (remove-client? best-et) slow-counters)
                                         (append served-clients exiting-clients)))
                         ; nu pleaca nimeni
                         (serve-helper (cdr requests) 
                                       (map (remove-client? x) fast-counters) 
                                       (map (remove-client? x) slow-counters) 
                                       served-clients)))))]))))
         



  
