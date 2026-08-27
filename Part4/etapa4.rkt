#lang racket
(require racket/match)
(require "queue.rkt")

(provide (all-defined-out))

(define ITEMS 5)


; TODO (0p)
; Aveți libertatea să vă structurați programul cum doriți
; (dar cu restricțiile de mai jos), astfel încât
; funcția serve să funcționeze conform specificației.
;

; open este un camp boolean care semnaleaza daca un counter este deschis sau nu
(define-struct counter (index open tt et queue) #:transparent)

; Restricții (impuse de checker):
; - va exista în continuare funcția (empty-counter index)
; - veți reprezenta cozile folosind noul TDA queue
(define (empty-counter index)
  (make-counter index #t 0 0 empty-queue))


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
  (match C [(counter idx open time etime q)
            (if (queue-empty? q)
                (struct-copy counter C [queue (enqueue (cons name items) q)] [tt (+ time items)] [et (+ etime items)])
                (struct-copy counter C [queue (enqueue (cons name items) q)] [tt (+ time items)]))]))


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
                  [(counter idx open time etime q)
                   (cons idx time)])))

(define min-et
  (λ (counters) (match ((min-counter counters) comparator-et)
                  [(counter idx open time etime q)
                   (cons idx etime)])))


(define (queue-time q)
  (if (queue-empty? q)
      0
      (+ (cdr (top q)) (queue-time (dequeue q)))))

(define (remove-first-from-counter C)
  (match C [(counter idx open time etime q)
            (let ([q-rest (dequeue q)])
              (if (queue-empty? q-rest)
                  (struct-copy counter C [tt 0] [et 0] [queue empty-queue])
                  (struct-copy counter C [tt (queue-time q-rest)] [et (cdr (top q-rest))] [queue q-rest])))]))


(define ((pass-time-through-counter minutes) C)
  (match C [(counter idx open time etime q)
            (struct-copy counter C [tt (if (< time minutes) 0 (- time minutes))] [et (if (< etime minutes) 0 (- etime minutes))])]))



; TODO 7 (70p)
; Implementați funcția care simulează fluxul clienților pe la case.
; ATENȚIE: Față de etapa 3, apar modificări în:
; - formatul listei de cereri (requests)
; - formatul rezultatului funcției (explicat mai jos)
; requests conține 6 tipuri de cereri:
;   4 moștenite din etapa 3:
;   - (<name> <n-items>) - așază persoana <name> la coadă la o casă deschisă
;   - (delay <index> <minutes>) - întârzie casa <index> cu <minutes> minute
;   - (ensure <average>) - cât timp tt-ul mediu al caselor deschise depășește 
;                          <average>, adaugă case fără restricții (case slow)
;   - <x> - actualizează starea caselor conform cu trecerea a <x> minute
;           de la ultima cerere (afectează câmpurile tt, et, queue)
;   plus 2 noi:
;   - (close <index>) - închide casa cu indexul <index> (casa există deja)
;   - (open <index>) - deschide casa cu indexul <index> (casa există deja)
; Sistemul procesează cererile în ordine, astfel:
; - așază persoana la casa DESCHISĂ cu tt minim la care are voie;
;   se garantează că persoana poate fi distribuită la o casă
; - nicio modificare pentru situația când o casă suferă o întârziere
; - dacă tt-ul mediu pentru toate casele DESCHISE > <average>,
;   adaugă case slow până când media <= <average>
; - nicio modificare în modelarea trecerii timpului
; - o casă care se închide nu mai primește clienți noi și:
;   - primul client (dacă există) își continuă treaba la această casă
;   - restul clienților se redistribuie la celelalte case,
;     în ordinea în care erau așezați la coadă
; - o casă care se deschide redevine disponibilă pentru clienți
; Funcția serve întoarce o pereche cu punct între:
; - lista clienților care au părăsit magazinul, sortată cronologic
;   - elementele listei au forma (index_casă . nume)
;   - când mai mulți clienți ies simultan, sortați după indexul casei
; - lista cozilor nevide în starea finală, sortată după indexul casei
;   - elementele listei au forma (index_casă . coadă) (coada este de tip queue)
(define (serve requests fast-counters slow-counters)
  (serve-helper requests fast-counters slow-counters '()))

(define (serve-helper requests fast-counters slow-counters served-clients)

  ;pentru (ensure <average>)
  (define (last-counter-index counters)
    (counter-index (car (reverse counters))))

  (define (total-time counters)
    (foldl (λ(C acc) (+ acc (counter-tt C))) 0 counters))

  (define (nr-counters counters)
    (foldl (λ(C acc) (+ acc 1)) 0 counters))
  
  (define (handle-ensure average counters TT nr-open)
    (let ([last-index (last-counter-index (append fast-counters counters))])
      (if (<= (/ TT nr-open) average)
          counters
          (handle-ensure average (append counters (list (empty-counter (+ last-index 1)))) TT (add1 nr-open)))))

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

  ; pentru (open <index>)
  (define open-counter
    (λ(C) (struct-copy counter C [open #t])))

  ; pentru (close <index>)
  (define close-counter
    (λ(C) (if (queue-empty? (counter-queue C))
              (struct-copy counter C [open #f])
              (struct-copy counter C [open #f] [queue (enqueue (top (counter-queue C)) empty-queue)] [tt (counter-et C)]))))  ; total time devine et
                                                     
  (define (redistributed-clients q acc)
    (if (queue-empty? q)
        (reverse acc)
        (let* ([client (top q)]         ; transform din (nume . items) in lista (nume items)
               [name (car client)]
               [items (cdr client)])
          (redistributed-clients (dequeue q) (cons (list name items) acc)))))
  
  
  ; rezolvare propriu-zisa
  (let* ([all-counters (append fast-counters slow-counters)]
         [open-counters (filter (λ(C) (counter-open C)) all-counters)])
    (if (null? requests)
        (let* ([busy-counters (filter (λ(C) (not (queue-empty? (counter-queue C)))) all-counters)]
               [final-list (map (λ(C) (cons (counter-index C) (counter-queue C))) busy-counters)])
          (cons served-clients final-list))
        (match (car requests)
          [(list 'ensure average)
           (let* ([TT (total-time open-counters)]
                  [nr-open (nr-counters open-counters)]
                  [new-slow-counters (handle-ensure average slow-counters TT nr-open)])
             (serve-helper (cdr requests) fast-counters new-slow-counters served-clients))]
          [(list 'open index)
           (serve-helper (cdr requests)
                         (update open-counter fast-counters index)
                         (update open-counter slow-counters index)
                         served-clients)]
          [(list 'close index)
           (let* ([target-counter (car (filter (λ(C) (= (counter-index C) index)) all-counters))]
                  [q (counter-queue target-counter)])
             (if (and (not (queue-empty? q)) (not (queue-empty? (dequeue q))))     ; verific daca sunt cel putin 2 persoane in coada ca sa am ce clienti sa redistribui
                 (let ([new-requests (redistributed-clients (dequeue q) '())])
                   (serve-helper (append new-requests (cdr requests))
                                 (update close-counter fast-counters index)
                                 (update close-counter slow-counters index)
                                 served-clients))
                 (serve-helper (cdr requests)
                               (update close-counter fast-counters index)
                               (update close-counter slow-counters index)
                               served-clients)))]
          [(list name n-items)
           (if (> n-items 5)
               ; daca sunt n-items > 5 -> mergem la slow direct, doar ca doar la cele deschise
               (let ([index (car (min-tt (filter (λ(C) (counter-open C)) slow-counters)))])
                 (serve-helper (cdr requests)
                               (update (handle-client name n-items) fast-counters index)
                               (update (handle-client name n-items) slow-counters index)
                               served-clients))
               ; altfel, indexul poate fi la oricare counter deschis
               (let ([index (car (min-tt open-counters))])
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



