#lang racket
(require racket/match)
(require "etapa2.rkt")
(provide (all-defined-out))

;; Această etapă continuă seria aplicațiilor heap-urilor  
;; de împerechere, pe care le vom folosi pentru a calcula
;; în mod dinamic mediana recenziilor unui film, simulând
;; condițiile din realitate - în care apar în permanență
;; noi recenzii pentru diverse filme.
;;    
;; Pentru a modela această dinamică folosim un flux de
;; perechi (nume-film . rating), pe baza căruia calculăm
;; un flux de stadii evolutive astfel:
;;  - fiecare stadiu este reprezentat ca listă de perechi
;;    * o pereche pentru fiecare film cu minim o recenzie
;;    * fiecare pereche este de forma
;;      (nume-film . mediană-rating-uri-primite-până-acum)
;;  - fiecare nouă recenzie determină actualizarea unei
;;    mediane, adică trecerea într-un alt stadiu,
;;    generând un nou element în fluxul rezultat
;;
;; Algoritmul folosit este următorul:
;;  Fluxul de perechi este transformat într-un flux de
;;  liste de cvartete (nume-film delta max-ph min-ph)
;;   - fiecare element din flux conține câte un cvartet 
;;     pentru fiecare film care are minim o recenzie
;;   - dacă filmul are un număr par de recenzii:
;;     - max-ph și min-ph au aceeași dimensiune
;;     - delta = size(max-ph) - size(min-ph) = 0
;;     - max-ph = max-PH cu cele mai mici rating-uri
;;     - min-ph = min-PH cu cele mai mari rating-uri
;;     - mediana este media rădăcinilor celor 2 PH-uri
;;   - dacă filmul are un număr impar de recenzii:
;;     - max-ph are un element în plus față de min-ph
;;     - delta = size(max-ph) - size(min-ph) = 1
;;     - max-ph = max-PH cu cele mai mici rating-uri
;;     - min-ph = min-PH cu cele mai mari rating-uri
;;     - mediana este rădăcina lui max-ph



; TODO 1 (45p)
; add-rating : (Symbol, Int, PH, PH) x Number
;              -> (Symbol, Int, PH, PH)
; in: cvartet (nume delta max-ph min-ph),
;     rating de adăugat
; out: cvartet actualizat prin adăugarea
;      rating-ului, astfel:
;  - dacă rating <= root(max-ph)
;    inserează rating în max-ph, actualizând delta
;  - altfel
;    inserează rating în min-ph, actualizând delta
;  - dacă delta > 1
;    mută root(max-ph) în min-ph
;  - dacă delta < 0
;    mută root(min-ph) în max-ph
(define (ph-length merge-f-option ph)
  (let iter ((ph ph) (len 0))
    (if (ph-empty?  ph)
        len
        (iter (ph-del-root merge-f-option ph) (add1 len))
        )
    )
  )

(define (insert-rating quad rating)
  (let* ((name (car quad)) (delta (cadr quad)) (max-ph (caddr quad)) (min-ph (cadddr quad))
                           (max-ph-len (ph-length merge-max max-ph)) (min-ph-len (ph-length merge-min min-ph)))
    (if (<= rating (ph-root max-ph))
        (list name (- (add1 max-ph-len) min-ph-len) (ph-insert merge-max rating max-ph) min-ph)
        (list name (- max-ph-len (add1 min-ph-len)) max-ph (ph-insert merge-min rating min-ph))
        )
    )
  )

(define (add-rating quad rating)
  (let* ((new-quad (insert-rating quad rating))
         (name (car new-quad)) (delta (cadr new-quad)) (max-ph (caddr new-quad)) (min-ph (cadddr new-quad))
         (max-ph-len (ph-length merge-max max-ph)) (min-ph-len (ph-length merge-min min-ph)))
    (cond
      ((> delta 1) (list name (- (sub1 max-ph-len) (add1 min-ph-len)) (ph-del-root merge-max max-ph) (ph-insert merge-min (ph-root max-ph) min-ph)))
      ((< delta 0) (list name (- (add1 max-ph-len) (sub1 min-ph-len)) (ph-insert merge-max (ph-root min-ph) max-ph) (ph-del-root merge-min min-ph)))
      (else new-quad)
      )
    )
  )


; TODO 2 (45p)
; reviews->quads : Stream<(Symbol, Number)> ->
;                  Stream<[(Symbol, Int, PH, PH)]>
; in: stream de perechi (nume . rating)
; out: stream de liste de cvartete
;      (nume delta max-ph min-ph)
;  - elementul k din rezultat corespunde primelor
;    k recenzii din input (ex: dacă primele 10
;    recenzii sunt pentru 3 filme distincte, al
;    10-lea element din fluxul rezultat conține o
;    listă de 3 cvartete - unul pentru fiecare film)
; RESTRICȚII (20p):
;  - Lucrați cu operatorii pe fluxuri, fără a
;    converti liste în fluxuri sau fluxuri în liste.
(define (find-quad-by-name quads name)
  (let iter ((quads quads))
    (cond
      ((null? quads) #f)
      ((equal? name (caar quads)) #t)
      (else (iter (cdr quads)))
      )
    )
  )

(define (update-stage last-stage review)
  (let ((name (car review)) (rating (cdr review)))
    (if (not (find-quad-by-name last-stage name))
        (cons (list name 1 (val->ph rating) empty-ph) last-stage)
        (let iter ((last-stage last-stage) (result '()))
          (cond
            ((null? last-stage) result)
            ((equal? name (caar last-stage)) (iter (cdr last-stage) (cons (add-rating (car last-stage) rating) result)))
            (else (iter (cdr last-stage) (cons (car last-stage) result)))
            )
          )
        )
    )
  )

(define (reviews->quads reviews)
  (let iter ((reviews reviews) (last-stage '()))
    (if (stream-empty? reviews)
        empty-stream
        (let ((updated-stage (update-stage last-stage (stream-first reviews))))
          (stream-cons updated-stage (iter (stream-rest reviews) updated-stage))
          )
        )
    )
  )


; TODO 3 (30p)
; quads->medians : Stream<[(Symbol, Int, PH, PH)]> ->
;                  Stream<[(Symbol, Number)]>  
; in: stream de liste de cvartete (ca mai sus)
; out: stream de liste de perechi (nume-film . mediană)
;  - mediana se calculează pe baza PH-urilor din
;    fiecare cvartet, conform algoritmului de mai sus
; RESTRICȚII (20p):
;  - Nu folosiți recursivitate explicită. Folosiți cel
;    puțin o funcțională pe fluxuri.
(define (compute-median-pair quad)
  (let* ((name (car quad)) (delta (cadr quad)) (max-ph (caddr quad)) (min-ph (cadddr quad)))
    (if (zero? delta)
        (cons name (/ (+ (ph-root max-ph) (ph-root min-ph)) 2))
        (cons name (ph-root max-ph))
        )
    )
  )

(define (quads->medians quads)
  (if (stream-empty? quads)
      empty-stream
      (stream-map (λ (quad-list) (map compute-median-pair quad-list)) quads)
      )
  )
