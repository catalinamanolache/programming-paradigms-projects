#lang racket
(require racket/match)
(provide (all-defined-out))

;; În această etapă abstractizăm operatorii tipului PH astfel
;; încât să putem deriva ușor operațiile pentru diverse variante
;; de PH, în funcție de relația de ordine pe care se bazează
;; proprietatea de heap.
;;  - funcție afectată direct: merge
;;  - funcții afectate indirect: funcțiile care apelează merge,
;;     care vor avea nevoie să primească tipul de merge ca parametru
;;
;; Apoi, folosim tipul PH pentru a prelucra filme, unde un film
;; este reprezentat ca o structură cu 5 câmpuri: nume, rating, gen, 
;; durată, altele.
;; În Racket, există un mod simplu de a defini și manipula structuri,
;; descris în fișierul "tutorial.rkt".
;;
;; Fluxul de lucru recomandat pentru etapa 2 este:
;; - Copiați din etapa 1 funcțiile care rămân neschimbate
;; - Abstractizați după relația de ordine:
;;  * definiți operatorul mai general merge-f care primește, în plus
;;    față de merge, un comparator după care trebuie ordonate elementele
;;  * derivați din acest operator variantele cerute de merge
;;  * modificați acele funcții din etapa 1 care apelează merge, astfel
;;    încât funcția merge să fie parametru al funcției, nu un identificator
;;    legat la o valoare externă
;; - Citiți tutorialul despre structuri în Racket (fișierul "tutorial.rkt")
;; - Implementați funcțiile care prelucrează filme 


; TODO 0 (0p)
; Copiați din etapa 1 implementările funcțiilor
; de la TODO 1.

; empty-ph : PH
; out: PH-ul vid
(define empty-ph '())

; val->ph : T -> PH
; in: o valoare de un tip oarecare T
; out: PH-ul care conține doar această valoare
(define (val->ph T) (list T))

; ph-empty? : PH -> Bool
; in: pairing heap ph
; out: true, dacă ph este vid
;      false, altfel
(define (ph-empty? ph)
  (if (null? ph)
      #t
      #f
      )
  )

; ph-root : PH -> T | Bool
; in: pairing heap ph
; out: false, dacă ph e vid
;      root(ph), altfel
(define (ph-root ph)
  (if (null? ph)
      #f
      (car ph)
      )
  )

; ph-subtrees : PH -> [PH] | Bool
; in: pairing heap ph
; out: false, dacă ph e vid
;      copii(ph), altfel
(define (ph-subtrees ph)
  (if (null? ph)
      #f
      (cdr ph)
      )
  )


; TODO 1 (15p)
; Definiți funcția merge-f în formă curry, 
; astfel încât ulterior să definiți point-free
; funcțiile merge-min, merge-max și 
; merge-max-rating, ca aplicații parțiale
; ale lui merge-f.
;  - definiție point-free = o definiție care 
;    nu explicitează argumentul funcției
;   * ex: (define f add1) este o definiție point-free
;   * ex: (define (f x) (add1 x)) sau, echivalent,
;     (define f (λ (x) (add1 x))) nu sunt point-free
; merge-f = merge cu criteriul de comparație comp
; in: pairing heaps ph1, ph2, comparator comp
;     (ordinea și gruparea parametrilor
;     trebuie decisă de voi)
; out: union(ph1, ph2) astfel:
;   - union(vid, orice) = orice
;   - altfel, PH-ul cu root "mai puțin comp" 
;     devine primul fiu al celuilalt
;     (la egalitate, ph2 devine fiul lui ph1)
(define (merge-f comp)
  (λ (ph1 ph2)
    (cond
      ((null? ph1) ph2)
      ((null? ph2) ph1)
      ((comp (ph-root ph1) (ph-root ph2)) (append (list (ph-root ph1)) (list ph2) (ph-subtrees ph1)))
      (else
       (append (list (ph-root ph2)) (list ph1) (ph-subtrees ph2))
       )
      )
    )
  )
 

; merge-max : PH x PH -> PH
; in: pairing heaps ph1, ph2
; precondiții: ph1, ph2 sunt max-PH-uri
; out: max-PH rezultat din union(ph1, ph2)
; RESTRICȚII (5p):
;  - Definiția trebuie să fie point-free.
(define merge-max 
  (merge-f >=)
  )

; merge-min : PH x PH -> PH
; in: pairing heaps ph1, ph2
; precondiții: ph1, ph2 sunt min-PH-uri
; out: min-PH rezultat din union(ph1, ph2)
; RESTRICȚII (5p):
;  - Definiția trebuie să fie point-free.
(define merge-min
  (merge-f <=)
  )

; merge-max-rating : PH x PH -> PH
; in: pairing heaps ph1, ph2
; precondiții: ph1, ph2 conțin perechi cu punct
; (nume . rating) și sunt max-PH-uri ordonate
; după rating
; out: max-PH rezultat din union(ph1, ph2)
; RESTRICȚII (5p):
;  - Definiția trebuie să fie point-free.
(define merge-max-rating
  (merge-f (λ (ph1 ph2) (>= (cdr ph1) (cdr ph2))))
  )


; TODO 2 (10p)
; Redefiniți următoarele funcții din etapa 1 care
; apelează (direct sau indirect) merge, astfel
; încât funcția merge să fie dată ca parametru
; (pe prima poziție, ca în apelurile din checker):
;  - ph-insert
;  - list->ph
;  - two-pass-merge-LR
;  - ph-del-root


; ph-insert : T x PH -> PH
; in: valoare val, pairing heap ph
; out: ph' rezultat după inserția lui val în ph
;  - inserția este un merge între ph și 
;    PH-ul creat doar din valoarea val
;    (în această ordine)
(define (ph-insert merge-f-option val ph)
  (merge-f-option ph (val->ph val))
  )


; list->ph : [T] -> PH
; in: listă de valori lst
; out: ph' rezultat din inserții repetate
;  - se inserează ultimul element din lst în PH-ul vid
;  - ...
;  - se inserează primul element din lst în PH-ul de până acum
; RESTRICȚII (10p):
;  - Folosiți recursivitate pe stivă.
(define (list->ph merge-f-option lst)
  (if (null? lst)
      empty-ph
      (ph-insert merge-f-option (car lst) (list->ph merge-f-option (cdr lst)))
      )
  )



; two-pass-merge-LR : [PH] -> PH
; in: listă de PH-uri phs
; out: ph' rezultat din merge stânga-dreapta:
;  - merge de primele două PH-uri
;  - merge de rezultat cu merge de următoarele două
;  ...
;  - merge de rezultat cu:
;    - merge de ultimele două PH-uri, dacă nr_par(phs)
;    - ultimul PH, dacă nr_impar(phs)
; RESTRICȚII (10p):
;  - Folosiți recursivitate pe coadă.
(define (merge-helper merge-f-option phs acc)
  (cond
    ((null? phs) acc)
    ((>= (length phs) 2)
     (merge-helper merge-f-option (cddr phs) (merge-f-option acc (merge-f-option (car phs) (cadr phs)))))
    (else
     (merge-f-option acc (car phs))
     )
    )
  )

(define (two-pass-merge-LR merge-f-option phs)
  (merge-helper merge-f-option phs empty-ph)
  )


; ph-del-root : PH -> PH | Bool
; in: pairing heap ph
; out: false, dacă ph e vid
;      ph' rezultat în urma ștergerii root(ph), altfel
;      - fiii root(ph) sunt uniți prin two-pass-merge-LR
(define (ph-del-root merge-f-option ph)
  (if (null? ph)
      #f
      (two-pass-merge-LR merge-f-option (cdr ph))
      )
  )


;; PARTEA A DOUA (cea în care prelucrăm filme)

;; Definim un film (movie) ca pe o structură cu 5 câmpuri:   
;; nume, rating, gen, durată, altele.
(define-struct movie (name rating genre duration others) #:transparent)


; TODO 3 (10p)
; lst->movie : [Symbol, Number, Symbol, [Int], [Symbol]] -> Movie
; in: listă lst cu 5 valori, în această ordine:
;     - numele reprezentat ca simbol (ex: 'the-lives-of-others)
;     - ratingul reprezentat ca număr (ex: 8.4)
;     - genul reprezentat ca simbol (ex: 'drama)
;     - durata reprezentată ca listă de ore și minute (ex: '(2 17))
;     - altele reprezentate ca listă de simboluri (ex: '(german))
; out: obiect de tip movie instanțiat cu cele 5 valori
; RESTRICȚII (10p):
;  - Nu identificați elementele listei, ci folosiți o funcțională.
(define (lst->movie lst)
  (apply make-movie lst)
  )


; TODO 4 (10p)
; mark-as-seen : Movie -> Movie
; in: film m
; out: m actualizat astfel încât symbolul 'seen este
;      adăugat la începutul câmpului (listei) others
(define (mark-as-seen m)
  (struct-copy movie m [others (cons 'seen (movie-others m))])
  )


; TODO 5 (10p)
; mark-as-seen-from-list : [Movie] x [Symbol] -> [Movie]
; in: listă de filme movies, listă de nume seen
; out: lista movies actualizată astfel încât filmele
;      cu numele în lista seen sunt marcate ca văzute
; RESTRICȚII (10p):
;  - Nu folosiți recursivitate explicită.
;  - Folosiți cel puțin o funcțională.
(define (mark-as-seen-from-list movies seen)
  (map (λ (m) (if (member (movie-name m) seen) (mark-as-seen m) m)) movies)
  )

 
; TODO 6 (10p)
; extract-seen : [Movie] -> [Symbol]
; in: listă de filme movies
; out: lista numelor filmelor văzute din lista movies
;      (văzut = lista others conține 'seen)
; RESTRICȚII (10p):
;  - Nu folosiți recursivitate explicită.
;  - Nu folosiți funcționale de tip fold.
;  - Folosiți cel puțin o funcțională.
(define (extract-seen movies)
  (map (λ (m) (movie-name m)) (filter (λ (m) (member 'seen (movie-others m))) movies))
  )


; TODO 7 (15p)
; rating-stats : [Movie] -> (Number, Number)
; in: listă de filme movies
; out: pereche (rating-mediu-seen . rating-mediu-unseen)
;  - rating-mediu-seen = media rating-urilor filmelor văzute
;  - analog pentru unseen și filmele nevăzute
; (dacă nu există filme de un anumit fel, media este 0)
; RESTRICȚII
;  - Nu folosiți recursivitate explicită.
;  - Folosiți cel puțin o funcțională.
;  - Nu parcurgeți filmele din listă (sau părți ale listei)
;    mai mult decât o dată.
(define (is-seen m)
  (member 'seen (movie-others m))
  )

(define empty-ratings
  (list (cons 0 0) (cons 0 0))
  )

(define (rating-stats movies)
  (define pairs (foldr (λ (m acc) (if (is-seen m) (list (cons (+ (caar acc) (movie-rating m)) (add1 (cdr (car acc)))) (cadr acc))
                                      (list (car acc) (cons (+ (caadr acc) (movie-rating m)) (add1 (cdr (cadr acc))))))) empty-ratings movies))
 
  (cond
    ((and (zero? (cdr (car pairs))) (zero? (cdr (cadr pairs)))) (cons 0 0))
    ((zero? (cdr (car pairs))) (cons 0 (/ (caadr pairs) (cdr (cadr pairs)))))
    ((zero? (cdr (cadr pairs))) (cons (/ (caar pairs) (cdr (car pairs))) 0))
    (else (cons (/ (caar pairs) (cdr (car pairs))) (/ (caadr pairs) (cdr (cadr pairs)))))
    )
  )

; TODO 8 (10p)
; extract-name-rating : [Movie] -> [(Symbol, Number)]
; in: listă de filme movies
; out: listă de perechi (nume . rating) 
;      (o pereche pentru fiecare film din movies)
; RESTRICȚII (10p):
;  - Nu folosiți recursivitate explicită.
;  - Folosiți cel puțin o funcțională.
(define (extract-name-rating movies)
  (foldr (λ (m acc) (cons (cons (movie-name m) (movie-rating m)) acc)) '() movies)
  )


; TODO 9 (10p)
; make-rating-ph : [Movie] -> PH
; in: listă de filme movies
; out: max-PH care conține perechile (nume . rating)
;      corespunzătoare filmelor din movies
;      (cu ordonare după rating)
;  - se inserează ultima pereche în PH-ul vid
;  - ...
;  - se inserează prima pereche în PH-ul de până acum
(define (make-rating-ph movies)
  (list->ph merge-max-rating (extract-name-rating movies))
  )


; TODO 10 (10p)
; before? : T1 x T2 x List
;           (List este o listă eterogenă)
; in: valori oarecare a, b, listă oarecare List
; out: true, dacă a = b sau a apare înaintea lui b în List
;      false, altfel
; RESTRICȚII (10p):
;  - Nu folosiți recursivitate explicită.
;  - Identificați în Help Desk funcționala findf
;    și folosiți-o.
(define (before? a b L)
  (if (or (equal? a b) (equal? (findf (λ (x) (or (equal? x a) (equal? x b))) L) a))
      #t
      #f
      )
   
  )


; TODO 11 (10p)
; make-genre-ph : [Movie] x [Symbol] -> PH
; in: listă de filme movies, listă de genuri genres
; out: PH care conține filme, astfel încât genul
;      unui nod părinte să apară în lista genres
;      înaintea genului fiilor săi      
;      (conform definiției din funcția before?)
;  - se inserează ultimul film în PH-ul vid
;  - ...
;  - se inserează primul film în PH-ul de până acum
; observație: când se inserează un film de același
; gen cu root-ul curent, noul film devine fiul
; root-ului

(define (genre-merge genres)
  (merge-f (λ (x y) (before? (movie-genre x) (movie-genre y) genres)))
  )

(define (make-genre-ph movies genres)
  (list->ph (genre-merge genres) movies)
  )
