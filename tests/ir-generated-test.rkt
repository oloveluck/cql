#lang racket/base

;;; ir-generated-test.rkt — generated CQL queries, every arm of ir-evaluator-test.rkt, whole outcomes
;;; compared (values, and errors with their kind and message); a difference shrunk (fhir/ir/harness
;;; `shrink`) before it is reported.
;;;
;;; Two families, seeded:
;;;   - over CQL's own values: integers, nulls, lists with duplicates, nulls and nothing in them, the
;;;     null list; queries of one or two sources (a list or a single value), lets, `with` and `without`
;;;     (over sources with nulls, duplicates and empty lists), where, return (distinct), sort, aggregate
;;;     (distinct); conditions in three-valued logic; operations that raise (SingletonFrom of several);
;;   - over the eCQM patients' FHIR data: retrieves joined by `with`/`without … such that` on ids,
;;     references, statuses and codes, filtered and counted.
;;; CQL_IR_GENERATED sets how many of each family (default 600; the one-off runs take 10,000), CQL_IR_SEED
;;; the seed (default 20261211).
;;; The reference arm is interp.rkt's compiled evaluator; the tree walker is compared with it too,
;;; and a difference between those two (interp.rkt's own) is counted apart: the IR route follows the
;;; compiled evaluator where the two differ.
;;; A Gen is (vector Sort Template (listof Gen)): Sort 'int | 'bool | 'list, Template a format string
;;; with a ~a per child (rendered in order).

(require rackunit racket/list racket/string racket/runtime-path json
         (only-in cql/model/modelinfo find-model)
         fhir/ir/harness
         (only-in cql/parser/parse parse-cql)
         (only-in cql/compile compile-library)
         cql/run
         (only-in cql/interp rlib-value)
         (only-in fhir/result/result ok? ok-value)
         (only-in "ir-evaluator-test.rkt" arms with-arm cql-outcome))

(define-runtime-path ecqm "vendor/ecqm")

(define how-many (let ([v (getenv "CQL_IR_GENERATED")]) (if v (string->number v) 600)))

;; ---- the generator ------------------------------------------------------------------------------
(define (g sort template . kids) (vector sort template kids))
(define (g-sort x) (vector-ref x 0))
(define (render x) (apply format (vector-ref x 1) (map render (vector-ref x 2))))
(define (kids x) (vector-ref x 2))

;; pick : (listof X) -> X
(define (pick xs) (list-ref xs (random (length xs))))

;; A Scope is (listof (cons Name Sort)): the aliases and lets in scope.
(define (vars scope sort) (for/list ([p (in-list scope)] #:when (eq? (cdr p) sort)) (car p)))

;; gen-int : Scope Natural -> Gen
(define (gen-int scope d)
  (define vs (vars scope 'int))
  (define leaves
    (append (list (lambda () (g 'int (number->string (- (random 9) 3))))
                  (lambda () (g 'int "(null as Integer)")))
            (if (pair? vs) (list (lambda () (g 'int (pick vs))) (lambda () (g 'int (pick vs)))) '())))
  (if (<= d 0)
      ((pick leaves))
      ((pick (append leaves
                     (list (lambda () (g 'int "(~a + ~a)" (gen-int scope (sub1 d)) (gen-int scope (sub1 d))))
                           (lambda () (g 'int "(~a * ~a)" (gen-int scope (sub1 d)) (gen-int scope (sub1 d))))
                           (lambda () (g 'int "Count(~a)" (gen-list scope (sub1 d))))
                           (lambda () (g 'int "Sum(~a)" (gen-list scope (sub1 d))))
                           (lambda () (g 'int "First(~a)" (gen-list scope (sub1 d))))
                           (lambda () (g 'int "SingletonFrom(~a)" (gen-list scope (sub1 d))))
                           (lambda () (g 'int "Coalesce(~a, ~a)" (gen-int scope (sub1 d)) (gen-int scope (sub1 d))))
                           (lambda () (g 'int "(if ~a then ~a else ~a)" (gen-bool scope (sub1 d)) (gen-int scope (sub1 d)) (gen-int scope (sub1 d))))
                           (lambda () (g 'int "(~a)" (gen-query scope (sub1 d) 'agg)))))))))

;; gen-bool : Scope Natural -> Gen
(define (gen-bool scope d)
  (define leaves (list (lambda () (g 'bool "true")) (lambda () (g 'bool "false")) (lambda () (g 'bool "(null as Boolean)"))
                       (lambda () (g 'bool "(~a = ~a)" (gen-int scope 0) (gen-int scope 0)))
                       (lambda () (g 'bool "(~a < ~a)" (gen-int scope 0) (gen-int scope 0)))
                       (lambda () (g 'bool "(~a is null)" (gen-int scope 0)))))
  (if (<= d 0)
      ((pick leaves))
      ((pick (append leaves
                     (list (lambda () (g 'bool "(~a and ~a)" (gen-bool scope (sub1 d)) (gen-bool scope (sub1 d))))
                           (lambda () (g 'bool "(~a or ~a)" (gen-bool scope (sub1 d)) (gen-bool scope (sub1 d))))
                           (lambda () (g 'bool "(~a implies ~a)" (gen-bool scope (sub1 d)) (gen-bool scope (sub1 d))))
                           (lambda () (g 'bool "(not ~a)" (gen-bool scope (sub1 d))))
                           (lambda () (g 'bool "(~a = ~a)" (gen-int scope (sub1 d)) (gen-int scope (sub1 d))))
                           (lambda () (g 'bool "(~a > ~a)" (gen-int scope (sub1 d)) (gen-int scope (sub1 d))))
                           (lambda () (g 'bool "(exists ~a)" (gen-list scope (sub1 d))))
                           (lambda () (g 'bool "(~a in ~a)" (gen-int scope (sub1 d)) (gen-list scope (sub1 d))))))))))

;; gen-list : Scope Natural -> Gen
(define (gen-list scope d)
  (define (literal)
    (define n (random 6))
    (if (zero? n)
        (g 'list (pick '("List<Integer>{}" "(null as List<Integer>)")))
        (apply g 'list (string-append "{" (string-join (for/list ([_ n]) "~a") ", ") "}")
               (for/list ([_ n]) (if (zero? (random 4)) (g 'int "null") (gen-int scope 0))))))
  (if (<= d 0)
      (literal)
      ((pick (list literal literal
                   (lambda () (gen-query scope (sub1 d) 'list))
                   (lambda () (gen-query scope (sub1 d) 'list))
                   (lambda () (g 'list "(~a union ~a)" (gen-list scope (sub1 d)) (gen-list scope (sub1 d))))
                   (lambda () (g 'list "Distinct(~a)" (gen-list scope (sub1 d))))
                   (lambda () (g 'list "(~a except ~a)" (gen-list scope (sub1 d)) (gen-list scope (sub1 d)))))))))

;; fresh! : -> Name
(define counter 0)
(define (fresh! base) (set! counter (add1 counter)) (format "~a~a" base counter))

;; gen-query : Scope Natural ('list | 'agg) -> Gen   a query: its sources, lets, relationships, where,
;; then a return (and distinct, sort) or an aggregate
(define (gen-query scope d want)
  (define (source sc) (if (zero? (random 5)) (g 'list "(~a)" (gen-int sc 0)) (g 'list "(~a)" (gen-list sc (max 0 (sub1 d))))))
  (define two? (zero? (random 4)))
  (define a (fresh! "A")) (define b (and two? (fresh! "B")))
  (define sources (cons (cons a (source scope)) (if two? (list (cons b (source scope))) '())))
  (define scope1 (append (for/list ([s (in-list sources)]) (cons (car s) 'int)) scope))
  (define lets (for/list ([_ (random 3)]) (cons (fresh! "L") (gen-int scope1 (max 0 (sub1 d))))))
  (define scope2 (append (for/list ([l (in-list lets)]) (cons (car l) 'int)) scope1))
  (define rels (for/list ([_ (random 3)])
                 (define z (fresh! "Z"))
                 (list (pick '("with" "without")) z (g 'list "(~a)" (gen-list scope2 (max 0 (sub1 d))))
                       (gen-bool (cons (cons z 'int) scope2) (max 1 (sub1 d))))))
  (define where (and (zero? (random 2)) (gen-bool scope2 (max 0 (sub1 d)))))
  (define parts '()) (define kids* '())
  (define (part! template . ks) (set! parts (cons template parts)) (set! kids* (append kids* ks)))
  (part! (string-append (if two? "from " "") (string-join (for/list ([s (in-list sources)]) (format "~~a ~a" (car s))) ", "))
         (cdr (car sources)) )
  (when two? (set! kids* (append kids* (list (cdr (cadr sources))))))
  (for ([l (in-list lets)] [i (in-naturals)]) (part! (format "~a ~a: ~~a" (if (zero? i) " let" ",") (car l)) (cdr l)))
  (for ([r (in-list rels)]) (part! (format " ~a ~~a ~a such that ~~a" (car r) (cadr r)) (caddr r) (cadddr r)))
  (when where (part! " where ~a" where))
  (cond
    [(eq? want 'agg)
     (define acc (fresh! "R"))
     (part! (format " aggregate~a ~a starting ~~a: ~~a" (if (zero? (random 3)) " distinct" "") acc)
            (gen-int scope 0) (gen-int (cons (cons acc 'int) scope2) (max 0 (sub1 d))))]
    [else
     (case (random 4)
       [(0) (void)]
       [(1) (part! (format " return~a ~~a" (if (zero? (random 3)) " distinct" "")) (gen-int scope2 (max 0 (sub1 d))))]
       [(2) (part! (format " return~a ~~a sort ~a" (if (zero? (random 3)) " distinct" "") (pick '("asc" "desc"))) (gen-int scope2 (max 0 (sub1 d))))]
       [else (part! (format " return Tuple { v: ~~a } sort by v ~a" (pick '("asc" "desc"))) (gen-int scope2 (max 0 (sub1 d))))])])
  (apply g (if (eq? want 'agg) 'int 'list) (apply string-append (reverse parts)) kids*))

;; shrink-candidates : Gen -> (listof Gen)   a child of the same sort, a smaller literal, a node with
;; one child made smaller
(define (shrink-candidates x)
  (append (for/list ([k (in-list (kids x))] #:when (eq? (g-sort k) (g-sort x))) k)
          (case (g-sort x) [(int) (list (g 'int "1"))] [(bool) (list (g 'bool "true"))] [(list) (list (g 'list "{1}"))])
          (for*/list ([(k i) (in-indexed (kids x))] [c (in-list (shrink-candidates k))])
            (vector (vector-ref x 0) (vector-ref x 1) (append (take (kids x) i) (list c) (drop (kids x) (add1 i)))))))

;; ---- the eCQM family ----------------------------------------------------------------------------
(define fhir-types '("Encounter" "Condition" "Observation" "Procedure"))
(define (fhir-query)
  (define t1 (pick fhir-types)) (define t2 (pick fhir-types))
  (define conds (list "X.id = Y.id" "X.subject.reference = Y.subject.reference" "X.status = 'finished'"
                      "Y.status = 'final'" "exists (X.meta.profile)" "Y.id is null" "X.id ~ Y.id"
                      "(X.id = Y.id or Y.status = 'completed')" "not (X.status = Y.status)"
                      "Count(X.identifier) > 0" "exists (Y.code.coding C where C.system is not null)"))
  (define (cond*) (let ([n (add1 (random 2))]) (string-join (for/list ([_ n]) (pick conds)) " and ")))
  (format "~a~a"
          (format "[~a] X ~a [~a] Y such that ~a~a" t1 (pick '("with" "without")) t2 (cond*)
                  (if (zero? (random 2)) (format " ~a [~a] W such that ~a" (pick '("with" "without")) (pick fhir-types)
                                                 (string-replace (pick conds) "Y" "W"))
                      ""))
          (pick (list " return X.id" " return X.id sort desc" " return distinct X.status" ""
                      " where X.id is not null return X.id" " return Count(X.identifier)"))))

;; ---- running ------------------------------------------------------------------------------------
;; library-of : String Boolean -> cql-library|#f   the expression as a library's one definition
(define (library-of text fhir?)
  (define src (string-append "library G version '1'\n"
                             (if fhir? "using FHIR version '4.0.1'\ninclude FHIRHelpers version '4.0.1'\n" "")
                             "context Patient\ndefine Q: " text))
  (define p (with-handlers ([(lambda (_) #t) (lambda (_) #f)]) (parse-cql src)))
  (and p (ok? p) (ok? (compile-library (ok-value p))) (ok-value p)))

;; outcomes : cql-library (listof Data) -> (listof (listof Outcome))   per arm, per patient
(define (outcomes lib datas)
  (for/list ([a (in-list arms)])
    (with-arm a (lambda ()
                  (define link (library-linker lib #:resolver (directory-resolver #f) #:offset 0))
                  (for/list ([d (in-list datas)]) (cql-outcome (lambda () (rlib-value (link d) "Q"))))))))

;; differs? : (listof (listof Outcome)) -> (or/c #f Symbol)   the first IR arm unlike the reference
(define (ir-differs? os)
  (for/first ([a (in-list arms)] [o (in-list os)] #:when (and (memq a '(ir-tree ir-closure ir-tree+passes ir-closure+passes))
                                                               (not (equal? o (car os)))))
    a))

(module+ test
  (random-seed (let ([s (getenv "CQL_IR_SEED")]) (if s (string->number s) 20261211)))
  (define patients
    (let ([dir (build-path ecqm "tests")])
      (for*/list ([m (in-list (directory-list dir #:build? #t))] #:when (directory-exists? m)
                  [c (in-list (take (directory-list m #:build? #t) (min 3 (length (directory-list m)))))])
        (resources->data (for*/list ([f (in-directory c)] #:when (regexp-match? #rx"[.]json$" f)
                                     [j (in-value (call-with-input-file f read-json))]
                                     [r (in-list (if (equal? (hash-ref j 'resourceType #f) "Bundle")
                                                     (for/list ([e (in-list (hash-ref j 'entry '()))]) (hash-ref e 'resource))
                                                     (list j)))]
                                     #:unless (equal? (hash-ref r 'resourceType #f) "MeasureReport"))
                           r)))))
  (define none (list (resources->data '())))
  ;; family 1: CQL's own values
  (define ran 0) (define skipped 0) (define tree-differs 0) (define values-seen 0)
  (define bad '())
  (for ([i (in-range how-many)])
    (define x (pick (list (lambda () (gen-list '() 3)) (lambda () (gen-int '() 3)) (lambda () (gen-query '() 3 'list)))))
    (define gx (x))
    (define lib (library-of (render gx) #f))
    (cond
      [(not lib) (set! skipped (add1 skipped))]
      [else
       (set! ran (add1 ran))
       (define os (outcomes lib none))
       (when (eq? 'value (car (car (car os)))) (set! values-seen (add1 values-seen)))
       (unless (equal? (cadr os) (car os)) (set! tree-differs (add1 tree-differs)))
       (when (ir-differs? os)
         (define small (shrink gx shrink-candidates
                               (lambda (c) (let ([l (library-of (render c) #f)]) (and l (ir-differs? (outcomes l none)))))))
         (set! bad (cons (render small) bad)))]))
  (printf "  generated (CQL values): ~a run, ~a not translated, ~a with a value, ~a IR differences; tree walker unlike the compiled evaluator on ~a\n"
          ran skipped values-seen (length bad) tree-differs)
  (for ([b (in-list (take bad (min 5 (length bad))))]) (printf "    ~a\n" b))
  (check-equal? bad '())
  (check-true (> ran (* 0.8 how-many)))
  ;; family 2: the eCQM patients' FHIR data
  (define fran 0) (define fbad '()) (define fnonempty 0)
  (define fhir-model (find-model "FHIR" "4.0.1"))
  (for ([i (in-range (quotient how-many 4))])
    (define text (fhir-query))
    (define lib (library-of text #t))
    (when lib
      (set! fran (add1 fran))
      (define os (outcomes lib patients))
      (set! fnonempty (+ fnonempty (count (lambda (o) (and (eq? 'value (car o)) (pair? (cadr o)))) (car os))))
      (when (ir-differs? os) (set! fbad (cons text fbad)))))
  (printf "  generated (eCQM data, ~a patients, ~a encounters): ~a run, ~a answers not empty, ~a IR differences\n"
          (length patients) (for/sum ([p (in-list patients)]) (length (p "Encounter" fhir-model))) fran fnonempty (length fbad))
  (for ([b (in-list (take fbad (min 5 (length fbad))))]) (printf "    ~a\n" b))
  (check-equal? fbad '()))
