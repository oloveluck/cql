#lang racket/base

;;; scoring.rkt — a Measure's groups read as definitions; what they say of ONE subject (the members
;;; of each population, the observations of them, the strata they fall in); and many subjects'
;;; results put together as counts and a score.
;;;
;;; The rules are the Quality Measure guide's (hl7.fhir.us.cqfmeasures 5.0.0, "Measure
;;; Conformance", requirements 3.11 to 3.17: the membership formulas of each scoring type). Nothing
;;; here evaluates an expression: a criteria's value is asked of a callback (measure.rkt asks the
;;; Expression seam), so the module is the arithmetic of populations and no more.
;;;
;;; A Basis is 'boolean | String: what a population's members are. With 'boolean the one possible
;;;   member is the subject; with a type's name ("Encounter") the members are the criteria's values
;;;   (the subject's episodes), distinct.
;;; A Member is 'subject | a criteria's value.            Members is (listof Member).
;;;
;;; A GroupDef is (group-def json scoring basis populations observations stratifiers)
;;;   scoring : String   "proportion" | "ratio" | "continuous-variable" | "cohort" | any other code
;;;                      (composite, attestation: populations are counted, nothing is scored)
;;; A PopDef is (pop-def json id code criteria reference)   a population that has members;
;;;   reference: the id its cqfm-criteriaReference names (a ratio measure's second initial population)
;;; An ObsDef is (obs-def json id criteria target aggregate)   a measure-observation population;
;;;   target: the id of the population it observes, or #f (the subject itself is observed);
;;;   aggregate: "sum" | "average" | "median" | "minimum" | "maximum" | "count"
;;; A StratDef is (strat-def json id criteria)   criteria: (listof Expression), the stratifier's
;;;   own criteria or its components'
;;;
;;; A Tally is (tally counts values): for one subject, or many added up, within a group or one of
;;;   its strata — counts: a number a PopDef, in order; values: the observed values an ObsDef.
;;; A SubjectResult is (subject-result whole strata): the subject's Tally, and for each StratDef
;;;   the strata the subject is in: (listof (cons Key Tally)). A Key is 'criteria (the stratifier's
;;;   criteria are of the population basis: the stratum is who meets them) or (list Value …) (they
;;;   answer the stratum's value, a value a component).
;;; A GroupTotal is (group-total whole subjects strata): Tallies added up; subjects: for each
;;;   PopDef the subjects with a member, newest first; strata: for each StratDef an association of
;;;   Key to (cons Tally subjects).

(require racket/contract racket/list racket/match racket/string
         (only-in fhir/kernel/extension-definition extension-value extension-json)
         "guides/cqfm/codes.rkt"
         (only-in "guides/cqfm/extensions.rkt" ext:cqfm-scoring ext:cqfm-populationBasis ext:cqfm-aggregateMethod
                  ext:cqfm-criteriaReference ext:cqf-criteriaReference)
         (only-in "value.rkt" cql-null? model-node? model-node-data))

;; the population codes this arithmetic is written in: each a code of FHIR's measure-population
;; value set (generated: guides/cqfm/codes.rkt; a code the set lacks does not compile)
(define pop:initial-population (code:measure-population "initial-population"))
(define pop:numerator (code:measure-population "numerator"))
(define pop:numerator-exclusion (code:measure-population "numerator-exclusion"))
(define pop:denominator (code:measure-population "denominator"))
(define pop:denominator-exclusion (code:measure-population "denominator-exclusion"))
(define pop:denominator-exception (code:measure-population "denominator-exception"))
(define pop:measure-population (code:measure-population "measure-population"))
(define pop:measure-population-exclusion (code:measure-population "measure-population-exclusion"))
(define pop:measure-observation (code:measure-population "measure-observation"))
(provide pop:initial-population pop:numerator pop:numerator-exclusion pop:denominator pop:denominator-exclusion
         pop:denominator-exception pop:measure-population pop:measure-population-exclusion pop:measure-observation)

(provide
 (struct-out group-def) (struct-out pop-def) (struct-out obs-def) (struct-out strat-def)
 (struct-out tally) (struct-out subject-result) (struct-out group-total)
 (contract-out
  ;; measure-groups : Measure jsexpr -> (listof GroupDef)
  [measure-groups (-> hash? (listof group-def?))]
  ;; group-subject-result : GroupDef (Expression -> Value) -> SubjectResult   one subject; a value
  ;; that is a procedure is a function of the library (a measure observation), applied to a member
  ;; (#:holds?: whether a patient-based population's criteria hold, asked in the criteria's own
  ;; language; by default the value read as CQL reads one: true, or a list of something)
  [group-subject-result (->* (group-def? (-> hash? any/c)) (#:holds? (or/c #f (-> hash? any/c))) subject-result?)]
  [empty-total (-> group-def? group-total?)]
  ;; add-subject : GroupTotal subject SubjectResult -> GroupTotal
  [add-subject (-> group-total? any/c subject-result? group-total?)]
  ;; tally-score : GroupDef Tally (name (listof Value) -> Value) -> Value|#f   the score, the
  ;; aggregate asked of the caller (CQL's own Sum, Avg, Median, Min, Max, Count); #f: none
  [tally-score (-> group-def? tally? procedure? any/c)]
  [aggregate-operator (-> string? (or/c string? #f))]
  [population-code (-> hash? (or/c string? #f))]))

(struct group-def (json scoring basis populations observations stratifiers) #:transparent)
(struct pop-def (json id code criteria reference) #:transparent)
(struct obs-def (json id criteria target aggregate) #:transparent)
(struct strat-def (json id criteria) #:transparent)
(struct tally (counts values) #:transparent)
(struct subject-result (whole strata) #:transparent)
(struct group-total (whole subjects strata) #:transparent)

;; ---- reading a Measure ---------------------------------------------------------------------------
;; The extensions a Measure states these with are the Quality Measure guide's, read by their
;; definitions in the catalogue generated from its package (guides/cqfm/extensions.rkt): no url
;; and no value key is written here. A criteria reference is also read under its newer spelling
;; (cqf-criteriaReference, which the extensions package defines).
(define scoring-extension ext:cqfm-scoring)
(define basis-extension ext:cqfm-populationBasis)
(define aggregate-extension ext:cqfm-aggregateMethod)
(define reference-extensions (list ext:cqfm-criteriaReference ext:cqf-criteriaReference))
;; criteria-reference : population-json -> string | #f
(define (criteria-reference p) (for/or ([d (in-list reference-extensions)]) (extension-value p d)))
(define (concept-code cc) (for/first ([c (in-list (hash-ref (or cc (hasheq)) 'coding '()))] #:when (hash-ref c 'code #f)) (hash-ref c 'code)))
(define (population-code p) (concept-code (hash-ref p 'code #f)))

;; stated? : a criteria that says something: an expression's text, or a reference (a published
;; measure may carry a stratifier whose criteria name a language and nothing else)
(define (stated? criteria)
  (and (hash? criteria) (or (string? (hash-ref criteria 'expression #f)) (string? (hash-ref criteria 'reference #f)))))

;; with-language : criteria -> Expression   a criteria that names no language names a definition
;; (measures written before the language was required do)
(define (with-language criteria)
  (if (hash-has-key? criteria 'language) criteria (hash-set criteria 'language "text/cql-identifier")))

(define (measure-groups measure)
  (define measure-scoring (concept-code (hash-ref measure 'scoring #f)))
  (define measure-basis (extension-value measure basis-extension))
  (for/list ([g (in-list (hash-ref measure 'group '()))])
    (define scoring (or (concept-code (extension-value g scoring-extension))
                        measure-scoring "proportion"))
    (define basis (let ([b (or (extension-value g basis-extension) measure-basis)])
                    (if (or (not b) (equal? b "boolean")) 'boolean b)))
    (define-values (observed plain)
      (partition (lambda (p) (equal? (population-code p) pop:measure-observation))
                 (filter (lambda (p) (stated? (hash-ref p 'criteria #f))) (hash-ref g 'population '()))))
    (define populations
      (for/list ([p (in-list plain)])
        (pop-def p (hash-ref p 'id #f) (or (population-code p) "") (with-language (hash-ref p 'criteria))
                 (criteria-reference p))))
    (define observations
      (for/list ([p (in-list observed)])
        (obs-def p (hash-ref p 'id #f) (with-language (hash-ref p 'criteria))
                 (or (criteria-reference p)
                     ;; a continuous variable observes the measure population
                     (for/first ([q (in-list populations)] #:when (equal? (pop-def-code q) pop:measure-population)) (pop-def-id q)))
                 (string-downcase (or (extension-value p aggregate-extension) "sum")))))
    (define stratifiers
      (for/list ([s (in-list (hash-ref g 'stratifier '()))]
                 #:when (or (stated? (hash-ref s 'criteria #f))
                            (ormap (lambda (c) (stated? (hash-ref c 'criteria #f))) (hash-ref s 'component '()))))
        (strat-def s (hash-ref s 'id #f)
                   (if (stated? (hash-ref s 'criteria #f))
                       (list (with-language (hash-ref s 'criteria)))
                       (for/list ([c (in-list (hash-ref s 'component))] #:when (stated? (hash-ref c 'criteria #f)))
                         (with-language (hash-ref c 'criteria)))))))
    (group-def g scoring basis populations observations stratifiers)))

;; aggregate-operator : an aggregate method's code -> the CQL operator of that name
(define (aggregate-operator method)
  (match (string-downcase method)
    ["sum" "Sum"] ["average" "Avg"] ["median" "Median"] ["minimum" "Min"] ["maximum" "Max"] ["count" "Count"] [_ #f]))

;; ---- members --------------------------------------------------------------------------------------
;; a population definition is boolean (patient-based) or a list (non-empty = in)
(define (truthy? v) (or (eq? v #t) (and (pair? v) #t)))

;; members-of : Value Basis -> Members   null is false, and no events (requirement 3.11)
(define (members-of v basis)
  (cond [(eq? basis 'boolean) (if (truthy? v) '(subject) '())]
        [(list? v) (distinct (filter (lambda (x) (not (cql-null? x))) v))]
        [(or (cql-null? v) (boolean? v) (procedure? v)) '()]
        [else (list v)]))

;; two members are one when they are the same record (or, for other values, equal)
(define (same-member? a b)
  (if (and (model-node? a) (model-node? b)) (eq? (model-node-data a) (model-node-data b)) (equal? a b)))
(define (in? x xs) (and (memf (lambda (y) (same-member? x y)) xs) #t))
(define (distinct xs) (let loop ([xs xs] [seen '()]) (cond [(null? xs) (reverse seen)] [(in? (car xs) seen) (loop (cdr xs) seen)] [else (loop (cdr xs) (cons (car xs) seen))])))
(define (both a b) (filter (lambda (x) (in? x b)) a))
(define (less a b) (filter (lambda (x) (not (in? x b))) a))

;; exclusion-of : what is taken out of a population before it is observed or scored
(define exclusion-of (hash pop:denominator pop:denominator-exclusion pop:numerator pop:numerator-exclusion
                           pop:measure-population pop:measure-population-exclusion))

;; related : GroupDef (PopDef -> Members) -> (PopDef -> Members)   each population's members as the
;; scoring type's formulas relate them (3.12 to 3.15), by the criteria's own members
(define (related g raw)
  (define pops (group-def-populations g))
  (define (coded code) (for/first ([p (in-list pops)] #:when (equal? (pop-def-code p) code)) p))
  (define (own code) (let ([p (coded code)]) (if p (raw p) '())))
  ;; the initial population a population is drawn from: the one it names, else the first
  (define (initial p)
    (define named (and p (pop-def-reference p)
                       (for/first ([q (in-list pops)] #:when (equal? (pop-def-id q) (pop-def-reference p))) q)))
    (define ip (or (and named (equal? (pop-def-code named) pop:initial-population) named) (coded pop:initial-population)))
    (if ip (raw ip) '()))
  ;; within : candidates code -> Members   the criteria's members among the candidates; with no
  ;; candidate the criteria are not asked (a population is identified among the cases the one it
  ;; depends on leaves: an excluded patient's numerator is never evaluated)
  (define (within candidates code) (if (null? candidates) '() (both (own code) candidates)))
  (define table
    (match (group-def-scoring g)
      ["continuous-variable"
       (define mp (within (initial (coded pop:measure-population)) pop:measure-population))
       (hash pop:measure-population mp pop:measure-population-exclusion (within mp pop:measure-population-exclusion))]
      ["ratio"
       (define den (within (initial (coded pop:denominator)) pop:denominator))
       (define num (within (initial (coded pop:numerator)) pop:numerator))
       (hash pop:denominator den pop:denominator-exclusion (within den pop:denominator-exclusion)
             pop:numerator num pop:numerator-exclusion (within num pop:numerator-exclusion))]
      ["cohort" (hash)]
      [_
       (define ip (initial #f))
       (define den (if (coded pop:denominator) (within ip pop:denominator) ip))
       (define denex (within den pop:denominator-exclusion))
       (define num (within (less den denex) pop:numerator))
       (hash pop:denominator den pop:denominator-exclusion denex pop:numerator num
             pop:numerator-exclusion (within num pop:numerator-exclusion)
             pop:denominator-exception (within (less (less den denex) num) pop:denominator-exception))]))
  (lambda (p)
    (cond [(equal? (pop-def-code p) pop:initial-population) (raw p)]
          [else (hash-ref table (pop-def-code p) (lambda () (raw p)))])))

;; ---- one subject ------------------------------------------------------------------------------------
(define (group-subject-result g value-of #:holds? [holds? #f])
  (define basis (group-def-basis g))
  (define pops (group-def-populations g))
  (define raw (let ([seen (make-hasheq)])
                (lambda (p)
                  (hash-ref! seen p
                             (lambda ()
                               (if (and holds? (eq? basis 'boolean))
                                   (if (holds? (pop-def-criteria p)) '(subject) '())
                                   (members-of (value-of (pop-def-criteria p)) basis)))))))
  (define members (related g raw))
  (define (by-id id) (for/first ([p (in-list pops)] #:when (equal? (pop-def-id p) id)) p))
  ;; observed : ObsDef -> (listof (cons Member Value))   each member of the population observed, less
  ;; its exclusion; with no such population the subject is observed
  (define (observed o)
    (define v (value-of (obs-def-criteria o)))
    (define target (and (obs-def-target o) (by-id (obs-def-target o))))
    (define of (if target
                   (let* ([excluded (hash-ref exclusion-of (pop-def-code target) #f)]
                          [ex (and excluded (for/first ([p (in-list pops)] #:when (equal? (pop-def-code p) excluded)) p))])
                     (less (members target) (if ex (members ex) '())))
                   '(subject)))
    (for*/list ([m (in-list of)]
                [x (in-value (cond [(procedure? v) (if (eq? m 'subject) (v) (v m))] [else v]))]
                #:unless (cql-null? x))
      (cons m x)))
  (define observations (map observed (group-def-observations g)))
  (define (tally-of keep?)
    (tally (for/list ([p (in-list pops)]) (count keep? (members p)))
           (for/list ([os (in-list observations)]) (for/list ([o (in-list os)] #:when (keep? (car o))) (cdr o)))))
  (define whole (tally-of (lambda (_m) #t)))
  (subject-result
   whole
   (for/list ([s (in-list (group-def-stratifiers g))])
     (define vs (map value-of (strat-def-criteria s)))
     (cond
       ;; of the population basis: population semantics (3.17), every component met
       [(andmap (lambda (v) (basis-typed? v basis)) vs)
        (define in (for/fold ([acc #f]) ([v (in-list vs)])
                     (let ([ms (members-of v basis)]) (if acc (both acc ms) ms))))
        (list (cons 'criteria (tally-of (lambda (m) (in? m (or in '()))))))]
       ;; the stratum's value: the subject, whole, is in the stratum of its values
       [(andmap cql-null? vs) '()]
       [else (list (cons vs whole))]))))

;; basis-typed? : Value Basis -> boolean   is a stratifier criteria's value "the same type as the
;; other population criteria": a Boolean for a patient-based measure, a list of records otherwise
(define (basis-typed? v basis)
  (cond [(eq? basis 'boolean) (boolean? v)]
        [else (and (list? v) (andmap (lambda (x) (or (model-node? x) (cql-null? x))) v))]))

;; ---- many subjects ----------------------------------------------------------------------------------
(define (zero g)
  (tally (map (lambda (_p) 0) (group-def-populations g)) (map (lambda (_o) '()) (group-def-observations g))))
(define (plus a b)
  (tally (map + (tally-counts a) (tally-counts b)) (map (lambda (x y) (append x y)) (tally-values a) (tally-values b))))
(define (with-subject lists subject t)
  (for/list ([l (in-list lists)] [c (in-list (tally-counts t))]) (if (> c 0) (cons subject l) l)))

(define (empty-total g)
  (group-total (zero g) (map (lambda (_p) '()) (group-def-populations g)) (map (lambda (_s) '()) (group-def-stratifiers g))))

(define (add-subject total subject r)
  (group-total
   (plus (group-total-whole total) (subject-result-whole r))
   (with-subject (group-total-subjects total) subject (subject-result-whole r))
   (for/list ([strata (in-list (group-total-strata total))] [mine (in-list (subject-result-strata r))])
     (for/fold ([strata strata]) ([entry (in-list mine)])
       (define key (car entry))
       (define had (assoc key strata))
       (define empty-lists (map (lambda (_c) '()) (tally-counts (cdr entry))))
       (define now (cons (plus (if had (cadr had) (tally (map (lambda (_c) 0) (tally-counts (cdr entry)))
                                                        (map (lambda (_v) '()) (tally-values (cdr entry)))))
                               (cdr entry))
                         (with-subject (if had (cddr had) empty-lists) subject (cdr entry))))
       (if had
           (map (lambda (e) (if (eq? e had) (cons key now) e)) strata)
           (append strata (list (cons key now))))))))

;; ---- the score ----------------------------------------------------------------------------------------
;; tally-score : by the scoring type's formula (3.12 to 3.14); #f when there is nothing to divide by,
;; nothing observed, or the scoring type has no score
(define (tally-score g t aggregate)
  (define pops (group-def-populations g))
  (define (n code) (for/sum ([p (in-list pops)] [c (in-list (tally-counts t))] #:when (equal? (pop-def-code p) code)) c))
  (define (declared? code) (for/or ([p (in-list pops)]) (equal? (pop-def-code p) code)))
  (define (observed-of code)
    (for/first ([o (in-list (group-def-observations g))] [vs (in-list (tally-values t))]
                #:when (let ([target (for/first ([p (in-list pops)] #:when (equal? (pop-def-id p) (obs-def-target o))) p)])
                         (and target (equal? (pop-def-code target) code))))
      (cons o vs)))
  (define (aggregated o+vs)
    (define operator (aggregate-operator (obs-def-aggregate (car o+vs))))
    (and operator (pair? (cdr o+vs)) (aggregate operator (cdr o+vs))))
  (match (group-def-scoring g)
    ["proportion"
     (define d (- (n pop:denominator) (n pop:denominator-exclusion) (n pop:denominator-exception)))
     (and (declared? pop:numerator) (> d 0) (/ (- (n pop:numerator) (n pop:numerator-exclusion)) d))]
    ["ratio"
     (define num (observed-of pop:numerator))
     (define den (observed-of pop:denominator))
     (cond [(and num den)
            (let ([a (aggregated num)] [b (aggregated den)])
              (and a b (aggregate "Divide" (list a b))))]
           [else
            (define d (- (n pop:denominator) (n pop:denominator-exclusion)))
            (and (> d 0) (/ (- (n pop:numerator) (n pop:numerator-exclusion)) d))])]
    ["continuous-variable"
     (define o (and (pair? (group-def-observations g)) (cons (car (group-def-observations g)) (car (tally-values t)))))
     (and o (aggregated o))]
    [_ #f]))

(module+ test
  (require rackunit (only-in "value.rkt" cql-null))
  (define (pop code [id #f] [reference #f])
    (define h (hasheq 'code (hasheq 'coding (list (hasheq 'code code))) 'criteria (hasheq 'language "text/cql-identifier" 'expression code)))
    (define with-id (if id (hash-set h 'id id) h))
    (if reference
        (hash-set with-id 'extension (list (extension-json ext:cqfm-criteriaReference reference)))
        with-id))
  (define (group scoring basis pops [stratifiers '()])
    (hasheq 'extension (list (extension-json scoring-extension (hasheq 'coding (list (hasheq 'code scoring))))
                             (extension-json basis-extension basis))
            'population pops 'stratifier stratifiers))
  (define (the-group . args) (car (measure-groups (hasheq 'group (list (apply group args))))))
  (define (counts g values)
    (tally-counts (subject-result-whole (group-subject-result g (lambda (e) (hash-ref values (hash-ref e 'expression) #f))))))

  ;; proportion, patient-based: the numerator only inside the denominator less its exclusions; an
  ;; exception only where the numerator is not met
  (define prop (the-group "proportion" "boolean"
                          (list (pop "initial-population") (pop "denominator") (pop "denominator-exclusion")
                                (pop "numerator") (pop "numerator-exclusion") (pop "denominator-exception"))))
  (check-equal? (group-def-basis prop) 'boolean)
  (check-equal? (counts prop (hash "initial-population" #t "denominator" #t "numerator" #t)) '(1 1 0 1 0 0))
  (check-equal? (counts prop (hash "initial-population" #t "denominator" #t "denominator-exclusion" #t "numerator" #t)) '(1 1 1 0 0 0))
  (check-equal? (counts prop (hash "initial-population" #f "denominator" #t "numerator" #t)) '(0 0 0 0 0 0))
  (check-equal? (counts prop (hash "initial-population" #t "denominator" #t "denominator-exception" #t)) '(1 1 0 0 0 1))
  (check-equal? (counts prop (hash "initial-population" #t "denominator" #t "numerator" #t "denominator-exception" #t "numerator-exclusion" #t))
                '(1 1 0 1 1 0))
  ;; … episode-based: the same formulas as intersections; null is no events
  (define epi (the-group "proportion" "Encounter"
                         (list (pop "initial-population") (pop "denominator") (pop "denominator-exclusion") (pop "numerator"))))
  (check-equal? (counts epi (hash "initial-population" '(a b c) "denominator" '(a b c d) "denominator-exclusion" '(a) "numerator" '(a b)))
                '(3 3 1 1))
  (check-equal? (counts epi (hash "initial-population" '(a a b) "denominator" cql-null)) '(2 0 0 0))
  ;; ratio: the numerator is drawn from the initial population, not from the denominator
  (define ratio (the-group "ratio" "Encounter"
                           (list (pop "initial-population" "ip") (pop "denominator" "den") (pop "denominator-exclusion") (pop "numerator" "num")
                                 (hash-set* (pop "measure-observation" "o1" "den") 'criteria (hasheq 'expression "days"))
                                 (hash-set* (pop "measure-observation" "o2" "num") 'criteria (hasheq 'expression "falls")))))
  (define ratio-values (hash "initial-population" '(a b c) "denominator" '(a b) "denominator-exclusion" '(b) "numerator" '(b c)
                             "days" (lambda (e) (case e [(a) 3] [(b) 5] [else 9])) "falls" (lambda (e) 1)))
  (define rr (group-subject-result ratio (lambda (e) (hash-ref ratio-values (hash-ref e 'expression) #f))))
  (check-equal? (tally-counts (subject-result-whole rr)) '(3 2 1 2))
  (check-equal? (tally-values (subject-result-whole rr)) '((3) (1 1)))       ; the denominator less its exclusion; the numerator
  (define (sum name vs) (match name ["Sum" (apply + vs)] ["Count" (length vs)] ["Divide" (/ (car vs) (cadr vs))] ["Avg" (/ (apply + vs) (length vs))]))
  (check-equal? (tally-score ratio (subject-result-whole rr) sum) 2/3)
  ;; continuous variable: each member of the measure population, less its exclusion, observed
  (define cv (the-group "continuous-variable" "Encounter"
                        (list (pop "initial-population") (pop "measure-population" "mp") (pop "measure-population-exclusion")
                              (hash-set* (pop "measure-observation" "o" "mp") 'criteria (hasheq 'expression "minutes")
                                         'extension (list (extension-json ext:cqf-criteriaReference "mp")
                                                          (extension-json aggregate-extension "Average"))))))
  (define cvr (group-subject-result cv (lambda (e) (hash-ref (hash "initial-population" '(a b c) "measure-population" '(a b c) "measure-population-exclusion" '(c)
                                                                 "minutes" (lambda (e) (case e [(a) 10] [else 30])))
                                                           (hash-ref e 'expression) #f))))
  (check-equal? (tally-values (subject-result-whole cvr)) '((10 30)))
  (check-equal? (tally-score cv (subject-result-whole cvr) sum) 20)
  ;; an observation with no population to observe: the subject's own value (CPG's metrics)
  (define metric (the-group "continuous-variable" "boolean" (list (hash-set (pop "measure-observation") 'criteria (hasheq 'expression "weight")))))
  (check-equal? (tally-values (subject-result-whole (group-subject-result metric (lambda (e) 96)))) '((96)))
  ;; cohort: the initial population alone, and no score
  (define cohort (the-group "cohort" "Encounter" (list (pop "initial-population"))))
  (check-equal? (counts cohort (hash "initial-population" '(a b))) '(2))
  (check-false (tally-score cohort (tally '(2) '()) sum))
  ;; a proportion's score: exclusions and exceptions leave the denominator, numerator exclusions the numerator
  (check-equal? (tally-score prop (tally '(10 10 2 5 1 1) '()) sum) 4/7)
  (check-false (tally-score prop (tally '(1 1 1 0 0 0) '()) sum))
  ;; stratifiers: a criteria of the basis is the stratum's members; any other value is the stratum
  (define strat (the-group "proportion" "boolean" (list (pop "initial-population") (pop "denominator") (pop "numerator"))
                           (list (hasheq 'id "s1" 'criteria (hasheq 'expression "young"))
                                 (hasheq 'id "s2" 'criteria (hasheq 'expression "sex"))
                                 (hasheq 'id "s3" 'component (list (hasheq 'criteria (hasheq 'expression "sex")) (hasheq 'criteria (hasheq 'expression "payer")))))))
  (define (strata values) (subject-result-strata (group-subject-result strat (lambda (e) (hash-ref values (hash-ref e 'expression) #f)))))
  (define ann (hash "initial-population" #t "denominator" #t "numerator" #t "young" #t "sex" "F" "payer" "A"))
  (check-equal? (strata ann) (list (list (cons 'criteria (tally '(1 1 1) '()))) (list (cons '("F") (tally '(1 1 1) '()))) (list (cons '("F" "A") (tally '(1 1 1) '())))))
  (check-equal? (car (strata (hash-set ann "young" #f))) (list (cons 'criteria (tally '(0 0 0) '()))))
  ;; … episode-based: the populations' events that are the stratum's
  (define estrat (the-group "proportion" "Encounter" (list (pop "initial-population") (pop "denominator") (pop "numerator"))
                            (list (hasheq 'id "s1" 'criteria (hasheq 'expression "inpatient")))))
  (check-equal? (subject-result-strata
                 (group-subject-result estrat (lambda (e) (hash-ref (hash "initial-population" '(a b c) "denominator" '(a b c) "numerator" '(a c) "inpatient" '())
                                                                    (hash-ref e 'expression) #f))))
                (list (list (cons 'criteria (tally '(0 0 0) '())))))
  ;; subjects added up: counts, who is in each population, strata by their keys
  (define total
    (for/fold ([t (empty-total strat)]) ([s (in-list '(ann bob cy))]
                                         [v (in-list (list ann (hash-set* ann "sex" "M" "numerator" #f) (hash-set* ann "initial-population" #f)))])
      (add-subject t s (group-subject-result strat (lambda (e) (hash-ref v (hash-ref e 'expression) #f))))))
  (check-equal? (tally-counts (group-total-whole total)) '(2 2 1))
  (check-equal? (group-total-subjects total) '((bob ann) (bob ann) (ann)))
  (check-equal? (map car (cadr (group-total-strata total))) '(("F") ("M")))
  (check-equal? (tally-counts (cadr (assoc '("F") (cadr (group-total-strata total))))) '(1 1 1))
  (check-equal? (tally-score strat (group-total-whole total) sum) 1/2)
  ;; reading: a measure's scoring and basis where a group states none; a criteria with no language
  (define plain (car (measure-groups (hasheq 'scoring (hasheq 'coding (list (hasheq 'code "cohort")))
                                             'group (list (hasheq 'population (list (hasheq 'code (hasheq 'coding (list (hasheq 'code "initial-population")))
                                                                                            'criteria (hasheq 'expression "IP")))))))))
  (check-equal? (group-def-scoring plain) "cohort")
  (check-equal? (hash-ref (pop-def-criteria (car (group-def-populations plain))) 'language) "text/cql-identifier")
  (check-equal? (aggregate-operator "Sum") "Sum")
  (check-equal? (aggregate-operator "median") "Median")
  (check-false (aggregate-operator "mode")))
