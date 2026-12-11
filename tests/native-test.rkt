#lang racket/base

;;; native-test.rkt — the engine's natives held to the CQL they stand for (interp.rkt, "native
;;; functions"; native/fhirhelpers.rkt).
;;;
;;; Two levels, each comparing an Outcome — the value, or the error's message — with natives on and
;;; off (`current-natives?`), which must be the same:
;;;   1. every function of every FHIRHelpers this repository holds (the four the engine ships, the
;;;      QI-Core corpus's copy, the eCQM corpus's 4.0.001, the CQL IG's and CQF Common's), called
;;;      with its own signature on values of its operand's type: each element of the corpora's
;;;      resources read through the model (QI-Core's MADiE cases, the eCQM test patients, US Core's
;;;      examples) and changed copies of them — an element removed, a primitive given by its
;;;      extensions alone, a value from another record of the class, the values a conversion turns
;;;      on (comparators, systems, units, partial dates, a period that ends before it starts) —, with
;;;      null and values that are no model's (a native declines those);
;;;   2. whole programs: every definition of the eCQM corpus over its 76 patients, the QI-Core
;;;      measures over their 190 cases, every definition of the ELM corpus (FHIRHelpersTests among
;;;      them).
;;; And that it is not vacuous: the natives the shipped versions should have are there.

(require rackunit racket/list racket/string racket/file racket/runtime-path json
         (only-in fhir/package read-package)
         (only-in fhir/spec-package spec-package-path)
         (only-in cql/parser/parse parse-cql)
         (only-in cql/parser/ast cql-library-defs cql-def? cql-def-name)
         (only-in cql/elm/ast elm-library-statements elm-function-def? elm-function-def-name
                  elm-function-def-operands elm-function-def-expression elm-operand-def-type
                  elm-named-type? elm-named-type-name elm-choice-type? elm-choice-type-types)
         (only-in cql/interp current-natives? rlib-call rlib-value)
         (only-in (submod cql/interp native) property-accessor callee-native declined)
         (only-in cql/error cql-error? cql-error-string)
         (only-in cql/value model-node model-node? model-node-model model-node-type model-node-data cql-null cql-code)
         (only-in cql/representation node-is? record->node)
         (only-in cql/model/modelinfo find-model model-class model-name class-info-elements)
         (only-in cql/bundled bundled-elm)
         (only-in cql/compile compile-library)
         (only-in fhir/result/result ok? ok-value)
         cql/run
         "measure-harness.rkt" "qicore-measure-harness.rkt" "elm-corpus-harness.rkt")

(define-runtime-path qicore "vendor/qicore-2024")
(define-runtime-path ecqm "vendor/ecqm")
(define-runtime-path elm-corpus "vendor/elm-corpus")

;; outcome : (-> CqlValue) -> Outcome
(define (outcome thunk)
  (with-handlers ([cql-error? (lambda (e) (list 'error (cql-error-string e)))]
                  [exn:fail? (lambda (e) (list 'error (exn-message e)))])
    (list 'value (thunk))))
(define (both thunk) (values (parameterize ([current-natives? #t]) (outcome thunk))
                             (parameterize ([current-natives? #f]) (outcome thunk))))

;; ---- the records -----------------------------------------------------------------------------------
;; resources-under : dir -> (listof jsexpr)   every resource of the JSON files under it (a Bundle's
;; entries, not the Bundle)
(define (resources-under dir)
  (append*
   (for/list ([f (in-directory dir)] #:when (regexp-match? #rx"[.]json$" (path->string f)))
     (define j (with-handlers ([exn:fail? (lambda (_) #f)]) (call-with-input-file f read-json)))
     (resources-of j))))
(define (resources-of j)
  (cond [(and (hash? j) (equal? (hash-ref j 'resourceType #f) "Bundle"))
         (for*/list ([e (in-list (hash-ref j 'entry '()))] [r (in-value (and (hash? e) (hash-ref e 'resource #f)))] #:when (hash? r)) r)]
        [(and (hash? j) (string? (hash-ref j 'resourceType #f))) (list j)]
        [else '()]))
(define us-core-examples
  (let ([p (spec-package-path "hl7.fhir.us.core.tgz" #:optional? #t)])
    (if p
        (let-values ([(_m resources _e) (read-package p #:select (lambda (n) (regexp-match? #rx"^package/example/" n)))])
          (for*/list ([e (in-list resources)] [r (in-value (if (pair? e) (cdr e) e))] #:when (hash? r)) r))
        '())))
(define resources
  (append (resources-under (build-path qicore "tests")) (resources-under (build-path ecqm "tests")) us-core-examples))

;; ---- the values a function is called with ---------------------------------------------------------
;; nodes-by-class : model -> (hash class -> (listof ModelNode))   every element of every resource read
;; through the model, by its class; each class's distinct data at most 120 times
(define (nodes-by-class m)
  (define by (make-hash))
  (define seen (make-hash))
  (define (add! n)
    (define k (cons (model-node-type n) (model-node-data n)))
    (unless (or (hash-ref seen k #f) (>= (length (hash-ref by (model-node-type n) '())) 120))
      (hash-set! seen k #t)
      (hash-update! by (model-node-type n) (lambda (l) (cons n l)) '())))
  (define (walk n depth)
    (add! n)
    (define ci (model-class m (model-node-type n)))
    (when (and ci (< depth 6))
      (for ([e (in-hash-keys (class-info-elements ci))])
        (define v (with-handlers ([exn:fail? (lambda (_) #f)]) ((property-accessor e) n)))
        (for ([x (in-list (cond [(list? v) v] [else (list v)]))] #:when (model-node? x))
          (walk x (add1 depth))))))
  (for ([r (in-list resources)]) (walk (record->node m r) 0))
  by)

;; changes : ModelNode (hash key -> (listof json)) -> (listof ModelNode)   copies with one change each
(define special
  (hash 'comparator '("<" "<=" ">=" ">" "ad")
        'system '("http://unitsofmeasure.org" "http://hl7.org/fhirpath/CodeSystem/calendar-units" "http://snomed.info/sct" "")
        'code '("ms" "s" "min" "h" "d" "wk" "mo" "a" "mg" "mm[Hg]" "")
        'unit '("ms" "mo" "mg" "")
        'start '("2024" "2024-02" "2024-02-03" "2024-02-03T10:00:00" "2024-02-03T10:00:00-05:00" "2030-01-01")
        'end '("2023" "2024-02" "2024-02-03T09:00:00Z" "2024-12-31")
        'value '(5 5.25 0 -1 "x" #t)))
(define (changes n others)
  (define j (model-node-data n))
  (define (copy j*) (model-node (model-node-model n) (model-node-type n) j*))
  (if (not (hash? j))
      '()
      (append
       (for/list ([k (in-hash-keys j)]) (copy (hash-remove j k)))                     ; an element removed
       (for/list ([(k v) (in-hash j)] #:when (or (string? v) (number? v) (boolean? v)))  ; given by its extensions
         (copy (hash-set (hash-remove j k) (string->symbol (format "_~a" k))
                         (hasheq 'extension (list (hasheq 'url "http://example.org/x" 'valueString "y"))))))
       (for*/list ([k (in-list (remove-duplicates (append (hash-keys j) (hash-keys special))))]
                   [v (in-list (append (hash-ref special k '()) (take-up-to (hash-ref others k '()) 6)))])
         (copy (hash-set j k v))))))
(define (take-up-to l n) (if (> (length l) n) (take l n) l))

;; values-by-key : (listof ModelNode) -> (hash key -> (listof json))   what the class's records hold
(define (values-by-key ns)
  (for*/fold ([h (hash)]) ([n (in-list ns)] #:when (hash? (model-node-data n)) [(k v) (in-hash (model-node-data n))])
    (hash-update h k (lambda (l) (if (member v l) l (cons v l))) '())))

;; arguments-for : model (hash class -> nodes) type -> (listof CqlValue)   values of the operand's type
;; (a choice: of any member), their changed copies, null and values that are no model's
(define (arguments-for m by type)
  (define names (cond [(elm-named-type? type) (list (elm-named-type-name type))]
                      [(elm-choice-type? type) (filter values (map (lambda (t) (and (elm-named-type? t) (elm-named-type-name t))) (elm-choice-type-types type)))]
                      [else '()]))
  (define of-type
    (for*/list ([(c ns) (in-hash by)] [n (in-list ns)]
                #:when (for/or ([t (in-list names)]) (node-is? n t)))
      n))
  (define by-class (for/fold ([h (hash)]) ([n (in-list of-type)]) (hash-update h (model-node-type n) (lambda (l) (cons n l)) '())))
  (define changed (for*/list ([(c ns) (in-hash by-class)] [others (in-value (values-by-key ns))] [n (in-list (take-up-to ns 25))] [x (in-list (changes n others))]) x))
  (define system-strings? (for/or ([t (in-list names)]) (regexp-match? #rx"String$" t)))
  ;; quantities : (listof json)   the corpora's Quantities (with changed copies), for the Ratios and
  ;; Ranges the corpora hardly hold, and the units a calendar conversion is asked of
  (define quantities
    (let ([qs (hash-ref by (string-append (model-name m) ".Quantity") '())])
      (take-up-to (append (map model-node-data qs)
                          (map model-node-data (append* (for/list ([q (in-list (take-up-to qs 10))]) (changes q (values-by-key qs))))))
                  40)))
  (define (names-class? c) (for/or ([t (in-list names)]) (regexp-match? (pregexp (string-append "[.}]" c "$")) t)))
  (define (composite class keys)
    (for*/list ([a (in-list (take-up-to quantities 12))] [b (in-list (reverse (take-up-to quantities 12)))]
                [j (in-list (list (hasheq (car keys) a (cadr keys) b) (hasheq (car keys) a) (hasheq (cadr keys) b) (hasheq)))])
      (model-node m (string-append (model-name m) "." class) j)))
  (define composites
    (append (if (names-class? "Ratio") (composite "Ratio" '(numerator denominator)) '())
            (if (names-class? "Range") (composite "Range" '(low high)) '())))
  (define units (remove-duplicates (for*/list ([q (in-list quantities)] #:when (hash? q) [k (in-list '(code unit))]
                                               [u (in-value (hash-ref q k #f))] #:when (string? u)) u)))
  (append of-type changed composites
          (if system-strings? (append (hash-ref special 'code) (hash-ref special 'system) units (list "x")) '())
          (list cql-null "x" 5 (cql-code "c" "s" #f #f))))

;; ---- 1. each function of each FHIRHelpers --------------------------------------------------------
;; A Library under test is (list label cql-library model).
(define (parsed f) (let ([r (parse-cql (file->string f))]) (and (ok? r) (ok-value r))))
(define libraries
  (filter (lambda (l) (cadr l))
          (list (list "shipped 4.0.1" (bundled-library "FHIRHelpers" "4.0.1") (find-model "FHIR" "4.0.1"))
                (list "shipped 4.4.000" (bundled-library "FHIRHelpers" "4.4.000") (find-model "FHIR" "4.0.1"))
                (list "shipped 5.0.0" (bundled-library "FHIRHelpers" "5.0.0") (find-model "FHIR" "5.0.0"))
                (list "shipped 6.0.0-ballot4" (bundled-library "FHIRHelpers" "6.0.0-ballot4") (find-model "FHIR" "6.0.0-ballot4"))
                (list "QI-Core corpus 4.4.000" (parsed (build-path qicore "elm-corpus" "ecqm-content-qicore-2024" "FHIRHelpers.cql")) (find-model "FHIR" "4.0.1"))
                (list "eCQM corpus 4.0.001" (parsed (build-path ecqm "cql" "FHIRHelpers.cql")) (find-model "FHIR" "4.0.1"))
                (list "CQL IG 4.0.1" (parsed (build-path elm-corpus "hl7.fhir.uv.cql-2.0.0" "FHIRHelpers.cql")) (find-model "FHIR" "4.0.1"))
                (list "CQF Common 4.0.1" (parsed (build-path elm-corpus "fhir.cqf.common-4.0.1" "FHIRHelpers.cql")) (find-model "FHIR" "4.0.1")))))

(define nodes-of-model (make-hasheq))
(define calls 0)
(define natively 0)
;; answered : (hash name -> count)   calls of the shipped 4.4.000's conversions its natives answered
;; themselves (did not decline), so the comparison is of natives that ran
(define answered (make-hash))
(for ([l (in-list libraries)])
  (define-values (label lib m) (apply values l))
  (define by (hash-ref! nodes-of-model m (lambda () (nodes-by-class m))))
  (define rl (load-runtime-library lib #:resolver (lambda (n v) #f)))
  (define elm (let ([r (compile-library lib)]) (ok-value r)))
  (define bad
    (for*/list ([f (in-list (elm-library-statements elm))]
                #:when (and (elm-function-def? f) (not (eq? (elm-function-def-expression f) 'external))
                            (= 1 (length (elm-function-def-operands f)))))
      (define sig (map elm-operand-def-type (elm-function-def-operands f)))
      (define name (elm-function-def-name f))
      (define native (callee-native rl name sig '()))
      (when native (set! natively (add1 natively)))
      (define args (arguments-for m by (car sig)))
      (when (and native (equal? label "shipped 4.4.000"))
        (for ([a (in-list args)])
          (define v (with-handlers ([(lambda (_) #t) (lambda (_) 'raised)])
                      (native (lambda (n s as) (raise 'fell-back)) a)))
          (unless (memq v (list 'raised declined)) (hash-update! answered name add1 0))))
      (for*/list ([a (in-list args)]
                  [o (in-value (let-values ([(on off) (both (lambda () (rlib-call rl name (list a) #:signature sig)))])
                                 (set! calls (add1 calls))
                                 (and (not (equal? on off)) (list name a on off))))]
                  #:when o)
        o)))
  (define differences (append* bad))
  (for ([d (in-list (take-up-to differences 5))])
    (printf "  ~a: ~a(~s)\n    native: ~s\n    body:   ~s\n" label (car d) (cadr d) (caddr d) (cadddr d)))
  (check-equal? (length differences) 0 (format "~a: natives that answer otherwise than the CQL" label)))
(printf "  natives: ~a calls of FHIRHelpers functions compared, natives on and off; ~a (library, function) pairs with a native\n" calls natively)
(printf "  answered natively (4.4.000): ~a\n" (sort (for/list ([(k v) (in-hash answered)] #:unless (regexp-match? #rx"^To(String|Boolean|Date|DateTime|Decimal|Integer|Time)$" k)) (cons k v)) string<? #:key car))
(check-true (> calls 80000))
;; each conversion ran natively on real values and changed copies, not only declined
(for ([f (in-list '("ToCode" "ToConcept" "ToQuantity" "ToQuantityIgnoringComparator" "ToInterval" "ToRatio" "ToCalendarUnit" "ToValue" "ToValueSet" "reference"))])
  (check-true (>= (hash-ref answered f 0) 20) (format "~a answered natively ~a times" f (hash-ref answered f 0))))

;; not vacuous: the shipped 4.4.000 has a native for each of its functions that is not external
(let* ([lib (bundled-library "FHIRHelpers" "4.4.000")]
       [rl (load-runtime-library lib #:resolver (lambda (n v) #f))]
       [fs (filter (lambda (f) (and (elm-function-def? f) (not (eq? (elm-function-def-expression f) 'external))))
                   (elm-library-statements (bundled-elm "FHIRHelpers" "4.4.000")))])
  (define without (for/list ([f (in-list fs)]
                             #:unless (callee-native rl (elm-function-def-name f) (map elm-operand-def-type (elm-function-def-operands f)) '()))
                    (elm-function-def-name f)))
  (check-equal? without '() "FHIRHelpers 4.4.000's functions without a native"))

;; ---- 2. whole programs -------------------------------------------------------------------------------
(define (report name rows)
  (define bad (filter (lambda (r) (not (equal? (cadr r) (caddr r)))) rows))
  (printf "  natives, ~a: ~a results, ~a differ\n" name (length rows) (length bad))
  (for ([b (in-list (take-up-to bad 5))]) (printf "    ~a\n      on:  ~s\n      off: ~s\n" (car b) (cadr b) (caddr b)))
  (check-equal? (map car bad) '() (format "~a: natives change an answer" name)))

(let ([on (parameterize ([current-natives? #t]) (measure-corpus-definitions ecqm))]
      [off (parameterize ([current-natives? #f]) (measure-corpus-definitions ecqm))])
  (report "eCQM corpus" (for*/list ([t (in-list on)] [o (in-value (assoc (car t) off))] [(d v) (in-hash (cdr t))])
                          (list (format "~a: ~a" (car t) d) v (and o (hash-ref (cdr o) d #f))))))

(let ([on (parameterize ([current-natives? #t]) (run-qicore-measures qicore))]
      [off (parameterize ([current-natives? #f]) (run-qicore-measures qicore))])
  (check-equal? (length on) 190)
  (report "QI-Core cases" (for/list ([a (in-list on)] [b (in-list off)])
                            (list (format "~a ~a" (qicore-case-measure a) (qicore-case-name a))
                                  (list (qicore-case-actual a) (qicore-case-error a))
                                  (list (qicore-case-actual b) (qicore-case-error b))))))

(define (definitions lib resolver)
  (define rl (load-runtime-library lib #:resolver resolver))
  (for/hash ([d (in-list (cql-library-defs lib))] #:when (cql-def? d))
    (define name (format "~a" (cql-def-name d)))
    (values name (outcome (lambda () (rlib-value rl name))))))
(report "ELM corpus"
        (append*
         (for/list ([entry (in-list (corpus-libraries elm-corpus))])
           (define-values (pkg name lib resolver) (apply values entry))
           (define on (parameterize ([current-natives? #t]) (definitions lib resolver)))
           (define off (parameterize ([current-natives? #f]) (definitions lib resolver)))
           (for/list ([(d o) (in-hash on)]) (list (format "~a/~a: ~a" pkg name d) o (hash-ref off d #f))))))
