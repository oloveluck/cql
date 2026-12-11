#lang racket/base

;;; native/fhirhelpers.rkt — FHIRHelpers' conversions as Racket procedures (the engine's natives:
;;; interp.rkt, "native functions").
;;;
;;; FHIRHelpers is the library every FHIR-based CQL library includes: a model value meeting a System
;;; operator is converted through it (`ToConcept`, `ToDateTime`, `ToQuantity`, `ToInterval` …), so
;;; a measure calls it for nearly every record it reads, and interpreting its CQL was about a fifth of
;;; a patient's evaluation (Breast Cancer Screening's MADiE patients: 8 µs a conversion).
;;;
;;; What is here is FHIR's, so it is not the engine's (tests/model-neutral-test.rkt): the engine asks
;;; a provider for reference definitions and a Builder for each, and answers a library's function
;;; natively only when its definition is EQUAL to a reference one and so is every function it calls
;;; in that library. cql/bundled registers the definitions of the FHIRHelpers versions the engine
;;; ships (4.0.1, 4.4.000, 5.0.0, 6.0.0-ballot4), so a FHIRHelpers of the same text, shipped or a
;;; copy beside a library, is answered here; a library's own variant runs its CQL. The one-line
;;; accessors (`ToString(value AdministrativeGender): value.value`, ~250 a version) need nothing
;;; here: the engine answers any function whose body reads one property of its operand.
;;;
;;; A Builder is (elm-function-def Callee -> Native | #f) (interp.rkt). Each one below MATCHES the
;;; whole definition — so a FHIRHelpers whose text changes is no longer answered here until its
;;; builder is — reading only the constants the native needs from it (class names, literals, the
;;; types of `as`), and answers what the body answers by the engine's own primitives (its property
;;; readers, instance constructors, interval constructor, `as`, `is`). A native DECLINES what it does
;;; not take — an argument that is not a model's value or null, and every path on which the body
;;; raises (a quantity with a comparator, or of a system that is not UCUM's or the calendar's) — and
;;; the engine then runs the body, which raises its own error. tests/native-test.rkt holds every
;;; native to its body over the corpora's values and changed copies of them.

(require racket/match racket/list (for-syntax racket/base)
         "../elm/ast.rkt" "../value.rkt"
         (only-in "../representation.rkt" node-is?)
         (only-in "../interp/compare.rkt" cql-eq?)
         (only-in "../interp/interval.rkt" make-interval-value)
         (submod "../interp.rkt" native))

(provide fhirhelpers-natives)

;; fhirhelpers-natives : elm-library|#f -> (listof (cons elm-function-def Builder))   the library's
;; definitions this module has a builder for (a builder answers #f for one not of its shape)
(define (fhirhelpers-natives lib)
  (if lib
      (for*/list ([s (in-list (elm-library-statements lib))]
                  #:when (and (elm-function-def? s) (not (eq? (elm-function-def-expression s) 'external)))
                  [b (in-value (hash-ref builders (elm-function-def-name s) #f))] #:when b)
        (cons s b))
      '()))

;; ---- what the natives share ---------------------------------------------------------------------
;; read : path -> (CqlValue -> CqlValue)   the engine's reader for a property path (as a Property
;; node of the same path reads it)
(define (read path) (property-accessor path))
(define value-of (read "value"))

;; with-fallback : Native|#f name signature -> (Call CqlValue -> CqlValue)   a callee applied
;; natively, and through the library (its body) when the native declines
(define ((with-fallback n name sig) call x)
  (define v (if n (n call x) declined))
  (if (eq? v declined) (call name sig (list x)) v))

;; null-as : type -> CqlValue   what `null as T` evaluates to (as-value: cql-null for these types)
(define (null-as t) (as-value cql-null t #f))

;; prop1, prop2 : `o.a` and `o.a.b` as the translator writes them, as patterns (where the operand
;; name repeats a pattern variable: equal) and as expressions
(define-match-expander prop1
  (lambda (stx) (syntax-case stx () [(_ o a) #'(elm-property (elm-operand-ref o) a #f)]))
  (lambda (stx) (syntax-case stx () [(_ o a) #'(elm-property (elm-operand-ref o) a #f)])))
(define-match-expander prop2
  (lambda (stx) (syntax-case stx () [(_ o a b) #'(elm-property (elm-property (elm-operand-ref o) a #f) b #f)]))
  (lambda (stx) (syntax-case stx () [(_ o a b) #'(elm-property (elm-property (elm-operand-ref o) a #f) b #f)])))

;; ---- the builders, by function name -------------------------------------------------------------
;; A builder that does not recognise the definition answers #f, and the body runs.
(define builders
  (hash
   "ToCode"
   (lambda (f callee)
     (match f
       [(elm-function-def _ _ _ (list (elm-operand-def o _)) _
          (elm-if (elm-unary "IsNull" (elm-operand-ref o) _) (elm-as (elm-null _) nt #f)
                  (elm-instance class (list (elm-tuple-elem 'code (prop2 o "code" "value"))
                                            (elm-tuple-elem 'system (prop2 o "system" "value"))
                                            (elm-tuple-elem 'version (prop2 o "version" "value"))
                                            (elm-tuple-elem 'display (prop2 o "display" "value")))))
          _)
        (define nothing (null-as nt))
        (define make (instance-maker class))
        (define-values (code system version display)
          (values (read "code.value") (read "system.value") (read "version.value") (read "display.value")))
        (lambda (call c)
          (cond [(cql-null? c) nothing]
                [(model-node? c) (make (list (cons 'code (code c)) (cons 'system (system c))
                                             (cons 'version (version c)) (cons 'display (display c))))]
                [else declined]))]
       [_ #f]))

   "ToConcept"
   (lambda (f callee)
     (match f
       [(elm-function-def _ _ _ (list (elm-operand-def o _)) _
          (elm-if (elm-unary "IsNull" (elm-operand-ref o) _) (elm-as (elm-null _) nt #f)
                  (elm-instance class
                                (list (elm-tuple-elem 'codes
                                                      (elm-query (list (cons alias (prop1 o "coding")))
                                                                 '() '() #f
                                                                 (elm-function-ref "ToCode" #f (list (elm-alias-ref alias)) sig)
                                                                 #f #f #f))
                                      (elm-tuple-elem 'display (prop2 o "text" "value")))))
          _)
        (define nothing (null-as nt))
        (define make (instance-maker class))
        (define codings (read "coding"))
        (define text (read "text.value"))
        (define to-code (with-fallback (callee "ToCode" sig) "ToCode" sig))
        (lambda (call c)
          (cond [(cql-null? c) nothing]
                [(model-node? c)
                 ;; the query `concept.coding C return ToCode(C)`, as the engine runs a one-source query
                 (define s (codings c))
                 (define codes
                   (cond [(cql-null? s) cql-null]
                         [else (define r (for/list ([x (in-list (if (list? s) s (list s)))]) (to-code call x)))
                               (cond [(list? s) r] [(pair? r) (car r)] [else cql-null])]))
                 (make (list (cons 'codes codes) (cons 'display (text c))))]
                [else declined]))]
       [_ #f]))

   "ToCalendarUnit"
   (lambda (f callee)
     (match f
       [(elm-function-def _ _ _ (list (elm-operand-def o _)) _
          (elm-case (elm-operand-ref o) (list (elm-case-item (elm-literal "String" from) (elm-literal "String" to)) ...)
                    (elm-operand-ref o))
          _)
        #:when (= (length (remove-duplicates from)) (length from))
        (define units (for/hash ([a (in-list from)] [b (in-list to)]) (values a b)))
        (lambda (call u)
          (cond [(string? u) (hash-ref units u u)]
                [(cql-null? u) u]
                [else declined]))]
       [_ #f]))

   "ToQuantity" (lambda (f callee) (quantity-native f callee #t))
   "ToQuantityIgnoringComparator" (lambda (f callee) (quantity-native f callee #f))

   "ToRatio"
   (lambda (f callee)
     (match f
       [(elm-function-def _ _ _ (list (elm-operand-def o _)) _
          (elm-if (elm-unary "IsNull" (elm-operand-ref o) _) (elm-as (elm-null _) nt #f)
                  (elm-instance class
                                (list (elm-tuple-elem 'numerator (elm-function-ref "ToQuantity" #f (list (prop1 o "numerator")) sig))
                                      (elm-tuple-elem 'denominator (elm-function-ref "ToQuantity" #f (list (prop1 o "denominator")) sig)))))
          _)
        (define nothing (null-as nt))
        (define make (instance-maker class))
        (define-values (numerator denominator) (values (read "numerator") (read "denominator")))
        (define to-quantity (with-fallback (callee "ToQuantity" sig) "ToQuantity" sig))
        (lambda (call r)
          (cond [(cql-null? r) nothing]
                [(model-node? r)
                 (let* ([n (to-quantity call (numerator r))] [d (to-quantity call (denominator r))])
                   (make (list (cons 'numerator n) (cons 'denominator d))))]
                [else declined]))]
       [_ #f]))

   "ToInterval"
   (lambda (f callee) (or (period-native f) (quantity-interval-native f callee) (range-native f callee)))

   "ToValueSet"
   (lambda (f callee)
     (match f
       [(elm-function-def _ _ _ (list (elm-operand-def o _)) _
          (elm-if (elm-unary "IsNull" (elm-operand-ref o) _) (elm-as (elm-null _) nt #f)
                  (elm-instance class (list (elm-tuple-elem 'id (elm-operand-ref o)))))
          _)
        (define nothing (null-as nt))
        (define make (instance-maker class))
        (lambda (call u) (if (cql-null? u) nothing (make (list (cons 'id u)))))]
       [_ #f]))

   "reference"
   (lambda (f callee)
     (match f
       [(elm-function-def _ _ _ (list (elm-operand-def o _)) _
          (elm-if (elm-unary "IsNull" (elm-operand-ref o) _) (elm-as (elm-null _) nt #f)
                  (elm-instance class (list (elm-tuple-elem 'reference
                                                            (elm-instance inner (list (elm-tuple-elem 'value (elm-operand-ref o))))))))
          _)
        (define nothing (null-as nt))
        (define make (instance-maker class))
        (define make-inner (instance-maker inner))
        (lambda (call r)
          (if (cql-null? r) nothing (make (list (cons 'reference (make-inner (list (cons 'value r))))))))]
       [_ #f]))

   "ToValue" (lambda (f callee) (value-native f callee))))

;; ---- ToQuantity, ToQuantityIgnoringComparator --------------------------------------------------
;; quantity-native : def Callee Boolean -> Native|#f   with-comparator?: ToQuantity's case has the
;; arm that raises for a comparator (declined here: the body raises it)
(define (quantity-native f callee with-comparator?)
  (match f
    [(elm-function-def _ _ _ (list (elm-operand-def o _)) _ (elm-case #f items _els) _)
     (define-values (nt arms) (quantity-arms o items with-comparator?))
     (and nt (match arms
               [(list ucum calendar class sig)
                (define nothing (null-as nt))
                (define make (instance-maker class))
                (define-values (value system code unit) (values (read "value") (read "system") (read "code.value") (read "unit.value")))
                (define comparator (read "comparator"))
                (define calendar-unit (with-fallback (callee "ToCalendarUnit" sig) "ToCalendarUnit" sig))
                (lambda (call q)
                  (cond
                    [(cql-null? q) nothing]
                    [(not (model-node? q)) declined]
                    [(cql-null? (value q)) nothing]
                    [(and with-comparator? (not (cql-null? (comparator q)))) declined]
                    [else
                     (define sys (system q))
                     (define sysv (value-of sys))
                     (cond
                       [(not (or (string? sysv) (cql-null? sysv))) declined]
                       [(or (cql-null? sys) (equal? sysv ucum) (equal? sysv calendar))
                        (define v (value-of (value q)))
                        (define u (calendar-unit call (let ([c (code q)]) (if (cql-null? c) (let ([n (unit q)]) (if (cql-null? n) "1" n)) c))))
                        (make (list (cons 'value v) (cons 'unit u)))]
                       [else declined])]))]
               [_ #f]))]
    [_ #f]))

;; quantity-arms : operand items Boolean -> (values type|#f (list ucum calendar class signature))
;; the constants of ToQuantity's case, when its arms are the ones the natives answer
(define (quantity-arms o items with-comparator?)
  (define value-node (elm-property (elm-operand-ref o) "value" #f))
  (define system-node (elm-property (elm-operand-ref o) "system" #f))
  (define system-value (elm-property system-node "value" #f))
  (match items
    [(list* (elm-case-item (elm-unary "IsNull" (elm-operand-ref (== o)) _) (elm-as (elm-null _) nt #f))
            (elm-case-item (elm-unary "IsNull" (== value-node) _) (elm-as (elm-null _) nt #f))
            rest)
     (define rest* (if with-comparator?
                       (match rest
                         [(cons (elm-case-item (elm-unary "Not" (elm-unary "IsNull" (prop1 o "comparator") _) _) _) r) r]
                         [_ #f])
                       rest))
     (match rest*
       [(list (elm-case-item
               (elm-nary "Or" (list (elm-nary "Or" (list (elm-unary "IsNull" (== system-node) _)
                                                          (elm-nary "Equal" (list (== system-value) (elm-literal "String" ucum)) _)) _)
                                    (elm-nary "Equal" (list (== system-value) (elm-literal "String" calendar)) _)) _)
               (elm-instance class
                             (list (elm-tuple-elem 'value (prop2 o "value" "value"))
                                   (elm-tuple-elem 'unit (elm-function-ref "ToCalendarUnit" #f
                                                                           (list (elm-nary "Coalesce" (list (prop2 o "code" "value")
                                                                                                            (prop2 o "unit" "value")
                                                                                                            (elm-literal "String" "1")) _))
                                                                           sig))))))
        (values nt (list ucum calendar class sig))]
       [_ (values #f #f)])]
    [_ (values #f #f)]))

;; ---- ToInterval ---------------------------------------------------------------------------------
;; period-native : def -> Native|#f   ToInterval(FHIR.Period)
(define (period-native f)
  (match f
    [(elm-function-def _ _ _ (list (elm-operand-def o _)) _
       (elm-if (elm-unary "IsNull" (elm-operand-ref o) _) (elm-as (elm-null _) nt #f)
               (elm-if (elm-unary "IsNull" (prop1 o "start") _)
                       (elm-interval (prop2 o "start" "value") (prop2 o "end" "value") #f #t)
                       (elm-interval (prop2 o "start" "value") (prop2 o "end" "value") #t #t)))
       _)
     (define nothing (null-as nt))
     (define-values (start end) (values (read "start") (read "end")))
     (lambda (call p)
       (cond [(cql-null? p) nothing]
             [(model-node? p)
              (define s (start p))
              (make-interval-value (value-of s) (value-of (end p)) (not (cql-null? s)) #t)]
             [else declined]))]
    [_ #f]))

;; quantity-interval-native : def Callee -> Native|#f   ToInterval(FHIR.Quantity): the comparator
;; makes the interval's open side
(define (quantity-interval-native f callee)
  (match f
    [(elm-function-def _ _ _ (list (elm-operand-def o _)) _
       (elm-if (elm-unary "IsNull" (elm-operand-ref o) _) (elm-as (elm-null _) nt #f)
               (elm-case (prop2 o "comparator" "value")
                         (list (elm-case-item (elm-literal "String" "<")
                                              (elm-interval (elm-as (elm-null _) qt #f) (elm-function-ref "ToQuantityIgnoringComparator" #f (list (elm-operand-ref o)) isig) #t #f))
                               (elm-case-item (elm-literal "String" "<=")
                                              (elm-interval (elm-as (elm-null _) qt #f) (elm-function-ref "ToQuantityIgnoringComparator" #f (list (elm-operand-ref o)) isig) #t #t))
                               (elm-case-item (elm-literal "String" ">=")
                                              (elm-interval (elm-function-ref "ToQuantityIgnoringComparator" #f (list (elm-operand-ref o)) isig) (elm-as (elm-null _) qt #f) #t #t))
                               (elm-case-item (elm-literal "String" ">")
                                              (elm-interval (elm-function-ref "ToQuantityIgnoringComparator" #f (list (elm-operand-ref o)) isig) (elm-as (elm-null _) qt #f) #f #t)))
                         (elm-interval (elm-function-ref "ToQuantity" #f (list (elm-operand-ref o)) qsig)
                                       (elm-function-ref "ToQuantity" #f (list (elm-operand-ref o)) qsig) #t #t)))
       _)
     (define nothing (null-as nt))
     (define open (null-as qt))
     (define comparator (read "comparator.value"))
     (define ignoring (with-fallback (callee "ToQuantityIgnoringComparator" isig) "ToQuantityIgnoringComparator" isig))
     (define to-quantity (with-fallback (callee "ToQuantity" qsig) "ToQuantity" qsig))
     (lambda (call q)
       (cond [(cql-null? q) nothing]
             [(model-node? q)
              (define c (comparator q))
              (cond [(cql-eq? c "<") (make-interval-value open (ignoring call q) #t #f)]
                    [(cql-eq? c "<=") (make-interval-value open (ignoring call q) #t #t)]
                    [(cql-eq? c ">=") (make-interval-value (ignoring call q) open #t #t)]
                    [(cql-eq? c ">") (make-interval-value (ignoring call q) open #f #t)]
                    [else (let* ([a (to-quantity call q)] [b (to-quantity call q)]) (make-interval-value a b #t #t))])]
             [else declined]))]
    [_ #f]))

;; range-native : def Callee -> Native|#f   ToInterval(FHIR.Range)
(define (range-native f callee)
  (match f
    [(elm-function-def _ _ _ (list (elm-operand-def o _)) _
       (elm-if (elm-unary "IsNull" (elm-operand-ref o) _) (elm-as (elm-null _) nt #f)
               (elm-interval (elm-function-ref "ToQuantity" #f (list (prop1 o "low")) sig)
                             (elm-function-ref "ToQuantity" #f (list (prop1 o "high")) sig)
                             #t #t))
       _)
     (define nothing (null-as nt))
     (define-values (low high) (values (read "low") (read "high")))
     (define to-quantity (with-fallback (callee "ToQuantity" sig) "ToQuantity" sig))
     (lambda (call r)
       (cond [(cql-null? r) nothing]
             [(model-node? r) (let* ([l (to-quantity call (low r))] [h (to-quantity call (high r))]) (make-interval-value l h #t #t))]
             [else declined]))]
    [_ #f]))

;; ---- ToValue ------------------------------------------------------------------------------------
;; value-native : def Callee -> Native|#f   ToValue's case is a type switch over its operand: the
;; first arm whose `is` holds is taken, and which that is depends only on a model value's class, so it
;; is decided once a class. An arm reads the primitive's value, or converts by another function.
(define (value-native f callee)
  (match f
    [(elm-function-def _ _ _ (list (elm-operand-def o _)) _ (elm-case #f items (elm-as (elm-operand-ref o) else-type #f)) _)
     ;; Arm : (cons type (Call ModelValue -> CqlValue))
     (define arms
       (for/list ([it (in-list items)])
         (match it
           [(elm-case-item (elm-is (elm-operand-ref (== o)) (? elm-named-type? t))
                           (elm-as (elm-property (elm-as (elm-operand-ref (== o)) t2 #f) "value" #f) out #f))
            (cons t (lambda (call v) (as-value (value-of (as-value v t2 #f)) out #f)))]
           [(elm-case-item (elm-is (elm-operand-ref (== o)) (? elm-named-type? t))
                           (elm-as (elm-function-ref name #f (list (elm-as (elm-operand-ref (== o)) t3 #f)) sig) out #f))
            (define n (callee name sig))
            (and n (let ([g (with-fallback n name sig)])
                     (cons t (lambda (call v) (as-value (g call (as-value v t3 #f)) out #f)))))]
           [_ #f])))
     (and (andmap values arms)
          (let ([chosen (make-hash)]                ; (model . class) -> Arm's procedure | #f (else)
                [otherwise (lambda (call v) (as-value v else-type #f))])
            (lambda (call v)
              (cond
                [(model-node? v)
                 (define k (record-class v))
                 (define arm (hash-ref chosen k
                                       (lambda ()
                                         (define a (for/first ([a (in-list arms)] #:when (node-is? v (elm-named-type-name (car a)))) (cdr a)))
                                         (hash-set! chosen k a)
                                         a)))
                 ((or arm otherwise) call v)]
                [(cql-null? v) (otherwise call v)]
                [else declined]))))]
    [_ #f]))
