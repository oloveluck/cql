#lang racket/base

;;; fhir-values.rkt — a CQL value as FHIR, and FHIR given to CQL as a value: the type mapping of
;;; "Using CQL with FHIR" (hl7.fhir.uv.cql 2.0.0, conformance requirement 4.3, FHIR Type Mapping),
;;; which is how Library/$evaluate and $cql answer (a Parameters resource) and take their
;;; `parameters`, and how an Expression's value is read as FHIR (fhir/expression's `json`).
;;;
;;; One value as ONE FHIR value (`fhir-of`), where FHIR has a type for it:
;;;
;;;   Boolean, Integer, Decimal, String, Date, DateTime, Time    the FHIR primitive of that name
;;;   Long                 a string in R4 (there is no integer64), integer64 from R5 on
;;;   Quantity, Ratio      Quantity, Ratio (a UCUM unit as system and code)
;;;   Code, Concept        Coding, CodeableConcept
;;;   Interval of Date or DateTime     Period ; of Quantity, Integer or Decimal     Range
;;;   a ValueSet or CodeSystem         canonical
;;;   a model's value      what it is: a resource, a datatype's JSON, a primitive's scalar
;;;
;;; In a Parameters resource (`value->parameters`), by the guide's rules: a list is the parameter
;;; repeated, an element that is itself a list a `part` of entries named `element`; a tuple, a
;;; backbone element and an Extension are `part`s named by their elements; an interval FHIR has no
;;; type for is the parts `low` and `high`; null, an empty list and an empty tuple are a
;;; `_valueBoolean` that carries only an extension (data-absent-reason, cqf-isEmptyList,
;;; cqf-isEmptyTuple). The `cqf-cqlType` extension says the CQL type wherever the FHIR form does
;;; not determine it (`plain?` is that rule), when the caller knows the static type.
;;;
;;; The guide's own example (its TypeMappingExample library and the Parameters it evaluates to) is
;;; the oracle: tests/fhir-values-test.rkt.
;;;
;;; This module is FHIR's by nature (it names FHIR's types); the engine's modules name no model.

(require racket/contract racket/list racket/match racket/string
         (only-in fhirpath/decimal fp-decimal? fp-decimal-scale decimal->exact [parse-decimal string->decimal])
         (only-in fhirpath/value fp-long? fp-long fp-long-v fp-quantity? fp-quantity fp-quantity-value fp-quantity-unit)
         (only-in fhirpath/temporal-ops moment? moment-kind moment-prec parse-fp-date parse-fp-datetime parse-fp-time)
         (only-in fhirpath/render item->fhir-json)
         (only-in fhirpath/ucum ucum-valid?)
         (only-in fhir/release release-in-force release-name)
         (only-in fhir/model/registry type-registered?)
         (only-in fhir/model/introspect full-field-specs)
         (only-in fhir/model/schema field-spec? field-spec-name choice-group? choice-group-members)
         "value.rkt"
         (only-in "model/modelinfo.rkt" model? model-name find-model find-model-by-url model-class model-element-type
                  class-info-elements class-info-base class-info-retrievable? choice-ctype?)
         (only-in "representation.rkt" node-property model-representation choice-key))

(provide
 (contract-out
  ;; value->fhir-json : CqlValue -> (listof jsexpr)   the value as FHIR JSON values: a list its
  ;; items, null nothing, a tuple an object of its elements
  [value->fhir-json (-> any/c list?)]
  ;; value->parameters : name CqlValue [CType|#f] -> (listof Parameters.parameter)
  [value->parameters (->* (string? any/c) (any/c) (listof hash?))]
  ;; parameters->values : Parameters [#:model model] -> (hash name -> CqlValue)   a repeated name is
  ;; a list; a resource and a FHIR datatype are the model's values
  [parameters->values (->* (hash?) (#:model (or/c model? #f)) hash?)]
  ;; ctype->cql-type : CType -> string   as the cqf-cqlType extension writes it
  ;; (`List<FHIR.Observation>`, `Tuple{id:System.Integer}`)
  [ctype->cql-type (-> any/c string?)]
  ;; fhir-model : -> model|#f   the FHIR model of the release in force (4.0.1 with none loaded)
  [fhir-model (-> (or/c model? #f))]))

(define cql-type-url "http://hl7.org/fhir/StructureDefinition/cqf-cqlType")
(define empty-list-url "http://hl7.org/fhir/StructureDefinition/cqf-isEmptyList")
(define empty-tuple-url "http://hl7.org/fhir/StructureDefinition/cqf-isEmptyTuple")
(define absent-url "http://hl7.org/fhir/StructureDefinition/data-absent-reason")
(define precision-url "http://hl7.org/fhir/StructureDefinition/quantity-precision")
(define ucum-url "http://unitsofmeasure.org")

;; ---- CQL types, as written ----------------------------------------------------------------------
(define (ctype->cql-type t)
  (match t
    [(? string?) (if (regexp-match? #rx"[.]" t) t (string-append "System." t))]
    [(vector 'list el) (format "List<~a>" (ctype->cql-type el))]
    [(vector 'interval el) (format "Interval<~a>" (ctype->cql-type el))]
    [(vector 'choice ms) (format "Choice<~a>" (string-join (map ctype->cql-type ms) ","))]
    [(vector 'tuple fs) (format "Tuple{~a}" (string-join (for/list ([f (in-list fs)]) (format "~a:~a" (car f) (ctype->cql-type (cdr f)))) ","))]
    [_ "System.Any"]))

;; plain? : CType -> boolean   the FHIR form of a value of this type says its CQL type: nothing more
;; need be said. Not so for a Long (a string), an interval of dates (a Period, as of DateTimes), of
;; numbers or times, a choice, Any, a list of lists, and a tuple that holds a list (a list of one
;; and a single value are written alike)
(define (plain? t)
  (define (single? t)
    (match t
      [(? string?) (not (member t '("Long" "Any" "Vocabulary")))]
      [(vector 'interval (or "DateTime" "Quantity")) #t]
      [(vector 'tuple fs) (andmap (lambda (f) (single? (cdr f))) fs)]
      [_ #f]))
  (match t
    [(vector 'list el) (single? el)]
    [_ (single? t)]))

;; ---- one FHIR value -----------------------------------------------------------------------------
;; A Fhir is (fhir type json resource? extension)
;;   type      : the FHIR type's code ("boolean", "Quantity", "Observation")
;;   json      : the value
;;   resource? : a resource (a `resource` in a Parameters, where anything else is a `value[x]`)
;;   extension : (listof Extension) of the value itself, when a primitive (a decimal's precision)
(struct fhir (type json resource? extension))
(define (a type json) (fhir type json #f '()))

;; primitives : FHIR's primitive type codes ; open-types : the datatypes a `value[x]` may hold
(define primitives
  '("base64Binary" "boolean" "canonical" "code" "date" "dateTime" "decimal" "id" "instant" "integer" "integer64"
    "markdown" "oid" "positiveInt" "string" "time" "unsignedInt" "uri" "url" "uuid"))
(define open-types
  '("Address" "Age" "Annotation" "Attachment" "CodeableConcept" "CodeableReference" "Coding" "ContactPoint" "Count"
    "Distance" "Duration" "HumanName" "Identifier" "Money" "Period" "Quantity" "Range" "Ratio" "RatioRange" "Reference"
    "SampledData" "Signature" "Timing" "ContactDetail" "Contributor" "DataRequirement" "Expression" "ParameterDefinition"
    "RelatedArtifact" "TriggerDefinition" "UsageContext" "Dosage" "Meta" "Availability" "ExtendedContactDetail"))

;; value-type : type name -> type name   the type a `value[x]` names it by: a profile of Quantity
;; that is no type of its own there is a Quantity
(define (value-type name) (if (member name '("SimpleQuantity" "MoneyQuantity")) "Quantity" name))

;; r4? : the release whose shapes are written (R4 with none loaded: every guide of the corpus is)
(define (r4?) (let ([r (release-in-force)]) (or (not r) (equal? (release-name r) "R4"))))

;; decimal-json : fp-decimal -> (values number (listof Extension))   a JSON number does not keep a
;; decimal's digits: where it would show fewer than the value has, the precision is said
(define (decimal-json d)
  (define exact (decimal->exact d))
  (define scale (fp-decimal-scale d))
  ;; the digits after the point the number shows as it is written (at least one: 10 is written 10.0)
  (define shown (let loop ([k 0]) (if (or (integer? (* exact (expt 10 k))) (>= k scale)) (if (zero? scale) 0 (max k 1)) (loop (add1 k)))))
  (values (if (zero? scale) exact (exact->inexact exact))     ; `10` is written 10, `10.0` 10.0
          (if (> scale shown) (list (hasheq 'url precision-url 'valueInteger scale)) '())))

;; moment-json : moment -> string   as FHIR writes it: a dateTime or time with an hour has its
;; minutes and seconds
(define (moment-json m)
  (define s (item->fhir-json m))
  (cond [(regexp-match #rx"^(.*T)?([0-9][0-9])(Z|[+-][0-9:]+)?$" s)
         ;; hours alone are not written by item->fhir-json for a date; a time of hours alone
         => (lambda (g) (if (or (cadr g) (eq? (moment-kind m) 'time))
                            (string-append (or (cadr g) "") (caddr g) ":00:00" (or (cadddr g) ""))
                            s))]
        [(regexp-match #rx"^(.*T)?([0-9][0-9]:[0-9][0-9])(Z|[+-][0-9:]+)?$" s)
         => (lambda (g) (string-append (or (cadr g) "") (caddr g) ":00" (or (cadddr g) "")))]
        [else s]))

(define (number-json n) (if (fp-decimal? n) (let-values ([(j _e) (decimal-json n)]) j) n))

;; quantity-json : fp-quantity -> Quantity   a UCUM unit is its code; any other unit (a calendar
;; word) the unit's text; the unit `1` nothing
(define (quantity-json q)
  (define unit (fp-quantity-unit q))
  (define base (hasheq 'value (number-json (fp-quantity-value q))))
  (cond [(or (not unit) (member unit '("" "1"))) base]
        [(ucum-valid? unit) (hash-set* base 'system ucum-url 'code unit)]
        [else (hash-set base 'unit unit)]))

(define (stated h) (for/hasheq ([(k v) (in-hash h)] #:when (and v (not (cql-null? v)))) (values k v)))
(define (coding-json c)
  (stated (hasheq 'system (cql-code-system c) 'code (cql-code-code c) 'version (cql-code-version c) 'display (cql-code-display c))))

;; fhir-of : CqlValue -> Fhir | 'parts | #f   the one FHIR value that says it; 'parts for a model's
;; value FHIR writes element by element (a backbone element, an Extension); #f when there is none
;; (null, a list, a tuple, an interval of times)
(define (fhir-of v)
  (cond
    [(boolean? v) (a "boolean" v)]
    [(exact-integer? v) (a "integer" v)]
    [(fp-long? v) (a (if (r4?) "string" "integer64") (number->string (fp-long-v v)))]
    [(fp-decimal? v) (let-values ([(j ext) (decimal-json v)]) (fhir "decimal" j #f ext))]
    [(string? v) (a "string" v)]
    [(moment? v) (a (case (moment-kind v) [(date) "date"] [(time) "time"] [else "dateTime"]) (moment-json v))]
    [(fp-quantity? v) (a "Quantity" (quantity-json v))]
    [(cql-ratio? v) (a "Ratio" (hasheq 'numerator (quantity-json (cql-ratio-numerator v))
                                       'denominator (quantity-json (cql-ratio-denominator v))))]
    [(cql-code? v) (a "Coding" (coding-json v))]
    [(cql-concept? v)
     (a "CodeableConcept" (stated (hasheq 'coding (map coding-json (cql-concept-codes v)) 'text (cql-concept-display v))))]
    [(cql-interval? v) (interval-fhir v)]
    [(model-node? v) (node-fhir v)]
    [(cql-obj? v) (object-fhir v)]
    [else #f]))

;; interval-fhir : cql-interval -> Fhir|#f   a Period of dates or DateTimes, a Range of quantities
;; or numbers; a bound that is not there is left out
(define (interval-fhir i)
  (define low (cql-interval-low i))
  (define high (cql-interval-high i))
  (define (there? b) (and b (not (cql-null? b))))
  (define bounds (filter there? (list low high)))
  (define (of pred) (and (pair? bounds) (andmap pred bounds)))
  (define (bounded lo hi f) (stated (hasheq lo (and (there? low) (f low)) hi (and (there? high) (f high)))))
  (cond [(of (lambda (b) (and (moment? b) (memq (moment-kind b) '(date dateTime))))) (a "Period" (bounded 'start 'end moment-json))]
        [(of fp-quantity?) (a "Range" (bounded 'low 'high quantity-json))]
        [(of (lambda (b) (or (exact-integer? b) (fp-decimal? b)))) (a "Range" (bounded 'low 'high (lambda (b) (hasheq 'value (number-json b)))))]
        [else #f]))

;; local-name : qualified class name -> string   `FHIR.Patient.Contact` -> `Patient.Contact`
(define (local-name type) (match (regexp-match #rx"^[^.]+[.](.+)$" type) [(list _ l) l] [_ type]))

;; node-fhir : model-node -> Fhir | 'parts
(define (node-fhir n)
  (define data (model-node-data n))
  (define name (local-name (model-node-type n)))
  (cond [(and (hash? data) (hash-ref data 'resourceType #f)) => (lambda (rt) (fhir rt data #t '()))]
        [(not (hash? data))
         ;; a primitive: its own type when FHIR has one of that name; a class the model made for a
         ;; bound code (FHIR.AdministrativeGender) is a code
         (a (cond [(member name primitives) name] [(string? data) "code"] [(boolean? data) "boolean"]
                  [(exact-integer? data) "integer"] [else "decimal"])
            data)]
        [(member (value-type name) open-types) (a (value-type name) data)]
        [else 'parts]))

;; object-fhir : cql-obj -> Fhir | 'parts | #f   an instance a library built with a selector
;; (`FHIR.Range { low: …, high: … }`, `System.ValueSet { id: … }`)
(define (object-fhir o)
  (define class (cql-obj-class o))
  (define fields (cql-obj-fields o))
  (define (field k) (let ([v (hash-ref fields k #f)]) (and v (not (cql-null? v)) v)))
  (define url (match (regexp-match #rx"^{([^}]*)}" class) [(list _ u) u] [_ #f]))
  (define m (and url (find-model-by-url url)))
  (define name (regexp-replace #rx"^({[^}]*}|.*[.])" class ""))
  (define qualified (and m (string-append (model-name m) "." name)))
  (cond
    ;; System's ValueSet and CodeSystem are references to vocabulary; a model's own class of that
    ;; name (FHIR's CodeSystem resource) is an instance like any other
    [(and (member name '("ValueSet" "CodeSystem")) (not (and m (model-class m qualified))))
     (and (string? (field 'id))
          (a "canonical" (if (string? (field 'version)) (string-append (field 'id) "|" (field 'version)) (field 'id))))]
    [else
     (define json (object-json o m qualified))
     (cond [(not (hash? json)) (a (if (member name primitives) name "string") json)]
           [(and m qualified (let ([ci (model-class m qualified)]) (and ci (class-info-retrievable? ci))))
            (fhir name (hash-set json 'resourceType name) #t '())]
           [else (a (value-type name) json)])]))

;; primitive-class? : model|#f class|#f -> boolean   a class whose `value` is a System value (a
;; FHIR primitive; with no model to ask, any class)
(define (primitive-class? m class)
  (or (not (and m class))
      (let ([t (model-element-type m class "value")])
        (and (string? t) (or (not (regexp-match? #rx"[.]" t)) (regexp-match? #rx"^System[.]" t))))))

;; object-json : cql-obj model|#f class|#f -> jsexpr   an instance as the JSON of its class: an
;; instance with a `value` alone is that value (a primitive); an element that is a choice in the
;; model is written under the key of its value's type
(define (object-json o m class)
  (define fields (cql-obj-fields o))
  (define present (for/list ([(k v) (in-hash fields)] #:unless (cql-null? v)) k))
  (cond
    [(and (equal? present '(value)) (primitive-class? m class))
     (let ([j (value->fhir-json (hash-ref fields 'value))]) (if (pair? j) (car j) 'null))]
    [else
     (for/fold ([h (hasheq)]) ([k (in-list (sort present symbol<?))])
       (define v (hash-ref fields k))
       (define js (value->fhir-json v))
       (define choice? (and m class (choice-ctype? (model-element-type m class (symbol->string k)))))
       (define key (if choice?
                       (let ([f (and (not (list? v)) (fhir-of v))])
                         (if (fhir? f) (string->symbol (string-append (symbol->string k) (capitalized (fhir-type f)))) k))
                       k))
       (cond [(null? js) h]
             [(list? v) (hash-set h key js)]
             [else (hash-set h key (car js))]))]))
(define (capitalized s) (if (string=? s "") s (string-append (string-upcase (substring s 0 1)) (substring s 1))))

;; ---- as FHIR JSON values (an Expression's value) ------------------------------------------------
(define (value->fhir-json v)
  (cond
    [(or (cql-null? v) (cql-null-list? v) (equal? v "")) '()]   ; FHIR has no empty string
    [(list? v) (append-map value->fhir-json v)]
    [(cql-tuple? v)
     (list (for/hasheq ([(k x) (in-hash (cql-tuple-fields v))] #:unless (cql-null? x))
             (define js (value->fhir-json x))
             (values k (if (list? x) js (if (pair? js) (car js) 'null)))))]
    [else
     (match (fhir-of v)
       [(? fhir? f) (list (fhir-json f))]
       ['parts (list (model-node-data v))]
       [_ (if (cql-interval? v)
              (list (stated (hasheq 'low (let ([j (value->fhir-json (or (cql-interval-low v) cql-null))]) (and (pair? j) (car j)))
                                    'high (let ([j (value->fhir-json (or (cql-interval-high v) cql-null))]) (and (pair? j) (car j))))))
              '())])]))

;; ---- as Parameters ------------------------------------------------------------------------------
(define (extension url key value) (hasheq 'url url key value))
(define (only-extension url key value) (hasheq 'extension (list (extension url key value))))

;; typed : parameter CType|#f [always?] -> parameter   with the cqf-cqlType extension, where the
;; static type is known and the FHIR form does not say it (always: for a value with no form)
(define (typed p t [always? #f])
  (if (and t (not (equal? t "Any")) (or always? (not (plain? t))))
      (hash-set p 'extension (list (extension cql-type-url 'valueString (ctype->cql-type t))))
      p))

(define (element-type t) (match t [(vector (or 'list 'interval) el) el] [_ #f]))
(define (field-type t name) (match t [(vector 'tuple fs) (let ([f (assq name fs)]) (and f (cdr f)))] [_ #f]))

(define (value->parameters name v [t #f])
  (cond
    [(or (cql-null? v) (cql-null-list? v))
     (list (typed (hasheq 'name name '_valueBoolean (only-extension absent-url 'valueCode "unknown")) t #t))]
    [(null? v)
     (list (typed (hasheq 'name name '_valueBoolean (only-extension empty-list-url 'valueBoolean #t)) t #t))]
    [(list? v)
     ;; the parameter repeated; an item that is itself a list is a part of `element`s
     (define el (element-type t))
     ;; (an item that is null says the list's type whatever it is: alone, it is written as a null is)
     (append* (for/list ([x (in-list v)])
                (cond [(list? x) (list (typed (hasheq 'name name 'part (value->parameters "element" x el)) t))]
                      [(cql-null? x) (map (lambda (p) (typed p (or t (vector 'list "Any")) #t)) (value->parameters name x #f))]
                      [else (map (lambda (p) (typed p t)) (value->parameters name x el))])))]
    [(cql-tuple? v) (list (typed (tuple-parameter name v t) t (zero? (hash-count (cql-tuple-fields v)))))]
    ;; FHIR has no empty string: a string with no value, said to be a String (null is a boolean
    ;; with no value)
    [(equal? v "") (list (hasheq 'name name '_valueString (only-extension cql-type-url 'valueString "System.String")))]
    [else
     (match (fhir-of v)
       [(? fhir? f) (list (typed (fhir-parameter name f) t))]
       ['parts (list (hasheq 'name name 'part (node-parts v)))]
       [_ (cond [(cql-interval? v)
                 (define el (element-type t))
                 (define (bound label b) (if (and b (not (cql-null? b))) (value->parameters label b el) '()))
                 (list (typed (hasheq 'name name 'part (append (bound "low" (cql-interval-low v)) (bound "high" (cql-interval-high v)))) t #t))]
                [else (list (typed (hasheq 'name name '_valueBoolean (only-extension absent-url 'valueCode "unsupported")) t #t))])])]))

;; fhir-parameter : name Fhir -> parameter
(define (fhir-parameter name f)
  (cond [(fhir-resource? f) (hasheq 'name name 'resource (fhir-json f))]
        [else
         (define key (string-append "value" (capitalized (fhir-type f))))
         (define p (hasheq 'name name (string->symbol key) (fhir-json f)))
         (if (pair? (fhir-extension f))
             (hash-set p (string->symbol (string-append "_" key)) (hasheq 'extension (fhir-extension f)))
             p)]))

;; tuple-parameter : name cql-tuple CType|#f -> parameter   its elements as parts, in the order the
;; type writes them (a value alone does not keep it: by name then)
(define (tuple-parameter name v t)
  (define fields (cql-tuple-fields v))
  (define names (match t
                  [(vector 'tuple fs) (append (filter (lambda (k) (hash-has-key? fields k)) (map car fs))
                                              (sort (filter (lambda (k) (not (assq k fs))) (hash-keys fields)) symbol<?))]
                  [_ (sort (hash-keys fields) symbol<?)]))
  (if (null? names)
      (hasheq 'name name '_valueBoolean (only-extension empty-tuple-url 'valueBoolean #t))
      (hasheq 'name name
              'part (append* (for/list ([k (in-list names)])
                               (value->parameters (symbol->string k) (hash-ref fields k) (field-type t k)))))))

;; node-parts : model-node -> (listof parameter)   a backbone element or an Extension, element by
;; element in the definition's order; an element with no value is left out
(define (node-parts n)
  (define m (model-node-model n))
  ;; its class's elements and those of the classes it is built on (an Extension's `extension`)
  (define names
    (remove-duplicates
     (let loop ([type (model-node-type n)])
       (define ci (and type (model-class m type)))
       (if ci (append (hash-keys (class-info-elements ci)) (loop (class-info-base ci))) '()))))
  (append* (for/list ([e (in-list (in-definition-order (local-name (model-node-type n)) names))])
             (define v (with-handlers ([exn:fail? (lambda (_) cql-null)]) (node-property n e)))
             (cond [(or (cql-null? v) (null? v)) '()]
                   [else (value->parameters e v)]))))

;; in-definition-order : class-local-name (listof element-name) -> (listof element-name)   as the
;; registered FHIR types list them (`Patient.Contact` is the type PatientContact); by name without
(define (in-definition-order local names)
  (define type (string->symbol (regexp-replace* #rx"[.]" (capitalized-steps local) "")))
  (define order
    (if (type-registered? type)
        (append* (for/list ([s (in-list (full-field-specs type))])
                   (cond [(field-spec? s) (list (symbol->string (field-spec-name s)))]
                         [(choice-group? s) (map (lambda (f) (regexp-replace #rx"[A-Z].*$" (symbol->string (field-spec-name f)) "")) (choice-group-members s))]
                         [else '()])))
        '()))
  (define (position e) (or (index-of order e) (length order)))
  (define ordered (sort (sort names string<?) < #:key position))
  ;; an Extension is said by its url first, as the guide writes one
  (if (and (equal? local "Extension") (member "url" ordered)) (cons "url" (remove "url" ordered)) ordered))
(define (capitalized-steps local) (string-join (map capitalized (string-split local ".")) "."))

;; ---- FHIR given as CQL values -------------------------------------------------------------------
(define (fhir-model)
  (define r (release-in-force))
  (find-model "FHIR" (cond [(not r) "4.0.1"]
                           [(equal? (release-name r) "R5") "5.0.0"]
                           [(equal? (release-name r) "R6") "6.0.0-ballot4"]
                           [else "4.0.1"])))

(define (parameters->values params #:model [model #f])
  (define m (or model (fhir-model)))
  (entries->values (hash-ref params 'parameter '()) m))

;; entries->values : (listof parameter) model -> (hash name -> CqlValue)   a name given once is its
;; value, more than once the list of them
(define (entries->values entries m)
  (define names (remove-duplicates (map (lambda (p) (hash-ref p 'name "")) entries)))
  (for/hash ([name (in-list names)])
    (define mine (filter (lambda (p) (equal? (hash-ref p 'name "") name)) entries))
    (define vs (map (lambda (p) (entry-value p m)) mine))
    (values name
            (cond [(and (= (length mine) 1) (eq? (car vs) 'empty-list)) '()]
                  [(and (= (length mine) 1) (not (list-typed? (car mine)))) (car vs)]
                  [else (filter (lambda (v) (not (eq? v 'empty-list))) vs)]))))

(define (extension-of p url) (findf (lambda (e) (equal? (hash-ref e 'url #f) url)) (hash-ref p 'extension '())))
(define (cql-type-of p) (let ([e (extension-of p cql-type-url)]) (and e (hash-ref e 'valueString #f))))
(define (list-typed? p) (let ([t (cql-type-of p)]) (and t (regexp-match? #rx"^List<" t))))

;; entry-value : parameter model -> CqlValue | 'empty-list
(define (entry-value p m)
  (define type (cql-type-of p))
  (define value-key (for/first ([k (in-list (hash-keys p))] #:when (regexp-match? #rx"^value[A-Z]" (symbol->string k))) k))
  (define (marked? url) (for/or ([k (in-list (hash-keys p))] #:when (regexp-match? #rx"^_value" (symbol->string k)))
                          (extension-of (hash-ref p k) url)))
  (cond
    [(hash-ref p 'resource #f) => (lambda (r) (resource-node r m))]
    [(marked? empty-list-url) 'empty-list]
    [(marked? empty-tuple-url) (cql-tuple (hasheq))]
    [(hash-ref p 'part #f)
     => (lambda (parts)
          (cond [(and type (regexp-match? #rx"^Interval<" type))
                 (define vs (entries->values parts m))
                 (cql-interval (hash-ref vs "low" #f) (hash-ref vs "high" #f) #t #t)]
                [(and (pair? parts) (andmap (lambda (x) (equal? (hash-ref x 'name #f) "element")) parts))
                 (let ([v (hash-ref (entries->values parts m) "element")]) (if (list? v) v (list v)))]
                [else (cql-tuple (for/hasheq ([(k v) (in-hash (entries->values parts m))]) (values (string->symbol k) v)))]))]
    [value-key (fhir->value (substring (symbol->string value-key) 5) (hash-ref p value-key) type m)]
    [(and (hash-ref p '_valueString #f) (equal? (cql-type-of (hash-ref p '_valueString)) "System.String")) ""]
    [else cql-null]))

;; resource-node : resource-json model -> model-node|jsexpr
(define (resource-node r m)
  (define rt (hash-ref r 'resourceType #f))
  (if (and m (string? rt)) (model-node m (string-append "FHIR." rt) r) r))

;; fhir->value : Type-name jsexpr cql-type|#f model -> CqlValue   a value given as value<Type>
(define (fhir->value type j cql-type m)
  (define (number n) (if (exact-integer? n) n (or (string->decimal (number->string n)) n)))
  (define (quantity q)
    (and (hash? q) (hash-ref q 'value #f)
         (fp-quantity (let ([n (number (hash-ref q 'value))]) (if (exact-integer? n) (string->decimal (number->string n)) n))
                      (or (hash-ref q 'code #f) (hash-ref q 'unit #f) "1") #f)))
  (define (coding c) (cql-code (hash-ref c 'code #f) (hash-ref c 'system #f) (hash-ref c 'version #f) (hash-ref c 'display #f)))
  (match type
    ["Boolean" j]
    [(or "Integer" "PositiveInt" "UnsignedInt") j]
    ["Integer64" (fp-long (if (string? j) (string->number j) j))]
    ["Decimal" (let ([n (number j)]) (if (exact-integer? n) (string->decimal (number->string n)) n))]
    ["String" (if (equal? cql-type "System.Long") (fp-long (string->number j)) j)]
    ["Date" (or (parse-fp-date j) cql-null)]
    [(or "DateTime" "Instant") (or (parse-fp-datetime j) cql-null)]
    ["Time" (or (parse-fp-time j) cql-null)]
    ["Quantity" (or (quantity j) cql-null)]
    ["Ratio" (cql-ratio (quantity (hash-ref j 'numerator (hasheq))) (quantity (hash-ref j 'denominator (hasheq))))]
    ["Coding" (coding j)]
    ["CodeableConcept" (cql-concept (map coding (hash-ref j 'coding '())) (hash-ref j 'text #f))]
    ["Period"
     ;; an interval of DateTimes, unless it is said to be of Dates
     (define parse (if (equal? cql-type "Interval<System.Date>") parse-fp-date parse-fp-datetime))
     (define (bound k) (let ([s (hash-ref j k #f)]) (and (string? s) (parse s))))
     (cql-interval (bound 'start) (bound 'end) #t #t)]
    ["Range"
     (define (bound k)
       (define q (hash-ref j k #f))
       (cond [(not (hash? q)) #f]
             [(or (hash-ref q 'code #f) (hash-ref q 'unit #f)) (quantity q)]
             [else (let ([n (hash-ref q 'value #f)]) (and n (number n)))]))
     (cql-interval (bound 'low) (bound 'high) #t #t)]
    [(or "Code" "Uri" "Url" "Canonical" "Id" "Markdown" "Oid" "Uuid" "Base64Binary") j]
    ;; any other datatype is the model's value of that type
    [_ (if m (model-node m (string-append "FHIR." type) j) j)]))

(module+ test
  (require rackunit)
  (check-equal? (ctype->cql-type (vector 'list "FHIR.Observation")) "List<FHIR.Observation>")
  (check-equal? (ctype->cql-type (vector 'tuple (list (cons 'id "Integer") (cons 'tags (vector 'list "String")))))
                "Tuple{id:System.Integer,tags:List<System.String>}")
  (check-equal? (ctype->cql-type (vector 'interval "Date")) "Interval<System.Date>")
  ;; what needs its CQL type said
  (check-true (plain? "Integer"))
  (check-true (plain? (vector 'list "FHIR.Observation")))
  (check-true (plain? (vector 'interval "DateTime")))
  (check-false (plain? (vector 'interval "Date")))
  (check-false (plain? "Long"))
  (check-false (plain? (vector 'list (vector 'list "Integer"))))
  (check-true (plain? (vector 'tuple (list (cons 'x "Integer")))))
  (check-false (plain? (vector 'tuple (list (cons 'x (vector 'list "Integer"))))))
  ;; a decimal's digits: said where the JSON number would not show them
  (define (decimal s) (let-values ([(j e) (decimal-json (string->decimal s))]) (list j (map (lambda (x) (hash-ref x 'valueInteger)) e))))
  (check-equal? (decimal "10.0") '(10.0 ()))
  (check-equal? (decimal "10.0000") '(10.0 (4)))
  (check-equal? (decimal "1.50") '(1.5 (2)))
  (check-equal? (decimal "1.25") '(1.25 ()))
  ;; a time or dateTime with an hour has minutes and seconds
  (check-equal? (moment-json (parse-fp-time "10:30")) "10:30:00")
  (check-equal? (moment-json (parse-fp-datetime "2024-01-01T10:30Z")) "2024-01-01T10:30:00Z")
  (check-equal? (moment-json (parse-fp-datetime "2024-01-01T10:30:00Z")) "2024-01-01T10:30:00Z")
  (check-equal? (moment-json (parse-fp-date "2024-01")) "2024-01")
  ;; values in, values out
  (define ps (hasheq 'parameter
                     (list (hasheq 'name "Measurement Period" 'valuePeriod (hasheq 'start "2024-01-01T00:00:00Z" 'end "2024-12-31T23:59:59Z"))
                           (hasheq 'name "Threshold" 'valueDecimal 9.5)
                           (hasheq 'name "Codes" 'valueCoding (hasheq 'system "http://loinc.org" 'code "4548-4"))
                           (hasheq 'name "Codes" 'valueCoding (hasheq 'system "http://loinc.org" 'code "17856-6"))
                           (hasheq 'name "Big" 'valueString "10" 'extension (list (extension cql-type-url 'valueString "System.Long")))
                           (hasheq 'name "None" '_valueBoolean (only-extension empty-list-url 'valueBoolean #t))
                           (hasheq 'name "Pair" 'part (list (hasheq 'name "x" 'valueInteger 1) (hasheq 'name "y" 'valueString "a"))))))
  (define vs (parameters->values ps))
  (check-true (cql-interval? (hash-ref vs "Measurement Period")))
  (check-equal? (hash-ref vs "Threshold") (string->decimal "9.5"))
  (check-equal? (map cql-code-code (hash-ref vs "Codes")) '("4548-4" "17856-6"))
  (check-equal? (hash-ref vs "Big") (fp-long 10))
  (check-equal? (hash-ref vs "None") '())
  (check-equal? (hash-ref vs "Pair") (cql-tuple (hasheq 'x 1 'y "a")))
  ;; and back: what was given is what is written (the Long says its type only when it is known)
  (check-equal? (value->parameters "Threshold" (hash-ref vs "Threshold")) (list (hasheq 'name "Threshold" 'valueDecimal 9.5)))
  (check-equal? (value->parameters "Measurement Period" (hash-ref vs "Measurement Period"))
                (list (hasheq 'name "Measurement Period" 'valuePeriod (hasheq 'start "2024-01-01T00:00:00Z" 'end "2024-12-31T23:59:59Z"))))
  (check-equal? (value->parameters "Big" (hash-ref vs "Big") "Long")
                (list (hasheq 'name "Big" 'valueString "10" 'extension (list (extension cql-type-url 'valueString "System.Long")))))
  (check-equal? (value->parameters "None" '() (vector 'list "Integer"))
                (list (hasheq 'name "None" '_valueBoolean (only-extension empty-list-url 'valueBoolean #t)
                              'extension (list (extension cql-type-url 'valueString "List<System.Integer>")))))
  (check-equal? (value->parameters "Pair" (hash-ref vs "Pair") (vector 'tuple (list (cons 'y "String") (cons 'x "Integer"))))
                (list (hasheq 'name "Pair" 'part (list (hasheq 'name "y" 'valueString "a") (hasheq 'name "x" 'valueInteger 1)))))
  ;; as FHIR JSON values
  (check-equal? (value->fhir-json (list 1 2)) '(1 2))
  (check-equal? (value->fhir-json cql-null) '())
  (check-equal? (value->fhir-json (cql-code "4548-4" "http://loinc.org" #f #f)) (list (hasheq 'system "http://loinc.org" 'code "4548-4")))
  (check-equal? (value->fhir-json (fp-quantity (string->decimal "5") "mg" #f)) (list (hasheq 'value 5 'system ucum-url 'code "mg")))
  (check-equal? (value->fhir-json (fp-quantity (string->decimal "5.0") "mg" #f)) (list (hasheq 'value 5.0 'system ucum-url 'code "mg")))
  ;; the empty string, which FHIR does not have
  (check-equal? (value->fhir-json "") '())
  (check-equal? (value->parameters "S" "") (list (hasheq 'name "S" '_valueString (only-extension cql-type-url 'valueString "System.String"))))
  (check-equal? (hash-ref (parameters->values (hasheq 'resourceType "Parameters" 'parameter (value->parameters "S" ""))) "S") "")
  ;; a vocabulary reference is System's; FHIR's own CodeSystem is a resource
  (check-equal? (value->parameters "V" (cql-obj "{urn:hl7-org:elm-types:r1}ValueSet" (hasheq 'id "http://example.org/vs")))
                (list (hasheq 'name "V" 'valueCanonical "http://example.org/vs")))
  (check-equal? (value->parameters "C" (cql-obj "{http://hl7.org/fhir}CodeSystem" (hasheq 'name (cql-obj "{http://hl7.org/fhir}string" (hasheq 'value "X")))))
                (list (hasheq 'name "C" 'resource (hasheq 'resourceType "CodeSystem" 'name "X"))))
  ;; a profile of Quantity that `value[x]` does not name is a Quantity
  (check-equal? (value->parameters "Q" (cql-obj "{http://hl7.org/fhir}SimpleQuantity" (hasheq 'value (cql-obj "{http://hl7.org/fhir}decimal" (hasheq 'value (string->decimal "5.0"))))))
                (list (hasheq 'name "Q" 'valueQuantity (hasheq 'value 5.0))))
  ;; a list of one null is not a null
  (let ([ps (value->parameters "L" (list cql-null) (vector 'list "Integer"))])
    (check-equal? ps (list (hasheq 'name "L" '_valueBoolean (only-extension absent-url 'valueCode "unknown")
                                   'extension (list (extension cql-type-url 'valueString "List<System.Integer>")))))
    (check-equal? (hash-ref (parameters->values (hasheq 'resourceType "Parameters" 'parameter ps)) "L") (list cql-null))))
