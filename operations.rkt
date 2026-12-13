#lang racket/base

;;; operations.rkt — Library/$evaluate and $cql: the two operations of "Using CQL with FHIR"
;;; (hl7.fhir.uv.cql 2.0.0), as operation values (fhir/operation) on the guide's own
;;; OperationDefinitions (guides/cql/operations.rkt, generated from the guide's package: target.rkt).
;;;
;;;   (apply-operation "Library/$evaluate" library #:subject "Patient/123" #:parameters ps)
;;;   (apply-operation "$cql" #:expression "AgeInYears() >= 18" #:subject "Patient/123")
;;;
;;; Both answer a Parameters resource written by the guide's mapping of CQL values to FHIR
;;; (fhir-values.rkt), and take their `parameters` by the same mapping read the other way.
;;;
;;;   $evaluate   the Library it is applied to (instance level), or `library` (a resource), or `url`
;;;               (a canonical, found in the data source or among registered Libraries). Every
;;;               public definition, or those named by `expression`; `includePrivate`.
;;;   $cql        one CQL expression, read as a definition of a library made for the call: it
;;;               includes FHIRHelpers and each `library` given (by url, under `name`), declares
;;;               each of `parameters` with the type of the value given, and is in the Patient
;;;               context (the subject's records when one is named, else all the data).
;;;
;;; Where the data comes from, for both: `data` (a Bundle) first, then `current-data-source` unless
;;; `useServerData` is false. A definition whose evaluation fails does not fail the others: its
;;; parameter holds an OperationOutcome saying why.
;;;
;;; Not done, and refused by name: `prefetchData`, `dataEndpoint`, `contentEndpoint`,
;;; `terminologyEndpoint`.

(require racket/list racket/match racket/string
         (only-in "guides/cql/operations.rkt" evaluate-definition cql-definition)
         (only-in "guides/cql/codes.rkt" code:issue-type code:issue-severity)
         fhir/operation fhir/context fhir/data-source fhir/expression
         (only-in fhirpath/decimal fp-decimal?)
         (only-in fhirpath/value fp-long? fp-quantity?)
         (only-in fhirpath/temporal-ops moment? moment-kind)
         "value.rkt"
         (only-in "model/modelinfo.rkt" model-version)
         (only-in "library.rkt" cql->library)
         (only-in "expression.rkt" library-results library-problems)
         (only-in "fhir-values.rkt" value->parameters parameters->values fhir-model))

(provide $evaluate $cql
         ;; results->parameters : (listof Result) -> Parameters   (cql/expression `library-results`)
         results->parameters)

;; The two OperationDefinitions are the guide's own, generated from its package
;; (guides/cql/operations.rkt; target.rkt): `evaluate-definition`, `cql-definition`.

;; ---- what both take -----------------------------------------------------------------------------
(define unheld '("prefetchData" "dataEndpoint" "contentEndpoint" "terminologyEndpoint"))
(define (refuse-unheld! code in)
  (for ([name (in-list unheld)] #:when (pair? (hash-ref in name '())))
    (operation-error (code:issue-type "not-supported") "$~a: `~a` is not supported: give the data as `data` (a Bundle), or have it in the data source" code name)))

;; evaluation-data : Inputs -> DataSource   `data` first, then the data source unless told not to
(define (evaluation-data in)
  (define bundle (input in "data"))
  (define given (and (hash? bundle) (resources->data-source (list bundle))))
  (define server? (not (eq? (input in "useServerData" #t) #f)))
  (cond [(and given server?) (layered-data-source given (current-data-source))]
        [given given]
        [server? (current-data-source)]
        [else empty-data-source]))

;; evaluation-context : Inputs (listof Library) -> Context   the libraries given with the call are
;; content ahead of the data source's
(define (evaluation-context in libraries)
  (define parameters (let ([p (input in "parameters")]) (if (hash? p) (parameters->values p) (hash))))
  (make-context #:subject (input in "subject") #:parameters parameters
                #:data (evaluation-data in)
                #:content (if (null? libraries)
                              (current-data-source)
                              (layered-data-source (resources->data-source libraries) (current-data-source)))))

;; results->parameters : (listof Result) -> Parameters
(define (results->parameters results)
  (hasheq 'resourceType "Parameters"
          'parameter
          (append* (for/list ([r (in-list results)])
                     (match-define (list name value type) r)
                     (if (exn? value)
                         (list (hasheq 'name name 'resource (outcome (code:issue-severity "error") (code:issue-type "exception") (exn-message value))))
                         (value->parameters name value type))))))

;; refused : thunk code -> value   what the seam refuses (a Library that is not there, a name it
;; does not define) is the caller's, not a failure of the server
(define (refused code thunk)
  (with-handlers ([exn:fail:expression?
                   (lambda (e)
                     (operation-error (case (exn:fail:expression-kind e) [(no-library no-definition) (code:issue-type "not-found")] [else (code:issue-type "invalid")])
                                      "$~a: ~a" code (exn-message e)))])
    ;; a DateTime written without a time zone takes the evaluation's: the caller's
    ;; (`current-evaluation-offset`), else UTC, as a server with no zone of its own answers
    (parameterize ([current-evaluation-offset (or (current-evaluation-offset) 0)])
      (thunk))))

;; ---- Library/$evaluate --------------------------------------------------------------------------
(define $evaluate
  (make-operation
   evaluate-definition
   (lambda (in subject)
     (refuse-unheld! "evaluate" in)
     (define given (or subject (input in "library")))
     (define url (input in "url"))
     (when (and (hash? (input in "library")) url)
       (operation-error (code:issue-type "invalid") "$evaluate: give `url` or `library`, not both"))
     (define key (cond [(hash? given) (or (hash-ref given 'url #f) (hash-ref given 'name #f)
                                          (operation-error (code:issue-type "invalid") "$evaluate: the Library given has neither a url nor a name"))]
                       [(string? url) url]
                       [else (operation-error (code:issue-type "invalid") "$evaluate: name the Library: apply it to one, or give `url` or `library`")]))
     (define ctx (evaluation-context in (if (hash? given) (list given) '())))
     (define names (let ([ns (hash-ref in "expression" '())]) (and (pair? ns) ns)))
     (refused "evaluate"
              (lambda ()
                (results->parameters
                 (library-results ctx key #:names names #:private? (eq? (input in "includePrivate" #f) #t))))))))

;; ---- $cql ---------------------------------------------------------------------------------------
;; type-text : CqlValue -> string   the CQL type a parameter is declared with, from the value given
(define (type-text v)
  (cond [(boolean? v) "Boolean"]
        [(exact-integer? v) "Integer"]
        [(fp-long? v) "Long"]
        [(fp-decimal? v) "Decimal"]
        [(string? v) "String"]
        [(moment? v) (case (moment-kind v) [(date) "Date"] [(time) "Time"] [else "DateTime"])]
        [(fp-quantity? v) "System.Quantity"]
        [(cql-ratio? v) "System.Ratio"]
        [(cql-code? v) "System.Code"]
        [(cql-concept? v) "System.Concept"]
        [(cql-interval? v)
         (define b (or (cql-interval-low v) (cql-interval-high v)))
         (format "Interval<~a>" (if b (type-text b) "Any"))]
        [(pair? v) (format "List<~a>" (type-text (car v)))]
        [(null? v) "List<Any>"]
        [(cql-tuple? v)
         (format "Tuple { ~a }" (string-join (for/list ([k (in-list (sort (hash-keys (cql-tuple-fields v)) symbol<?))])
                                               (format "~a ~a" (quoted (symbol->string k)) (type-text (hash-ref (cql-tuple-fields v) k))))
                                             ", "))]
        [(model-node? v) (model-node-type v)]
        [else "Any"]))
(define (quoted name) (string-append "\"" (regexp-replace* #rx"\"" name "\\\\\"") "\""))

;; included : Inputs Context -> (listof (list cql-name version|#f alias))   each `library` given: its
;; url, and the name it is known by in the expression (its own, unless `name` says another)
(define (included in ctx)
  (for/list ([l (in-list (hash-ref in "library" '()))])
    (define-values (url alias)
      (cond [(string? l) (values l #f)]
            [(hash? l)
             (define parts (hash-ref l 'part '()))
             (define (part name key) (for/first ([p (in-list parts)] #:when (equal? (hash-ref p 'name #f) name)) (hash-ref p key #f)))
             (values (or (part "url" 'valueCanonical) (part "url" 'valueUri) (part "url" 'valueString) (hash-ref l 'url #f))
                     (or (part "name" 'valueString) (hash-ref l 'name #f)))]
            [else (values #f #f)]))
    (define lib (and (string? url) (context-definition ctx "Library" url)))
    (unless lib (operation-error (code:issue-type "not-found") "$cql: Library ~a is not in the data source" (or url "(no url)")))
    (define name (or (hash-ref lib 'name #f) (operation-error (code:issue-type "invalid") "$cql: Library ~a has no name" url)))
    (list name (hash-ref lib 'version #f) (or alias name))))

(define adhoc-base "urn:cql-operation")
(define adhoc-name "CqlOperation")

;; expression-library : text Inputs Context -> string   the library made for one call
(define (expression-library text in ctx)
  (define version (let ([m (fhir-model)]) (if m (model-version m) "4.0.1")))
  (string-join
   (append (list (format "library ~a" adhoc-name)
                 (format "using FHIR version '~a'" version)
                 (format "include FHIRHelpers version '~a'" version))
           (for/list ([i (in-list (included in ctx))])
             (format "include ~a~a called ~a" (quoted (first i)) (if (second i) (format " version '~a'" (second i)) "") (quoted (third i))))
           (for/list ([(name value) (in-hash (context-parameters ctx))])
             (format "parameter ~a ~a" (quoted name) (type-text value)))
           (list "context Patient"
                 (format "define \"return\":\n~a" text)))
   "\n"))

(define $cql
  (make-operation
   cql-definition
   (lambda (in _subject)
     (refuse-unheld! "cql" in)
     (define text (or (input in "expression") (operation-error (code:issue-type "invalid") "$cql: `expression` is required")))
     (define outer (evaluation-context in '()))
     (define library (cql->library (expression-library text in outer) #:library-base adhoc-base))
     (define ctx (context-with outer #:content (layered-data-source (resources->data-source (list library)) (context-content outer))))
     (define key (hash-ref library 'url))
     (refused "cql"
              (lambda ()
                (define problems (library-problems ctx key))
                (when (pair? problems)
                  (operation-error (code:issue-type "invalid") "$cql: ~a" (regexp-replace #rx"^in define \"return\": " (car problems) "")))
                (define result (car (library-results ctx key #:names '("return"))))
                (when (exn? (second result))
                  (operation-error (code:issue-type "exception") "$cql: ~a" (exn-message (second result))))
                (results->parameters (list result)))))))

(register-operation! $evaluate)
(register-operation! $cql)
