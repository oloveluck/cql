#lang racket/base

;;; core-package.rkt — CQL's FHIR model for a FHIR version, made from that version's core package.
;;;
;;; The reference CQL translator ships a ModelInfo for FHIR 4.0.1 (fhir-modelinfo-4.0.1.xml.gz here)
;;; and none for R5 or R6. A ModelInfo for FHIR is itself generated from the StructureDefinitions of
;;; a FHIR release, so this does the same for any release, by the rules the 4.0.1 document shows:
;;;
;;; - a class `FHIR.<Type>` for every primitive type, datatype and resource the package defines
;;;   (a StructureDefinition of kind primitive-type, complex-type or resource that is a type of its
;;;   own, not a profile), its base the type it specializes (`System.Any` at the root); and for the
;;;   two profiles of Quantity FHIR's elements name as types (SimpleQuantity, MoneyQuantity) a class
;;;   with no elements of its own;
;;; - an element with children is a class named by its path, each step capitalised
;;;   (`FHIR.Observation.ReferenceRange`), its base the element's own type (BackboneElement, Element);
;;;   an element that says `contentReference` is the class of the element it names;
;;; - an element's type is `FHIR.<code>`; several types are a choice and the element's name loses
;;;   its `[x]`; a maximum other than 1 is a list; a Quantity profiled as SimpleQuantity is
;;;   `FHIR.SimpleQuantity`. A primitive's `value` is the System type it holds;
;;; - a resource is retrievable, by its primary code path;
;;; - how a record relates to the Patient (Practitioner, Encounter, Device, RelatedPerson)
;;;   compartment: for each search parameter the package's CompartmentDefinition names for the
;;;   type, the element paths its SearchParameter's expression walks (`agent.who`; the 4.0.1
;;;   document names the path's last step, and for a filtered path a fragment of the filter);
;;; - the conversions to System types are FHIRHelpers', one for each primitive by the System type
;;;   its value is, and for Coding, CodeableConcept, Quantity, Period, Range and Ratio.
;;;
;;; ONE DEPARTURE from the 4.0.1 document, on purpose: a `code` element bound to a required value
;;; set is `FHIR.code` here. The reference's generator makes a class for each such value set
;;; (`FHIR.AdministrativeGender`: some 600 classes, and an overload of FHIRHelpers.ToString for each);
;;; nothing in FHIR names those classes, and a library reads the element the same way either way
;;; (`Patient.gender = 'female'`).
;;;
;;; The primary code paths are not in a core package (the reference's generator is given a table):
;;; `primary-code-path` takes what the 4.0.1 document says of a class of the same name — its path
;;; while that element is still there, or none — and for a class 4.0.1 does not have, `code`, else
;;; `type`, when the class has such an element that holds codes. An element that became a
;;; CodeableReference is read through its `concept`.
;;;
;;; `racket model/core-package.rkt <version> <out.rktd>` writes the ModelForm (modelinfo.rkt reads
;;; it); tests/core-model-test.rkt holds the generator to the reference's 4.0.1 document.

(require racket/contract racket/list racket/string racket/match racket/pretty
         (only-in "modelinfo.rkt" search-path->paths)
         (only-in fhir/package read-package)
         (only-in fhir/spec-package spec-package-path))

(provide
 (contract-out
  ;; core-package->form : package version [#:code-paths (hash class-name -> path|#f)] -> ModelForm
  ;; the FHIR model of the package's FHIR release, named by `version`
  [core-package->form (->* (path-string? string?) (#:code-paths (hash/c string? (or/c string? #f))) list?)]
  ;; core-package-of : version -> path | #f   the installed core package of a FHIR version
  [core-package-of (-> string? (or/c path? #f))]
  ;; reference-code-paths : ModelForm -> (hash class-name -> path|#f)   what a model form says of
  ;; each of its classes' primary code path (the 4.0.1 document's: what a newer release starts from)
  [reference-code-paths (-> list? (hash/c string? (or/c string? #f)))]))

(define fhir-url "http://hl7.org/fhir")
(define sd-prefix "http://hl7.org/fhir/StructureDefinition/")

(define (core-package-of version)
  (spec-package-path (cond [(regexp-match? #rx"^4[.]" version) "hl7.fhir.r4.core.tgz"]
                           [(regexp-match? #rx"^6[.]" version) "hl7.fhir.r6.core.tgz"]
                           [else "hl7.fhir.r5.core.tgz"])
                     #:optional? #t))

;; ---- the package --------------------------------------------------------------------------------
;; A Definitions is (definitions types compartments searches):
;;   types        : (listof jsexpr)   the StructureDefinitions that become classes, by name
;;   compartments : (listof jsexpr)   the CompartmentDefinitions
;;   searches     : hash code -> (listof jsexpr)   the SearchParameters by their code
(struct definitions (types compartments searches))

;; read-definitions : package -> Definitions
(define (read-definitions package)
  (define-values (_manifest resources _examples)
    (read-package package #:select (lambda (f) (regexp-match? #rx"^(StructureDefinition|CompartmentDefinition|SearchParameter)-" f))))
  (define all (map cdr resources))
  (define (of type) (filter (lambda (r) (equal? (hash-ref r 'resourceType #f) type)) all))
  (definitions (sort (filter own-type? (of "StructureDefinition")) string<? #:key type-name)
               (sort (of "CompartmentDefinition") string<? #:key (lambda (c) (hash-ref c 'code "")))
               (for/fold ([h (hash)]) ([sp (in-list (of "SearchParameter"))])
                 (hash-update h (hash-ref sp 'code "") (lambda (l) (cons sp l)) '()))))

;; own-type? : StructureDefinition -> boolean   a type of its own (not a profile, not a logical
;; model), or one of the Quantity profiles elements name as their type
(define (own-type? sd)
  (and (member (hash-ref sd 'kind #f) '("primitive-type" "complex-type" "resource"))
       (regexp-match? #rx"^http://hl7[.]org/fhir/StructureDefinition/" (hash-ref sd 'url ""))
       (or (not (equal? (hash-ref sd 'derivation #f) "constraint"))
           (quantity-profile? sd))))
(define (quantity-profile? sd)
  (and (equal? (hash-ref sd 'type #f) "Quantity") (member (hash-ref sd 'id #f) '("SimpleQuantity" "MoneyQuantity")) #t))
;; type-name : StructureDefinition -> string   what the class is called (a profile by its id)
(define (type-name sd) (if (quantity-profile? sd) (hash-ref sd 'id) (hash-ref sd 'type)))

;; ---- classes ------------------------------------------------------------------------------------
(define (fhir name) (string-append "FHIR." name))
(define (cap s) (if (string=? s "") s (string-append (string-upcase (substring s 0 1)) (substring s 1))))
(define (last-segment url) (last (string-split (car (string-split url "|")) "/")))
;; class-of-path : element path -> class name   `Observation.referenceRange` -> FHIR.Observation.ReferenceRange
(define (class-of-path path)
  (define steps (string-split path "."))
  (fhir (string-join (cons (car steps) (map cap (cdr steps))) ".")))

;; the System type a primitive's `value` is (the reference's table: a uri, an id, a code are text)
(define primitive-values
  (hash "boolean" "System.Boolean" "integer" "System.Integer" "positiveInt" "System.Integer"
        "unsignedInt" "System.Integer" "integer64" "System.Long" "decimal" "System.Decimal"
        "date" "System.Date" "dateTime" "System.DateTime" "instant" "System.DateTime" "time" "System.Time"))
(define (primitive-value name) (hash-ref primitive-values name "System.String"))

;; type-classes : StructureDefinition -> (listof TypeForm)   the type's class and a class for each
;; of its elements that has children, in the definition's order
(define (type-classes sd code-paths compartments searches)
  (define name (type-name sd))
  (define elements (if (quantity-profile? sd) '() (hash-ref (hash-ref sd 'differential (hasheq)) 'element '())))
  (define paths (map (lambda (e) (hash-ref e 'path)) elements))
  (define (children-of path)
    (define prefix (string-append path "."))
    (for/list ([e (in-list elements)]
               #:unless (equal? (hash-ref e 'max #f) "0")           ; xhtml takes no extension
               #:when (let ([p (hash-ref e 'path)])
                        (and (string-prefix? p prefix) (not (string-contains? (substring p (string-length prefix)) ".")))))
      e))
  (define (parent? path) (ormap (lambda (p) (string-prefix? p (string-append path "."))) paths))
  (define (element-form e)
    (define path (hash-ref e 'path))
    (define step (last (string-split path ".")))
    (list (regexp-replace #rx"\\[x\\]$" step "")
          (many e (cond [(parent? path) (class-of-path path)]
                        [(hash-ref e 'contentReference #f) => (lambda (ref) (class-of-path (last (string-split ref "#"))))]
                        [else (element-type sd e)]))
          #f))
  (define primitive? (equal? (hash-ref sd 'kind #f) "primitive-type"))
  (define resource? (equal? (hash-ref sd 'kind #f) "resource"))
  (define own (map element-form (children-of name)))
  (define class-elements
    ;; a primitive that only narrows another (positiveInt: an integer) restates its value
    (if (and primitive? (null? own)) (list (list "value" (primitive-value name) #f)) own))
  (define root
    (list 'type (fhir name) (base-class sd) (hash-ref sd 'url) name
          (and (not primitive?) (primary-code-path name class-elements code-paths))
          (and resource? (or (not (hash-ref sd 'abstract #f)) (equal? name "Resource")))
          class-elements
          (if resource? (relationships name compartments searches) '())
          '()
          #f))
  (cons root
        (for/list ([e (in-list elements)] #:when (and (parent? (hash-ref e 'path)) (not (equal? (hash-ref e 'path) name))))
          (define path (hash-ref e 'path))
          (list 'type (class-of-path path) (fhir (backbone-base e)) #f #f #f #f (map element-form (children-of path)) '() '() #f))))

;; base-class : StructureDefinition -> class name   the type it specializes; the root is System.Any
(define (base-class sd)
  (define base (hash-ref sd 'baseDefinition #f))
  (if base (fhir (last-segment base)) "System.Any"))
;; backbone-base : element -> type name   the type an element with children is written as
(define (backbone-base e)
  (match (hash-ref e 'type '())
    [(list t) (hash-ref t 'code "BackboneElement")]
    [_ "BackboneElement"]))

;; many : element TypeSpec -> TypeSpec   a list when the element repeats
(define (many e spec) (if (equal? (hash-ref e 'max "1") "1") spec (list 'list spec)))

;; element-type : StructureDefinition element -> TypeSpec   one type, or a choice of them
(define (element-type sd e)
  (define path (hash-ref e 'path))
  (define specs (remove-duplicates (for/list ([t (in-list (hash-ref e 'type '()))]) (type-spec sd path t))))
  (match specs
    ['() "System.Any"]
    [(list one) one]
    [several (cons 'choice several)]))

;; type-spec : StructureDefinition path type -> class name   a FHIR type is its class. A FHIRPath
;; System type (`http://hl7.org/fhirpath/System.String`) is, for a primitive's value, the System
;; type a primitive of that name holds; for an element, the FHIR type its definition names beside
;; it (Extension.url: uri) — but an `id` is a resource's FHIR `id` and otherwise plain text, as
;; the 4.0.1 document has them
(define (type-spec sd path t)
  (define code (hash-ref t 'code ""))
  (cond [(regexp-match #rx"^http://hl7[.]org/fhirpath/System[.](.*)$" code)
         (cond [(equal? (hash-ref sd 'kind #f) "primitive-type") (primitive-value (type-name sd))]
               [(equal? path "Resource.id") "FHIR.id"]
               [(regexp-match? #rx"[.]id$" path) "System.String"]
               [(fhir-type t) => fhir]
               [else "System.String"])]
        [(and (equal? code "Quantity") (member (string-append sd-prefix "SimpleQuantity") (hash-ref t 'profile '())))
         "FHIR.SimpleQuantity"]
        [else (fhir code)]))

;; fhir-type : type -> name | #f   the FHIR type an element of a System type is said to be
;; (the structuredefinition-fhir-type extension)
(define (fhir-type t)
  (for/or ([x (in-list (hash-ref t 'extension '()))])
    (and (equal? (hash-ref x 'url #f) "http://hl7.org/fhir/StructureDefinition/structuredefinition-fhir-type")
         (or (hash-ref x 'valueUrl #f) (hash-ref x 'valueUri #f)))))

;; ---- the primary code path ---------------------------------------------------------------------
;; the classes whose values are codes: what a retrieve's code filter can be asked of
(define code-types '("FHIR.CodeableConcept" "FHIR.Coding" "FHIR.code"))
(define (item-spec spec) (match spec [(list 'list t) t] [t t]))
(define (element-spec elements name) (let ([e (assoc name elements)]) (and e (item-spec (cadr e)))))
(define (holds-codes? spec)
  (match spec
    [(? string? s) (and (member s code-types) #t)]
    [(list 'choice ts ...) (and (ormap (lambda (t) (member t code-types)) ts) #t)]
    [_ #f]))

;; primary-code-path : class-name elements table -> path | #f   what the table says of the class:
;; its path while its first element is still the class's (through `concept` where it became a
;; CodeableReference), or none; for a class the table lacks, `code` or `type` when that element
;; holds codes
(define (primary-code-path name elements table)
  (define (usable path)
    (define first-step (car (string-split path ".")))
    (define spec (element-spec elements first-step))
    (cond [(not spec) #f]
          [(equal? spec "FHIR.CodeableReference") (if (string-contains? path ".") #f (string-append path ".concept"))]
          [else path]))
  (if (hash-has-key? table name)
      (let ([stated (hash-ref table name)]) (and stated (usable stated)))
      (for/or ([candidate (in-list '("code" "type"))])
        (define spec (element-spec elements candidate))
        (cond [(not spec) #f]
              [(holds-codes? spec) candidate]
              [(equal? spec "FHIR.CodeableReference") (string-append candidate ".concept")]
              [else #f]))))

(define (reference-code-paths form)
  (for/hash ([t (in-list (cdr (assq 'types (filter pair? form))))])
    (values (regexp-replace #rx"^[^.]*[.]" (cadr t) "") (list-ref t 5))))

;; ---- compartments ------------------------------------------------------------------------------
;; the contexts a library may be written in, and the compartment each is
(define contexts '(("Practitioner" . "Practitioner") ("Device" . "Device") ("Patient" . "Patient")
                   ("Encounter" . "Encounter") ("RelatedPerson" . "RelatedPerson")))

;; compartment-params : type-name compartments -> (listof (cons context param))
(define (compartment-params name compartments)
  (for*/list ([c (in-list compartments)]
              [context (in-value (cdr (or (assoc (hash-ref c 'code "") contexts) '(#f . #f))))] #:when context
              [r (in-list (hash-ref c 'resource '()))] #:when (equal? (hash-ref r 'code #f) name)
              [p (in-list (hash-ref r 'param '()))]
              #:unless (regexp-match? #rx"^{" p))          ; `{def}`: the resource itself
    (cons context p)))
;; relationships : type-name compartments searches -> (listof (list context path))   for each
;; parameter a compartment names, the element paths its expression walks from the type (the
;; parameter's own name when no SearchParameter of the package gives it a path)
(define (relationships name compartments searches)
  (remove-duplicates
   (for*/list ([cp (in-list (compartment-params name compartments))]
               [path (in-list (let ([expression (search-path name (hash-ref searches (cdr cp) '()))])
                                (if expression (search-path->paths expression) (list (cdr cp)))))])
     (list (car cp) path))))
;; search-path : type-name (listof SearchParameter) -> path | #f   the branches of the parameter's
;; expression that begin at the type, without it (`Encounter.subject.where(resolve() is Patient)`)
(define (search-path name parameters)
  (define prefix (string-append name "."))
  (define branches
    (remove-duplicates
     (for*/list ([sp (in-list parameters)] #:when (member name (hash-ref sp 'base '()))
                 [b (in-list (map string-trim (regexp-split #rx"\\|" (hash-ref sp 'expression ""))))]
                 #:when (string-prefix? b prefix))
       (substring b (string-length prefix)))))
  (and (pair? branches) (string-join branches "|")))

;; ---- conversions and contexts ------------------------------------------------------------------
(define value-conversions
  (hash "System.String" "FHIRHelpers.ToString" "System.Boolean" "FHIRHelpers.ToBoolean"
        "System.Integer" "FHIRHelpers.ToInteger" "System.Long" "FHIRHelpers.ToLong"
        "System.Decimal" "FHIRHelpers.ToDecimal" "System.Date" "FHIRHelpers.ToDate"
        "System.DateTime" "FHIRHelpers.ToDateTime" "System.Time" "FHIRHelpers.ToTime"))
(define datatype-conversions
  '(("FHIR.Coding" "System.Code" "FHIRHelpers.ToCode")
    ("FHIR.CodeableConcept" "System.Concept" "FHIRHelpers.ToConcept")
    ("FHIR.Quantity" "System.Quantity" "FHIRHelpers.ToQuantity")
    ("FHIR.Period" "Interval<System.DateTime>" "FHIRHelpers.ToInterval")
    ("FHIR.Range" "Interval<System.Quantity>" "FHIRHelpers.ToInterval")
    ("FHIR.Ratio" "System.Ratio" "FHIRHelpers.ToRatio")))
;; conversions : (listof StructureDefinition) -> (listof (list from to function))
(define (conversions types)
  (define names (map type-name types))
  (append (filter (lambda (c) (member (substring (car c) 5) names)) datatype-conversions)
          (for/list ([sd (in-list types)] #:when (equal? (hash-ref sd 'kind #f) "primitive-type"))
            (define system (primitive-value (type-name sd)))
            (list (fhir (type-name sd)) system (hash-ref value-conversions system)))))

(define (context-forms types)
  (define names (map type-name types))
  (for/list ([c (in-list contexts)] #:when (member (car c) names))
    (list (car c) "id" (and (equal? (car c) "Patient") "birthDate.value") (fhir (car c)))))

;; ---- the form -----------------------------------------------------------------------------------
(define (core-package->form package version #:code-paths [code-paths (hash)])
  (define defs (read-definitions package))
  (define types (definitions-types defs))
  `(model "FHIR" ,fhir-url ,version
          (required)
          (patient "FHIR.Patient" "birthDate.value")
          (target #f)
          (types ,@(append-map (lambda (sd) (type-classes sd code-paths (definitions-compartments defs) (definitions-searches defs)))
                               types))
          (conversions ,@(conversions types))
          (contexts ,@(context-forms types))))

(module+ main
  (require racket/runtime-path)
  (define-runtime-path reference "fhir-4.0.1.rktd")
  (define args (current-command-line-arguments))
  (unless (= (vector-length args) 2)
    (eprintf "usage: racket model/core-package.rkt <FHIR version> <out.rktd>\n")
    (exit 2))
  (define version (vector-ref args 0))
  (define package (or (core-package-of version)
                      (begin (eprintf "no core package is installed for FHIR ~a\n" version) (exit 1))))
  (define form (core-package->form package version #:code-paths (reference-code-paths (call-with-input-file reference read))))
  (call-with-output-file (vector-ref args 1) #:exists 'truncate
    (lambda (o)
      (fprintf o ";; GENERATED by core-package.rkt from ~a (FHIR ~a) — do not edit\n"
               (let-values ([(_b name _d) (split-path package)]) name) version)
      (parameterize ([pretty-print-columns 200]) (pretty-write form o))))
  (define (clause k) (cdr (assq k (filter pair? form))))
  (printf "wrote ~a: FHIR ~a, ~a classes, ~a conversions, ~a contexts\n" (vector-ref args 1) version
          (length (clause 'types)) (length (clause 'conversions)) (length (clause 'contexts))))
