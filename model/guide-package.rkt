#lang racket/base

;;; guide-package.rkt — a CQL data model derived from an implementation guide's profiles.
;;;
;;; The reference translator ships a ModelInfo for a few guides (QI-Core, US Core), each generated
;;; from the guide's StructureDefinitions by its own tool. This does the same for ANY guide, by the
;;; rules those documents show, so that a library can say `using <Guide>` and retrieve by profile
;;; (`[HomeReading]`), with the guide's own names for what it slices (`P.race`, `O.VSCat`):
;;;
;;; - a MAPPING model over FHIR (its `target` is FHIR's url): a library is typed by the guide's
;;;   classes and its ELM reads FHIR data (compile.rkt, "mapping models");
;;; - a class for each resource profile of the guide, named by the profile's name without the
;;;   model's name before it (QICorePatient -> QICore.Patient), labelled by its title, identified
;;;   by its canonical (a retrieve's templateId), retrievable by FHIR's primary code path for its
;;;   type; its target the FHIR type when the class is not named as the type is;
;;; - its elements, in the profile's order: first the extensions the profile slices, each by its
;;;   slice's name (`race`: read from `%parent.extension[url='…']`, through FHIRHelpers where its
;;;   value converts); then each element of the resource, and after an element its named slices
;;;   (`VSCat`: the category with that coding);
;;; - an element's type is the System type its FHIR type converts to, with the conversion as its
;;;   mapping (a CodeableConcept is a System.Concept by FHIRHelpers.ToConcept; a primitive its
;;;   value; a `code` under a required binding a class named by its value set, a string); another
;;;   datatype is the model's class of it, made from FHIR's definition the same way; a backbone
;;;   element a class named by its path; several types a choice; a maximum other than 1 a list.
;;;
;;; `racket model/guide-package.rkt <package.tgz> <Name> <out.rktd>` writes the ModelForm
;;; (modelinfo.rkt reads it). tests/guide-model-test.rkt holds the generator to the reference's
;;; QI-Core 6.0.0 document where that guide is installed.

(require racket/contract racket/list racket/string racket/match racket/pretty
         (only-in fhir/package read-package)
         (only-in fhir/package-set package-set package-fhir-version)
         (only-in fhir/release release-of release-core-package)
         (only-in fhir/sd/sd-index current-sd-packages resolve-sd-raw resolve-canonical-raw)
         (only-in fhir/sd/snapshot generate-snapshot))

(provide
 (contract-out
  ;; guide->form : package name [#:fhir ModelForm] -> ModelForm   the guide's model, named `name`;
  ;; `fhir`: FHIR's own model form (its primary code paths and patient relationships are the
  ;; guide's classes' too), the shipped 4.0.1 one unless given
  ;; `url`: the model's own url (what a library's `using` resolves to), the guide's canonical
  ;; unless given
  [guide->form (->* (path-string? string?) (#:fhir list? #:url (or/c string? #f)) list?)]))

(define fhir-url "http://hl7.org/fhir")
(define sd-prefix "http://hl7.org/fhir/StructureDefinition/")

;; ---- reading definitions ----------------------------------------------------------------------------
(define (cap s) (if (string=? s "") s (string-append (string-upcase (substring s 0 1)) (substring s 1))))
(define (last-step path) (last (string-split path ".")))
;; elements-of : StructureDefinition -> (listof ElementDefinition)   its snapshot: the published
;; one, else generated from its differential (a guide not yet published: FSH compiled here)
(define (elements-of sd)
  (define published (hash-ref (hash-ref sd 'snapshot (hasheq)) 'element '()))
  (if (pair? published)
      published
      (with-handlers ([exn:fail? (lambda (_) '())]) (generate-snapshot sd))))
;; type-codes : ElementDefinition -> (listof string)   the element's types, each once (R4 writes a
;; primitive's own value as a FHIRPath System type)
(define (type-codes e)
  (remove-duplicates
   (for/list ([t (in-list (hash-ref e 'type '()))])
     (define c (hash-ref t 'code ""))
     (cond [(regexp-match #rx"^http://hl7.org/fhirpath/System[.](.*)$" c) => (lambda (m) (string-downcase (cadr m)))]
           [else c]))))
;; direct-children : (listof ElementDefinition) id -> (listof ElementDefinition)   by id: the
;; elements one step below, slices of those steps included
(define (direct-children elements id)
  (define prefix (string-append id "."))
  (for/list ([e (in-list elements)]
             #:when (let ([x (hash-ref e 'id "")])
                      (and (string-prefix? x prefix) (not (string-contains? (substring x (string-length prefix)) ".")))))
    e))

(define primitive-values
  (hash "boolean" "System.Boolean" "integer" "System.Integer" "positiveInt" "System.Integer"
        "unsignedInt" "System.Integer" "integer64" "System.Long" "decimal" "System.Decimal"
        "date" "System.Date" "dateTime" "System.DateTime" "instant" "System.DateTime" "time" "System.Time"))
(define primitives
  '("boolean" "integer" "positiveInt" "unsignedInt" "integer64" "decimal" "date" "dateTime" "instant" "time"
    "string" "code" "uri" "url" "canonical" "id" "oid" "uuid" "markdown" "base64Binary" "xhtml"))
(define (primitive? code) (and (member code primitives) #t))

;; conversion : type-code -> (cons TypeSpec (expression -> mapping)) | #f   what a FHIR type
;; converts to, and the mapping that reads it from an expression
(define (conversion code)
  (define (helper f) (lambda (x) (format "FHIRHelpers.~a(~a)" f x)))
  (cond [(primitive? code) (cons (hash-ref primitive-values code "System.String") (lambda (x) (string-append x ".value")))]
        [(equal? code "CodeableConcept") (cons "System.Concept" (helper "ToConcept"))]
        [(equal? code "Coding") (cons "System.Code" (helper "ToCode"))]
        [(member code '("Quantity" "Age" "Duration" "Count" "Distance" "SimpleQuantity" "MoneyQuantity"))
         (cons "System.Quantity" (helper "ToQuantity"))]
        [(equal? code "Period") (cons '(interval "System.DateTime") (helper "ToInterval"))]
        [(equal? code "Range") (cons '(interval "System.Quantity") (helper "ToInterval"))]
        [(equal? code "Ratio") (cons "System.Ratio" (helper "ToRatio"))]
        [(equal? code "Money") (cons "System.Decimal" (lambda (x) (string-append x ".value")))]
        [else #f]))

;; ---- the model ----------------------------------------------------------------------------------------
(define (guide->form package name #:fhir [fhir-form (shipped-fhir-form)] #:url [model-url #f])
  (define release (or (release-of (or (package-fhir-version package) "4.0.1")) (release-of "4.0.1")))
  (define core (release-core-package release))
  (define context (remove-duplicates (append (package-set package) (if core (list core) '()))))
  (define-values (manifest resources _examples)
    (read-package package #:select (lambda (f) (regexp-match? #rx"^StructureDefinition-" f))))
  (define profiles
    (sort (for/list ([r (in-list (map cdr resources))]
                     #:when (and (equal? (hash-ref r 'kind #f) "resource") (equal? (hash-ref r 'derivation #f) "constraint")
                                 (not (hash-ref r 'abstract #f))))
            r)
          string<? #:key (lambda (sd) (hash-ref sd 'name ""))))
  (define url (or model-url (and manifest (hash-ref manifest 'canonical #f)) (format "http://example.org/~a" name)))
  (define version (if manifest (hash-ref manifest 'version "0") "0"))
  (define (m x) (string-append name "." x))
  ;; what FHIR's own model says of a type: its primary code path and how it relates to a patient
  (define fhir-types
    (for/hash ([t (in-list (cdr (or (assq 'types (filter pair? fhir-form)) '(types))))]) (values (cadr t) t)))
  (define (fhir-fact type index) (let ([t (hash-ref fhir-types (string-append "FHIR." type) #f)]) (and t (list-ref t index))))

  ;; classes made on demand, in the order asked for
  (define classes (make-hash))
  (define order '())
  (define (class! class-name make)
    (unless (hash-has-key? classes class-name)
      (hash-set! classes class-name 'making)
      (set! order (cons class-name order))
      (hash-set! classes class-name (make)))
    class-name)
  (define (type-form class-name base id label pcp retrievable? elements [rels '()] [target #f])
    (list 'type class-name base id label pcp retrievable? elements rels '() target))

  ;; short-name : StructureDefinition -> string   the class's name within the model: the
  ;; definition's name, without the model's name before it
  (define (short-name sd)
    (define n (hash-ref sd 'name (hash-ref sd 'id "Extension")))
    (define stripped (if (and (> (string-length n) (string-length name)) (string-prefix? (string-downcase n) (string-downcase name)))
                         (substring n (string-length name))
                         n))
    (regexp-replace* #px"[^A-Za-z0-9_]" stripped ""))

  ;; required-value-set : ElementDefinition -> string | #f   the name of the value set a `code` is
  ;; required to be in
  (define (required-value-set e)
    (define b (hash-ref e 'binding #f))
    (define vs (and (hash? b) (equal? (hash-ref b 'strength #f) "required") (hash-ref b 'valueSet #f)))
    (define found (and (string? vs) (resolve-canonical-raw "ValueSet" (car (string-split vs "|")))))
    (and found (regexp-replace* #px"[^A-Za-z0-9_]" (hash-ref found 'name "") "")))

  ;; one-type : type-code ElementDefinition expression -> (cons TypeSpec mapping|#f)
  (define (one-type code e x)
    (cond [(and (equal? code "code") (required-value-set e))
           => (lambda (vs)
                (cons (class! (m vs) (lambda () (type-form (m vs) "System.String" #f #f #f #f '())))
                      (string-append x ".value")))]
          [(conversion code) => (lambda (c) (cons (car c) ((cdr c) x)))]
          [else (cons (datatype-class! code) (if (equal? x "%value") #f x))]))

  ;; element-spec : sd-elements ElementDefinition expression -> (cons TypeSpec mapping|#f)   an
  ;; element's type and mapping, one value of it (not yet a list)
  (define (element-spec elements e x)
    (define codes (type-codes e))
    (define id (hash-ref e 'id (hash-ref e 'path "")))
    (define as-read (if (equal? x "%value") #f x))      ; an element read as it stands has no mapping
    (cond [(hash-ref e 'contentReference #f)
           => (lambda (ref) (cons (backbone-class! (last (string-split ref "#"))) as-read))]
          [(null? codes) (cons "System.Any" as-read)]
          [(and (null? (cdr codes)) (member (car codes) '("BackboneElement" "Element")))
           (cons (backbone-class! (hash-ref e 'path)) as-read)]
          [(null? (cdr codes)) (one-type (car codes) e x)]
          ;; (a type for each of the element's types, as the reference writes a choice: dateTime
          ;; and instant are both a System.DateTime there)
          [else (cons (cons 'choice (for/list ([c (in-list codes)]) (car (one-type c e x))))
                      (format "FHIRHelpers.ToValue(~a)" x))]))

  ;; many : ElementDefinition TypeSpec -> TypeSpec
  (define (many e spec) (if (equal? (hash-ref e 'max "1") "1") spec (list 'list spec)))

  ;; element-forms : sd-elements id -> (listof ElementForm)   the elements one step below `id`,
  ;; each followed by its named slices; what every resource and element has is left to their bases
  (define framework '("id" "meta" "implicitRules" "language" "text" "contained" "extension" "modifierExtension"))
  (define (element-forms elements id)
    (define kids (direct-children elements id))
    (define (slices-of e)
      (filter (lambda (k) (and (hash-ref k 'sliceName #f) (equal? (hash-ref k 'path) (hash-ref e 'path)))) kids))
    (append*
     (for/list ([e (in-list kids)]
                #:unless (or (hash-ref e 'sliceName #f) (member (last-step (hash-ref e 'path)) framework)
                             (equal? (hash-ref e 'max #f) "0")))
       (define step (regexp-replace #rx"\\[x\\]$" (last-step (hash-ref e 'path)) ""))
       ;; a choice the profile slices by ONE type is of that type (a body height's value is a Quantity)
       (define by-type (if (regexp-match? #rx"\\[x\\]$" (hash-ref e 'path)) (slices-of e) '()))
       (define typed (if (and (= (length by-type) 1) (pair? (type-codes (car by-type)))) (hash-set e 'type (hash-ref (car by-type) 'type)) e))
       (define spec (element-spec elements typed "%value"))
       (cons (list step (many e (car spec)) (cdr spec))
             (for/list ([s (in-list (slices-of e))] #:unless (regexp-match? #rx"\\[x\\]$" (hash-ref e 'path)))
               (slice-form elements e step s))))))

  ;; slice-form : sd-elements ElementDefinition step ElementDefinition -> ElementForm   a named
  ;; slice as an element: the entries of the sliced element that hold what the slice pins. (The
  ;; reference's documents filter only a CodeableConcept sliced by a coding fixed part by part,
  ;; and read every other slice as the whole element, or as nothing: a departure, on purpose.)
  (define (slice-form elements e step s)
    ;; only what the slicing tells its slices apart by (its value and pattern discriminators):
    ;; a slice fixes more than that (a unit), which reads the entry no differently
    (define discriminators
      (for/list ([d (in-list (hash-ref (hash-ref e 'slicing (hasheq)) 'discriminator '()))]
                 #:when (member (hash-ref d 'type #f) '("value" "pattern")))
        (hash-ref d 'path "")))
    (define (told? path)
      (for/or ([d (in-list discriminators)])
        (or (equal? d "$this") (equal? path d) (string-prefix? path (string-append d ".")))))
    (define pins (filter (lambda (p) (told? (car p))) (slice-pins elements s)))
    (define x (if (pair? pins)
                  (format "%parent.~a[~a]" step (string-join (for/list ([p (in-list pins)]) (format "~a='~a'" (car p) (cdr p))) ","))
                  "%value"))
    (define spec (element-spec elements e x))
    (list (hash-ref s 'sliceName) (many s (car spec)) (cdr spec)))

  ;; slice-pins : sd-elements slice -> (listof (cons path string))   what tells the slice's entries
  ;; from the others, as conditions on an entry: the text values and codings the slice fixes on
  ;; itself, on its elements and on their codings
  (define (slice-pins elements s)
    (define id (hash-ref s 'id ""))
    (define (value-of e) (for/first ([(k v) (in-hash e)] #:when (regexp-match? #rx"^(fixed|pattern)" (symbol->string k))) v))
    ;; conditions : path-prefix value -> (listof (cons path string))
    (define (conditions prefix v)
      (define (under step) (if (string=? prefix "") step (string-append prefix "." step)))
      (cond [(string? v) (if (string=? prefix "") '() (list (cons prefix v)))]
            [(and (hash? v) (pair? (hash-ref v 'coding '())) (hash? (car (hash-ref v 'coding))))
             (define c (car (hash-ref v 'coding)))
             (append (if (string? (hash-ref c 'system #f)) (list (cons (under "coding.system") (hash-ref c 'system))) '())
                     (if (string? (hash-ref c 'code #f)) (list (cons (under "coding.code") (hash-ref c 'code))) '()))]
            [(hash? v)
             (append* (for/list ([k (in-list '(system code))] #:when (string? (hash-ref v k #f)))
                        (list (cons (under (symbol->string k)) (hash-ref v k)))))]
            [else '()]))
    (remove-duplicates
     (append (conditions "" (value-of s))
             (append*
              (for/list ([x (in-list elements)]
                         #:when (let ([xid (hash-ref x 'id "")])
                                  (and (string-prefix? xid (string-append id "."))
                                       (<= (length (string-split (substring xid (add1 (string-length id))) ".")) 2)
                                       (not (regexp-match? #rx":" (substring xid (string-length id)))))))
                (conditions (regexp-replace* #rx"\\[x\\]" (substring (hash-ref x 'id) (add1 (string-length id))) "") (value-of x)))))))

  ;; extension-forms : sd-elements id -> (listof ElementForm)   the extensions an element slices,
  ;; each by its slice's name
  (define (extension-forms elements id)
    (for/list ([s (in-list (direct-children elements id))]
               #:when (and (hash-ref s 'sliceName #f) (member (last-step (hash-ref s 'path)) '("extension" "modifierExtension"))
                           (not (equal? (hash-ref s 'max #f) "0"))))
      (define profile (for/first ([t (in-list (hash-ref s 'type '()))] #:when (pair? (hash-ref t 'profile '()))) (car (hash-ref t 'profile))))
      (define ext (and profile (resolve-sd-raw (car (string-split profile "|")))))
      (define at (format "%parent.~a[url='~a']" (last-step (hash-ref s 'path)) (or (and profile (car (string-split profile "|"))) (hash-ref s 'sliceName))))
      (define read (if ext (extension-reading ext at) (cons (m "Extension") at)))
      (list (hash-ref s 'sliceName) (many s (car read)) (cdr read))))

  ;; extension-reading : StructureDefinition expression -> (cons TypeSpec mapping)   an Extension
  ;; as its definition says it is read: one with extensions of its own is its class; one with a
  ;; value is a class named for it, read as its value converts
  (define (extension-reading ext at)
    (define elements (elements-of ext))
    (define class-name (m (short-name ext)))
    (define value (for/first ([e (in-list elements)] #:when (equal? (hash-ref e 'id "") "Extension.value[x]")) e))
    (define nested
      (for/list ([e (in-list elements)]
                 #:when (and (hash-ref e 'sliceName #f) (equal? (hash-ref e 'path) "Extension.extension") (not (equal? (hash-ref e 'max #f) "0"))
                             (not (string-contains? (substring (hash-ref e 'id "") (string-length "Extension.extension:")) "."))))
        e))
    (cond
      [(pair? nested)
       (class! class-name
               (lambda ()
                 (type-form class-name (m "Extension") (hash-ref ext 'url #f) (hash-ref ext 'title (hash-ref ext 'name "")) #f #f
                            (append
                             (for/list ([n (in-list nested)])
                               (define sub (string-append (hash-ref n 'id) ".value[x]"))
                               (define v (for/first ([e (in-list elements)] #:when (equal? (hash-ref e 'id "") sub)) e))
                               (define codes (if v (type-codes v) '()))
                               (define x (format "%parent.extension[url='~a'].value" (hash-ref n 'sliceName)))
                               (define c (and (pair? codes) (null? (cdr codes)) (conversion (car codes))))
                               (list (hash-ref n 'sliceName)
                                     (many n (if c (car c) (m "Extension")))
                                     (if c ((cdr c) x) x)))
                             (list (list "url" "System.String" "%value.value"))))))
       (cons class-name at)]
      [else
       (define codes (if (and value (not (equal? (hash-ref value 'max #f) "0"))) (type-codes value) '()))
       (define c (and (pair? codes) (null? (cdr codes)) (conversion (car codes))))
       (define x (string-append at ".value"))
       (class! class-name (lambda () (type-form class-name (if (and c (string? (car c))) (car c) (m "Extension")) #f #f #f #f '())))
       (cons class-name (if c ((cdr c) x) x))]))

  ;; datatype-class! : type-code -> class-name   the model's class of a FHIR datatype, made from
  ;; FHIR's definition of it
  (define (datatype-class! code)
    (class! (m code)
            (lambda ()
              (define sd (resolve-sd-raw (string-append sd-prefix code)))
              (define elements (if sd (elements-of sd) '()))
              (type-form (m code) (m (if (member code '("Resource" "DomainResource" "Element")) "Any" "Element"))
                         (and sd (hash-ref sd 'url #f)) code #f #f
                         (if sd (element-forms elements code) '())))))

  ;; backbone-class! : path -> class-name   `Observation.component` -> <M>.Observation.Component,
  ;; from the resource type's own definition (every profile of the type shares it)
  (define (backbone-class! path)
    (define steps (string-split path "."))
    (define class-name (m (string-join (cons (car steps) (map cap (cdr steps))) ".")))
    (class! class-name
            (lambda ()
              (define sd (resolve-sd-raw (string-append sd-prefix (car steps))))
              (type-form class-name (m "BackboneElement") #f #f #f #f
                         (if sd (element-forms (elements-of sd) path) '())))))

  ;; profile-class : StructureDefinition -> TypeForm
  (define (profile-class sd)
    (define type (hash-ref sd 'type))
    (define short (short-name sd))
    (define elements (elements-of sd))
    (type-form (m short) (m "DomainResource") (hash-ref sd 'url) (hash-ref sd 'title (hash-ref sd 'name ""))
               (fhir-fact type 5) #t
               (append (extension-forms elements type) (element-forms elements type))
               (or (fhir-fact type 8) '())
               (if (equal? short type) #f type)))

  (parameterize ([current-sd-packages context])
    (define profile-classes
      (for/list ([sd (in-list profiles)] #:when (pair? (elements-of sd)))
        (define c (profile-class sd))
        (hash-set! classes (cadr c) c)
        c))
    (define patient
      (or (for/first ([sd (in-list profiles)] #:when (equal? (hash-ref sd 'type #f) "Patient")) (m (short-name sd)))
          (m "Patient")))
    (define made (for/list ([n (in-list (reverse order))] #:unless (assoc n (map cdr profile-classes))) (hash-ref classes n)))
    (define all
      (sort (remove-duplicates (append profile-classes (filter pair? made)) #:key cadr) string<? #:key cadr))
    `(model ,name ,url ,version
            (required)
            (patient ,patient "birthDate")
            (target ,fhir-url)
            (types ,@all)
            (conversions)
            (contexts ("Patient" "id" "birthDate" ,patient)))))

;; shipped-fhir-form : -> ModelForm   FHIR 4.0.1's model as the engine ships it
(define (shipped-fhir-form)
  (call-with-input-file (collection-file-path "fhir-4.0.1.rktd" "cql" "model") read))

(module+ main
  (require (only-in racket/file make-directory*))
  (define args (current-command-line-arguments))
  (unless (= (vector-length args) 3)
    (eprintf "usage: racket model/guide-package.rkt <package.tgz> <Name> <out.rktd>\n")
    (exit 2))
  (unless (file-exists? (vector-ref args 0))
    (eprintf "guide-package: no such file: ~a\n" (vector-ref args 0))
    (exit 2))
  (define form (guide->form (vector-ref args 0) (vector-ref args 1)))
  (let-values ([(folder _n _d) (split-path (path->complete-path (vector-ref args 2)))]) (make-directory* folder))
  (call-with-output-file (vector-ref args 2) #:exists 'replace
    (lambda (out)
      (fprintf out ";; GENERATED by guide-package.rkt from ~a — do not edit\n" (let-values ([(_b n _d) (split-path (vector-ref args 0))]) n))
      (pretty-write form out))))
