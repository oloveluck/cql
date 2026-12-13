#lang racket/base

;;; requirements.rkt — what a translated library needs, read from its ELM: the artifacts it depends
;;; on and the data it retrieves, as the FHIR Library resource states them (`relatedArtifact` of
;;; type depends-on, `dataRequirement`) — what CRMI's computable-library profile carries and its
;;; dependency tracing reads (Library: relatedArtifact.resource, dataRequirement.profile,
;;; dataRequirement.codeFilter.valueSet).
;;;
;;;   an `include`          depends on that library (its canonical: the caller knows where libraries live)
;;;   a `codesystem`        depends on the code system (`url`, `url|version`)
;;;   a `valueset`          depends on the value set
;;;   a retrieve            a DataRequirement: the type, the profile retrieved (the ELM's templateId),
;;;                         and the code filter — the value set, or the code(s)
;;;
;;; Pure over the ELM as JSON (cql/elm/json), so it reads a translation from anywhere.

(require racket/contract racket/list racket/match racket/string json
         (only-in fhir/release release-in-force release-name)
         (only-in "parser/ast.rkt" cql-library-defs cql-include? cql-include-lib cql-include-version cql-include-alias
                  cql-codesystem? cql-codesystem-name cql-codesystem-id cql-codesystem-version
                  cql-valueset? cql-valueset-name cql-valueset-id cql-valueset-version
                  cql-code-def? cql-code-def-name cql-code-def-id cql-code-def-system cql-code-def-display
                  cql-ref cql-property))

(provide
 (contract-out
  ;; library-requirements : elm-json (name version|#f -> canonical|#f) -> (values related data)
  ;; `library-canonical` gives an included library's canonical (#f: not listed)
  ;; `included` gives an included library's terminology (its ELM, or `library-terminology` of its
  ;; source: only the terminology sections are read), so a retrieve filtered by a code or value
  ;; set that an included library declares states its filter (#f: not at hand, no filter stated)
  [library-requirements (->* (hash? (-> string? (or/c string? #f) (or/c string? #f)))
                             ((-> string? (or/c string? #f) (or/c hash? #f)))
                             (values (listof hash?) (listof hash?)))]
  ;; effective-requirements : elm-json (listof name) (path version -> elm-json|#f) -> (listof DataRequirement)
  ;; what the named definitions read, through whatever they reach (below)
  [effective-requirements (-> hash? (listof string?) (-> string? (or/c string? #f) (or/c hash? #f)) (listof hash?))]
  ;; library-terminology : cql-library -> elm-json   the terminology sections of a library's ELM
  ;; (includes, codeSystems, valueSets, codes), read from its source with nothing translated
  [library-terminology (-> any/c hash?)]
  ;; library-parameters : Signature -> (listof ParameterDefinition)   what the library takes and
  ;; answers, as a FHIR Library states it (the Signature is cql/compile's `library-signature`)
  [library-parameters (-> list? (listof hash?))]
  ;; parameter-type : CType -> (values type-code many?)   the FHIR type a CQL type is stated as
  [parameter-type (-> any/c (values string? boolean?))]))

;; defs : elm-library-json key -> (listof jsexpr)   a section's definitions (`includes`, `valueSets`, …)
(define (defs lib key) (let ([section (hash-ref lib key #f)]) (if (hash? section) (hash-ref section 'def '()) '())))
;; versioned : url version|#f -> canonical   `url|version` when there is a version
(define (versioned url version) (if (and (string? version) (not (string=? version ""))) (string-append url "|" version) url))

(define (library-requirements elm library-canonical [included (lambda (path version) #f)])
  (define lib (hash-ref elm 'library elm))
  (define (depends-on display resource) (hasheq 'type "depends-on" 'display display 'resource resource))
  (define related
    (append
     (for*/list ([i (in-list (defs lib 'includes))]
                 [c (in-value (library-canonical (hash-ref i 'path "") (hash-ref i 'version #f)))] #:when c)
       (depends-on (format "Library ~a" (hash-ref i 'path "")) c))
     (for/list ([cs (in-list (defs lib 'codeSystems))] #:when (string? (hash-ref cs 'id #f)))
       (depends-on (format "Code system ~a" (hash-ref cs 'name "")) (versioned (hash-ref cs 'id) (hash-ref cs 'version #f))))
     (for/list ([vs (in-list (defs lib 'valueSets))] #:when (string? (hash-ref vs 'id #f)))
       (depends-on (format "Value set ~a" (hash-ref vs 'name "")) (versioned (hash-ref vs 'id) (hash-ref vs 'version #f))))))
  (values related (remove-duplicates (map (requirement-in lib included) (retrieves lib)))))

;; included-library : library-json alias|#f included -> library-json|#f   the library a reference
;; is into: this one, or the one it includes under that alias
(define (included-library in alias included)
  (cond [(not alias) in]
        [else (define i (findf (lambda (i) (equal? (hash-ref i 'localIdentifier (hash-ref i 'path #f)) alias)) (defs in 'includes)))
              (define other (and i (included (hash-ref i 'path "") (hash-ref i 'version #f))))
              (and other (hash-ref other 'library other))]))

;; requirement-in : library-json included -> (Retrieve -> DataRequirement)   a retrieve of that
;; library as a DataRequirement: the type, the profile retrieved, the code filter
(define (requirement-in lib included)
  (define (named ds name) (findf (lambda (d) (equal? (hash-ref d 'name #f) name)) ds))
  (define (home in alias) (included-library in alias included))
  ;; value-set : reference -> canonical|#f ; coding : reference -> (hasheq code [system] [display])|#f
  ;; what a ValueSetRef or a CodeRef names, in the library it is declared in
  (define (value-set ref)
    (define in (home lib (hash-ref ref 'libraryName #f)))
    (define vs (and in (named (defs in 'valueSets) (hash-ref ref 'name #f))))
    (and vs (string? (hash-ref vs 'id #f)) (versioned (hash-ref vs 'id) (hash-ref vs 'version #f))))
  (define (coding ref)
    (define in (home lib (hash-ref ref 'libraryName #f)))
    (define c (and in (named (defs in 'codes) (hash-ref ref 'name #f))))
    (define system-ref (and c (hash-ref c 'codeSystem #f)))
    (define system-home (and system-ref (home in (hash-ref system-ref 'libraryName #f))))
    (define system (and system-home (named (defs system-home 'codeSystems) (hash-ref system-ref 'name #f))))
    (and c (for/fold ([h (hasheq 'code (hash-ref c 'id ""))])
                     ([kv (in-list (list (cons 'system (and system (hash-ref system 'id #f)))
                                         (cons 'display (hash-ref c 'display #f))))]
                      #:when (string? (cdr kv)))
             (hash-set h (car kv) (cdr kv)))))
  ;; code-filter : Retrieve -> (listof codeFilter)   by value set, or by the code a CodeRef names
  ;; (alone, or as the list a retrieve by one code is written with); none without a code path
  (define (code-filter r)
    (define path (hash-ref r 'codeProperty #f))
    (define by
      (match (hash-ref r 'codes #f)
        [(and ref (hash-table ('type "ValueSetRef") _ ...))
         (define vs (value-set ref))
         (and vs (hasheq 'valueSet vs))]
        [(or (and ref (hash-table ('type "CodeRef") _ ...))
             (hash-table ('type "ToList") ('operand (and ref (hash-table ('type "CodeRef") _ ...))) _ ...))
         (define c (coding ref))
         (and c (hasheq 'code (list c)))]
        [_ #f]))
    (if (and path by) (list (hash-set by 'path path)) '()))
  (lambda (r)
    (define type (last (regexp-split #rx"[}]" (hash-ref r 'dataType ""))))
    (for/fold ([dr (hasheq 'type type)])
              ([kv (in-list (list (cons 'profile (let ([t (hash-ref r 'templateId #f)]) (if (string? t) (list t) '())))
                                  (cons 'codeFilter (code-filter r))))]
               #:when (pair? (cdr kv)))
      (hash-set dr (car kv) (cdr kv)))))

;; effective-requirements : elm-json (listof name) included -> (listof DataRequirement)
;; what the NAMED definitions read: their retrieves and those of every definition and function
;; they reach, in this library and in the ones it includes — each retrieve stated in the library
;; that writes it, each definition visited once. `included` answers an included library's ELM
;; whole (its statements are followed). This is what a Measure needs (its criteria name the
;; definitions): a library's other definitions, and the helpers nothing reaches, ask for nothing.
(define (effective-requirements elm names included)
  (define seen (make-hash))                               ; (cons library-json name) -> #t
  (define found '())                                      ; newest first
  (define (visit lib name)
    (unless (hash-ref seen (cons lib name) #f)
      (hash-set! seen (cons lib name) #t)
      (define requirement (requirement-in lib included))
      (for ([d (in-list (defs lib 'statements))] #:when (equal? (hash-ref d 'name #f) name))   ; a function: every overload
        (let walk ([x (hash-ref d 'expression #f)])
          (cond
            [(hash? x)
             (case (hash-ref x 'type #f)
               [("Retrieve") (set! found (cons (requirement x) found))]
               [("ExpressionRef" "FunctionRef")
                (define target (included-library lib (hash-ref x 'libraryName #f) included))
                (when (and target (string? (hash-ref x 'name #f))) (visit target (hash-ref x 'name)))]
               [else (void)])
             (for ([k (in-list (sort (hash-keys x) symbol<?))]) (walk (hash-ref x k)))]
            [(list? x) (for-each walk x)]
            [else (void)])))))
  (define lib (hash-ref elm 'library elm))
  (for ([n (in-list names)]) (visit lib n))
  (remove-duplicates (reverse found)))

;; library-terminology : cql-library -> elm-json   see the contract
(define (library-terminology ast)
  (define ds (cql-library-defs ast))
  (define (name s) (if (symbol? s) (symbol->string s) (format "~a" s)))
  (define (reference r)
    (match r
      [(cql-ref n) (hasheq 'name (name n))]
      [(cql-property (cql-ref l) n) (hasheq 'name (name n) 'libraryName (name l))]
      [_ (hasheq)]))
  (define (stated h) (for/hasheq ([(k v) (in-hash h)] #:when v) (values k v)))
  (define (section pred make) (hasheq 'def (for/list ([d (in-list ds)] #:when (pred d)) (stated (make d)))))
  (hasheq 'library
          (hasheq 'includes (section cql-include?
                                     (lambda (d) (hasheq 'localIdentifier (name (or (cql-include-alias d) (cql-include-lib d)))
                                                         'path (name (cql-include-lib d)) 'version (cql-include-version d))))
                  'codeSystems (section cql-codesystem?
                                        (lambda (d) (hasheq 'name (name (cql-codesystem-name d)) 'id (cql-codesystem-id d)
                                                            'version (cql-codesystem-version d))))
                  'valueSets (section cql-valueset?
                                      (lambda (d) (hasheq 'name (name (cql-valueset-name d)) 'id (cql-valueset-id d)
                                                          'version (cql-valueset-version d))))
                  'codes (section cql-code-def?
                                  (lambda (d) (hasheq 'name (name (cql-code-def-name d)) 'id (cql-code-def-id d)
                                                      'display (cql-code-def-display d)
                                                      'codeSystem (reference (cql-code-def-system d))))))))

;; ---- parameters ---------------------------------------------------------------------------------
;; A Library's `parameter` list is its interface: each CQL parameter as `in`, each definition as
;; `out` (a `context X` is the definition X), with the FHIR type its CQL type is stated as. The
;; rule is the one the published libraries were written by (the CQF tooling's): private
;; definitions and functions are not listed; a list is `max` "*" of its element's type; every
;; entry is `min` 0.
(define (library-parameters signature)
  (for/list ([e (in-list signature)] #:unless (eq? (fourth e) 'private))
    (define-values (type many?) (parameter-type (third e)))
    (hasheq 'name (second e) 'use (if (eq? (first e) 'in) "in" "out") 'min 0 'max (if many? "*" "1") 'type type)))

;; system-types : a System type's FHIR type code
(define system-types
  (hash "Boolean" "boolean" "Integer" "integer" "Long" "integer64" "Decimal" "decimal" "String" "string"
        "Date" "date" "DateTime" "dateTime" "Time" "time" "Quantity" "Quantity" "Ratio" "Ratio"
        "Code" "Coding" "Concept" "CodeableConcept"))
;; no-fhir-type : what a CQL type FHIR has no type for is stated as (a tuple, a choice, Any). The
;; published libraries say "Resource" (FHIR's own code for any resource in R4 and R5; R4's "Any"
;; is no code of R5), so a reader of theirs reads ours.
(define no-fhir-type "Resource")
;; interval-types : an interval's FHIR type, by its point type
(define interval-types (hash "Date" "Period" "DateTime" "Period" "Quantity" "Range"))

;; parameter-type : CType -> (values type-code many?)   a System type by the table (a Long is a
;; string where the release in force has no integer64: R4, as the CQL IG maps it); a model's type by
;; its own name (`FHIR.Observation` is Observation), a class nested in another
;; (`FHIR.Patient.Contact`) a BackboneElement; an interval of dates a Period, of quantities a Range;
;; a list its element's type, many; anything else (a tuple, a choice, an interval of numbers, Any)
;; has no FHIR type
(define (parameter-type t)
  (define (one t)
    (match t
      ["Long" (let ([r (release-in-force)]) (if (or (not r) (equal? (release-name r) "R4")) "string" "integer64"))]
      [(? string?) (or (hash-ref system-types t #f)
                       (match (regexp-match #rx"^[^.]+[.](.+)$" t)
                         [(list _ local) (if (regexp-match? #rx"[.]" local) "BackboneElement" local)]
                         [_ no-fhir-type]))]
      [(vector 'interval (? string? point)) (hash-ref interval-types point no-fhir-type)]
      [_ no-fhir-type]))
  (match t
    [(vector 'list el) (values (one el) #t)]
    [_ (values (one t) #f)]))

;; retrieves : elm-json -> (listof Retrieve)   every retrieve, in the order written (statements in
;; order; within a node, its keys by name — a hash has no order of its own)
(define (retrieves x)
  (cond [(hash? x)
         (append (if (equal? (hash-ref x 'type #f) "Retrieve") (list x) '())
                 (append-map (lambda (k) (retrieves (hash-ref x k)))
                             (sort (hash-keys x) symbol<?)))]
        [(list? x) (append-map retrieves x)]
        [else '()]))

(module+ test
  (require rackunit)
  (define elm
    (hasheq 'library
            (hasheq 'includes (hasheq 'def (list (hasheq 'localIdentifier "H" 'path "Helpers" 'version "1.0") (hasheq 'path "Unknown")))
                    'codeSystems (hasheq 'def (list (hasheq 'name "LOINC" 'id "http://loinc.org")))
                    'valueSets (hasheq 'def (list (hasheq 'name "Labs" 'id "http://x/ValueSet/labs" 'version "1.0.0")))
                    'codes (hasheq 'def (list (hasheq 'name "HbA1c" 'id "4548-4" 'codeSystem (hasheq 'name "LOINC"))))
                    'statements
                    (hasheq 'def (list (hasheq 'name "Tested"
                                               'expression (hasheq 'type "Exists"
                                                                   'operand (hasheq 'type "Retrieve" 'dataType "{http://hl7.org/fhir}Observation"
                                                                                    'templateId "http://hl7.org/fhir/StructureDefinition/Observation"
                                                                                    'codeProperty "code"
                                                                                    'codes (hasheq 'type "ToList" 'operand (hasheq 'type "CodeRef" 'name "HbA1c")))))
                                       (hasheq 'name "Any"
                                               'expression (hasheq 'type "Retrieve" 'dataType "{http://hl7.org/fhir}Observation" 'codeProperty "code"
                                                                   'codes (hasheq 'type "ValueSetRef" 'name "Labs")))
                                       (hasheq 'name "Again"
                                               'expression (hasheq 'type "Retrieve" 'dataType "{http://hl7.org/fhir}Observation" 'codeProperty "code"
                                                                   'codes (hasheq 'type "ValueSetRef" 'name "Labs")))
                                       (hasheq 'name "P" 'expression (hasheq 'type "Retrieve" 'dataType "{http://hl7.org/fhir}Patient")))))))
  (define-values (related data)
    (library-requirements elm (lambda (name version) (and (equal? name "Helpers") (format "http://x/Library/~a|~a" name version)))))
  (check-equal? related
                (list (hasheq 'type "depends-on" 'display "Library Helpers" 'resource "http://x/Library/Helpers|1.0")
                      (hasheq 'type "depends-on" 'display "Code system LOINC" 'resource "http://loinc.org")
                      (hasheq 'type "depends-on" 'display "Value set Labs" 'resource "http://x/ValueSet/labs|1.0.0")))
  ;; what named definitions read: through the definitions and functions they reach, here and in an
  ;; included library (its retrieve's filter resolved there); what nothing reaches is not asked for
  (let* ([ref (lambda (name [lib #f]) (let ([h (hasheq 'type "ExpressionRef" 'name name)]) (if lib (hash-set h 'libraryName lib) h)))]
         [helpers (hasheq 'library
                          (hasheq 'valueSets (hasheq 'def (list (hasheq 'name "Visits" 'id "http://x/ValueSet/visits")))
                                  'statements
                                  (hasheq 'def (list (hasheq 'name "Seen" 'type "FunctionDef"
                                                             'expression (hasheq 'type "Retrieve" 'dataType "{http://hl7.org/fhir}Encounter"
                                                                                 'codeProperty "type" 'codes (hasheq 'type "ValueSetRef" 'name "Visits")))
                                                     (hasheq 'name "Unused"
                                                             'expression (hasheq 'type "Retrieve" 'dataType "{http://hl7.org/fhir}Procedure"))))))]
         [main (hasheq 'library
                       (hash-set (hash-ref elm 'library) 'statements
                                 (hasheq 'def (append (hash-ref (hash-ref (hash-ref elm 'library) 'statements) 'def)
                                                      (list (hasheq 'name "Numerator"
                                                                    'expression (hasheq 'type "And"
                                                                                        'operand (list (ref "Tested")
                                                                                                       (hasheq 'type "FunctionRef" 'name "Seen" 'libraryName "H"))))
                                                            (hasheq 'name "Loop" 'expression (ref "Loop")))))))]
         [included (lambda (path version) (and (equal? path "Helpers") helpers))])
    (check-equal? (effective-requirements main '("Numerator") included)
                  (list (hasheq 'type "Observation" 'profile '("http://hl7.org/fhir/StructureDefinition/Observation")
                                'codeFilter (list (hasheq 'path "code" 'code (list (hasheq 'system "http://loinc.org" 'code "4548-4")))))
                        (hasheq 'type "Encounter" 'codeFilter (list (hasheq 'path "type" 'valueSet "http://x/ValueSet/visits")))))
    (check-equal? (effective-requirements main '("Loop" "Nothing") included) '()))
  (check-equal? data
                (list (hasheq 'type "Observation" 'profile '("http://hl7.org/fhir/StructureDefinition/Observation")
                              'codeFilter (list (hasheq 'path "code" 'code (list (hasheq 'system "http://loinc.org" 'code "4548-4")))))
                      (hasheq 'type "Observation" 'codeFilter (list (hasheq 'path "code" 'valueSet "http://x/ValueSet/labs|1.0.0")))
                      (hasheq 'type "Patient"))))
