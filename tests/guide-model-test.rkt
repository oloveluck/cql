#lang racket/base

;;; guide-model-test.rkt — the CQL model derived from a guide's profiles (model/guide-package.rkt),
;;; held two ways where the guide's package is installed (a test never fetches one):
;;;
;;;   1. to the reference translator's own documents: made from US Core 6.1.0 and from QI-Core
;;;      6.0.0, the model has a class for every profile of the guide the reference's ModelInfo has,
;;;      under the same name, with the same elements in the same order, and nearly every element
;;;      of the same type and mapping. What differs is said here, by kind;
;;;   2. by use: a library that says `using` the derived model retrieves by profile and reads the
;;;      guide's own names — a slice of an extension, of an identifier, of a component.

(require rackunit racket/list racket/string racket/runtime-path
         (only-in fhir/package-set find-package)
         (only-in fhir/result/result ok-value)
         (only-in cql/parser/parse parse-cql)
         (only-in cql/model/modelinfo form->model register-model!)
         (only-in cql/run load-runtime-library resources->data bundled-library)
         (only-in cql/interp rlib-value)
         cql/model/guide-package)

(define-runtime-path models "../model")

;; types-of : ModelForm -> (hash class-name TypeForm)
(define (types-of form) (for/hash ([t (in-list (cdr (assq 'types (filter pair? form))))]) (values (cadr t) t)))

;; agreement : ModelForm ModelForm url-part -> (list classes found in-order same total)
;; over the reference's retrievable classes whose identifier holds `own` (the guide's own
;; profiles): how many the derived model has; how many list the same element names in the same
;; order; how many of the reference's elements it has with the same type and mapping (a class
;; that is a string by another name counts as a string: the two name such classes differently)
(define (agreement ours reference own)
  (define o (types-of ours))
  (define r (types-of reference))
  (define (text-class? types x) (and (string? x) (let ([t (hash-ref types x #f)]) (and t (equal? (caddr t) "System.String")))))
  (define (plain types spec)
    (cond [(pair? spec) (cons (car spec) (map (lambda (s) (plain types s)) (cdr spec)))]
          [(text-class? types spec) "System.String"]
          [else spec]))
  (define names (for/list ([(n t) (in-hash r)] #:when (and (list-ref t 6) (string? (list-ref t 3)) (string-contains? (list-ref t 3) own))) n))
  (define found (filter (lambda (n) (hash-ref o n #f)) names))
  (list (length names) (length found)
        (count (lambda (n) (equal? (map car (list-ref (hash-ref o n) 7)) (map car (list-ref (hash-ref r n) 7)))) found)
        (for*/sum ([n (in-list found)] [e (in-list (list-ref (hash-ref r n) 7))])
          (define mine (assoc (car e) (list-ref (hash-ref o n) 7)))
          (if (and mine (equal? (plain o (cadr mine)) (plain r (cadr e))) (equal? (caddr mine) (caddr e))) 1 0))
        (for/sum ([n (in-list found)]) (length (list-ref (hash-ref r n) 7)))))

;; ---- 1. the reference's documents ---------------------------------------------------------------------
;; What differs, by kind (each read from the comparison, none chased further):
;;   - a named slice: read here as the entries that hold what the slicing tells it by; the
;;     reference filters only a category whose coding is fixed part by part, and reads every other
;;     slice as the whole element or as nothing (on purpose: 2. below reads a slice);
;;   - the reference's own special cases: a code that may be a value set (QI-Core's "not done"
;;     profiles), a class for a datatype one profile constrains inside (Patient.Address), slices
;;     of an element below the first level (a pulse oximetry's codings), an extension of another
;;     FHIR version that no package here defines;
;;   - primary code paths: FHIR's own for the type here; QI-Core's document has a table of its own
;;     and US Core's has none.
(for ([row (in-list '(("hl7.fhir.us.core" "6.1.0" "USCore" "uscore-6.1.0.rktd" "/us/core/" 49 48 1042)
                      ("hl7.fhir.us.qicore" "6.0.0" "QICore" "qicore-6.0.0.rktd" "/us/qicore/" 57 57 1163)))])
  (define-values (package version name file own classes in-order same) (apply values row))
  (define tgz (find-package package version))
  (cond
    [(not tgz) (printf "~a ~a is not installed: skipped\n" package version)]
    [else
     (define result (agreement (guide->form tgz name) (call-with-input-file (build-path models file) read) own))
     (printf "~a ~a beside the reference's ModelInfo: ~a of its ~a profile classes; ~a with the same elements in order; ~a of ~a elements the same\n"
             package version (cadr result) (car result) (caddr result) (cadddr result) (list-ref result 4))
     (check-equal? (car result) classes)
     (check-equal? (cadr result) classes "a class for every profile the reference has one for, under its name")
     (check-true (>= (caddr result) in-order) "the same element names in the same order")
     (check-true (>= (cadddr result) same) "elements of the same type and mapping")]))

;; ---- 2. by use ----------------------------------------------------------------------------------------
(define us-core (find-package "hl7.fhir.us.core" "6.1.0"))
(when us-core
  ;; the same guide under a name of its own, beside the shipped USCore model
  (register-model! (form->model (guide->form us-core "Derived" #:url "http://example.org/derived-us-core")))
  (define race "http://hl7.org/fhir/us/core/StructureDefinition/us-core-race")
  (define (component code value)
    (hasheq 'code (hasheq 'coding (list (hasheq 'system "http://loinc.org" 'code code)))
            'valueQuantity (hasheq 'value value 'unit "mmHg" 'system "http://unitsofmeasure.org" 'code "mm[Hg]")))
  (define data
    (list (hasheq 'resourceType "Patient" 'id "ann" 'gender "female"
                  'identifier (list (hasheq 'system "http://hospital.example/mrn" 'value "1234"))
                  'name (list (hasheq 'family "Chalmers" 'given (list "Ann")))
                  'extension (list (hasheq 'url race
                                           'extension (list (hasheq 'url "ombCategory" 'valueCoding (hasheq 'system "urn:oid:2.16.840.1.113883.6.238" 'code "2106-3"))
                                                            (hasheq 'url "text" 'valueString "White")))))
          (hasheq 'resourceType "Observation" 'id "bp" 'status "final" 'subject (hasheq 'reference "Patient/ann")
                  'meta (hasheq 'profile (list "http://hl7.org/fhir/us/core/StructureDefinition/us-core-blood-pressure"))
                  'category (list (hasheq 'coding (list (hasheq 'system "http://terminology.hl7.org/CodeSystem/observation-category" 'code "vital-signs")))
                                  (hasheq 'coding (list (hasheq 'system "http://example.org/other" 'code "x"))))
                  'code (hasheq 'coding (list (hasheq 'system "http://loinc.org" 'code "85354-9")))
                  'effectiveDateTime "2026-01-05"
                  'component (list (component "8462-4" 80) (component "8480-6" 120)))))
  (define library
    (ok-value
     (parse-cql
      (string-append
       "library Use version '1'\nusing Derived version '6.1.0'\ninclude FHIRHelpers version '4.4.000'\ncontext Patient\n"
       ;; a retrieve by the profile's name; a component's slice by its name, whatever its place
       "define Systolic: [USCoreBloodPressureProfile] B return (B.systolic.value as Quantity).value\n"
       "define Diastolic: [USCoreBloodPressureProfile] B return (B.diastolic.value as Quantity).value\n"
       ;; a category's slice: the one coding the guide fixes, not every category
       "define Vital: [USCoreBloodPressureProfile] B return B.VSCat\n"
       ;; an extension by its slice's name, and what is inside it by its own
       "define Family: Patient.name.family\n"
       "define Categories: [USCoreBloodPressureProfile] B return Count(B.category)\n"
       "define RaceUrl: Patient.race.url\n"
       ;; … and an element inside the extension by ITS slice's name
       "define RaceText: Patient.race.text\n"
       "define RaceCategory: Patient.race.ombCategory\n"))))
  (define rl (load-runtime-library library #:resolver bundled-library #:data (resources->data data)))
  (define (number v) (and (pair? v) (format "~a" (car v))))
  (check-regexp-match #rx"120" (number (rlib-value rl "Systolic")))
  (check-regexp-match #rx"80" (number (rlib-value rl "Diastolic")))
  (check-regexp-match #rx"^[(][^x]*vital-signs[^x]*[)]$" (format "~a" (rlib-value rl "Vital")) "the one category the slice names")
  (check-equal? (rlib-value rl "Categories") '(2))
  (check-equal? (rlib-value rl "RaceUrl") race)
  (check-equal? (rlib-value rl "RaceText") "White")
  (check-regexp-match #rx"2106-3" (format "~a" (rlib-value rl "RaceCategory")))
  (check-equal? (rlib-value rl "Family") '("Chalmers")))
