#lang racket/base

;;; core-model-test.rkt — the FHIR models made from core packages (model/core-package.rkt).
;;;
;;; The reference translator ships a FHIR model for 4.0.1 alone, so FHIR 5.0.0 and 6.0.0-ballot4 are
;;; generated here from those versions' core packages. Three things hold that:
;;;  1. THE GENERATOR, HELD TO THE REFERENCE: made from the R4 core package, the model is the
;;;     reference's 4.0.1 document class for class — the same classes, bases, elements and types,
;;;     primary code paths and retrievability — but for the one stated departure (a `code` bound to
;;;     a required value set is `code`, where the reference makes a class of the value set) and
;;;     for the compartment paths of eleven classes, each of which is the reference's own slip (a
;;;     fragment of a FHIRPath filter as an element name; one path where the parameter has four).
;;;  2. THE SHIPPED FILES ARE WHAT THE GENERATOR MAKES from the installed core packages, and name
;;;     no type the model lacks.
;;;  3. A LIBRARY WRITTEN FOR R6 (and one for R5) translates and runs over that version's data,
;;;     reads what the version renamed, and is refused the elements the version dropped.
;;; 1 and 2 need the fhir-spec package (the core packages); without it they are skipped, with a note.

(require rackunit racket/list racket/match racket/set racket/string racket/runtime-path
         (only-in json string->jsexpr)
         "../model/core-package.rkt" "../model/modelinfo.rkt"
         (only-in "../run.rkt" evaluate-library)
         (only-in "../parser/parse.rkt" parse-cql)
         (only-in "../compile.rkt" compile-library/errors)
         (only-in "../error.rkt" cql-error-message)
         (only-in "../value.rkt" render)
         (only-in fhir/result/result ok? ok-value))

(define-runtime-path model-dir "../model")
(define (form-of file) (call-with-input-file (build-path model-dir file) read))
(define (types-of form) (cdr (assq 'types (filter pair? form))))
(define reference (form-of "fhir-4.0.1.rktd"))

;; ---- 1. the generator against the reference, on R4 ---------------------------------------------
;; code-class? : TypeForm -> boolean   the reference's class of a required value set
(define (code-class? t)
  (and (equal? (caddr t) "FHIR.Element") (not (list-ref t 3)) (equal? (list-ref t 7) '(("value" "System.String" #f)))))
;; as-compared : TypeSpec (setof class-name) -> TypeSpec   a value-set class is `code`; a choice's
;; members in name order (the document's order is its generator's)
(define (as-compared spec code-classes)
  (match spec
    [(? string? s) (if (set-member? code-classes s) "FHIR.code" s)]
    [(cons 'choice ts) (cons 'choice (sort (remove-duplicates (map (lambda (t) (as-compared t code-classes)) ts)) string<?))]
    [(cons tag ts) (cons tag (map (lambda (t) (as-compared t code-classes)) ts))]))
(define contexts '("Patient" "Practitioner" "Encounter" "Device" "RelatedPerson"))
(define (compartment-paths m class)
  (for/list ([c (in-list contexts)]) (cons c (sort (model-relationships m class c) string<?))))

(define r4 (core-package-of "4.0.1"))
(cond
  [(not r4) (eprintf "core-model-test: no FHIR core package is installed (fhir-spec): the generator is not compared\n")]
  [else
   (define generated (core-package->form r4 "4.0.1" #:code-paths (reference-code-paths reference)))
   (define code-classes (for/set ([t (in-list (types-of reference))] #:when (code-class? t)) (cadr t)))
   (define theirs (for/hash ([t (in-list (types-of reference))] #:unless (code-class? t)) (values (cadr t) t)))
   (define ours (for/hash ([t (in-list (types-of generated))]) (values (cadr t) t)))
   (define their-model (form->model reference))
   (define our-model (form->model generated))
   (test-case "from the R4 core package: the reference's classes, no more and no fewer"
     (check-equal? (set-count code-classes) 247)
     (check-equal? (sort (hash-keys ours) string<?) (sort (hash-keys theirs) string<?))
     (check-equal? (hash-count ours) 684))
   (define (facts t) (list (caddr t) (list-ref t 3) (list-ref t 4) (list-ref t 5) (list-ref t 6)
                           (for/list ([e (in-list (list-ref t 7))]) (list (car e) (as-compared (cadr e) code-classes)))))
   (test-case "each class: the same base, identifier, primary code path, retrievability and elements, in order"
     (for ([(name t) (in-hash theirs)])
       (check-equal? (facts (hash-ref ours name)) (facts t) name)))
   (test-case "the same conversions and contexts"
     (define (clause form k) (cdr (assq k (filter pair? form))))
     ;; the reference's, and one for each primitive that narrows another (the reference leaves
     ;; `code` to `string`'s; from R5 on a primitive is no subtype of another, so each has its own)
     (define stated (for/set ([c (in-list (clause reference 'conversions))] #:unless (set-member? code-classes (car c))) c))
     (define made (list->set (clause generated 'conversions)))
     (check-true (subset? stated made))
     (check-equal? (sort (for/list ([c (in-set (set-subtract made stated))]) (car c)) string<?)
                   '("FHIR.canonical" "FHIR.code" "FHIR.id" "FHIR.markdown" "FHIR.oid" "FHIR.positiveInt" "FHIR.unsignedInt"
                     "FHIR.url" "FHIR.uuid"))
     (check-equal? (list->set (clause generated 'contexts)) (list->set (clause reference 'contexts))))
   (test-case "the compartment paths: the reference's, but where its own key is no path"
     (define differing
       (sort (for/list ([name (in-hash-keys theirs)]
                        #:unless (equal? (compartment-paths our-model name) (compartment-paths their-model name)))
               name)
             string<?))
     (check-equal? differing
                   '("FHIR.AuditEvent" "FHIR.Basic" "FHIR.Claim" "FHIR.DeviceRequest" "FHIR.Encounter" "FHIR.EpisodeOfCare"
                     "FHIR.ExplanationOfBenefit" "FHIR.Invoice" "FHIR.MeasureReport" "FHIR.Person" "FHIR.Provenance"))
     ;; nine: the reference's key is a fragment of a filter (`where(resolve() is Patient)`, `code as
     ;; Reference)`), which is no element; ours is the element the search parameter walks
     (check-equal? (cdr (assoc "Patient" (compartment-paths their-model "FHIR.MeasureReport"))) '("where(resolve() is Patient)"))
     (check-equal? (cdr (assoc "Patient" (compartment-paths our-model "FHIR.MeasureReport"))) '("subject"))
     (check-equal? (cdr (assoc "Patient" (compartment-paths our-model "FHIR.AuditEvent"))) '("agent.who" "entity.what"))
     ;; two: the reference keeps one of the paths a parameter has (a claim's devices)
     (check-equal? (cdr (assoc "Device" (compartment-paths their-model "FHIR.Claim"))) '("item.detail.subDetail.udi"))
     (check-equal? (cdr (assoc "Device" (compartment-paths our-model "FHIR.Claim")))
                   '("item.detail.subDetail.udi" "item.detail.udi" "item.udi" "procedure.udi")))])

;; ---- 2. the shipped models ---------------------------------------------------------------------
(define shipped '(("5.0.0" . "fhir-5.0.0.rktd") ("6.0.0-ballot4" . "fhir-6.0.0-ballot4.rktd")))
(define (leaves spec) (if (string? spec) (list spec) (append-map leaves (cdr spec))))
(for ([entry (in-list shipped)])
  (define version (car entry))
  (define form (form-of (cdr entry)))
  (test-case (format "FHIR ~a: every type an element names is a class of the model, or System's" version)
    (define names (for/set ([t (in-list (types-of form))]) (cadr t)))
    (check-equal? (remove-duplicates
                   (for*/list ([t (in-list (types-of form))] [e (in-list (list-ref t 7))] [l (in-list (leaves (cadr e)))]
                               #:unless (or (set-member? names l) (regexp-match? #rx"^System[.]" l)))
                     (list (cadr t) (car e) l)))
                  '())
    (check-true (set-member? names "FHIR.Patient"))
    (check-true (> (set-count names) 600)))
  (define package (core-package-of version))
  (when package
    (test-case (format "FHIR ~a: the shipped file is what the generator makes from the core package" version)
      (check-equal? (core-package->form package version #:code-paths (reference-code-paths reference)) form))))

(test-case "a `using FHIR` that states no version still means 4.0.1"
  (check-equal? (model-version (find-model "FHIR" #f)) "4.0.1")
  (check-equal? (model-version (find-model "FHIR" "6.0.0-ballot4")) "6.0.0-ballot4")
  (check-equal? (model-version (find-model "FHIR" "5.0.0")) "5.0.0")
  ;; a mapping model's target, named by url alone, is the reference's FHIR
  (check-equal? (model-version (find-model-by-url "http://hl7.org/fhir")) "4.0.1"))

(test-case "what the versions changed is in the models"
  (define r6 (find-model "FHIR" "6.0.0-ballot4"))
  (define r4m (find-model "FHIR" "4.0.1"))
  (check-equal? (model-element-type r6 "FHIR.MedicationRequest" "medication") "FHIR.CodeableReference")
  (check-true (choice-ctype? (model-element-type r4m "FHIR.MedicationRequest" "medication")))
  (check-false (model-element-type r6 "FHIR.MedicationRequest" "reasonCode"))
  (check-equal? (class-info-primary-code-path (model-class r6 "FHIR.MedicationRequest")) "medication.concept")
  (check-equal? (class-info-primary-code-path (model-class r6 "FHIR.Observation")) "code")
  (check-equal? (model-relationships r6 "FHIR.Observation" "Patient") '("subject" "performer"))
  (check-equal? (model-relationships r6 "FHIR.Encounter" "Patient") '("subject"))
  (check-equal? (model-element-type r6 "FHIR.integer64" "value") "Long")
  (check-true (model-subtype? r6 "FHIR.Patient" "FHIR.DomainResource")))

;; ---- 3. libraries over each version's data -----------------------------------------------------
(define (library version)
  (format #<<CQL
library Rx version '1.0.0'
using FHIR version '~a'
include FHIRHelpers version '~a'
codesystem "RxNorm": 'http://www.nlm.nih.gov/research/umls/rxnorm'
code "Oxycodone": '1049502' from "RxNorm"
context Patient
define "Female": Patient.gender = 'female'
define "Age": AgeInYearsAt(@2026-01-01)
define "Orders": [MedicationRequest: "Oxycodone"]
define "Active": exists ("Orders" O where O.status = 'active')
define "Ordered On": First("Orders" O return O.authoredOn)
define "After 2025": exists ("Orders" O where O.authoredOn after @2025-12-31)
define "Codes": flatten ([MedicationRequest] M return (M.medication.concept.coding C return C.code.value))
define "Readings": [Observation] O where (O.value as Quantity) > 7 '%'
CQL
          version version))

(define data
  (map string->jsexpr
       (list "{\"resourceType\":\"Patient\",\"id\":\"ann\",\"gender\":\"female\",\"birthDate\":\"1980-02-28\"}"
             (string-append "{\"resourceType\":\"MedicationRequest\",\"id\":\"rx1\",\"status\":\"active\",\"intent\":\"order\","
                            "\"medication\":{\"concept\":{\"coding\":[{\"system\":\"http://www.nlm.nih.gov/research/umls/rxnorm\",\"code\":\"1049502\"}]}},"
                            "\"subject\":{\"reference\":\"Patient/ann\"},\"authoredOn\":\"2026-01-05\"}")
             (string-append "{\"resourceType\":\"MedicationRequest\",\"id\":\"rx2\",\"status\":\"active\",\"intent\":\"order\","
                            "\"medication\":{\"concept\":{\"coding\":[{\"system\":\"http://www.nlm.nih.gov/research/umls/rxnorm\",\"code\":\"999\"}]}},"
                            "\"subject\":{\"reference\":\"Patient/ann\"},\"authoredOn\":\"2026-02-05\"}")
             (string-append "{\"resourceType\":\"Observation\",\"id\":\"a1c\",\"status\":\"final\",\"code\":{\"text\":\"HbA1c\"},"
                            "\"subject\":{\"reference\":\"Patient/ann\"},"
                            "\"valueQuantity\":{\"value\":8.1,\"unit\":\"%\",\"system\":\"http://unitsofmeasure.org\",\"code\":\"%\"}}")
             ;; an order that names another patient is not this patient's
             (string-append "{\"resourceType\":\"MedicationRequest\",\"id\":\"rx3\",\"status\":\"active\",\"intent\":\"order\","
                            "\"medication\":{\"concept\":{\"coding\":[{\"system\":\"http://www.nlm.nih.gov/research/umls/rxnorm\",\"code\":\"1049502\"}]}},"
                            "\"subject\":{\"reference\":\"Patient/bob\"},\"authoredOn\":\"2026-03-05\"}"))))

(define (ids value) (map (lambda (r) (hash-ref (string->jsexpr (render r)) 'id)) value))
(for ([version (in-list '("5.0.0" "6.0.0-ballot4"))])
  (test-case (format "a library over FHIR ~a runs over that version's data" version)
    (define lib (ok-value (parse-cql (library version))))
    (define results (evaluate-library lib data))
    (define (value name) (hash-ref results name))
    (check-equal? (value "Female") #t)
    (check-equal? (render (value "Age")) "45")
    ;; the retrieve's code filter reads `medication.concept`: what R4 wrote as medicationCodeableConcept
    (check-equal? (ids (value "Orders")) '("rx1"))
    (check-equal? (value "Active") #t)
    (check-equal? (value "After 2025") #t)
    (check-equal? (sort (map render (value "Codes")) string<?) '("1049502" "999"))
    (check-equal? (ids (value "Readings")) '("a1c"))))

;; errors-of : text -> (listof string)   the library's translation errors
(define (errors-of text)
  (define-values (_elm errors) (compile-library/errors (ok-value (parse-cql text))))
  (map cql-error-message errors))
(test-case "an element another version has is no element of this one"
  (define (one version expression)
    (errors-of (format "library T\nusing FHIR version '~a'\ninclude FHIRHelpers version '~a'\ncontext Patient\ndefine X: [MedicationRequest] M return ~a\n"
                       version version expression)))
  (check-equal? (one "6.0.0-ballot4" "M.medication.concept") '())
  (check-regexp-match #rx"MedicationRequest has no element 'reasonCode'" (car (one "6.0.0-ballot4" "M.reasonCode")))
  (check-equal? (one "4.0.1" "M.reasonCode") '())
  (check-equal? (one "6.0.0-ballot4" "M.reason") '())
  (check-regexp-match #rx"MedicationRequest has no element 'reason'" (car (one "4.0.1" "M.reason"))))
