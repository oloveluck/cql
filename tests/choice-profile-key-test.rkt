#lang racket/base

;;; choice-profile-key-test.rkt — a choice member that is a PROFILE of a datatype is read under the
;;; datatype's key. FHIR's `Dosage.doseAndRate.dose[x]` is a Range or a SimpleQuantity, and FHIR
;;; JSON writes the second as `doseQuantity` (a choice is named by the datatype, never by a profile
;;; of it). The engine made the key from the member's own name (`doseSimpleQuantity`), which no
;;; resource holds: every dose read as nothing, and with it whatever is computed from a dose —
;;; found calling CDC's opioid rules through their hooks (fhir-examples' ecosystem/hooks.rkt), whose
;;; morphine-equivalent calculation answered null for every prescription. The representation says
;;; it now (model/fhir-4.0.1.representation.rktd, `choice-suffixes`: the model's eight such choices).

(require rackunit
         (only-in cql/parser/parse parse-cql)
         cql/run
         (only-in cql/interp rlib-value)
         (only-in cql/value cql-null? render)
         (only-in fhir/result/result ok-value))

(define order
  (hasheq 'resourceType "MedicationRequest" 'id "o" 'status "active" 'intent "order"
          'subject (hasheq 'reference "Patient/p")
          'medicationCodeableConcept (hasheq 'text "a patch")
          'dosageInstruction
          (list (hasheq 'doseAndRate (list (hasheq 'doseQuantity (hasheq 'value 2.5 'unit "mg" 'system "http://unitsofmeasure.org" 'code "mg")))
                        'maxDosePerAdministration (hasheq 'value 5 'unit "mg" 'system "http://unitsofmeasure.org" 'code "mg"))
                (hasheq 'doseAndRate (list (hasheq 'doseRange (hasheq 'low (hasheq 'value 1 'unit "mg") 'high (hasheq 'value 2 'unit "mg"))))))))

(define text
  (string-append
   "library T\nusing FHIR version '4.0.1'\ninclude FHIRHelpers version '4.0.1'\ncontext Patient\n"
   "define function AsSimple(q FHIR.SimpleQuantity): q\n"
   "define Dose: singleton from ([MedicationRequest] M return M.dosageInstruction[0].doseAndRate[0].dose)\n"
   "define IsSimple: Dose is FHIR.SimpleQuantity\n"
   "define IsRange: Dose is FHIR.Range\n"
   "define Value: (Dose as FHIR.SimpleQuantity).value.value\n"
   "define Given: AsSimple(Dose).unit.value\n"
   "define Converted: FHIRHelpers.ToQuantity(Dose as FHIR.SimpleQuantity) > 2 'mg'\n"
   "define Second: singleton from ([MedicationRequest] M return M.dosageInstruction[1].doseAndRate[0].dose) is FHIR.Range\n"
   "define Max: singleton from ([MedicationRequest] M return M.dosageInstruction[0].maxDosePerAdministration.value.value)\n"))

(define lib
  (load-runtime-library (ok-value (parse-cql text))
                        #:resolver bundled-library
                        #:data (resources->data (list (hasheq 'resourceType "Patient" 'id "p") order))
                        #:valuesets (valuesets->terminology '())))
(define (value name) (rlib-value lib name))

(test-case "a dose written as doseQuantity is the choice's SimpleQuantity"
  (check-false (cql-null? (value "Dose")))
  (check-equal? (value "IsSimple") #t)
  (check-equal? (value "IsRange") #f)
  (check-equal? (render (value "Value")) "2.5")
  (check-equal? (value "Given") "mg")
  (check-equal? (value "Converted") #t))

(test-case "the other member, and a SimpleQuantity that is no choice, read as before"
  (check-equal? (value "Second") #t)
  (check-equal? (render (value "Max")) "5"))
