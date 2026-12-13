#lang racket/base

;;; measure-operation-test.rkt — Measure/$evaluate-measure with no server: the measure, its CQL (as
;;; Library resources), the value sets and one test patient's record form an in-memory data source,
;;; and the operation is applied by its canonical (fhir/operation, cql/measure). The populations must
;;; equal what the eCQM corpus harness expects for the case (measure-test.rkt).

(require rackunit racket/file racket/path racket/runtime-path racket/list json net/base64
         fhir/operation fhir/data-source
         (only-in cql/measure $evaluate-measure $measure-data-requirements $collect-data $care-gaps))

(define-runtime-path root "vendor/ecqm")

(define (json-files dir)
  (for/list ([f (in-directory dir)] #:when (regexp-match? #rx"[.]json$" (path->string f)))
    (call-with-input-file f read-json)))
;; a .cql file as the Library resource a server would hold
(define (cql-library f)
  (define name (path->string (path-replace-extension (file-name-from-path f) #"")))
  (hasheq 'resourceType "Library" 'id name 'name name
          'content (list (hasheq 'contentType "text/cql"
                                 'data (bytes->string/utf-8 (base64-encode (file->bytes f) #""))))))

(define m "ColorectalCancerScreeningsFHIR")
(define case-dir (build-path root "tests" m "numer-EXM130"))
;; the Measure, on a topic (the published one states none): what $care-gaps finds it by
(define measure
  (hash-set (call-with-input-file (build-path root "measure" (string-append m ".json")) read-json)
            'topic (list (hasheq 'text "Cancer screening"))))
(define data
  (resources->data-source
   (append (list measure)
           (map cql-library (filter (lambda (f) (regexp-match? #rx"[.]cql$" (path->string f)))
                                    (directory-list (build-path root "cql") #:build? #t)))
           (json-files (build-path root "valueset"))
           (json-files case-dir))))

(define (populations report)
  (for*/hash ([g (in-list (hash-ref report 'group))] [p (in-list (hash-ref g 'population))])
    (values (hash-ref (car (hash-ref (hash-ref p 'code) 'coding)) 'code) (hash-ref p 'count))))

(when (directory-exists? case-dir)
  (parameterize ([current-data-source data])
    (define pid (hash-ref (car ((data-source-all data) "Patient")) 'id))
    ;; by reference, with the Measure by id; the period at the corpus's -07:00
    (define report (apply-operation "http://hl7.org/fhir/OperationDefinition/Measure-evaluate-measure"
                                    #:measure (hash-ref measure 'id)
                                    #:periodStart "2021-01-01T00:00:00-07:00" #:periodEnd "2021-12-31"
                                    #:subject (string-append "Patient/" pid)))
    (check-equal? (hash-ref report 'resourceType) "MeasureReport")
    (check-equal? (hash-ref report 'type) "individual")
    (check-equal? (hash-ref (populations report) "numerator") 1)
    (check-equal? (hash-ref (populations report) "denominator") 1)
    ;; piped: the Measure itself is the subject
    (check-equal? (populations ($evaluate-measure measure #:periodStart "2021-01-01T00:00:00-07:00" #:periodEnd "2021-12-31"))
                  (populations report))
    (check-exn #rx"needs input 'periodStart'" (lambda () ($evaluate-measure measure #:periodEnd "2021-12-31")))
    ;; Measure/$data-requirements: a module definition of what the criteria reach — the Patient and
    ;; the screening procedures and results the populations read, each with its profile and its
    ;; value set — and what the Library depends on
    (define needs ($measure-data-requirements measure #:periodStart "2021-01-01" #:periodEnd "2021-12-31"))
    (check-equal? (hash-ref needs 'resourceType) "Library")
    (check-equal? (hash-ref (car (hash-ref (hash-ref needs 'type) 'coding)) 'code) "module-definition")
    (define required (hash-ref needs 'dataRequirement))
    (check-not-false (member "Patient" (map (lambda (d) (hash-ref d 'type)) required)))
    (check-not-false (for/or ([d (in-list required)])
                       (and (equal? (hash-ref d 'type) "Procedure")
                            (for/or ([f (in-list (hash-ref d 'codeFilter '()))]) (string? (hash-ref f 'valueSet #f))))))
    (check-true (for/and ([a (in-list (hash-ref needs 'relatedArtifact))]) (equal? (hash-ref a 'type) "depends-on")))
    (check-regexp-match #rx"ColorectalCancerScreeningsFHIR" (hash-ref (car (hash-ref needs 'relatedArtifact)) 'resource))
    ;; Measure/$collect-data: a data-collection report and the subject's resources of those types
    (define collected ($collect-data measure #:periodStart "2021-01-01" #:periodEnd "2021-12-31" #:subject (string-append "Patient/" pid)))
    (define parts (hash-ref collected 'parameter))
    (check-equal? (hash-ref (hash-ref (car parts) 'resource) 'type) "data-collection")
    (check-equal? (hash-ref (hash-ref (hash-ref (car parts) 'resource) 'subject) 'reference) (string-append "Patient/" pid))
    (define types (remove-duplicates (map (lambda (p) (hash-ref (hash-ref p 'resource) 'resourceType)) (cdr parts))))
    (check-not-false (member "Patient" types))
    (check-true (for/and ([t (in-list types)]) (and (member t (map (lambda (d) (hash-ref d 'type)) required)) #t)))
    (check-equal? (length (hash-ref (hash-ref (car parts) 'resource) 'evaluatedResource)) (length (cdr parts)))
    ;; Measure/$care-gaps: a document; this patient is in the numerator, so the gap is closed, and
    ;; there is no issue; on another topic there is no Measure to report
    (define gaps (apply-operation "Measure/$care-gaps" #:topic "cancer screening" #:subject (string-append "Patient/" pid)
                                  #:periodStart "2021-01-01T00:00:00-07:00" #:periodEnd "2021-12-31"))
    (check-equal? (hash-ref gaps 'type) "document")
    (define resources (map (lambda (e) (hash-ref e 'resource)) (hash-ref gaps 'entry)))
    (check-equal? (map (lambda (r) (hash-ref r 'resourceType)) resources) '("Composition" "MeasureReport"))
    (define section (car (hash-ref (car resources) 'section)))
    (check-equal? (hash-ref (hash-ref section 'code) 'text) "closed")
    (check-equal? (hash-ref (hash-ref section 'focus) 'reference) (hash-ref (cadr (hash-ref gaps 'entry)) 'fullUrl))
    (check-equal? (length (hash-ref (apply-operation "Measure/$care-gaps" #:topic "immunization" #:subject (string-append "Patient/" pid)
                                                     #:periodStart "2021-01-01" #:periodEnd "2021-12-31")
                                    'entry))
                  1)
    ;; a subject the data does not hold is an error, not a report of zeros
    (check-exn #rx"the subject Patient/nobody is not in the data source"
               (lambda () ($evaluate-measure measure #:periodStart "2021-01-01" #:periodEnd "2021-12-31" #:subject "Patient/nobody")))))

;; a patient counted in the denominator and not in the numerator: the gap is open, and the
;; document holds a DetectedIssue whose evidence is the report
(define open-dir (build-path root "tests" m "denom-EXM130"))
(when (directory-exists? open-dir)
  (define open-data
    (resources->data-source
     (append (list measure)
             (map cql-library (filter (lambda (f) (regexp-match? #rx"[.]cql$" (path->string f)))
                                      (directory-list (build-path root "cql") #:build? #t)))
             (json-files (build-path root "valueset"))
             (json-files open-dir))))
  (parameterize ([current-data-source open-data])
    (define pid (hash-ref (car ((data-source-all open-data) "Patient")) 'id))
    (define gaps ($care-gaps #:topic "Cancer screening" #:subject (string-append "Patient/" pid)
                             #:periodStart "2021-01-01T00:00:00-07:00" #:periodEnd "2021-12-31"))
    (define entries (hash-ref gaps 'entry))
    (define resources (map (lambda (e) (hash-ref e 'resource)) entries))
    (check-equal? (map (lambda (r) (hash-ref r 'resourceType)) resources) '("Composition" "MeasureReport" "DetectedIssue"))
    (check-equal? (hash-ref (hash-ref (car (hash-ref (car resources) 'section)) 'code) 'text) "open")
    (check-equal? (hash-ref (car (hash-ref (car (hash-ref (caddr resources) 'evidence)) 'detail)) 'reference)
                  (hash-ref (cadr entries) 'fullUrl))))
