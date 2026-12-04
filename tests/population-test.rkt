#lang racket/base
;;; population-test.rkt — cql/population against the one-patient route and the cases' own reports.
;;; Breast Cancer Screening's 58 MADiE cases (QI-Core 2024): each case's populations through
;;; population-populations, here and on two worker processes, are the same as measure-populations
;;; over the case's data linked on its own, and every case gets what its MeasureReport expects.
(require rackunit racket/list racket/file racket/runtime-path json
         cql/population
         (only-in cql/run directory-resolver caching-resolver valuesets->terminology read-json-files
                  load-runtime-library resources->data measure-populations cql-value))

(define-runtime-path root "vendor/qicore-2024")
(define measure-name "BreastCancerScreeningFHIR")
(define libraries (build-path root "elm-corpus" "ecqm-content-qicore-2024"))

;; a case: (list records expected-populations period)
(define cases
  (for/list ([d (in-list (directory-list (build-path root "tests" measure-name) #:build? #t))]
             #:when (directory-exists? d))
    (define jsons (for/list ([f (in-list (directory-list d #:build? #t))] #:when (regexp-match? #rx"[.]json$" f))
                    (call-with-input-file f read-json)))
    (define report (findf (lambda (r) (equal? (hash-ref r 'resourceType) "MeasureReport")) jsons))
    (list (remove report jsons)
          (for/hash ([p (in-list (hash-ref (car (hash-ref report 'group)) 'population))])
            (values (hash-ref (car (hash-ref (hash-ref p 'code) 'coding)) 'code) (hash-ref p 'count 0)))
          (hash-ref report 'period))))

(define period (caddr (car cases)))
(define period-text (format "Interval[@~aT00:00:00.000Z, @~aT23:59:59.999Z]" (hash-ref period 'start) (hash-ref period 'end)))
(check-true (andmap (lambda (c) (equal? (caddr c) period)) cases) "every case names one period")

(define measure (call-with-input-file (build-path root "measure" (format "~a.json" measure-name)) read-json))
(define spec (hash 'measure measure 'library measure-name 'libraries (path->string libraries)
                   'valuesets (path->string (build-path root "valueset")) 'offset 0
                   'parameters (hash "Measurement Period" period-text)))

;; the one-patient route
(define resolver (caching-resolver (directory-resolver libraries)))
(define tx (valuesets->terminology (read-json-files (build-path root "valueset"))))
(define (alone records)
  (measure-populations
   measure
   (load-runtime-library (resolver (string->symbol measure-name) #f) #:resolver resolver #:valuesets tx #:offset 0
                         #:data (resources->data records)
                         #:parameters (hash "Measurement Period" (cql-value period-text #:offset 0)))))

(define patients (map car cases))
(define here (population-populations spec patients #:workers 1))
(define apart (population-populations spec (append patients patients patients) #:workers 2))   ; > 64: two batches

(check-equal? here (map alone patients) "in this process: the one-patient route's answers")
(check-equal? apart (append here here here) "on two workers: the same answers, in order")
(check-equal? (for/sum ([a (in-list here)] [c (in-list cases)]) (if (equal? a (cadr c)) 1 0)) (length cases)
              "every case gets what its MeasureReport expects")
