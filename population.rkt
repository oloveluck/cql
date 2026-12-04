#lang racket/base
;;; population.rkt — a measure's populations for every patient of a population, on every core.
;;;
;;; A patient's evaluation depends only on that patient's records, so a population is split over
;;; worker processes (fhir/parallel: each a `racket` of its own, with its own heap). A worker starts
;;; empty: it is given a Spec once — plain data naming the measure, where its libraries and value
;;; sets are, and its parameters — and makes the library's linker from it (translating the library
;;; and its includes, reading the value sets), then is given patients as it finishes them.
;;;
;;; Data definitions
;;;   A Spec is (hash 'measure Measure-jsexpr     the Measure resource (its first group is scored)
;;;                   'library string              the main library's name
;;;                   'libraries path-string       the directory of <Name>.cql files it includes
;;;                   'valuesets path-string       a directory of ValueSet JSON files (expansions)
;;;                   'parameters (hash string string)   name -> a CQL expression for its value
;;;                   'offset integer|#f)          the evaluation's timezone offset, in minutes
;;;   A Patient is (listof jsexpr): the patient's records, its Patient among them.
;;;   An Answer is (hash code -> 0|1), the patient's populations, or a string: why it failed.
(require racket/contract
         (only-in racket/list split-at append-map)
         (only-in fhir/parallel make-worker-pool pool-map close-worker-pool default-workers)
         (only-in "run.rkt" library-linker directory-resolver caching-resolver valuesets->terminology
                  read-json-files cql-value resources->data measure-populations)
         (only-in "error.rkt" cql-error? cql-error-string))

(provide
 (contract-out
  ;; population-populations : Spec (listof Patient) [#:workers n] -> (listof Answer)   in order
  [population-populations (->* (hash? (listof list?)) (#:workers exact-positive-integer?)
                               (listof (or/c hash? string?)))]
  ;; spec-evaluator : Spec -> (Patient -> Answer)   what each worker makes of the Spec
  [spec-evaluator (-> hash? (-> list? (or/c hash? string?)))])
 batch-evaluator)

;; population-populations : Spec (listof Patient) [#:workers n] -> (listof Answer)
;; Patients go to the workers in batches (a message each way per batch, not per patient), a worker
;; taking the next batch when it finishes one. With one worker they are evaluated here, by the same
;; function.
(define (population-populations spec patients #:workers [workers (default-workers)])
  (define n (min workers (max 1 (quotient (length patients) batch-size))))
  (define pool (make-worker-pool (list 'cql/population 'batch-evaluator) #:workers n #:init spec))
  (dynamic-wind void
                (lambda () (append-map values (pool-map pool (batches patients))))
                (lambda () (close-worker-pool pool))))

(define batch-size 64)
;; batches : (listof X) -> (listof (listof X))   in order, batch-size at a time
(define (batches xs)
  (if (<= (length xs) batch-size)
      (if (null? xs) '() (list xs))
      (let-values ([(a b) (split-at xs batch-size)]) (cons a (batches b)))))

;; batch-evaluator : Spec -> ((listof Patient) -> (listof Answer))   what each worker makes of the Spec
(define (batch-evaluator spec)
  (define evaluate (spec-evaluator spec))
  (lambda (patients) (map evaluate patients)))

;; spec-evaluator : Spec -> (Patient -> Answer)
(define (spec-evaluator spec)
  (define offset (hash-ref spec 'offset #f))
  (define resolver (caching-resolver (directory-resolver (hash-ref spec 'libraries))))
  (define lib (or (resolver (string->symbol (hash-ref spec 'library)) #f)
                  (error 'population "library ~a not found in ~a" (hash-ref spec 'library) (hash-ref spec 'libraries))))
  (define params (for/hash ([(name text) (in-hash (hash-ref spec 'parameters (hash)))])
                   (values name (cql-value text #:offset offset))))
  (define link (library-linker lib #:resolver resolver #:offset offset #:parameters params
                               #:valuesets (valuesets->terminology (read-json-files (hash-ref spec 'valuesets)))))
  (define measure (hash-ref spec 'measure))
  (lambda (records)
    (with-handlers ([cql-error? cql-error-string] [exn:fail? exn-message])
      (measure-populations measure (link (resources->data records))))))
