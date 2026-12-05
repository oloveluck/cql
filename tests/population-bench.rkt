#lang racket/base
;;; population-bench.rkt — what a patient's evaluation costs, for experiments on the evaluator.
;;;
;;;   racket tests/population-bench.rkt [measure] [copies] [rounds]
;;;
;;; A QI-Core 2024 measure's MADiE cases (tests/vendor/qicore-2024), each copied `copies` times
;;; (default 200), evaluated one patient at a time in this process through one `library-linker`,
;;; `rounds` times (default 5). Printed: each round's time, garbage-collection time and kilobytes
;;; allocated a patient, with CPU time beside wall time (wall time picks up a shared machine's
;;; neighbours); then the median round. The patients' records are read and sorted before
;;; timing, so what is timed is linking and evaluating. Every round must give the same populations
;;; as the first, and the first the cases' own MeasureReports; a round that does not is an error.
;;;
;;; Compare two versions of the engine back to back on one machine, the median of several rounds:
;;; one run is not a measurement (rounds of the same code differ by a tenth or more).
(require racket/list racket/file racket/runtime-path racket/math json
         (only-in "../run.rkt" library-linker directory-resolver caching-resolver valuesets->terminology
                  read-json-files cql-value resources->data measure-populations))

(define-runtime-path root "vendor/qicore-2024")

;; A Case is (list records expected period-start period-end)
(define (cases-of measure-name)
  (for/list ([d (in-list (directory-list (build-path root "tests" measure-name) #:build? #t))]
             #:when (directory-exists? d))
    (define jsons (for/list ([f (in-list (directory-list d #:build? #t))] #:when (regexp-match? #rx"[.]json$" f))
                    (call-with-input-file f read-json)))
    (define report (findf (lambda (r) (equal? (hash-ref r 'resourceType) "MeasureReport")) jsons))
    (list (remove report jsons)
          (for/hash ([p (in-list (hash-ref (car (hash-ref report 'group)) 'population))])
            (values (hash-ref (car (hash-ref (hash-ref p 'code) 'coding)) 'code) (hash-ref p 'count 0)))
          (hash-ref (hash-ref report 'period) 'start)
          (hash-ref (hash-ref report 'period) 'end))))

;; copy : records tag -> records   every id and reference suffixed "-<tag>" (urls aside): a new patient
(define (copy rs tag)
  (define (walk v)
    (cond [(hash? v) (for/hasheq ([(k x) (in-hash v)])
                       (values k (if (and (memq k '(id reference)) (string? x) (not (regexp-match? #rx"^(http|urn:)" x)))
                                     (format "~a-~a" x tag)
                                     (walk x))))]
          [(list? v) (map walk v)]
          [else v]))
  (map walk rs))

(define (bench measure-name copies rounds)
  (define cases (cases-of measure-name))
  (define c0 (car cases))
  (define period (format "Interval[@~aT00:00:00.000Z, @~aT23:59:59.999Z]" (caddr c0) (cadddr c0)))
  (define libraries (build-path root "elm-corpus" "ecqm-content-qicore-2024"))
  (define resolver (caching-resolver (directory-resolver libraries)))
  (define measure (call-with-input-file (build-path root "measure" (format "~a.json" measure-name)) read-json))
  (define link (library-linker (resolver (string->symbol measure-name) #f) #:resolver resolver #:offset 0
                               #:valuesets (valuesets->terminology (read-json-files (build-path root "valueset")))
                               #:parameters (hash "Measurement Period" (cql-value period #:offset 0))))
  (define patients (for*/list ([(c i) (in-indexed cases)] [k (in-range copies)])
                     (cons (cadr c) (resources->data (copy (car c) (format "c~ak~a" i k))))))
  (define (run) (for/list ([p (in-list patients)]) (measure-populations measure (link (cdr p)))))
  (define first (run))                                          ; warm: translations, value sets
  (unless (equal? first (map car patients))
    (error 'population-bench "~a of ~a patients differ from their case's MeasureReport"
           (count (lambda (a e) (not (equal? a e))) first (map car patients)) (length patients)))
  (printf "~a, ~a patients\n" measure-name (length patients))
  (define times
    (for/list ([r (in-range rounds)])
      (collect-garbage) (collect-garbage)
      (define b0 (current-memory-use 'cumulative)) (define g0 (current-gc-milliseconds))
      (define t0 (current-inexact-milliseconds)) (define c0 (current-process-milliseconds))
      (define answers (run))
      (define ms (- (current-inexact-milliseconds) t0)) (define cpu (- (current-process-milliseconds) c0))
      (unless (equal? answers first) (error 'population-bench "round ~a's populations differ" r))
      (printf "  round ~a: ~a ms (cpu ~a), gc ~a ms, ~a KB a patient\n" (add1 r) (exact-round ms) cpu
              (- (current-gc-milliseconds) g0)
              (exact-round (/ (- (current-memory-use 'cumulative) b0) 1024.0 (length patients))))
      (cons ms cpu)))
  (define (median xs) (list-ref (sort xs <) (quotient (length xs) 2)))
  (define wall (median (map car times))) (define cpu (median (map cdr times)))
  (printf "  median ~a ms (cpu ~a), ~a µs a patient\n" (exact-round wall) cpu (exact-round (/ (* 1000 wall) (length patients)))))

(module+ main
  (define args (current-command-line-arguments))
  (define (arg i default) (if (> (vector-length args) i) (vector-ref args i) default))
  (bench (arg 0 "BreastCancerScreeningFHIR")
         (string->number (arg 1 "200"))
         (string->number (arg 2 "5"))))
