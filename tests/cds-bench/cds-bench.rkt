#lang racket/base
;;; cds-bench.rkt — decision-support rules over whole patients: what one patient's evaluation costs
;;; when the patient has thousands of records (the MADiE cases of population-bench.rkt hold a few).
;;;
;;;   racket tests/cds-bench/cds-bench.rkt <dir of patients> [rounds]
;;;
;;; <dir> holds <id>.ndjson.gz files, one patient's records each (extract.rkt makes three from the
;;; MIMIC-IV demo). For each patient, smallest first: the records read once, then `rounds` times
;;; (default 5, after one round that warms the process) the data scoped (resources->data), the
;;; library linked, and each rule of CdsRules.cql evaluated in order on that one runtime library — so
;;; a rule's time is what it adds to the ones before it. Printed: the medians, and each rule's answer
;;; (a list by its length). Every round must answer as the first.
(require racket/list racket/port json file/gunzip racket/runtime-path
         (only-in "../../run.rkt" library-linker directory-resolver caching-resolver resources->data)
         (only-in "../../interp.rkt" rlib-value))

(define-runtime-path here ".")
(define rules '("Potassium Results" "Latest Potassium Value" "Any High Potassium" "Stays With High Potassium"
                "Creatinine Count" "Low Hemoglobin" "Observation Count" "Lab Count"))

;; read-patient : path -> (listof jsexpr)
(define (read-patient f)
  (define bs (call-with-output-bytes (lambda (o) (call-with-input-file f (lambda (i) (gunzip-through-ports i o))))))
  (for/list ([l (in-lines (open-input-bytes bs))]) (string->jsexpr l)))
(define (timed thunk)
  (define t0 (current-inexact-monotonic-milliseconds))
  (define v (thunk))
  (values v (- (current-inexact-monotonic-milliseconds) t0)))
(define (median xs) (list-ref (sort xs <) (quotient (length xs) 2)))
(define (shown v) (cond [(list? v) (format "~a records" (length v))] [else (format "~a" v)]))

(define (bench dir rounds)
  (define resolver (caching-resolver (directory-resolver here)))
  (define link (library-linker (resolver 'CdsRules #f) #:resolver resolver #:offset 0))
  (for ([f (sort (for/list ([f (directory-list dir #:build? #t)] #:when (regexp-match? #rx"ndjson[.]gz$" f)) f)
                 < #:key file-size)])
    (define records (read-patient f))
    (define rows
      (for/list ([r (in-range (add1 rounds))])
        (collect-garbage)
        (define-values (data t-data) (timed (lambda () (resources->data records))))
        (define-values (rl t-link) (timed (lambda () (link data))))
        (list* t-data t-link (for/list ([d (in-list rules)])
                               (define-values (v t) (timed (lambda () (rlib-value rl d))))
                               (cons (shown v) t)))))
    (define answers (map car (cddr (car rows))))
    (for ([row (in-list rows)])
      (unless (equal? (map car (cddr row)) answers) (error 'cds-bench "a round answered differently")))
    (define kept (cdr rows))
    (printf "~a records: data ~a ms, link ~a ms, rules ~a ms\n" (length records)
            (real->decimal-string (median (map car kept)) 2) (real->decimal-string (median (map cadr kept)) 3)
            (real->decimal-string (median (for/list ([row kept]) (apply + (map cdr (cddr row))))) 1))
    (for ([d (in-list rules)] [i (in-naturals)] [a (in-list answers)])
      (printf "   ~a ms  ~a = ~a\n" (real->decimal-string (median (for/list ([row kept]) (cdr (list-ref (cddr row) i)))) 2) d a))))

(module+ main
  (define args (current-command-line-arguments))
  (bench (vector-ref args 0) (if (> (vector-length args) 1) (string->number (vector-ref args 1)) 5)))
