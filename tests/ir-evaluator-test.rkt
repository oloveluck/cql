#lang racket/base

;;; ir-evaluator-test.rkt — CQL through the Core IR (ir/*) against interp.rkt's two evaluators,
;;; result by result, through fhir/ir/harness.
;;;
;;; Arms: `compiled` (interp.rkt's closure compiler, the default and the reference here), `tree` (its
;;; tree walker), and the IR route on each back end with no pass and with every pass: `ir-tree`,
;;; `ir-closure`, `ir-tree+passes`, `ir-closure+passes`. An Outcome is (list 'value V) or
;;; (list 'error Kind Message): Kind tells a CQL error (a raised cql-error) from any other — a back
;;; end that raised the right words as the wrong kind of error differs. Every program each IR arm
;;; runs is verified (CQL's dialect, the back end) before it is compiled (ir/run raises otherwise),
;;; and the HL7 suite's programs are verified through the harness's #:verify besides.
;;; Corpora, as tests/evaluator-test.rkt's: every HL7 suite expression and output (one environment
;;; for an expression's arms, so Now() agrees); every definition of the ELM corpus's 32 libraries over
;;; no data; every definition of the eCQMs over the 76 patients.

(require rackunit racket/list racket/string racket/runtime-path xml
         fhir/ir/ast fhir/ir/harness
         (only-in fhir/ir/check verify)
         (only-in cql/parser/parse parse-cql-expr)
         (only-in cql/parser/ast cql-library-defs cql-def? cql-def-name)
         (only-in cql/compile compile-expr)
         (only-in cql/interp eval-elm eval-elm/compiled make-ienv current-elm-evaluator
                  current-compile-after run-elm)
         (only-in cql/error cql-error? cql-error-string)
         cql/run
         (only-in cql/ir/run runner-for current-ir-backend current-ir-passes)
         (only-in cql/ir/lower lower-elm)
         (only-in cql/ir/catalogue cql-dialect)
         (only-in fhir/result/result ok? ok-value)
         "measure-harness.rkt"
         "elm-corpus-harness.rkt")

(provide arms arm-outcome cql-outcome with-arm)

(define-runtime-path suite-dir "vendor/cql-tests")
(define-runtime-path elm-corpus "vendor/elm-corpus")
(define-runtime-path ecqm "vendor/ecqm")

;; arms : the arms, the reference first
;; tiered is the default evaluator (the walker for a node without a query until it has done its
;; budget of work, the Core IR after and for every query); tiered-1 the same with a budget of one
;; node, so whatever an earlier arm walked is the IR's and the rest crosses over at its second use.
(define arms '(compiled tree ir-tree ir-closure ir-tree+passes ir-closure+passes tiered tiered-1))

;; cql-outcome : (-> Value) -> Outcome
(define (cql-outcome thunk)
  (with-handlers ([cql-error? (lambda (e) (list 'error 'cql (cql-error-string e)))]
                  [exn:fail? (lambda (e) (list 'error 'racket (exn-message e)))])
    (list 'value (thunk))))

;; with-arm : Arm (-> X) -> X   the thunk with the arm's evaluator in force (libraries, run-elm)
(define (with-arm arm thunk)
  (case arm
    [(compiled) (parameterize ([current-elm-evaluator 'compiled]) (thunk))]
    [(tree) (parameterize ([current-elm-evaluator 'tree]) (thunk))]
    [(tiered) (parameterize ([current-elm-evaluator 'tiered]) (thunk))]
    [(tiered-1) (parameterize ([current-elm-evaluator 'tiered] [current-compile-after 1]) (thunk))]
    [else
     (define s (symbol->string arm))
     (parameterize ([current-elm-evaluator 'ir]
                    [current-ir-backend (if (regexp-match? #rx"^ir-tree" s) 'tree 'closure)]
                    [current-ir-passes (if (regexp-match? #rx"passes$" s) "all" "none")])
       (thunk))]))

;; arm-outcome : Arm ELM Env -> Outcome   one node by one arm
(define (arm-outcome arm node env)
  (cql-outcome
   (lambda ()
     (case arm
       [(compiled) (eval-elm/compiled node env)]
       [(tree) (eval-elm node env)]
       [(tiered tiered-1) (with-arm arm (lambda () (run-elm node env)))]
       [else (with-arm arm (lambda () ((runner-for (current-ir-backend) (current-ir-passes)) node env)))]))))

;; ---- the HL7 suite, through fhir/ir/harness -------------------------------------------------------
(define (all-tests x)
  (cond [(and (element? x) (eq? (element-name x) 'test)) (list x)]
        [(element? x) (append-map all-tests (element-content x))]
        [else '()]))
(define (texts t name)
  (for/list ([c (in-list (element-content t))] #:when (and (element? c) (eq? (element-name c) name)))
    (string-trim (apply string-append (for/list ([p (element-content c)] #:when (pcdata? p)) (pcdata-string p))))))
(define (compile-text s)
  (with-handlers ([(lambda (_) #t) (lambda (_) #f)])
    (define p (parse-cql-expr s))
    (and (ok? p) (let ([c (compile-expr (ok-value p))]) (and (ok? c) (ok-value c))))))

(module+ test
  (define suite-cases
    (for*/list ([f (in-list (sort (directory-list suite-dir #:build? #t) string<? #:key path->string))]
                #:when (regexp-match? #rx"[.]xml$" (path->string f))
                [t (in-list (all-tests (document-element (call-with-input-file f read-xml))))]
                [s (in-list (append (texts t 'expression) (texts t 'output)))]
                [elm (in-value (compile-text s))] #:when elm)
      (ir-case s elm (make-ienv))))
  (check-true (>= (length suite-cases) 3590) "fewer HL7 suite expressions than expected")
  (define suite-report
    (differential suite-cases arms
                  #:run arm-outcome
                  #:verify (lambda (node) (verify (expr-program '() 'Any (lower-elm node)) #:dialect cql-dialect #:backend 'cql-closure))))
  (printf "  IR differential, HL7 suite: ~a expressions, ~a arms, ~a differ\n"
          (length suite-cases) (length arms) (length (report-differences suite-report)))
  (unless (report-ok? suite-report) (display (report-text suite-report #:show 10)))
  (check-true (report-ok? suite-report))

  ;; ---- libraries: every definition, by every arm -------------------------------------------------
  (define (compare name rows)
    (define bad (filter (lambda (r) (not (andmap (lambda (o) (equal? o (cadr r))) (cddr r)))) rows))
    (printf "  IR differential, ~a: ~a results x ~a arms, ~a differ\n" name (length rows) (length arms) (length bad))
    (for ([b (in-list (take bad (min 10 (length bad))))]) (printf "    ~s\n" b))
    (check-equal? (map car bad) '() name))
  (define (definitions lib resolver)
    (define rl (load-runtime-library lib #:resolver resolver))
    (for/hash ([d (in-list (cql-library-defs lib))] #:when (cql-def? d))
      (define n (format "~a" (cql-def-name d)))
      (values n (cql-outcome (lambda () (rlib-value rl n))))))
  (compare "ELM corpus"
           (append*
            (for/list ([entry (in-list (corpus-libraries elm-corpus))])
              (define-values (pkg name lib resolver) (apply values entry))
              (define by-arm (for/list ([a (in-list arms)]) (with-arm a (lambda () (definitions lib resolver)))))
              (for/list ([(d o) (in-hash (car by-arm))])
                (cons (format "~a/~a: ~a" pkg name d) (for/list ([h (in-list by-arm)]) (hash-ref h d #f)))))))
  (define ecqm-by-arm (for/list ([a (in-list arms)]) (with-arm a (lambda () (measure-corpus-definitions ecqm)))))
  (define ecqm-rows
    (for*/list ([t (in-list (car ecqm-by-arm))] [(d o) (in-hash (cdr t))])
      (cons (format "~a: ~a" (car t) d)
            (for/list ([by (in-list ecqm-by-arm)]) (let ([c (assoc (car t) by)]) (and c (hash-ref (cdr c) d #f)))))))
  (check-true (>= (length ecqm-rows) 2051))
  (compare "eCQM corpus" ecqm-rows))
