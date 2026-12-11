#lang racket/base

;;; ir/run.rkt — CQL through the Core IR: the route interp.rkt's tier takes for a node that holds a
;;; query over data, or that has been walked for its budget of work (`current-elm-evaluator`
;;; 'tiered, the default), and for every node under 'ir (CQL_ELM_EVALUATOR=ir|compiled|tree).
;;;
;;; A Runner is (ELM Ctx -> Value), what interp.rkt's runtime libraries run a definition, a parameter's
;;; default, a term or a function body by. The IR's runner, for a node: its lowering (ir/lower), the
;;; passes asked for (ir/passes), the program verified (fhir/ir/check with CQL's dialect and the back
;;; end — a program that does not verify is a fault of the lowering or a pass, raised, never run),
;;; then compiled by the back end asked for — `cql-closure` (ir/closure, staged; the default) or
;;; `cql-tree` (ir/tree, the reference). What a node compiles to is kept with the node (an ephemeron
;;; table per runner; a term reference interp.rkt makes afresh for each library is kept by its text).
;;; CQL_IR_BACKEND=tree|closure and CQL_IR_PASSES=all|none|<names> (fhir/ir/passes' selection) set the
;;; two parameters for a process.
;;; Both back ends are registered with fhir/ir/backend (`cql-tree`, `cql-closure`): a Program they take
;;; is an expr-program of no params, an Input interp.rkt's environment, the one result pushed to the sink.

(require racket/match
         fhir/ir/ast (only-in fhir/ir/check verify) fhir/ir/backend
         (only-in (submod fhir/ir/passes unchecked) run-passes select-passes)
         (submod "../interp.rkt" ir)
         "../elm/ast.rkt"
         "catalogue.rkt" "lower.rkt" "tree.rkt" "closure.rkt" "passes.rkt")

(provide current-ir-backend current-ir-passes runner-for lowered-program elm-runner/ir elm-compiler/ir)

;; current-ir-backend : (parameter 'closure | 'tree)
(define current-ir-backend (make-parameter (if (equal? (getenv "CQL_IR_BACKEND") "tree") 'tree 'closure)))
;; current-ir-passes : (parameter String|#f)   a selection of ir/passes' `cql-passes` (#f: all)
(define current-ir-passes (make-parameter (getenv "CQL_IR_PASSES")))

;; verify-cql : Program Symbol -> (listof Problem)
(define (verify-cql p backend) (verify p #:dialect cql-dialect #:backend backend))

;; lowered-program : ELM (listof Pass) Symbol -> Program   the node's program after the passes, verified
(define (lowered-program node passes backend)
  (define p (expr-program '() 'Any (lower-elm node)))
  (define problems (verify-cql p backend))
  (unless (null? problems)
    (error 'cql-ir "the lowering of ~s does not verify: ~s" node problems))
  (run-passes passes p #:verify (lambda (q) (verify-cql q backend))))

;; RUNNERS : (hash (list Backend Selection) -> (cons Runner (ELM -> (Ctx -> Value))))
(define RUNNERS (make-hash))

;; runner-for : 'closure|'tree String|#f -> Runner
(define (runner-for backend selection) (car (made backend selection)))
(define (made backend selection)
  (hash-ref! RUNNERS (list backend selection) (lambda () (make-runner backend selection))))

;; make-runner : 'closure|'tree String|#f -> (cons Runner (ELM -> (Ctx -> Value)))   the runner, and
;; a node's compiled form by it
(define (make-runner backend selection)
  (define passes (select-passes cql-passes (or selection "all")))
  (define name (if (eq? backend 'tree) 'cql-tree 'cql-closure))
  (define nodes (make-ephemeron-hasheq))   ; ELM node -> (Ctx -> Value)
  (define terms (make-hash))               ; (kind name library) -> (Ctx -> Value)
  (define (compiled node)
    (define (make)
      (match-define (expr-program _ _ x) (lowered-program node passes name))
      (if (eq? backend 'tree)
          (lambda (ctx) (tree-eval x (tenv #hasheq() ctx #f run)))
          (closure-compile x run)))
    (match node
      [(elm-term-ref kind n lib) (hash-ref! terms (list kind n lib) make)]
      [_ (or (hash-ref nodes node #f)
             (let ([c (make)]) (hash-set! nodes node c) c))]))
  (define (run node ctx) ((compiled node) ctx))
  (cons run compiled))

;; made-for : -> (cons Runner (ELM -> (Ctx -> Value)))   what the two parameters name
(define last-made (vector #f #f #f))   ; the last (backend selection made) asked for
(define (made-for)
  (define b (current-ir-backend)) (define p (current-ir-passes))
  (define v last-made)
  (if (and (eq? (vector-ref v 0) b) (equal? (vector-ref v 1) p))
      (vector-ref v 2)
      (let ([r (made b p)]) (set! last-made (vector b p r)) r)))
;; elm-runner/ir : -> Runner   the runner the two parameters name
(define (elm-runner/ir) (car (made-for)))
;; elm-compiler/ir : -> (ELM -> (Ctx -> Value))   a node's compiled form by that runner, for a caller
;; that keeps it with the node (interp.rkt's tier)
(define (elm-compiler/ir) (cdr (made-for)))

;; the back ends, for fhir/ir/backend (and its harness): a program of no params over an environment
(define ((supports? name) p)
  (and (expr-program? p) (null? (verify-cql p name))))
(define ((program-compiler backend) p)
  (match-define (expr-program _ _ x) p)
  (define run (runner-for backend (current-ir-passes)))
  (define go (if (eq? backend 'tree)
                 (lambda (ctx) (tree-eval x (tenv #hasheq() ctx #f run)))
                 (closure-compile x run)))
  (make-compiled (lambda (ctx sink) (sink (go ctx))) #:direct go))
(register-backend! (backend 'cql-tree (supports? 'cql-tree) (program-compiler 'tree)))
(register-backend! (backend 'cql-closure (supports? 'cql-closure) (program-compiler 'closure)))

(module+ test
  (require rackunit
           (only-in "../interp.rkt" eval-elm eval-elm/compiled make-ienv)
           (only-in "../parser/parse.rkt" parse-cql-expr) (only-in "../compile.rkt" compile-expr)
           (only-in "../error.rkt" cql-error? cql-error-string)
           (only-in fhir/result/result ok-value))
  (define (elm s) (ok-value (compile-expr (ok-value (parse-cql-expr s)))))
  (define (outcome th) (with-handlers ([cql-error? (lambda (e) (list 'cql-error (cql-error-string e)))]
                                       [exn:fail? (lambda (e) (list 'error (exn-message e)))])
                         (list 'value (th))))
  (for ([s (in-list '("1 + 2" "3.0 + 0.14" "'a' & null" "true and null" "false and (1 / 0 = 1)" "null or true"
                      "if 1 < 2 then 'yes' else 'no'" "case 2 when 1 then 'a' when 2 then 'b' else 'c' end"
                      "{1, 2} union {2, 3}" "5 in Interval[1, 10]" "Tuple { a: 1, b: 'x' }.b"
                      "(from ({1, 2, 3}) X where X > 1 return X * 10)" "({3, 1, 2}) v sort desc"
                      "@2012-01-01T10:00 + 1 day" "Interval[@2012-01-01, @2012-12-31] overlaps Interval[@2012-06-01, @2013-01-01]"
                      "from ({1,2}) A, ({3,4}) B return A + B" "({1,2,3}) X let Y: X * 2 where Y > 2 return Y"
                      "({1,2,3}) X with ({2,3}) Y such that X = Y" "({1,2,3}) X without ({2}) Y such that X = Y return X"
                      "({1,2,3}) X aggregate R starting 0: R + X" "({1,1,2}) X aggregate distinct R starting 0: R + X"
                      "({3,1,2}) X return Tuple { a: X } sort by a desc" "SingletonFrom({1, 2})" "Date(2012, 13, 1)"
                      "(5) X where X > 1" "(null as Integer) X return X"))])
    (define n (elm s)) (define env (make-ienv))
    (define want (outcome (lambda () (eval-elm/compiled n env))))
    (for* ([b (in-list '(tree closure))] [p (in-list '("none" "all"))])
      (check-equal? (outcome (lambda () ((runner-for b p) n env))) want (format "~a ~a ~a" s b p)))))
