#lang racket/base

;;; ir/catalogue.rkt — CQL's operations in the Core IR's catalogue (fhir/ir/catalogue), and their
;;; implementations: the reference ones, which BOTH of CQL's IR back ends call (ir/tree, ir/closure).
;;;
;;; Nothing here is a new semantics. Every implementation is the procedure interp.rkt's two
;;; evaluators call for the same ELM node (interp.rkt's `ir` submodule, interp/*, value.rkt), so an
;;; operation means one thing whichever evaluator reaches it. The catalogue holds:
;;;   - one entry per operator of interp.rkt's registry (`OPS`): `cql.<Name>` (cql.Add, cql.Union …),
;;;     eager, its operands' values in order, then the registered implementation;
;;;   - And, Or and Implies, LAZY (`cql.And` …): the second operand is evaluated when the first does
;;;     not decide;
;;;   - the operations a lowering writes for ELM's other nodes (below, `own-ops`), each named for what
;;;     it is (cql.literal, cql.interval, cql.retrieve, cql.def …), static parts (a type specifier, a
;;;     precision, a name) as literal operands;
;;;   - the operations a query's lowering writes (cql.items, cql.wrap, cql.row …), and the three that
;;;     keep a value at its first use (cql.cells, cql.once, cql.per: ir/passes.rkt writes them).
;;; A static operand that is no Literal of ir/ast (an ELM type specifier, a precision symbol, #f) is
;;; written as a Symbol, its printed form (`static`), and read back once (`static-value`): what a
;;; Symbol literal is to CQL's dialect.
;;; An Implementation is (Ctx Value … -> Value), Ctx the evaluation's environment (interp.rkt's
;;; ienv: the library, its runtime, the evaluation's Now, its operands); a LAZY one is
;;; (Ctx (-> Value) … -> Value), each operand a thunk. Four operations are each back end's own,
;;; because what they read is a back end's state: cql.focus (the item a sort key or an aggregate's
;;; body is evaluated at), cql.call (a library function, run by the back end's own runner), and the
;;; memo forms cql.cells / cql.once / cql.per (tables scoped to an evaluation).
;;; THE TRUTH RULE (fhir/ir/ast): CQL's truth operation is cql.is-true, "is the value true" (false
;;; and null are not). An if's test and a filter's or `any` loop's body are calls of it.

(require racket/match racket/list
         fhir/ir/ast fhir/ir/catalogue
         (only-in fhir/ir/check dialect)
         (submod "../interp.rkt" ir)
         (only-in "../interp.rkt" eval-elm/compiled)
         "../value.rkt"
         (only-in "../interp/base.rkt" fail ->int-val num->real)
         (only-in "../interp/temporal.rkt" build-date build-time build-datetime component-from between-op)
         (only-in "../interp/interval.rkt" make-interval-value timing-op-eval)
         (only-in "../interp/compare.rkt" dedup cql-eq?)
         (only-in fhirpath/decimal parse-decimal integer->decimal)
         (only-in fhirpath/quantity make-quantity))

(provide cql-dialect static static-value literal-value implementation own-ops lazy-ops
         backend-own-ops operator-op operator-impl op-name-of call-function cells-key-list)

;; ---- static operands ----------------------------------------------------------------------------
;; static : Any -> Expr   a static part of an ELM node (a symbol, #f with meaning, a type specifier
;; that may be a string or a prefab struct, a list of names, a retrieve node) as the Symbol of its
;; printed form, read back by `static-value` (ELM nodes are prefab: they print and read as themselves)
(define (static v) (ir-lit (string->symbol (format "~s" v)) 'Any #f))
;; static-values : (hasheq Symbol -> Any)   each Symbol read once, the same object every time (a
;; retrieve's data type string is a cache key by identity)
(define static-values (make-weak-hasheq))
;; static-value : Symbol -> Any
(define (static-value s)
  (hash-ref! static-values s (lambda () (read (open-input-string (symbol->string s))))))
;; literal-value : Literal -> Any   what a literal of CQL's dialect is: a Symbol its static value,
;; anything else itself
(define (literal-value v) (if (symbol? v) (static-value v) v))

;; ---- the dialect --------------------------------------------------------------------------------
;; cql-dialect : the truth operation, and the operands that are literals
(define cql-dialect
  (dialect 'cql 'cql.is-true
           '((cql.literal (0 . string) (1 . string)) (cql.def (0 . string)) (cql.def-in (0 . string) (1 . string))
             (cql.fail (0 . string)) (cql.property (1 . string)) (cql.free-alias (0 . string))
             (cql.free-operand (0 . string)) (cql.sort-row-property (0 . string))
             (cql.timing (0 . symbol) (1 . symbol)) (cql.between (0 . symbol) (1 . symbol))
             (cql.component (0 . symbol)) (cql.retrieve (0 . symbol)) (cql.is (0 . symbol)) (cql.as (0 . symbol))
             (cql.to (0 . string)) (cql.cells (0 . symbol)) (cql.once (0 . symbol)) (cql.per (0 . symbol)))))

;; ---- implementations ----------------------------------------------------------------------------
;; IMPLS : (hasheq OpId -> Implementation)
(define IMPLS (make-hasheq))
;; implementation : OpId -> Implementation | #f
(define (implementation op) (hash-ref IMPLS op #f))
(define (impl! op proc) (hash-set! IMPLS op proc))

;; operator-op : String -> OpId   the catalogue entry of a registry operator
(define (operator-op name) (string->symbol (string-append "cql." name)))
;; op-name-of : OpId -> String|#f   the registry operator an entry is, if it is one
(define (op-name-of id)
  (define s (symbol->string id))
  (and (> (string-length s) 4) (char-upper-case? (string-ref s 4)) (substring s 4)))

;; the registry's operators, eager: the values in order, then the registered implementation (which
;; takes the value list and the environment, as interp.rkt's compiled evaluator calls it)
(define OPERATORS (make-hasheq))   ; OpId -> the registry's implementation ((listof Value) Ctx -> Value)
(for ([(name o) (in-hash OPS)] #:unless (op-lazy? o))
  (define f (op-impl o))
  (hash-set! OPERATORS (operator-op name) f)
  (impl! (operator-op name) (lambda (ctx . vals) (f vals ctx))))
;; operator-impl : OpId -> ((listof Value) Ctx -> Value) | #f   a registry operator's own implementation
;; (a staged back end calls it with the value list it builds, as interp.rkt's compiled evaluator does)
(define (operator-impl op) (hash-ref OPERATORS op #f))
;; And, Or and Implies: the logic interp.rkt's evaluators share, the second operand a thunk
(for ([name (in-list '("And" "Or" "Implies"))])
  (define logic (lazy-logic name))
  (impl! (operator-op name) (lambda (ctx a b) (logic (a) b))))

;; int-part / num-part : a temporal constructor's component, read as interp.rkt's `ci` and `cnum` read it
(define (int-part v) (if (cql-null? v) #f (->int-val v)))
(define (num-part v) (if (cql-null? v) #f (num->real v)))
;; unbound-reader : String String -> (Ctx -> Value)   a name the IR binds nowhere, read from the
;; evaluation's operands (a function's operand, or an alias of an enclosing evaluation)
(define ((free-reader what) ctx name)
  (define v (hash-ref (ienv-operands ctx) name unbound))
  (if (eq? v unbound) (fail (format "unbound ~a ~a" what name)) v))

;; own-ops : (listof (list OpId Min Max Effects Implementation|#f))   the operations a lowering writes
(define own-ops
  (list
   ;; ELM's nodes
   (list 'cql.literal 2 2 '(pure may-raise) (lambda (ctx vt v) (eval-literal vt v)))
   (list 'cql.null 0 0 '(pure) (lambda (ctx) cql-null))
   (list 'cql.quantity 2 2 '(pure) (lambda (ctx v unit) (make-quantity (or (parse-decimal v) (integer->decimal 0)) (or unit "1"))))
   (list 'cql.ratio 2 2 '(pure) (lambda (ctx a b) (cql-ratio a b)))
   (list 'cql.int-part 1 1 '(pure may-raise) (lambda (ctx v) (int-part v)))
   (list 'cql.num-part 1 1 '(pure may-raise) (lambda (ctx v) (num-part v)))
   (list 'cql.date 3 3 '(pure may-raise) (lambda (ctx y mo d) (build-date y mo d)))
   (list 'cql.time 4 4 '(pure may-raise) (lambda (ctx h mi s ms) (build-time h mi s ms)))
   (list 'cql.datetime 9 9 '(clock may-raise)
         (lambda (ctx hour? y mo d h mi s ms tz)
           (build-datetime y mo d h mi s ms (or tz (let ([o (current-evaluation-offset)]) (and o hour? (/ o 60)))))))
   (list 'cql.component 2 2 '(pure may-raise) (lambda (ctx prec v) (component-from prec v)))
   (list 'cql.between 4 4 '(pure may-raise) (lambda (ctx kind prec a b) (between-op kind prec a b)))
   (list 'cql.timing 4 4 '(pure may-raise) (lambda (ctx op prec a b) (timing-op-eval op prec a b)))
   (list 'cql.instance 2 +inf.0 '(pure may-raise) (lambda (ctx class names . vals) (build-instance class (map cons names vals))))
   (list 'cql.interval 4 4 '(pure may-raise) (lambda (ctx l h lc hc) (make-interval-value l h lc hc)))
   (list 'cql.flag 1 1 '(pure) (lambda (ctx v) (and (boolean? v) v)))
   (list 'cql.list 0 +inf.0 '(pure) (lambda (ctx . vs) vs))
   (list 'cql.tuple 1 +inf.0 '(pure) (lambda (ctx names . vs) (cql-tuple (for/hash ([n (in-list names)] [v (in-list vs)]) (values n v)))))
   (list 'cql.is-true 1 1 '(pure) (lambda (ctx v) (eq? v #t)))
   (list 'cql.case-match 2 2 '(pure may-raise) (lambda (ctx a b) (and (cql-eq? a b) #t)))
   (list 'cql.property 2 2 '(pure may-raise) (lambda (ctx v path) (eval-property v path)))
   (list 'cql.free-alias 1 1 '(data may-raise) (free-reader "alias"))
   (list 'cql.free-operand 1 1 '(data may-raise) (free-reader "operand"))
   (list 'cql.sort-row 0 0 '(data) (lambda (ctx) (current-sort-row)))
   (list 'cql.sort-row-property 1 1 '(data may-raise) (lambda (ctx name) (eval-property (current-sort-row) name)))
   (list 'cql.def 1 1 '(data may-raise)
         (lambda (ctx name) (force-value ((table-reader name (lambda () (format "unknown reference ~a" name))) (ienv-defs ctx)))))
   (list 'cql.def-in 2 2 '(data may-raise) (lambda (ctx lib name) (rlib-value (target-lib ctx lib) name)))
   (list 'cql.param 2 2 '(data may-raise)
         (lambda (ctx name lib)
           (define rl (target-lib ctx lib))
           (if rl
               (force-value ((table-reader name (lambda () (format "unknown parameter ~a" name))) (rlib-params rl)))
               (fail (format "parameter ~a has no value" name)))))
   (list 'cql.term 3 3 '(data may-raise)
         (lambda (ctx kind name lib)
           (define rl (target-lib ctx lib))
           (if rl
               (force-value ((table-reader name (lambda () (format "unknown ~a ~a" kind name))) (rlib-terms rl)))
               (fail (format "~a ~a needs a library" kind name)))))
   (list 'cql.code 3 3 '(pure may-raise) (lambda (ctx code display cs) (cql-code code (obj-field cs 'id) (obj-field cs 'version) display)))
   (list 'cql.concept 1 +inf.0 '(pure) (lambda (ctx display . codes) (cql-concept codes display)))
   (list 'cql.in-valueset 3 3 '(terminology may-raise) (lambda (ctx kind c v) (in-valueset-apply kind c v ctx)))
   (list 'cql.precision-op 2 +inf.0 '(clock may-raise) (lambda (ctx op prec . vals) (precision-apply op prec vals ctx)))
   (list 'cql.is 2 2 '(pure may-raise) (lambda (ctx type v) (eval-is v type)))
   (list 'cql.as 3 3 '(pure may-raise) (lambda (ctx type strict v) (as-value v type strict)))
   (list 'cql.to 2 2 '(pure may-raise) (lambda (ctx to-type v) (convert-to v to-type)))
   (list 'cql.fail 1 1 '(may-raise) (lambda (ctx msg) (fail msg)))
   (list 'cql.elm-node 1 1 '(data may-raise) (lambda (ctx node) (eval-elm/compiled node ctx)))
   ;; queries
   (list 'cql.is-null 1 1 '(pure) (lambda (ctx v) (cql-null? v)))
   (list 'cql.any-null 1 +inf.0 '(pure) (lambda (ctx . vs) (ormap cql-null? vs)))
   (list 'cql.items 1 1 '(pure) (lambda (ctx s) (if (list? s) s (list s))))
   (list 'cql.rel-items 1 1 '(pure) (lambda (ctx s) (cond [(cql-null? s) '()] [(list? s) s] [else (list s)])))
   (list 'cql.wrap 1 1 '(pure) (lambda (ctx v) (list v)))
   (list 'cql.nothing 0 0 '(pure) (lambda (ctx) '()))
   (list 'cql.query-shape 3 3 '(pure)          ; a one-source query's result: its source a list, else one value
         (lambda (ctx s distinct? r)
           (define r1 (if distinct? (dedup r) r))
           (cond [(list? s) r1] [(pair? r1) (car r1)] [else cql-null])))
   (list 'cql.query-result 3 3 '(pure)         ; a query's result: a scalar one-source query answers one value
         (lambda (ctx single? s r) (if (and single? (not (list? s))) (if (pair? r) (car r) cql-null) r)))
   (list 'cql.dedup 1 1 '(pure) (lambda (ctx r) (dedup r)))
   (list 'cql.row 0 +inf.0 '(pure) (lambda (ctx . vs) (list->vector vs)))
   (list 'cql.row-ref 2 2 '(pure) (lambda (ctx r i) (vector-ref r i)))
   (list 'cql.agg-rows 3 3 '(pure)             ; an aggregate's rows; distinct by the aliases' values as rendered
         (lambda (ctx rows distinct? positions)
           (if distinct?
               (let ([seen (make-hash)])
                 (for/list ([r (in-list rows)]
                            #:unless (let ([k (for/list ([i (in-list positions)]) (render (vector-ref r i)))])
                                       (begin0 (hash-ref seen k #f) (hash-set! seen k #t))))
                   r))
               rows)))))

;; lazy-ops : the operations a back end hands thunks (each operand evaluated when it asks)
(define lazy-ops '(cql.And cql.Or cql.Implies cql.retrieve cql.cells cql.once cql.per))
;; backend-own-ops : what each back end implements itself (they read its state)
(define backend-own-ops '(cql.focus cql.call cql.cells cql.once cql.per))

(for ([o (in-list own-ops)]) (when (list-ref o 4) (impl! (car o) (list-ref o 4))))
;; retrieve : a node and, when it has codes, a thunk for them — evaluated by `retrieve` after it has
;; found the data source and the class's records, as interp.rkt's evaluators do
(impl! 'cql.retrieve (lambda (ctx node [codes #f]) (retrieve (node) codes ctx)))

;; call-function : Ctx String String|#f Signature (listof Value) Runner Site -> Value   a library
;; function, as interp.rkt's compiled evaluator calls one (the overload a call site last chose kept
;; at the site), its body run by the back end's runner
(define (call-function ctx name lib sig args run site)
  (if (ienv-lib ctx)
      (call-library-function (target-lib ctx lib) name args sig ctx run site)
      (eval-function name args ctx run)))

;; A cells node binds each of its keys, lexically (as a let binds a name), to a MemoTable made for
;; that evaluation of it: a mutable hasheq, 'once -> the value kept, or an item -> the value kept for
;; it. A key is unique in a process (ir/passes), so it is no name a program binds.
;; cells-key-list : Any -> (listof Symbol)   the keys a cells node makes tables for
(define (cells-key-list v) (if (list? v) v (list v)))

;; ---- the catalogue entries ----------------------------------------------------------------------
(define (entry! id mn mx lazy? fx)
  (register-op-entry!
   (make-op-entry id #:min mn #:max mx #:lazy? lazy? #:effects fx #:owner 'cql
                  #:spec "https://cql.hl7.org/09-b-cqlreference.html"
                  #:traits (if (memq 'may-raise fx) (traits 'none 'unstated '("the operation's own error") #f #f) no-traits))))
(for ([name (in-hash-keys OPS)])
  (define lazy? (and (member name '("And" "Or" "Implies")) #t))
  (entry! (operator-op name) (if lazy? 2 0) (if lazy? 2 +inf.0) lazy?
          (if (member name '("Now" "Today" "TimeOfDay")) '(clock) '(pure may-raise))))
(for ([o (in-list own-ops)]) (entry! (car o) (cadr o) (caddr o) #f (cadddr o)))
(entry! 'cql.retrieve 1 2 #t '(data may-raise))
(entry! 'cql.focus 0 0 #f '(data))
(entry! 'cql.call 3 +inf.0 #f '(data may-raise))
(entry! 'cql.cells 2 2 #t '(pure))
(entry! 'cql.once 2 2 #t '(pure))
(entry! 'cql.per 3 3 #t '(pure))
;; the back ends answer `supports?` from the implementations registered for them
(for ([b (in-list '(cql-tree cql-closure))])
  (for ([(op p) (in-hash IMPLS)]) (register-implementation! b op p))
  (for ([op (in-list backend-own-ops)]) (register-implementation! b op (lambda _ (error op "a back end's own")))))

(module+ test
  (require rackunit)
  ;; a static round-trips, and is read once
  (define s (ir-lit-value (static '#s(elm-named-type "{urn:hl7-org:elm-types:r1}Integer"))))
  (check-equal? (static-value s) '#s(elm-named-type "{urn:hl7-org:elm-types:r1}Integer"))
  (check-eq? (static-value s) (static-value s))
  (check-equal? (literal-value (ir-lit-value (static #f))) #f)
  (check-equal? (literal-value (ir-lit-value (static 'during))) 'during)
  (check-equal? (literal-value "x") "x")
  ;; every registry operator has an entry and an implementation
  (for ([name (in-hash-keys OPS)])
    (check-true (and (op-entry-named (operator-op name)) #t) name)
    (check-true (and (implementation (operator-op name)) #t) name))
  (check-equal? (op-name-of 'cql.Add) "Add")
  (check-false (op-name-of 'cql.literal))
  ;; the operations mean what the evaluators mean
  (check-equal? ((implementation 'cql.Add) #f 1 2) 3)
  (check-equal? ((implementation 'cql.And) #f (lambda () #f) (lambda () (error "not reached"))) #f)
  (check-true (cql-null? ((implementation 'cql.And) #f (lambda () cql-null) (lambda () #t))))
  (check-equal? ((implementation 'cql.query-shape) #f 5 #f '(6)) 6)
  (check-true (cql-null? ((implementation 'cql.query-shape) #f 5 #f '())))
  (check-equal? ((implementation 'cql.query-shape) #f '(1 1) #t '(1 1)) '(1))
  (check-equal? (map (lambda (r) (vector-ref r 0)) ((implementation 'cql.agg-rows) #f (list (vector 1) (vector 1) (vector 2)) #t '(0))) '(1 2))
  (check-exn (lambda (e) #t) (lambda () ((implementation 'cql.free-alias) (ienv (hash) (hash) (hash) #f #f #f) "X"))))
