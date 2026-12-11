#lang racket/base

;;; ir/closure.rkt — `cql-closure`, CQL's Core IR compiled to closures: ir/tree's recursion staged.
;;;
;;; Each clause does, before it returns its closure, everything that depends only on the program: the
;;; operation's implementation and the shape of its call, a literal's value, a static operand read
;;; back, a variable's frame and slot, a property path's accessor (with its inline cache, as
;;; interp.rkt's compiled evaluator keeps one at a Property node), a definition's or parameter's
;;; table reader, a function call's site (the overload it last chose). The closure does only what
;;; depends on the data. The two rules interp.rkt's closure compiler keeps, kept here: compiling never
;;; raises (a literal that does not read raises when its closure runs, each time), and nothing that
;;; reads the clock, the evaluation offset, the data or the parameters is computed ahead.
;;; A Compiled is (Frames Ctx Focus -> Value). Frames is the runtime image of the IR's lexical
;;; frames (fhir/ir/check's numbering: a let's names one frame, filled in order; an each's item; an
;;; aggregate's accumulator): a list of vectors, the innermost first.

(require racket/match racket/list
         fhir/ir/ast
         (only-in fhir/ir/check address-of)
         (submod "../interp.rkt" ir)
         (only-in "../value.rkt" cql-null?)
         "catalogue.rkt"
         (only-in "tree.rkt" keys-less? memo))

(provide closure-compile)

;; closure-compile : Expr Runner -> (Ctx -> Value)   the expression of no bound name, compiled; its
;; function calls run by `run`
(define (closure-compile x run)
  (define c (compile x '() run))
  (lambda (ctx) (c '() ctx #f)))

;; operation : OpId -> Implementation
(define (operation op)
  (or (implementation op) (lambda _ (error 'cql-closure "no implementation of ~a" op))))

;; literal? : Expr -> Boolean   an ir-lit; lit : Expr -> Value its value
(define (lit-of x) (literal-value (ir-lit-value x)))

;; compile : Expr (listof Frame) Runner -> Compiled
(define (compile x frames run)
  (define (C y) (compile y frames run))
  (match x
    [(ir-lit v _ _) (let ([value (literal-value v)]) (lambda (fr ctx focus) value))]
    [(ir-var name _ _) (compile-var (address-of name frames))]
    [(ir-let bindings body _)
     (define names (map car bindings))
     (define n (length names))
     (define cs (for/list ([b (in-list bindings)] [i (in-naturals)]) (compile (cadr b) (cons (take names i) frames) run)))
     (define cb (compile body (cons names frames) run))
     (lambda (fr ctx focus)
       (define v (make-vector n #f))
       (define fr* (cons v fr))
       (for ([c (in-list cs)] [i (in-naturals)]) (vector-set! v i (c fr* ctx focus)))
       (cb fr* ctx focus))]
    [(ir-call 'cql.focus '() _) (lambda (fr ctx focus) focus)]
    [(ir-call (or 'cql.literal 'cql.quantity 'cql.null) operands _)
     #:when (andmap ir-lit? operands)
     (constant (lambda () (apply (operation (ir-call-op x)) #f (map lit-of operands))))]
    [(ir-call 'cql.property (list source (? ir-lit? path)) _)
     (define acc (property-accessor (lit-of path)))
     (define cs (C source))
     (lambda (fr ctx focus) (acc (cs fr ctx focus)))]
    [(ir-call 'cql.def (list (? ir-lit? name)) _)
     (define n (lit-of name))
     (define read (table-reader n (lambda () (format "unknown reference ~a" n))))
     (lambda (fr ctx focus) (force-value (read (ienv-defs ctx))))]
    [(ir-call 'cql.def-in (list (? ir-lit? lib) (? ir-lit? name)) _)
     (define n (lit-of name))
     (define target (target-reader (lit-of lib)))
     (define read (table-reader n (lambda () (format "unknown definition ~a" n))))
     (lambda (fr ctx focus)
       (define rl (target ctx))
       (in-library rl (lambda () (force-value (read (rlib-defs rl))))))]
    [(ir-call 'cql.param (list (? ir-lit? name) (? ir-lit? lib)) _)
     (define n (lit-of name)) (define target (target-reader (lit-of lib)))
     (define read (table-reader n (lambda () (format "unknown parameter ~a" n))))
     (lambda (fr ctx focus)
       (define rl (target ctx))
       (if rl (force-value (read (rlib-params rl))) ((operation 'cql.fail) ctx (format "parameter ~a has no value" n))))]
    [(ir-call 'cql.term (list (? ir-lit? kind) (? ir-lit? name) (? ir-lit? lib)) _)
     (define k (lit-of kind)) (define n (lit-of name)) (define target (target-reader (lit-of lib)))
     (define read (table-reader n (lambda () (format "unknown ~a ~a" k n))))
     (lambda (fr ctx focus)
       (define rl (target ctx))
       (if rl (force-value (read (rlib-terms rl))) ((operation 'cql.fail) ctx (format "~a ~a needs a library" k n))))]
    [(ir-call 'cql.call (list* (? ir-lit? name) (? ir-lit? lib) (? ir-lit? sig) args) _)
     (define n (lit-of name)) (define l (lit-of lib)) (define s (lit-of sig))
     (define cs (compile-all args frames run))
     (define site (and (not (experiment-off? "CALL_SITE_CACHE")) (box #f)))
     (define target (target-reader l))
     (lambda (fr ctx focus)
       (define args (cs fr ctx focus))
       (if (ienv-lib ctx)
           (call-library-function (target ctx) n args s ctx run site)
           (call-function ctx n l s args run site)))]
    [(ir-call op operands _)
     (define f (operator-impl op))
     (if f (compile-operator f (map C operands)) (compile-call (operation op) (map C operands)))]
    ;; a cells node is a frame of its keys, each table made when it is first written
    [(ir-lazy-call 'cql.cells (list keys body) _)
     (define ks (cells-key-list (lit-of keys)))
     (define n (length ks))
     (define cb (compile body (cons ks frames) run))
     (lambda (fr ctx focus) (cb (cons (make-vector n #f) fr) ctx focus))]
    [(ir-lazy-call 'cql.once (list key y) _)
     (define at (table-at (address-of (ir-lit-value key) frames))) (define cy (C y))
     (lambda (fr ctx focus) (memo (at fr) 'once (lambda () (cy fr ctx focus))))]
    [(ir-lazy-call 'cql.per (list key item y) _)
     (define at (table-at (address-of (ir-lit-value key) frames))) (define ci (C item)) (define cy (C y))
     (lambda (fr ctx focus) (memo (at fr) (ci fr ctx focus) (lambda () (cy fr ctx focus))))]
    [(ir-lazy-call 'cql.retrieve (list node) _)
     (define r (lit-of node))
     (lambda (fr ctx focus) (retrieve r #f ctx))]
    [(ir-lazy-call 'cql.retrieve (list node codes) _)
     (define r (lit-of node)) (define cc (C codes))
     (lambda (fr ctx focus) (retrieve r (lambda () (cc fr ctx focus)) ctx))]
    [(ir-lazy-call op (list a b) _)
     #:when (memq op '(cql.And cql.Or cql.Implies))
     (define logic (lazy-logic (substring (symbol->string op) 4)))
     (define ca (C a)) (define cb (C b))
     (lambda (fr ctx focus) (logic (ca fr ctx focus) (lambda () (cb fr ctx focus))))]
    [(ir-lazy-call op operands _)
     (define impl (operation op))
     (define cs (map C operands))
     (lambda (fr ctx focus) (apply impl ctx (for/list ([c (in-list cs)]) (lambda () (c fr ctx focus)))))]
    [(ir-call (or 'cql.free-alias 'cql.free-operand) (list (? ir-lit? name)) _)
     (define n (lit-of name))
     (define what (if (eq? (ir-call-op x) 'cql.free-alias) "alias" "operand"))
     (lambda (fr ctx focus)
       (let ([v (hash-ref (ienv-operands ctx) n unbound)])
         (if (eq? v unbound) ((operation 'cql.fail) ctx (format "unbound ~a ~a" what n)) v)))]
    [(ir-if c t e _)
     (define cc (compile-test c frames run)) (define ct (C t)) (define ce (C e))
     (lambda (fr ctx focus) (if (cc fr ctx focus) (ct fr ctx focus) (ce fr ctx focus)))]
    [(ir-each kind source name body _)
     (define cs (C source))
     (define cb (compile body (cons (list name) frames) run))
     (case kind
       [(map) (compile-map cs body (cons (list name) frames) run cb)]
       [(filter) (let ([cb (compile-test body (cons (list name) frames) run)])
                   (lambda (fr ctx focus)
                     (for/list ([item (in-list (cs fr ctx focus))] #:when (cb (cons (vector item) fr) ctx focus)) item)))]
       [(any) (let ([cb (compile-test body (cons (list name) frames) run)])
                (lambda (fr ctx focus)
                  (for/or ([item (in-list (cs fr ctx focus))]) (cb (cons (vector item) fr) ctx focus))))]
       [else (lambda (fr ctx focus) (error 'cql-closure "no loop ~a in CQL's IR" kind))])]
    [(ir-sort source keys _)
     (define cs (C source))
     (define cks (for/list ([k (in-list keys)]) (cons (C (car k)) (cdr k))))
     (lambda (fr ctx focus)
       (define (key-of k item) (parameterize ([current-sort-row item]) ((car k) fr ctx item)))
       (sort (cs fr ctx focus) (lambda (a b) (keys-less? cks a b key-of))))]
    [(ir-aggregate source acc body init _)
     (define cs (C source))
     (define ci (C init))
     (define cb (compile body (cons (list acc) frames) run))
     (lambda (fr ctx focus)
       (define items (cs fr ctx focus))
       (define start (ci fr ctx focus))
       (for/fold ([total start]) ([item (in-list items)])
         (cb (cons (vector total) fr) ctx item)))]
    [_ (lambda (fr ctx focus) (error 'cql-closure "cannot run ~s" x))]))

;; compile-map : Compiled Expr Frames Runner Compiled -> Compiled   a map loop: its body's lists
;; appended in order. A body of one value (`cql.wrap V`), or of one value under a test (`if T then
;; wrap V else nothing`) — what a query's lowering writes — is run without the lists.
(define (compile-map cs body frames run cb)
  (match body
    [(ir-call 'cql.wrap (list v) _)
     (define cv (compile v frames run))
     (lambda (fr ctx focus) (for/list ([item (in-list (cs fr ctx focus))]) (cv (cons (vector item) fr) ctx focus)))]
    [(ir-if t (ir-call 'cql.wrap (list v) _) (ir-call 'cql.nothing '() _) _)
     (define ct (compile-test t frames run)) (define cv (compile v frames run))
     (lambda (fr ctx focus)
       (for*/list ([item (in-list (cs fr ctx focus))]
                   [fr* (in-value (cons (vector item) fr))]
                   #:when (ct fr* ctx focus))
         (cv fr* ctx focus)))]
    [_ (lambda (fr ctx focus)
         (let loop ([items (cs fr ctx focus)])
           (if (null? items) '()
               (let ([r (cb (cons (vector (car items)) fr) ctx focus)])
                 (append r (loop (cdr items)))))))]))

;; compile-test : Expr Frames Runner -> Compiled   a Truth: a call of cql.is-true, its operand's value
;; compared with true in place (the truth rule puts every test in this form)
(define (compile-test x frames run)
  (match x
    [(ir-call 'cql.is-true (list y) _)
     (define cy (compile y frames run))
     (lambda (fr ctx focus) (eq? (cy fr ctx focus) #t))]
    [_ (compile x frames run)]))

;; table-at : Slot -> (Frames -> MemoTable)   the table a cells node bound its key to, made on first use
(define (table-at slot)
  (match slot
    [(cons d i)
     (lambda (fr)
       (define v (list-ref fr d))
       (or (vector-ref v i) (let ([t (make-hasheq)]) (vector-set! v i t) t)))]
    [#f (lambda (fr) #f)]))

;; compile-operator : ((listof Value) Ctx -> Value) (listof Compiled) -> Compiled   a registry
;; operator: its operands' values in order, as one list, as interp.rkt's compiled evaluator calls it
(define (compile-operator f cs)
  (match cs
    ['() (lambda (fr ctx focus) (f '() ctx))]
    [(list a) (lambda (fr ctx focus) (f (list (a fr ctx focus)) ctx))]
    [(list a b) (lambda (fr ctx focus) (let* ([x (a fr ctx focus)] [y (b fr ctx focus)]) (f (list x y) ctx)))]
    [_ (lambda (fr ctx focus) (f (for/list ([c (in-list cs)]) (c fr ctx focus)) ctx))]))

;; compile-var : Slot|#f -> Compiled
(define (compile-var slot)
  (match slot
    [(cons 0 i) (lambda (fr ctx focus) (vector-ref (car fr) i))]
    [(cons 1 i) (lambda (fr ctx focus) (vector-ref (cadr fr) i))]
    [(cons 2 i) (lambda (fr ctx focus) (vector-ref (caddr fr) i))]
    [(cons d i) (lambda (fr ctx focus) (vector-ref (list-ref fr d) i))]
    [#f (lambda (fr ctx focus) (error 'cql-closure "an unbound variable"))]))

;; compile-all : (listof Expr) Frames Runner -> (Frames Ctx Focus -> (listof Value))   left to right
(define (compile-all xs frames run)
  (define cs (for/list ([x (in-list xs)]) (compile x frames run)))
  (lambda (fr ctx focus) (for/list ([c (in-list cs)]) (c fr ctx focus))))

;; compile-call : Implementation (listof Compiled) -> Compiled   the operands in order, then the call
(define (compile-call impl cs)
  (match cs
    ['() (lambda (fr ctx focus) (impl ctx))]
    [(list a) (lambda (fr ctx focus) (impl ctx (a fr ctx focus)))]
    [(list a b) (lambda (fr ctx focus) (let* ([x (a fr ctx focus)] [y (b fr ctx focus)]) (impl ctx x y)))]
    [(list a b c) (lambda (fr ctx focus) (let* ([x (a fr ctx focus)] [y (b fr ctx focus)] [z (c fr ctx focus)]) (impl ctx x y z)))]
    [_ (lambda (fr ctx focus) (apply impl ctx (for/list ([c (in-list cs)]) (c fr ctx focus))))]))

;; constant : (-> Value) -> Compiled   computed now; when computing raises (a CQL error is a raised
;; value, not an exception), computed again when it runs, so it raises then, and only if reached
(define (constant compute)
  (with-handlers ([(lambda (e) (not (exn:break? e))) (lambda (_) (lambda (fr ctx focus) (compute)))])
    (define v (compute))
    (lambda (fr ctx focus) v)))
