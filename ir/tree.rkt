#lang racket/base

;;; ir/tree.rkt — `cql-tree`, the reference back end of CQL's Core IR: the IR walked, one clause per
;;; form, the operations called as ir/catalogue implements them.
;;;
;;; What each form means for CQL (the IR leaves a language to say it, as views and maps do):
;;;   ir-lit        a Literal; a Symbol is a static value (ir/catalogue `literal-value`)
;;;   ir-each       map: the body answers a list, the answers appended in order (the lowering wraps
;;;                 each value: `cql.wrap`, `cql.nothing`); filter: the items whose body is true;
;;;                 any: true at the first item whose body is true (the rest not evaluated), else false
;;;   ir-sort       Racket's stable `sort` with interp.rkt's comparator: the keys in order, each
;;;                 evaluated at an item (the item the focus and interp.rkt's sort row) every time the
;;;                 comparator asks for it, compared by `total-compare`, 'desc reversing it
;;;   ir-aggregate  the source, then the initial value, then the body at each item in order (the item
;;;                 the focus, the accumulator bound)
;;; An Env is (tenv Vars Ctx Focus Run): Vars the IR's bound names (hasheq), Ctx interp.rkt's
;;; environment, Focus the item of the sort or aggregate being evaluated, Run the runner a library
;;; function's body is run by.

(require racket/match racket/list
         fhir/ir/ast
         (submod "../interp.rkt" ir)
         (only-in "../interp/compare.rkt" total-compare)
         "catalogue.rkt")

(provide tree-eval (struct-out tenv) tree-supports?)

(struct tenv (vars ctx focus run))

;; absent : the value of a memo table's entry that has none
(define absent (string->uninterned-symbol "absent"))

;; tree-supports? : Expr -> Boolean   every operation it calls is implemented here
(define (tree-supports? x) #t)

;; tree-eval : Expr Env -> Value
(define (tree-eval x env)
  (define (ev y) (tree-eval y env))
  (match x
    [(ir-lit v _ _) (literal-value v)]
    [(ir-var name _ _) (hash-ref (tenv-vars env) name)]
    [(ir-let bindings body _)
     (define vars (for/fold ([vs (tenv-vars env)]) ([b (in-list bindings)])
                    (hash-set vs (car b) (tree-eval (cadr b) (struct-copy tenv env [vars vs])))))
     (tree-eval body (struct-copy tenv env [vars vars]))]
    [(ir-call 'cql.focus '() _) (tenv-focus env)]
    [(ir-call 'cql.call (list* name lib sig args) _)
     (define vals (map ev args))
     (call-function (tenv-ctx env) (ev name) (ev lib) (ev sig) vals (tenv-run env) #f)]
    [(ir-call op operands _) (apply (implementation op) (tenv-ctx env) (map ev operands))]
    [(ir-lazy-call 'cql.cells (list keys body) _)
     (tree-eval body (struct-copy tenv env [vars (for/fold ([h (tenv-vars env)]) ([k (in-list (cells-key-list (ev keys)))])
                                                   (hash-set h k (make-hasheq)))]))]
    [(ir-lazy-call 'cql.once (list key y) _) (memo (table env key) 'once (lambda () (ev y)))]
    [(ir-lazy-call 'cql.per (list key item y) _) (memo (table env key) (ev item) (lambda () (ev y)))]
    [(ir-lazy-call op operands _)
     (apply (implementation op) (tenv-ctx env) (for/list ([o (in-list operands)]) (lambda () (ev o))))]
    [(ir-if c t e _) (if (ev c) (ev t) (ev e))]
    [(ir-each kind source name body _)
     (define items (ev source))
     (define (at item) (tree-eval body (struct-copy tenv env [vars (hash-set (tenv-vars env) name item)])))
     (case kind
       [(map) (append* (for/list ([item (in-list items)]) (at item)))]
       [(filter) (for/list ([item (in-list items)] #:when (at item)) item)]
       [(any) (for/or ([item (in-list items)]) (at item))]
       [else (error 'cql-tree "no loop ~a in CQL's IR" kind)])]
    [(ir-sort source keys _)
     (define items (ev source))
     (define (key-of k item)
       (parameterize ([current-sort-row item]) (tree-eval (car k) (struct-copy tenv env [focus item]))))
     (sort items (lambda (a b) (keys-less? keys a b key-of)))]
    [(ir-aggregate source acc body init _)
     (define items (ev source))
     (define start (ev init))
     (for/fold ([total start]) ([item (in-list items)])
       (tree-eval body (struct-copy tenv env [vars (hash-set (tenv-vars env) acc total)] [focus item])))]
    [_ (error 'cql-tree "cannot run ~s" x)]))

;; keys-less? : (listof (cons Expr Dir)) Value Value (Key Value -> Value) -> Boolean   interp.rkt's
;; sort comparator: the first key that tells the two apart decides, 'desc reversing it
(define (keys-less? keys a b key-of)
  (let loop ([ks keys])
    (cond [(null? ks) #f]
          [else (define c (total-compare (key-of (car ks) a) (key-of (car ks) b)))
                (define c* (if (eq? (cdr (car ks)) 'desc) (- c) c))
                (cond [(< c* 0) #t] [(> c* 0) #f] [else (loop (cdr ks))])])))

;; table : Env Expr -> MemoTable|#f   the table a key (a literal) is bound to, #f when no cells node
;; around it binds it
(define (table env key) (hash-ref (tenv-vars env) (ir-lit-value key) #f))
;; memo : MemoTable|#f Any (-> Value) -> Value   the value kept under `entry` in the table (made by the
;; cells node around it), computed at its first use; an error stores nothing (it is raised where the
;; program raises it). With no table (no cells around it) it is computed each time.
(define (memo table entry compute)
  (cond [(not table) (compute)]
        [else (define v (hash-ref table entry absent))
              (if (eq? v absent)
                  (let ([v (compute)]) (hash-set! table entry v) v)
                  v)]))

(provide keys-less? memo absent)
