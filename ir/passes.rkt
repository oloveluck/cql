#lang racket/base

;;; ir/passes.rkt — CQL's passes over the Core IR (fhir/ir/passes' discipline: each a function from
;;; a program to a program that answers the same, verified after it runs).
;;;
;;; Both keep a value at its FIRST USE, the rule FHIRPath's hoisting follows (fhirpath/ir/hoist.rkt):
;;; nothing is moved, so nothing is evaluated that was not, nor earlier, nor in another order; the
;;; first evaluation of a kept part happens where it happened before, and the later ones read its
;;; value. Exact for CQL because an evaluation is deterministic: within one, the data, the
;;; terminology, the parameters, Now() and the evaluation offset do not change, and nothing writes
;;; (a definition is computed once a subject; Message() raises or returns its source). An error
;;; stores nothing: the first evaluation raises where the program raises (ir/tree `memo`).
;;;
;;;   decorrelate   for each loop O, and each loop I inside O's body (a query's rows and a with's
;;;                 related rows; an outer row and an `exists` over another list): a part of O's body
;;;                 that reads nothing O binds is kept for the run of O (`cql.once` under a key
;;;                 whose table `cql.cells` makes around O); a part of I's body that reads I's item and
;;;                 nothing else O or I binds is kept for that item (`cql.per`, keyed by the item,
;;;                 table around O — so across O's rows); a part that reads O's names and not I's item
;;;                 is kept for one run of I (`cql.once`, table around I). This is Neumann & Kemper's
;;;                 decorrelation by its general case: the census (EXPERIMENTS.md) found no equality a
;;;                 hash semijoin could key on in 408 with/without of the corpora, and 385 with a part
;;;                 that depends on one side only.
;;;   sort-keys     a sort key that costs something is kept for each item (the comparator asks for it
;;;                 at every comparison: twice per comparison, ~n log n times)
;;; Only what costs something is kept (a call of an operator, a function, a conversion, a loop; not a
;;; variable, a literal, a property read or a definition's look-up), and never what reads the focus or
;;; interp.rkt's sort row (they change between the evaluations a table spans), nor a truth test (the
;;; truth rule keeps it where it is: its operand is kept instead), nor what is kept already.
;;; The keys are unique in a process (a counter), so tables of nested evaluations never meet.

(require racket/match racket/list racket/set
         fhir/ir/ast (submod fhir/ir/passes unchecked))

(provide cql-passes decorrelate-program sort-keys-program free-vars)

;; key! : -> Symbol   a fresh key
(define key-counter 0)
(define (key!) (set! key-counter (add1 key-counter)) (string->symbol (format "k~a" key-counter)))
(define (lit v) (ir-lit v 'Any #f))
(define (keys-lit ks) (ir-lit (string->symbol (format "~s" ks)) 'Any #f))
(define (cells keys x) (if (null? keys) x (ir-lazy-call 'cql.cells (list (keys-lit keys) x) #f)))

;; free-vars : Expr -> (setof Symbol)   the IR variables an expression reads that it does not bind
(define (free-vars x)
  (match x
    [(ir-var n _ _) (seteq n)]
    [(ir-let bindings body _)
     (let loop ([bs bindings] [bound (seteq)] [acc (seteq)])
       (if (null? bs)
           (set-union acc (set-subtract (free-vars body) bound))
           (loop (cdr bs) (set-add bound (car (car bs))) (set-union acc (set-subtract (free-vars (cadr (car bs))) bound)))))]
    [(ir-each _ s n b _) (set-union (free-vars s) (set-remove (free-vars b) n))]
    [(ir-aggregate s acc b i _) (set-union (free-vars s) (set-remove (free-vars b) acc) (if i (free-vars i) (seteq)))]
    [_ (let ([acc (seteq)])
         (map-children x (lambda (c _r) (set! acc (set-union acc (free-vars c))) c))
         acc)]))

;; dynamic-ops : what reads state that changes between the evaluations a kept value spans
(define dynamic-ops '(cql.focus cql.sort-row cql.sort-row-property cql.cells cql.once cql.per))
;; cheap-ops : the calls not worth keeping
(define cheap-ops '(cql.focus cql.sort-row cql.sort-row-property cql.property cql.literal cql.null cql.quantity cql.wrap cql.nothing cql.items cql.rel-items
                    cql.is-null cql.row-ref cql.free-alias cql.free-operand cql.def cql.param cql.term cql.flag))

;; any-node? : (Expr -> Boolean) Expr -> Boolean
(define (any-node? pred x)
  (or (pred x)
      (let ([found #f])
        (map-children x (lambda (c _r) (when (and (not found) (any-node? pred c)) (set! found #t)) c))
        found)))
;; safe? : Expr -> Boolean   reads no dynamic state, holds nothing kept already, is no truth test
(define (safe? x)
  (and (not (and (ir-call? x) (eq? (ir-call-op x) 'cql.is-true)))
       (not (any-node? (lambda (y) (or (and (ir-call? y) (memq (ir-call-op y) dynamic-ops))
                                       (and (ir-lazy-call? y) (memq (ir-lazy-call-op y) dynamic-ops))
                                       (ir-sort? y) (ir-aggregate? y)))
                       x))))
;; costly? : Expr -> Boolean
(define (costly? x)
  (any-node? (lambda (y) (or (and (ir-call? y) (not (memq (ir-call-op y) cheap-ops)))
                             (ir-lazy-call? y) (ir-each? y)))
             x))

;; ---- decorrelate --------------------------------------------------------------------------------
;; decorrelate-program : Program -> Program
(define (decorrelate-program p)
  (match p [(expr-program ps t x) (expr-program ps t (dec x))] [_ p]))

;; dec : Expr -> Expr   every loop's body rewritten, outermost first
(define (dec x)
  (match x
    [(ir-each k s n b l)
     (define okeys (box '()))
     (define b* (outer-body b (seteq n) (seteq) okeys))
     (cells (unbox okeys) (ir-each k (dec s) n (dec-inner b*) l))]
    [(ir-lazy-call (or 'cql.cells 'cql.once 'cql.per) _ _) x]
    [_ (map-children x (lambda (c _r) (dec c)))]))

;; dec-inner : Expr -> Expr   dec of the loops inside a body already rewritten for its own loop
(define (dec-inner x)
  (match x
    [(ir-each _ _ _ _ _) (dec x)]
    [(ir-lazy-call (or 'cql.once 'cql.per) _ _) x]
    [_ (map-children x (lambda (c _r) (dec-inner c)))]))

;; outer-body : Expr (setof Symbol) (setof Symbol) (box (listof Key)) -> Expr   O's body: `outer` the
;; names O binds above here (its item, its lets), `local` none yet; a part invariant in O is kept for
;; O's run; an inner loop's body is rewritten by `inner-body`
(define (outer-body x outer local okeys)
  (define (go y) (outer-body y outer local okeys))
  (cond
    [(and (safe? x) (costly? x) (set-empty? (set-intersect (free-vars x) outer)))
     (define k (key!)) (set-box! okeys (cons k (unbox okeys)))
     (ir-lazy-call 'cql.once (list (lit k) x) #f)]
    [else
     (match x
       [(ir-let bindings body l)
        ;; a name bound to what reads nothing O binds is the same at every row: not one of O's
        (let loop ([bs bindings] [outer outer] [acc '()])
          (if (null? bs)
              (ir-let (reverse acc) (outer-body body outer local okeys) l)
              (let ([b (car bs)])
                (loop (cdr bs)
                      (if (set-empty? (set-intersect (free-vars (cadr b)) outer)) outer (set-add outer (car b)))
                      (cons (list (car b) (outer-body (cadr b) outer local okeys)) acc)))))]
       [(ir-each k s n b l)
        ;; an item is kept for (per) only when the loop's items are the same at every row of O
        (define ikeys (box '()))
        (define same-items? (set-empty? (set-intersect (free-vars s) outer)))
        (define b* (inner-body b outer n (seteq) okeys ikeys same-items?))
        (cells (unbox ikeys) (ir-each k (go s) n b* l))]
       [(ir-aggregate _ _ _ _ _) x]
       [(ir-sort s keys l) (ir-sort (go s) keys l)]
       [(ir-lazy-call (or 'cql.cells 'cql.once 'cql.per) _ _) x]
       [_ (map-children x (lambda (c _r) (go c)))])]))

;; inner-body : Expr (setof Symbol) Symbol (setof Symbol) Keys Keys Boolean -> Expr   I's body: a part
;; that reads none of `local` (names bound inside I's body above it) is kept — per I's item when it
;; reads the item and nothing of O and I's items are the same at every row of O (`same-items?`: else
;; no item would be met twice and the table would only cost), for O's run when it reads neither, for
;; I's run when it reads O's names
(define (inner-body x outer item local okeys ikeys same-items?)
  (define (go y) (inner-body y outer item local okeys ikeys same-items?))
  (define fv (free-vars x))
  (define keep
    (and (safe? x) (costly? x) (set-empty? (set-intersect fv local))
         (let ([reads (set-intersect fv (set-add outer item))])
           (cond [(set-empty? reads) 'outer-once]
                 [(equal? reads (seteq item)) (and same-items? 'per)]
                 [(not (set-member? reads item)) 'inner-once]
                 [else #f]))))
  (case keep
    [(outer-once) (define k (key!)) (set-box! okeys (cons k (unbox okeys))) (ir-lazy-call 'cql.once (list (lit k) x) #f)]
    [(per) (define k (key!)) (set-box! okeys (cons k (unbox okeys))) (ir-lazy-call 'cql.per (list (lit k) (ir-var item #f #f) x) #f)]
    [(inner-once) (define k (key!)) (set-box! ikeys (cons k (unbox ikeys))) (ir-lazy-call 'cql.once (list (lit k) x) #f)]
    [else
     (match x
       [(ir-let bindings body l)
        (let loop ([bs bindings] [local local] [acc '()])
          (if (null? bs)
              (ir-let (reverse acc) (inner-body body outer item local okeys ikeys same-items?) l)
              (loop (cdr bs) (set-add local (car (car bs)))
                    (cons (list (car (car bs)) (inner-body (cadr (car bs)) outer item local okeys ikeys same-items?)) acc))))]
       [(ir-each k s n b l) (ir-each k (go s) n (inner-body b outer item (set-add local n) okeys ikeys same-items?) l)]
       [(ir-aggregate _ _ _ _ _) x]
       [(ir-sort s keys l) (ir-sort (go s) keys l)]
       [(ir-lazy-call (or 'cql.cells 'cql.once 'cql.per) _ _) x]
       [_ (map-children x (lambda (c _r) (go c)))])]))

;; ---- sort-keys ----------------------------------------------------------------------------------
;; sort-keys-program : Program -> Program
(define (sort-keys-program p)
  (match p [(expr-program ps t x) (expr-program ps t (sk x))] [_ p]))

;; sk : Expr -> Expr
(define (sk x)
  (match x
    [(ir-sort s keys l)
     (define ks '())
     (define keys* (for/list ([k (in-list keys)])
                     (define key (sk (car k)))
                     (if (and (costly? key) (not (and (ir-call? key) (eq? (ir-call-op key) 'cql.is-true))))
                         (let ([kk (key!)])
                           (set! ks (cons kk ks))
                           (cons (ir-lazy-call 'cql.per (list (lit kk) (ir-call 'cql.focus '() #f) key) #f) (cdr k)))
                         (cons key (cdr k)))))
     (cells ks (ir-sort (sk s) keys* l))]
    [(ir-lazy-call (or 'cql.cells 'cql.once 'cql.per) _ _) x]
    [_ (map-children x (lambda (c _r) (sk c)))]))

;; cql-passes : the pipeline, in order
(define cql-passes
  (list (pass 'decorrelate decorrelate-program)
        (pass 'sort-keys sort-keys-program)))

(module+ test
  (require rackunit)
  (define (var n) (ir-var n #f #f))
  (define (call op . xs) (ir-call op xs #f))
  ;; free variables
  (check-equal? (free-vars (ir-let (list (list 'a (var 'x)) (list 'b (var 'a))) (call 'cql.Add (var 'b) (var 'y)) #f)) (seteq 'x 'y))
  (check-equal? (free-vars (ir-each 'map (var 's) 'i (call 'cql.Add (var 'i) (var 'z)) #f)) (seteq 's 'z))
  ;; a with's condition: the part that reads the inner item alone kept per item, the part that reads
  ;; the outer row alone kept for the inner run, the whole of a part reading both left
  (define cond* (call 'cql.is-true
                      (ir-lazy-call 'cql.And (list (call 'cql.Greater (call 'cql.ToDecimal (var 'K)) (call 'cql.literal (lit "Integer") (lit "5")))
                                                   (call 'cql.timing (lit '|in|) (lit '|#f|) (call 'cql.ToDateTime (var 'K)) (call 'cql.ToInterval (var 'E))))
                                    #f)))
  (define q (ir-each 'filter (var 'rows) 'E (call 'cql.is-true (ir-each 'any (var 'ks) 'K cond* #f)) #f))
  (define out (dec q))
  (define (count-op op x) (if (any-node? (lambda (y) (and (ir-lazy-call? y) (eq? (ir-lazy-call-op y) op))) x) 1 0))
  (check-equal? (count-op 'cql.per out) 1)
  (check-equal? (count-op 'cql.cells out) 1)
  (check-match out (ir-lazy-call 'cql.cells (list _ (ir-each 'filter _ 'E _ _)) _))
  ;; a sort's costly key is kept for each item; a key that reads the item alone is not costly
  (define s (sk (ir-sort (var 'xs) (list (cons (call 'cql.ToDateTime (call 'cql.focus)) 'asc) (cons (call 'cql.focus) 'desc)) #f)))
  (check-match s (ir-lazy-call 'cql.cells (list _ (ir-sort _ (list (cons (ir-lazy-call 'cql.per _ _) 'asc) (cons (ir-call 'cql.focus _ _) 'desc)) _)) _)))
