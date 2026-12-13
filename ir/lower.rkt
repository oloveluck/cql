#lang racket/base

;;; ir/lower.rkt — ELM to the Core IR (docs/core-ir.md phase 6): an ELM expression as an Expr of
;;; fhir/ir/ast, a translated library as a library-program (fhir/ir/library).
;;;
;;; The lowering is held to interp.rkt's COMPILED evaluator (the default, `compile-node`) clause for
;;; clause: each ELM node becomes what that evaluator does with it, in the same order, through the
;;; same procedures (ir/catalogue). Three things carry the semantics:
;;;   - a name a query binds (a source's alias, a let, a with/without's alias, an aggregate's
;;;     accumulator) is an IR variable, bound where the evaluator binds it; a name the IR binds
;;;     nowhere (a function's operand, or a misspelt alias) is read from the evaluation's operands
;;;     by `cql.free-operand` / `cql.free-alias`, which raise the evaluator's own error;
;;;   - a query is lowered to the loops the evaluator runs. One source with no let, relationship, sort
;;;     or aggregate (interp.rkt's `compile-query`) is ONE loop, the where and return of an item
;;;     evaluated together; any other is the shared query engine's (`run-query`) PHASES, each over
;;;     every row before the next begins — sources, rows with their lets, relationships, where, then
;;;     the aggregate or the returns, distinct, sort — rows materialised as vectors (`cql.row`);
;;;   - `with`/`without` is an `any` loop (CQL's engine stops at the first related row that holds;
;;;     `without` is its negation), its source evaluated for each row as the engine evaluates it.
;;; A sort's keys are evaluated in the query's scope with the item as the focus (`cql.focus`) and as
;;; interp.rkt's sort row (`cql.sort-row`), compared by the evaluator's comparator (ir/tree).
;;; Lowering never raises: what the evaluator raises when it runs is a call that raises when it runs
;;; (`cql.fail` with the evaluator's message; an unknown node `cannot evaluate ELM node`).

(require racket/match racket/list
         fhir/ir/ast fhir/ir/library
         "../elm/ast.rkt"
         (submod "../interp.rkt" ir)
         (only-in "catalogue.rkt" static operator-op))

(provide lower-elm lower-library)

;; A Scope is (listof (cons String Symbol)): the CQL names the IR binds where a node stands, the
;; innermost first. A Gen is a counter of fresh names (one per lowering).

;; lower-elm : ELM -> Expr   an expression over no bound name (a definition's, a function body's)
(define (lower-elm node)
  (define counter (box 0))
  (lower node '() counter))

;; lower-library : elm-library -> library-program   every definition, function and parameter default
(define (lower-library lib)
  (define statements (elm-library-statements lib))
  (library-program
   (for/list ([s (in-list statements)] #:when (elm-def? s))
     (lib-def (elm-def-name s) (lower-elm (elm-def-expression s))))
   (for/list ([s (in-list statements)] #:when (elm-function-def? s))
     (define body (elm-function-def-expression s))
     (lib-function (elm-function-def-name s) (map elm-operand-def-name (elm-function-def-operands s))
                   (if (eq? body 'external) 'external (lower-elm body))))
   (for/list ([p (in-list (elm-library-parameters lib))])
     (lib-param (elm-parameter-def-name p) (and (elm-parameter-def-default p) (lower-elm (elm-parameter-def-default p)))))))

;; ---- forms --------------------------------------------------------------------------------------
(define (lit v) (ir-lit v 'Any #f))
(define (call op . xs) (ir-call op xs #f))
(define (truth x) (ir-call 'cql.is-true (list x) #f))
(define (var s) (ir-var s #f #f))
(define (fresh! gen tag) (set-box! gen (add1 (unbox gen))) (string->symbol (format ".~a~a" tag (unbox gen))))
(define cql-false (lit #f))
(define cql-true (lit #t))

;; bound : String Scope -> Symbol|#f
(define (bound name scope) (cond [(assoc name scope) => cdr] [else #f]))
;; bind : (listof String) Scope -> (values (listof Symbol) Scope)   names bound in order, each one
;; shadowing what is bound before it (the evaluator's operand table is one table: a later binding of
;; a name hides the earlier)
(define (bind names scope)
  (define syms (map string->symbol names))
  (values syms (for/fold ([sc scope]) ([n (in-list names)] [s (in-list syms)]) (cons (cons n s) sc))))

;; lower : ELM Scope Gen -> Expr   interp.rkt's compile-node, clause for clause
(define (lower node scope gen)
  (define (L x) (lower x scope gen))
  (define (read-alias name) (cond [(bound name scope) => var] [else (call 'cql.free-alias (lit name))]))
  (match node
    [(elm-literal vt v) (call 'cql.literal (lit vt) (lit v))]
    [(elm-null _) (call 'cql.null)]
    [(elm-quantity v unit) (call 'cql.quantity (lit v) (lit unit))]
    [(elm-ratio n d) (call 'cql.ratio (L n) (L d))]
    [(elm-date y mo d) (call 'cql.date (part y L) (part mo L) (part d L))]
    [(elm-time h mi s ms) (call 'cql.time (part h L) (part mi L) (part s L) (part ms L))]
    [(elm-datetime y mo d h mi s ms tz)
     (call 'cql.datetime (lit (and h #t)) (part y L) (part mo L) (part d L) (part h L) (part mi L) (part s L) (part ms L)
           (if tz (call 'cql.num-part (L tz)) (lit #f)))]
    [(elm-component prec operand) (call 'cql.component (static prec) (L operand))]
    [(elm-between kind prec a b) (call 'cql.between (static kind) (static prec) (L a) (L b))]
    [(elm-timing op prec a b) (call 'cql.timing (static op) (static prec) (L a) (L b))]
    [(elm-query sources lets rels where ret ret-distinct sort agg)
     (lower-query sources lets rels where ret ret-distinct sort agg scope gen)]
    [(elm-instance class-type elems)
     (apply call 'cql.instance (static class-type) (static (map elm-tuple-elem-name elems))
            (map (lambda (te) (L (elm-tuple-elem-value te))) elems))]
    [(elm-nary op operands _rt) (lower-op node op operands L)]
    [(elm-unary op operand _rt) (lower-op node op (list operand) L)]
    [(elm-interval low high lc hc)
     (call 'cql.interval (if low (L low) (lit #f)) (if high (L high) (lit #f)) (flag lc L) (flag hc L))]
    [(elm-list elems) (apply call 'cql.list (map L elems))]
    [(elm-tuple elems)
     (apply call 'cql.tuple (static (map elm-tuple-elem-name elems)) (map (lambda (te) (L (elm-tuple-elem-value te))) elems))]
    [(elm-if c t e) (ir-if (truth (L c)) (L t) (L e) #f)]
    [(elm-case comparand items els) (lower-case comparand items els scope gen)]
    [(elm-property #f path scope-name) (call 'cql.property (read-alias scope-name) (lit path))]
    [(elm-property src path _scope) (call 'cql.property (L src) (lit path))]
    [(elm-alias-ref name) (read-alias name)]
    [(elm-minmax _which _vt boundary) (L boundary)]
    [(elm-query-let-ref name) (read-alias name)]
    [(elm-identifier-ref "$this") (call 'cql.sort-row)]
    [(elm-identifier-ref name) (call 'cql.sort-row-property (lit name))]
    [(elm-expression-ref name #f) (call 'cql.def (lit name))]
    [(elm-expression-ref name lib) (call 'cql.def-in (lit lib) (lit name))]
    [(elm-parameter-ref name lib) (call 'cql.param (lit name) (lit lib))]
    [(elm-term-ref kind name lib) (call 'cql.term (lit kind) (lit name) (lit lib))]
    [(elm-code code sys display)
     (call 'cql.code (lit code) (lit display) (L (elm-term-ref "CodeSystemRef" (elm-term-ref-name sys) (elm-term-ref-library sys))))]
    [(elm-concept codes display) (apply call 'cql.concept (lit display) (map L codes))]
    [(? elm-retrieve?)
     (define codes (elm-retrieve-codes node))
     (ir-lazy-call 'cql.retrieve (if codes (list (static node) (L codes)) (list (static node))) #f)]
    [(elm-in-valueset kind code vs _) (call 'cql.in-valueset (lit kind) (L code) (L vs))]
    [(elm-precision-op op prec operands) (apply call 'cql.precision-op (static op) (static prec) (map L operands))]
    [(elm-operand-ref name) (cond [(bound name scope) => var] [else (call 'cql.free-operand (lit name))])]
    [(elm-function-ref name lib operands sig)
     (apply call 'cql.call (lit name) (lit lib) (static sig) (map L operands))]
    [(elm-is operand type) (call 'cql.is (static type) (L operand))]
    [(elm-as operand type strict) (call 'cql.as (static type) (lit (and strict #t)) (L operand))]
    [(elm-to operand to-type) (call 'cql.to (lit to-type) (L operand))]
    [_ (call 'cql.fail (lit (format "cannot evaluate ELM node: ~s" node)))]))

;; part : ELM|#f (ELM -> Expr) -> Expr   a temporal constructor's component: read as interp.rkt's
;; `ci` reads it when it is there (its value converted at once), #f when it is not
(define (part x L) (if x (call 'cql.int-part (L x)) (lit #f)))
;; flag : Boolean|ELM (ELM -> Expr) -> Expr   an interval's closed flag: a boolean as it is, an
;; expression's value when it is a boolean, else false
(define (flag x L) (if (boolean? x) (lit x) (call 'cql.flag (L x))))

;; lower-op : ELM String (listof ELM) (ELM -> Expr) -> Expr   an operator of the registry: an unknown
;; one raises when it runs, before its operands; And, Or and Implies lazily over two operands; any
;; other lazy use as the evaluator does it (its raw operands, the evaluator's own handling)
(define (lower-op node name operands L)
  (define o (hash-ref OPS name #f))
  (cond [(not o) (call 'cql.fail (lit (format "unsupported operator ~a" name)))]
        [(and (op-lazy? o) (= 2 (length operands)) (lazy-logic name))
         (ir-lazy-call (operator-op name) (map L operands) #f)]
        [(op-lazy? o) (call 'cql.elm-node (static node))]
        [else (apply call (operator-op name) (map L operands))]))

;; lower-case : ELM|#f (listof elm-case-item) ELM|#f Scope Gen -> Expr   the comparand once, then the
;; arms in order, the first that holds taken (with a comparand: the evaluator's equality)
(define (lower-case comparand items els scope gen)
  (define (L x) (lower x scope gen))
  (define cmp (and comparand (fresh! gen 'cmp)))
  (define chain
    (let loop ([its items])
      (cond [(null? its) (if els (L els) (call 'cql.null))]
            [else (define w (L (elm-case-item-when (car its))))
                  (ir-if (truth (if cmp (call 'cql.case-match (var cmp) w) w))
                         (L (elm-case-item-then (car its)))
                         (loop (cdr its)) #f)])))
  (if cmp (ir-let (list (list cmp (L comparand))) chain #f) chain))

;; ---- queries ------------------------------------------------------------------------------------
;; lower-query : … Scope Gen -> Expr
(define (lower-query sources lets rels where ret ret-distinct sort agg scope gen)
  (if (and (= 1 (length sources)) (null? lets) (null? rels) (not sort) (not agg))
      (lower-simple-query (car sources) where ret (distinct-return? ret ret-distinct) scope gen)
      (lower-general-query sources lets rels where ret (distinct-return? ret ret-distinct) sort agg scope gen)))

;; lower-simple-query : (cons String ELM) ELM|#f ELM|#f Boolean Scope Gen -> Expr   interp.rkt's
;; compile-query: the source once; null is null; each item's where, then its return, in one loop
(define (lower-simple-query source where ret distinct? scope gen)
  (define s (fresh! gen 's))
  (define-values (syms inner) (bind (list (car source)) scope))
  (define a (car syms))
  (define value (if ret (lower ret inner gen) (var a)))
  (define body (if where
                   (ir-if (truth (lower where inner gen)) (call 'cql.wrap value) (call 'cql.nothing) #f)
                   (call 'cql.wrap value)))
  (ir-let (list (list s (lower (cdr source) scope gen)))
          (ir-if (truth (call 'cql.is-null (var s)))
                 (call 'cql.null)
                 (call 'cql.query-shape (var s) (lit distinct?) (ir-each 'map (call 'cql.items (var s)) a body #f))
                 #f)
          #f))

;; lower-general-query : … -> Expr   run-query's phases. A row is a vector of the aliases' values,
;; then the lets'; `binds` re-binds them from a row (a later name hiding an earlier one of its text)
(define (lower-general-query sources lets rels where ret distinct? sort agg scope gen)
  (define source-names (map car sources))
  (define let-names (map car lets))
  (define names (append source-names let-names))
  (define ss (for/list ([_ (in-list sources)]) (fresh! gen 's)))
  (define-values (alias-syms alias-scope) (bind source-names scope))
  (define-values (let-syms row-scope) (bind let-names alias-scope))
  (define row-syms (append alias-syms let-syms))
  ;; binds : Expr Expr -> Expr   body with every name of the row bound from the row value `r`
  (define (binds r body)
    (ir-let (for/list ([sym (in-list row-syms)] [i (in-naturals)]) (list sym (call 'cql.row-ref r (lit i)))) body #f))
  ;; rows: the cartesian product of the sources' items (the first varying slowest), each row's lets
  ;; evaluated in order, row after row
  (define rows-expr
    (let loop ([ss ss] [as alias-syms])
      (cond [(null? ss)
             (let lets-loop ([ls lets] [lsyms let-syms] [sc alias-scope])
               (cond [(null? ls) (call 'cql.wrap (apply call 'cql.row (map var row-syms)))]
                     [else (define-values (_s sc*) (bind (list (car (car ls))) sc))
                           (ir-let (list (list (car lsyms) (lower (cdr (car ls)) sc gen)))
                                   (lets-loop (cdr ls) (cdr lsyms) sc*) #f)]))]
            [else (ir-each 'map (call 'cql.items (var (car ss))) (car as) (loop (cdr ss) (cdr as)) #f)])))
  (define r1 (fresh! gen 'r))
  (define related
    (if (null? rels)
        rows-expr
        (ir-each 'filter rows-expr r1 (truth (binds (var r1) (relationships-hold rels row-scope gen))) #f)))
  (define r2 (fresh! gen 'r))
  (define kept (if where (ir-each 'filter related r2 (truth (binds (var r2) (lower where row-scope gen))) #f) related))
  (define r3 (fresh! gen 'r))
  (define result
    (cond
      [agg (lower-aggregate agg kept names source-names row-syms binds scope row-scope gen)]
      [else
       (define value
         (cond [ret (lower ret row-scope gen)]
               [(= 1 (length source-names)) (var (bound (car source-names) row-scope))]
               [else (apply call 'cql.tuple (static (map string->symbol source-names))
                            (for/list ([a (in-list source-names)]) (var (bound a row-scope))))]))
       (define results (ir-each 'map kept r3 (binds (var r3) (call 'cql.wrap value)) #f))
       (define r* (if distinct? (call 'cql.dedup results) results))
       (define sorted (if sort (lower-sort r* sort scope gen) r*))
       (apply call 'cql.query-result sorted (map var ss))]))
  (ir-let (for/list ([s (in-list ss)] [src (in-list sources)]) (list s (lower (cdr src) scope gen)))
          (ir-if (truth (apply call 'cql.any-null (map var ss)))
                 (call 'cql.null)
                 result #f)
          #f))

;; relationships-hold : (listof elm-relationship) Scope Gen -> Expr   true when each holds, the
;; first that does not ending the test (as `andmap`): a `with` holds when a related row's condition
;; is true (the first such ends the loop), a `without` when none is
(define (relationships-hold rels scope gen)
  (let loop ([rs rels])
    (cond [(null? rs) cql-true]
          [else (ir-if (truth (relationship (car rs) scope gen)) (loop (cdr rs)) cql-false #f)])))

;; relationship : elm-relationship Scope Gen -> Expr   a Boolean
(define (relationship r scope gen)
  (match r
    [(elm-relationship kind alias source such-that)
     (define src (fresh! gen 'w))
     (define-values (syms inner) (bind (list alias) scope))
     (define any (ir-each 'any (call 'cql.rel-items (var src)) (car syms) (truth (lower such-that inner gen)) #f))
     (ir-let (list (list src (lower source scope gen)))
             (if (eq? kind 'with) any (ir-if (truth any) cql-false cql-true #f))
             #f)]))

;; lower-sort : Expr (listof elm-sort-by) Scope Gen -> Expr   keys in the query's own scope (not a
;; row's: the engine evaluates them in the query's environment), the item the focus
(define (lower-sort x items scope gen)
  (ir-sort x
           (for/list ([b (in-list items)])
             (match b
               [(elm-sort-by kind dir target)
                (define d (if (member dir '("desc" "descending")) 'desc 'asc))
                (cons (match kind
                        ['column (call 'cql.property (call 'cql.focus) (lit target))]
                        ['expression (lower target scope gen)]
                        [_ (call 'cql.focus)])
                      d)]))
           #f))

;; lower-aggregate : Agg Expr (listof String) (listof String) (listof Symbol) Binds Scope Scope Gen -> Expr
;; the kept rows (distinct by the aliases' values when asked), the starting value in the query's
;; scope, then the body at each row with the accumulator bound after the row's names
(define (lower-aggregate agg kept names source-names row-syms binds scope row-scope gen)
  (match-define (list acc-name adist start body) agg)
  (define acc (fresh! gen 'acc))
  (define-values (acc-syms body-scope) (bind (list acc-name) row-scope))
  ;; the row position of each alias's value, as the engine reads it (the LAST binding of its text)
  (define positions (for/list ([a (in-list source-names)])
                      (- (length names) 1 (index-of (reverse names) a))))
  (ir-aggregate (call 'cql.agg-rows kept (lit (and adist #t)) (static positions))
                acc
                (binds (call 'cql.focus)
                       (ir-let (list (list (car acc-syms) (var acc))) (lower body body-scope gen) #f))
                (if start (lower start scope gen) (call 'cql.null))
                #f))

(module+ test
  (require rackunit fhir/ir/check (only-in "catalogue.rkt" cql-dialect)
           (only-in "../parser/parse.rkt" parse-cql-expr) (only-in "../compile.rkt" compile-expr)
           (only-in fhir/result/result ok-value))
  (define (elm s) (ok-value (compile-expr (ok-value (parse-cql-expr s)))))
  (define (ok? s) (verify (expr-program '() 'Any (lower-elm (elm s))) #:dialect cql-dialect))
  (for ([s (in-list '("1 + 2" "true and null" "if 1 < 2 then 'a' else 'b'" "case 2 when 1 then 'a' when 2 then 'b' else 'c' end"
                      "case when false then 1 else 2 end" "Interval[1, 10]" "@2012-01-01T10:00 + 1 day" "Tuple { a: 1 }.a"
                      "(from ({1, 2, 3}) X where X > 1 return X * 10)" "({3, 1, 2}) v sort desc"
                      "from ({1,2}) A, ({3,4}) B return A + B" "({1,2,3}) X let Y: X * 2 where Y > 2 return Y"
                      "({1,2,3}) X with ({2,3}) Y such that X = Y" "({1,2,3}) X without ({2}) Y such that X = Y return X"
                      "({1,2,3}) X aggregate R starting 0: R + X" "({1,1,2}) X aggregate distinct R starting 0: R + X"))])
    (check-equal? (ok? s) '() s))
  ;; an unknown operator raises when it runs: a call of cql.fail, no operands lowered
  (check-equal? (lower-elm (elm-unary "NoSuchOperator" (elm-literal "Integer" "1") #f))
                (ir-call 'cql.fail (list (ir-lit "unsupported operator NoSuchOperator" 'Any #f)) #f))
  ;; a name the IR binds is a variable; one it does not is read from the operands
  (check-match (lower-elm (elm-operand-ref "x")) (ir-call 'cql.free-operand _ _))
  ;; the library form verifies
  (require (only-in "../parser/parse.rkt" parse-cql) (only-in "../compile.rkt" compile-library))
  (define lib (ok-value (compile-library (ok-value (parse-cql "library L\ndefine A: 3\ndefine function F(x Integer): x + A\ndefine B: F(2)")))))
  (check-equal? (verify-library (lower-library lib) #:dialect cql-dialect) '()))
