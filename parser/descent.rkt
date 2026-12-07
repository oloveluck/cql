#lang racket/base

;;; descent.rkt — THE PARSER of CQL: tokens -> the grammar's tree, by recursive descent, written
;;; by hand.
;;;
;;; The grammar it reads is published as a brag grammar (grammar.rkt, a port of HL7's cql.g4).
;;; That is not what runs: this module is. brag's general parser costs ~60 µs a token and is
;;; quadratic in a long list; this one reads the rules directly, a function to a rule, each headed
;;; by the rule as grammar.rkt writes it, and answers the very datum brag's `parse-to-datum` would
;;; (rule names as heads, `/` cuts left out, `@` splices spliced), so the lowering (ast.rkt) reads
;;; it unchanged. The published grammar is held to this parser by tests/descent-test.rkt: for
;;; every text there, the parser brag builds from grammar.rkt gives the tree this one gives, or
;;; refuses at the token this one refuses at.
;;;
;;; For a text that is no CQL it answers WHICH TOKEN it refuses: the first that no CQL text could
;;; hold where it stands (the number of tokens: the text ends where more is needed).
;;;
;;; How it reads. Nearly every choice is decided by the next token or two, and is taken at once.
;;; Where the grammar is not decided so, the parser CHOOSES and can come back (`either`): it reads
;;; on with the first reading, and when the text cannot be finished that way it returns to the
;;; latest such choice and reads on with the other. So a text is read if any sequence of choices
;;; reads it, the first in the order below is the one given, and the token refused is the
;;; farthest one any reading reached. The closing bracket of a bracketed form settles the choices
;;; made inside it (`settled`): what follows a bracket does not depend on how its inside was read.
;;; A choice decided by looking ahead still says what the reading not taken wanted (`note!`), so
;;; that the token refused is the grammar's: `1 :` ends too soon (a ratio wants its number).
;;; One parse returns to a choice at most `current-returns` times (10,000).
;;;
;;; The grammar reads a few texts two ways. This parser takes the reading cql.g4 gives (the
;;; first alternative that reads the text); the parser brag builds explores readings side by side
;;; and takes the first to finish, which is the same reading for some of these and not for
;;; others (the test counts, form by form, the texts on which it answers otherwise, and holds
;;; this parser's tree to the grammar's rules there):
;;;   - a query clause (let with without where return aggregate sort) after a query that sits
;;;     at the end of an enclosing query's clause is the INNER query's when the text reads
;;;     that way (`[A] a where exists [B] b return 1`: the return is B's; `[A] a where [B] b
;;;     return 1 return 2`: one each);
;;;   - a comma after a let item, a `sort by` item or a `from` source continues that clause
;;;     when the text reads that way, and is the enclosing list's or tuple's otherwise
;;;     (`{ X x sort by a, b }`: two sort items; `{ X x sort by a, b + 1 }`: two elements);
;;;   - `return distinct X`: `distinct` is the return's modifier when the text reads that way;
;;;   - `starts`/`ends` before a quantity and `before`/`after`/`on` (`A ends 1 hour before B`):
;;;     the phrase with an offset when the text reads that way;
;;;   - `aggregate R starting 1 : 2`: a colon and a number after a number are a ratio's when the
;;;     text reads that way.
;;; The keywords that are also names (`as` `is` `in` `contains` `code` `concept`: the grammar's
;;; `identifier`) are names where an operand begins, after `.`, and where a definition, a let
;;; item, a precision or a type is named; they are no alias and no unit.
;;;
;;; A Token is a brag token-struct; its type is a symbol: a named token (NUMBER STRING BOOL
;;; IDENTIFIER DATE DATETIME TIME LONGNUMBER) or the text of a keyword/operator (`and`, `|.|`,
;;; `|such that|`), its value what the datum holds (a lexeme string, a symbol, a literal struct).
;;; A Datum is brag's parse-to-datum shape: (rule-name child …), children datums or token values.
;;; A Refused is (refused at): the index of the token that cannot stand where it does; the number
;;; of tokens when the text ends where more is needed.
;;; A Reading is (values Datum Boolean): a datum and whether it is OPEN — the grammar's -open
;;; forms, an expression whose last operand is a query or an if-then-else (grammar.rkt says why).
;;;
;;; A Cursor holds the tokens, the index of the next one, where it is read (below), the farthest
;;; token refused, and the choices that can still be returned to. Reading advances it by
;;; mutation, local to one parse:
;;;   tail?   : an enclosing query, with no bracket between, could read a clause that follows
;;;   comma   : what a comma would separate in the enclosing brackets — #f (nothing), 'list
;;;             (elements, arguments: expressions) or 'keyed (tuple elements, an enclosing let
;;;             clause's items: `name: expression`)
;;;   closed? : the operand being read may hold no open term (it is not the last of its
;;;             expression: `X between A and B`, `start of X`, a sort item)

(require racket/contract
         (only-in brag/support token-struct-type token-struct-val))

(provide
 (struct-out refused)
 (contract-out
  ;; descend-library : (listof Token) -> Datum | Refused   (cql-library …), or where it stops
  [descend-library (-> list? (or/c pair? refused?))]
  [current-returns (parameter/c exact-nonnegative-integer?)]))

(struct refused (at) #:transparent)

(struct cursor (tokens n [i #:mutable] [tail? #:mutable] [comma #:mutable] [closed? #:mutable]
                       [far #:mutable] [trail #:mutable] [returns #:mutable] give-up))
;; A Choice is (choice k state other): the continuation that takes a reading (a thunk), the
;; cursor's place and context when it was made, and the reading not yet tried
(struct choice (k state other))

;; current-returns : how many times one parse may return to a choice. A text with many choices
;; and a mistake after them all has a reading for every combination: past this many the text is
;; refused where the farthest reading stopped (about a tenth of a second at the worst). No text
;; of the corpora or of the test needs fifty (tests/descent-test.rkt reads them with a hundred).
(define current-returns (make-parameter 10000))

;; ---- the cursor ---------------------------------------------------------------------------------
;; peek-kind : Cursor [Nat] -> Symbol|#f   the type of the token `ahead` places on
(define (peek-kind c [ahead 0])
  (define j (+ (cursor-i c) ahead))
  (and (< j (cursor-n c)) (token-struct-type (vector-ref (cursor-tokens c) j))))
;; take! : Cursor -> Any   reads one token, its value; refuses the end of the text
(define (take! c)
  (define i (cursor-i c))
  (unless (< i (cursor-n c)) (refuse c))
  (set-cursor-i! c (add1 i))
  (token-struct-val (vector-ref (cursor-tokens c) i)))
;; at? : Cursor (listof Symbol)|Symbol -> Boolean   the next token is of one of these types
(define (at? c kinds)
  (define k (peek-kind c))
  (and k (if (symbol? kinds) (eq? k kinds) (memq k kinds)) #t))
;; expect! : Cursor Symbol -> Any   reads a token of this type, its value; else refuses it
(define (expect! c k) (if (eq? (peek-kind c) k) (take! c) (refuse c)))
;; skip! : Cursor Symbol -> Void   reads a token of this type (a `/` cut: not in the datum)
(define (skip! c k) (void (expect! c k)))

;; ---- refusing, and choosing -----------------------------------------------------------------------
;; refuse : Cursor [Nat] -> (does not return)   the token `ahead` places on cannot stand there:
;; reading goes on from the latest choice with its other reading; with none left the text is
;; refused, at the farthest token any reading refused
(define (refuse c [ahead 0])
  (define at (min (cursor-n c) (+ (cursor-i c) ahead)))
  (when (> at (cursor-far c)) (set-cursor-far! c at))
  (define trail (cursor-trail c))
  (cond
    [(or (null? trail) (zero? (cursor-returns c))) ((cursor-give-up c) (refused (cursor-far c)))]
    [else
     (define ch (car trail))
     (define s (choice-state ch))
     (set-cursor-trail! c (cdr trail))
     (set-cursor-returns! c (sub1 (cursor-returns c)))
     (set-cursor-i! c (vector-ref s 0))
     (set-cursor-tail?! c (vector-ref s 1))
     (set-cursor-comma! c (vector-ref s 2))
     (set-cursor-closed?! c (vector-ref s 3))
     ((choice-k ch) (choice-other ch))]))
;; note! : Cursor Natural -> Void   a reading not taken would have refused the token `ahead` of
;; here: it is remembered as the farthest refusal when it is
(define (note! c ahead)
  (define at (min (cursor-n c) (+ (cursor-i c) ahead)))
  (when (> at (cursor-far c)) (set-cursor-far! c at)))
;; either : Cursor (-> X) (-> X) -> X   the first reading; the second when the text cannot be
;; finished with the first
(define (either c first second)
  (define state (vector (cursor-i c) (cursor-tail? c) (cursor-comma c) (cursor-closed? c)))
  ((call/cc
    (lambda (k)
      (set-cursor-trail! c (cons (choice k state second) (cursor-trail c)))
      first))))
;; settled : Cursor (-> X) -> X   reads a bracketed form (its closing bracket included): the
;; choices made inside it are not returned to afterwards
(define (settled c read)
  (define mark (cursor-trail c))
  (begin0 (read) (set-cursor-trail! c mark)))

;; ---- where a thing is read --------------------------------------------------------------------------
;; in-context : Cursor Boolean Comma Boolean (-> X) -> X   reads with the context set, then restores it
(define (in-context c tail? comma closed? read)
  (define t (cursor-tail? c)) (define m (cursor-comma c)) (define k (cursor-closed? c))
  (set-cursor-tail?! c tail?) (set-cursor-comma! c comma) (set-cursor-closed?! c closed?)
  (begin0 (read)
          (set-cursor-tail?! c t) (set-cursor-comma! c m) (set-cursor-closed?! c k)))
;; enclosed : Cursor (-> X) -> X   inside brackets or before a closing keyword: no enclosing query
;; or list can continue after what is read
(define (enclosed c read) (in-context c #f #f #f read))
;; listed : Cursor (-> X) -> X   an element of a comma-separated list inside brackets
(define (listed c read) (in-context c #f 'list #f read))
;; keyed : Cursor (-> X) -> X   the value of a tuple element inside braces
(define (keyed c read) (in-context c #f 'keyed #f read))
;; in-clause : Cursor Comma (-> X) -> X   the expression of a query's clause: the query could read
;; a clause after it
(define (in-clause c comma read) (in-context c #t comma #f read))
;; closed-unary : Cursor -> Datum   a unary-expr that may hold no open term
(define (closed-unary c)
  (define-values (d _open?) (in-context c (cursor-tail? c) (cursor-comma c) #t (lambda () (unary-level c))))
  d)
;; closed-additive : Cursor -> Datum   an additive-expr that may hold no open term
(define (closed-additive c)
  (define-values (d _open?) (in-context c (cursor-tail? c) (cursor-comma c) #t (lambda () (additive-level c))))
  d)

;; optional : Boolean (-> Datum) -> (listof Datum)   the datum when the condition holds, else none
(define (optional present? read) (if present? (list (read)) '()))

;; ---- names --------------------------------------------------------------------------------------
;; identifier : IDENTIFIER | "as" | "is" | "in" | "contains" | "code" | "concept"
(define identifier-kinds '(IDENTIFIER as is in contains code concept))
;; kw-id: the keywords a name may be after "." and as a tuple key
(define kw-id-kinds
  '(start end display version by Code Concept sort context default occurs starts ends expand width point
    fluent library parameter valueset codesystem codesystems called asc desc ascending descending convert
    private public singleton collapse distinct flatten all Choice with without where return exists minimum
    maximum predecessor successor))
(define (identifier-kind? k) (and k (memq k identifier-kinds) #t))
(define (ref-id-kind? k) (and k (or (memq k identifier-kinds) (memq k kw-id-kinds)) #t))

;; identifier : Cursor -> Datum   (identifier v), any of the grammar's identifier tokens
(define (identifier c)
  (if (at? c identifier-kinds) `(identifier ,(take! c)) (refuse c)))
;; ref-id : Cursor -> Datum   @ref-id : identifier | kw-id (spliced: the datum is one of the two)
(define (ref-id c)
  (cond [(at? c identifier-kinds) `(identifier ,(take! c))]
        [(at? c kw-id-kinds) `(kw-id ,(take! c))]
        [else (refuse c)]))
;; qualified-id : identifier (/"." @ref-id)*
(define (qualified-id c)
  (define first (identifier c))
  `(qualified-id ,first ,@(dotted-ref-ids c)))
;; dotted-ref-ids : Cursor -> (listof Datum)   (/"." @ref-id)*
(define (dotted-ref-ids c)
  (if (at? c '|.|) (begin (take! c) (let ([r (ref-id c)]) (cons r (dotted-ref-ids c)))) '()))

;; ---- the library --------------------------------------------------------------------------------
;; cql-library : library-header? definition*
(define (descend-library tokens)
  (let/ec give-up
    (define v (list->vector tokens))
    (define c (cursor v (vector-length v) 0 #f #f #f 0 '() (current-returns) give-up))
    (define header (optional (at? c 'library) (lambda () (library-header c))))
    (define defs (let loop () (if (peek-kind c) (let ([d (definition c)]) (cons d (loop))) '())))
    `(cql-library ,@header ,@defs)))

;; library-header : /"library" qualified-id version-spec?
(define (library-header c)
  (skip! c 'library)
  (define q (qualified-id c))
  `(library-header ,q ,@(version-spec? c)))
;; version-spec? : Cursor -> (listof Datum)   (version-spec STRING), when `version` is next
(define (version-spec? c)
  (optional (at? c 'version) (lambda () (skip! c 'version) `(version-spec ,(expect! c 'STRING)))))
;; called-spec? : (called-spec identifier), when `called` is next
(define (called-spec? c)
  (optional (at? c 'called) (lambda () (skip! c 'called) `(called-spec ,(identifier c)))))
;; display-clause? : (display-clause STRING), when `display` is next
(define (display-clause? c)
  (optional (at? c 'display) (lambda () (skip! c 'display) `(display-clause ,(expect! c 'STRING)))))

;; definition : using-def | include-def | parameter-def | codesystem-def | valueset-def | code-def
;;            | concept-def | context-def | statement-def
(define (definition c)
  (define access (optional (at? c '(public private)) (lambda () `(access-modifier ,(take! c)))))
  (define (unmodified read) (if (null? access) (read) (refuse c)))
  `(definition
     ,(case (peek-kind c)
        [(using) (unmodified (lambda () (using-or-include c 'using 'using-def)))]
        [(include) (unmodified (lambda () (using-or-include c 'include 'include-def)))]
        [(context) (unmodified (lambda () (context-def c)))]
        [(define) (unmodified (lambda () `(statement-def ,(statement-def c))))]
        [(parameter) (parameter-def c access)]
        [(codesystem) (codesystem-def c access)]
        [(valueset) (valueset-def c access)]
        [(code) (code-def c access)]
        [(concept) (concept-def c access)]
        [else (refuse c)])))

;; using-def / include-def : /keyword qualified-id version-spec? called-spec?
(define (using-or-include c keyword tag)
  (skip! c keyword)
  (define q (qualified-id c))
  (define v (version-spec? c))
  `(,tag ,q ,@v ,@(called-spec? c)))
;; context-def : /"context" identifier | /"context" identifier /"." identifier
(define (context-def c)
  (skip! c 'context)
  (define a (identifier c))
  `(context-def ,a ,@(optional (at? c '|.|) (lambda () (take! c) (identifier c)))))
;; parameter-def : access-modifier? /"parameter" identifier type-specifier? param-default?
;; (`code` and `concept` after the name: its type, or the definition that follows)
(define (parameter-def c access)
  (skip! c 'parameter)
  (define n (identifier c))
  (define t (cond [(at? c '(code concept)) (either c (lambda () (list (type-specifier c))) (lambda () '()))]
                  [(type-start? c) (list (type-specifier c))]
                  [else '()]))
  (define d (optional (at? c 'default)
                      (lambda () (skip! c 'default) `(param-default ,(enclosed c (lambda () (expr c)))))))
  `(parameter-def ,@access ,n ,@t ,@d))
;; codesystem-def : access-modifier? /"codesystem" identifier /":" STRING version-spec?
(define (codesystem-def c access)
  (skip! c 'codesystem)
  (define n (identifier c))
  (skip! c ':)
  (define id (expect! c 'STRING))
  `(codesystem-def ,@access ,n ,id ,@(version-spec? c)))
;; valueset-def : access-modifier? /"valueset" identifier /":" STRING version-spec? codesystems-spec?
;; codesystems-spec : /"codesystems" /"{" term-ref (/"," term-ref)* /"}"
(define (valueset-def c access)
  (skip! c 'valueset)
  (define n (identifier c))
  (skip! c ':)
  (define id (expect! c 'STRING))
  (define v (version-spec? c))
  (define cs (optional (at? c 'codesystems)
                       (lambda () (skip! c 'codesystems) (skip! c '|{|)
                         `(codesystems-spec ,@(separated c '|,| term-ref '|}|)))))
  `(valueset-def ,@access ,n ,id ,@v ,@cs))
;; code-def : access-modifier? /"code" identifier /":" STRING /"from" term-ref display-clause?
(define (code-def c access)
  (skip! c 'code)
  (define n (identifier c))
  (skip! c ':)
  (define id (expect! c 'STRING))
  (skip! c 'from)
  (define tr (term-ref c))
  `(code-def ,@access ,n ,id ,tr ,@(display-clause? c)))
;; concept-def : access-modifier? /"concept" identifier /":" /"{" term-ref (/"," term-ref)* /"}" display-clause?
(define (concept-def c access)
  (skip! c 'concept)
  (define n (identifier c))
  (skip! c ':) (skip! c '|{|)
  (define trs (separated c '|,| term-ref '|}|))
  `(concept-def ,@access ,n ,@trs ,@(display-clause? c)))
;; term-ref : identifier | identifier /"." identifier
(define (term-ref c)
  (define a (identifier c))
  `(term-ref ,a ,@(optional (at? c '|.|) (lambda () (take! c) (identifier c)))))
;; separated : Cursor Symbol (Cursor -> Datum) Symbol -> (listof Datum)   item (sep item)* close
(define (separated c sep item close)
  (let loop ([acc (list (item c))])
    (cond [(at? c sep) (take! c) (loop (cons (item c) acc))]
          [else (skip! c close) (reverse acc)])))

;; statement-def : expression-def | function-def
;; expression-def : /"define" access-modifier? identifier /":" expr
;; function-def   : /"define" access-modifier? fluent? /"function" @ref-id /"(" operand-list? /")"
;;                  returns-spec? /":" func-body
(define (statement-def c)
  (skip! c 'define)
  (define access (optional (at? c '(public private)) (lambda () `(access-modifier ,(take! c)))))
  (cond
    [(at? c '(fluent function))
     (define fluent (optional (at? c 'fluent) (lambda () `(fluent ,(take! c)))))
     (skip! c 'function)
     (define n (ref-id c))
     (skip! c '|(|)
     (define ops (optional (not (at? c '|)|))
                           (lambda () `(operand-list ,@(separated c '|,| operand '|)|)))))
     (when (null? ops) (skip! c '|)|))
     (define returns (optional (at? c 'returns) (lambda () (skip! c 'returns) `(returns-spec ,(type-specifier c)))))
     (skip! c ':)
     (define body (if (at? c 'external) `(func-body ,(take! c)) `(func-body ,(enclosed c (lambda () (expr c))))))
     `(function-def ,@access ,@fluent ,n ,@ops ,@returns ,body)]
    [else
     (define n (identifier c))
     (skip! c ':)
     `(expression-def ,@access ,n ,(enclosed c (lambda () (expr c))))]))
;; operand : identifier type-specifier
(define (operand c)
  (define n (identifier c))
  `(operand ,n ,(type-specifier c)))

;; ---- type specifiers ----------------------------------------------------------------------------
;; type-start? : Cursor -> Boolean   a type specifier begins here
(define (type-start? c) (at? c '(IDENTIFIER as is in contains code concept Interval List Tuple Choice Code Concept)))
;; type-specifier : interval-type | list-type | named-type | tuple-type | choice-type
(define (type-specifier c)
  `(type-specifier
    ,(case (peek-kind c)
       [(Interval) (take! c) `(interval-type ,(type-argument c))]
       [(List) (take! c) `(list-type ,(type-argument c))]
       ;; tuple-type : /"Tuple" /"{" tuple-type-elt (/"," tuple-type-elt)* /"}"
       [(Tuple) (take! c) (skip! c '|{|)
                `(tuple-type ,@(separated c '|,| (lambda (c) (let ([n (ref-id c)]) `(tuple-type-elt ,n ,(type-specifier c)))) '|}|))]
       ;; choice-type : /"Choice" /"<" type-specifier (/"," type-specifier)* /">"
       [(Choice) (take! c) (skip! c '<) `(choice-type ,@(separated c '|,| type-specifier '>))]
       [else (named-type c)])))
;; type-argument : /"<" type-specifier /">"
(define (type-argument c)
  (skip! c '<)
  (begin0 (type-specifier c) (skip! c '>)))
;; named-type : qualified-id | "Code" | "Concept"
(define (named-type c)
  (cond [(at? c '(Code Concept)) `(named-type ,(take! c))]
        [(at? c identifier-kinds) `(named-type ,(qualified-id c))]
        [else (refuse c)]))

;; ---- the precedence cascade ---------------------------------------------------------------------
;; expr : implies-expr | implies-open
(define (expr c)
  (define-values (d _open?) (implies-level c))
  `(expr ,d))

;; level : Cursor Symbol Symbol (listof Symbol) (Cursor -> Reading) -> Reading
;; tag : operand (@op operand)*   and   tag-open : (operand @op)* operand-open
(define (level c tag open-tag ops operand)
  (let loop ([items '()])                  ; operands and operators read so far, last first
    (define-values (d open?) (operand c))
    (cond
      [open? (when (at? c ops) (refuse c))  ; an open term ends its level (grammar.rkt)
             (values (cons open-tag (reverse (cons d items))) #t)]
      [(at? c ops)
       (define op (take! c))
       (loop (list* op d items))]
      [else (values (cons tag (reverse (cons d items))) #f)])))

(define (implies-level c) (level c 'implies-expr 'implies-open '(implies) or-level))
(define (or-level c) (level c 'or-expr 'or-open '(or xor) and-level))
(define (and-level c) (level c 'and-expr 'and-open '(and) membership-level))
(define (membership-level c) (level c 'membership-expr 'membership-open '(in contains) equality-level))
(define (equality-level c) (level c 'equality-expr 'equality-open '(= != ~ !~) comparison-level))
(define (setop-level c) (level c 'setop-expr 'setop-open '(union intersect except) additive-level))
(define (additive-level c) (level c 'additive-expr 'additive-open '(+ - &) multiplicative-level))
(define (multiplicative-level c) (level c 'multiplicative-expr 'multiplicative-open '(* / div mod) power-level))
;; power-expr : type-expr (@power-op type-expr)*   power-open : (type-expr @power-op)* unary-open
(define (power-level c) (level c 'power-expr 'power-open '(^) type-level))

;; comparison-expr : setop-expr comp-tail*
;; comparison-open : setop-open | setop-expr comp-tail* comp-tail-open
;; comp-tail       : @comparison-op setop-expr | timing-rel | between-tail
;; comp-tail-open  : @comparison-op setop-open | timing-rel-open
(define (comparison-level c)
  (define-values (first open?) (setop-level c))
  (cond
    [open? (values `(comparison-open ,first) #t)]
    [else
     (let loop ([tails '()])                ; last first
       (define (operand-tail make-closed make-open)
         (define-values (d open?) (setop-level c))
         (if open?
             (begin (when (comp-tail-start? c) (refuse c))
                    (values `(comparison-open ,first ,@(reverse tails) ,(make-open d)) #t))
             (loop (cons (make-closed d) tails))))
       (cond
         [(at? c '(<= >= < >))
          (define op (take! c))
          (operand-tail (lambda (d) `(comp-tail ,op ,d)) (lambda (d) `(comp-tail-open ,op ,d)))]
         ;; between-tail : /"between" additive-expr /"and" additive-expr
         [(at? c 'between)
          (take! c)
          (define a (closed-additive c))
          (skip! c 'and)
          (define b (closed-additive c))
          (loop (cons `(comp-tail (between-tail ,a ,b)) tails))]
         [(timing-start? c)
          (define top (timing-op c))
          (operand-tail (lambda (d) `(comp-tail (timing-rel ,top ,d)))
                        (lambda (d) `(comp-tail-open (timing-rel-open ,top ,d))))]
         [else (values `(comparison-expr ,first ,@(reverse tails)) #f)]))]))
;; comp-tail-start? : Cursor -> Boolean   a comparison tail begins here
(define (comp-tail-start? c) (or (at? c '(<= >= < > between)) (timing-start? c)))

;; ---- timing phrases -----------------------------------------------------------------------------
(define timing-words '(starts ends occurs same properly includes during included within meets overlaps
                       on before after NUMBER |less than| |more than|))
;; timing-start? : Cursor -> Boolean   a timing-op begins here (`in`/`contains` only with a
;; precision: `A in day of B`; without one they are membership)
(define (timing-start? c)
  (define k (peek-kind c))
  (cond [(memq k '(in contains)) (precision-ahead? c 1)]
        [else (and k (memq k timing-words) #t)]))
;; precision-ahead? : Cursor Nat -> Boolean   a precision and `of` stand `ahead` places on
(define (precision-ahead? c ahead)
  (and (identifier-kind? (peek-kind c ahead)) (eq? (peek-kind c (add1 ahead)) 'of)))

;; timing-op : the grammar's fifteen forms, read by their first words:
;;   timing-lead? "same" prec? same-tail timing-trail?
;;   "properly"? "includes" prec-of? timing-trail?
;;   timing-lead? "properly"? "during" prec-of?
;;   timing-lead? "properly"? "included" /"in" prec-of?
;;   timing-lead? quantity-offset? temporal-rel prec-of? timing-trail?
;;   timing-lead? "properly"? "within" quantity /"of" timing-trail?
;;   "meets" ("before"|"after")? prec-of? | "overlaps" ("before"|"after")? prec-of?
;;   "starts" prec-of? | "ends" prec-of? | "in" prec-of | "contains" prec-of
(define (timing-op c)
  `(timing-op
    ,@(case (peek-kind c)
        [(in contains) (let ([w (take! c)]) (list w (prec-of c)))]
        [(meets overlaps)
         (define w (take! c))
         (define side (optional (at? c '(before after)) (lambda () (take! c))))
         `(,w ,@side ,@(prec-of? c))]
        [(includes) (let ([w (take! c)]) `(,w ,@(prec-of? c) ,@(timing-trail? c)))]
        [(properly)
         (if (eq? (peek-kind c 1) 'includes)
             (let* ([p (take! c)] [w (take! c)]) `(,p ,w ,@(prec-of? c) ,@(timing-trail? c)))
             (led-timing c '()))]
        [(starts ends)
         (define (led) (let ([lead `(timing-lead ,(take! c))]) (led-timing c (list lead))))
         (define (alone) (let ([w (take! c)]) `(,w ,@(prec-of? c))))
         (case (peek-kind c 1)
           ;; `A starts 3 days before B`: a lead and an offset; `A starts 3 days`: starts, of 3 days
           [(NUMBER) (either c led alone)]
           [(same properly during included within on before after |less than| |more than|) (led)]
           [else (alone)])]
        [(occurs) (let ([lead `(timing-lead ,(take! c))]) (led-timing c (list lead)))]
        [else (led-timing c '())])))
;; led-timing : Cursor (listof Datum) -> (listof Datum)   the forms that may follow a timing-lead
(define (led-timing c lead)
  (case (peek-kind c)
    [(same)
     (define w (take! c))
     ;; prec? : `as` is a precision's name too (`same as as B`), when `as` or `or` follows it
     (define prec (optional (if (at? c 'as) (memq (peek-kind c 1) '(as or)) (at? c identifier-kinds))
                            (lambda () `(prec ,(identifier c)))))
     ;; same-tail : /"as" | /"or" "before" | /"or" "after"
     (define tail (cond [(at? c 'as) (take! c) '(same-tail)]
                        [(at? c 'or) (take! c) (if (at? c '(before after)) `(same-tail ,(take! c)) (refuse c))]
                        [else (refuse c)]))
     `(,@lead ,w ,@prec ,tail ,@(timing-trail? c))]
    [(properly)
     (define p (take! c))
     (unless (at? c '(during included within)) (refuse c))
     `(,@lead ,p ,@(led-timing c '()))]
    [(during) (let ([w (take! c)]) `(,@lead ,w ,@(prec-of? c)))]
    [(included) (let ([w (take! c)]) (skip! c 'in) `(,@lead ,w ,@(prec-of? c)))]
    [(within)
     (define w (take! c))
     (define q (quantity c))
     (skip! c 'of)
     `(,@lead ,w ,q ,@(timing-trail? c))]
    [else
     ;; quantity-offset : quantity offset-qual? | excl-qual quantity
     (define offset
       (case (peek-kind c)
         [(NUMBER)
          (define q (quantity c))
          (list `(quantity-offset ,q ,@(optional (at? c '(|or more| |or less|)) (lambda () `(offset-qual ,(take! c))))))]
         [(|less than| |more than|)
          (define x (take! c))
          (list `(quantity-offset (excl-qual ,x) ,(quantity c)))]
         [else '()]))
     (define rel (temporal-rel c))
     `(,@lead ,@offset ,@rel ,@(prec-of? c) ,@(timing-trail? c))]))
;; temporal-rel (spliced) : "on" /"or" "before" | "on" /"or" "after" | "before" | "after"
;;                        | "before" /"or" "on" | "after" /"or" "on"
(define (temporal-rel c)
  (case (peek-kind c)
    [(on) (define on (take! c)) (skip! c 'or)
          (if (at? c '(before after)) (list on (take! c)) (refuse c))]
    [(before after)
     (define w (take! c))
     (cond [(and (at? c 'or) (eq? (peek-kind c 1) 'on)) (take! c) (list w (take! c))]
           [else (when (at? c 'or) (note! c 1))       ; `before or` wants its `on`
                 (list w)])]
    [else (refuse c)]))
;; prec-of? : (prec-of (prec identifier)) when a precision and `of` are next
(define (prec-of? c) (optional (precision-ahead? c 0) (lambda () (prec-of c))))
;; prec-of : prec /"of"   prec : identifier
(define (prec-of c)
  (define p `(prec ,(identifier c)))
  (skip! c 'of)
  `(prec-of ,p))
;; timing-trail? : (timing-trail "start"|"end") — not when `of` follows (`start of B` is the operand)
(define (timing-trail? c)
  (optional (and (at? c '(start end)) (not (eq? (peek-kind c 1) 'of))) (lambda () `(timing-trail ,(take! c)))))

;; ---- type operators and the unary level ---------------------------------------------------------
;; type-expr : unary-expr | cast-expr | convert-expr | unary-expr type-op-tail+
;; An open unary goes up as it is (power-open's last operand is a unary-open).
(define (type-level c)
  (case (peek-kind c)
    ;; cast-expr : /"cast" unary-expr /"as" type-specifier
    [(cast) (take! c)
            (define u (closed-unary c))
            (skip! c 'as)
            (values `(type-expr (cast-expr ,u ,(type-specifier c))) #f)]
    ;; convert-expr : /"convert" unary-expr /"to" type-specifier | /"convert" unary-expr /"to" STRING
    [(convert) (take! c)
               (define u (closed-unary c))
               (skip! c 'to)
               (values `(type-expr (convert-expr ,u ,(if (at? c 'STRING) (take! c) (type-specifier c)))) #f)]
    [else
     (define-values (u open?) (unary-level c))
     (if open?
         (values u #t)
         (values `(type-expr ,u ,@(let loop () (if (at? c '(is as)) (let ([t (type-op-tail c)]) (cons t (loop))) '())))
                 #f))]))
;; type-op-tail : @type-op type-specifier | "is" "null" | "is" "not" "null" | "is" BOOL | "is" "not" BOOL
(define (type-op-tail c)
  (define op (take! c))
  `(type-op-tail
    ,op
    ,@(cond
        [(and (equal? op "is") (at? c '(null BOOL))) (list (take! c))]
        [(and (equal? op "is") (at? c 'not))
         (define n (take! c))
         (if (at? c '(null BOOL)) (list n (take! c)) (refuse c))]
        [else (list (type-specifier c))])))

;; unary-expr : @unary-op unary-expr | interval-prefix | duration-of | component-from | postfix-expr
;;            | bare-query | duration-between | difference-between | minmax | code-selector
;; unary-open : query | if-expr | @unary-op unary-open | interval-prefix-open
(define (unary-level c)
  (case (peek-kind c)
    [(+ - not exists)
     (define op (take! c))
     (define-values (d open?) (unary-level c))
     (values (list (if open? 'unary-open 'unary-expr) op d) open?)]
    ;; interval-prefix : "start" /"of" unary-expr | … | "point" /"from" unary-expr | …
    [(start end width predecessor successor) (prefixed c 'of)]
    [(point singleton) (prefixed c 'from)]
    ;; "collapse" unary-expr (/"per" unary-expr)? | "expand" …
    [(collapse expand)
     (define w (take! c))
     (define u (closed-unary c))
     (define per (optional (at? c 'per) (lambda () (take! c) (closed-unary c))))
     (values `(unary-expr (interval-prefix ,w ,u ,@per)) #f)]
    [(distinct flatten) (set-operator c)]
    ;; duration-of : /"duration" /"in" identifier /"of" unary-expr
    ;; duration-between : /"duration" /"in" identifier /"between" additive-expr /"and" additive-expr
    [(duration)
     (take! c) (skip! c 'in)
     (define unit (identifier c))
     (case (peek-kind c)
       [(of) (take! c) (values `(unary-expr (duration-of ,unit ,(closed-unary c))) #f)]
       [(between) (values `(unary-expr ,(between c 'duration-between unit)) #f)]
       [else (refuse c)])]
    ;; difference-between : /"difference" /"in" identifier /"between" additive-expr /"and" additive-expr
    [(difference)
     (take! c) (skip! c 'in)
     (define unit (identifier c))
     (unless (at? c 'between) (refuse c))
     (values `(unary-expr ,(between c 'difference-between unit)) #f)]
    ;; if-expr : /"if" expr /"then" expr /"else" expr — open; the else part ends where its context does
    [(if)
     (when (cursor-closed? c) (refuse c))
     (take! c)
     (define test (enclosed c (lambda () (expr c))))
     (skip! c 'then)
     (define then (enclosed c (lambda () (expr c))))
     (skip! c 'else)
     (values `(unary-open (if-expr ,test ,then ,(expr c))) #t)]
    ;; query : /"from" source-clause (/"," source-clause)* query-tail?
    [(from)
     (when (cursor-closed? c) (refuse c))
     (take! c)
     (define sources
       (let loop ([acc (list (source-clause c))])
         (cond [(and (at? c '|,|) (from-comma? c))   ; another source, or the next element
                (take! c) (loop (cons (source-clause c) acc))]
               [else (reverse acc)])))
     (define tail (cond [(not (tail-start? c)) '()]
                        [(cursor-tail? c) (either c (lambda () (list (query-tail c))) (lambda () '()))]
                        [else (list (query-tail c))]))
     (values `(unary-open (query ,@sources ,@tail)) #t)]
    ;; minmax : "minimum" type-specifier | "maximum" type-specifier
    [(minimum maximum) (let ([w (take! c)]) (values `(unary-expr (minmax ,w ,(type-specifier c))) #f))]
    [(Code) (if (eq? (peek-kind c 1) 'STRING)
                (values `(unary-expr ,(code-selector c)) #f)
                (postfix-or-query c))]
    ;; component-from : identifier /"from" unary-expr
    [(IDENTIFIER as is in contains code concept)
     (if (eq? (peek-kind c 1) 'from)
         (let ([p (identifier c)]) (take! c) (values `(unary-expr (component-from ,p ,(closed-unary c))) #f))
         (postfix-or-query c))]
    [else (postfix-or-query c)]))
;; prefixed : Cursor Symbol -> Reading   "kw" /word unary-expr
(define (prefixed c word)
  (define w (take! c))
  (skip! c word)
  (values `(unary-expr (interval-prefix ,w ,(closed-unary c))) #f))
;; between : Cursor Symbol Datum -> Datum   … /"between" additive-expr /"and" unary-expr
;; The last operand is one term: an operator after it (`… and B is null`, `… and B * 2`) applies
;; to the whole.
(define (between c tag unit)
  (skip! c 'between)
  (define a (closed-additive c))
  (skip! c 'and)
  `(,tag ,unit ,a ,(closed-unary c)))

;; set-operator : Cursor -> Reading   "distinct"/"flatten" and what it applies to:
;;   interval-prefix      : "distinct" unary-expr          (a query of sources alone among them)
;;   interval-prefix-open : "distinct" query
;;   postfix-expr         : aliased-set-op postfix-tail+   aliased-set-op : ("distinct" | "flatten") source-clause
;; The last only reads a source and its alias with `.f()` or `[i]` after, where the others stop.
(define (set-operator c)
  (define w (take! c))
  (define (aliased)
    (define s (source-clause c))
    (unless (at? c '(|.| |[|)) (refuse c))
    (define-values (p _source) (postfix-tails c `(aliased-set-op ,w ,s) #f))
    (values `(unary-expr ,p) #f))
  (define (applied)
    ;; only a query itself may be open here (`distinct not Q q where …` is no form)
    (define-values (u open?)
      (if (or (at? c '(from |(| |[|)) (at? c identifier-kinds))
          (unary-level c)
          (values (closed-unary c) #f)))
    (if open?
        (values `(unary-open (interval-prefix-open ,w ,(cadr u))) #t)
        (values `(unary-expr (interval-prefix ,w ,u)) #f)))
  (if (or (at? c '(|(| |[|)) (at? c identifier-kinds))
      (either c applied aliased)
      (applied)))

;; ---- queries ------------------------------------------------------------------------------------
;; postfix-or-query : Cursor -> Reading   a postfix-expr; when an alias follows a source, the
;; source clause it begins — a bare-query (closed) or, with a tail, a query (open)
(define (postfix-or-query c)
  (define-values (p source) (postfix-expr c))
  (if (and source (at? c 'IDENTIFIER))
      (aliased-source c source)
      (values `(unary-expr ,p) #f)))
;; aliased-source : Cursor Datum -> Reading   a source, its alias next: the query it begins. A
;; clause after the alias is this query's when the text reads that way, else an enclosing query's.
(define (aliased-source c source)
  (define clause `(source-clause ,source (alias ,(take! c))))
  (define (bare) (values `(unary-expr (bare-query ,clause)) #f))
  (define (full) (values `(unary-open (query ,clause ,(query-tail c))) #t))
  (cond [(not (tail-start? c)) (bare)]
        [(cursor-closed? c) (bare)]
        [(cursor-tail? c) (either c full bare)]
        [else (full)]))
;; source-clause : query-source alias
(define (source-clause c)
  (define s (query-source c))
  `(source-clause ,s (alias ,(expect! c 'IDENTIFIER))))
;; query-source : /"(" expr /")" | retrieve | member | qualified-source
;; qualified-source : identifier (/"." @ref-id)+
(define (query-source c)
  (case (peek-kind c)
    [(|(|) `(query-source ,(parenthesized c))]
    [(|[|) `(query-source ,(retrieve c))]
    [else
     (define first (identifier c))
     (define rest (dotted-ref-ids c))
     (if (null? rest) `(query-source (member ,first)) `(query-source (qualified-source ,first ,@rest)))]))
;; tail-start? : Cursor -> Boolean   a query-tail begins here
(define (tail-start? c) (at? c '(let with without where return aggregate sort)))

;; query-tail : Cursor -> Datum   a query's clauses, the first one next. The grammar's five
;; alternatives are one sequence: let-clause* inclusion-clause* where-clause? return-or-agg?
;; sort-clause?, not empty. After the first, a clause an enclosing query could read too is this
;; query's when the text reads that way.
(define (query-tail c)
  (define outer? (cursor-tail? c))
  (define comma (cursor-comma c))
  ;; reads? : (listof Symbol) Boolean -> Boolean   a clause beginning with one of these is next
  ;; and this query reads it
  (define (reads? kinds first?)
    (and (at? c kinds) (or first? (not outer?) (either c (lambda () #t) (lambda () #f)))))
  (define (clauses kinds first? read)
    (let loop ([first? first?]) (if (reads? kinds first?) (let ([d (read)]) (cons d (loop #f))) '())))
  (define lets (clauses '(let) #t (lambda () (let-clause c comma))))
  (define inclusions (clauses '(with without) (null? lets) (lambda () (inclusion-clause c comma))))
  (define none? (and (null? lets) (null? inclusions)))
  (define where (optional (reads? '(where) none?)
                          (lambda () (take! c) `(where-clause ,(in-clause c comma (lambda () (expr c)))))))
  (define none2? (and none? (null? where)))
  (define roa (optional (reads? '(return aggregate) none2?)
                        (lambda () `(return-or-agg ,(return-or-aggregate c comma)))))
  (define sort (optional (reads? '(sort) (and none2? (null? roa))) (lambda () (sort-clause c comma))))
  `(query-tail ,@lets ,@inclusions ,@where ,@roa ,@sort))
;; let-clause : /"let" let-item (/"," let-item)*    let-item : identifier /":" expr
;; A comma and `name:` after an item: this clause's next item; inside a tuple (or an enclosing
;; let clause) the tuple's element when the text does not read that way.
(define (let-clause c comma)
  (skip! c 'let)
  (define (item)
    (define n (identifier c))
    (skip! c ':)
    `(let-item ,n ,(in-clause c 'keyed (lambda () (expr c)))))
  (define (another?)
    (define keyed-next? (and (identifier-kind? (peek-kind c 1)) (eq? (peek-kind c 2) ':)))
    (case comma
      [(#f) #t]
      [(list) keyed-next?]
      [else (and keyed-next? (either c (lambda () #t) (lambda () #f)))]))
  (let loop ([acc (list (item))])
    (cond [(and (at? c '|,|) (another?)) (take! c) (loop (cons (item) acc))]
          [else `(let-clause ,@(reverse acc))])))
;; inclusion-clause : with-clause | without-clause
;; with-clause : /"with" source-clause /"such that" expr   (without-clause the same)
(define (inclusion-clause c comma)
  (define tag (if (eq? (peek-kind c) 'with) 'with-clause 'without-clause))
  (take! c)
  (define s (source-clause c))
  (skip! c '|such that|)
  `(inclusion-clause (,tag ,s ,(in-clause c comma (lambda () (expr c))))))
;; return-or-agg : return-clause | aggregate-clause
;; return-clause : /"return" return-mod? expr
;; aggregate-clause : /"aggregate" return-mod? identifier starting-clause? /":" expr
(define (return-or-aggregate c comma)
  (case (peek-kind c)
    [(return)
     (take! c)
     ;; `return distinct X`: the modifier; Distinct of X when the text does not read that way
     ;; (`return distinct (xs) x.f()`)
     (define m (cond [(at? c 'all) (list `(return-mod ,(take! c)))]
                     [(at? c 'distinct) (either c (lambda () (list `(return-mod ,(take! c)))) (lambda () '()))]
                     [else '()]))
     `(return-clause ,@m ,(in-clause c comma (lambda () (expr c))))]
    [else
     (take! c)
     (define m (optional (at? c '(all distinct)) (lambda () `(return-mod ,(take! c)))))
     (define n (identifier c))
     (define s (optional (at? c 'starting) (lambda () (take! c) `(starting-clause ,(enclosed c (lambda () (expr c)))))))
     (skip! c ':)
     `(aggregate-clause ,@m ,n ,@s ,(in-clause c comma (lambda () (expr c))))]))
;; sort-clause : /"sort" sort-dir | /"sort" /"by" sort-item (/"," sort-item)*
;; sort-item : unary-expr sort-dir?
;; A comma after an item: this clause's next item first; inside brackets the enclosing list's
;; when the text does not read that way.
(define sort-dirs '(asc ascending desc descending))
(define (sort-clause c comma)
  (skip! c 'sort)
  (cond
    [(at? c sort-dirs) `(sort-clause (sort-dir ,(take! c)))]
    [else
     (skip! c 'by)
     (define (item)
       (define u (closed-unary c))
       `(sort-item ,u ,@(optional (at? c sort-dirs) (lambda () `(sort-dir ,(take! c))))))
     (let loop ([acc (list (item))])
       (cond [(and (at? c '|,|) (or (not comma) (either c (lambda () #t) (lambda () #f))))
              (take! c) (loop (cons (item) acc))]
             [else `(sort-clause ,@(reverse acc))]))]))
;; from-comma? : Cursor -> Boolean   at a comma after a `from` query's source: whether the next
;; source is the query's (first) or what follows is the enclosing list's
(define (from-comma? c)
  (or (not (cursor-comma c)) (either c (lambda () #t) (lambda () #f))))

;; ---- postfix expressions and primaries ----------------------------------------------------------
;; postfix-expr : Cursor -> (values Datum Datum|#f)   (postfix-expr primary postfix-tail*), and the
;; query-source it can begin when an alias follows it: query-source : /"(" expr /")" | retrieve
;; | member | qualified-source, where qualified-source : identifier (/"." @ref-id)+
(define (postfix-expr c)
  (cond
    ;; aliased-set-op postfix-tail+   (where a postfix-expr alone stands: a retrieve's context
    ;; and terminology)
    [(at? c '(distinct flatten))
     (define w (take! c))
     (define s (source-clause c))
     (unless (at? c '(|.| |[|)) (refuse c))
     (postfix-tails c `(aliased-set-op ,w ,s) #f)]
    [else
     (define-values (prim kind) (primary c))
     (postfix-tails c prim kind)]))
;; postfix-tails : Cursor Datum Symbol|#f -> (values Datum Datum|#f)   the tails after a primary
;; postfix-tail : invocation | indexer     invocation : /"." (dot-call | dot-member)
;; dot-call : @ref-id /"(" arg-list? /")"   dot-member : @ref-id    indexer : /"[" expr /"]"
(define (postfix-tails c prim kind)
  (define-values (tails dotted)                ; dotted: the ref-ids when every tail is a member
    (let loop ([tails '()] [dotted '()])
      (case (peek-kind c)
        [(|.|)
         (take! c)
         (define r (ref-id c))
         (if (at? c '|(|)
             (let ([args (arguments c)])
               (loop (cons `(postfix-tail (invocation (dot-call ,r ,@args))) tails) #f))
             (loop (cons `(postfix-tail (invocation (dot-member ,r))) tails) (and dotted (cons r dotted))))]
        [(|[|)
         (define i (settled c (lambda ()
                                (take! c)
                                (begin0 (enclosed c (lambda () (expr c))) (skip! c '|]|)))))
         (loop (cons `(postfix-tail (indexer ,i)) tails) #f)]
        [else (values (reverse tails) (and dotted (reverse dotted)))])))
  (values `(postfix-expr ,prim ,@tails)
          (cond [(null? tails) (case kind
                                 [(paren retrieve member) `(query-source ,(cadr prim))]
                                 [else #f])]
                [(and dotted (eq? kind 'member)) `(query-source (qualified-source ,(cadr (cadr prim)) ,@dotted))]
                [else #f])))
;; arguments : Cursor -> (listof Datum)   /"(" arg-list? /")"   arg-list : expr (/"," expr)*
(define (arguments c)
  (settled c
    (lambda ()
      (skip! c '|(|)
      (cond [(at? c '|)|) (take! c) '()]
            [else (list `(arg-list ,@(listed c (lambda () (separated c '|,| expr '|)|)))))]))))
;; parenthesized : Cursor -> Datum   /"(" expr /")"
(define (parenthesized c)
  (settled c
    (lambda ()
      (skip! c '|(|)
      (begin0 (enclosed c (lambda () (expr c))) (skip! c '|)|)))))

;; primary : Cursor -> (values Datum Symbol|#f)   (primary …) and what it is, when it can be a
;; query source: 'paren, 'retrieve, 'member
(define (primary c)
  (define (just d) (values `(primary ,d) #f))
  (case (peek-kind c)
    [(NUMBER) (just (number-literal c))]
    [(LONGNUMBER STRING BOOL DATE DATETIME TIME null) (just `(literal ,(take! c)))]
    [(|(|) (values `(primary ,(parenthesized c)) 'paren)]
    [(|[|) (values `(primary ,(retrieve c)) 'retrieve)]
    [(|{|) (just (braced c))]
    ;; interval-selector : /"Interval" interval-open expr /"," expr interval-close
    [(Interval)
     (just
      (settled c
        (lambda ()
          (take! c)
          (define open (if (at? c '(|[| |(|)) `(interval-open ,(take! c)) (refuse c)))
          (define low (listed c (lambda () (expr c))))
          (skip! c '|,|)
          (define high (enclosed c (lambda () (expr c))))
          (define close (if (at? c '(|]| |)|)) `(interval-close ,(take! c)) (refuse c)))
          `(interval-selector ,open ,low ,high ,close))))]
    ;; typed-list-selector : /"List" type-arg? /"{" list-body? /"}"
    [(List)
     (take! c)
     (define arg (optional (at? c '<) (lambda () `(type-arg ,(type-argument c)))))
     (just `(typed-list-selector ,@arg ,@(settled c (lambda () (skip! c '|{|) (list-body? c)))))]
    ;; typed-tuple-selector : /"Tuple" /"{" tuple-body? /"}"
    [(Tuple) (take! c) (just `(typed-tuple-selector ,@(settled c (lambda () (skip! c '|{|) (tuple-body? c)))))]
    ;; instance-selector : "Code" /"{" tuple-body? /"}"   (a code selector is a unary-expr)
    [(Code)
     (unless (eq? (peek-kind c 1) '|{|) (refuse c 1))
     (let ([w (take! c)]) (just `(instance-selector ,w ,@(settled c (lambda () (take! c) (tuple-body? c))))))]
    [(Concept) (just (concept-primary c))]
    [(case) (just (case-expr c))]
    [(IDENTIFIER as is in contains code concept) (name-primary c)]
    [else (refuse c)]))

;; number-literal : literal : ratio | quantity …   ratio : quantity /":" quantity
;; (a colon and a number after a quantity: the ratio first — `aggregate R starting 1 : 2` is not one)
(define (number-literal c)
  (define q (quantity c))
  (define (ratio) (take! c) `(literal (ratio ,q ,(quantity c))))
  (cond [(and (at? c ':) (eq? (peek-kind c 1) 'NUMBER)) (either c ratio (lambda () `(literal ,q)))]
        [else (when (at? c ':) (note! c 1))          ; a ratio wants a number after its colon
              `(literal ,q)]))
;; quantity : NUMBER unit?   unit : IDENTIFIER | STRING
(define (quantity c)
  (define n (expect! c 'NUMBER))
  (if (at? c '(IDENTIFIER STRING)) `(quantity ,n (unit ,(take! c))) `(quantity ,n)))

;; name-primary : function-call | instance-selector (a qualified-id and `{`) | member
(define (name-primary c)
  (cond
    ;; function-call : identifier /"(" arg-list? /")"
    [(eq? (peek-kind c 1) '|(|)
     (define n (identifier c))
     (values `(primary (function-call ,n ,@(arguments c))) #f)]
    [(instance-ahead? c)
     (define q (qualified-id c))
     (values `(primary (instance-selector ,q ,@(settled c (lambda () (skip! c '|{|) (tuple-body? c))))) #f)]
    [else (values `(primary (member ,(identifier c))) 'member)]))
;; instance-ahead? : Cursor -> Boolean   a name, (. ref-id)*, then `{`
(define (instance-ahead? c)
  (let loop ([k 1])
    (case (peek-kind c k)
      [(|{|) #t]
      [(|.|) (and (ref-id-kind? (peek-kind c (add1 k))) (loop (+ k 2)))]
      [else #f])))

;; braced : /"{" braced-body? /"}" | /"{" ":" /"}"     braced-body : tuple-body | list-body
(define (braced c)
  (settled c
    (lambda ()
      (skip! c '|{|)
      (cond
        [(at? c '|}|) (take! c) '(braced)]
        [(and (at? c ':) (eq? (peek-kind c 1) '|}|)) (let ([colon (take! c)]) (take! c) `(braced ,colon))]
        [(tuple-ahead? c) `(braced (braced-body ,@(tuple-body? c)))]
        [else
         ;; `{ :` wants its `}`, and a name that could be a tuple element's its `:`
         (when (or (at? c ':) (ref-id-kind? (peek-kind c))) (note! c 1))
         `(braced (braced-body ,@(list-body? c)))]))))
;; tuple-ahead? : Cursor -> Boolean   a tuple element (a name and `:`) is next
(define (tuple-ahead? c) (and (ref-id-kind? (peek-kind c)) (eq? (peek-kind c 1) ':)))
;; list-body? : Cursor -> (listof Datum)   list-body : expr (/"," expr)*, then the closing `}`
(define (list-body? c)
  (cond [(at? c '|}|) (take! c) '()]
        [else (list `(list-body ,@(listed c (lambda () (separated c '|,| expr '|}|)))))]))
;; tuple-body? : Cursor -> (listof Datum)   tuple-body : tuple-element (/"," tuple-element)*, then `}`
;; tuple-element : @ref-id /":" expr
(define (tuple-body? c)
  (cond [(at? c '|}|) (take! c) '()]
        [else (list `(tuple-body ,@(keyed c (lambda () (separated c '|,| tuple-element '|}|)))))]))
(define (tuple-element c)
  (define n (ref-id c))
  (skip! c ':)
  `(tuple-element ,n ,(expr c)))

;; code-selector : /"Code" STRING /"from" term-ref display-clause?
(define (code-selector c)
  (skip! c 'Code)
  (define code (expect! c 'STRING))
  (skip! c 'from)
  (define system (term-ref c))
  `(code-selector ,code ,system ,@(display-clause? c)))
;; concept-primary : concept-selector | instance-selector "Concept"
;; concept-selector : /"Concept" /"{" code-selector (/"," code-selector)* /"}" display-clause?
(define (concept-primary c)
  (unless (eq? (peek-kind c 1) '|{|) (refuse c 1))
  (cond
    [(and (eq? (peek-kind c 2) 'Code) (eq? (peek-kind c 3) 'STRING))
     (define codes (settled c (lambda () (take! c) (take! c)
                                (separated c '|,| code-selector '|}|))))
     `(concept-selector ,@codes ,@(display-clause? c))]
    [else (let ([w (take! c)]) `(instance-selector ,w ,@(settled c (lambda () (take! c) (tuple-body? c)))))]))

;; case-expr : /"case" expr? case-item+ case-else? /"end"
;; case-item : /"when" expr /"then" expr      case-else : /"else" expr
(define (case-expr c)
  (settled c
    (lambda ()
      (skip! c 'case)
      (enclosed c
        (lambda ()
          (define comparand (optional (not (at? c 'when)) (lambda () (expr c))))
          (define items (let loop () (if (at? c 'when)
                                         (let* ([_ (take! c)] [w (expr c)] [_t (skip! c 'then)] [t (expr c)])
                                           (cons `(case-item ,w ,t) (loop)))
                                         '())))
          (when (null? items) (refuse c))
          (define els (optional (at? c 'else) (lambda () (take! c) `(case-else ,(expr c)))))
          (skip! c 'end)
          `(case-expr ,@comparand ,@items ,@els))))))

;; retrieve : /"[" retrieve-context? named-type (/":" retrieve-filter)? /"]"
;; retrieve-context : postfix-expr /"->"
;; retrieve-filter  : code-path code-comparator terminology | terminology
(define (retrieve c)
  (settled c
    (lambda ()
      (skip! c '|[|)
      (enclosed c
        (lambda ()
          (define (with-context) (define-values (p _s) (postfix-expr c)) (skip! c '->) (list `(retrieve-context ,p)))
          (define (without) '())
          (define context (if (arrow-ahead? c) (either c with-context without) (either c without with-context)))
          (define type (named-type c))
          (define filter (optional (at? c ':) (lambda () (take! c) (retrieve-filter c))))
          (skip! c '|]|)
          `(retrieve ,@context ,type ,@filter))))))
;; arrow-ahead? : Cursor -> Boolean   a `->` comes before this retrieve's `:` or `]`
(define (arrow-ahead? c)
  (let loop ([k 0] [depth 0])
    (case (peek-kind c k)
      [(#f) #f]
      [(->) (zero? depth)]
      [(|(| |[| |{|) (loop (add1 k) (add1 depth))]
      [(|)| |]| |}|) (and (positive? depth) (loop (add1 k) (sub1 depth)))]
      [(:) (and (positive? depth) (loop (add1 k) depth))]
      [else (loop (add1 k) depth)])))
(define (retrieve-filter c)
  `(retrieve-filter
    ,@(if (code-path-ahead? c)
          (let* ([path `(code-path ,(ref-id c) ,@(dotted-ref-ids c))]
                 [cmp `(code-comparator ,(take! c))])
            (list path cmp (terminology c)))
          (list (terminology c)))))
;; code-path-ahead? : Cursor -> Boolean   @ref-id (/"." @ref-id)* then "in" | "=" | "~"
;; (where a path ends without its comparator, that token is noted: the path wanted one there)
(define (code-path-ahead? c)
  (and (ref-id-kind? (peek-kind c))
       (let loop ([k 1])
         (case (peek-kind c k)
           [(in = ~) #t]
           [(|.|) (cond [(ref-id-kind? (peek-kind c (add1 k))) (loop (+ k 2))]
                        [else (note! c (add1 k)) #f])]
           [else (note! c k) #f]))))
;; terminology : postfix-expr
(define (terminology c)
  (define-values (p _s) (postfix-expr c))
  `(terminology ,p))

(module+ test
  (require rackunit (only-in brag/support token srcloc-token? srcloc-token-token token-struct-skip?)
           (only-in "lexer.rkt" tokenize))
  ;; tokens by hand: (type . value) pairs
  (define (toks . kvs) (for/list ([kv (in-list kvs)]) (token (car kv) (cdr kv))))
  (define (id s) (cons 'IDENTIFIER (string->symbol s)))
  (define (kw s) (cons (string->symbol s) s))
  (define (num s) (cons 'NUMBER s))
  ;; the cascade around one literal, as the grammar writes it
  (define (closed-lit q)
    `(expr (implies-expr (or-expr (and-expr (membership-expr (equality-expr (comparison-expr (setop-expr (additive-expr (multiplicative-expr (power-expr (type-expr (unary-expr (postfix-expr (primary (literal ,q)))))))))))))))))
  (check-equal? (descend-library (toks (kw "define") (id "X") (kw ":") (num "1")))
                `(cql-library (definition (statement-def (expression-def (identifier X) ,(closed-lit '(quantity "1")))))))
  (check-equal? (descend-library (toks (kw "define") (id "X") (kw ":") (num "5") (id "days")))
                `(cql-library (definition (statement-def (expression-def (identifier X) ,(closed-lit '(quantity "5" (unit days))))))))
  ;; a header and a using
  (check-equal? (descend-library (toks (kw "library") (id "L") (kw "version") (cons 'STRING "1") (kw "using") (id "FHIR")))
                '(cql-library (library-header (qualified-id (identifier L)) (version-spec "1"))
                              (definition (using-def (qualified-id (identifier FHIR))))))
  ;; no tokens: a library of nothing
  (check-equal? (descend-library '()) '(cql-library))

  ;; from text: the body of `define X: …`, the cascade's one-child wrappers left out
  (define (lexed text)
    (define next (tokenize (open-input-string (string-append "define X: " text))))
    (let loop () (define t (next)) (if (void? t) '() (cons t (loop)))))
  (define (real ts) (for*/list ([t (in-list ts)] [k (in-value (if (srcloc-token? t) (srcloc-token-token t) t))]
                                #:unless (token-struct-skip? k)) k))
  (define wrappers '(expr implies-expr or-expr and-expr membership-expr equality-expr comparison-expr setop-expr
                     additive-expr multiplicative-expr power-expr type-expr unary-expr postfix-expr primary literal
                     implies-open or-open and-open membership-open equality-open comparison-open setop-open
                     additive-open multiplicative-open power-open unary-open))
  (define (compact d)
    (cond [(and (pair? d) (memq (car d) wrappers) (= (length d) 2)) (compact (cadr d))]
          [(pair? d) (cons (car d) (map compact (cdr d)))]
          [else d]))
  (define (D text)
    (define r (descend-library (real (lexed text))))
    (if (refused? r)
        (refused (- (refused-at r) 3))        ; counted in the expression's own tokens
        (compact (caddr (cadr (cadr (cadr r)))))))
  (define (src name alias) `(source-clause (query-source (member (identifier ,name))) (alias ,alias)))

  ;; what is no CQL is refused at the first token no CQL text could hold there; the number of
  ;; tokens when the text ends too soon
  (for ([text+at (in-list '(("1 +" 2) ("1 + * 2" 2) ("(1" 2) ("1)" 1) ("" 0) ("a b c" 2) ("{ 1, 2" 4)
                            ("X x where" 3) ("[A.b(1)]" 7) ("[a b]" 2) ("from X.y(1) z" 4) ("A same day B" 3)
                            ("X between Y and B b where p" 6) ("start of from A a" 2)
                            ("Code 1" 1) ("Concept 1" 1) ("case 1 end" 2) ("Interval 1" 1) ("X x let m: 1, 5" 7)
                            ("{ k: X x let m: 1, 5 }" 10) ("from A a + 1" 3) ("A occurs B" 2) ("A starts 1 day or" 5)
                            ("X x sort by a in b" 5) ("a.1" 2) ("minimum 1" 1) ("X is not 1" 3)
                            ;; `1 2` could go on: `1 2 days before X`
                            ("1 2" 2)
                            ;; a keyword is no unit and no alias
                            ("5 in" 2) ("5 is" 2) ("X in" 2) ("X code" 2)
                            ;; what a reading not taken wanted: a ratio's number, a tuple element's
                            ;; colon, `before or on`, a code path's comparator, a source's tail
                            ("1 :" 2) ("{ library" 2) ("{ : 1" 2) ("A before or B" 3) ("[A: minimum]" 4)
                            ("[distinct" 2) ("X x return distinct" 4)
                            ;; the operand after `between … and` is one term
                            ("cast duration in days between A and B + 1 as T" 8)))])
    (check-equal? (D (car text+at)) (refused (cadr text+at)) (car text+at)))

  ;; the readings stated at the top of this file
  ;; a clause after a query at the end of an enclosing query's clause is the inner query's …
  (check-equal? (D "A a where exists B b return 1")
                `(query ,(src 'A 'a)
                        (query-tail (where-clause (unary-open "exists" (query ,(src 'B 'b) (query-tail (return-or-agg (return-clause (quantity "1"))))))))))
  ;; … and the enclosing query's when the inner one cannot hold it, or is closed by brackets
  (check-equal? (D "A a where B b return 1 return 2")
                `(query ,(src 'A 'a) (query-tail (where-clause (query ,(src 'B 'b) (query-tail (return-or-agg (return-clause (quantity "1"))))))
                                                 (return-or-agg (return-clause (quantity "2"))))))
  (check-equal? (D "A a where (B b) return 1")
                `(query ,(src 'A 'a) (query-tail (where-clause (bare-query ,(src 'B 'b)))
                                                 (return-or-agg (return-clause (quantity "1"))))))
  (check-equal? (D "A a where B b sort asc")
                `(query ,(src 'A 'a) (query-tail (where-clause (query ,(src 'B 'b) (query-tail (sort-clause (sort-dir "asc"))))))))
  ;; commas: the clause's next item when the text reads that way, else the brackets' next element
  (check-equal? (D "{ a: X x let m: 1, b: 2 }")
                `(braced (braced-body (tuple-body (tuple-element (identifier a)
                                                                 (query ,(src 'X 'x) (query-tail (let-clause (let-item (identifier m) (quantity "1"))
                                                                                                             (let-item (identifier b) (quantity "2"))))))))))
  (check-equal? (D "{ a: X x let m: 1, b: 2, 3 }") (refused 14))
  (check-equal? (D "{ X x sort by a, b }")
                `(braced (braced-body (list-body (query ,(src 'X 'x) (query-tail (sort-clause (sort-item (member (identifier a)))
                                                                                              (sort-item (member (identifier b))))))))))
  (check-equal? (D "{ X x sort by a, b + 1 }")
                `(braced (braced-body (list-body (query ,(src 'X 'x) (query-tail (sort-clause (sort-item (member (identifier a))))))
                                                 (additive-expr (member (identifier b)) "+" (quantity "1"))))))
  (check-equal? (D "F(from X x, Y y where p)")
                `(function-call (identifier F) (arg-list (query ,(src 'X 'x) ,(src 'Y 'y) (query-tail (where-clause (member (identifier p))))))))
  (check-equal? (D "F(from X x, Y)")
                `(function-call (identifier F) (arg-list (query ,(src 'X 'x)) (member (identifier Y)))))
  ;; `return distinct`: the modifier
  (check-equal? (D "X x return distinct y")
                `(query ,(src 'X 'x) (query-tail (return-or-agg (return-clause (return-mod "distinct") (member (identifier y)))))))
  ;; `distinct` and a source with its alias: the operator over the query; with `.f` or `[i]`
  ;; after the alias, the aliased form
  (check-equal? (D "distinct X x") `(interval-prefix "distinct" (bare-query ,(src 'X 'x))))
  (check-equal? (D "distinct X x.y")
                `(postfix-expr (aliased-set-op "distinct" ,(src 'X 'x)) (postfix-tail (invocation (dot-member (identifier y))))))
  (check-equal? (D "[distinct A a.b -> T]")
                `(retrieve (retrieve-context (postfix-expr (aliased-set-op "distinct" ,(src 'A 'a))
                                                           (postfix-tail (invocation (dot-member (identifier b))))))
                           (named-type (qualified-id (identifier T)))))
  ;; `starts`/`ends` before a quantity: a lead and an offset when a relation follows
  (check-equal? (D "A ends 1 hour before B")
                '(comparison-expr (member (identifier A))
                                  (comp-tail (timing-rel (timing-op (timing-lead "ends") (quantity-offset (quantity "1" (unit hour))) "before")
                                                         (member (identifier B))))))
  (check-equal? (D "A starts 1 hour")
                '(comparison-expr (member (identifier A)) (comp-tail (timing-rel (timing-op "starts") (quantity "1" (unit hour))))))
  ;; a ratio, and a colon that is an aggregate's
  (check-equal? (D "1 : 2") '(ratio (quantity "1") (quantity "2")))
  (check-equal? (D "X x aggregate R starting 1 : 2")
                `(query ,(src 'X 'x) (query-tail (return-or-agg (aggregate-clause (identifier R) (starting-clause (quantity "1")) (quantity "2"))))))
  ;; the forms the grammar reads one way
  (check-equal? (D "duration in days between A and B + 1")
                '(additive-expr (duration-between (identifier days) (member (identifier A)) (member (identifier B))) "+" (quantity "1")))
  (check-equal? (D "minimum System.Decimal")
                '(minmax "minimum" (type-specifier (named-type (qualified-id (identifier System) (identifier Decimal))))))
  (check-equal? (D "Code '1' from A.B") '(code-selector "1" (term-ref (identifier A) (identifier B))))
  (check-equal? (D "Code '1' from A.B display 'd'") '(code-selector "1" (term-ref (identifier A) (identifier B)) (display-clause "d")))
  (check-equal? (D "5 in X") '(membership-expr (quantity "5") "in" (member (identifier X))))
  (check-equal? (D "X in - 1") '(membership-expr (member (identifier X)) "in" (unary-expr "-" (quantity "1"))))
  (check-equal? (D "in + is") '(additive-expr (member (identifier "in")) "+" (member (identifier "is"))))
  (check-equal? (D "5 days") '(quantity "5" (unit days)))
  ;; a text with many choices and a mistake after them all is refused, in bounded time
  (define many-choices (string-append (apply string-append (for/list ([_ 40]) "A a where B b return ")) "1 return 2 return 3 )"))
  (define t1 (current-inexact-milliseconds))
  (check-equal? (D many-choices) (refused 245))
  (check-true (< (- (current-inexact-milliseconds) t1) 2000))
  ;; with fewer returns allowed, the same answer for a text that needs few
  (parameterize ([current-returns 2])
    (check-equal? (D "A a where B b return 1 return 2 return 3") (refused 9))
    (check-true (pair? (D "{ X x sort by a, b + 1 }"))))
  ;; a long list is read in time linear in its length
  (define long (string-append "{ " (apply string-append (for/list ([k 20000]) (format "{ a: ~a, b: 'x' }, " k))) "0 }"))
  (define long-tokens (real (lexed long)))
  (define t0 (current-inexact-milliseconds))
  (check-true (pair? (descend-library long-tokens)))
  (check-true (< (- (current-inexact-milliseconds) t0) 2000)))
