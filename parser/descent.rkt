#lang racket/base

;;; descent.rkt — THE PARSER of CQL: tokens -> the grammar's tree, by recursive descent, written
;;; by hand.
;;;
;;; The grammar it reads is HL7's cql.g4 as HL7 posts it, CQL 2.0.0 (tests/vendor/grammar; what of
;;; 2.0's trial-use content is not read, and the 1.3 `timezone` that is, grammar.rkt's head says),
;;; published here as a brag grammar
;;; (grammar.rkt, a port of it). Neither is what runs: this module is, a function to a rule, each
;;; headed by the rule as grammar.rkt writes it. It answers the very datum brag's
;;; `parse-to-datum` would (rule names as heads, `/` cuts left out, `@` splices spliced), so the
;;; lowering (ast.rkt) reads it unchanged. Two tests hold it:
;;;   tests/descent-test.rkt  the parser brag builds from grammar.rkt gives the tree this one
;;;                           gives, or refuses at the token this one refuses at;
;;;   tests/antlr-test.rkt    the parser ANTLR generates from cql.g4 itself reads the texts this
;;;                           one reads, refuses the token this one refuses, and nests the same.
;;;
;;; For a text that is no CQL it answers WHICH TOKEN it refuses: the first that no CQL text could
;;; hold where it stands (the number of tokens: the text ends where more is needed).
;;;
;;; How it reads. Nearly every choice is decided by the next token or two, and is taken at once.
;;; Where cql.g4 is not decided so, ANTLR takes the first alternative with which the text can be
;;; read to its end; this parser does the same: it CHOOSES and can come back (`either`). It reads
;;; on with the first reading, and when the text cannot be finished that way it returns to the
;;; latest such choice and reads on with the other. The token refused is the farthest one any
;;; reading reached. The closing bracket of a bracketed form settles the choices made inside it
;;; (`settled`): what follows a bracket does not depend on how its inside was read. A choice
;;; decided by looking ahead still says what the reading not taken wanted (`note!`). One parse
;;; returns to a choice at most `current-returns` times (10,000).
;;;
;;; The choices, each with the reading taken first:
;;;   - a dotted name after `minimum`, `maximum`, `convert … to`, `is`, `as` and `cast … as`: the
;;;     type's whole name (`minimum A.B`; cql.g4's `(qualifier '.')*` reads on), and a member
;;;     after it otherwise — decided by the next tokens, no going back;
;;;   - after `Code '…' from` in a term, a dot and an identifier: the code system's library and
;;;     name (`Code '1' from L.CS`); a dot and anything else: a member of the selector
;;;     (`Code '1' from CS.code`: the name is an identifier in cql.g4, `code` a keyword);
;;;   - the names a retrieve begins with: a context's (`[P -> T]`) or a type's, read a name at a
;;;     time and refused at the first token neither could hold (`context-ahead?`);
;;;   - a `.name` and `(` after the type of `is`, `as` or `cast`: the type's name (it is refused
;;;     at the `(`), a function called on an open term otherwise (`flatten X is A.f()`);
;;;   - a query clause (let with without where return aggregate sort) after a query that sits at
;;;     the end of an enclosing query's clause: the INNER query's (`[A] a where exists [B] b
;;;     return 1`: the return is B's);
;;;   - a comma after a let item, a `sort by` item or a query source, inside brackets: that
;;;     clause's next item (`{ X x sort by a, b }`: two sort items; `{ A a, B b }`: one query
;;;     of two sources), the brackets' next element otherwise;
;;;   - `return distinct X`: the return's modifier;
;;;   - `starts`/`ends` before a quantity (`A ends 1 hour before B`): the phrase with an offset;
;;;   - `start`/`end` after a timing phrase (`A before start B`): the phrase's own word, the
;;;     operand's first otherwise (`A before start of B`, `A before start`);
;;;   - an `and` after an open term in the first operand of `between`: the open term's
;;;     (`X between if a then b else c and d and E`), the between's own otherwise;
;;;   - `as` in the operand of `cast`: the operand's (`cast X as T as U`), the cast's otherwise;
;;;   - `per` after a nested expand or collapse: the inner one's;
;;;   - a parameter's type that is a keyword a definition could begin with (`parameter P code`);
;;;   - in a retrieve, a path and a comparator before the terminology (`[T: a in b]`), an
;;;     expression otherwise (`[T: a in day of b]`).
;;; grammar.rkt reads those texts two ways (brag's parser takes whichever of its attempts ends
;;; first, and at `return distinct X x [0]` keeps the reading that ends the return first and
;;; refuses the text); tests/descent-test.rkt counts them and holds this parser's tree to the
;;; grammar's rules there, and tests/antlr-test.rkt holds it to ANTLR's. No definition of the
;;; libraries the repository holds goes back to a choice at all (`current-returns` 0 reads each
;;; the same); the generated texts of the tests need at most five.
;;;
;;; A Token is lexer.rkt's `tok`; only its type decides what is read, and its value is what the
;;; datum holds. A Datum is brag's parse-to-datum shape: (rule-name child …), children datums or
;;; token values. A Refused is (refused at). A Reading is (values Datum Edge): a datum and how
;;; it ends (grammar.rkt says why it matters) —
;;;   'term         closed, and it ends in a term: an operator of expressionTerm that followed
;;;                 was read into it
;;;   'sealed       closed, and it does not end in a term (`X is null`, `[A]`, `X x`, `cast X as
;;;                 T`, a query ending in a sort direction)
;;;   'open         the grammar's -open forms: it ends with an if-then-else, distinct/flatten or
;;;                 expand/collapse, or with a query's clause
;;;   'open-sealed  open, and it ends with a query's clause whose expression is sealed
;;;   'sealed-term  (an expressionTerm's operand) it ends with a sealed open term, and an
;;;                 operator of a lower level follows
;;; An open term whose last expression is sealed, with an operator of expressionTerm after it,
;;; is the grammar's `sealed-open`: the operator is applied to it (`(flatten X is null).f()`),
;;; and its expression is written as the grammar's -sealed forms (`seal`).
;;;
;;; A Cursor holds the tokens, the index of the next one, the bracket that closes each one that
;;; opens, where it is read (below), the farthest token refused, and the choices that can still
;;; be returned to. Reading advances it by mutation, local to one parse:
;;;   tail? : an enclosing query, with no bracket between, could read a clause that follows
;;;   comma : what a comma would separate in the enclosing brackets — #f (nothing), 'list
;;;           (elements, arguments: expressions) or 'keyed (tuple elements, an enclosing let
;;;           clause's items: `name: expression`)
;;;   and?  : an enclosing `between`, with no bracket between, waits for its `and`
;;;   as?   : an enclosing `cast` waits for its `as`
;;;   per?  : an enclosing expand or collapse could read a `per` that follows

(require racket/contract
         (only-in racket/list last drop-right)
         (only-in "lexer.rkt" tok-type tok-val))

(provide
 (struct-out refused)
 (contract-out
  ;; descend-library : (listof Token) -> Datum | Refused   (cql-library …), or where it stops
  [descend-library (-> list? (or/c pair? refused?))]
  [current-returns (parameter/c exact-nonnegative-integer?)]))

(struct refused (at) #:transparent)

(struct cursor (tokens n closers [i #:mutable] [tail? #:mutable] [comma #:mutable]
                       [and? #:mutable] [as? #:mutable] [per? #:mutable]
                       [far #:mutable] [trail #:mutable] [returns #:mutable] give-up))
;; A Choice is (choice k state other): the continuation that takes a reading (a thunk), the
;; cursor's place and context when it was made, and the reading not yet tried
(struct choice (k state other))

;; current-returns : how many times one parse may return to a choice. A text with many choices
;; and a mistake after them all has a reading for every combination: past this many the text is
;; refused where the farthest reading stopped (about a tenth of a second at the worst). No text
;; of the corpora needs a hundred (tests/descent-test.rkt reads them so).
(define current-returns (make-parameter 10000))

;; ---- the cursor ---------------------------------------------------------------------------------
;; peek-kind : Cursor [Nat] -> Symbol|#f   the type of the token `ahead` places on
(define (peek-kind c [ahead 0])
  (define j (+ (cursor-i c) ahead))
  (and (< j (cursor-n c)) (tok-type (vector-ref (cursor-tokens c) j))))
;; take! : Cursor -> Any   reads one token, its value; refuses the end of the text
(define (take! c)
  (define i (cursor-i c))
  (unless (< i (cursor-n c)) (refuse c))
  (set-cursor-i! c (add1 i))
  (tok-val (vector-ref (cursor-tokens c) i)))
;; at? : Cursor (listof Symbol)|Symbol -> Boolean   the next token is of one of these types
(define (at? c kinds)
  (define k (peek-kind c))
  (and k (if (symbol? kinds) (eq? k kinds) (memq k kinds)) #t))
;; expect! : Cursor Symbol -> Any   reads a token of this type, its value; else refuses it
(define (expect! c k) (if (eq? (peek-kind c) k) (take! c) (refuse c)))
;; skip! : Cursor Symbol -> Void   reads a token of this type (a `/` cut: not in the datum)
(define (skip! c k) (void (expect! c k)))
;; closer : Cursor Nat -> Nat|#f   where the bracket `ahead` places on closes (how far ahead)
(define (closer c ahead)
  (define j (+ (cursor-i c) ahead))
  (define e (and (< j (cursor-n c)) (vector-ref (cursor-closers c) j)))
  (and e (- e (cursor-i c))))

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
     (set-cursor-and?! c (vector-ref s 3))
     (set-cursor-as?! c (vector-ref s 4))
     (set-cursor-per?! c (vector-ref s 5))
     ((choice-k ch) (choice-other ch))]))
;; note! : Cursor Natural -> Void   a reading not taken would have refused the token `ahead` of
;; here: it is remembered as the farthest refusal when it is
(define (note! c ahead)
  (define at (min (cursor-n c) (+ (cursor-i c) ahead)))
  (when (> at (cursor-far c)) (set-cursor-far! c at)))
;; either : Cursor (-> X) (-> X) -> X   the first reading; the second when the text cannot be
;; finished with the first
(define (either c first second)
  (define state (vector (cursor-i c) (cursor-tail? c) (cursor-comma c) (cursor-and? c) (cursor-as? c) (cursor-per? c)))
  ((call/cc
    (lambda (k)
      (set-cursor-trail! c (cons (choice k state second) (cursor-trail c)))
      first))))
;; yes-first : Cursor -> Boolean   #t, and #f when the text cannot be finished so
(define (yes-first c) (either c (lambda () #t) (lambda () #f)))
;; settled : Cursor (-> X) -> X   reads a bracketed form (its closing bracket included): the
;; choices made inside it are not returned to afterwards
(define (settled c read)
  (define mark (cursor-trail c))
  (begin0 (read) (set-cursor-trail! c mark)))

;; ---- where a thing is read --------------------------------------------------------------------------
;; in-context : Cursor Boolean Comma Boolean Boolean Boolean (-> X) -> X   reads with the context
;; set, then restores it
(define (in-context c tail? comma and? as? per? read)
  (define t (cursor-tail? c)) (define m (cursor-comma c))
  (define a (cursor-and? c)) (define s (cursor-as? c)) (define p (cursor-per? c))
  (set-cursor-tail?! c tail?) (set-cursor-comma! c comma)
  (set-cursor-and?! c and?) (set-cursor-as?! c as?) (set-cursor-per?! c per?)
  (call-with-values read
    (lambda results
      (set-cursor-tail?! c t) (set-cursor-comma! c m)
      (set-cursor-and?! c a) (set-cursor-as?! c s) (set-cursor-per?! c p)
      (apply values results))))
;; enclosed : inside brackets or before a closing keyword: nothing outside can continue after
;; what is read
(define (enclosed c read) (in-context c #f #f #f #f #f read))
;; listed : an element of a comma-separated list inside brackets
(define (listed c read) (in-context c #f 'list #f #f #f read))
;; keyed : the value of a tuple element inside braces
(define (keyed c read) (in-context c #f 'keyed #f #f #f read))
;; in-clause : the expression of a query's clause: the query could read a clause after it
(define (in-clause c comma read) (in-context c #t comma (cursor-and? c) (cursor-as? c) (cursor-per? c) read))
;; before-and, before-as, before-per : an operand its form's own keyword ends
(define (before-and c read) (in-context c (cursor-tail? c) (cursor-comma c) #t (cursor-as? c) (cursor-per? c) read))
(define (before-as c read) (in-context c #f #f #f #t #f read))
(define (before-per c read) (in-context c (cursor-tail? c) (cursor-comma c) (cursor-and? c) (cursor-as? c) #t read))

;; optional : Boolean (-> Datum) -> (listof Datum)   the datum when the condition holds, else none
(define (optional present? read) (if present? (list (read)) '()))

;; ---- names --------------------------------------------------------------------------------------
;; kw-id : cql.g4's keywordIdentifier — the keywords that may be used as names
(define kw-id-kinds
  '(asc ascending bind by called code codesystem codesystems concept contains context conversion date default
    define desc descending display div end ends except explicit extends fluent function identifier implicit
    implies include includes intersect key label library meets mod |or after| |or before| |or less| |or more|
    overlaps parameter path predecessor primary private public related retrievable start starting starts
    successor time timezone timezoneoffset type union using valueset version where width xor))
;; fn-kw : cql.g4's functionIdentifier, less the keywordIdentifiers — a function may be named so
(define fn-kw-kinds
  '(after aggregate all and as before between case cast Code collapse Concept convert day days difference
    distinct duration during else exists expand BOOL flatten from hour hours if in |included in| Interval is
    let List maximum millisecond milliseconds minimum minute minutes month months not null occurs of or ordered
    per point properly return same singleton second seconds sort |such that| then to Tuple week weeks when with
    within without year years))
(define precision-kinds '(year month week day hour minute second millisecond))
(define plural-kinds '(years months weeks days hours minutes seconds milliseconds))
(define kw-id-table (for/hasheq ([k (in-list kw-id-kinds)]) (values k #t)))
(define fn-kw-table (for/hasheq ([k (in-list fn-kw-kinds)]) (values k #t)))
(define (kw-id-kind? k) (and k (hash-ref kw-id-table k #f)))
(define (ref-id-kind? k) (or (eq? k 'IDENTIFIER) (kw-id-kind? k)))
(define (fn-id-kind? k) (or (ref-id-kind? k) (and k (hash-ref fn-kw-table k #f))))
(define (type-name-kind? k) (or (ref-id-kind? k) (eq? k 'Code) (eq? k 'Concept)))

;; identifier : IDENTIFIER
(define (identifier c) (if (at? c 'IDENTIFIER) `(identifier ,(take! c)) (refuse c)))
;; ref-id : Cursor -> Datum   @ref-id : identifier | kw-id
(define (ref-id c)
  (cond [(at? c 'IDENTIFIER) `(identifier ,(take! c))]
        [(kw-id-kind? (peek-kind c)) `(kw-id ,(take! c))]
        [else (refuse c)]))
;; fn-id : Cursor -> Datum   @fn-id : identifier | kw-id | fn-kw
(define (fn-id c)
  (cond [(ref-id-kind? (peek-kind c)) (ref-id c)]
        [(fn-id-kind? (peek-kind c)) `(fn-kw ,(take! c))]
        [else (refuse c)]))
;; type-name : Cursor -> Datum   @type-name : identifier | kw-id | type-kw
(define (type-name c)
  (cond [(ref-id-kind? (peek-kind c)) (ref-id c)]
        [(at? c '(Code Concept)) `(type-kw ,(take! c))]
        [else (refuse c)]))
;; qualified-id : identifier (/"." identifier)*
(define (qualified-id c)
  (let loop ([acc (list (identifier c))])
    (cond [(at? c '|.|) (take! c) (loop (cons (identifier c) acc))]
          [else `(qualified-id ,@(reverse acc))])))
;; dotted-ref-ids : Cursor -> (listof Datum)   ref-id (/"." ref-id)*
(define (dotted-ref-ids c)
  (let loop ([acc (list (ref-id c))])
    (cond [(at? c '|.|) (take! c) (loop (cons (ref-id c) acc))]
          [else (reverse acc)])))
;; precision : "year" | … ; plural : "years" | …
(define (precision c) (if (at? c precision-kinds) `(precision ,(take! c)) (refuse c)))
(define (plural c) (if (at? c plural-kinds) `(plural ,(take! c)) (refuse c)))

;; ---- the library --------------------------------------------------------------------------------
;; closers-of : (vectorof Token) -> (vectorof Nat|#f)   for each opening bracket, where it closes
(define (closers-of v)
  (define n (vector-length v))
  (define out (make-vector n #f))
  (let loop ([i 0] [open '()])
    (when (< i n)
      (case (tok-type (vector-ref v i))
        [(|(| |[| |{|) (loop (add1 i) (cons i open))]
        [(|)| |]| |}|) (cond [(pair? open) (vector-set! out (car open) i) (loop (add1 i) (cdr open))]
                              [else (loop (add1 i) open)])]
        [else (loop (add1 i) open)])))
  out)

;; cql-library : library-header? definition*
(define (descend-library tokens)
  (let/ec give-up
    (define v (list->vector tokens))
    (define c (cursor v (vector-length v) (closers-of v) 0 #f #f #f #f #f 0 '() (current-returns) give-up))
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
;; (a keyword that is a name after the parameter's: its type, or the start of what follows)
(define (parameter-def c access)
  (skip! c 'parameter)
  (define n (identifier c))
  (define t (cond [(kw-id-kind? (peek-kind c)) (either c (lambda () (list (type-specifier c))) (lambda () '()))]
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
;; concept-def : access-modifier? /"concept" identifier /":" /"{" (term-ref (/"," term-ref)*)? /"}" display-clause?
(define (concept-def c access)
  (skip! c 'concept)
  (define n (identifier c))
  (skip! c ':) (skip! c '|{|)
  (define trs (if (at? c '|}|) (begin (take! c) '()) (separated c '|,| term-ref '|}|)))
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
;; function-def   : /"define" access-modifier? fluent? /"function" fn-id /"(" operand-list? /")"
;;                  returns-spec? /":" func-body
(define (statement-def c)
  (skip! c 'define)
  (define access (optional (at? c '(public private)) (lambda () `(access-modifier ,(take! c)))))
  (cond
    [(at? c '(fluent function))
     (define fluent (optional (at? c 'fluent) (lambda () `(fluent ,(take! c)))))
     (skip! c 'function)
     (define n (fn-id c))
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
;; operand : ref-id type-specifier
(define (operand c)
  (define n (ref-id c))
  `(operand ,n ,(type-specifier c)))

;; ---- type specifiers ----------------------------------------------------------------------------
;; type-start? : Cursor -> Boolean   a type specifier begins here
(define (type-start? c) (or (type-name-kind? (peek-kind c)) (at? c '(Interval List Tuple Choice))))
;; type-specifier : named-type | list-type | interval-type | tuple-type | choice-type
(define (type-specifier c [term? #f])
  `(type-specifier
    ,(case (peek-kind c)
       [(Interval) (take! c) `(interval-type ,(type-argument c))]
       [(List) (take! c) `(list-type ,(type-argument c))]
       ;; tuple-type : /"Tuple" /"{" (tuple-type-elt (/"," tuple-type-elt)*)? /"}"
       [(Tuple) (take! c) (skip! c '|{|)
                `(tuple-type ,@(if (at? c '|}|)
                                   (begin (take! c) '())
                                   (separated c '|,| (lambda (c) (let ([n (ref-id c)]) `(tuple-type-elt ,n ,(type-specifier c)))) '|}|)))]
       ;; choice-type : /"Choice" /"<" type-specifier (/"," type-specifier)* /">"
       [(Choice) (take! c) (skip! c '<) `(choice-type ,@(separated c '|,| type-specifier '>))]
       [else (named-type c term?)])))
;; type-argument : /"<" type-specifier /">"
(define (type-argument c)
  (skip! c '<)
  (begin0 (type-specifier c) (skip! c '>)))
;; named-type : (identifier /".")* type-name
;; A last name with `(` after it is no part of the type. Where the type ends a term (`minimum T`,
;; `convert X to T`: term? is #t) it is a function called on the term: `minimum A.b.f()` is
;; `(minimum A.b).f()`. After `is`, `as` and `cast … as` (term? is 'try) it is read as the type's
;; first, which is refused at the `(`; then as a call, which an open term around may take.
(define (named-type c [term? #f])
  (let loop ([acc '()])
    (define more? (and (at? c 'IDENTIFIER) (eq? (peek-kind c 1) '|.|) (type-name-kind? (peek-kind c 2))))
    (define call? (and more? (eq? (peek-kind c 3) '|(|)))
    ;; a qualifier's dot with no name after it that a type or (after a term) a call could have
    (define dangling? (and (at? c 'IDENTIFIER) (eq? (peek-kind c 1) '|.|) (not (type-name-kind? (peek-kind c 2)))
                           (not (and term? (fn-id-kind? (peek-kind c 2))))))
    (cond [dangling? (take! c) (take! c) (refuse c)]
          [(and more? (or (not call?) (not term?) (and (eq? term? 'try) (yes-first c))))
           (define q (identifier c))
           (take! c)
           (loop (cons q acc))]
          [else `(named-type ,@(reverse acc) ,(type-name c))])))

;; ---- expression: the precedence cascade ---------------------------------------------------------
;; expr : implies-expr | implies-open
(define (expr c)
  (define-values (d _edge) (implies-level c))
  `(expr ,d))
;; expr/edge : Cursor -> Reading   an expr, and how it ends
(define (expr/edge c)
  (define-values (d edge) (implies-level c))
  (values `(expr ,d) edge))
;; open? : Edge -> Boolean      sealed? : Edge -> Boolean
(define (open? edge) (and (memq edge '(open open-sealed)) #t))
(define (sealed? edge) (and (memq edge '(sealed open-sealed)) #t))

;; level : Cursor Symbol Symbol (listof Symbol) (Cursor -> Reading) [(Cursor -> Boolean)] -> Reading
;; tag : operand (@op operand)*   and   tag-open : (operand @op)* operand-open
;; (`takes?`: whether an operator that is next is this level's)
(define (level c tag open-tag ops operand [takes? #f])
  (let loop ([items '()])                  ; operands and operators read so far, last first
    (define-values (d edge) (operand c))
    (cond
      [(open? edge) (values (cons open-tag (reverse (cons d items))) edge)]
      [(and (at? c ops) (or (not takes?) (takes? c)))
       (define op (take! c))
       (loop (list* op d items))]
      [else (values (cons tag (reverse (cons d items))) edge)])))

(define (implies-level c) (level c 'implies-expr 'implies-open '(implies) or-level))
(define (or-level c) (level c 'or-expr 'or-open '(or xor) and-level))
;; an `and` that an enclosing between waits for: this level's when the text reads that way
(define (and-level c)
  (level c 'and-expr 'and-open '(and) membership-level (lambda (c) (or (not (cursor-and? c)) (yes-first c)))))
;; membership-expr : equality-expr (@membership-op prec-of? equality-expr)*
(define (membership-level c)
  (let loop ([items '()])
    (define-values (d edge) (equality-level c))
    (cond
      [(open? edge) (values (cons 'membership-open (reverse (cons d items))) edge)]
      [(at? c '(in contains))
       (define op (take! c))
       (loop (append (reverse (prec-of? c)) (list op d) items))]
      [else (values (cons 'membership-expr (reverse (cons d items))) edge)])))
(define (equality-level c) (level c 'equality-expr 'equality-open '(= != ~ !~) timing-level))
;; timing-expr : inequality-expr (timing-op inequality-expr)*
(define (timing-level c)
  (let loop ([items '()])
    (define-values (d edge) (inequality-level c))
    (cond
      [(open? edge) (values (cons 'timing-open (reverse (cons d items))) edge)]
      [(timing-start? c)
       (define top (timing-op c))
       (loop (list* top d items))]
      [else (values (cons 'timing-expr (reverse (cons d items))) edge)])))
(define (inequality-level c) (level c 'inequality-expr 'inequality-open '(<= >= < >) setop-level))
(define (setop-level c) (level c 'setop-expr 'setop-open '(\| union intersect except) between-level))

;; between-expr : prefix-expr (between-tail type-op-tail*)*
;; between-open : prefix-open | prefix-expr (between-tail type-op-tail*)* between-tail-open
;; between-tail : "properly"? /"between" additive-any /"and" additive-expr   (-open: additive-open)
(define (between-level c)
  (define-values (first edge) (prefix-level c))
  (cond
    [(open? edge) (values `(between-open ,first) edge)]
    [else
     (let loop ([parts '()])                ; last first
       (cond
         [(or (at? c 'between) (and (at? c 'properly) (eq? (peek-kind c 1) 'between)))
          (define properly (optional (at? c 'properly) (lambda () (take! c))))
          (define-values (a b b-open?) (between-operands c))
          (cond
            [b-open? (values `(between-open ,first ,@(reverse parts) (between-tail-open ,@properly ,a ,b)) 'open)]
            [else (loop (append (reverse (type-tails c)) (list `(between-tail ,@properly ,a ,b)) parts))])]
         ;; it ends as its first operand does, in a between's term, or in `is`/`as`
         [else (values `(between-expr ,first ,@(reverse parts))
                       (cond [(null? parts) edge]
                             [(eq? (car (car parts)) 'type-op-tail) 'sealed]
                             [else 'term]))]))]))
;; between-operands : Cursor -> (values Datum Datum Boolean)   /"between" additive-any /"and"
;; additive, and whether the second is open
(define (between-operands c)
  (skip! c 'between)
  (define-values (a _a-edge) (before-and c (lambda () (additive-level c))))
  (skip! c 'and)
  (define-values (b b-edge) (additive-level c))
  (values a b (eq? b-edge 'open)))

;; prefix-expr : @prefix-op prefix-expr | type-expr     prefix-open : @prefix-op prefix-open | simple-open
(define (prefix-level c)
  (cond
    [(at? c '(not exists))
     (define op (take! c))
     (define-values (d edge) (prefix-level c))
     (values (list (if (open? edge) 'prefix-open 'prefix-expr) op d) edge)]
    [else
     (define-values (d edge) (type-level c))
     (values (list (if (open? edge) 'prefix-open 'prefix-expr) d) edge)]))
;; type-expr : simple-expr type-op-tail*   (an open simple-expr goes up as it is)
(define (type-level c)
  (define-values (s edge) (simple-level c))
  (cond [(open? edge) (values s edge)]
        [else (define tails (type-tails c))
              (values `(type-expr ,s ,@tails) (if (null? tails) edge 'sealed))]))
;; type-tails : Cursor -> (listof Datum)   type-op-tail*
;; (an `as` that an enclosing cast waits for: a tail when the text reads that way)
(define (type-tails c)
  (cond [(or (at? c 'is) (and (at? c 'as) (or (not (cursor-as? c)) (yes-first c))))
         (define t (type-op-tail c))
         (cons t (type-tails c))]
        [else '()]))
;; type-op-tail : @type-op type-specifier | "is" "null" | "is" "not" "null" | "is" BOOL | "is" "not" BOOL
(define (type-op-tail c)
  (define is? (at? c 'is))
  (define op (take! c))
  `(type-op-tail
    ,op
    ,@(cond
        [(and is? (at? c '(null BOOL))) (list (take! c))]
        [(and is? (at? c 'not))
         (define n (take! c))
         (if (at? c '(null BOOL)) (list n (take! c)) (refuse c))]
        [else (list (type-specifier c 'try))])))

;; simple-expr : additive-expr | retrieve | bare-query | sorted-query | cast-expr
;;             | duration-between | difference-between
;; simple-open : additive-open | query | duration-between-open | difference-between-open
(define (simple-level c)
  (define (between-form tag open-tag unit)
    (define-values (a b b-open?) (between-operands c))
    (if b-open?
        (values `(simple-open (,open-tag ,unit ,a ,b)) 'open)
        (values `(simple-expr (,tag ,unit ,a ,b)) 'term)))
  (case (peek-kind c)
    ;; cast-expr : /"cast" expr /"as" type-specifier
    [(cast)
     (take! c)
     (define e (before-as c (lambda () (expr c))))
     (skip! c 'as)
     (values `(simple-expr (cast-expr ,e ,(type-specifier c 'try))) 'sealed)]
    [(from) (query c)]
    ;; duration-between : (/"duration" /"in")? plural /"between" additive-any /"and" additive-expr
    [(duration difference)
     (cond
       [(and (eq? (peek-kind c 1) 'in) (memq (peek-kind c 2) plural-kinds) (eq? (peek-kind c 3) 'between))
        (define difference? (at? c 'difference))
        (take! c) (take! c)
        (define unit (plural c))
        (if difference?
            (between-form 'difference-between 'difference-between-open unit)
            (between-form 'duration-between 'duration-between-open unit))]
       [else (term c)])]
    [(years months weeks days hours minutes seconds milliseconds)
     (define unit (plural c))
     (unless (at? c 'between) (refuse c))
     (between-form 'duration-between 'duration-between-open unit)]
    [(|[|)
     (cond [(source-ahead? c) (query c)]
           [else (values `(simple-expr ,(retrieve c)) 'sealed)])]
    [else (if (source-ahead? c) (query c) (term c))]))
;; term : Cursor -> Reading   an expressionTerm, as a simple-expr
(define (term c)
  (define-values (a edge) (additive-level c))
  (values (list (if (open? edge) 'simple-open 'simple-expr) a) edge))

;; ---- timing phrases -----------------------------------------------------------------------------
(define timing-words '(starts ends occurs same properly includes during |included in| within meets overlaps
                       |on or| before after NUMBER |less than| |more than|))
;; timing-start? : Cursor -> Boolean   a timing-op begins here
(define (timing-start? c) (at? c timing-words))
;; precision-of-ahead? : Cursor -> Boolean   a precision and `of` are next
(define (precision-of-ahead? c) (and (at? c precision-kinds) (eq? (peek-kind c 1) 'of)))

;; timing-op : the grammar's nine forms, read by their first words:
;;   timing-lead? "same" precision? same-tail timing-trail?
;;   "properly"? "includes" prec-of? timing-trail?
;;   timing-lead? "properly"? ("during" | "included in") prec-of?
;;   timing-lead? quantity-offset? temporal-rel prec-of? timing-trail?
;;   timing-lead? "properly"? "within" quantity /"of" timing-trail?
;;   "meets" ("before"|"after")? prec-of? | "overlaps" ("before"|"after")? prec-of?
;;   "starts" prec-of? | "ends" prec-of?
(define (timing-op c)
  `(timing-op
    ,@(case (peek-kind c)
        [(meets overlaps)
         (define w (take! c))
         (define side (optional (at? c '(before after)) (lambda () (take! c))))
         `(,w ,@side ,@(prec-of? c))]
        [(includes) (let* ([w (take! c)] [p (prec-of? c)]) `(,w ,@p ,@(timing-trail? c)))]
        [(properly)
         (if (eq? (peek-kind c 1) 'includes)
             (let* ([p (take! c)] [w (take! c)] [po (prec-of? c)]) `(,p ,w ,@po ,@(timing-trail? c)))
             (led-timing c '()))]
        [(starts ends)
         (define (led) (let ([lead `(timing-lead ,(take! c))]) (led-timing c (list lead))))
         (define (alone) (let ([w (take! c)]) `(,w ,@(prec-of? c))))
         (case (peek-kind c 1)
           ;; `A starts 3 days before B`: a lead and an offset; `A starts 3 days`: starts, of 3 days
           [(NUMBER) (either c led alone)]
           [(same properly during |included in| within |on or| before after |less than| |more than|) (led)]
           [else (alone)])]
        [(occurs) (let ([lead `(timing-lead ,(take! c))]) (led-timing c (list lead)))]
        [else (led-timing c '())])))
;; led-timing : Cursor (listof Datum) -> (listof Datum)   the forms that may follow a timing-lead
(define (led-timing c lead)
  (case (peek-kind c)
    [(same)
     (define w (take! c))
     (define prec (optional (at? c precision-kinds) (lambda () (precision c))))
     ;; same-tail : "or before" | "or after" | /"as"
     (define tail (cond [(at? c 'as) (take! c) '(same-tail)]
                        [(at? c '(|or before| |or after|)) `(same-tail ,(take! c))]
                        [else (refuse c)]))
     `(,@lead ,w ,@prec ,tail ,@(timing-trail? c))]
    [(properly)
     (define p (take! c))
     (unless (at? c '(during |included in| within)) (refuse c))
     `(,@lead ,p ,@(led-timing c '()))]
    [(during |included in|) (let ([w (take! c)]) `(,@lead ,w ,@(prec-of? c)))]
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
     (define po (prec-of? c))
     `(,@lead ,@offset ,@rel ,@po ,@(timing-trail? c))]))
;; temporal-rel (spliced) : "on or" "before" | "on or" "after" | "before" | "after"
;;                        | "before" "or on" | "after" "or on"
(define (temporal-rel c)
  (case (peek-kind c)
    [(|on or|) (define on (take! c))
               (if (at? c '(before after)) (list on (take! c)) (refuse c))]
    [(before after)
     (define w (take! c))
     (if (at? c '|or on|) (list w (take! c)) (list w))]
    [else (refuse c)]))
;; prec-of? : (prec-of (precision …)) when a precision and `of` are next
(define (prec-of? c)
  (optional (precision-of-ahead? c) (lambda () (let ([p (precision c)]) (skip! c 'of) `(prec-of ,p)))))
;; timing-trail? : (timing-trail "start"|"end") — the phrase's own word when the text reads that
;; way; not when `of` follows (`start of B` is the operand)
(define (timing-trail? c)
  (cond [(not (at? c '(start end))) '()]
        [(eq? (peek-kind c 1) 'of) '()]
        [else (either c (lambda () (list `(timing-trail ,(take! c)))) (lambda () '()))]))

;; ---- queries ------------------------------------------------------------------------------------
;; source-ahead? : Cursor [Nat] -> Boolean   a query source and its alias begin `ahead` places on:
;; retrieve | qualified-source | /"(" expr /")", then an IDENTIFIER
(define (source-ahead? c [ahead 0])
  (define k (peek-kind c ahead))
  (cond
    [(memq k '(|[| |(|))
     (define e (closer c ahead))
     (and e (eq? (peek-kind c (add1 e)) 'IDENTIFIER))]
    [(ref-id-kind? k)
     (let loop ([j (add1 ahead)])
       (case (peek-kind c j)
         [(IDENTIFIER) #t]
         [(|.|) (and (ref-id-kind? (peek-kind c (add1 j))) (loop (+ j 2)))]
         [else #f]))]
    [else #f]))
;; source-clause : query-source alias
(define (source-clause c)
  (define s (query-source c))
  `(source-clause ,s (alias ,(expect! c 'IDENTIFIER))))
;; query-source : retrieve | qualified-source | /"(" expr /")"
;; qualified-source : ref-id (/"." ref-id)*
(define (query-source c)
  (case (peek-kind c)
    [(|(|) `(query-source ,(parenthesized c))]
    [(|[|) `(query-source ,(retrieve c))]
    [else `(query-source (qualified-source ,@(dotted-ref-ids c)))]))
;; tail-start? : Cursor -> Boolean   a query's clause begins here
(define (tail-start? c) (at? c '(let with without where return aggregate sort)))

;; query        : sources query-tail      (open: its last clause ends in an expression)
;; sorted-query : sources sorted-tail     (closed: it ends in a direction or a closed sort item)
;; bare-query   : sources
;; sources      : /"from"? source-clause (/"," source-clause)*
;; A comma after a source: the next source when the text reads that way; inside brackets the
;; brackets' next element otherwise. A clause after the sources is this query's when the text
;; reads that way, else an enclosing query's.
(define (query c)
  (when (at? c 'from) (take! c))
  (define sources
    (let loop ([acc (list (source-clause c))])
      ;; where nothing else could take the comma a source follows it
      (cond [(and (at? c '|,|) (if (cursor-comma c) (and (source-ahead? c 1) (yes-first c)) #t))
             (take! c) (loop (cons (source-clause c) acc))]
            [else (reverse acc)])))
  (define (bare) (values `(simple-expr (bare-query ,@sources)) 'sealed))
  (define (full)
    (define-values (tail edge) (query-tail c))
    (if (open? edge)
        (values `(simple-open (query ,@sources ,tail)) edge)
        (values `(simple-expr (sorted-query ,@sources ,tail)) edge)))
  (cond [(not (tail-start? c)) (bare)]
        [(cursor-tail? c) (either c full bare)]
        [else (full)]))

;; query-tail : Cursor -> Reading   a query's clauses, the first one next:
;; let-clause? inclusion-clause* where-clause? return-or-agg? sort-clause?, not empty —
;; (query-tail …) and open (it ends in a clause's expression or an open sort item), or
;; (sorted-tail …) and closed. After the first, a clause an enclosing query could read too is
;; this query's when the text reads that way.
(define (query-tail c)
  (define outer? (cursor-tail? c))
  (define comma (cursor-comma c))
  (define last-edge (box 'term))           ; how the last clause's expression ended
  ;; reads? : (listof Symbol) Boolean -> Boolean   a clause beginning with one of these is next
  ;; and this query reads it
  (define (reads? kinds first?)
    (and (at? c kinds) (or first? (not outer?) (yes-first c))))
  (define lets (optional (reads? '(let) #t) (lambda () (let-clause c comma last-edge))))
  (define inclusions
    (let loop ([first? (null? lets)])
      (if (reads? '(with without) first?) (let ([d (inclusion-clause c comma last-edge)]) (cons d (loop #f))) '())))
  (define none? (and (null? lets) (null? inclusions)))
  (define where (optional (reads? '(where) none?)
                          (lambda () (take! c) `(where-clause ,(clause-expr c comma last-edge)))))
  (define none2? (and none? (null? where)))
  (define roa (optional (reads? '(return aggregate) none2?)
                        (lambda () `(return-or-agg ,(return-or-aggregate c comma last-edge)))))
  (define-values (sort edge)
    (if (reads? '(sort) (and none2? (null? roa)))
        (let-values ([(s edge) (sort-clause c comma)]) (values (list s) edge))
        (values '() (if (sealed? (unbox last-edge)) 'open-sealed 'open))))
  (values `(,(if (open? edge) 'query-tail 'sorted-tail) ,@lets ,@inclusions ,@where ,@roa ,@sort) edge))
;; clause-expr : Cursor Comma (boxof Edge) -> Datum   the expression of a query's clause; how it
;; ends is put in the box
(define (clause-expr c comma last-edge)
  (define-values (e edge) (in-clause c comma (lambda () (expr/edge c))))
  (set-box! last-edge edge)
  e)
;; let-clause : /"let" let-item (/"," let-item)*    let-item : identifier /":" expr
;; A comma and `name:` after an item: this clause's next item; inside a tuple (or an enclosing
;; let clause) the tuple's element when the text does not read that way.
(define (let-clause c comma last-edge)
  (skip! c 'let)
  (define (item)
    (define n (identifier c))
    (skip! c ':)
    `(let-item ,n ,(clause-expr c 'keyed last-edge)))
  (define (another?)
    (define keyed-next? (and (eq? (peek-kind c 1) 'IDENTIFIER) (eq? (peek-kind c 2) ':)))
    (case comma
      [(#f) #t]
      [(list) keyed-next?]
      [else (and keyed-next? (yes-first c))]))
  (let loop ([acc (list (item))])
    (cond [(and (at? c '|,|) (another?)) (take! c) (loop (cons (item) acc))]
          [else `(let-clause ,@(reverse acc))])))
;; inclusion-clause : with-clause | without-clause
;; with-clause : /"with" source-clause /"such that" expr   (without-clause the same)
(define (inclusion-clause c comma last-edge)
  (define tag (if (eq? (peek-kind c) 'with) 'with-clause 'without-clause))
  (take! c)
  (define s (source-clause c))
  (skip! c '|such that|)
  `(inclusion-clause (,tag ,s ,(clause-expr c comma last-edge))))
;; return-or-agg : return-clause | aggregate-clause
;; return-clause : /"return" return-mod? expr
;; aggregate-clause : /"aggregate" return-mod? identifier starting-clause? /":" expr
;; starting-clause : /"starting" (STRING | quantity | /"(" expr /")")
(define (return-or-aggregate c comma last-edge)
  (case (peek-kind c)
    [(return)
     (take! c)
     ;; `return distinct X`: the modifier; Distinct of X when the text does not read that way
     (define m (cond [(at? c 'all) (list `(return-mod ,(take! c)))]
                     [(at? c 'distinct) (either c (lambda () (list `(return-mod ,(take! c)))) (lambda () '()))]
                     [else '()]))
     `(return-clause ,@m ,(clause-expr c comma last-edge))]
    [else
     (take! c)
     (define m (optional (at? c '(all distinct)) (lambda () `(return-mod ,(take! c)))))
     (define n (identifier c))
     (define s (optional (at? c 'starting)
                         (lambda ()
                           (take! c)
                           `(starting-clause ,(case (peek-kind c)
                                                [(STRING) (take! c)]
                                                [(NUMBER) (quantity c)]
                                                [(|(|) (parenthesized c)]
                                                [else (refuse c)])))))
     (skip! c ':)
     `(aggregate-clause ,@m ,n ,@s ,(clause-expr c comma last-edge))]))
;; sort-clause-dir  : /"sort" sort-dir | /"sort" /"by" (sort-any /",")* sort-item-dir
;; sort-clause      : /"sort" /"by" (sort-any /",")* sort-item
;; sort-clause-open : /"sort" /"by" (sort-any /",")* sort-item-open
;; sort-item-dir : additive-any sort-dir   sort-item : additive-expr   sort-item-open : additive-open
;; (a Reading: 'sealed, 'term or 'open, by its last item)
;; A comma after an item: this clause's next item first; inside brackets the enclosing list's
;; when the text does not read that way.
(define sort-dirs '(asc ascending desc descending))
(define (sort-clause c comma)
  (skip! c 'sort)
  (cond
    [(at? c sort-dirs) (values `(sort-clause-dir (sort-dir ,(take! c))) 'sealed)]
    [else
     (skip! c 'by)
     (define (item)
       (define-values (a edge) (additive-level c))
       (cond [(at? c sort-dirs) (values `(sort-item-dir ,a (sort-dir ,(take! c))) 'sealed)]
             [(open? edge) (values `(sort-item-open ,a) 'open)]
             [else (values `(sort-item ,a) 'term)]))
     (let loop ([acc '()])
       (define-values (it edge) (item))
       (cond [(and (at? c '|,|) (or (not comma) (yes-first c)))
              (take! c) (loop (cons it acc))]
             [else (values `(,(case edge [(sealed) 'sort-clause-dir] [(open) 'sort-clause-open] [else 'sort-clause])
                             ,@(reverse (cons it acc)))
                           edge)]))]))

;; ---- expressionTerm -----------------------------------------------------------------------------
;; term-level : Cursor Symbol Symbol Symbol|#f (listof Symbol) (Cursor -> Reading) -> Reading
;; tag : (operand @op)* operand, tag-open : … operand-open, tag-sealed : … operand-sealed — an
;; operand that ends in a sealed open term stands before an operator; where none of this level
;; follows, the level itself is such an operand of the level below
(define (term-level c tag open-tag sealed-tag ops operand)
  (let loop ([items '()])
    (define-values (d edge) (operand c))
    (cond
      [(eq? edge 'open) (values (cons open-tag (reverse (cons d items))) 'open)]
      [(at? c ops)
       (define op (take! c))
       (loop (list* op d items))]
      [(not (eq? edge 'sealed-term)) (values (cons tag (reverse (cons d items))) 'term)]
      [sealed-tag (values (cons sealed-tag (reverse (cons d items))) 'sealed-term)]
      [else (refuse c)])))
(define (additive-level c) (term-level c 'additive-expr 'additive-open #f '(+ - &) multiplicative-level))
(define (multiplicative-level c)
  (term-level c 'multiplicative-expr 'multiplicative-open 'multiplicative-sealed '(* / div mod) power-level))
(define (power-level c) (term-level c 'power-expr 'power-open 'power-sealed '(^) unary-level))
;; the operators of expressionTerm
(define term-op-kinds '(|.| |[| ^ * / div mod + - &))

;; open-or-sealed : Cursor Symbol Symbol (listof Any) Datum Edge -> Reading   an open term, its
;; last expression read: open-term : (tag head … expr) — or, when that expression does not end
;; in a term and an operator of expressionTerm follows, sealed-open : (sealed-tag head …
;; expr-sealed), which the operator is applied to
(define (open-or-sealed c tag sealed-tag head e edge)
  (cond
    [(and (sealed? edge) (at? c term-op-kinds))
     (define prim `(sealed-open (,sealed-tag ,@head ,(seal e))))
     (if (at? c '(|.| |[|))
         (postfix-tails c prim)
         (values `(unary-sealed ,prim) 'sealed-term))]
    [else (values `(unary-open (open-term (,tag ,@head ,e))) 'open)]))

;; seal : Datum -> Datum   a reading that does not end in a term ('sealed, 'open-sealed), written
;; as the grammar's -sealed forms: the same parts under the sealed names, down its last operands
(define (seal d)
  (define (last-sealed tag) `(,tag ,@(drop-right (cdr d) 1) ,(seal (last d))))
  (define (sealed-query q)                 ; (query source … tail) | (sorted-query source … tail)
    (define tail (last q))
    `(sealed-query ,@(drop-right (cdr q) 1)
                   ,(case (car tail)
                      [(sorted-tail) `(sealed-tail ,@(cdr tail))]          ; it ends in a direction
                      [else `(sealed-tail ,@(drop-right (cdr tail) 1) ,(seal-clause (last tail)))])))
  (define (seal-clause cl)
    (define (sealed-last tag x) `(,tag ,@(drop-right (cdr x) 1) ,(seal (last x))))
    (case (car cl)
      [(where-clause) (sealed-last 'where-clause-sealed cl)]
      [(return-or-agg)
       (define inner (cadr cl))
       `(return-or-agg-sealed ,(sealed-last (if (eq? (car inner) 'return-clause) 'return-clause-sealed 'aggregate-clause-sealed) inner))]
      [(inclusion-clause)
       (define inner (cadr cl))
       `(inclusion-clause-sealed ,(sealed-last (if (eq? (car inner) 'with-clause) 'with-clause-sealed 'without-clause-sealed) inner))]
      [(let-clause) `(let-clause-sealed ,@(drop-right (cdr cl) 1) ,(sealed-last 'let-item-sealed (last cl)))]
      [else (error 'seal "no clause that ends in an expression: ~s" (car cl))]))
  (case (car d)
    [(expr) (last-sealed 'expr-sealed)]
    [(implies-expr implies-open) (last-sealed 'implies-sealed)]
    [(or-expr or-open) (last-sealed 'or-sealed)]
    [(and-expr and-open) (last-sealed 'and-sealed)]
    [(membership-expr membership-open) (last-sealed 'membership-sealed)]
    [(equality-expr equality-open) (last-sealed 'equality-sealed)]
    [(timing-expr timing-open) (last-sealed 'timing-sealed)]
    [(inequality-expr inequality-open) (last-sealed 'inequality-sealed)]
    [(setop-expr setop-open) (last-sealed 'setop-sealed)]
    ;; a between's parts end in `is`/`as` as they stand; alone, its first operand is the sealed one
    [(between-expr between-open) (if (null? (cddr d)) (last-sealed 'between-sealed) `(between-sealed ,@(cdr d)))]
    [(prefix-expr prefix-open) (last-sealed 'prefix-sealed)]
    [(type-expr) (if (null? (cddr d)) (last-sealed 'type-sealed) `(type-sealed ,@(cdr d)))]
    [(simple-expr)
     (define inner (cadr d))
     (case (car inner)
       [(retrieve bare-query cast-expr) `(simple-sealed ,inner)]
       [(sorted-query) `(simple-sealed ,(sealed-query inner))]
       [else (error 'seal "no sealed form: ~s" (car inner))])]
    ;; a query that ends in a clause (the grammar's prefix-open holds it bare; type-sealed here)
    [(simple-open) `(type-sealed (simple-sealed ,(sealed-query (cadr d))))]
    [else (error 'seal "no sealed form: ~s" (car d))]))

;; unary-expr : @polarity-op unary-expr | interval-prefix | component-from | duration-of
;;            | difference-of | postfix-expr
;; unary-open : @polarity-op unary-open | interval-prefix-open | component-from-open
;;            | duration-of-open | difference-of-open | open-term
(define (unary-level c)
  ;; over : Symbol Symbol Any … -> Reading   a prefix form over the unary operand that is next
  (define (over tag open-tag sealed-tag . head)
    (define-values (d edge) (unary-level c))
    (case edge
      [(open) (values `(unary-open (,open-tag ,@head ,d)) 'open)]
      [(sealed-term) (values `(unary-sealed (,sealed-tag ,@head ,d)) 'sealed-term)]
      [else (values `(unary-expr (,tag ,@head ,d)) 'term)]))
  (case (peek-kind c)
    [(+ -)
     (define op (take! c))
     (define-values (d edge) (unary-level c))
     (values (list (case edge [(open) 'unary-open] [(sealed-term) 'unary-sealed] [else 'unary-expr]) op d) edge)]
    ;; interval-prefix : ("start" | "end" | "width" | "successor" | "predecessor") /"of" unary-expr
    ;;                 | ("singleton" | "point") /"from" unary-expr
    [(start end width successor predecessor)
     (cond [(eq? (peek-kind c 1) 'of)
            (define w (take! c))
            (take! c)
            (over 'interval-prefix 'interval-prefix-open 'interval-prefix-sealed w)]
           [else (postfix c)])]
    [(singleton point)
     (define w (take! c))
     (skip! c 'from)
     (over 'interval-prefix 'interval-prefix-open 'interval-prefix-sealed w)]
    ;; component-from : component /"from" unary-expr
    [(year month week day hour minute second millisecond date time timezone timezoneoffset)
     (cond [(or (eq? (peek-kind c 1) 'from) (not (kw-id-kind? (peek-kind c))))
            (define w `(component ,(take! c)))
            (skip! c 'from)
            (over 'component-from 'component-from-open 'component-from-sealed w)]
           [else (postfix c)])]
    ;; duration-of : /"duration" /"in" plural /"of" unary-expr     (difference-of the same)
    [(duration difference)
     (define difference? (at? c 'difference))
     (take! c)
     (skip! c 'in)
     (define unit (plural c))
     (skip! c 'of)
     (if difference?
         (over 'difference-of 'difference-of-open 'difference-of-sealed unit)
         (over 'duration-of 'duration-of-open 'duration-of-sealed unit))]
    ;; if-expr : /"if" expr /"then" expr /"else" expr — open; the else part ends where its context does
    [(if)
     (take! c)
     (define test (enclosed c (lambda () (expr c))))
     (skip! c 'then)
     (define then (enclosed c (lambda () (expr c))))
     (skip! c 'else)
     (define-values (e edge) (expr/edge c))
     (open-or-sealed c 'if-expr 'if-sealed (list test then) e edge)]
    ;; set-prefix : ("distinct" | "flatten") expr
    [(distinct flatten)
     (define w (take! c))
     (define-values (e edge) (expr/edge c))
     (open-or-sealed c 'set-prefix 'set-sealed (list w) e edge)]
    ;; per-prefix    : ("expand" | "collapse") expr (/"per" expr)?        (open)
    ;; per-precision : ("expand" | "collapse") expr /"per" precision     (a primary)
    [(expand collapse)
     (define outer-per? (cursor-per? c))
     (define w (take! c))
     (define-values (e edge) (before-per c (lambda () (expr/edge c))))
     (cond
       [(and (at? c 'per) (or (not outer-per?) (yes-first c)))
        (take! c)
        (cond [(and (at? c precision-kinds) (not (eq? (peek-kind c 1) 'from)))
               (postfix-tails c `(primary (per-precision ,w ,e ,(precision c))))]
              [else (define-values (e2 edge2) (expr/edge c))
                    (open-or-sealed c 'per-prefix 'per-sealed (list w e) e2 edge2)])]
       [else (open-or-sealed c 'per-prefix 'per-sealed (list w) e edge)])]
    [else (postfix c)]))

;; ---- postfix expressions and primaries ----------------------------------------------------------
;; postfix : Cursor -> Reading   (unary-expr (postfix-expr primary postfix-tail*))
(define (postfix c) (postfix-tails c (primary c)))
;; postfix-tail : invocation | indexer     invocation : /"." (dot-call | dot-member)
;; dot-call : fn-id /"(" arg-list? /")"   dot-member : ref-id    indexer : /"[" expr /"]"
(define (postfix-tails c prim)
  (define tails
    (let loop ([tails '()])
      (case (peek-kind c)
        [(|.|)
         (take! c)
         (cond [(and (fn-id-kind? (peek-kind c)) (eq? (peek-kind c 1) '|(|))
                (define r (fn-id c))
                (loop (cons `(postfix-tail (invocation (dot-call ,r ,@(arguments c)))) tails))]
               [(ref-id-kind? (peek-kind c)) (loop (cons `(postfix-tail (invocation (dot-member ,(ref-id c)))) tails))]
               ;; a keyword that names functions alone wants its `(`
               [(fn-id-kind? (peek-kind c)) (refuse c 1)]
               [else (refuse c)])]
        [(|[|)
         (define i (settled c (lambda ()
                                (take! c)
                                (begin0 (enclosed c (lambda () (expr c))) (skip! c '|]|)))))
         (loop (cons `(postfix-tail (indexer ,i)) tails))]
        [else (reverse tails)])))
  (values `(unary-expr (postfix-expr ,prim ,@tails)) 'term))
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

;; primary : literal | function-call | member | interval-selector | tuple-selector
;;         | instance-selector | list-selector | code-selector | concept-selector | /"(" expr /")"
;;         | convert-expr | minmax | case-expr | per-precision
(define (primary c)
  (define (just d) `(primary ,d))
  (define k (peek-kind c))
  (case k
    [(NUMBER) (just (number-literal c))]
    [(LONGNUMBER STRING BOOL DATE DATETIME TIME null) (just `(literal ,(take! c)))]
    [(|(|) (just (parenthesized c))]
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
    ;; list-selector : (/"List" type-arg?)? /"{" list-body? /"}"
    [(List)
     (take! c)
     (define arg (optional (at? c '<) (lambda () `(type-arg ,(type-argument c)))))
     (just `(list-selector ,@arg ,@(settled c (lambda () (skip! c '|{|) (list-body? c)))))]
    ;; tuple-selector : /"Tuple"? /"{" tuple-body /"}"
    [(Tuple) (take! c) (just `(tuple-selector ,(settled c (lambda () (skip! c '|{|) (tuple-body c)))))]
    ;; code-selector, or an instance of the type Code
    [(Code)
     (case (peek-kind c 1)
       [(STRING) (just (code-selector c #t))]
       [(|{|) (just (instance-selector c))]
       [else (refuse c 1)])]
    [(Concept) (just (concept-primary c))]
    [(case) (just (case-expr c))]
    ;; convert-expr : /"convert" expr /"to" (type-specifier | unit)
    [(convert)
     (take! c)
     (define e (enclosed c (lambda () (expr c))))
     (skip! c 'to)
     (just `(convert-expr ,e ,(if (or (at? c precision-kinds) (at? c plural-kinds) (at? c 'STRING)) (unit c) (type-specifier c #t))))]
    ;; minmax : ("minimum" | "maximum") named-type
    [(minimum maximum) (let ([w (take! c)]) (just `(minmax ,w ,(named-type c #t))))]
    [($this $index $total) (just `(member (this-id ,(take! c))))]
    [else
     (cond
       [(not (ref-id-kind? k)) (refuse c)]
       ;; function-call : ref-id /"(" arg-list? /")"
       [(eq? (peek-kind c 1) '|(|)
        (define n (ref-id c))
        (just `(function-call ,n ,@(arguments c)))]
       [(instance-ahead? c) (just (instance-selector c))]
       [else (just `(member ,(ref-id c)))])]))

;; number-literal : literal : ratio | quantity …   ratio : quantity /":" quantity
(define (number-literal c)
  (define q (quantity c))
  (cond [(and (at? c ':) (eq? (peek-kind c 1) 'NUMBER)) (take! c) `(literal (ratio ,q ,(quantity c)))]
        [else (when (at? c ':) (note! c 1))          ; a ratio wants a number after its colon
              `(literal ,q)]))
;; quantity : NUMBER unit?   unit : precision | plural | STRING
(define (quantity c)
  (define n (expect! c 'NUMBER))
  (if (or (at? c precision-kinds) (at? c plural-kinds) (at? c 'STRING)) `(quantity ,n ,(unit c)) `(quantity ,n)))
(define (unit c)
  (cond [(at? c precision-kinds) `(unit ,(precision c))]
        [(at? c plural-kinds) `(unit ,(plural c))]
        [else `(unit ,(expect! c 'STRING))]))

;; instance-ahead? : Cursor -> Boolean   a named type and `{` are next: (identifier .)* type-name {
(define (instance-ahead? c)
  (let loop ([k 0])
    (define kind (peek-kind c k))
    (cond [(not (type-name-kind? kind)) #f]
          [(eq? (peek-kind c (add1 k)) '|{|) #t]
          [(and (eq? kind 'IDENTIFIER) (eq? (peek-kind c (add1 k)) '|.|)) (loop (+ k 2))]
          [else #f])))
;; instance-selector : named-type /"{" tuple-body /"}"
(define (instance-selector c)
  (define type (named-type c))
  `(instance-selector ,type ,(settled c (lambda () (skip! c '|{|) (tuple-body c)))))

;; braced : a selector that begins with `{`
;;   tuple-selector : /"Tuple"? /"{" tuple-body /"}"    list-selector : … /"{" list-body? /"}"
(define (braced c)
  (cond
    [(or (and (eq? (peek-kind c 1) ':) (eq? (peek-kind c 2) '|}|))
         (and (ref-id-kind? (peek-kind c 1)) (eq? (peek-kind c 2) ':)))
     `(tuple-selector ,(settled c (lambda () (take! c) (tuple-body c))))]
    [else
     ;; `{ :` wants its `}`, and a name that could be a tuple element's its `:`
     (when (or (eq? (peek-kind c 1) ':) (ref-id-kind? (peek-kind c 1))) (note! c 2))
     `(list-selector ,@(settled c (lambda () (take! c) (list-body? c))))]))
;; list-body? : Cursor -> (listof Datum)   list-body : expr (/"," expr)*, then the closing `}`
(define (list-body? c)
  (cond [(at? c '|}|) (take! c) '()]
        [else (list `(list-body ,@(listed c (lambda () (separated c '|,| expr '|}|)))))]))
;; tuple-body : ":" | tuple-element (/"," tuple-element)*, then the closing `}`
;; tuple-element : ref-id /":" expr
(define (tuple-body c)
  (cond [(at? c ':) (let ([colon (take! c)]) (skip! c '|}|) `(tuple-body ,colon))]
        [else `(tuple-body ,@(keyed c (lambda () (separated c '|,| tuple-element '|}|))))]))
(define (tuple-element c)
  (define n (ref-id c))
  (skip! c ':)
  `(tuple-element ,n ,(expr c)))

;; code-selector : /"Code" STRING /"from" term-ref display-clause?
;; Where the selector is a term (`primary?`), a name with `(` after the code system's is a function
;; called on the selector (`Code '1' from CS.f()` is `(Code '1' from CS).f()`), and so is a dot
;; that no identifier follows (`Code '1' from CS.code`: cql.g4's library name and code system name
;; are identifiers, and `code` is a keyword)
(define (code-selector c [primary? #f])
  (skip! c 'Code)
  (define code (expect! c 'STRING))
  (skip! c 'from)
  (define system
    (if (and primary? (eq? (peek-kind c 1) '|.|)
             (or (not (eq? (peek-kind c 2) 'IDENTIFIER)) (eq? (peek-kind c 3) '|(|)))
        `(term-ref ,(identifier c))
        (term-ref c)))
  `(code-selector ,code ,system ,@(display-clause? c)))
;; concept-primary : concept-selector | an instance of the type Concept
;; concept-selector : /"Concept" /"{" (code-selector (/"," code-selector)*)? /"}" display-clause?
(define (concept-primary c)
  (unless (eq? (peek-kind c 1) '|{|) (refuse c 1))
  (cond
    [(eq? (peek-kind c 2) 'Code)
     (define codes (settled c (lambda () (take! c) (take! c)
                                (separated c '|,| code-selector '|}|))))
     `(concept-selector ,@codes ,@(display-clause? c))]
    ;; `Concept { }`: no codes (CQL 2.0)
    [(eq? (peek-kind c 2) '|}|)
     (take! c) (take! c) (take! c)
     `(concept-selector ,@(display-clause? c))]
    [else (instance-selector c)]))

;; case-expr : /"case" expr? case-item+ case-else /"end"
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
          (skip! c 'else)
          (define els `(case-else ,(expr c)))
          (skip! c 'end)
          `(case-expr ,@comparand ,@items ,els))))))

;; retrieve : /"[" (retrieve-context /"->")? named-type (/":" retrieve-filter)? /"]"
;; retrieve-context : ref-id (/"." ref-id)*
;; retrieve-filter  : code-path code-comparator terminology | bare-terminology
(define (retrieve c)
  (settled c
    (lambda ()
      (skip! c '|[|)
      (enclosed c
        (lambda ()
          (define context
            (optional (context-ahead? c)
                      (lambda () (let ([ids (dotted-ref-ids c)]) (skip! c '->) `(retrieve-context ,@ids)))))
          (define type (named-type c))
          (define filter (optional (at? c ':) (lambda () (take! c) (retrieve-filter c))))
          (skip! c '|]|)
          `(retrieve ,@context ,type ,@filter))))))
;; context-ahead? : Cursor -> Boolean   the names a retrieve begins with are its context (a `->`
;; follows them). They are read as cql.g4 reads them, a name at a time: x0 . x1 . … xn, each a
;; context's name (ref-id) or a type's (identifiers, then a type name); the first token neither
;; could hold is refused here.
(define (context-ahead? c)
  (let loop ([k 0] [context? #t] [type? #t])
    (define kind (peek-kind c k))
    (define context* (and context? (ref-id-kind? kind)))
    (define type-ends* (and type? (type-name-kind? kind)))
    (define type-goes-on* (and type? (eq? kind 'IDENTIFIER)))
    (cond
      [(not (or context* type-ends*)) (refuse c k)]
      [(eq? (peek-kind c (add1 k)) '|.|)
       (if (or context* type-goes-on*) (loop (+ k 2) context* type-goes-on*) (refuse c (add1 k)))]
      [(eq? (peek-kind c (add1 k)) '->) (or context* (refuse c (add1 k)))]
      [type-ends* #f]
      [else (refuse c (add1 k))])))
;; a path and its comparator first, when they are there; an expression otherwise
(define (retrieve-filter c)
  (define (with-path)
    (define path (code-path c))
    (define cmp `(code-comparator ,(take! c)))
    `(retrieve-filter ,path ,cmp (terminology ,(expr c))))
  (define (bare)
    `(retrieve-filter (bare-terminology ,(expr c))))
  (if (code-path-ahead? c) (either c with-path bare) (bare)))
;; code-path : ref-id (/"." ref-id | /"[" simple-literal /"]")*     simple-literal : STRING | NUMBER
(define (code-path c)
  (let loop ([acc (list (ref-id c))])
    (case (peek-kind c)
      [(|.|) (take! c) (loop (cons (ref-id c) acc))]
      [(|[|) (take! c)
             (define lit (if (at? c '(STRING NUMBER)) `(simple-literal ,(take! c)) (refuse c)))
             (skip! c '|]|)
             (loop (cons lit acc))]
      [else `(code-path ,@(reverse acc))])))
;; code-path-ahead? : Cursor -> Boolean   a code path, then "in" | "=" | "~"
(define (code-path-ahead? c)
  (and (ref-id-kind? (peek-kind c))
       (let loop ([k 1])
         (case (peek-kind c k)
           [(in = ~) #t]
           [(|.|) (and (ref-id-kind? (peek-kind c (add1 k))) (loop (+ k 2)))]
           [(|[|) (and (memq (peek-kind c (add1 k)) '(STRING NUMBER)) (eq? (peek-kind c (+ k 2)) '|]|) (loop (+ k 3)))]
           [else #f]))))

(module+ test
  (require rackunit (only-in "lexer.rkt" tokenize))
  ;; D : String -> 'reads | Nat   the body of `define X: …`: read, or the token refused, counted in
  ;; the expression's own tokens
  (define (D text)
    (define r (descend-library (tokenize (string-append "define X: " text))))
    (if (refused? r) (- (refused-at r) 3) 'reads))
  ;; what is no CQL is refused at the first token no CQL text could hold there; the number of
  ;; tokens when the text ends too soon (tests/descent-test.rkt holds every one of these to the
  ;; published grammar, and tests/antlr-test.rkt to cql.g4)
  (for ([text+at (in-list '(("1 +" 2) ("1 + * 2" 2) ("(1" 2) ("1)" 1) ("" 0) ("a b c" 2) ("{ 1, 2" 4)
                            ("X x where" 3) ("[a b]" 2) ("from X.y(1) z" 4) ("A same day B" 3)
                            ("start of from A a" 2) ("Code 1" 1) ("Concept 1" 1) ("case 1 end" 2) ("Interval 1" 1)
                            ("X x let m: 1, 5" 7) ("{ k: X x let m: 1, 5 }" 10) ("from A a + 1" 3) ("A occurs B" 2)
                            ("A starts 1 day or" 5) ("a.1" 2) ("minimum 1" 1) ("X is not 1" 3) ("1 2" 2)
                            ("5 in" 2) ("5 is" 2) ("X in" 2) ("X code" 2) ("1 :" 2) ("{ library" 2) ("{ : 1" 2)
                            ("[A: minimum]" 4) ("X x return distinct" 4) ("A before or B" 2)
                            ;; cql.g4's two levels: a retrieve, a query and `is` take no operator of a term;
                            ;; the operands of `between` are terms
                            ("[A] + 1" 3) ("X x - 1" 2) ("X between Y and B b where p" 5)
                            ;; the names a retrieve begins with: a context's or a type's, a name at a time
                            ("[A.b(1)]" 4) ("[distinct" 1) ("[ starts .x = 2" 4) ("[ Code ->" 2) ("[ X ." 3)
                            ;; a qualifier's dot: what follows it is refused, not the dot
                            ("X is System . . Decimal" 4) ("Concept { Code '1' from A.code" 7)
                            ;; a keyword is a name only where cql.g4's keywordIdentifier lists it
                            ("in + 1" 0)
                            ;; CQL 2.0: its new keywords are no alias; its trial-use forms are not read
                            ("X type" 1) ("A union all B" 2) ("A ~in B" 1) ("Tuple { }" 2)))])
    (check-equal? (D (car text+at)) (cadr text+at) (car text+at)))
  (for ([text (in-list '("X x sort by a in b" "cast duration in days between A and B + 1 as T" "X x return distinct Y y [0]"
                         "where + 1" "Code '1' from A.code" "minimum A.B.c.f()" "[T: (a) in b]" "1 + 2 is null"
                         ;; CQL 2.0: an empty Concept and Tuple type; its new keywords as names
                         "Concept { }" "Concept { } display 'c'" "X as Tuple { }" "Payer.type" "Tuple { identifier: 1 }.identifier.path"
                         "{ type: 1, key: 2 }" "[Coverage: type in \"Payer\"]" "X.ordered()"))])
    (check-equal? (D text) 'reads text))
  ;; a text with many choices and a mistake after them all is refused, in bounded time
  (define many-choices (string-append (apply string-append (for/list ([_ 40]) "A a where B b return ")) "1 return 2 return 3 )"))
  (define t1 (current-inexact-milliseconds))
  (check-true (exact-nonnegative-integer? (D many-choices)))
  (check-true (< (- (current-inexact-milliseconds) t1) 2000))
  ;; with few returns allowed, the same answer for a text that needs few
  (parameterize ([current-returns 2])
    (check-equal? (D "A a where B b return 1 return 2 return 3") 9)
    (check-equal? (D "{ X x sort by a, b + 1 }") 'reads))
  ;; a long list is read in time linear in its length
  (define long (string-append "{ " (apply string-append (for/list ([k 20000]) (format "{ a: ~a, b: 'x' }, " k))) "0 }"))
  (define t0 (current-inexact-milliseconds))
  (check-equal? (D long) 'reads)
  (check-true (< (- (current-inexact-milliseconds) t0) 3000)))
