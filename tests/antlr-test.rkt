#lang racket/base

;;; antlr-test.rkt — the tokenizer and the parser in use (parser/lexer.rkt, parser/descent.rkt,
;;; written by hand) held to the lexer and parser ANTLR generates from the grammar HL7 POSTS with
;;; the specification (tests/vendor/grammar: cql.g4 and the fhirpath.g4 it imports, of CQL 2.0.0,
;;; the release HL7 publishes now; as vendored, nothing added — cql.g4's start rule `library`
;;; ends with EOF). The same comparison is made against the previous release, CQL 1.5.3
;;; (tests/vendor/grammar/1.5.3), with that release's classes.
;;;
;;; It runs where CQL_ANTLR names antlr-4.13.2-complete.jar and java and javac are there, and is
;;; skipped with a note otherwise. Everything that decides is here; tests/antlr/Check.java only
;;; calls ANTLR and prints (tokens, syntax errors, the first one's token, the tree).
;;;
;;; What is held, text by text (the texts are tests/grammar-corpus.rkt's):
;;;   1. the tokens: the same cuts and the same kinds;
;;;   2. the verdict: ANTLR's parser reads a text exactly when the parser in use does;
;;;   3. for a refused text, the same first refused token (by character offset; the end of the
;;;      text counted as one);
;;;   4. for a text both read, the same nesting: every rule context of ANTLR's tree covers the
;;;      tokens of one node of ours (which operand an operator takes, which construct a clause
;;;      belongs to), and every operator application, query and clause of ours is a context of
;;;      ANTLR's.
;;; Every difference is of a NAMED class (below), counted and printed; a difference of no class
;;; fails the test — against either release.

(require rackunit racket/list racket/string racket/port racket/system racket/file racket/set racket/runtime-path
         "grammar-corpus.rkt"
         (only-in "../parser/parse.rkt" definition-chunks)
         (only-in "../parser/lexer.rkt" tokenize tok tok-type tok-val tok-position tok-span)
         (only-in "../parser/descent.rkt" descend-library refused? refused-at)
         (only-in fhir/diagnostic exn:fail:diagnostic? exn:fail:diagnostic-diagnostic diagnostic-loc loc-position))

(define-runtime-path grammar-dir "vendor/grammar")
(define-runtime-path grammar-1.5.3-dir "vendor/grammar/1.5.3")
(define-runtime-path bridge "antlr/Check.java")

(define jar (getenv "CQL_ANTLR"))
(define java (find-executable-path "java"))
(define javac (find-executable-path "javac"))

;; ---- asking ANTLR ---------------------------------------------------------------------------------
;; An Asked is (asked lex-error errors first farthest tree tokens): the offset of the first text
;; no lexer rule matches (or #f), the number of syntax errors, where the first is (an offset,
;; 'end, #f), the farthest token the parser had looked at when it reported it (the same way),
;; the tree — (Name start stop child …) — and the tokens — (kind start stop) —
(struct asked (lex-error errors first farthest tree tokens))
(define mark "@@@~~cql~~@@@")
;; build! : Path -> Path   the directory of the lexer, parser and bridge generated from the grammar
;; files in `from` and compiled
(define (build! from)
  (define dir (make-temporary-file "cql-antlr-~a" 'directory))
  (for ([f (in-list '("cql.g4" "fhirpath.g4"))]) (copy-file (build-path from f) (build-path dir f)))
  (copy-file bridge (build-path dir "Check.java"))
  (define (run! program . args)
    (define out (open-output-string))
    (define ok? (parameterize ([current-directory dir] [current-output-port out] [current-error-port out])
                  (apply system* program args)))
    (define said (string-join (filter (lambda (l) (not (regexp-match? #rx"^Picked up " l))) (string-split (get-output-string out) "\n")) "\n"))
    (unless ok? (error 'antlr-test "~a failed:\n~a" program said))
    said)
  ;; the tool reads the official grammar and says nothing
  (check-equal? (run! java "-jar" jar "-Werror" "-no-listener" "cql.g4") "" "ANTLR reads cql.g4 without a warning")
  (apply run! javac "-cp" jar (for/list ([f (in-list (directory-list dir))] #:when (regexp-match? #rx"[.]java$" (path->string f))) (path->string f)))
  dir)
;; ask : Path (listof String) -> (listof Asked)
(define (ask dir texts)
  (define file (build-path dir "texts.txt"))
  (with-output-to-file file #:exists 'truncate
    (lambda () (for ([t (in-list texts)]) (write-string t) (newline) (write-string mark) (newline))))
  (define out
    (with-output-to-string
      (lambda ()
        (parameterize ([current-error-port (open-output-nowhere)])
          (system* java "-cp" (format "~a:~a" jar (path->string dir)) "Check" (path->string file) mark)))))
  (for/list ([line (in-list (string-split out "\n"))])
    (define m (regexp-match #px"^\\d+ (\\S+) (\\d+) (\\S+) (\\S+) ([^\t]*)\t(.*)$" line))
    (unless m (error 'antlr-test "the bridge said: ~a" line))
    (define (place f) (cond [(equal? f "-") #f] [(equal? f "end") 'end] [else (string->number f)]))
    (asked (and (not (equal? (cadr m) "-")) (string->number (cadr m)))
           (string->number (caddr m))
           (place (cadddr m))
           (place (list-ref m 4))
           (read (open-input-string (list-ref m 5)))
           (for/list ([w (in-list (string-split (list-ref m 6)))])
             (define p (regexp-match #px"^(.*):(\\d+):(\\d+)$" w))
             (list (cadr p) (string->number (caddr p)) (string->number (cadddr p)))))))

;; ---- our side -------------------------------------------------------------------------------------
(define (start-of t) (sub1 (tok-position t)))
(define (stop-of t) (+ (start-of t) (tok-span t) -1))
;; our-kind : Token -> String   a token's kind in the bridge's words
(define (our-kind t)
  (case (tok-type t)
    [(BOOL) (if (tok-val t) "true" "false")]
    [else (string-replace (symbol->string (tok-type t)) " " "_")]))
;; their-kind : String -> String   ANTLR's three identifier tokens are one here
(define (their-kind k) (if (member k '("QUOTEDIDENTIFIER" "DELIMITEDIDENTIFIER")) "IDENTIFIER" k))

;; the levels whose node holds operand (operator operand)*: each operand ends an application
(define folded-levels
  '(implies-expr or-expr and-expr membership-expr equality-expr timing-expr inequality-expr setop-expr
    additive-expr multiplicative-expr power-expr
    implies-open or-open and-open membership-open equality-open timing-open inequality-open setop-open
    additive-open multiplicative-open power-open
    implies-sealed or-sealed and-sealed membership-sealed equality-sealed timing-sealed inequality-sealed
    setop-sealed multiplicative-sealed power-sealed))
;; … and whose node holds a first part and tails, each tail ending an application
(define tailed-levels '(between-expr between-open between-sealed type-expr type-sealed postfix-expr))
;; what is no operand of a folded level
(define operators '(prec-of timing-op))
;; the nodes of ours that must be contexts of ANTLR's (the rest are cuts of a rule ANTLR writes
;; in one piece: a between's two operands, a query's clauses without its sources, a tuple's
;; elements without its braces)
(define held-nodes
  '(prefix-expr prefix-open unary-expr unary-open query sorted-query bare-query source-clause where-clause let-clause
    let-item return-clause aggregate-clause with-clause without-clause sort-item sort-item-open cast-expr
    duration-between duration-between-open difference-between difference-between-open interval-prefix
    interval-prefix-open component-from component-from-open duration-of duration-of-open difference-of
    difference-of-open if-expr set-prefix per-prefix per-precision convert-expr minmax case-expr case-item
    function-call retrieve interval-selector tuple-selector instance-selector list-selector code-selector
    concept-selector tuple-element expr
    ;; … and the sealed forms (an expression that does not end in a term) and a sort ending in a direction
    expr-sealed prefix-sealed unary-sealed sealed-query where-clause-sealed let-clause-sealed let-item-sealed
    return-clause-sealed aggregate-clause-sealed with-clause-sealed without-clause-sealed sort-item-dir
    interval-prefix-sealed component-from-sealed duration-of-sealed difference-of-sealed if-sealed set-sealed per-sealed))

;; the contexts of ANTLR's that are no node of ours: a query's sources as one list (spliced into
;; the query here), the words of `on or before` (inline in the timing phrase), a code path's
;; steps one inside the other (a flat list here)
(define unnamed-contexts '(SourceClause TemporalRelationship SimplePathIndexer))

;; A Shape is (shape all held leaves): the character spans (start . stop) of every node of our
;; tree, of the nodes ANTLR must have too, and of each leaf
(struct shape (all held leaves))
;; our-shape : (listof Token) -> Shape|#f   #f when the tokens are no CQL
(define (our-shape toks)
  (define tv (list->vector toks))
  (define d (descend-library (for/list ([t (in-list toks)] [i (in-naturals)]) (struct-copy tok t [val (box i)]))))
  (cond
    [(refused? d) #f]
    [else
     (define all (mutable-set)) (define held (mutable-set)) (define leaves (mutable-set))
     (define (span a b) (cons (start-of (vector-ref tv a)) (stop-of (vector-ref tv b))))
     ;; walk : Datum -> (cons first last)|#f   the tokens a node covers
     (define (walk d)
       (cond
         [(box? d) (set-add! leaves (span (unbox d) (unbox d))) (cons (unbox d) (unbox d))]
         [(pair? d)
          (define kids (for/list ([k (in-list (cdr d))]) (cons k (walk k))))
          (define covered (filter cdr kids))
          (cond
            [(null? covered) #f]
            [else
             (define first (car (cdr (car covered))))
             (define last (cdr (cdr (list-ref covered (sub1 (length covered))))))
             (set-add! all (span first last))
             (define multi? (> (length covered) 1))
             (cond
               [(memq (car d) folded-levels)
                (for ([k (in-list (cdr covered))] #:unless (or (box? (car k)) (memq (car (car k)) operators)))
                  (set-add! all (span first (cdr (cdr k)))) (set-add! held (span first (cdr (cdr k)))))]
               [(memq (car d) tailed-levels)
                (for ([k (in-list (cdr covered))])
                  (set-add! all (span first (cdr (cdr k)))) (set-add! held (span first (cdr (cdr k)))))]
               [(and multi? (memq (car d) held-nodes)) (set-add! held (span first last))])
             (cons first last)])]
         [else #f]))
     (walk d)
     (shape all held leaves)]))
;; their-spans : Tree (setof Span) -> (listof (cons Name Span))   every context of ANTLR's tree,
;; its span drawn in to the leaves of our tree it covers (ours leaves the cut tokens out)
(define (their-spans tree leaves)
  (define sorted (sort (set->list leaves) < #:key car))
  (define (drawn-in s e)
    (define inside (filter (lambda (l) (and (>= (car l) s) (<= (cdr l) e))) sorted))
    (and (pair? inside) (cons (car (car inside)) (cdr (last inside)))))
  (let loop ([t tree])
    (define here (and (>= (cadr t) 0) (drawn-in (cadr t) (caddr t))))
    (append (if here (list (cons (car t) here)) '()) (append-map loop (cdddr t)))))

;; ---- the two releases --------------------------------------------------------------------------------
;; An Edition is (edition name dir): a release HL7 posts the grammar of, and the directory of its
;; two files. '2.0.0 is the gate's (the release published now); '1.5.3 the one before it.
(struct edition (name dir))
(define current-release (edition '2.0.0 grammar-dir))
(define previous-release (edition '1.5.3 grammar-1.5.3-dir))

;; the words CQL 2.0 makes keywords (names in 1.5.3), and its marks of new tokens
(define words-2.0 '(bind conversion explicit extends identifier implicit key label ordered path primary related retrievable type))
(define marks-2.0 '(|#| |~in| |~contains|))

;; compared-kind : Edition Token -> String   a token's kind as the release's lexer would have it:
;; `timezone` is a keyword here (CQL 1.3's `timezone from X`, which a published library writes)
;; and a name in both posted grammars; the words 2.0 makes keywords are names in 1.5.3
(define (compared-kind e t)
  (cond [(eq? (tok-type t) 'timezone) "IDENTIFIER"]
        [(and (eq? (edition-name e) '1.5.3) (memq (tok-type t) words-2.0)) "IDENTIFIER"]
        [else (our-kind t)]))

;; ---- the classes of difference ----------------------------------------------------------------------
;; A text falls in a class when it holds what the class names; each is a decision, said where
;; it is made (parser/lexer.rkt's and parser/grammar.rkt's heads).
;; lexer-class : Edition String Asked (listof Token)|exn -> Symbol|#f
(define (lexer-class e text a ours)
  (cond
    ;; `%` is no token here: FHIRPath's external constants, and from 2.0 a term of CQL itself
    ;; (`%name`), which this parser does not read
    [(regexp-match? #rx"%" text) 'external-constant-percent]
    [(regexp-match? #rx";" text) 'semicolon]                            ; `;` is a token here alone
    ;; a quoted text whose only closing quote is escaped: no token here, a fallback there
    [(regexp-match? #rx"\\\\['\"`]" text) 'escaped-closing-quote]
    ;; 2.0's `#`, `~in`, `~contains`: tokens here (as in 2.0), none or two in 1.5.3
    [(and (eq? (edition-name e) '1.5.3) (regexp-match? #rx"#|~in|~contains" text)) 'cql-2.0-marks]
    [else #f]))
;; out-of-order? : (listof Token) -> Boolean   a definition (using, include, codesystem, valueset,
;; code, concept, parameter) after a statement (define, context): cql.g4 has them in that order,
;; a library is read a definition at a time here
(define (out-of-order? toks)
  (let loop ([toks toks] [depth 0] [statement? #f] [start? #t])
    (cond
      [(null? toks) #f]
      [else
       (define k (tok-type (car toks)))
       (define depth* (case k [(|(| |[| |{|) (add1 depth)] [(|)| |]| |}|) (max 0 (sub1 depth))] [else depth]))
       (cond
         [(and (zero? depth) (memq k '(define context))) (loop (cdr toks) depth* #t #f)]
         [(and (zero? depth) statement? (memq k '(using include codesystem valueset parameter code concept public private)))
          #t]
         [else (loop (cdr toks) depth* statement? #f)])])))

;; definition-after-statement? : (listof Token) Offset -> Boolean   ANTLR stops at a definition's
;; first word that stands after a statement: the same decision, in a text that is refused later
(define (definition-after-statement? toks place)
  (and (number? place)
       (for/or ([t (in-list toks)])
         (and (= (start-of t) place) (memq (tok-type t) '(using include codesystem valueset parameter code concept public private library)) #t))))

;; trial-use-form : (listof Token) Nat -> Symbol|#f   the form CQL 2.0 introduces as trial-use whose
;; token the parser in use refuses at index i: ANTLR reads it (or looks further), this parser does
;; not implement it
(define (trial-use-form toks i)
  (define v (list->vector toks))
  (define (kind j) (and (<= 0 j) (< j (vector-length v)) (tok-type (vector-ref v j))))
  (define k (kind i))
  (cond
    [(eq? k '|#|) 'trial-use-directive]                                    ; #name: 'text'
    [(memq k '(|~in| |~contains|)) 'trial-use-equivalent-membership]       ; A ~in B
    [(and (eq? k 'all) (memq (kind (sub1 i)) '(union intersect except \|))) 'trial-use-set-operator-all]   ; A union all B
    [(and (memq k '(context type implicit explicit))                       ; define context/type/… conversion
          (or (eq? (kind (sub1 i)) 'define)
              (and (memq (kind (sub1 i)) '(public private)) (eq? (kind (- i 2)) 'define))))
     'trial-use-model-definition]
    [(and (eq? k 'bind) (for/or ([j (in-range i)]) (eq? (kind j) 'include))) 'trial-use-include-bind]   ; include L bind { … }
    [else #f]))

;; forms-2.0-offsets : (listof Token) -> (setof Offset)   the tokens CQL 2.0 reads and 1.5.3 does not:
;; a using definition's qualified name and its `called` (1.5.3: `using modelIdentifier`), the `}`
;; of an empty Concept selector, concept definition or Tuple type
(define (forms-2.0-offsets toks)
  (define v (list->vector toks))
  (define n (vector-length v))
  (define (kind j) (and (<= 0 j) (< j n) (tok-type (vector-ref v j))))
  (for/fold ([acc (set)]) ([i (in-range n)])
    (case (kind i)
      [(using)
       (let loop ([j (+ i 2)] [acc acc])
         (cond [(and (eq? (kind j) '|.|)) (loop (+ j 2) (set-add (set-add acc (start-of (vector-ref v j))) (if (< (add1 j) n) (start-of (vector-ref v (add1 j))) -1)))]
               [else
                (define k (if (and (eq? (kind j) 'version) (eq? (kind (add1 j)) 'STRING)) (+ j 2) j))
                (if (eq? (kind k) 'called) (set-add acc (start-of (vector-ref v k))) acc)]))]
      [(|}|)
       (if (and (eq? (kind (sub1 i)) '|{|)
                (or (memq (kind (- i 2)) '(Concept Tuple))
                    (and (eq? (kind (- i 2)) ':) (eq? (kind (- i 4)) 'concept))))
           (set-add acc (start-of (vector-ref v i)))
           acc)]
      [else acc])))

;; parse-class : Edition String (listof Token) Symbol Place Asked|#f -> Symbol|#f   why the parser in
;; use and ANTLR's differ on a text whose tokens are the same: `how` is 'place (both refuse, at
;; different tokens), 'refused-here or 'read-here; `ours` is where the parser in use refuses
(define (parse-class e text toks how ours a)
  (define (index-at place) (for/first ([t (in-list toks)] [i (in-naturals)] #:when (equal? (start-of t) place)) i))
  (cond
    ;; CQL 1.3's `timezone` (a keyword here, read in `timezone from X`; a name in both posted grammars)
    [(memq 'timezone (map tok-type toks)) 'timezone-1.3]
    [(eq? (edition-name e) '2.0.0)
     (and (memq how '(place refused-here)) (number? ours) (trial-use-form toks (index-at ours)))]
    [else
     (cond
       ;; the words 2.0 makes keywords: names in 1.5.3
       [(for/or ([t (in-list toks)]) (memq (tok-type t) words-2.0)) 'cql-2.0-keyword-words]
       ;; what 2.0 reads and 1.5.3 refuses: there, the refusal is at its token
       ;; what 2.0 reads and 1.5.3 refuses: there, the refusal is at its token, or the token lies
       ;; inside ANTLR's lookahead (`X as Tuple { }`: reported at `as`)
       [(and (memq how '(place read-here))
             (for/or ([o (in-set (forms-2.0-offsets toks))])
               (and (not (place<? o (asked-first a)))
                    (or (equal? o (asked-farthest a)) (place<? o (asked-farthest a))))))
        'cql-2.0-forms]
       [else #f])]))

;; place<? : Place Place -> Boolean   an offset before another, or before the end
(define (place<? a b) (and (number? a) (or (eq? b 'end) (and (number? b) (< a b)))))

;; ---- holding ----------------------------------------------------------------------------------------
;; A Tally is the counts by class, of those the published texts' (a library's definition, a suite's
;; expression), a few examples of each, and the differences of no class
(struct tally (counts published examples [failures #:mutable]))
(define (new-tally) (tally (make-hash) (make-hash) (make-hash) '()))
;; published-texts : the texts of the libraries and the HL7 suites, as they are asked
(define published-texts
  (for/hash ([t (in-list (append (map car corpus-chunks) (map (lambda (s) (string-append expression-prefix s)) hl7-texts)))])
    (values t #t)))
;; the characters of tests/lexer-test.rkt
(define characters (string->list " \n\r\ta_TZL1.@-+:'\"`\\/*$!=<>~;,()[]{}|&^%é\f#"))
(define (count! ty class text)
  (hash-update! (tally-counts ty) class add1 0)
  (when (hash-ref published-texts text #f) (hash-update! (tally-published ty) class add1 0))
  (hash-update! (tally-examples ty) class (lambda (xs) (if (< (length xs) 4) (cons text xs) xs)) '()))
(define (fail! ty what text detail)
  (set-tally-failures! ty (cons (list what text detail) (tally-failures ty))))

;; hold! : Edition Tally String Asked -> Void   one text and what ANTLR said of it
(define (hold! e ty text a)
  (define ours (with-handlers ([exn:fail? (lambda (e) e)]) (tokenize text)))
  (define their-tokens (map (lambda (k) (list (their-kind (car k)) (cadr k) (caddr k))) (asked-tokens a)))
  (define our-tokens (and (list? ours) (map (lambda (t) (list (compared-kind e t) (start-of t) (stop-of t))) ours)))
  (cond
    ;; 1. the tokens
    [(not (and our-tokens (not (asked-lex-error a)) (equal? our-tokens their-tokens)))
     (cond
       [(and (not our-tokens) (asked-lex-error a)) (count! ty 'no-tokens-for-either text)]
       [(lexer-class e text a ours) => (lambda (class) (count! ty class text))]
       [else (fail! ty 'tokens text (list our-tokens their-tokens))])]
    [else
     (count! ty 'same-tokens text)
     (define answer (descend-library ours))
     (define our-place (and (refused? answer)
                            (if (>= (refused-at answer) (length ours)) 'end (start-of (list-ref ours (refused-at answer))))))
     (cond
       ;; 2. the verdict, and 3. the token refused
       [(and (refused? answer) (positive? (asked-errors a)))
        (cond [(equal? our-place (asked-first a)) (count! ty 'refused-at-the-same-token text)]
              [(definition-after-statement? ours (asked-first a)) (count! ty 'definitions-in-any-order text)]
              ;; ANTLR reports at the token where the decision it could not make began to look
              ;; (`X as` at the end: at `as`, which `X as T` holds; a comma after a sort item, when
              ;; what follows the next item cannot stand). The parser in use names the first token
              ;; no CQL text could hold there, and tests/descent-test.rkt holds that token to the
              ;; one the published grammar's parser refuses: it lies inside what ANTLR looked at
              ;; (after its first error, and no farther than the farthest token it had looked at)
              [(and (place<? (asked-first a) our-place)
                    (or (equal? our-place (asked-farthest a)) (place<? our-place (asked-farthest a))))
               (count! ty 'refused-inside-ANTLRs-lookahead text)]
              [(parse-class e text ours 'place our-place a) => (lambda (class) (count! ty class text))]
              [else (fail! ty 'place text (list our-place (asked-first a) (asked-farthest a)))])]
       [(refused? answer)
        (cond [(parse-class e text ours 'refused-here our-place #f) => (lambda (class) (count! ty class text))]
              [else (fail! ty 'refused-here-read-there text our-place)])]
       [(positive? (asked-errors a))
        (cond [(out-of-order? ours) (count! ty 'definitions-in-any-order text)]
              [(parse-class e text ours 'read-here #f a) => (lambda (class) (count! ty class text))]
              [else (fail! ty 'read-here-refused-there text (asked-first a))])]
       ;; 4. the nesting
       [else
        (define s (our-shape ours))
        (define theirs (their-spans (asked-tree a) (shape-leaves s)))
        (define their-set (for/set ([x (in-list theirs)]) (cdr x)))
        (define not-ours (filter (lambda (x) (not (or (memq (car x) unnamed-contexts) (set-member? (shape-all s) (cdr x)) (set-member? (shape-leaves s) (cdr x))))) theirs))
        (define not-theirs (for/list ([x (in-set (shape-held s))] #:unless (set-member? their-set x)) x))
        (define (shown x) (regexp-replace* #px"\\s+" (substring text (car x) (add1 (cdr x))) " "))
        (cond [(and (null? not-ours) (null? not-theirs)) (count! ty 'read-with-the-same-nesting text)]
              [else (fail! ty 'nesting text (append (map (lambda (x) (format "theirs ~a: ~a" (car x) (shown (cdr x)))) not-ours)
                                                    (map (lambda (x) (format "ours: ~a" (shown x))) not-theirs)))])])]))
;; hold-tokens! : Edition Tally String Asked -> Void   a string of characters: the tokens alone
;; (where the two lexers find text that is no token: at the same character)
(define (hold-tokens! e ty text a)
  (define ours (with-handlers ([exn:fail:diagnostic? (lambda (e) (sub1 (loc-position (diagnostic-loc (exn:fail:diagnostic-diagnostic e)))))])
                 (tokenize text)))
  (define their-tokens (map (lambda (k) (list (their-kind (car k)) (cadr k) (caddr k))) (asked-tokens a)))
  (cond
    [(and (number? ours) (asked-lex-error a))
     (if (= ours (asked-lex-error a))
         (count! ty 'no-token-at-the-same-character text)
         (or (let ([class (lexer-class e text a ours)]) (and class (count! ty class text) #t))
             (fail! ty 'lex-place text (list ours (asked-lex-error a)))))]
    [(and (list? ours) (not (asked-lex-error a))
          (equal? (map (lambda (t) (list (compared-kind e t) (start-of t) (stop-of t))) ours) their-tokens))
     (count! ty 'same-tokens-of-characters text)]
    [(lexer-class e text a ours) => (lambda (class) (count! ty class text))]
    [else (fail! ty 'character-tokens text (list (if (list? ours) (map our-kind ours) ours) their-tokens (asked-lex-error a)))]))

(define (short s) (let ([s (regexp-replace* #px"\\s+" s " ")]) (if (> (string-length s) 160) (string-append (substring s 0 160) "…") s)))

;; the classes that are agreement, and the order the report gives the classes in
(define agreeing '(same-tokens read-with-the-same-nesting refused-at-the-same-token no-tokens-for-either
                   same-tokens-of-characters no-token-at-the-same-character))

;; compare! : Edition (listof String) (listof String) -> Tally   every text and every string of
;; characters asked of the release's ANTLR lexer and parser, and held
(define (compare! e texts char-texts)
  (define dir (build! (edition-dir e)))
  (define ty (new-tally))
  (define t0 (current-inexact-milliseconds))
  (define answers (ask dir texts))
  (check-equal? (length answers) (length texts) "the bridge answered every text")
  (for ([text (in-list texts)] [a (in-list answers)]) (hold! e ty text a))
  (define char-answers (ask dir char-texts))
  (check-equal? (length char-answers) (length char-texts) "the bridge answered every string")
  (for ([text (in-list char-texts)] [a (in-list char-answers)]) (hold-tokens! e ty text a))
  (delete-directory/files dir)
  (printf "  CQL ~a: ~a texts and ~a strings asked of ANTLR (~a s):\n" (edition-name e) (length texts) (length char-texts)
          (round (/ (- (current-inexact-milliseconds) t0) 1000.0)))
  (for ([class (in-list (sort (hash-keys (tally-counts ty)) symbol<?))])
    (define n (hash-ref (tally-counts ty) class))
    (define xs (hash-ref (tally-examples ty) class))
    (define p (hash-ref (tally-published ty) class 0))
    (printf "    ~a: ~a~a~a\n" class n (if (positive? p) (format " (~a published)" p) "")
            (if (memq class agreeing) ""
                (format "   e.g. ~a" (string-join (map (lambda (s) (format "`~a`" (short s))) (take xs (min 2 (length xs)))) " ")))))
  (define failures (tally-failures ty))
  (for ([fs (in-list (group-by car failures))])
    (printf "  AGAINST (~a): ~a — ~a texts\n" (edition-name e) (car (car fs)) (length fs))
    (for ([f (in-list (take (reverse fs) (min 12 (length fs))))])
      (printf "    ~a\n      ~a\n" (short (cadr f)) (short (format "~s" (caddr f))))))
  (let ([dump (getenv "CQL_ANTLR_DUMP")])   ; for reading the differences: every one, as data
    (when dump (with-output-to-file (format "~a.~a" dump (edition-name e)) #:exists 'truncate
                 (lambda () (for ([f (in-list (reverse failures))]) (write f) (newline))))))
  (check-equal? (length failures) 0 (format "CQL ~a: every difference from ANTLR is of a named class" (edition-name e)))
  (check-true (> (hash-ref (tally-counts ty) 'read-with-the-same-nesting 0) 5000) "the corpora are read")
  ty)

(cond
  [(not (and jar (file-exists? jar) java javac))
   (printf "antlr-test: skipped — set CQL_ANTLR to antlr-4.13.2-complete.jar (java and javac on the PATH) to hold the parser to the official grammar\n")]
  [else
   (define texts
     (remove-duplicates
      (append
       (map car corpus-chunks)
       (append*
        (for/list ([g (in-list groups)])
          (case (group-kind g)
            [(expression) (map (lambda (s) (string-append expression-prefix s)) (group-texts g))]
            [(flat) (group-texts g)]
            [else (for*/list ([s (in-list (group-texts g))]
                              [ch (in-list (with-handlers ([exn:fail? (lambda (_) '())]) (definition-chunks s)))]
                              #:when (pair? ch))
                    (chunk-text s ch))]))))))
   ;; every string of up to three characters, one of each kind the token rules tell apart (as
   ;; tests/lexer-test.rkt's, but for the carriage return: ANTLR counts it as a character, the
   ;; tokenizer's places count a return and line feed as one), held for their tokens
   (define char-texts
     (let ([chars (remove #\return characters)])
       (let loop ([k 1] [strings (map string chars)] [acc '()])
         (if (> k 3) acc (loop (add1 k) (for*/list ([s (in-list strings)] [c (in-list chars)]) (string-append s (string c))) (append acc strings))))))
   ;; the gate: the grammar HL7 publishes now
   (define now (compare! current-release texts char-texts))
   ;; … and the release before it, with its own classes
   (define before (compare! previous-release texts char-texts))
   ;; the forms of the trial-use content the parser in use leaves unread are met by the corpus
   (for ([class (in-list '(trial-use-directive trial-use-equivalent-membership trial-use-set-operator-all
                           trial-use-model-definition trial-use-include-bind timezone-1.3))])
     (check-true (positive? (hash-ref (tally-counts now) class 0)) (format "CQL 2.0.0: the corpus meets ~a" class)))
   (for ([class (in-list '(cql-2.0-keyword-words cql-2.0-forms cql-2.0-marks timezone-1.3))])
     (check-true (positive? (hash-ref (tally-counts before) class 0)) (format "CQL 1.5.3: the corpus meets ~a" class)))])
