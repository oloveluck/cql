#lang racket/base

;;; antlr-test.rkt — the tokenizer and the parser in use (parser/lexer.rkt, parser/descent.rkt,
;;; written by hand) held to the lexer and parser ANTLR generates from the OFFICIAL grammar
;;; (tests/vendor/grammar/cql.g4 and the fhirpath.g4 it imports, as vendored: nothing is added to
;;; them — cql.g4's start rule `library` ends with EOF).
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
;;; fails the test.

(require rackunit racket/list racket/string racket/port racket/system racket/file racket/set racket/runtime-path
         "grammar-corpus.rkt"
         (only-in "../parser/parse.rkt" definition-chunks)
         (only-in "../parser/lexer.rkt" tokenize tok tok-type tok-val tok-position tok-span)
         (only-in "../parser/descent.rkt" descend-library refused? refused-at)
         (only-in fhir/diagnostic exn:fail:diagnostic? exn:fail:diagnostic-diagnostic diagnostic-loc loc-position))

(define-runtime-path grammar-dir "vendor/grammar")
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
;; build! : -> Path   the directory of the generated and compiled lexer, parser and bridge
(define (build!)
  (define dir (make-temporary-file "cql-antlr-~a" 'directory))
  (for ([f (in-list '("cql.g4" "fhirpath.g4"))]) (copy-file (build-path grammar-dir f) (build-path dir f)))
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

;; ---- the classes of difference ----------------------------------------------------------------------
;; A text falls in a class when it holds what the class names; each is a decision, said where
;; it is made (parser/lexer.rkt's and parser/grammar.rkt's heads).
;; lexer-class : String Asked (listof Token)|exn -> Symbol|#f
(define (lexer-class text a ours)
  (cond
    [(regexp-match? #rx"%" text) 'external-constant-percent]           ; `%` is no token here
    [(regexp-match? #rx";" text) 'semicolon]                            ; `;` is a token here alone
    ;; a quoted text whose only closing quote is escaped: no token here, a fallback there
    [(regexp-match? #rx"\\\\['\"`]" text) 'escaped-closing-quote]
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

;; place<? : Place Place -> Boolean   an offset before another, or before the end
(define (place<? a b) (and (number? a) (or (eq? b 'end) (and (number? b) (< a b)))))

;; ---- holding ----------------------------------------------------------------------------------------
(define counts (make-hash))                 ; class -> count
(define examples (make-hash))               ; class -> (listof String)
;; the characters of tests/lexer-test.rkt
(define characters (string->list " \n\r\ta_TZL1.@-+:'\"`\\/*$!=<>~;,()[]{}|&^%é\f"))
(define (count! class text)
  (hash-update! counts class add1 0)
  (hash-update! examples class (lambda (xs) (if (< (length xs) 4) (cons text xs) xs)) '()))
(define failures '())
(define (fail! what text detail)
  (set! failures (cons (list what text detail) failures)))

;; hold! : String Asked -> Void   one text and what ANTLR said of it
(define (hold! text a)
  (define ours (with-handlers ([exn:fail? (lambda (e) e)]) (tokenize text)))
  (define their-tokens (map (lambda (k) (list (their-kind (car k)) (cadr k) (caddr k))) (asked-tokens a)))
  (define our-tokens (and (list? ours) (map (lambda (t) (list (our-kind t) (start-of t) (stop-of t))) ours)))
  (cond
    ;; 1. the tokens
    [(not (and our-tokens (not (asked-lex-error a)) (equal? our-tokens their-tokens)))
     (cond
       [(and (not our-tokens) (asked-lex-error a)) (count! 'no-tokens-for-either text)]
       [(lexer-class text a ours) => (lambda (class) (count! class text))]
       [else (fail! 'tokens text (list our-tokens their-tokens))])]
    [else
     (count! 'same-tokens text)
     (define answer (descend-library ours))
     (define our-place (and (refused? answer)
                            (if (>= (refused-at answer) (length ours)) 'end (start-of (list-ref ours (refused-at answer))))))
     (cond
       ;; 2. the verdict, and 3. the token refused
       [(and (refused? answer) (positive? (asked-errors a)))
        (cond [(equal? our-place (asked-first a)) (count! 'refused-at-the-same-token text)]
              [(definition-after-statement? ours (asked-first a)) (count! 'definitions-in-any-order text)]
              ;; ANTLR reports at the token where the decision it could not make began to look
              ;; (`X as` at the end: at `as`, which `X as T` holds; a comma after a sort item, when
              ;; what follows the next item cannot stand). The parser in use names the first token
              ;; no CQL text could hold there, and tests/descent-test.rkt holds that token to the
              ;; one the published grammar's parser refuses: it lies inside what ANTLR looked at
              ;; (after its first error, and no farther than the farthest token it had looked at)
              [(and (place<? (asked-first a) our-place)
                    (or (equal? our-place (asked-farthest a)) (place<? our-place (asked-farthest a))))
               (count! 'refused-inside-ANTLRs-lookahead text)]
              [else (fail! 'place text (list our-place (asked-first a) (asked-farthest a)))])]
       [(refused? answer)
        (cond [(their-reading-class text ours) => (lambda (class) (count! class text))]
              [else (fail! 'refused-here-read-there text our-place)])]
       [(positive? (asked-errors a))
        (cond [(out-of-order? ours) (count! 'definitions-in-any-order text)]
              [else (fail! 'read-here-refused-there text (asked-first a))])]
       ;; 4. the nesting
       [else
        (define s (our-shape ours))
        (define theirs (their-spans (asked-tree a) (shape-leaves s)))
        (define their-set (for/set ([x (in-list theirs)]) (cdr x)))
        (define not-ours (filter (lambda (x) (not (or (memq (car x) unnamed-contexts) (set-member? (shape-all s) (cdr x)) (set-member? (shape-leaves s) (cdr x))))) theirs))
        (define not-theirs (for/list ([x (in-set (shape-held s))] #:unless (set-member? their-set x)) x))
        (define (shown x) (regexp-replace* #px"\\s+" (substring text (car x) (add1 (cdr x))) " "))
        (cond [(and (null? not-ours) (null? not-theirs)) (count! 'read-with-the-same-nesting text)]
              [else (fail! 'nesting text (append (map (lambda (x) (format "theirs ~a: ~a" (car x) (shown (cdr x)))) not-ours)
                                                 (map (lambda (x) (format "ours: ~a" (shown x))) not-theirs)))])])]))
;; hold-tokens! : String Asked -> Void   a string of characters: the tokens alone (where the two
;; lexers find text that is no token: at the same character)
(define (hold-tokens! text a)
  (define ours (with-handlers ([exn:fail:diagnostic? (lambda (e) (sub1 (loc-position (diagnostic-loc (exn:fail:diagnostic-diagnostic e)))))])
                 (tokenize text)))
  (define their-tokens (map (lambda (k) (list (their-kind (car k)) (cadr k) (caddr k))) (asked-tokens a)))
  (cond
    [(and (number? ours) (asked-lex-error a))
     (if (= ours (asked-lex-error a))
         (count! 'no-token-at-the-same-character text)
         (or (let ([class (lexer-class text a ours)]) (and class (count! class text) #t))
             (fail! 'lex-place text (list ours (asked-lex-error a)))))]
    [(and (list? ours) (not (asked-lex-error a))
          (equal? (map (lambda (t) (list (our-kind t) (start-of t) (stop-of t))) ours) their-tokens))
     (count! 'same-tokens-of-characters text)]
    [(lexer-class text a ours) => (lambda (class) (count! class text))]
    [else (fail! 'character-tokens text (list (if (list? ours) (map our-kind ours) ours) their-tokens (asked-lex-error a)))]))

;; their-reading-class : String (listof Token) -> Symbol|#f   why ANTLR reads a text refused here
(define (their-reading-class text toks) #f)

(define (short s) (let ([s (regexp-replace* #px"\\s+" s " ")]) (if (> (string-length s) 160) (string-append (substring s 0 160) "…") s)))

(cond
  [(not (and jar (file-exists? jar) java javac))
   (printf "antlr-test: skipped — set CQL_ANTLR to antlr-4.13.2-complete.jar (java and javac on the PATH) to hold the parser to the official grammar\n")]
  [else
   (define dir (build!))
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
   (define t0 (current-inexact-milliseconds))
   (define answers (ask dir texts))
   (check-equal? (length answers) (length texts) "the bridge answered every text")
   (for ([text (in-list texts)] [a (in-list answers)]) (hold! text a))
   ;; every string of up to three characters, one of each kind the token rules tell apart (as
   ;; tests/lexer-test.rkt's, but for the carriage return: ANTLR counts it as a character, the
   ;; tokenizer's places count a return and line feed as one), held for their tokens
   (define char-texts
     (let ([chars (remove #\return characters)])
       (let loop ([k 1] [strings (map string chars)] [acc '()])
         (if (> k 3) acc (loop (add1 k) (for*/list ([s (in-list strings)] [c (in-list chars)]) (string-append s (string c))) (append acc strings))))))
   (define char-answers (ask dir char-texts))
   (check-equal? (length char-answers) (length char-texts) "the bridge answered every string")
   (for ([text (in-list char-texts)] [a (in-list char-answers)]) (hold-tokens! text a))
   (delete-directory/files dir)
   (printf "  ~a texts asked of ANTLR (~a s):\n" (length texts) (round (/ (- (current-inexact-milliseconds) t0) 1000.0)))
   (for ([(class n) (in-hash counts)])
     (printf "    ~a: ~a~a\n" class n
             (if (memq class '(same-tokens read-with-the-same-nesting refused-at-the-same-token no-tokens-for-either same-tokens-of-characters no-token-at-the-same-character))
                 ""
                 (format "   e.g. ~a" (string-join (map (lambda (s) (format "`~a`" (short s))) (take (hash-ref examples class) (min 2 (length (hash-ref examples class))))) " ")))))
   (define by-kind (group-by car failures))
   (for ([fs (in-list by-kind)])
     (printf "  AGAINST: ~a — ~a texts\n" (car (car fs)) (length fs))
     (for ([f (in-list (take (reverse fs) (min 12 (length fs))))])
       (printf "    ~a\n      ~a\n" (short (cadr f)) (short (format "~s" (caddr f))))))
   (let ([dump (getenv "CQL_ANTLR_DUMP")])   ; for reading the differences: every one, as data
     (when dump (with-output-to-file dump #:exists 'truncate (lambda () (for ([f (in-list (reverse failures))]) (write f) (newline))))))
   (check-equal? (length failures) 0 "every difference from ANTLR is of a named class")
   (check-true (> (hash-ref counts 'read-with-the-same-nesting 0) 5000) "the corpora are read")])
