#lang racket/base

;;; descent-test.rkt — the parser in use (parser/descent.rkt, written by hand) reads exactly the
;;; published grammar (parser/grammar.rkt, brag's port of cql.g4).
;;;
;;; THE LAW. For every text below the two are given the same tokens and must give one answer:
;;; the same tree (brag's `parse-to-datum` datum, node for node), or a refusal at the same token
;;; (the end of the text counted as one). The texts:
;;;   - every distinct definition chunk of every library the repository holds (the ELM, QI-Core,
;;;     QDM and eCQM corpora, libraries/, examples/, guide.md's ```cql blocks);
;;;   - every <expression> and <output> of the HL7 suites;
;;;   - generated text (seeded, so a failure repeats): expressions grown from the grammar's
;;;     productions, small libraries of every kind of definition, token soups that are mostly
;;;     not CQL, and a group for each form the grammar once read two ways or still does;
;;;   - mutants: corpus definitions, suite expressions and generated expressions with one token
;;;     removed, doubled, swapped with its neighbour, or replaced by another;
;;;   - every sequence of up to two tokens, one token of each kind the lexer makes, every three
;;;     tokens of thirty kinds and every four of eleven, as an expression; every one token, and
;;;     every two and three of the words a definition begins with, as a library.
;;;
;;; WHERE THE GRAMMAR READS A TEXT TWO WAYS the parser in use takes the reading cql.g4 gives (the
;;; head of parser/descent.rkt lists the forms); brag's parser takes whichever of its attempts
;;; finishes first. For such a text the law is: both read it; the tree of the parser in use IS a
;;; parse of the tokens by the published grammar's rules (`derives?`, below: the grammar file is
;;; read as text and the tree checked against it, rule by rule); and the difference is one of
;;; the named forms. The test prints, form by form, on how many texts brag's parser answered
;;; otherwise — none in the libraries and the suites.
;;;
;;; A token of a kind the grammar has no rule for (`;`, `|`) is refused by brag before it reads
;;; anything, with no place; of a text that holds one the law asks only that both refuse it.
;;;
;;; Working on the parser: brag takes 2 ms and more a text. With CQL_DESCENT_TEST_CACHE naming a
;;; directory, brag's answers are kept there between runs (under the grammar file's SHA-1).

(require rackunit racket/list racket/file racket/string racket/match racket/runtime-path xml file/sha1
         (submod "../parser/parse.rkt" grammar-tree)
         (only-in "../parser/descent.rkt" descend-library refused? refused-at current-returns)
         (only-in brag/support srcloc-token? srcloc-token-token srcloc-token-srcloc token-struct? token-struct-skip?
                  token-struct-type token-struct-val))

(define-runtime-path grammar-file "../parser/grammar.rkt")

;; ---- the two parsers' answers ---------------------------------------------------------------------
;; An Answer is a Datum (the tree) | Nat (the index of the token refused; the number of tokens
;; when the text ends too soon) | 'no-rule (brag only)

;; one token of each kind the lexer makes
(define kind-texts
  '("X" "1" "2L" "'s'" "true" "@2020-01-01" "@2020-01-01T10:00:00Z" "@T10:00"
    "such that" "or less" "or more" "less than" "more than"
    "library" "version" "using" "called" "include" "public" "private" "parameter" "default"
    "codesystem" "valueset" "codesystems" "code" "concept" "from" "define" "context"
    "function" "returns" "external"
    "if" "then" "else" "case" "when" "end" "null" "not" "exists"
    "and" "or" "xor" "implies" "in" "contains" "is" "as" "cast" "convert" "to"
    "div" "mod" "union" "intersect" "except" "properly" "between" "difference" "duration"
    "before" "after" "same" "on" "of" "meets" "overlaps" "starts" "ends" "includes" "included"
    "during" "within" "start" "end" "width" "point" "per" "collapse" "expand" "singleton" "distinct" "flatten"
    "return" "where" "sort" "let" "aggregate" "starting" "all" "asc" "desc" "ascending" "descending"
    "minimum" "maximum" "predecessor" "successor"
    "with" "without" "by" "display" "occurs" "fluent" "Choice"
    "Interval" "List" "Tuple" "Code" "Concept"
    "<=" ">=" "!=" "!~" "->" "." "[" "]" "(" ")" "," ";" ":" "{" "}" "|" "&" "+" "-" "*" "/" "^" "=" "<" ">" "~"))
;; the kinds the grammar has no rule for
(define ruleless '(";" "|"))
(define sentinel (car (real-tokens (all-tokens "X"))))

;; token-key : tokens -> String   what a parse depends on: the types and values of the tokens read
(define (token-key toks)
  (format "~s" (map (lambda (k) (cons (token-struct-type k) (token-struct-val k))) (real-tokens toks))))

;; brag's answers, kept between runs when asked (the head of this file)
(define cache-file
  (let ([dir (getenv "CQL_DESCENT_TEST_CACHE")])
    (and dir (begin (make-directory* dir)
                    (build-path dir (format "brag-~a.rktd" (call-with-input-file grammar-file sha1)))))))
(define brag-answers (make-hash))
(when (and cache-file (file-exists? cache-file))
  (call-with-input-file cache-file
    (lambda (in) (let loop () (define e (read in)) (unless (eof-object? e) (hash-set! brag-answers (car e) (cdr e)) (loop))))))
(define cache-out (and cache-file (open-output-file cache-file #:exists 'append)))
;; published : tokens -> Answer   the published grammar's answer, by brag's parser
(define (published toks)
  (define key (token-key toks))
  (hash-ref brag-answers key
            (lambda ()
              (define a (brag-answer toks sentinel))
              (hash-set! brag-answers key a)
              (when cache-out (write (cons key a) cache-out) (newline cache-out) (flush-output cache-out))
              a)))
;; in-use : tokens -> Answer   the answer of the parser in use
(define (in-use toks)
  (define a (descend-library (real-tokens toks)))
  (if (refused? a) (refused-at a) a))

;; ---- the published grammar, read as text -------------------------------------------------------------
;; A Pattern is (tok Symbol Boolean) — a token's type, and whether it is cut from the tree —
;; | (rule Symbol Boolean) — a rule, and whether it is spliced where it is named — | (seq Pattern …)
;; | (alt Pattern …) | (opt Pattern) | (star Pattern) | (plus Pattern)
;; rules : Symbol -> (cons Boolean Pattern)   each rule: whether its node is always spliced, its pattern
(define rules
  (let ()
    (define text (regexp-replace* #rx";[^\n]*" (regexp-replace #rx"^#lang[^\n]*" (file->string grammar-file) "") ""))
    (define words (regexp-match* #px"\"[^\"]*\"|[A-Za-z][A-Za-z0-9-]*|[:|()*+?/@]" text))
    (define (name? w) (regexp-match? #px"^[A-Za-z]" w))
    ;; a rule begins at `name :` or `@name :`
    (define (rule-start? ws) (and (pair? ws) (name? (car ws)) (pair? (cdr ws)) (equal? (cadr ws) ":")))
    (define (starts? ws) (or (rule-start? ws) (and (pair? ws) (equal? (car ws) "@") (rule-start? (cdr ws)))))
    ;; alternatives : words -> (values Pattern words)
    (define (alternatives ws)
      (let loop ([ws ws] [alts '()])
        (define-values (s rest) (sequence ws))
        (if (and (pair? rest) (equal? (car rest) "|"))
            (loop (cdr rest) (cons s alts))
            (values (let ([all (reverse (cons s alts))]) (if (null? (cdr all)) (car all) (cons 'alt all))) rest))))
    (define (sequence ws)
      (let loop ([ws ws] [items '()])
        (cond [(or (null? ws) (member (car ws) '("|" ")")) (starts? ws)) (values (cons 'seq (reverse items)) ws)]
              [else (define-values (i rest) (item ws)) (loop rest (cons i items))])))
    (define (item ws)
      (define-values (base rest)
        (match ws
          [(list* "/" (? string? w) more) (values `(tok ,(string->symbol (string-trim w "\"")) #t) more)]
          [(list* "@" (? name? w) more) (values `(rule ,(string->symbol w) #t) more)]
          [(list* "(" more) (define-values (p after) (alternatives more)) (values p (cdr after))]
          [(list* (? name? w) more) (values (if (regexp-match? #px"^[A-Z]+$" w) `(tok ,(string->symbol w) #f) `(rule ,(string->symbol w) #f)) more)]
          [(list* w more) (values `(tok ,(string->symbol (string-trim w "\"")) #f) more)]))
      (match rest
        [(list* "*" more) (values `(star ,base) more)]
        [(list* "+" more) (values `(plus ,base) more)]
        [(list* "?" more) (values `(opt ,base) more)]
        [_ (values base rest)]))
    (let loop ([ws words] [table (hasheq)])
      (cond [(null? ws) table]
            [else
             (define spliced? (equal? (car ws) "@"))
             (define ws* (if spliced? (cdr ws) ws))
             (define-values (p rest) (alternatives (cddr ws*)))
             (loop rest (hash-set table (string->symbol (car ws*)) (cons spliced? p)))]))))

;; derives? : Datum (listof token-struct) -> Boolean   the tree is a parse of exactly these tokens
;; by the published grammar's rules (the tree guides the reading: each node by its rule, each
;; leaf by its token, the cut tokens where the rule has them)
(define (derives? tree tokens)
  ;; matches : Pattern (listof Datum) tokens -> (listof (cons kids tokens))   the ways the pattern
  ;; reads a prefix of the children and of the tokens: what is left of each
  (define (matches p kids toks)
    (match p
      [`(tok ,type ,cut?)
       (cond [(not (and (pair? toks) (eq? (token-struct-type (car toks)) type))) '()]
             [cut? (list (cons kids (cdr toks)))]
             [(and (pair? kids) (equal? (car kids) (token-struct-val (car toks)))) (list (cons (cdr kids) (cdr toks)))]
             [else '()])]
      [`(rule ,name ,spliced-here?)
       (define r (hash-ref rules name))
       (cond [(or spliced-here? (car r)) (matches (cdr r) kids toks)]
             [(and (pair? kids) (pair? (car kids)) (eq? (car (car kids)) name))
              (for/list ([st (in-list (matches (cdr r) (cdr (car kids)) toks))] #:when (null? (car st)))
                (cons (cdr kids) (cdr st)))]
             [else '()])]
      [`(seq ,ps ...)
       (for/fold ([states (list (cons kids toks))]) ([q (in-list ps)])
         (remove-duplicates (append-map (lambda (st) (matches q (car st) (cdr st))) states)))]
      [`(alt ,ps ...) (remove-duplicates (append-map (lambda (q) (matches q kids toks)) ps))]
      [`(opt ,q) (cons (cons kids toks) (matches q kids toks))]
      [`(plus ,q) (append-map (lambda (st) (matches `(star ,q) (car st) (cdr st))) (matches q kids toks))]
      [`(star ,q)
       (let loop ([frontier (list (cons kids toks))] [seen (list (cons kids toks))])
         (define next (remove* seen (remove-duplicates (append-map (lambda (st) (matches q (car st) (cdr st))) frontier))))
         (if (null? next) seen (loop next (append seen next))))]))
  (and (pair? tree) (eq? (car tree) 'cql-library)
       (for/or ([st (in-list (matches (cdr (hash-ref rules 'cql-library)) (cdr tree) tokens))])
         (and (null? (car st)) (null? (cdr st))))
       #t))

;; ---- the forms the grammar reads two ways ----------------------------------------------------------
;; count-of : Datum Symbol -> Nat   the nodes of a tree with this head
(define (count-of tree head)
  (if (pair? tree) (+ (if (eq? (car tree) head) 1 0) (for/sum ([k (in-list (cdr tree))]) (count-of k head))) 0))
;; from-sources : Datum -> Nat   the sources of the queries that have several
(define (from-sources tree)
  (cond [(not (pair? tree)) 0]
        [else (+ (if (eq? (car tree) 'query)
                     (let ([n (count (lambda (k) (and (pair? k) (eq? (car k) 'source-clause))) (cdr tree))]) (if (> n 1) n 0))
                     0)
                 (for/sum ([k (in-list (cdr tree))]) (from-sources k)))]))
;; clauses-flat : Datum -> (listof Any)   a tree's heads and leaves in order, without what only
;; says WHICH query reads a clause: the query nodes themselves and the open/closed forms
(define ownership-heads
  '(query bare-query query-tail type-expr unary-expr unary-open interval-prefix interval-prefix-open comp-tail comp-tail-open
    timing-rel timing-rel-open))
(define (clauses-flat tree)
  (cond [(not (pair? tree)) (list tree)]
        [else
         (define head (let ([s (symbol->string (car tree))])
                        (cond [(memq (car tree) ownership-heads) #f]
                              [(regexp-match #rx"^(.*)-(open|expr)$" s) => (lambda (m) (string->symbol (cadr m)))]
                              [else (car tree)])))
         (append (if head (list head) '()) (append-map clauses-flat (cdr tree)))]))
;; form-of : Datum Datum -> Symbol   how two trees of one text differ: one of the named forms, or 'other
(define (form-of ours theirs)
  (cond [(not (= (count-of ours 'let-item) (count-of theirs 'let-item))) 'comma-after-a-let-item]
        [(not (= (count-of ours 'sort-item) (count-of theirs 'sort-item))) 'comma-after-a-sort-item]
        [(not (= (from-sources ours) (from-sources theirs))) 'comma-after-a-from-source]
        [(equal? (clauses-flat ours) (clauses-flat theirs)) 'clause-after-a-nested-query]
        [else 'other]))

;; ---- holding the two together --------------------------------------------------------------------
;; A Tally is (tally label texts trees refusals otherwise disagreements): how many texts, how
;; many read with one tree, how many refused at one token, on how many (form -> count) brag's
;; parser read another tree, and the texts on which the law does not hold
(struct tally (label [texts #:mutable] [trees #:mutable] [refusals #:mutable] otherwise [disagreements #:mutable]))
(define (new-tally label) (tally label 0 0 0 (make-hasheq) '()))
(define (disagree! t text ours theirs)
  (set-tally-disagreements! t (cons (list text ours theirs) (tally-disagreements t))))
;; hold! : Tally String tokens -> Void   one text, held to the law
(define (hold! t text toks)
  (define ours (in-use toks))
  (define theirs (published toks))
  (set-tally-texts! t (add1 (tally-texts t)))
  (cond
    [(eq? theirs 'no-rule) (if (pair? ours) (disagree! t text ours theirs) (set-tally-refusals! t (add1 (tally-refusals t))))]
    [(equal? ours theirs) (if (pair? ours)
                              (set-tally-trees! t (add1 (tally-trees t)))
                              (set-tally-refusals! t (add1 (tally-refusals t))))]
    [(and (pair? ours) (pair? theirs))
     (define form (form-of ours theirs))
     (if (and (not (eq? form 'other)) (derives? ours (real-tokens toks)))
         (hash-update! (tally-otherwise t) form add1 0)
         (disagree! t text ours theirs))]
    [else (disagree! t text ours theirs)]))
;; hold-expression! : Tally String -> Void   a text as an expression; one that does not lex is no one's
(define (hold-expression! t text)
  (define toks (with-handlers ([exn:fail? (lambda (_) #f)]) (all-tokens (string-append "define __expr__: " text))))
  (when toks (hold! t text toks)))
;; hold-library! : Tally String -> Void   a text as a library, chunk by chunk as parse.rkt reads it
(define (hold-library! t text)
  (define chunks (with-handlers ([exn:fail? (lambda (_) #f)]) (definition-chunks (open-input-string text))))
  (when chunks (for ([ch (in-list chunks)]) (hold! t (tokens-text ch) ch))))
;; tokens-text : tokens -> String   the tokens' values, for a report
(define (tokens-text toks) (string-join (map (lambda (k) (format "~a" (token-struct-val k))) (real-tokens toks)) " "))

(define clock (current-inexact-milliseconds))
;; report : Tally -> Void   prints the group's counts; fails on a text that breaks the law
(define (report t)
  (define otherwise (for/sum ([(_ n) (in-hash (tally-otherwise t))]) n))
  (printf "  ~a: ~a texts — ~a the same tree, ~a refused at the same token~a, ~a against the law  [~a s]\n"
          (tally-label t) (tally-texts t) (tally-trees t) (tally-refusals t)
          (if (zero? otherwise)
              ""
              (format ", ~a read otherwise by brag's parser (~a)" otherwise
                      (string-join (for/list ([(form n) (in-hash (tally-otherwise t))]) (format "~a: ~a" form n)) ", ")))
          (length (tally-disagreements t))
          (/ (round (/ (- (current-inexact-milliseconds) clock) 100.0)) 10.0))
  (set! clock (current-inexact-milliseconds))
  (define (short a) (let ([s (format "~s" a)]) (if (> (string-length s) 300) (string-append (substring s 0 300) "…") s)))
  (for ([d (in-list (take (reverse (tally-disagreements t)) (min 8 (length (tally-disagreements t)))))])
    (printf "    ~a\n      in use    ~a\n      published ~a\n" (short (car d)) (short (cadr d)) (short (caddr d))))
  (check-equal? (length (tally-disagreements t)) 0 (tally-label t)))
(define (otherwise-count t) (for/sum ([(_ n) (in-hash (tally-otherwise t))]) n))

;; ---- the libraries ------------------------------------------------------------------------------
(define cql-root (collection-path "cql"))
;; every .cql file of the repository (the vendored corpora, libraries/, examples/), a `#lang cql`
;; line left out, and the guide's ```cql blocks
(define library-texts
  (append
   (for/list ([f (in-directory cql-root)]
              #:when (regexp-match? #rx"[.]cql$" (path->string f))
              #:unless (regexp-match? #rx"/compiled/" (path->string f)))
     (regexp-replace #rx"^#lang[^\n]*" (file->string f) ""))
   (regexp-match* #px"```cql\n(.*?)```" (file->string (build-path cql-root "guide.md")) #:match-select cadr)))

;; every distinct definition chunk. One longer than `long-chunk` tokens is not given to brag (it
;; takes half a minute on the longest list): the parser in use must read it.
(define long-chunk 400)
(define corpus-chunks
  (let ([seen (make-hash)])
    (for*/list ([s (in-list library-texts)]
                [ch (in-list (definition-chunks (open-input-string s)))]
                [key (in-value (token-key ch))]
                #:unless (hash-ref seen key #f))
      (hash-set! seen key #t)
      ch)))
(define chunks (new-tally "definition chunks of the libraries"))
(define long-chunks
  (for/fold ([long 0]) ([ch (in-list corpus-chunks)])
    (cond [(> (length (real-tokens ch)) long-chunk)
           (check-true (pair? (in-use ch)) (substring (tokens-text ch) 0 80))
           (add1 long)]
          [else (hold! chunks (tokens-text ch) ch) long])))
(report chunks)
(printf "    (and ~a chunks of more than ~a tokens, read by the parser in use alone)\n" long-chunks long-chunk)
(check-true (> (tally-texts chunks) 4000) "the corpora are there")
(check-equal? (tally-trees chunks) (tally-texts chunks) "every definition of the libraries reads, with brag's tree")
;; … and with a hundredth of the returns to a choice that the parser allows itself
(check-equal? (for/sum ([ch (in-list corpus-chunks)])
                (if (equal? (in-use ch) (parameterize ([current-returns 100]) (in-use ch))) 0 1))
              0 "no definition of the libraries needs a hundred returns")

;; ---- the HL7 suites -----------------------------------------------------------------------------
;; every <expression> and <output> text, as the harness reads them
(define (elem-text e)
  (string-trim (apply string-append (for/list ([c (element-content e)] #:when (pcdata? c)) (pcdata-string c)))))
(define (suite-texts doc)
  (let loop ([x (document-element doc)])
    (cond [(and (element? x) (memq (element-name x) '(expression output))) (list (elem-text x))]
          [(element? x) (append-map loop (element-content x))]
          [else '()])))
(define suite-dir (build-path cql-root "tests" "vendor" "cql-tests"))
(define hl7-texts
  (remove-duplicates
   (append* (for/list ([f (in-list (directory-list suite-dir #:build? #t))] #:when (regexp-match? #rx"[.]xml$" (path->string f)))
              (suite-texts (call-with-input-file f read-xml))))))
(define suites (new-tally "HL7 suite expressions and outputs"))
(for ([s (in-list hl7-texts)]) (hold-expression! suites s))
(report suites)
(check-true (> (tally-texts suites) 2000))
(check-equal? (otherwise-count suites) 0 "no suite text is read two ways")

;; ---- generated ----------------------------------------------------------------------------------
;; grown from the grammar: a pseudo-random generator with a fixed seed, so a failure repeats
(define rng (make-pseudo-random-generator))
(parameterize ([current-pseudo-random-generator rng]) (random-seed 20261114))
(define (pick xs) (list-ref xs (random (length xs) rng)))
(define (chance n) (< (random 100 rng) n))
(define (some n gen) (string-join (for/list ([_ (in-range n)]) (gen)) ", "))

(define names '("X" "Y" "\"Quoted Name\"" "code" "concept" "Lib.\"Def\"" "P" "E" "$this" "in" "is"))
(define literals
  '("1" "0.50" "42L" "'text'" "true" "false" "null" "@2014-01-25" "@2014-01-25T14:30:00.0Z" "@T12:00"
    "5 'mg'" "3 days" "1 year" "1 'cm':2 'cm'" "2 years"))
(define types '("Integer" "System.Decimal" "FHIR.Quantity" "List<Integer>" "Interval<DateTime>"
                "Tuple { a Integer, b List<String> }" "Choice<Integer, String>" "Code" "Concept" "code"))
(define binary-ops '("implies" "or" "xor" "and" "in" "contains" "=" "!=" "~" "!~" "<=" ">=" "<" ">"
                     "union" "intersect" "except" "+" "-" "&" "*" "/" "div" "mod" "^"))
(define timing-phrases
  '("before" "after" "on or before" "on or after" "before or on" "after or on" "same as" "same day as"
    "same month or before" "same year or after" "during" "during day of" "properly during" "included in"
    "properly included in month of" "includes" "properly includes" "includes start" "meets" "meets before"
    "meets after day of" "overlaps" "overlaps before" "overlaps after year of" "starts" "ends" "starts day of"
    "in day of" "contains month of" "within 3 days of" "properly within 1 year of end" "3 days or less before"
    "1 year or more after" "less than 2 hours before" "more than 1 day after start" "starts before"
    "ends after or on" "starts same day as" "occurs during" "starts 3 days or less on or after day of"
    "ends 1 hour or less before start" "starts 1 day before" "ends 2 days after" "occurs 1 day before"
    "starts within 3 days of" "ends properly during" "before start" "after end" "starts before start of"))
(define retrieves
  '("[Encounter]" "[\"Encounter\": \"VS\"]" "[Condition: code in \"VS\"]" "[Observation: code ~ \"C\"]"
    "[Observation: value.coding = \"C\"]" "[P -> Encounter]" "[X.y -> Observation: \"VS\"]" "[Code]"))
(define aliases '("a" "b" "E" "x" "y" "a" "b" "E" "x" "code" "in"))      ; the last two are no aliases

(define (gen-source depth)
  (format "~a ~a" (pick (list (pick retrieves) (format "(~a)" (gen-expr (sub1 depth))) (pick names) "A.b.c")) (pick aliases)))
(define (gen-tail depth)
  (define (sub) (gen-expr (sub1 depth)))
  (define (let-item) (format "~a: ~a" (pick '("l" "m")) (sub)))
  (define (sort-item) (format "~a~a" (gen-unary (sub1 depth)) (pick '("" " asc" " desc"))))
  (define clauses
    (list (and (chance 25) (format "let ~a" (some (add1 (random 2 rng)) let-item)))
          (and (chance 30) (format "~a ~a such that ~a" (pick '("with" "without")) (gen-source (sub1 depth)) (sub)))
          (and (chance 50) (format "where ~a" (sub)))
          (and (chance 40)
               (if (chance 70)
                   (format "return ~a~a" (pick '("" "all " "distinct ")) (sub))
                   (format "aggregate ~aR~a: ~a" (pick '("" "distinct " "all "))
                           (if (chance 50) (format " starting ~a" (sub)) "") (sub))))
          (and (chance 30)
               (if (chance 30)
                   (format "sort ~a" (pick '("asc" "desc" "ascending" "descending")))
                   (format "sort by ~a" (some (add1 (random 2 rng)) sort-item))))))
  (string-join (filter values clauses) " "))
(define (gen-unary depth)
  (cond
    [(or (<= depth 0) (chance 30)) (if (chance 50) (pick literals) (pick names))]
    [else
     (case (random 12 rng)
       [(0) (format "~a.~a" (gen-unary (sub1 depth)) (pick '("value" "start" "end" "code" "display" "contains" "where(true)" "f()" "g(1, 2)")))]
       [(1) (format "~a[~a]" (gen-unary (sub1 depth)) (gen-expr (sub1 depth)))]
       [(2) (format "(~a)" (gen-expr (sub1 depth)))]
       [(3) (format "~a(~a)" (pick '("F" "Count" "Lib.F" "code")) (some (random 3 rng) (lambda () (gen-expr (sub1 depth)))))]
       [(4) (format "~a ~a" (pick '("not" "exists" "-" "+" "distinct" "flatten" "collapse" "expand" "start of" "end of"
                                    "width of" "point from" "singleton from" "predecessor of" "successor of" "year from"
                                    "duration in days of" "date from"))
                    (gen-unary (sub1 depth)))]
       [(5) (pick retrieves)]
       [(6) (format "Interval~a~a, ~a~a" (pick '("[" "(")) (gen-expr (sub1 depth)) (gen-expr (sub1 depth)) (pick '("]" ")")))]
       [(7) (pick (list (format "{ ~a }" (some (random 3 rng) (lambda () (gen-expr (sub1 depth)))))
                        (format "List<Integer> { ~a }" (some (random 3 rng) (lambda () (gen-expr (sub1 depth)))))
                        (format "Tuple { a: ~a, start: ~a }" (gen-expr (sub1 depth)) (gen-expr (sub1 depth)))
                        (format "{ a: ~a }" (gen-expr (sub1 depth))) "{ : }" "{}"
                        (format "System.Quantity { value: ~a, unit: 'mg' }" (gen-expr (sub1 depth)))
                        (format "Code { code: ~a }" (gen-expr (sub1 depth))) "Concept { }"
                        "Code '1' from \"CS\" display 'd'" "Code '1' from \"CS\"" "Code '1' from L.\"CS\""
                        "Concept { Code '1' from \"CS\", Code '2' from L.\"CS\" display 'x' } display 'c'"
                        (format "~a ~a" (pick '("minimum" "maximum")) (pick types))))]
       [(8) (format "~a ~a and ~a" (pick '("duration in days between" "difference in months between" "days between" "X between"))
                    (gen-unary (sub1 depth)) (gen-unary (sub1 depth)))]
       [(9) (format "~a ~a ~a" (pick '("cast" "convert")) (gen-unary (sub1 depth)) (pick (list (format "as ~a" (pick types)) (format "to ~a" (pick types)) "to 'mg'" "to days")))]
       [(10) (format "case ~a~a else ~a end" (if (chance 40) (format "~a " (gen-expr (sub1 depth))) "")
                     (string-join (for/list ([_ (in-range (add1 (random 2 rng)))]) (format "when ~a then ~a" (gen-expr (sub1 depth)) (gen-expr (sub1 depth)))) " ")
                     (gen-expr (sub1 depth)))]
       [else (gen-source depth)])]))
(define (gen-expr depth)
  (cond
    [(or (<= depth 0) (chance 20)) (gen-unary depth)]
    [else
     (case (random 9 rng)
       [(0 1 2) (format "~a ~a ~a" (gen-expr (sub1 depth)) (pick binary-ops) (gen-expr (sub1 depth)))]
       [(3) (format "~a ~a ~a" (gen-unary (sub1 depth)) (pick timing-phrases) (gen-unary (sub1 depth)))]
       [(4) (format "~a ~a" (gen-unary (sub1 depth))
                    (pick (list (format "is ~a" (pick types)) (format "as ~a" (pick types)) "is null" "is not null" "is true" "is not false")))]
       [(5) (format "if ~a then ~a else ~a" (gen-expr (sub1 depth)) (gen-expr (sub1 depth)) (gen-expr (sub1 depth)))]
       [(6 7) (format "~a ~a" (gen-source depth) (gen-tail depth))]
       [else (format "from ~a ~a" (some (add1 (random 2 rng)) (lambda () (gen-source (sub1 depth)))) (gen-tail depth))])]))

(define generated-expressions (append (for/list ([_ (in-range 2750)]) (gen-expr 3)) (for/list ([_ (in-range 250)]) (gen-expr 4))))
(define generated (new-tally "generated expressions"))
(for ([s (in-list (remove-duplicates generated-expressions))]) (hold-expression! generated s))
(report generated)
(check-true (> (tally-trees generated) 1000) "the generator writes mostly CQL")

;; libraries: a header and definitions of every kind, in any order
(define (gen-definition)
  (case (random 10 rng)
    [(0) (format "using ~a~a" (pick '("FHIR" "QDM" "Lib.Model")) (pick '("" " version '4.0.1'" " version '1' called M")))]
    [(1) (format "include ~a~a" (pick '("FHIRHelpers" "Lib.Common")) (pick '("" " version '4.0.1'" " called H" " version '1' called C")))]
    [(2) (format "~aparameter ~a~a~a" (pick '("" "private " "public ")) (pick '("P" "\"Measurement Period\""))
                 (pick '("" " Integer" " Interval<DateTime>" " List<Tuple { a Integer }>" " code"))
                 (if (chance 50) (format " default ~a" (gen-expr 2)) ""))]
    [(3) (format "~acodesystem \"CS\": 'http://cs'~a" (pick '("" "private ")) (pick '("" " version '1'")))]
    [(4) (format "valueset \"VS\": 'urn:oid:1'~a~a" (pick '("" " version '2'")) (pick '("" " codesystems { \"CS\", L.\"CS2\" }")))]
    [(5) (format "code \"C\": '123' from ~a~a" (pick '("\"CS\"" "L.\"CS\"")) (pick '("" " display 'c'")))]
    [(6) (format "concept \"K\": { \"C\", L.\"D\" }~a" (pick '("" " display 'k'")))]
    [(7) (format "context ~a" (pick '("Patient" "Unfiltered" "FHIR.Patient")))]
    [(8) (format "define ~a~a(~a)~a: ~a" (pick '("function " "fluent function " "private function " "public fluent function "))
                 (pick '("F" "\"Fn\"" "version" "start"))
                 (pick '("" "a Integer" "a Integer, b List<FHIR.Observation>" "code code"))
                 (pick '("" " returns Boolean" " returns Interval<Date>"))
                 (if (chance 20) "external" (gen-expr 3)))]
    [else (format "define ~a~a: ~a" (pick '("" "private " "public ")) (pick '("X" "\"A Def\"" "code")) (gen-expr 3))]))
;; one in ten definitions is indented: it is then read with the one before it, in one chunk
(define (gen-library)
  (string-append (if (chance 50) "library L version '1.0'\n" "")
                 (string-join (for/list ([_ (in-range (add1 (random 4 rng)))])
                                (string-append (if (chance 10) "  " "") (gen-definition)))
                              "\n")))
(define generated-libraries (new-tally "generated libraries, by chunk"))
(for ([s (in-list (remove-duplicates (for/list ([_ (in-range 600)]) (gen-library))))]) (hold-library! generated-libraries s))
(report generated-libraries)
(check-true (> (tally-trees generated-libraries) 500) "the generator writes mostly CQL definitions")

;; a token soup: the pieces of CQL, in no particular order
(define pieces (append binary-ops names literals
                       '("." "(" ")" "[" "]" "," ":" "{" "}" "->" "is" "as" "null" "not" "exists" "if" "then"
                         "else" "case" "when" "end" "where" "return" "sort" "by" "let" "with" "such that" "from"
                         "start" "of" "day" "days" "before" "after" "on" "or" "same" "starts" "ends" "between"
                         "Interval" "List" "Tuple" "Code" "Concept" "distinct" "flatten" "3" "or less" "within"
                         "properly" "during" "included" "includes" "a" "E" "[Encounter]" "convert" "cast" "to")))
(define soups (new-tally "token soups"))
(for ([s (in-list (remove-duplicates (for/list ([_ (in-range 3000)])
                                       (string-join (for/list ([_ (in-range (add1 (random 8 rng)))]) (pick pieces)) " "))))])
  (hold-expression! soups s))
(report soups)
;; … and soups of every kind of token
(define kind-soups (new-tally "soups of every kind of token"))
(for ([s (in-list (remove-duplicates (for/list ([_ (in-range 2000)])
                                       (string-join (for/list ([_ (in-range (+ 3 (random 4 rng)))]) (pick kind-texts)) " "))))])
  (hold-expression! kind-soups s))
(report kind-soups)

;; ---- a group for each form ------------------------------------------------------------------------
;; texts written to meet each form the grammar read two ways (and reads one way now), or still
;; reads two ways; `pattern` picks one of each (a b …) in order and joins them
(define (pattern . parts) (string-join (filter (lambda (s) (not (string=? s ""))) (map (lambda (p) (if (list? p) (pick p) p)) parts)) " "))
(define (form-group label n gen)
  (define t (new-tally label))
  (for ([s (in-list (remove-duplicates (for/list ([_ (in-range n)]) (gen))))]) (hold-expression! t s))
  (report t)
  t)
(define operand '("X" "(X)" "[A]" "X.y" "f(x)" "1" "'s'" "{ 1 }" "in" "X x"))
(define clause-tails
  '("return 1" "sort asc" "sort by z" "where p" "let m: 1" "with D d such that t" "aggregate g: 1"
    "return 1 sort asc" "where p return 1" "where p sort asc" "where p return 1 sort asc" "let m: 1 where p"
    "let m: 1 return 1" "with D d such that t where p" "let m: 1 with D d such that t" "where p where q"
    "return 1 return 2" "sort asc sort asc" "where p return 1 return 2" "return 1 where p" "sort asc return 1"
    "let m: 1 let n: 2" "return C c return 1" "where C c sort asc" "return C c return 1 sort asc"
    "where C c return 1 return 2 return 3" "let n: C c where p where q" ""))
(define outer-clauses '("where" "return" "let l:" "with C c such that" "aggregate r:" "where 1 +" "return exists"
                        "where not" "where X between Y and" "return start of" "where if x then y else" "return distinct"
                        "where x in" "sort by" "aggregate r starting"))

;; a clause after a query at the end of an enclosing query's clause (still read two ways)
(define nested-clauses
  (form-group "a clause after a nested query" 500
              (lambda () (pattern '("A a" "from A a" "from A a, Z z" "(A a") outer-clauses '("B b" "from B b" "[B] b" "(B) b" "B.x b") clause-tails
                                  '("" "" "" ")" "+ 1" "and 2")))))
;; a comma after a let item, a sort item, a from source, inside brackets (still read two ways)
(define commas
  (form-group "a comma that a clause or the brackets could take" 500
              (lambda () (pattern '("{" "{ k:" "{ 1," "F(" "Interval[" "{ k: 1, j:" "Tuple { k:" "List {" "")
                                  '("X x let m: 1" "X x sort by a" "from X x" "X x where Y y let m: 1" "X x return Y y sort by a"
                                    "X x let m: Y y sort by a" "X x let m: from Y y" "X x return from Y y" "X x sort by a asc")
                                  '("," ", n:" "") '("b" "2" "Y y" "b + 1" "Z z where p" "Z z return 1" "b asc" "W w" "")
                                  '("," ", o:" "") '("c" "3" "V v" "c + 1" "V v sort by d, e" "")
                                  '("where p" "return 1" "sort asc" "" "" "") '("}" ")" "]" "" ", 9 }" ", q: 9 }")))))
;; `return distinct`, `distinct`/`flatten` before a source and its alias
(define distincts
  (form-group "distinct and flatten" 300
              (lambda () (pattern '("" "X x return" "X x return all" "exists" "{" "1 +" "start of" "distinct")
                                  '("distinct" "flatten") '("X x" "(xs) x" "[A] a" "A.b c" "X" "from X x" "not X x" "X x where p" "if a then b else c")
                                  '("" "" ".f()" "[1]" ".g" "where p" "+ 1" "is null" "sort asc" "union Y" "}")))))
;; `starts`/`ends` before a quantity
(define starts-ends
  (form-group "starts and ends before a quantity" 300
              (lambda () (pattern '("A" "A.b" "(A)") '("starts" "ends" "occurs" "starts properly" "") '("1" "3 days" "1 'h'" "2 hours or less" "less than 1 day" "day of" "")
                                  '("before" "after" "on or before" "after or on" "+ 2" "" "of" "within 2 days of" "during" "same day as")
                                  '("B" "day of B" "start B" "end of B" "") '("" "" "before C" "and D" "+ 1")))))
;; `duration`/`difference in … between A and B` and what follows B (read one way now: B is one
;; term, and an operator after it applies to the whole)
(define betweens
  (form-group "duration and difference between" 400
              (lambda () (pattern '("" "" "" "1 +" "cast" "X x sort by" "start of" "-" "X between" "convert" "X union" "X >" "exists" "(" "X x where" "not")
                                  '("duration in days between" "difference in months between" "duration in in between")
                                  '("A" "A + 1" "A.b" "- A" "A a") "and" '("B" "B.c" "- B" "B b" "(B + 1)" "f(B)")
                                  '("" "+ 1" "* 2" "^ 2" "is null" "as Integer" "> 1" "and C" "in C" "union C" ".x" "[0]" "between 1 and 2")
                                  '("" "" "as T" "to T" "and Z" "+ 1" "asc")))))
;; `minimum`/`maximum` of a type and a code selector, with a dot after (read one way now: the dot is the name's)
(define dotted
  (form-group "minimum, maximum and Code … from, with a dot after" 300
              (lambda () (pattern '("" "1 +" "exists" "{") '("minimum" "maximum" "Code '1' from" "Concept { Code '1' from")
                                  '("A" "A.B" "A.B.c" "List<A.b>" "Code" "System.Decimal" "A display 'x'" "A.B display 'x'" "in" "A.code")
                                  '("" "" ".y" "[1]" ".f(1)" "+ 1" "is T" "}" "} display 'c'" "}.x" "} [1]" ", Code '2' from B }")))))
;; the keywords that are also names, where a unit, an alias or an operator could stand (read one
;; way now: no unit, no alias)
(define keyword-names
  (form-group "as, is, in, contains, code and concept after a number or a source" 500
              (lambda () (pattern '("5" "5.0" "X" "(X)" "[A]" "X.y" "f(x)" "in" "5 days" "X x") '("in" "contains" "is" "as" "code" "concept")
                                  '("" "X" "- 1" "+ 1" "[A]" "[1]" "in X" "in" "is null" "null" "day of X" "3 days before X" "T" "as T"
                                    ".x" "and y" "code" ": 6 in" "not null" "List<T>" "where p" "(1)" "{ a: 1 }" "from Y")
                                  '("" "" "" "+ 2" "in Z" "is null" "* 2" "= 2")))))

;; ---- mutants ------------------------------------------------------------------------------------
;; texts that are CQL, each with one token removed, doubled, swapped with its neighbour or
;; replaced by a token of another kind
;; token-texts : String tokens -> (listof String)   each read token as the text writes it
(define (token-texts text toks)
  (for/list ([t (in-list toks)] #:when (pair? (real-tokens (list t))))
    (define sl (srcloc-token-srcloc t))
    (substring text (sub1 (srcloc-position sl)) (+ (sub1 (srcloc-position sl)) (srcloc-span sl)))))
;; mutant : (listof String) -> String
(define (mutant words)
  (define n (length words))
  (define i (random n rng))
  (string-join
   (case (random 4 rng)
     [(0) (append (take words i) (drop words (add1 i)))]
     [(1) (append (take words (add1 i)) (drop words i))]
     [(2) (if (< (add1 i) n)
              (append (take words i) (list (list-ref words (add1 i)) (list-ref words i)) (drop words (+ i 2)))
              (append (take words i) (list (pick kind-texts))))]
     [else (append (take words i) (list (pick kind-texts)) (drop words (add1 i)))])
   " "))
(define mutants (new-tally "mutants of definitions and expressions"))
;; of the corpus: the definitions of up to 60 tokens, one in six of them
(for ([s (in-list library-texts)])
  (define chunks (definition-chunks (open-input-string s)))
  (for ([ch (in-list chunks)] #:when (and (<= 4 (length (real-tokens ch)) 60) (zero? (random 6 rng))))
    (hold-library! mutants (mutant (token-texts s ch)))))
;; of the suites' expressions (one in two) and of the generated ones (one in three)
(for ([s (in-list (append (filter (lambda (_) (chance 50)) hl7-texts) (filter (lambda (_) (chance 33)) generated-expressions)))])
  (define toks (with-handlers ([exn:fail? (lambda (_) #f)]) (all-tokens s)))
  (when (and toks (pair? (real-tokens toks))) (hold-expression! mutants (mutant (token-texts s toks)))))
(report mutants)
(check-true (> (tally-texts mutants) 2000))
(check-true (> (tally-refusals mutants) 1000) "most mutants are no CQL")

;; ---- every short sequence -----------------------------------------------------------------------
;; one token of each kind: every one and every two, as an expression
(define pairs (new-tally (format "every sequence of up to two tokens of ~a kinds, as an expression" (length kind-texts))))
(for ([a (in-list kind-texts)])
  (hold-expression! pairs a)
  (for ([b (in-list kind-texts)]) (hold-expression! pairs (string-append a " " b))))
(report pairs)
(check-equal? (tally-texts pairs) (+ (length kind-texts) (* (length kind-texts) (length kind-texts))))
(check-true (> (tally-trees pairs) 100) "some pairs are expressions")
;; every three tokens of thirty kinds, and every four of eleven
(define (sequences kinds n)
  (if (zero? n) '(()) (for*/list ([k (in-list kinds)] [rest (in-list (sequences kinds (sub1 n)))]) (cons k rest))))
(define thirty '("X" "1" "'s'" "(" ")" "[" "]" "{" "}" "," ":" "." "+" "in" "is" "as" "code" "distinct" "from" "return"
                 "where" "sort" "start" "of" "between" "and" "Code" "starts" "before" "->"))
(define eleven '("X" "1" "(" ")" "," ":" "." "{" "in" "distinct" "return"))
(define triples (new-tally (format "every three tokens of ~a kinds, as an expression" (length thirty))))
(for ([ws (in-list (sequences thirty 3))]) (hold-expression! triples (string-join ws " ")))
(report triples)
(check-equal? (tally-texts triples) (expt (length thirty) 3))
(define fours (new-tally (format "every four tokens of ~a kinds, as an expression" (length eleven))))
(for ([ws (in-list (sequences eleven 4))]) (hold-expression! fours (string-join ws " ")))
(report fours)
(check-equal? (tally-texts fours) (expt (length eleven) 4))
;; as a library: every one token, and every two and three of the words a definition begins with
(define definition-words
  '("library" "using" "include" "public" "private" "parameter" "codesystem" "valueset" "code" "concept" "context" "define"
    "X" "'s'" ":" "." "version" "called" "default" "function" "fluent" "from" "display" "{" "}" "(" ")" "1" "codesystems" "external"))
(define library-sequences (new-tally "every one token, and every two and three definition words, as a library"))
(define (hold-flat! t text)                    ; the whole text as one chunk
  (define toks (with-handlers ([exn:fail? (lambda (_) #f)]) (all-tokens text)))
  (when toks (hold! t text toks)))
(for ([a (in-list kind-texts)]) (hold-flat! library-sequences a))
(for* ([a (in-list definition-words)] [b (in-list definition-words)])
  (hold-flat! library-sequences (string-append a " " b))
  (for ([c (in-list definition-words)] #:when (member a '("define" "parameter" "code" "using" "context" "library" "public")))
    (hold-flat! library-sequences (string-append a " " b " " c))))
(report library-sequences)

;; ---- what brag's parser read otherwise, in all ----------------------------------------------------
(define groups (list chunks suites generated generated-libraries soups kind-soups nested-clauses commas distincts starts-ends
                     betweens dotted keyword-names mutants pairs triples fours library-sequences))
(printf "  in all: ~a texts, ~a with the same tree, ~a refused at the same token; read otherwise by brag's parser:\n"
        (for/sum ([t groups]) (tally-texts t)) (for/sum ([t groups]) (tally-trees t)) (for/sum ([t groups]) (tally-refusals t)))
(for ([form '(clause-after-a-nested-query comma-after-a-let-item comma-after-a-sort-item comma-after-a-from-source)])
  (printf "    ~a: ~a\n" form (for/sum ([t groups]) (hash-ref (tally-otherwise t) form 0))))

;; ---- the published grammar is not what runs -------------------------------------------------------
;; a program that parses CQL, a text that is CQL and one that is not, loads neither grammar.rkt
;; nor brag's parser generator
(parameterize ([current-namespace (make-base-empty-namespace)])
  (define parse-cql (dynamic-require 'cql/parser/parse 'parse-cql))
  (define parse-cql-expr (dynamic-require 'cql/parser/parse 'parse-cql-expr))
  (dynamic-require 'cql/compile #f)
  (parse-cql "library L\ndefine X: [A] a where a.b in \"VS\" return a\n")
  (parse-cql "library L\ndefine X: (1 +\n")
  (parse-cql-expr "1 + * 2")
  (parse-cql-expr "5 mg")
  (check-false (module-declared? '(lib "cql/parser/grammar.rkt")) "grammar.rkt is loaded by the tests alone")
  (check-false (module-declared? '(lib "br-parser-tools/cfg-parser.rkt")) "brag's parser is loaded by the tests alone")
  (check-false (module-declared? '(lib "brag/main.rkt"))))
(when cache-out (close-output-port cache-out))
