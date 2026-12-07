#lang racket/base

;;; descent-test.rkt — the parser in use (parser/descent.rkt, written by hand) reads exactly the
;;; published grammar (parser/grammar.rkt, brag's port of cql.g4).
;;;
;;; THE LAW. For every text below the two are given the same tokens and must give one answer:
;;; the same tree (brag's `parse-to-datum` datum, node for node), or a refusal at the same token
;;; (the end of the text counted as one). The texts are tests/grammar-corpus.rkt's: every distinct
;;; definition chunk of every library the repository holds, every <expression> and <output> of
;;; the HL7 suites, generated texts (expressions, libraries, token soups, a group for each form
;;; where cql.g4's reading is decided by more than the next token), mutants with one token
;;; changed, and every short sequence of tokens.
;;;
;;; WHERE THE GRAMMAR READS A TEXT TWO WAYS the parser in use takes the reading cql.g4 gives (the
;;; head of parser/descent.rkt lists the forms); brag's parser takes whichever of its attempts
;;; finishes first. For such a text the law is: both read it; the tree of the parser in use IS a
;;; parse of the tokens by the published grammar's rules (`derives?`, below: the grammar file is
;;; read as text and the tree checked against it, rule by rule); and the difference is one of
;;; the named forms. The test prints, form by form, on how many texts brag's parser answered
;;; otherwise. tests/antlr-test.rkt holds the parser in use to cql.g4 itself on those texts.
;;;
;;; A token of a kind the grammar has no rule for (`;`, and CQL 2.0's `#`, `~in` and `~contains`,
;;; whose forms are not read) is refused by brag's parser where it stands, though the parser in use
;;; may refuse a token before it; of a text that holds one the law asks only that both refuse it.
;;;
;;; Working on the parser: brag takes 2 ms and more a text. With CQL_DESCENT_TEST_CACHE naming a
;;; directory, brag's answers are kept there between runs (under the grammar file's SHA-1).

(require rackunit racket/list racket/file racket/string racket/match racket/runtime-path file/sha1
         (submod "../parser/parse.rkt" grammar-tree)
         (only-in "../parser/lexer.rkt" tokenize tok-type tok-val)
         (only-in "../parser/descent.rkt" descend-library refused? refused-at current-returns)
         "grammar-corpus.rkt")

(define-runtime-path grammar-file "../parser/grammar.rkt")

;; ---- the two parsers' answers ---------------------------------------------------------------------
;; An Answer is a Datum (the tree) | Nat (the index of the token refused; the number of tokens
;; when the text ends too soon) | 'no-rule (brag only)
(define sentinel (car (tokenize "X")))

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
  (define a (descend-library toks))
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

;; derives? : Datum (listof Token) -> Boolean   the tree is a parse of exactly these tokens
;; by the published grammar's rules (the tree guides the reading: each node by its rule, each
;; leaf by its token, the cut tokens where the rule has them)
(define (derives? tree tokens)
  ;; matches : Pattern (listof Datum) tokens -> (listof (cons kids tokens))   the ways the pattern
  ;; reads a prefix of the children and of the tokens: what is left of each
  (define (matches p kids toks)
    (match p
      [`(tok ,type ,cut?)
       (cond [(not (and (pair? toks) (eq? (tok-type (car toks)) type))) '()]
             [cut? (list (cons kids (cdr toks)))]
             [(and (pair? kids) (equal? (car kids) (tok-val (car toks)))) (list (cons (cdr kids) (cdr toks)))]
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
;; sources : Datum -> Nat   the sources of the queries that have several
(define (from-sources tree)
  (cond [(not (pair? tree)) 0]
        [else (+ (if (memq (car tree) '(query sorted-query bare-query sealed-query))
                     (let ([n (count (lambda (k) (and (pair? k) (eq? (car k) 'source-clause))) (cdr tree))]) (if (> n 1) n 0))
                     0)
                 (for/sum ([k (in-list (cdr tree))]) (from-sources k)))]))
;; leaves : Datum -> (listof Any)   a tree's token values in order
(define (leaves tree)
  (if (pair? tree) (append-map leaves (cdr tree)) (list tree)))
;; heads-flat : Datum -> (listof Symbol)   a tree's heads, without what only says WHICH query reads
;; a clause (the query nodes, the open/sealed/closed forms of the levels)
(define (heads-flat tree)
  (cond [(not (pair? tree)) '()]
        [else
         (define s (symbol->string (car tree)))
         (define head (cond [(regexp-match? #rx"(^|-)(query|tail|open|sealed|expr|term)$|^(sealed|open)-" s) #f]
                            [(memq (car tree) '(prefix-expr unary-expr postfix-expr power-expr multiplicative-expr additive-expr
                                                type-expr simple-expr between-expr primary)) #f]
                            [else (car tree)]))
         (append (if head (list head) '()) (append-map heads-flat (cdr tree)))]))
;; parts-of : Datum Symbol -> Nat   the children of every node with this head, counted
(define (parts-of tree head)
  (if (pair? tree)
      (+ (if (eq? (car tree) head) (length (cdr tree)) 0) (for/sum ([k (in-list (cdr tree))]) (parts-of k head)))
      0))
;; kinds-of : tokens -> (listof Symbol)
(define (kinds-of toks) (map tok-type toks))
;; follows? : (listof Symbol) Symbol Symbol -> Boolean   a token of the first kind directly before one of the second
(define (follows? ks a b) (let loop ([ks ks]) (and (pair? ks) (pair? (cdr ks)) (or (and (eq? (car ks) a) (eq? (cadr ks) b)) (loop (cdr ks))))))
;; form-of : Datum (Datum|Nat) tokens -> Symbol   how the two answers for one text differ: one of the
;; named forms (descent.rkt's head lists them, with the reading the parser takes), or 'other. When
;; brag's parser refused the text (`theirs` a number) the form is told from the tokens.
(define (form-of ours theirs toks)
  (define ks (kinds-of toks))
  (define (differs? f) (and (pair? theirs) (not (= (f ours) (f theirs)))))
  (cond [(differs? (lambda (t) (count-of t 'let-item))) 'comma-after-a-let-item]
        [(differs? (lambda (t) (+ (count-of t 'sort-item) (count-of t 'sort-item-dir) (count-of t 'sort-item-open)))) 'comma-after-a-sort-item]
        [(differs? from-sources) 'comma-after-a-from-source]
        [(differs? (lambda (t) (count-of t 'code-path))) 'retrieve-path-or-expression]
        [(differs? (lambda (t) (+ (parts-of t 'named-type) (parts-of t 'term-ref)))) 'type-name-or-member]
        [(differs? (lambda (t) (count-of t 'timing-trail))) 'start-or-end-after-a-timing-phrase]
        [(differs? (lambda (t) (count-of t 'timing-lead))) 'starts-or-ends-before-a-quantity]
        [(and (follows? ks 'return 'distinct) (or (not (pair? theirs)) (differs? (lambda (t) (count-of t 'return-mod)))))
         'return-distinct]
        [(not (pair? theirs)) 'other]
        [(and (memq 'per ks) (>= (count (lambda (k) (memq k '(expand collapse))) ks) 2)) 'per-after-a-nested-expand-or-collapse]
        [(and (memq 'between ks) (ormap (lambda (k) (memq k '(if distinct flatten expand collapse))) ks)) 'and-after-an-open-term-in-between]
        [(and (memq 'cast ks) (>= (count (lambda (k) (eq? k 'as)) ks) 2)) 'as-in-a-cast-operand]
        [(equal? (heads-flat ours) (heads-flat theirs)) 'clause-after-a-nested-query]
        [else 'other]))

;; ---- holding the two together --------------------------------------------------------------------
;; A Tally is (tally label texts trees refusals otherwise disagreements): how many texts, how
;; many read with one tree, how many refused at one token, on how many (form -> count) brag's
;; parser read another tree, and the texts on which the law does not hold
(struct tally (label [texts #:mutable] [trees #:mutable] [refusals #:mutable] otherwise [disagreements #:mutable]))
(define (new-tally label) (tally label 0 0 0 (make-hasheq) '()))
(define dump (let ([f (getenv "CQL_DESCENT_DUMP")]) (and f (open-output-file f #:exists 'truncate))))
(define (disagree! t text ours theirs)
  (when dump (write (list (tally-label t) text ours theirs) dump) (newline dump))
  (set-tally-disagreements! t (cons (list text ours theirs) (tally-disagreements t))))
;; the kinds of token the published grammar has no rule for: `;` (a token so that the parser can
;; say where it stands), and CQL 2.0's `#`, `~in` and `~contains` (the trial-use forms they begin
;; are not read: grammar.rkt's head)
(define no-rule-kinds '(|;| |#| |~in| |~contains|))
;; hold! : Tally String tokens -> Void   one text, held to the law
(define (hold! t text toks)
  (define ours (in-use toks))
  (define theirs (published toks))
  (set-tally-texts! t (add1 (tally-texts t)))
  (cond
    [(or (eq? theirs 'no-rule) (ormap (lambda (k) (memq (tok-type k) no-rule-kinds)) toks))
     (if (or (pair? ours) (pair? theirs)) (disagree! t text ours theirs) (set-tally-refusals! t (add1 (tally-refusals t))))]
    [(equal? ours theirs) (if (pair? ours)
                              (set-tally-trees! t (add1 (tally-trees t)))
                              (set-tally-refusals! t (add1 (tally-refusals t))))]
    ;; both read it, with other trees; or brag's parser, at a form read two ways, kept the
    ;; reading that ends a rule first and did not go back to the other (`X x return distinct Y y [0]`)
    [(pair? ours)
     (define form (form-of ours theirs toks))
     (if (and (not (eq? form 'other)) (derives? ours toks))
         (hash-update! (tally-otherwise t) form add1 0)
         (disagree! t text ours theirs))]
    [else (disagree! t text ours theirs)]))
;; hold-expression! : Tally String -> Void   a text as an expression; one that does not lex is no one's
(define (hold-expression! t text)
  (define toks (with-handlers ([exn:fail? (lambda (_) #f)]) (tokenize (string-append expression-prefix text))))
  (when toks (hold! t text toks)))
;; hold-library! : Tally String -> Void   a text as a library, chunk by chunk as parse.rkt reads it
(define (hold-library! t text)
  (define chunks (with-handlers ([exn:fail? (lambda (_) #f)]) (definition-chunks text)))
  (when chunks (for ([ch (in-list chunks)] #:when (pair? ch)) (hold! t (chunk-text text ch) ch))))
;; hold-flat! : Tally String -> Void   the whole text as one chunk
(define (hold-flat! t text)
  (define toks (with-handlers ([exn:fail? (lambda (_) #f)]) (tokenize text)))
  (when (and toks (pair? toks)) (hold! t text toks)))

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
;; every distinct definition chunk. One longer than `long-chunk` tokens is not given to brag (it
;; takes half a minute on the longest list): the parser in use must read it.
(define long-chunk 400)
(define chunks (new-tally "definition chunks of the libraries"))
(define long-chunks
  (for/fold ([long 0]) ([c (in-list corpus-chunks)])
    (define ch (cdr c))
    (cond [(> (length ch) long-chunk)
           (check-true (pair? (in-use ch)) (substring (car c) 0 80))
           (add1 long)]
          [else (hold! chunks (car c) ch) long])))
(report chunks)
(printf "    (and ~a chunks of more than ~a tokens, read by the parser in use alone)\n" long-chunks long-chunk)
(check-true (> (tally-texts chunks) 4000) "the corpora are there")
(check-equal? (tally-trees chunks) (tally-texts chunks) "every definition of the libraries reads, with brag's tree")
;; … and with a hundredth of the returns to a choice that the parser allows itself
(check-equal? (for/sum ([c (in-list corpus-chunks)])
                (if (equal? (in-use (cdr c)) (parameterize ([current-returns 100]) (in-use (cdr c)))) 0 1))
              0 "no definition of the libraries needs a hundred returns")

;; ---- every group of the corpus --------------------------------------------------------------------
(define tallies
  (for/list ([g (in-list groups)])
    (define t (new-tally (group-label g)))
    (define hold-one!
      (case (group-kind g) [(expression) hold-expression!] [(library) hold-library!] [else hold-flat!]))
    (for ([s (in-list (group-texts g))]) (hold-one! t s))
    (report t)
    t))
(define (tally-named label) (findf (lambda (t) (equal? (tally-label t) label)) tallies))
(let ([suites (tally-named "HL7 suite expressions and outputs")])
  (check-true (> (tally-texts suites) 2000))
  (check-equal? (otherwise-count suites) 0 "no suite text is read two ways"))
(check-true (> (tally-trees (tally-named "generated expressions")) 800) "the generator writes CQL, in numbers")
(check-true (> (tally-trees (tally-named "generated libraries, by chunk")) 500) "the generator writes mostly CQL definitions")
(check-true (> (tally-refusals (tally-named "mutants of expressions")) 1000) "most mutants are no CQL")
(check-equal? (tally-texts (tally-named (format "every sequence of up to two tokens of ~a kinds, as an expression" (length kind-texts))))
              (+ (length kind-texts) (* (length kind-texts) (length kind-texts))))

;; ---- what brag's parser read otherwise, in all ----------------------------------------------------
(define all-tallies (cons chunks tallies))
(printf "  in all: ~a texts, ~a with the same tree, ~a refused at the same token; read otherwise by brag's parser:\n"
        (for/sum ([t all-tallies]) (tally-texts t)) (for/sum ([t all-tallies]) (tally-trees t)) (for/sum ([t all-tallies]) (tally-refusals t)))
(for ([form '(clause-after-a-nested-query comma-after-a-let-item comma-after-a-sort-item comma-after-a-from-source
               retrieve-path-or-expression type-name-or-member start-or-end-after-a-timing-phrase
               starts-or-ends-before-a-quantity return-distinct per-after-a-nested-expand-or-collapse
               and-after-an-open-term-in-between as-in-a-cast-operand)])
  (printf "    ~a: ~a\n" form (for/sum ([t all-tallies]) (hash-ref (tally-otherwise t) form 0))))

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
(when dump (close-output-port dump))
