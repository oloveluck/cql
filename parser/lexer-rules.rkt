#lang racket/base

;;; lexer-rules.rkt — CQL's token rules, PUBLISHED as a br-parser-tools lexer.
;;;
;;; THIS FILE PUBLISHES THE TOKENS; IT IS NOT WHAT RUNS. The tokenizer in use is lexer.rkt, written
;;; by hand. No program loads this module: tests/lexer-test.rkt does, and holds the two to the
;;; same tokens (type, value, line, column, position, span) or the same error, text by text.
;;;
;;; The tokens are cql.g4's (tests/vendor/grammar: CQL 2.0.0, as HL7 posts it; and `timezone`, CQL
;;; 1.3's, which a published library writes): each keyword and mark of its parser rules is a
;;; token whose TYPE is its own text ("define", "<=", "such that"); a word that is no keyword, a
;;; "quoted" and a `delimited` identifier are IDENTIFIER; NUMBER keeps its lexeme; temporal
;;; literals, Long numbers and strings are tagged values; true/false are BOOL. Space (blank, tab,
;;; return, line feed) and the two kinds of comment are skipped. tests/antlr-test.rkt holds these
;;; tokens to the official lexer's and names the four places they differ (the header of
;;; lexer.rkt).

(require brag/support
         br-parser-tools/lex
         (prefix-in : br-parser-tools/lex-sre)
         racket/contract
         (only-in "ast.rkt" date-lit datetime-lit time-lit long-lit)
         (only-in "lexer.rkt" unescape))

(provide (contract-out [tokenize (-> input-port? any/c)]))

(define (trim-ends s) (substring s 1 (sub1 (string-length s))))

(define-lex-abbrevs
  [numeric (char-range "0" "9")]
  [alphabetic (:or (char-range "a" "z") (char-range "A" "Z"))]
  [tz (:or "Z" (:: (:or "+" "-") numeric numeric ":" numeric numeric))]
  [timeformat (:: numeric numeric
                  (:? (:: ":" numeric numeric
                          (:? (:: ":" numeric numeric (:? (:: "." (:+ numeric))))))))]
  [dateformat (:: numeric numeric numeric numeric
                  (:? (:: "-" numeric numeric (:? (:: "-" numeric numeric)))))])

;; lexer-srcloc: every token carries its source location (line, column, position, span), so brag's
;; parse errors name the place in the .cql file
(define cql-lexer
  (lexer-srcloc
   [(eof) (void)]
   [(:or " " "\t" "\r" "\n") (token 'WS lexeme #:skip? #t)]
   [(:: "//" (:* (:~ "\n"))) (token 'COMMENT lexeme #:skip? #t)]
   ;; a block comment ends at its FIRST `*/` (`/***/` included: a `*` followed by a non-`/` pattern
   ;; let the longest match run on to a later comment's end, swallowing the definitions between)
   [(:: "/*" (complement (:: any-string "*/" any-string)) "*/") (token 'COMMENT lexeme #:skip? #t)]

   ;; string literal (single-quoted)
   [(:: "'" (:* (:or (:: "\\" any-char) (:~ "'" "\\"))) "'")
    (token 'STRING (unescape (trim-ends lexeme)))]

   ;; temporal literals — precise so a trailing "." stays a navigation dot
   [(:: "@" "T" timeformat) (token 'TIME (time-lit (substring lexeme 2)))]
   [(:: "@" dateformat "T" (:? timeformat) (:? tz)) (token 'DATETIME (datetime-lit (substring lexeme 1)))]
   [(:: "@" dateformat) (token 'DATE (date-lit (substring lexeme 1)))]

   ;; Long literal (integer with an L suffix) before NUMBER — tagged so it's distinct from STRING
   [(:: (:+ numeric) "L") (token 'LONGNUMBER (long-lit (substring lexeme 0 (sub1 (string-length lexeme)))))]
   ;; number (integer or decimal) — keep the lexeme for precision
   [(:: (:+ numeric) (:? (:: "." (:+ numeric)))) (token 'NUMBER lexeme)]

   ;; boolean before identifiers/keywords
   [(:or "true" "false") (token 'BOOL (string=? lexeme "true"))]

   ;; reserved keywords (as literal-string token types) before identifiers. Maximal munch means a
   ;; longer identifier like `defined` outmatches the keyword `define`; equal-length ties go to this
   ;; rule because it precedes the identifier rule.
   ;; keywords of several words are one token, written with ONE blank between (cql.g4 spells them
   ;; so; like every keyword they match where the text begins with them: `or beforehand` is the
   ;; keyword and `hand`)
   [(:or "such that" "or less" "or more" "less than" "more than" "on or" "or on" "or before" "or after" "included in")
    (token lexeme lexeme)]
   [(:or "library" "version" "using" "called" "include" "public" "private" "parameter" "default"
         "codesystem" "valueset" "codesystems" "code" "concept" "from" "define" "context"
         "function" "returns" "external"
         "if" "then" "else" "case" "when" "end" "null" "not" "exists"
         "and" "or" "xor" "implies" "in" "contains" "is" "as" "cast" "convert" "to"
         "div" "mod" "union" "intersect" "except" "properly" "between" "difference" "duration"
         ;; timing / interval operators
         "before" "after" "same" "of" "meets" "overlaps" "starts" "ends" "includes"
         "during" "within" "start" "end" "width" "point" "per" "collapse" "expand" "singleton" "distinct" "flatten"
         ;; query
         "return" "where" "sort" "let" "aggregate" "starting" "all" "asc" "desc" "ascending" "descending"
         "minimum" "maximum" "predecessor" "successor"
         "with" "without" "by" "display" "occurs" "fluent" "Choice"
         "Interval" "List" "Tuple" "Code" "Concept"
         ;; date and time precisions, and the components `from` takes
         "year" "month" "week" "day" "hour" "minute" "second" "millisecond"
         "years" "months" "weeks" "days" "hours" "minutes" "seconds" "milliseconds"
         "date" "time" "timezone" "timezoneoffset"
         ;; the words CQL 2.0 makes keywords
         "bind" "conversion" "explicit" "extends" "identifier" "implicit" "key" "label"
         "ordered" "path" "primary" "related" "retrievable" "type")
    (token lexeme lexeme)]

   ;; $this / $index / $total (cql.g4's termExpression), names like any other
   [(:or "$this" "$index" "$total") (token lexeme lexeme)]
   ;; identifiers (plain, "quoted" and `delimited`)
   [(:: (:or alphabetic "_") (:* (:or alphabetic numeric "_"))) (token 'IDENTIFIER (string->symbol lexeme))]
   [(:: "\"" (:* (:or (:: "\\" any-char) (:~ "\"" "\\"))) "\"")
    (token 'IDENTIFIER (string->symbol (unescape (trim-ends lexeme))))]
   [(:: "`" (:* (:or (:: "\\" any-char) (:~ "`" "\\"))) "`")
    (token 'IDENTIFIER (string->symbol (unescape (trim-ends lexeme))))]

   ;; multi-char operators before single-char
   [(:or "<=" ">=" "!=" "!~" "->" "~in" "~contains") (token lexeme lexeme)]
   [(:or "." "[" "]" "(" ")" "," ";" ":" "{" "}" "|" "&" "+" "-" "*" "/" "^" "=" "<" ">" "~" "#")
    (token lexeme lexeme)]))

(define (tokenize ip)
  (port-count-lines! ip)
  (lambda ()
    (define t (cql-lexer ip))
    ;; at end of input lexer-srcloc wraps the eof marker; hand brag a plain eof
    (if (and (srcloc-token? t) (void? (srcloc-token-token t))) (void) t)))

(module+ test
  (require rackunit brag/support)
  ;; drain a token stream into a list of (type . value)
  (define (lex str)
    (define next (tokenize (open-input-string str)))
    (let loop ([acc '()])
      (define t (next))
      (cond
        [(void? t) (reverse acc)]
        [else
         (define tok (if (srcloc-token? t) (srcloc-token-token t) t))
         (cond [(or (void? tok) (token-struct-skip? tok)) (loop acc)]
               [else (loop (cons (cons (token-struct-type tok) (token-struct-val tok)) acc))])])))
  (check-equal? (map car (lex "define X: 1 + 2")) (list 'define 'IDENTIFIER ': 'NUMBER '+ 'NUMBER))
  (check-equal? (map car (lex "defined")) (list 'IDENTIFIER))
  (check-equal? (map car (lex "/***/ a /* b */ c")) (list 'IDENTIFIER 'IDENTIFIER))
  (check-equal? (lex "42L") (list (cons 'LONGNUMBER (long-lit "42"))))
  (check-equal? (lex "\"my id\" `my id`") (list (cons 'IDENTIFIER '|my id|) (cons 'IDENTIFIER '|my id|)))
  (check-equal? (map car (lex "A on or before day of B")) (list 'IDENTIFIER '|on or| 'before 'day 'of 'IDENTIFIER))
  (check-equal? (map car (lex "on included such  that")) (list 'IDENTIFIER 'IDENTIFIER 'IDENTIFIER 'IDENTIFIER)))
