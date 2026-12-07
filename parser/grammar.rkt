#lang brag

;; CQL's grammar (https://cql.hl7.org/), a port to brag of cql.g4 as HL7 posts it with the
;; specification (tests/vendor/grammar: CQL 2.0.0, the release published now).
;;
;; THIS FILE PUBLISHES THE GRAMMAR; IT IS NOT WHAT RUNS. The parser in use is descent.rkt, written
;; by hand, a function to a rule of this file. No program loads this module: the tests do
;; (tests/descent-test.rkt, through parse.rkt's `grammar-tree` submodule), and hold the parser brag
;; builds from it to the parser in use — the same tree, or a refusal at the same token. And
;; tests/antlr-test.rkt holds the parser in use to the parser ANTLR generates from cql.g4 itself:
;; the same texts read, the same token refused, the same nesting. A change to the language is
;; made in both files; the tests fail until they agree.
;;
;; HOW IT FOLLOWS cql.g4. The official grammar has two left-recursive rules, `expression` and
;; `expressionTerm`, whose alternatives ANTLR reads by precedence (the earlier the tighter); brag
;; has no precedence, so each is a cascade here, lowest binding first:
;;   expression      implies < or xor < and < in contains < = != ~ !~ < the timing phrases
;;                   < <= < > >= < | union intersect except < between < not exists < is as
;;                   over: an expressionTerm, a retrieve, a query, cast, duration/difference between
;;   expressionTerm  + - & < * / div mod < ^ < the prefixes (+x -x, start of, year from, …)
;;                   < .member .f() [i]
;;                   over: a term, convert, minimum/maximum, case — and the OPEN terms
;; So `1 + 2 is null` is `(1 + 2) is null`, `not X is null` is `not (X is null)`, and the operands
;; of `between … and …` are expressionTerms: `difference in days between A and B + 1` is the
;; difference of A and `B + 1`. A retrieve, a query, a cast and the between forms are no
;; expressionTerms: they take no `+` and no `.member`.
;;
;; OPEN. cql.g4 ends some forms with a whole expression — a query's where/return/let/with/
;; aggregate clause, if-then-else, distinct/flatten, expand/collapse — and ANTLR reads on into it
;; as far as it can. brag has no such rule, and a text like `exists (Q) a where P or R` would read
;; two ways. So every level has a closed form and an -open form whose LAST operand is open: an
;; open term stands only at the end of the expression it is in (before a closing bracket or a
;; delimiting keyword: then, else, to, per, and — `expr` is either form), and nothing is applied
;; to it from outside.
;;
;; SEALED. One thing can be applied to an open term from outside: an expressionTerm's operator
;; (`.` `[` `^` `*` `/` div mod `+` `-` `&`), when the expression the open term ends with cannot take
;; it — it does not end in a term: `X is null`, `X as T`, a retrieve, `cast X as T`, a query of
;; sources alone or one ending in a sort direction or in a clause whose expression is such. Then
;; cql.g4 reads the operator over the open term: `flatten (xs) x .f()` is `(flatten (xs) x).f()`,
;; `if a then b else c is null + 1` is `(if a then b else c is null) + 1`. So every level has a
;; third form, -sealed (an expression that does not end in a term), and the open terms a sealed
;; form (`sealed-open`: its last expression is sealed) that stands where an operator follows.
;;
;; A few texts still read two ways by these rules; descent.rkt's head lists them and says which
;; reading is taken (cql.g4's, as ANTLR resolves it: the first alternative that reads the text).
;;
;; Punctuation is hidden with `/`; operator wrappers and name classes are spliced with `@` so the
;; token surfaces inline for the lowering. The tokens are lexer.rkt's (published as
;; lexer-rules.rkt): each keyword and mark its own token, IDENTIFIER NUMBER LONGNUMBER STRING BOOL
;; DATE DATETIME TIME.
;;
;; Read beyond cql.g4, on purpose: definitions in any order (cql.g4 puts using, include,
;; codesystem, valueset, code, concept and parameter before the first define or context; a library
;; is read a definition at a time here); CQL 1.3's `timezone from X` (a published library writes
;; it; the reference translator's grammar keeps it, the posted ones do not).
;; Not read, of what 2.0 adds as trial-use (tests/antlr-test.rkt counts each): directives
;; (`#name: 'text'`), `define context|type|implicit conversion|explicit conversion …`,
;; `include … bind { … }`, `~in` and `~contains`, `union|intersect|except all [ordered]`, and
;; `%name`. Read, as 2.0 reads them: its new keywords as names where keywordIdentifier stands
;; (`ordered` only as a function's name), an empty concept definition, Concept selector and Tuple
;; type (`{ }`), and `using` with a qualified name and `called` (1.5.3: a model name alone).
;; A retrieve's terminology is any expression, with a code path and a comparator before it or not:
;; `[T: a in b]` reads both ways here, and the parser takes cql.g4's (the path a, the comparator,
;; and b), as ANTLR does.

;; ---- library structure ----------------------------------------------------------------------
cql-library    : library-header? definition*

library-header : /"library" qualified-id version-spec?
version-spec   : /"version" STRING
called-spec    : /"called" identifier

definition     : using-def | include-def | parameter-def | codesystem-def | valueset-def
               | code-def | concept-def | context-def | statement-def

using-def      : /"using" qualified-id version-spec? called-spec?
include-def    : /"include" qualified-id version-spec? called-spec?
parameter-def  : access-modifier? /"parameter" identifier type-specifier? param-default?
param-default  : /"default" expr
codesystem-def : access-modifier? /"codesystem" identifier /":" STRING version-spec?
valueset-def   : access-modifier? /"valueset" identifier /":" STRING version-spec? codesystems-spec?
codesystems-spec : /"codesystems" /"{" term-ref (/"," term-ref)* /"}"
code-def       : access-modifier? /"code" identifier /":" STRING /"from" term-ref display-clause?
concept-def    : access-modifier? /"concept" identifier /":" /"{" (term-ref (/"," term-ref)*)? /"}" display-clause?
display-clause : /"display" STRING
;; a terminology reference: a local name or Library.name
term-ref       : identifier | identifier /"." identifier
context-def    : /"context" identifier | /"context" identifier /"." identifier
statement-def  : expression-def | function-def
expression-def : /"define" access-modifier? identifier /":" expr
function-def   : /"define" access-modifier? fluent? /"function" fn-id /"(" operand-list? /")" returns-spec? /":" func-body
access-modifier : "public" | "private"
fluent         : "fluent"
returns-spec   : /"returns" type-specifier
operand-list   : operand (/"," operand)*
operand        : ref-id type-specifier
func-body      : expr | "external"

;; ---- type specifiers ------------------------------------------------------------------------
type-specifier : named-type | list-type | interval-type | tuple-type | choice-type
;; (qualifier '.')* referentialOrTypeNameIdentifier
named-type     : (identifier /".")* type-name
tuple-type     : /"Tuple" /"{" (tuple-type-elt (/"," tuple-type-elt)*)? /"}"
tuple-type-elt : ref-id type-specifier
choice-type    : /"Choice" /"<" type-specifier (/"," type-specifier)* /">"
interval-type  : /"Interval" /"<" type-specifier /">"
list-type      : /"List" /"<" type-specifier /">"

;; ---- expression (cql.g4's `expression`), lowest binding first ---------------------------------
expr            : implies-expr | implies-open

implies-expr    : or-expr         (@implies-op or-expr)*
or-expr         : and-expr        (@or-op and-expr)*
and-expr        : membership-expr (@and-op membership-expr)*
;; `A in B`, and with a precision `A in day of B`
membership-expr : equality-expr   (@membership-op prec-of? equality-expr)*
equality-expr   : timing-expr     (@equality-op timing-expr)*
timing-expr     : inequality-expr (timing-op inequality-expr)*
inequality-expr : setop-expr      (@comparison-op setop-expr)*
setop-expr      : between-expr    (@setop-op between-expr)*
;; X between A and B; `is`/`as` may follow it, and then another between
between-expr    : prefix-expr     (between-tail type-op-tail*)*
;; not, exists: over an operand and its `is`/`as` (`not X is null` is `not (X is null)`)
prefix-expr     : @prefix-op prefix-expr | type-expr
type-expr       : simple-expr type-op-tail*
simple-expr     : additive-expr | retrieve | bare-query | sorted-query | cast-expr
                | duration-between | difference-between

implies-open    : (or-expr @implies-op)* or-open
or-open         : (and-expr @or-op)* and-open
and-open        : (membership-expr @and-op)* membership-open
membership-open : (equality-expr @membership-op prec-of?)* equality-open
equality-open   : (timing-expr @equality-op)* timing-open
timing-open     : (inequality-expr timing-op)* inequality-open
inequality-open : (setop-expr @comparison-op)* setop-open
setop-open      : (between-expr @setop-op)* between-open
between-open    : prefix-open | prefix-expr (between-tail type-op-tail*)* between-tail-open
prefix-open     : @prefix-op prefix-open | simple-open
simple-open     : additive-open | query | duration-between-open | difference-between-open

;; an expression that does not end in a term (SEALED, above): the levels again, the last operand
;; sealed
expr-sealed       : implies-sealed
implies-sealed    : (or-expr @implies-op)* or-sealed
or-sealed         : (and-expr @or-op)* and-sealed
and-sealed        : (membership-expr @and-op)* membership-sealed
membership-sealed : (equality-expr @membership-op prec-of?)* equality-sealed
equality-sealed   : (timing-expr @equality-op)* timing-sealed
timing-sealed     : (inequality-expr timing-op)* inequality-sealed
inequality-sealed : (setop-expr @comparison-op)* setop-sealed
setop-sealed      : (between-expr @setop-op)* between-sealed
between-sealed    : prefix-sealed | prefix-expr (between-tail type-op-tail*)* between-tail type-op-tail+
prefix-sealed     : @prefix-op prefix-sealed | type-sealed
type-sealed       : simple-expr type-op-tail+ | simple-sealed
simple-sealed     : retrieve | bare-query | cast-expr | sealed-query

type-op-tail    : @type-op type-specifier
                | "is" "null"
                | "is" "not" "null"
                | "is" BOOL
                | "is" "not" BOOL
cast-expr       : /"cast" expr /"as" type-specifier

;; the operands of `between … and …` are expressionTerms; the first ends at `and`, the second is
;; the last thing in the form (open when it is an open term)
between-tail      : "properly"? /"between" additive-any /"and" additive-expr
between-tail-open : "properly"? /"between" additive-any /"and" additive-open
@additive-any     : additive-expr | additive-open
;; `days between A and B`, `duration in days between A and B`: the same thing
duration-between        : (/"duration" /"in")? plural /"between" additive-any /"and" additive-expr
duration-between-open   : (/"duration" /"in")? plural /"between" additive-any /"and" additive-open
difference-between      : /"difference" /"in" plural /"between" additive-any /"and" additive-expr
difference-between-open : /"difference" /"in" plural /"between" additive-any /"and" additive-open

;; ---- the timing phrases (cql.g4's intervalOperatorPhrase) ---------------------------------------
timing-op       : timing-lead? "same" precision? same-tail timing-trail?
                | "properly"? "includes" prec-of? timing-trail?
                | timing-lead? "properly"? included prec-of?
                | timing-lead? quantity-offset? temporal-rel prec-of? timing-trail?
                | timing-lead? "properly"? "within" quantity /"of" timing-trail?
                | "meets" ("before" | "after")? prec-of?
                | "overlaps" ("before" | "after")? prec-of?
                | "starts" prec-of?
                | "ends" prec-of?
same-tail       : "or before" | "or after" | /"as"
@included       : "during" | "included in"
timing-lead     : "starts" | "ends" | "occurs"
timing-trail    : "start" | "end"
@temporal-rel   : "on or" "before" | "on or" "after" | "before" | "after"
                | "before" "or on" | "after" "or on"
quantity-offset : quantity offset-qual? | excl-qual quantity
offset-qual     : "or more" | "or less"
excl-qual       : "less than" | "more than"
prec-of         : precision /"of"
precision       : "year" | "month" | "week" | "day" | "hour" | "minute" | "second" | "millisecond"
plural          : "years" | "months" | "weeks" | "days" | "hours" | "minutes" | "seconds" | "milliseconds"

;; ---- retrieves and queries ------------------------------------------------------------------
;; [Type], [Type: "VS"], [Type: path in "VS"], [Ctx -> Type: …]
retrieve         : /"[" (retrieve-context /"->")? named-type (/":" retrieve-filter)? /"]"
retrieve-context : ref-id (/"." ref-id)*
retrieve-filter  : code-path code-comparator terminology | bare-terminology
code-path        : ref-id (/"." ref-id | /"[" simple-literal /"]")*
simple-literal   : STRING | NUMBER
code-comparator  : "in" | "=" | "~"
terminology      : expr
bare-terminology : expr

;; a query: its sources, then clauses. One whose last clause ends in an expression is open
;; (`query`); one that ends in a sort direction or a sort item that is no open term is closed
;; (`sorted-query`), as is one of sources alone (`bare-query`)
query            : sources query-tail
sorted-query     : sources sorted-tail
bare-query       : sources
@sources         : /"from"? source-clause (/"," source-clause)*
source-clause    : query-source alias
query-source     : retrieve | qualified-source | /"(" expr /")"
qualified-source : ref-id (/"." ref-id)*
;; an alias is a plain name (cql.g4's `alias : identifier`)
alias            : IDENTIFIER
query-tail       : expr-clauses | expr-clauses? sort-clause-open
sorted-tail      : expr-clauses? (sort-clause | sort-clause-dir)
;; … and sealed: it ends in a sort direction, or in a clause whose expression is sealed
sealed-query     : sources sealed-tail
sealed-tail      : expr-clauses? sort-clause-dir | sealed-clauses
@sealed-clauses  : let-clause? inclusion-clause* where-clause? return-or-agg-sealed
                 | let-clause? inclusion-clause* where-clause-sealed
                 | let-clause? inclusion-clause* inclusion-clause-sealed
                 | let-clause-sealed
inclusion-clause-sealed : with-clause-sealed | without-clause-sealed
with-clause-sealed      : /"with" source-clause /"such that" expr-sealed
without-clause-sealed   : /"without" source-clause /"such that" expr-sealed
let-clause-sealed       : /"let" (let-item /",")* let-item-sealed
let-item-sealed         : identifier /":" expr-sealed
where-clause-sealed     : /"where" expr-sealed
return-or-agg-sealed    : return-clause-sealed | aggregate-clause-sealed
return-clause-sealed    : /"return" return-mod? expr-sealed
aggregate-clause-sealed : /"aggregate" return-mod? identifier starting-clause? /":" expr-sealed
@expr-clauses    : let-clause inclusion-clause* where-clause? return-or-agg?
                 | inclusion-clause+ where-clause? return-or-agg?
                 | where-clause return-or-agg?
                 | return-or-agg
inclusion-clause : with-clause | without-clause
with-clause      : /"with" source-clause /"such that" expr
without-clause   : /"without" source-clause /"such that" expr
let-clause       : /"let" let-item (/"," let-item)*
let-item         : identifier /":" expr
where-clause     : /"where" expr
return-or-agg    : return-clause | aggregate-clause
return-clause    : /"return" return-mod? expr
return-mod       : "all" | "distinct"
aggregate-clause : /"aggregate" return-mod? identifier starting-clause? /":" expr
starting-clause  : /"starting" (STRING | quantity | /"(" expr /")")
;; a sort item is an expressionTerm; the last one, with no direction after it, may be an open term.
;; A clause is told by how it ends: in a direction (-dir), in a term, in an open term (-open)
sort-clause-dir  : /"sort" sort-dir | /"sort" /"by" (sort-any /",")* sort-item-dir
sort-clause      : /"sort" /"by" (sort-any /",")* sort-item
sort-clause-open : /"sort" /"by" (sort-any /",")* sort-item-open
@sort-any        : sort-item | sort-item-dir | sort-item-open
sort-item-dir    : additive-any sort-dir
sort-item        : additive-expr
sort-item-open   : additive-open
sort-dir         : "asc" | "ascending" | "desc" | "descending"

;; ---- expressionTerm (cql.g4's `expressionTerm`), lowest binding first ---------------------------
additive-expr       : (add-operand @additive-op)* multiplicative-expr
multiplicative-expr : (mult-operand @multiplicative-op)* power-expr
power-expr          : (power-operand @power-op)* unary-expr
additive-open       : (add-operand @additive-op)* multiplicative-open
multiplicative-open : (mult-operand @multiplicative-op)* power-open
power-open          : (power-operand @power-op)* unary-open
;; an operand that ends in a sealed open term stands where an operator follows it
multiplicative-sealed : (mult-operand @multiplicative-op)* power-sealed
power-sealed          : (power-operand @power-op)* unary-sealed
@add-operand        : multiplicative-expr | multiplicative-sealed
@mult-operand       : power-expr | power-sealed
@power-operand      : unary-expr | unary-sealed

;; the prefixes take one operand with its `.member` and `[i]`
unary-expr          : @polarity-op unary-expr | interval-prefix | component-from | duration-of
                    | difference-of | postfix-expr
unary-open          : @polarity-op unary-open | interval-prefix-open | component-from-open
                    | duration-of-open | difference-of-open | open-term
unary-sealed        : @polarity-op unary-sealed | interval-prefix-sealed | component-from-sealed
                    | duration-of-sealed | difference-of-sealed | sealed-open
interval-prefix      : ("start" | "end" | "width" | "successor" | "predecessor") /"of" unary-expr
                     | ("singleton" | "point") /"from" unary-expr
interval-prefix-open : ("start" | "end" | "width" | "successor" | "predecessor") /"of" unary-open
                     | ("singleton" | "point") /"from" unary-open
interval-prefix-sealed : ("start" | "end" | "width" | "successor" | "predecessor") /"of" unary-sealed
                       | ("singleton" | "point") /"from" unary-sealed
;; year from X, date from X, timezoneoffset from X
component-from       : component /"from" unary-expr
component-from-open  : component /"from" unary-open
component-from-sealed : component /"from" unary-sealed
component            : "year" | "month" | "week" | "day" | "hour" | "minute" | "second" | "millisecond"
                     | "date" | "time" | "timezone" | "timezoneoffset"
;; duration in days of X == days between start of X and end of X
duration-of          : /"duration" /"in" plural /"of" unary-expr
duration-of-open     : /"duration" /"in" plural /"of" unary-open
difference-of        : /"difference" /"in" plural /"of" unary-expr
difference-of-open   : /"difference" /"in" plural /"of" unary-open
duration-of-sealed   : /"duration" /"in" plural /"of" unary-sealed
difference-of-sealed : /"difference" /"in" plural /"of" unary-sealed

;; `.member`, `.f()` and `[i]` after a primary — or after a sealed open term
postfix-expr        : primary postfix-tail* | sealed-open postfix-tail+
postfix-tail        : invocation | indexer
invocation          : /"." (dot-call | dot-member)
dot-call            : fn-id /"(" arg-list? /")"
dot-member          : ref-id
indexer             : /"[" expr /"]"

primary             : literal
                    | function-call
                    | member
                    | interval-selector
                    | tuple-selector
                    | instance-selector
                    | list-selector
                    | code-selector
                    | concept-selector
                    | /"(" expr /")"
                    | convert-expr
                    | minmax
                    | case-expr
                    | per-precision

;; the open terms: each ends with a whole expression
open-term           : if-expr | set-prefix | per-prefix
if-expr             : /"if" expr /"then" expr /"else" expr
set-prefix          : ("distinct" | "flatten") expr
per-prefix          : ("expand" | "collapse") expr (/"per" expr)?
;; … sealed: the last expression does not end in a term, and an operator of expressionTerm follows
sealed-open         : if-sealed | set-sealed | per-sealed
if-sealed           : /"if" expr /"then" expr /"else" expr-sealed
set-sealed          : ("distinct" | "flatten") expr-sealed
per-sealed          : ("expand" | "collapse") expr-sealed | ("expand" | "collapse") expr /"per" expr-sealed
;; … per a precision: closed
per-precision       : ("expand" | "collapse") expr /"per" precision

;; `convert X to <type>` or to a unit: a string, or a calendar word (`to days`)
convert-expr        : /"convert" expr /"to" (type-specifier | unit)
;; the least and greatest value of a type
minmax              : ("minimum" | "maximum") named-type
case-expr           : /"case" expr? case-item+ case-else /"end"
case-item           : /"when" expr /"then" expr
case-else           : /"else" expr

function-call       : ref-id /"(" arg-list? /")"
arg-list            : expr (/"," expr)*
member              : ref-id | this-id
this-id             : "$this" | "$index" | "$total"

interval-selector   : /"Interval" interval-open expr /"," expr interval-close
interval-open       : "[" | "("
interval-close      : "]" | ")"
tuple-selector      : /"Tuple"? /"{" tuple-body /"}"
tuple-body          : ":" | tuple-element (/"," tuple-element)*
tuple-element       : ref-id /":" expr
instance-selector   : named-type /"{" tuple-body /"}"
list-selector       : (/"List" type-arg?)? /"{" list-body? /"}"
list-body           : expr (/"," expr)*
type-arg            : /"<" type-specifier /">"
code-selector       : /"Code" STRING /"from" term-ref display-clause?
concept-selector    : /"Concept" /"{" (code-selector (/"," code-selector)*)? /"}" display-clause?

literal             : ratio | quantity | LONGNUMBER | STRING | BOOL | DATE | DATETIME | TIME | "null"
ratio               : quantity /":" quantity
quantity            : NUMBER unit?
;; a date/time precision word or a string (UCUM)
unit                : precision | plural | STRING

;; ---- names ----------------------------------------------------------------------------------
;; (qualifier '.')* identifier
qualified-id        : identifier (/"." identifier)*
;; cql.g4's `identifier`: plain, "quoted" or `delimited` — one token
identifier          : IDENTIFIER
;; referentialIdentifier: an identifier, or a keyword that may be used as one
@ref-id             : identifier | kw-id
;; identifierOrFunctionIdentifier: the name of a function, defined or called after `.`
@fn-id              : identifier | kw-id | fn-kw
;; referentialOrTypeNameIdentifier
@type-name          : identifier | kw-id | type-kw
type-kw             : "Code" | "Concept"
;; keywordIdentifier
kw-id               : "asc" | "ascending" | "bind" | "by" | "called" | "code" | "codesystem" | "codesystems"
                    | "concept" | "contains" | "context" | "conversion" | "date" | "default" | "define" | "desc"
                    | "descending" | "display" | "div" | "end" | "ends" | "except" | "explicit" | "extends"
                    | "fluent" | "function" | "identifier" | "implicit" | "implies" | "include" | "includes"
                    | "intersect" | "key" | "label" | "library" | "meets" | "mod" | "or after" | "or before"
                    | "or less" | "or more" | "overlaps" | "parameter" | "path" | "predecessor" | "primary"
                    | "private" | "public" | "related" | "retrievable" | "start" | "starting" | "starts"
                    | "successor" | "time" | "timezone" | "timezoneoffset" | "type" | "union" | "using"
                    | "valueset" | "version" | "where" | "width" | "xor"
;; functionIdentifier, less the keywordIdentifiers
fn-kw               : "after" | "aggregate" | "all" | "and" | "as" | "before" | "between" | "case" | "cast"
                    | "Code" | "collapse" | "Concept" | "convert" | "day" | "days" | "difference" | "distinct"
                    | "duration" | "during" | "else" | "exists" | "expand" | BOOL | "flatten" | "from" | "hour"
                    | "hours" | "if" | "in" | "included in" | "Interval" | "is" | "let" | "List" | "maximum"
                    | "millisecond" | "milliseconds" | "minimum" | "minute" | "minutes" | "month" | "months"
                    | "not" | "null" | "occurs" | "of" | "or" | "ordered" | "per" | "point" | "properly" | "return" | "same"
                    | "singleton" | "second" | "seconds" | "sort" | "such that" | "then" | "to" | "Tuple"
                    | "week" | "weeks" | "when" | "with" | "within" | "without" | "year" | "years"

;; ---- operator wrappers ----------------------------------------------------------------------
implies-op          : "implies"
or-op               : "or" | "xor"
and-op              : "and"
membership-op       : "in" | "contains"
equality-op         : "=" | "!=" | "~" | "!~"
comparison-op       : "<=" | ">=" | "<" | ">"
setop-op            : "|" | "union" | "intersect" | "except"
additive-op         : "+" | "-" | "&"
multiplicative-op   : "*" | "/" | "div" | "mod"
power-op            : "^"
type-op             : "is" | "as"
polarity-op         : "+" | "-"
prefix-op           : "not" | "exists"
