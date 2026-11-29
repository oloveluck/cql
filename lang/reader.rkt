#lang s-exp syntax/module-reader

cql/base

#:read        cql-read
#:read-syntax cql-read-syntax
#:whole-body-readers? #t

;; The reader for #lang cql. A CQL source file is ONE library: parse the whole body with parse-cql,
;; translate it, and emit a single form into the cql/base module language:
;;   (cql-library-form <library AST> <source text> <its ELM> ((<name> <version> <ELM>) …) (<file> …))
;; the library's translation, the translation of every library its includes reach (by the name and
;; version asked for; not of a library the engine ships, FHIRHelpers, whose translation the engine
;; holds), and the files the includes were read from. The built module KEEPS the translations and
;; runs from them — nothing is parsed or translated when it is loaded — and is rebuilt when one of
;; the files changes (cql/base registers them with the compilation manager). A parse or translation
;; failure raises, positioned in this file. (fhir/lang/kept states the rule the family's module
;; languages share.)

(require (only-in cql/parser/parse parse-cql)
         (only-in fhir/result/result ok? ok-value err-error)
         (only-in cql/error cql-error-string cql-error-diagnostic at-the-name)
         (only-in fhir/diagnostic raise-diagnostic diagnostic->string)
         (only-in cql/compile compile-library/diagnostics current-library-resolver)
         (only-in cql/run directory-resolver library-translation)
         (only-in racket/port port->string))

(define (source-name src) (cond [(path? src) (path->string src)] [(string? src) src] [else #f]))
;; a parse error raises exn:fail:diagnostic positioned in this file (fhir/diagnostic)
(define (cql-read-syntax src in)
  (define text (port->string in))
  (define r (parse-cql text #:source (source-name src)))
  (cond
    [(ok? r)
     (define lib (ok-value r))
     (define dir (source-directory src))
     (define resolver (directory-resolver dir))      ; one reading of the includes for the whole build
     (define elm (translate! lib resolver text))
     (define-values (includeds files) (library-translation lib dir resolver))
     (list (datum->syntax #f (list 'cql-library-form lib text elm includeds (map path->string files))))]
    [else (let ([d (cql-error-diagnostic (err-error r))])
            (if d (raise-diagnostic d) (error 'cql (cql-error-string (err-error r)))))]))

;; source-directory : source -> path   where the library's includes are looked for first: the
;; file's directory, else the current one
(define (source-directory src)
  (or (and (path? src) (let-values ([(d _n _x) (split-path (path->complete-path src))]) (and (path? d) d)))
      (current-directory)))

;; translate! : library resolver text -> elm-library   every definition translated when the module
;; compiles (`raco make`, `racket`): the first translation error fails the compile at its `define`
;; (as `raco cql` reports it); warnings (the choice-timing trap) are printed and do not. Includes
;; resolve beside the file, then the libraries the engine ships.
(define (translate! lib resolver text)
  (define-values (elm errors warnings)
    (parameterize ([current-library-resolver resolver])
      (compile-library/diagnostics lib)))
  (for ([w (in-list warnings)]) (eprintf "~a\n" (diagnostic->string w)))
  (when (pair? errors)
    (define d (cql-error-diagnostic (car errors)))
    (if d (raise-diagnostic (at-the-name d text)) (error 'cql (cql-error-string (car errors)))))
  elm)

(define (cql-read in)
  (map syntax->datum (cql-read-syntax #f in)))
