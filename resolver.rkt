#lang racket/base

;;; resolver.rkt — how a library's includes are found: the one parameter the translator and the
;;; runner share. Its own module so that code that only RUNS translated libraries (run.rkt, a built
;;; `#lang cql` module) can name it without loading the translator.

(provide current-library-resolver)

;; current-library-resolver : (parameter (symbol (or string #f) -> (or cql-library #f)))
;; finds an included library's source AST by name and version; #f = unknown
(define current-library-resolver (make-parameter (lambda (name version) #f)))
