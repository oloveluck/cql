#lang racket/base

;;; library.rkt — a CQL source as a FHIR Library resource.
;;;
;;; A `.cql` file becomes a Library the way a measure repository holds one: id and name the CQL
;;; library's name, version from its header, `type` logic-library, the source as base64 text/cql
;;; content, url <base>/Library/<name>. Measure evaluation finds a Measure's library by url, or by
;;; the canonical's last segment = the library name, so a locally held library serves a published
;;; Measure. `#lang cql` modules register theirs (fhir/registry); fhir-server's loader stores them.

(require racket/contract racket/list racket/string net/base64
         "elm/ast.rkt" "elm/json.rkt" "requirements.rkt")

(provide (contract-out
          ;; the Library of a CQL source, or #f when it declares no `library Name`
          [library-resource (->* (string?) (#:library-base string?) (or/c hash? #f))]
          ;; the same, an error when there is no header
          [cql->library (->* (string?) (#:library-base string?) hash?)]
          [default-library-base string?]
          ;; a Library with what its translation says of it: the ELM beside the CQL, its
          ;; parameters, what it depends on and the data it retrieves
          [computable-library (->* (hash? elm-library? (or/c list? #f) (-> string? (or/c string? #f) (or/c string? #f)))
                                   (#:elm? boolean? #:included (-> string? (or/c string? #f) (or/c hash? #f)))
                                   hash?)]))

(define default-library-base "http://localhost/fhir")

;; library-header : String -> (values name version) | (values #f #f)
(define (library-header src)
  (define m (regexp-match #px"(?m:^\\s*library\\s+(\"[^\"]+\"|\\S+)(?:\\s+version\\s+'([^']+)')?)" src))
  (if m (values (string-trim (cadr m) "\"") (caddr m)) (values #f #f)))

(define (library-resource src #:library-base [base default-library-base])
  (define-values (name version) (library-header src))
  (and name
       (let ([lib (hasheq 'resourceType "Library" 'id (regexp-replace* #px"[^A-Za-z0-9.-]" name "-") 'name name
                          'status "active" 'url (string-append base "/Library/" name)
                          'type (hasheq 'coding (list (hasheq 'system "http://terminology.hl7.org/CodeSystem/library-type"
                                                              'code "logic-library")))
                          'content (list (hasheq 'contentType "text/cql"
                                                 'data (bytes->string/utf-8 (base64-encode (string->bytes/utf-8 src) #"")))))])
         (if version (hash-set lib 'version version) lib))))

(define (cql->library src #:library-base [base default-library-base])
  (or (library-resource src #:library-base base)
      (raise-user-error 'cql "a CQL library needs a `library Name` header")))

;; computable-library : Library elm-library Signature|#f (name version|#f -> canonical|#f) -> Library
;; The Library as a MODULE (CRMI's computable and executable library, the CQL IG's cql-library):
;;   content           the ELM as `application/elm+json` beside whatever it held (an ELM it held is
;;                     replaced: one translation to a resource)
;;   parameter         each parameter `in`, each definition `out`, typed (requirements.rkt)
;;   relatedArtifact   what it depends on: included libraries, code systems, value sets
;;   dataRequirement   what it retrieves
;; An element with nothing to say is left out, and whatever else the Library holds stays. The
;; Signature is the translator's (cql/compile `library-signature`), given by the caller so that
;; this module loads no translator; without one no `parameter` is written.
;; `included` answers an included library's terminology (requirements.rkt), for a retrieve filtered
;; by a code or value set declared there.
(define (computable-library lib elm signature library-canonical #:elm? [elm? #t]
                            #:included [included (lambda (path version) #f)])
  (define json (elm->jsexpr elm))
  (define-values (related data) (library-requirements json library-canonical included))
  (define kept (filter (lambda (c) (not (equal? (hash-ref c 'contentType #f) "application/elm+json")))
                       (hash-ref lib 'content '())))
  (define content
    (if elm?
        (append kept (list (hasheq 'contentType "application/elm+json"
                                   'data (bytes->string/utf-8 (base64-encode (string->bytes/utf-8 (elm->json-string elm)) #"")))))
        kept))
  ;; what it depends on is this translation's; any other related artifact (a citation, its
  ;; documentation) is the author's and stays
  (define others (filter (lambda (a) (not (equal? (hash-ref a 'type #f) "depends-on"))) (hash-ref lib 'relatedArtifact '())))
  (for/fold ([r (hash-set lib 'content content)])
            ([kv (in-list (list (cons 'parameter (if signature (library-parameters signature) '()))
                                (cons 'relatedArtifact (append others related))
                                (cons 'dataRequirement data)))])
    (if (pair? (cdr kv)) (hash-set r (car kv) (cdr kv)) (hash-remove r (car kv)))))

(module+ test
  (require rackunit)
  (define lib (cql->library "library Screening version '1.0'\ndefine X: 1"))
  (check-equal? (hash-ref lib 'name) "Screening")
  (check-equal? (hash-ref lib 'version) "1.0")
  (check-equal? (hash-ref lib 'url) "http://localhost/fhir/Library/Screening")
  (check-equal? (hash-ref (cql->library "library \"My Lib\"\n" #:library-base "http://x") 'id) "My-Lib")
  (check-false (library-resource "define X: 1"))
  (check-exn #rx"library Name" (lambda () (cql->library "define X: 1"))))
