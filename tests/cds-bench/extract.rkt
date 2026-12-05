#lang racket/base
;;; extract.rkt — three whole patients out of the MIMIC-IV Clinical Database Demo on FHIR, for
;;; cds-bench.rkt.
;;;
;;;   racket tests/cds-bench/extract.rkt <mimic fhir dir> <out dir>
;;;
;;; <mimic fhir dir> holds the export's Mimic*.ndjson.gz files (PhysioNet, ODbL; not vendored). The
;;; patients are those at the 10th percentile, the median and the maximum of records referencing
;;; them; each is written as <out dir>/<id>.ndjson.gz, every record that names it and every
;;; Medication, Location and Organization (records no patient owns).
(require racket/list racket/string racket/system file/gzip)

;; lines : path (string -> void) -> void   each line of a gzipped file
(define (lines f proc)
  (define p (process* (find-executable-path "zcat") (path->string f)))
  (for ([l (in-lines (car p))]) (proc l))
  (close-input-port (car p)) (close-output-port (cadr p)) (close-input-port (cadddr p)))
;; patient-of : string -> id|#f   the patient a record's text names
(define (patient-of l) (cond [(regexp-match #rx"\"Patient/([0-9a-f-]+)\"" l) => cadr] [else #f]))
(define shared '("MimicMedication.ndjson.gz" "MimicMedicationMix.ndjson.gz" "MimicLocation.ndjson.gz" "MimicOrganization.ndjson.gz"))

(module+ main
  (define-values (dir out) (values (vector-ref (current-command-line-arguments) 0) (vector-ref (current-command-line-arguments) 1)))
  (define files (for/list ([f (directory-list dir #:build? #t)] #:when (regexp-match? #rx"ndjson.gz$" f)) f))
  (define counts (make-hash))
  (for ([f files]) (lines f (lambda (l) (define p (patient-of l)) (when p (hash-update! counts p add1 0)))))
  (define ranked (sort (hash->list counts) < #:key cdr))
  (define chosen (list (list-ref ranked (quotient (length ranked) 10)) (list-ref ranked (quotient (length ranked) 2)) (last ranked)))
  (for ([c (in-list chosen)])
    (define id (car c))
    (define tmp (build-path out (format "~a.ndjson" id)))
    (call-with-output-file tmp #:exists 'replace
      (lambda (o)
        (for ([f (in-list files)])
          (define name (let-values ([(b n d) (split-path f)]) (path->string n)))
          (lines f (lambda (l)
                     (when (or (member name shared) (equal? (patient-of l) id)
                               (and (equal? name "MimicPatient.ndjson.gz") (string-contains? l (format "\"id\": \"~a\"" id))))
                       (write-string l o) (newline o)))))))
    (gzip (path->string tmp) (string-append (path->string tmp) ".gz"))
    (delete-file tmp)
    (printf "~a: ~a records name the patient\n" id (cdr c))))
