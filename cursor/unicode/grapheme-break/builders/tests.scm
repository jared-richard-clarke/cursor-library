(library (cursor unicode grapheme-break builders tests)
  (export build-tests)
  (import (rnrs))

  ;; === Constants ===

  (define BREAK #\÷)
  (define BIND  #\×)
  (define HASH  #\#)

  (define PATH:GRAPHEME-BREAK-TEST "../../data/GraphemeBreakTest.txt")

  ;; === Data Types ===

  ;; record: test-datum
  ;; constructor: (make-test-datum input output comment) -> test-datum
  ;;                where input   = string
  ;;                      output  = (list (pair number number))
  ;;                      comment = string
  (define-record-type test-datum
    (fields input
            output
            comment)))

(define skip-comment-header
  (lambda (port)

    (define skip-line
      (lambda ()
        (let ([x (get-char port)])
          (unless (or (port-eof? port)
                      (char=? x #\newline))
            (skip-line)))))

    (let loop ()
      (let ([x (lookahead-char port)])
        (when (char=? x HASH)
          (skip-line)
          (loop))))))
