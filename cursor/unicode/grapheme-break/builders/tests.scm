(library (cursor unicode grapheme-break builders tests)
  (export build-tests)
  (import (rnrs)
          (cursor unicode grapheme-break parsers))

  ;; === Constants ===

  (define BREAK      #\÷)
  (define BIND       #\×)
  (define HASH       #\#)
  (define SPACE      #\space)
  (define NEWLINE    #\newline)
  (define HEX-DIGITS "0123456789abcdefABCDEF")

  (define PATH:GRAPHEME-BREAK-TEST "../../data/GraphemeBreakTest.txt")

  ;; === Data Types ===

  ;; record: test-datum
  ;; constructor: (make-test-datum input output comment) -> test-datum
  ;;                where input   = string
  ;;                      output  = (list (pair start stop))
  ;;                                  where start = number
  ;;;                                       stop  = number
  ;;                      comment = string
  (define-record-type test-datum
    (fields input
            output
            comment))

  ;; === Parsers, Predicates, and Converters ===

  (define hex-string->char
    (lambda (text)
      (integer->char (string->number text 16))))

  (define hex-digit?
    (let ([set (make-charset HEX-DIGITS)])
      (lambda (x)
        (charset-has? set x))))

  (define operator?
    (lambda (x)
      (or (char=? x BREAK)
          (char=? x BIND))))

  (define whitespace (repeat (match-with SPACE)))

  (define any
    (match-with (lambda (x)
                  (not (char=? x NEWLINE)))))

  (define operator
    (capture (match-with operator?)
             (lambda (text)
               (if (string=? text "÷")
                   BREAK
                   BIND))))

  (define code-point
    (capture (repeat (match-with hex-digit?))
             hex-string->char))

  (define comment
    (and-then (match-with HASH)
              whitespace
              (capture (repeat any))))

  (define skip-comments
    (lambda (port)

      (define skip-line
        (lambda ()
          (let ([x (get-char port)])
            (unless (or (port-eof? port)
                        (char=? x NEWLINE))
              (skip-line)))))

      (let loop ()
        (let ([x (lookahead-char port)])
          (when (char=? x HASH)
            (skip-line)
            (loop))))))
)
