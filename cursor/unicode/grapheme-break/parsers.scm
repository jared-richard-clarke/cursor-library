(library (cursor unicode grapheme-break parsers)
  (export open-input-file
          open-output-file
          match-with
          literal-match
          and-then
          maybe
          repeat
          repeat+1
          capture
          capture-text-until
          run)
  (import (rnrs))

  ;; === Unicode Character Database: Side Notes ===
  ;;
  ;; - All data files are encoded in UTF-8. Unless otherwise noted,
  ;;   non-ASCII characters appear only in comments.
  ;;
  ;; - All data files use LF line termination.
  ;;
  ;; - Code points are expressed as hexadecimal numbers with four to six digits.
  ;;   They are written without the "U+" prefix in all data files except the
  ;;   Unihan data files.

  ;; === Transcoder ===

  (define CODEC               (utf-8-codec))
  (define EOL-STYLE           (eol-style lf))
  ;; Raise exception on encoding errors. Lookup tables must not be corrupted.
  (define ERROR-HANDLING-MODE (error-handling-mode raise))
  (define TRANSCODER          (make-transcoder CODEC EOL-STYLE ERROR-HANDLING-MODE))

  ;; === Input/Output ===

  ;; (open-input-file path) -> textual-input-port
  ;;   where path = string
  ;;
  ;; Opens a textual input port.
  (define open-input-file
    (lambda (path)
      (open-file-input-port path (file-options) (buffer-mode block) TRANSCODER)))

  ;; (open-output-file path) -> textual-output-port
  ;;   where path = string
  ;;
  ;; Opens a textual output port. Overwrites existing files.
  (define open-output-file
    (lambda (path)
      (open-file-output-port path (file-options no-fail) (buffer-mode block) TRANSCODER)))

  ;; record: charset
  ;; constructor: (make-charset text) -> charset
  ;;                where text = string
  ;;
  ;; A simplied version of charset from collections. Added here to avoid
  ;; circular dependencies between collections and unicode modules.
  (define-record-type charset
    (fields table)
    (protocol
     (lambda (new)
       (lambda (text)
         (let* ([characters (string->list text)]
                [capacity   (length characters)]
                [hashtable  (make-eqv-hashtable capacity)])
           (new (fold-left (lambda (accum x)
                             (hashtable-set! accum x #t)
                             accum)
                           hashtable
                           characters)))))))

  ;; (charset-has? char) -> boolean
  ;;
  ;; Membership testing of a given character within a given character set.
  (define charset-has?
    (lambda (self x)
      (let ([table (charset-table self)])
        (hashtable-contains? table x))))

  ;; === Parser Combinators ===
  ;;
  ;; To enable composition, all combinators create parsers that share the same signature:
  ;;
  ;; parser = (procedure match? text index stop captures) -> (values match? text index stop captures)
  ;;   where match?   = boolean
  ;;         text     = string
  ;;         index    = integer
  ;;         stop     = integer
  ;;         captures = (list string)
  ;;
  ;; match?:   Flags either a match or non-match for the given input.
  ;; text:     The given input.
  ;; index:    The current index in the given input.
  ;; stop:     The length and terminus of the given input.
  ;; captures: A list of substrings copied from the given input.
  ;;
  ;; Side Note: (repeat px) where (nullable? px) = #t will create
  ;;            an infinitely-repeating parser. Nullable expressions
  ;;            are (repeat px), (maybe px), and (and-then) — expressions
  ;;            that can match an input without consuming it.

  ;; (match-with predicate) -> parser | raise exception
  ;;   where predicate = char | (procedure char) -> boolean
  (define match-with
    (lambda (x)

      (define raise-assertion
        (lambda (message object)
          (assertion-violation 'match-with message object)))

      (define predicate
        (cond [(char? x)
               (lambda (y) (char=? x y))]
              [(procedure? x)
               x]
              [else
               (raise-assertion "neither a procedure nor char" x)]))

      (lambda (match? text index stop captures)
        (cond [(= index stop)
               (values #f text index stop captures)]
              [(predicate (string-ref text index))
               (values #t text (+ index 1) stop captures)]
              [else
               (values #f text index stop captures)]))))

  ;; (literal-match pattern ...) -> parser | raise exception
  ;;   where pattern = string
  ;;
  ;; Returns a parser that matches text by repeatedly taking the left
  ;; derivative of a given set of patterns. The parser runs the patterns
  ;; in lockstep, never backtracking over the text being matched.
  (define literal-match
    (lambda xs

      (unless (for-all string? xs)
        (assertion-violation 'literal-match "all inputs must be strings" xs))

      (define ACCEPT (quote ACCEPT))
      (define REJECT (quote REJECT))

      (define PATTERNS (map string->list xs))

      (define derive
        (lambda (pattern prefix)
          (let ([head (car pattern)]
                [tail (cdr pattern)])
            (cond [(char=? head prefix)
                   (if (null? tail)
                       ACCEPT
                       tail)]
                  [else
                   REJECT]))))

      (define derive-lockstep
        (lambda (patterns prefix)
          (let loop ([current-list patterns]
                     [next-list    '()]
                     [accept?       #f])
            (cond [(null? current-list)
                   (values accept? next-list)]
                  [else
                   (let* ([pattern    (car current-list)]
                          [derivation (derive pattern prefix)])
                     (cond [(eq? derivation ACCEPT)
                            (loop (cdr current-list)
                                  next-list
                                  #t)]
                           [(eq? derivation REJECT)
                            (loop (cdr current-list)
                                  next-list
                                  accept?)]
                           [else
                            (loop (cdr current-list)
                                  (cons derivation next-list)
                                  accept?)]))]))))

      (define search
        (lambda (match? text index stop patterns saved-offset)
          (cond [(= index stop)
                 (values match? saved-offset)]
                [else
                 (let ([prefix (string-ref text index)])
                   (let-values ([(accept? patterns)
                                 (derive-lockstep patterns prefix)])
                     (cond [(null? patterns)
                            (values match? saved-offset)]
                           [accept?
                            (let ([offset (+ index 1)])
                              (search #t
                                      text
                                      offset
                                      stop
                                      patterns
                                      offset))]
                           [else
                            (search match?
                                    text
                                    (+ index 1)
                                    stop
                                    patterns
                                    saved-offset)])))])))

      (lambda (match? text index stop captures)
        (let-values ([(match? saved-offset)
                      (search match? text index stop PATTERNS index)])
          (if match?
              (values #t text saved-offset stop captures)
              (values #f text index stop captures))))))

  ;; (and-then parser ...) -> parser
  ;; (and-then) ≈ ε
  ;;
  ;; Sequences zero or more parsers. If any one parser fails,
  ;; the entire sequence fails, consuming no input.
  ;;
  ;; A sequence of zero parsers is equivalent to epsilon,
  ;; meaning the parser will always succeed, consuming no input.
  (define and-then
    (lambda parsers
      (lambda (match? text index stop captures)

        (define index-reset    index)
        (define captures-reset captures)

        (define loop
          (lambda (parsers match? text index stop captures)
            (if (null? parsers)
                (values #t text index stop captures)
                (let ([px (car parsers)])
                  (let-values ([(match? text next stop captures)
                                (px match? text index stop captures)])
                    (if match?
                        (loop (cdr parsers) match? text next stop captures)
                        (values #f text index-reset stop captures-reset)))))))

        (loop parsers match? text index stop captures))))

  ;; (maybe parser) -> parser
  ;;
  ;; Matches zero or one repetitions of the given parser.
  (define maybe
    (lambda (px)
      (lambda (match? text index stop captures)
        (let-values ([(match? text next stop captures)
                      (px match? text index stop captures)])
          (if match?
              (values #t text next stop captures)
              (values #t text index stop captures))))))

  ;; (repeat parser) -> parser
  ;;
  ;; Matches zero or more repetitions of the given parser.
  (define repeat
    (lambda (px)
      (define loop
        (lambda (match? text index stop captures)
          (let-values ([(match? text next stop captures)
                        (px match? text index stop captures)])
            (if match?
                (loop match? text next stop captures)
                (values #t text index stop captures)))))
      loop))

  ;; Matches one or more repetitions of the given parser.
  (define repeat+1
    (lambda (px)
      (and-then px (repeat px))))

  ;; (capture parser)    -> parser
  ;; (capture parser fn) -> parser
  ;;   where fn = (procedure string) -> any
  ;;
  ;; Copies the matching substring and pushes it onto a captures list,
  ;; saving it for return after an overall match. Transforms substring
  ;; by an optional procedure.
  (define capture
    (case-lambda
     [(px)
      (lambda (match? text index stop captures)
        (let-values ([(match? text next stop captures)
                      (px match? text index stop captures)])
          (if (and match? (< index next))
              (let ([captures (cons (substring text index next)
                                    captures)])
                (values #t text next stop captures))
              (values #f text index stop captures))))]
     [(px fn)
      (lambda (match? text index stop captures)
        (let-values ([(match? text next stop captures)
                      (px match? text index stop captures)])
          (if (and match? (< index next))
              (let ([captures (cons (fn (substring text index next))
                                    captures)])
                (values #t text next stop captures))
              (values #f text index stop captures))))]))

  ;; (capture-text-until predicate) -> parser
  ;;   where predicate = (procedure char) -> boolean
  ;;
  ;; Returns a parser that captures a substring whose terminus matches
  ;; either the given predicate or the end of the given string.
  (define capture-text-until
    (lambda (predicate)
      (lambda (match? text index stop captures)
        (let loop ([offset index])
          (cond [(= offset stop)
                 (let ([captures (cons (substring text index offset) captures)])
                   (values #t text offset stop captures))]
                [else
                 (let ([character (string-ref text offset)])
                   (cond [(predicate character)
                          (let ([captures (cons (substring text index offset) captures)])
                            (values #t text offset stop captures))]
                         [else
                          (loop (+ offset 1))]))])))))

  ;; (run parser text) -> captures | boolean
  ;;   where text     = string
  ;;         captures = (list string)
  ;;
  ;; Runs a parser over a string, returning either a list
  ;; of captured substrings or a boolean, reporting either
  ;; a match or non-match.
  (define run
    (lambda (parser text)
      (let ([stop (string-length text)])
        (let-values ([(match? text next stop captures)
                      (parser #f text 0 stop '())])
          (if match?
              (if (null? captures)
                  #t
                  (reverse captures))
              #f)))))
)
