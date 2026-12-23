(library (cursor unicode grapheme-break builders code-point-trie)
  (export build-code-point-trie
          code-point-trie-prefix
          code-point-trie-block
          CODE-POINT-START
          CODE-POINT-OFFSET
          CODE-POINT-SIZE
          (rename (unit-tests code-point-trie:unit-tests)))
  (import (rnrs)
          (cursor unicode grapheme-break constants)
          (cursor unicode grapheme-break parsers)
          (cursor tools))

  ;; === Constants ===

  (define PERIOD     #\.)
  (define SEMICOLON  #\;)
  (define HASH       #\#)
  (define SPACE      #\space)
  (define HEX-DIGITS "0123456789abcdefABCDEF")

  (define CODE-POINT-MAX    #x10FFFF)
  (define CODE-POINT-BOUND  (+ CODE-POINT-MAX 1))
  (define CODE-POINT-START    0)
  (define CODE-POINT-OFFSET   8)
  (define CODE-POINT-SIZE    32)
  (define BLOCK-SIZE        256)

  (define PATH:DERIVED-CORE   "../../data/DerivedCoreProperties.txt")
  (define PATH:GRAPHEME-BREAK "../../data/GraphemeBreakProperty.txt")
  (define PATH:EMOJI          "../../data/emoji-data.txt")

  (define HEADER-INDIC-CONJUNCT        "# Derived Property: Indic_Conjunct_Break\n")
  (define HEADER-EXTENDED-PICTOGRAPHIC "# All omitted code points have Extended_Pictographic=No\n")

  ;; === Data Types ===

  ;; record: code-point-data
  ;; constructor: (make-code-point-data start stop property) -> code-point-data
  ;;                where start    = number
  ;;                      stop     = number
  ;;                      property = number, grapheme-break constant
  ;;
  ;; Data field from within the unicode database.
  (define-record-type code-point-data
    (fields start
            stop
            property))

  ;; record: code-point-trie
  ;; constructor: (make-code-point-trie prefix block) -> code-point-trie
  ;;                where prefix = (vector number)
  ;;                      block  = (vector number)
  ;;
  ;; A prefix trie, implemented as a multi-stage lookup table.
  (define-record-type code-point-trie
    (fields prefix
            block))

  ;; === Parsers, Predicates, and Conversions ===

  (define string->hex
    (lambda (text)
      (string->number text 16)))

  (define hex-digit?
    (let ([set (make-charset HEX-DIGITS)])
      (lambda (x)
        (charset-has? set x))))

  (define whitespace     (repeat (match-with SPACE)))

  (define period         (match-with PERIOD))

  (define semicolon      (match-with SEMICOLON))

  (define hex-digit      (match-with hex-digit?))

  (define range-operator (and-then period period))

  (define code-point
    (capture
     (and-then hex-digit
               hex-digit
               hex-digit
               hex-digit
               (maybe
                (and-then hex-digit
                          (maybe hex-digit))))))

  (define code-points
    (and-then code-point (maybe (and-then range-operator code-point))))

  (define property
    (capture
     (literal-match CR-STRING
                    LF-STRING
                    CONTROL-STRING
                    L-STRING
                    V-STRING
                    LV-STRING
                    LVT-STRING
                    T-STRING
                    REGIONAL-INDICATOR-STRING
                    PREPEND-STRING
                    EXTEND-STRING
                    ZWJ-STRING
                    SPACING-MARK-STRING
                    INDIC-CONSONANT-STRING
                    INDIC-EXTEND-STRING
                    INDIC-LINKER-STRING
                    EXTENDED-PICTOGRAPHIC-STRING)))

  (define field-parser
    (and-then whitespace code-points whitespace semicolon whitespace property))

  ;; (parse-field line) -> (code-point-data start stop property) | #f | raise exception
  ;;   where line = string
  ;;
  ;; Parses a given string, either returning a code-point-data record from a match,
  ;; or boolean false on a non-match. Will raise exceptions on unexpected inputs
  ;; and outputs.
  (define parse-field
    (lambda (line)

      (define raise-assertion
        (lambda (message object)
          (assertion-violation 'parse-field message object)))

      (define output (run field-parser line))

      (cond [(eq? output #f)
             #f]
            [(list? output)
             (let ([size (length output)])
               (cond [(= size 2)
                      (let ([start    (string->hex (list-ref output 0))]
                            [property (string->grapheme-break (list-ref output 1))])
                        (make-code-point-data start start property))]
                     [(= size 3)
                      (let ([start    (string->hex (list-ref output 0))]
                            [stop     (string->hex (list-ref output 1))]
                            [property (string->grapheme-break (list-ref output 2))])
                        (make-code-point-data start stop property))]
                     [else
                      (raise-assertion "output must contain 2 to 3 fields" output)]))]
            [else
             (raise-assertion "unexpected output" output)])))

  ;; (find-string pattern) -> scanner | raise exception
  ;;   where pattern = string
  ;;         scanner = (procedure port) -> boolean
  ;;
  ;; Inputs a pattern and outputs an anchored, multi-line, non-backtracking,
  ;; pattern-matching function, tailored to finding a match within
  ;; a textual-input port.
  (define find-string
    (lambda (pattern)

      (define raise-assertion
        (lambda (message object)
          (assertion-violation 'find-string message object)))

      (define PATTERN-RESET (string->list pattern))

      (define skip-line
        (lambda (port)
          (let loop ()
            (let ([x (get-char port)])
              (unless (or (port-eof? port)
                          (char=? x #\newline))
                (loop))))))

      (lambda (port)

        (unless (and (textual-port? port) (input-port? port))
          (raise-assertion "not a textual input port" port))

        (let loop ([pattern PATTERN-RESET])
          (cond [(null? pattern)
                 #t]
                [(port-eof? port)
                 #f]
                [else
                 (let ([x (car pattern)]
                       [y (get-char port)])
                   (cond [(char=? x y)
                          (loop (cdr pattern))]
                         [else
                          (skip-line port)
                          (loop PATTERN-RESET)]))])))))

  ;; === Scanners ===
  ;;
  ;; The files DerivedCoreProperties.txt and emoji-data.txt contain
  ;; many properties not needed for grapheme cluster segmentation.
  ;; The following two procedures are designed to quickly scan for
  ;; the head of a desired section, reducing the workload
  ;; for subsequent parsers.
  ;;
  ;; If a scan returns boolean true, the port will have advanced
  ;; past the terminus of the matching string. If a scan returns
  ;; boolean false, it will have exhausted the port's contents.

  ;; (indic-conjunct-header? port) -> boolean
  ;;   where port = textual-input port
  (define indic-conjunct-header?
    (find-string HEADER-INDIC-CONJUNCT))

  ;; (extended-pictographic-header? port) -> boolean
  ;;   where port = textual-input port
  (define extended-pictographic-header?
    (find-string HEADER-EXTENDED-PICTOGRAPHIC))

  ;; === Code-Point-Trie Builders ===

  ;; (build-property-map port) -> property-map
  ;;   where port         = textual input port
  ;;         property-map = (hashtable code-point property)
  (define build-property-map
    (lambda (port)

      ;; (hashtable code-point property)
      (define property-map (make-eqv-hashtable))

      (define enumerate
        (lambda (data)
          (let ([start    (code-point-data-start    data)]
                [stop     (code-point-data-stop     data)]
                [property (code-point-data-property data)])
            (let loop ([code-point start] )
              (cond [(= code-point stop)
                     (hashtable-set! property-map code-point property)]
                    [else
                     (hashtable-set! property-map code-point property)
                     (loop (+ code-point 1))])))))

      (let loop ([line (get-line port)])
        (cond [(eof-object? line)
               property-map]
              [else
               (let ([data (parse-field line)])
                 (cond [(code-point-data? data)
                        (enumerate data)
                        (loop (get-line port))]
                       [else
                        (loop (get-line port))]))]))))

  ;; (file->property-map path)              -> property-map
  ;; (file->property-map path found-prefix) -> property-map
  ;;   where path          = string
  ;;         header?       = (procedure port) -> boolean
  ;;         property-map  = (hashtable codepoint property)
  (define file->property-map
    (case-lambda
     [(path)
      (let ([file (open-input-file path)])
        (call-with-port file build-property-map))]

     [(path header?)
      (let ([file (open-input-file path)]
            [raise-assertion
             (lambda (message object)
               (assertion-violation 'file->property-map message object))])
        (cond [(header? file)
               (call-with-port file build-property-map)]
              [else
               (close-port file)
               (raise-assertion "file does not contain expected header" path)]))]))

  ;; (build-code-point-trie) -> code-point-trie
  (define build-code-point-trie
    (lambda ()
      (define append-block
        (lambda (block sequence)
          (let ([size BLOCK-SIZE])
            (let loop ([index 0]
                       [xs    sequence])
              (cond [(= index size)
                     xs]
                    [else
                     (let ([element (vector-ref block index)])
                       (loop (+ index 1)
                             (cons element xs)))])))))

      (define make-block
        (lambda ()
          (make-vector BLOCK-SIZE 0)))

      (define GBP-MAP   (file->property-map PATH:GRAPHEME-BREAK))
      (define INDIC-MAP (file->property-map PATH:DERIVED-CORE indic-conjunct-header?))
      (define EMOJI-MAP (file->property-map PATH:EMOJI extended-pictographic-header?))

      ;; (hashtable block index)
      ;;   where block = (vector integer), vector-length = 256
      ;;         index = integer
      (define block-map (make-hashtable equal-hash equal?))

      (let loop ([offset         0]
                 [stage-1       '()]
                 [stage-2       '()]
                 [stage-2-offset 0]
                 [block          (make-block)]
                 [block-offset   0])
        (cond [(= offset CODE-POINT-BOUND)
               (make-code-point-trie (list->vector (reverse stage-1))
                                     (list->vector (reverse stage-2)))]
              [else
               (let* ([property
                       (let ([gbp   (hashtable-ref GBP-MAP offset OTHER)]
                             [indic (hashtable-ref INDIC-MAP offset OTHER)]
                             [emoji (hashtable-ref EMOJI-MAP offset OTHER)])
                         (cond [(= emoji EXTENDED-PICTOGRAPHIC)
                                emoji]
                               [(= indic INDIC-LINKER)
                                (if (= gbp EXTEND)
                                    INDIC-LINKER-AND-EXTEND
                                    INDIC-LINKER-SUB-EXTEND)]
                               [(not (= indic OTHER))
                                indic]
                               [else
                                gbp]))]
                      [block (begin (vector-set! block block-offset property)
                                    block)]
                      [block-offset (+ block-offset 1)])
                 (cond [(and (< block-offset BLOCK-SIZE)
                             (not (= offset CODE-POINT-MAX)))
                        (loop (+ offset 1)
                              stage-1
                              stage-2
                              stage-2-offset
                              block
                              block-offset)]
                       [else
                        (let ([existing-offset (hashtable-ref block-map block #f)])
                          (cond [existing-offset
                                 (loop (+ offset 1)
                                       (cons existing-offset stage-1)
                                       stage-2
                                       stage-2-offset
                                       (make-block)
                                       0)]
                                [else
                                 (hashtable-set! block-map block stage-2-offset)
                                 (loop (+ offset 1)
                                       (cons stage-2-offset stage-1)
                                       (append-block block stage-2)
                                       (+ stage-2-offset BLOCK-SIZE)
                                       (make-block)
                                       0)]))]))]))))

  (define unit-tests
    (test-chunk
     "Codepoint Trie"
     ([parser-state (lambda xs xs)]
      [catch-parser-state
       (lambda (parser text)
         (let ([stop (string-length text)])
           (let-values ([(match? text index stop captures)
                         (parser #f text 0 stop '())])
             (parser-state match? text index stop captures))))]
      [false?
       (lambda (x)
         (and (boolean? x) (eq? x #f)))]
      [code-point-data-equal?
       (lambda (x y)
         (and (code-point-data? x)
              (code-point-data? y)
              (let ([start-x    (code-point-data-start x)]
                    [start-y    (code-point-data-start y)]
                    [stop-x     (code-point-data-stop x)]
                    [stop-y     (code-point-data-stop y)]
                    [property-x (code-point-data-property x)]
                    [property-y (code-point-data-property y)])
                (equal? (list start-x stop-x property-x)
                        (list start-y stop-y property-y)))))])

     (test-assert "parser combinator: code-points, single"
                  equal?
                  (catch-parser-state code-points "002B")
                  (parser-state #t "002B" 4 4 '("002B")))

     (test-assert "parser combinator: code-points, double"
                  equal?
                  (catch-parser-state code-points "003C..003E")
                  (parser-state #t "003C..003E" 10 10 '("003E" "003C")))

     (test-assert "parser combinator: property"
                  equal?
                  (catch-parser-state property "Prepend")
                  (parser-state #t "Prepend" 7 7 '("Prepend")))

     (test-assert "parser combinator: property, indic"
                  equal?
                  (catch-parser-state property "InCB; Consonant")
                  (parser-state #t "InCB; Consonant" 15 15 '("InCB; Consonant")))

     (test-assert "parser combinator: field-parser #1"
                  equal?
                  (catch-parser-state field-parser "11A84..11A89 ; Prepend")
                  (parser-state #t "11A84..11A89 ; Prepend" 22 22 '("Prepend" "11A89" "11A84")))

     (test-assert "parser combinator: field-parser #2"
                  equal?
                  (catch-parser-state field-parser "11082 ; SpacingMark")
                  (parser-state #t "11082 ; SpacingMark" 19 19 '("SpacingMark" "11082")))

     (test-assert "parser-combinator: field-parser #3"
                  equal?
                  (catch-parser-state field-parser "0D4D ; InCB; Linker")
                  (parser-state #t "0D4D ; InCB; Linker" 19 19 '("InCB; Linker" "0D4D")))

     (test-assert "parse-field #1"
                  code-point-data-equal?
                  (parse-field "094D ; InCB; Linker # Mn DEVANAGARI SIGN VIRAMA")
                  (make-code-point-data 2381 2381 INDIC-LINKER))

     (test-assert "parse-field #2"
                  code-point-data-equal?
                  (parse-field "0949..094C ; SpacingMark # Mc [4] DEVANAGARI VOWEL SIGN CANDRA O..DEVANAGARI VOWEL SIGN AU")
                  (make-code-point-data 2377 2380 SPACING-MARK))))
)
