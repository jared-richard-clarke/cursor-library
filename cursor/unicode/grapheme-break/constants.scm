(library (cursor unicode grapheme-break constants)
  (export OTHER
          CR
          LF
          CONTROL
          L
          V
          LV
          LVT
          T
          REGIONAL-INDICATOR
          PREPEND
          EXTEND
          ZWJ
          SPACING-MARK
          INDIC-CONSONANT
          INDIC-EXTEND
          INDIC-LINKER-AND-EXTEND
          INDIC-LINKER-SUB-EXTEND
          EXTENDED-PICTOGRAPHIC
          INDIC-LINKER
          STRING:OTHER
          STRING:CR
          STRING:LF
          STRING:CONTROL
          STRING:L
          STRING:V
          STRING:LV
          STRING:LVT
          STRING:T
          STRING:REGIONAL-INDICATOR
          STRING:PREPEND
          STRING:EXTEND
          STRING:ZWJ
          STRING:SPACING-MARK
          STRING:INDIC-CONSONANT
          STRING:INDIC-EXTEND
          STRING:INDIC-LINKER
          STRING:EXTENDED-PICTOGRAPHIC
          ALPHABET
          ALPHABET-LENGTH
          grapheme-break-property?
          string->grapheme-break)
  (import (rnrs)
          (cursor tools))

  ;; === Enumerated Constants ===

  ;; - Extended Grapheme Break Properties -
  (define OTHER                    0)
  (define CR                       1)
  (define LF                       2)
  (define CONTROL                  3)
  (define L                        4)
  (define V                        5)
  (define LV                       6)
  (define LVT                      7)
  (define T                        8)
  (define REGIONAL-INDICATOR       9)
  (define PREPEND                 10)
  (define EXTEND                  11)
  (define ZWJ                     12)
  (define SPACING-MARK            13)
  ;; - Indic Break Properties -
  (define INDIC-CONSONANT         14)
  (define INDIC-EXTEND            15)
  ;; Linker ∩ Extend
  (define INDIC-LINKER-AND-EXTEND 16)
  ;; Linker \ Extend
  (define INDIC-LINKER-SUB-EXTEND 17)
  ;; - Extended Pictographic Property -
  (define EXTENDED-PICTOGRAPHIC   18)

  ;; - Indic Linker Property -
  ;;
  ;; A distinct indic-conjunct break property that in a DFA
  ;; must either include or exclude the Extend property.
  (define INDIC-LINKER 19)

  ;; === Grapheme Break Identifier Strings ===

  (define STRING:OTHER                 "Other")
  (define STRING:CR                    "CR")
  (define STRING:LF                    "LF")
  (define STRING:CONTROL               "Control")
  (define STRING:L                     "L")
  (define STRING:V                     "V")
  (define STRING:LV                    "LV")
  (define STRING:LVT                   "LVT")
  (define STRING:T                     "T")
  (define STRING:REGIONAL-INDICATOR    "Regional_Indicator")
  (define STRING:PREPEND               "Prepend")
  (define STRING:EXTEND                "Extend")
  (define STRING:ZWJ                   "ZWJ")
  (define STRING:SPACING-MARK          "SpacingMark")
  (define STRING:INDIC-CONSONANT       "InCB; Consonant")
  (define STRING:INDIC-EXTEND          "InCB; Extend")
  (define STRING:INDIC-LINKER          "InCB; Linker")
  (define STRING:EXTENDED-PICTOGRAPHIC "Extended_Pictographic")

  ;; === DFA Alphabet ===

  (define ALPHABET
    (list OTHER
          CR
          LF
          CONTROL
          L
          V
          LV
          LVT
          T
          REGIONAL-INDICATOR
          PREPEND
          EXTEND
          ZWJ
          SPACING-MARK
          INDIC-CONSONANT
          INDIC-EXTEND
          INDIC-LINKER-AND-EXTEND
          INDIC-LINKER-SUB-EXTEND
          EXTENDED-PICTOGRAPHIC))

  (define ALPHABET-LENGTH (length ALPHABET))

  ;; === Grapheme Break Predicate ===

  (define grapheme-break-set
    (let ([table    (make-eqv-hashtable)]
          [set-list (list OTHER
                          CR
                          LF
                          CONTROL
                          L
                          V
                          LV
                          LVT
                          T
                          REGIONAL-INDICATOR
                          PREPEND
                          EXTEND
                          ZWJ
                          SPACING-MARK
                          INDIC-CONSONANT
                          INDIC-EXTEND
                          INDIC-LINKER
                          EXTENDED-PICTOGRAPHIC)])
      (fold-left (lambda (accum property)
                   (hashtable-set! accum property #t)
                   accum)
                 table
                 set-list)))

  (define grapheme-break-property?
    (lambda (x)
      (and (number? x)
           (hashtable-contains? grapheme-break-set x))))

  ;; === Grapheme Break Identifier String Conversion ===

  ;; Maps grapheme-break identifier strings to their enumerated constants.
  (define grapheme-break-string-table
    (string-hashtable (STRING:OTHER                 OTHER)
                      (STRING:CR                    CR)
                      (STRING:LF                    LF)
                      (STRING:CONTROL               CONTROL)
                      (STRING:L                     L)
                      (STRING:V                     V)
                      (STRING:LV                    LV)
                      (STRING:LVT                   LVT)
                      (STRING:T                     T)
                      (STRING:REGIONAL-INDICATOR    REGIONAL-INDICATOR)
                      (STRING:PREPEND               PREPEND)
                      (STRING:EXTEND                EXTEND)
                      (STRING:ZWJ                   ZWJ)
                      (STRING:SPACING-MARK          SPACING-MARK)
                      (STRING:INDIC-CONSONANT       INDIC-CONSONANT)
                      (STRING:INDIC-EXTEND          INDIC-EXTEND)
                      (STRING:INDIC-LINKER          INDIC-LINKER)
                      (STRING:EXTENDED-PICTOGRAPHIC EXTENDED-PICTOGRAPHIC)))

  (define string->grapheme-break
    (lambda (x)
      (let ([constant (hashtable-ref grapheme-break-string-table x #f)])
        (unless constant
          (assertion-violation 'string->grapheme-break
                               "not a grapheme-break"
                               x))
        constant)))
)
