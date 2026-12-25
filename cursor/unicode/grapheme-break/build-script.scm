(import (rnrs)
        (cursor unicode grapheme-break builders code-point-trie)
        (cursor unicode grapheme-break builders dfa)
        (cursor unicode grapheme-break builders tests))

(define DFA (build-dfa))

(define CODE-POINT-TRIE (build-code-point-trie))

(define TESTS (build-tests))

(define segmenter-library
  `(library (cursor unicode grapheme-break segmenter)
     (export segment)
     (import (rnrs))

     (define DFA-START-STATE ,(dfa-start DFA))
     (define DFA-FAIL-STATE  ,(cdr (dfa-fail DFA)))

     (define DFA-TABLE ,(dfa-table DFA))

     (define TRIE-PREFIX ,(code-point-trie-prefix CODE-POINT-TRIE))
     (define TRIE-BLOCK  ,(code-point-trie-block  CODE-POINT-TRIE))

     (define-syntax prefix-offset
       (syntax-rules ()
         [(_ code-point)
          (bitwise-bit-field code-point CODE-POINT-OFFSET CODE-POINT-SIZE)]))

     (define-syntax block-offset
       (syntax-rules ()
         [(_ code-point)
          (bitwise-bit-field code-point CODE-POINT-START CODE-POINT-OFFSET)]))

     (define-syntax char->property
       (syntax-rules ()
         [(_ character)
          (let ([code-point (char->integer character)])
            (vector-ref TRIE-BLOCK (+ (vector-ref TRIE-PREFIX (prefix-offset code-point))
                                      (suffix-offset code-point))))]))

     (define-syntax next-state
       (syntax-rules ()
         [(_ property state)
          (vector-ref DFA-TABLE (+ property state))]))

     (define-syntax fail-state?
       (syntax-rules ()
         [(_ state)
          (< state DFA-FAIL-STATE)]))

     (define segment
       (lambda (text size offset)
         (let loop ([state    DFA-START-STATE]
                    [offset-x offset]
                    [offset-y offset])
           (cond [(= offset-x size)
                  offset-y]
                 [else
                  (let* ([character (string-ref text offset-x)]
                         [property  (char->property character)]
                         [state     (next-state property state)])
                    (if (fail-state? state)
                        offset-y
                        (loop state (+ offset-x 1) offset-x)))]))))))

(define test-library
  `(library (cursor unicode grapheme-break tests)
     (export)
     (import (rnrs))))
