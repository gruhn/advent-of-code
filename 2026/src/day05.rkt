#lang racket

(define (to-digits num base)
  (cond
    [(= num 0) '()]
    [else
      (cons
        (modulo num base)
        (to-digits (quotient num base) base)
      )
    ]
  )
)

(define (from-digits digits base)
  (foldr
    (lambda (digit acc) (+ digit (* acc base)))
    0
    digits
  )
)

(define (eval-bksp)
  (lambda (state) (quotient state 10))
)

(define (eval-oct)
  (lambda (state) (from-digits (to-digits state 8) 10))
)

(define (eval-subst digit_find digit_replace)
  (lambda (state) (from-digits
    (map
      (lambda (digit_current) (if (= digit_current digit_find) digit_replace digit_current))
      (match (to-digits state 10)
        [(list) (list 0)]
        [digits digits]
      )
    )
    10
  ))
)

(define (eval-div x)
  (lambda (state) (quotient state x))
)

(define (eval-mul x)
  (lambda (state) (* state x))
)

(define (eval-concat x)
  (lambda (state) (+ (* state 10) x))
)


(define (test actual expected)
  (unless (= actual expected)
    (error 'assert (string-append "expected " (number->string actual) " to be " (number->string expected)))
  )
)

(test ((eval-concat 1) 0) 1)
(test ((eval-concat 3) 3) 33)
(test ((eval-mul 11) 0) 0)
(test ((eval-mul 11) 123) 1353)
(test ((eval-div 7) 118) 16)
(test ((eval-div 7) 16) 2)
(test ((eval-subst 1 8) 101) 808)
(test ((eval-subst 0 8) 0) 8)
(test ((eval-oct) 123) 173)
(test ((eval-oct) 173) 255)
(test ((eval-bksp) 26) 2)
(test ((eval-bksp) 2) 0)
(test ((eval-bksp) 0) 0)

(define (eval-all state buttons)
  (foldl (lambda (button state) (button state)) state buttons)
)

(define (reachable-states start-state max-state buttons known-states)
  (if (and (<= 0 start-state) (<= start-state max-state) (not (set-member? known-states start-state)))
      (foldl
        (lambda (button acc-states)
          (reachable-states (button start-state) max-state buttons acc-states)
        )
        (set-add known-states start-state)
        buttons
      )
      known-states
  )
)

(define (sum list)
  (foldl + 0 list)
)

(define (parse-button str)
  (match str
    ["[bksp]" (eval-bksp)]
    ["[oct]" (eval-oct)]
    [(regexp #rx"^\\[([0-9]+)->([0-9]+)\\]$" (list _ x y)) (eval-subst (string->number x) (string->number y))]
    [(regexp #rx"^\\[/([0-9]+)\\]$" (list _ x)) (eval-div (string->number x))]
    [(regexp #rx"^\\[\\*([0-9]+)\\]$" (list _ x)) (eval-mul (string->number x))]
    [(regexp #rx"^\\[([0-9]+)\\]$" (list _ x)) (eval-concat (string->number x))]
  )
)

(define input
  (map parse-button (string-split (file->string "input/05.txt")))
)

(display "Part 1: ")
(sum
  (remove-duplicates
    (map
      (lambda (bs) (eval-all 0 bs))
      (append
        (for*/list ([a input]) (list a))
        (for*/list ([a input] [b input]) (list a b))
        (for*/list ([a input] [b input] [c input]) (list a b c))
      )
    )
  )
)

(display "Part 2: ")
(sum
  ; 43193834 too low
  (set->list
    (reachable-states 0 9999 input (set))
  )
)
