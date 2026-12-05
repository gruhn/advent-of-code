#lang racket

(struct button-bksp () #:transparent)
(struct button-oct () #:transparent)
(struct button-subst (x y) #:transparent)
(struct button-div (x) #:transparent)
(struct button-mul (x) #:transparent)
(struct button-concat (x) #:transparent)

(define (parse-input)
  (map parse-button (string-split (file->string "input/05.txt")))
)

(define (parse-button str)
  (match str
    ["[bksp]" (button-bksp)]
    ["[oct]" (button-oct)]
    [(regexp #rx"^\\[([0-9]+)->([0-9]+)\\]$" (list _ x y)) (button-subst x y)]
    [(regexp #rx"^\\[/([0-9]+)\\]$" (list _ x)) (button-div x)]
    [(regexp #rx"^\\[\\*([0-9]+)\\]$" (list _ x)) (button-mul x)]
    [(regexp #rx"^\\[([0-9]+)\\]$" (list _ x)) (button-concat x)]
  )
)

(define (parse-number str)
  (if (string=? str "")
      0
      (string->number str)
  )
)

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

(define (eval-bksp state)
  (let ([len (string-length state)])
    (if (<= len 1)
        "0"
        (substring state 0 (- len 1))
    )
  )
)

(define (eval-oct state)
  (apply string-append (reverse (map
    number->string
    (to-digits (parse-number state) 8)
  )))
)

(define (eval-subst state x y)
  (apply string-append (map
    (lambda (digit) (if (string=? digit x) y digit))
    (map string (string->list state))
  ))
)

(define (eval-div state x)
  (number->string
    (quotient
      (parse-number state)
      (parse-number x)
    )
  )
)

(define (eval-mul state x)
  (number->string
    (*
      (parse-number state)
      (parse-number x)
    )
  )
)

(define (eval-concat state x)
  (if (string=? state "0")
      x
      (string-append state x)
  )
)

(define (eval-button button state)
  (match button
    [(button-bksp) (eval-bksp state)]
    [(button-oct) (eval-oct state)]
    [(button-subst x y) (eval-subst state x y)]
    [(button-div x) (eval-div state x)]
    [(button-mul x) (eval-mul state x)]
    [(button-concat x) (eval-concat state x)]
  )
)

(define (eval-all state buttons)
  (foldl eval-button state buttons)
)

(define (part1 buttons)
  (foldl
    +
    0
    (remove-duplicates
      (map
        (lambda (bs) (parse-number (eval-all "0" bs)))
        ; (lambda (bs) (eval-all "0" bs))
        (append
          (for*/list ([a buttons]) (list a))
          (for*/list ([a buttons] [b buttons]) (list a b))
          (for*/list ([a buttons] [b buttons] [c buttons]) (list a b c))
        )
      )
    )
  )
)

(define (test actual expected)
  (unless (string=? actual expected)
    (error 'assert (string-append "expected " actual " to be " expected))
  )
)

(test (eval-concat "0" "1") "1")
(test (eval-concat "3" "3") "33")
(test (eval-mul "0" "11") "0")
(test (eval-mul "123" "11") "1353")
(test (eval-div "118" "7") "16")
(test (eval-div "16" "7") "2")
(test (eval-subst "101" "1" "8") "808")
(test (eval-subst "0" "0" "8") "8")
(test (eval-oct "123") "173")
(test (eval-oct "173") "255")
(test (eval-bksp "26") "2")
(test (eval-bksp "2") "0")
(test (eval-bksp "0") "0")

(part1 (parse-input))
