#lang racket
(require rackunit)

; add two numbers together
(define (add-nums a b)
  (+ a b))

;(add-nums 3 2)

(check-equal? (add-nums 5 6) 11)

; checks to see if sunny implies friday
(define (implication? sunny friday)
  (or (not sunny) friday))

(check-equal? (implication? true true) #t)
(check-equal? (implication? true false) #f)
(check-equal? (implication? false true) #t)
(check-equal? (implication? false false) #t)


; inserts "_" at the ith position of str
(define (string-insert str i)
  (string-append
   (substring str 0 i) "_" (substring str i (string-length str))))

(check-equal? (string-insert "helloworld" 5) "hello_world")
(check-equal? (string-insert "hithere" 2) "hi_there")

(define average-attendees 120)
(define standard-price 5.0)
(define varying-attendees 15)
(define price-increment 0.1)
(define fixed-cost 180)
(define variable-cost 0.04)

; computes # of attendees based on ticket-price
(define (attendees ticket-price)
  (- average-attendees (* (- ticket-price standard-price) (/ varying-attendees price-increment))))

(check-within (attendees 5.1) 105 0.001)


; computes revenue gained by ticket-price
(define (revenue ticket-price)
  (* ticket-price (attendees ticket-price)))

(check-within (revenue 5.1) 535.5 0.001)


; computes cost of a show
(define (cost ticket-price)
  (+ fixed-cost (* variable-cost (attendees ticket-price))))

(check-within (cost 5.1) 184.2 0.001)


; computes profit of a show
(define (profit ticket-price)
  (- (revenue ticket-price)
     (cost ticket-price)))

(check-within (profit 5.1) 351.3 0.001)



;4.2

; computes the interest earned on a deposit
(define (interest deposit-amount)
  (if (<= deposit-amount 1000)
      (* deposit-amount 0.04)
      (if (<= deposit-amount 5000)
          (* deposit-amount 0.045)
          (* deposit-amount 0.05))))

(check-= (interest 500) 20 0.001)      
(check-= (interest 1000) 40 0.001)
(check-= (interest 2000) 90 0.001)
(check-= (interest 5000) 225 0.001)
(check-= (interest 10000) 500 0.001)

