#lang typed/racket
(require typed/rackunit)

; add two numbers together
(define (add-nums [a : Real] [b : Real]) : Real
  (+ a b))

;(add-nums 3 2)

(check-equal? (add-nums 5 6) 11)


;Exercise 15

; checks to see if sunny implies friday
(define (==> [sunny : Boolean] [friday : Boolean]) : Boolean
  (or (not sunny) friday))

(check-equal? (==> true true) #t)
(check-equal? (==> true false) #f)
(check-equal? (==> false true) #t)
(check-equal? (==> false false) #t)


;Exercise 19

; inserts "_" at the ith position of str
(define (string-insert [str : String] [i : Integer]) : String
  (string-append
   (substring str 0 i) "_" (substring str i (string-length str))))

(check-equal? (string-insert "helloworld" 5) "hello_world")
(check-equal? (string-insert "hithere" 2) "hi_there")


;Exercise 27

;(: average-attendees Real)
(define average-attendees : Real 120)

(: standard-price Real)
(define standard-price 5.0)

(: varying-attendees Real)
(define varying-attendees 15)

(: price-increment Real)
(define price-increment 0.1)

(: fixed-cost Real)
(define fixed-cost 180)

(: variable-cost Real)
(define variable-cost 0.04)

; computes # of attendees based on ticket-price
(define (attendees [ticket-price : Real]) : Real
  (- average-attendees (* (- ticket-price standard-price) (/ varying-attendees price-increment))))

(check-= (attendees 5.1) 105 0.001)


; computes revenue gained by ticket-price
(define (revenue [ticket-price : Real]) : Real
  (* ticket-price (attendees ticket-price)))

(check-= (revenue 5.1) 535.5 0.001)


; computes cost of a show
(define (cost [ticket-price : Real]) : Real
  (+ fixed-cost (* variable-cost (attendees ticket-price))))

(check-= (cost 5.1) 184.2 0.001)


; computes profit of a show
(define (profit [ticket-price : Real]) : Real
  (- (revenue ticket-price)
     (cost ticket-price)))

(check-= (profit 5.1) 351.3 0.001)



;4.2

; computes the interest earned on a deposit
(define (interest [deposit-amount : Real]) : Real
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



;4.4

(define-type Office-Furniture (U Desk Bookshelf))
(struct Desk ([width : Real] [height : Real] [depth : Real]) #:transparent)
(struct Bookshelf ([depth : Real] [shelf-amount : Real] [shelf-width : Real]) #:transparent)

; consumes a piece of furniture and returns how much floorspace it takes up
(define (furniture-footprint [furniture : Office-Furniture]) : Real
  (match furniture
    [(Desk width height depth) (* width depth)]
    [(Bookshelf depth shelf-amount shelf-width) (* depth shelf-width)]))

(define my-desk (Desk 5 5 10))
(define my-bookshelf (Bookshelf 4 12 3))

(check-= (furniture-footprint my-desk) 50 0.001)
(check-= (furniture-footprint my-bookshelf) 12 0.001)
(check-= (furniture-footprint (Desk 1 2 3)) 3 0.001)
(check-= (furniture-footprint (Bookshelf 3 22 1.5)) 4.5 0.001)
