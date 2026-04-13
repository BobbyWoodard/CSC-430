#lang typed/racket
(require typed/rackunit)

;; joins list of strings in reverse order
(define (rev-str-app [str-list : (Listof String)]) : String
  #;(match str-list
    ['()        ....]
    [(cons f r) .... f .... (rev-str-app r)])
  (match str-list
    ['() ""]
    [(cons f r) (string-append (rev-str-app r) f)]))

(check-equal? (rev-str-app
               (cons "ball"
                     (cons "juice"
                           (cons "frog" '()))))
              "frogjuiceball")

(check-equal? (rev-str-app
               (cons "new"
                     (cons "world" '())))
              "worldnew")

(check-equal? (rev-str-app '()) "")


;;2. rev-str-app is labeled as (-> (Listof String) String),
;;indicating that the function itself is a String that takes in
;;Listof String as a parameter.
;;This makes sense because the output of the function is meant to be
;;a single string.
;;The type of '+' is a series of case statements, dependent on the
;;argument typing for what it returns. It is so long to account for
;;the many types that are allowed to be added.


;;3.

(define-type bicycle (U Trek Bianchi Gunnar))
(struct Trek ([number : Real]) #:transparent)
(struct Bianchi ([number : Real]) #:transparent)
(struct Gunnar ([number : Real]) #:transparent)


;;5.

;; returns list of Treks from a list of bicycles
(define (only-treks [bicycle-list : (Listof bicycle)]) : (Listof Trek)
  (cond
    [(empty? bicycle-list) '()]
    [else
     (if (Trek? (first bicycle-list))
         (cons (first bicycle-list) (only-treks (rest bicycle-list)))
         (only-treks (rest bicycle-list)))]))


;;tests
(check-equal? (only-treks (cons (Trek 5)
                                (cons (Bianchi 2)
                                      (cons (Trek 9)
                                            (cons (Gunnar 2) '())))))
              (cons (Trek 5)
                    (cons (Trek 9) '())))

(check-equal? (only-treks '())
              '())



;;6.


;; returns list of Bianchis from a list of bicycles
(define (only-bianchis [bicycle-list : (Listof bicycle)]) : (Listof Bianchi)
  (cond
    [(empty? bicycle-list) '()]
    [else
     (if (Bianchi? (first bicycle-list))
         (cons (first bicycle-list) (only-bianchis (rest bicycle-list)))
         (only-bianchis (rest bicycle-list)))]))


;;tests
(check-equal? (only-bianchis (cons (Bianchi 5)
                                (cons (Trek 2)
                                      (cons (Bianchi 9)
                                            (cons (Gunnar 2) '())))))
              (cons (Bianchi 5)
                    (cons (Bianchi 9) '())))

(check-equal? (only-bianchis '())
              '())



;;7.


;; takes bicycle list and bicycle predicate and returns
;; list of bicycles satisfying the predicate
(define (onlyThese [bicycle-list : (Listof bicycle)] [predicate : (-> bicycle Boolean)]) : (Listof bicycle)
  (cond
    [(empty? bicycle-list) '()]
    [else
     (if (predicate (first bicycle-list))
         (cons (first bicycle-list) (onlyThese (rest bicycle-list) predicate))
         (onlyThese (rest bicycle-list) predicate))]))


;;tests
(check-equal? (onlyThese (cons (Bianchi 5)
                                (cons (Trek 2)
                                      (cons (Bianchi 9)
                                            (cons (Gunnar 2) '()))))
                         Bianchi?)
              (cons (Bianchi 5)
                    (cons (Bianchi 9) '())))

(check-equal? (onlyThese (cons (Trek 5)
                                (cons (Bianchi 2)
                                      (cons (Trek 9)
                                            (cons (Gunnar 2) '()))))
                         Trek?)
              (cons (Trek 5)
                    (cons (Trek 9) '())))

(check-equal? (onlyThese '() Gunnar?)
              '())



;;8.

;; appends two lists together
(define (my-append [list1 : (Listof Any)] [list2 : (Listof Any)]) : (Listof Any)
  (match list1
    ['() list2]
    [(cons f r) (cons f (my-append r list2))]))

(check-equal? (my-append '(a b c) '(d e f)) '(a b c d e f))
(check-equal? (my-append '(a b c d) '(e f)) '(a b c d e f))
(check-equal? (my-append '(a b) '()) '(a b))
(check-equal? (my-append '() '(a b)) '(a b))
(check-equal? (my-append '() '()) '())



;;9.

;; returns the first n elements of the list
(define (my-take [list : (Listof Any)] [n : Real]) : (Listof Any)
  (match list
    ['() '()]
    [(cons f r)
     (if (<= n 0)
         '()
         (cons f (my-take r (- n 1))))]))


;;tests
(check-equal? (my-take '(a b c d) 2) '(a b))
(check-equal? (my-take '(a b c d e f) 5) '(a b c d e))
(check-equal? (my-take '(a b c d) 10) '(a b c d))
(check-equal? (my-take '(a b c d) 0) '())
(check-equal? (my-take '() 0) '())


