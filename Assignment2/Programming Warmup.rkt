#lang typed/racket
(require typed/rackunit)


;; 2.3.3

(define ticket-price : Real 5)
(define performance-cost : Real 20)
(define attendee-cost : Real 0.5)

;; the profit gained based on number of attendees
(define (total-profit [attendees : Integer]) : Real
  (-
   (* attendees ticket-price)
   (+
    performance-cost
    (* attendees attendee-cost))))

;;tests
(check-= (total-profit 10) 25 0.001)
(check-= (total-profit 20) 70 0.001)
(check-= (total-profit 5) 2.5 0.001)
(check-= (total-profit 2) -11 0.001)
(check-= (total-profit 100) 430 0.001)




;; 3.3.3

;; the surface area of a cylinder based on radius and height
(define (area-cylinder [radius : Real] [height : Real]) : Real
  (+
   (* 2
      pi
      radius
      height)
   (* 2
      pi
      radius
      radius)))

;;tests
(check-= (area-cylinder 2 3) (* 20 pi) 0.001)
(check-= (area-cylinder 3 4) (* 42 pi) 0.001)



;; 2.2

(define-type Suit (U 'club 'diamond 'heart 'spade))
(define-type Kind (U 'jack 'queen 'king))

(define-type Card (U Numeric FaceCard))

(struct Numeric ([suit : Suit] [pips : Integer]) #:transparent)
(struct FaceCard ([suit : Suit] [kind : Kind]) #:transparent)

;; takes a card and returns next higher card
(define (next-card [card : Card]) : Card
  (match card
    [(Numeric suit pips)
     (if (= pips 10)
         (FaceCard suit 'jack)
         (Numeric suit (+ pips 1)))]
    [(FaceCard suit kind)
     (match kind
       ['king (Numeric suit 1)]
       ['queen (FaceCard suit 'king)]
       ['jack (FaceCard suit 'queen)])]))

;;tests
(check-equal? (next-card (Numeric 'club 5)) (Numeric 'club 6))
(check-equal? (next-card (Numeric 'heart 10)) (FaceCard 'heart 'jack))
(check-equal? (next-card (FaceCard 'club 'jack)) (FaceCard 'club 'queen))
(check-equal? (next-card (FaceCard 'diamond 'queen)) (FaceCard 'diamond 'king))
(check-equal? (next-card (FaceCard 'spade 'king)) (Numeric 'spade 1))




;; 2.3

(define-type Polynomial (U Linear Quadratic))

(struct Linear ([A : Real] [B : Real]) #:transparent)
(struct Quadratic ([A : Real] [B : Real] [C : Real]) #:transparent)

;; takes polynomial and variable and gives result of polynomial
(define (interp [polynomial : Polynomial] [x : Real]) : Real
  (match polynomial
    [(Linear A B)
     (+ (* A x) B)]
    [(Quadratic A B C)
     (+ (* A x x) (* B x) C)]))

;;tests
(check-equal? (interp (Linear 5 3) 4) 23)
(check-equal? (interp (Linear 0 3) 4) 3)
(check-equal? (interp (Quadratic 2 5 4) 3) 37)
(check-equal? (interp (Quadratic 5 10 20) 2) 60)


;; 2.4

;; returns derivative of polynomial
(define (derivative [polynomial : Polynomial]) : Polynomial
  (match polynomial
    [(Linear A B) (Linear 0 A)]
    [(Quadratic A B C) (Linear (* 2 A) B)]))

;;tests
(check-equal? (derivative (Linear 5 10)) (Linear 0 5))
(check-equal? (derivative (Linear 0 20)) (Linear 0 0))
(check-equal? (derivative (Quadratic 5 10 20)) (Linear 10 10))
(check-equal? (derivative (Quadratic 20 2 30)) (Linear 40 2))




;; 2.5

(define-type BTree (U Leaf Node))

(struct Leaf ([symbol : Symbol]) #:transparent)
(struct Node ([left : BTree] [right : BTree]) #:transparent)

;;examples
(define tree1 (Leaf 'A))
(define tree2 (Node (Leaf 'A) (Leaf 'B)))
(define tree3 (Node
               (Node (Leaf 'A) (Leaf 'B))
               (Leaf 'C)))



;; 2.6

;; creates a binary tree of same shape with leaf nodes holding 'zz
(define (zz-tree [tree : BTree]) : BTree
  (match tree
    [(Node left right) (Node (zz-tree left) (zz-tree right))]
    [(Leaf symbol) (Leaf 'zz)]))

;;tests
(check-equal? (zz-tree tree1) (Leaf 'zz))
(check-equal? (zz-tree tree2) (Node (Leaf 'zz) (Leaf 'zz)))
(check-equal? (zz-tree tree3) (Node
                               (Node (Leaf 'zz) (Leaf 'zz))
                               (Leaf 'zz)))




;; 2.7

;; creates the mirror of the BTree, all symbols on the left go to right etc.
(define (mirror [tree : BTree]) : BTree
  (match tree
    [(Node left right) (Node (mirror right) (mirror left))]
    [(Leaf symbol) (Leaf symbol)]))

;;tests
(check-equal? (mirror tree1) (Leaf 'A))
(check-equal? (mirror tree2) (Node (Leaf 'B) (Leaf 'A)))
(check-equal? (mirror tree3) (Node
                              (Leaf 'C)
                              (Node (Leaf 'B) (Leaf 'A))))




;; 2.8

;; returns length of the shortest path to a leaf
(define (min-depth [tree : BTree]) : Integer
  (match tree
    [(Leaf symbol) 0]
    [(Node left right)
     (min
      (+ (min-depth left) 1)
      (+ (min-depth right) 1))]))

;;tests
(define treeA (Node
               (Node
                (Node
                 (Leaf 'A)
                 (Node (Leaf 'B) (Leaf 'C)))
                (Node (Leaf 'D) (Leaf 'E)))
               (Node
                (Node
                 (Leaf 'F)
                 (Node (Leaf 'G) (Leaf 'H)))
                (Leaf 'I))))

(define treeB (Node
               (Node
                (Node
                 (Leaf 'A)
                 (Node (Leaf 'B) (Leaf 'C)))
                (Node (Leaf 'D) (Leaf 'E)))
               (Node
                (Node
                 (Leaf 'F)
                 (Node (Leaf 'G) (Leaf 'H)))
                (Node
                 (Node (Leaf 'I) (Leaf 'J))
                 (Node (Leaf 'K) (Leaf 'L))))))

(define treeC (Leaf 'A))

(check-equal? (min-depth treeA) 2)
(check-equal? (min-depth treeB) 3)
(check-equal? (min-depth treeC) 0)




;; 2.9

;; true if the tree contains the target symbol, false otherwise
(define (contains? [tree : BTree] [target-symbol : Symbol]) : Boolean
  (match tree
    [(Leaf symbol)
     (if (equal? symbol target-symbol)
         true
         false)]
    [(Node left right)
     (or
      (contains? left target-symbol)
      (contains? right target-symbol))]))

;;tests
(check-equal? (contains? treeA 'E) true)
(check-equal? (contains? treeA 'T) false)
(check-equal? (contains? treeB 'I) true)
(check-equal? (contains? treeB 'O) false)
(check-equal? (contains? treeC 'A) true)



;; 2.10

;; replaces all leaf nodes of source tree with replacement tree
(define (subst [source : BTree] [target-symbol : Symbol] [replacement : BTree]) : BTree
  (match source
    [(Leaf symbol)
     (if (equal? symbol target-symbol)
         replacement
         (Leaf symbol))]
    [(Node left right)
     (Node
      (subst left target-symbol replacement)
      (subst right target-symbol replacement))]))

;;tests
(define treeD (Leaf 'A))
(define treeE (Node (Leaf 'A) (Leaf 'B)))
(define treeF (Node
               (Node (Leaf 'A) (Leaf 'B))
               (Leaf 'B)))

(check-equal? (subst treeD 'A treeE) treeE)
(check-equal? (subst treeD 'B treeE) treeD)
(check-equal? (subst treeE 'A treeE) (Node
                                      (Node (Leaf 'A) (Leaf 'B))
                                      (Leaf 'B)))
(check-equal? (subst treeF 'B treeE) (Node
                                      (Node (Leaf 'A)
                                            (Node (Leaf 'A) (Leaf 'B)))
                                      (Node (Leaf 'A) (Leaf 'B))))


