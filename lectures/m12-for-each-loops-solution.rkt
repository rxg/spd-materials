;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-advanced-reader.ss" "lang")((modname m12-for-each-loops-solution) (read-case-sensitive #t) (teachpacks ()) (htdp-settings #(#t constructor repeating-decimal #t #t none #f () #t)))
;;234567890123456789012345678901234567890123456789012345678901234
;;|<--           64 columns wide for projection              -->|

;; THIS FILE USES THE ADVANCED STUDENT LANGUAGE
;;

;; Week 12b - Loops, why, what, how to design.
;;
;;

(require spd/tags)
(require 2htdp/image)

;;
;; We have seen the basic mechanism of mutable variables, and
;; talked *briefly* about the ways in which mutation makes programs
;; potentially harder to understand and potentially harder to run
;; on parallel computers.

;; The way we deal with this in practice is to limit the part(s) of
;; the program that access any one mutable variable. The two most
;; common ways this happens are to:
;;  - use a locally defined mutable variable, often as an
;;    accumulator in a LOOP.
;;  - use a globally defined mutable variable that is systematically
;;    designed as a STATE VARIABLE.
;;
;; This file covers loops and loop accumulators.
;;




;; Our recent lectures have pointed out that
;; sometimes tail recursion makes it easier and clearer to design a program,
;; but sometimes ordinary recursion is easier and clearer
;; 

;;
;; Recall this silly little function - all it does is to copy its argument.
;;
(@htdf copy1)
(@signature (listof X) -> (listof X))
;; produce a copy of lox
(check-expect (copy1 empty) empty)
(check-expect (copy1 (list 1)) (list 1))
(check-expect (copy1 (list 1 2 3)) (list 1 2 3))

(@template-origin (listof X))

(define (copy1 lox)
  (cond [(empty? lox) empty]                ;base is empty
        [else
         (cons (first lox)                  ;combination is cons
               (copy1 (rest lox)))]))

;; Using an abstract function, foldr, we can succinctly design this function
(@htdf copy2)
(@signature (listof X) -> (listof X))
;; produce a copy of lox
(check-expect (copy2 empty) empty)
(check-expect (copy2 (list 1)) (list 1))
(check-expect (copy2 (list 1 2 3)) (list 1 2 3))

(@template-origin use-abstract-fn)

(define (copy2 lox)
  (foldr cons empty lox))

;;
;; We CAN ALSO design this function using foldl, but that gets a little
;; more complicated
;;
(@htdf copy3)
(@signature (listof X) -> (listof X))
;; produce a copy of lox
(check-expect (copy3 empty) empty)
(check-expect (copy3 (list 1)) (list 1))
(check-expect (copy3 (list 1 2 3)) (list 1 2 3))

(@template-origin use-abstract-fn accumulator)

(define (copy3 lox)
  ;; rsf is (listof X) ; elements of lox before x, in order
  (local [(define (update-rsf x rsf) (append rsf (list x)))
          (define rsf0 empty)]
    (foldl update-rsf rsf0 lox)))


;;
;; Using foldl is the abstract-function version of using a result-so-far
;; accumulator, which we could do manually
;;
(@htdf copy4)
(@signature (listof X) -> (listof X))
;; produce a copy of lox
(check-expect (copy4 empty) empty)
(check-expect (copy4 (list 1)) (list 1))
(check-expect (copy4 (list 1 2 3)) (list 1 2 3))

(@template-origin (listof X) accumulator)

(define (copy4 lox0)
  ;; rsf is (listof X) ; elements of lox0 before lox, in order
  (local [(define (fn-for-lox lox rsf)
            (cond [(empty? lox) rsf]               
                  [else
                   (fn-for-lox (rest lox)
                               (append rsf (list (first lox))))]))]
    (fn-for-lox lox0 empty)))


;;
;; Designing a "reverse" function using foldl (i.e. a result-so-far accumulator)
;; is just as clean as designing copy using foldr (i.e. the list template)
(@htdf rev1)
(@signature (listof X) -> (listof X))
;; produce a copy of lox but with the elements in reverse order
(check-expect (rev1 empty) empty)
(check-expect (rev1 (list 1)) (list 1))
(check-expect (rev1 (list 1 2 3)) (list 3 2 1))

(@template-origin use-abstract-fn)

(define (rev1 lox)
  (foldl cons empty lox))


;; We've seen more examples of this ordinary-recursion vs. tail-recursion
;; design tradeoff when considering tree and graph problems, depending on
;; whether you need a visited accumulator, a path accumulator, or both!

;; Unfortunately, many programming languages do not support
;; tail-recursion in a reliable way: if your tree or graph or list
;; is two long, a program written using tail-recursion will crash,
;; complaining about something called a STACK OVERFLOW.

;; Instead, they provide a fixed set of LOOPING CONSTRUCTS that make
;; it possible to traverse arbitrary sized data. Imagine that
;; the only way you could do a tail-recursive traversal in
;; ASL was with foldl -- that's a little like other languages,
;; although they don't provide just one such construct, they
;; typically provide 2 or 3.

;; Furthermore, these looping constructs typically expect you to use mutable
;; variables to represent accumulators.  Just like our copy and rev
;; examples, this makes some functions easier to design, but makes other
;; functions harder.  

;; To give you a sense of programming with loops, we will design some
;; functions using ASL's version of FOR-EACH LOOPS.  Most languages
;; provide loops as a primitive operator, but since ASL supports
;; tail recursion, we can define it as a function:

(@htdf for-each2)
(@signature (X -> Y) (listof X) -> Void)
;; apply fn to each element of lox, from first to last, and produce (void)

(check-expect (local [(define c 0)
                      (define (fn x) (set! c (+ c x)))]
                (list (for-each2 fn (list 1 2 3))
                      c))
              (list (void) 6))

(define (for-each2 fn lox)
  (cond [(empty? lox) (void)]
        [else
         (begin (fn (first lox))
                (for-each2 fn (rest lox)))]))


;; The for-each construct is a little bit like map: It consumes
;; a function and a list and calls the function once with each
;; item in the list as its argument. Unlike map, for-each does
;; not collect the results of the function: it *always* produces
;; (void). Instead it calls the function FOR EFFECT. 
;;
;; (for-each fn (list x0 x1 ... xn)) behaves like
;; (begin (fn x0) (fn x1) ... (fn xn) (void))


;; Systematic process for designing a function using a for-each loop:
;;
;; - Start by doing signature, purpose, stub, examples.
;;
;; - Optionally code the function definition as a non tail recursive
;;   version using the standard template.
;;
;; - Optionally code the function as a tail recursive function with
;;   an accumulator.
;;
;; - Code the function based on the for-each template.
;;
(define (fn-for-lox-foreach lox)
  ;; acc is <Type> ; <invariant> 
  (local [(define acc ...)]
    (begin
      (for-each (λ (x)
                  (set! acc (... x acc)))
                lox)
      (... acc))))

;; NOTE:
;; The full-fledged Racket programming language has a built-in
;; looping construct called for, that does exactly the same thing as
;; passing a λ to for-each, but makes things a bit more succinct.
;; Using for, we could replace the for-each above with the following:
#;
(for ([x lox])
  (set! acc (... x acc)))

;; this notation says "for each element x of lox, execute the set! for
;; its side-effects.  A little easier to read, but nothing new!


;; Problem:
;; Design the copy function, using a for-each loop and accumulator.
;; Compare it to the foldl version:
#;
(define (copy3 lox)
  ;; rsf is (listof X) ; elements of lox before x, in order
  (local [(define (update-rsf x rsf) (append rsf (list x)))
          (define rsf0 empty)]
    (foldl update-rsf rsf0 lox)))


(@htdf copy5)

(@signature (listof X) -> (listof X))
;; produce a copy of lox
(check-expect (copy5 empty) empty)
(check-expect (copy5 (list 1)) (list 1))
(check-expect (copy5 (list 1 2 3)) (list 1 2 3))

(@template-origin use-abstract-fn accumulator)

#;
(define (copy5 lox) empty) ;stub
#;
(define (copy5 lox)
  ;; rsf is <Type> ; <invariant> 
  (local [(define rsf ...)]
    (begin
      (for-each (λ (x)
                  (set! rsf (... x rsf)))
                lox)
      (... rsf))))


(define (copy5 lox)
  ;; rsf is (listof X) ; elements of lox before x, in order
  (local [(define rsf empty)]
    (begin
      (for-each (λ (x)
                  (set! rsf (append rsf (list x))))
                lox)
      rsf)))



;; Problem:
;;
;; Design a function called sequence? that consumes a list of natural numbers
;; and produces true if the list is a sequence, meaning each number is 1 larger
;; than the number before it.  Be sure to make (sequence? empty) produce true.
;;
;; For example:
;;    (sequence? (list))        ==> true
;;    (sequence? (list 2 3 4))  ==> true
;;    (sequence? (list 3 5 6))  ==> false
(@htdf sequence?)

(@signature (listof Natural) -> Boolean)
;; produce true if either lon is empty or each number is one more then previous

(check-expect (sequence? (list))  true)
(check-expect (sequence? (list 2 3 4)) true)
(check-expect (sequence? (list 3 5 6)) false)

(@template-origin (listof Natural) accumulator)

#;
(define (sequence? lon0) false) ;stub

#;
(define (sequence? lon0)
  ;; acc is <Type> ; <invariant> 
  (local [(define acc ...)]
    (begin
      (for-each (λ (n)
                  (set! acc (... n acc)))
                lon0)
      (... acc))))


(define (sequence? lon0)
  (if (empty? lon0)
      true
      ;; prev is Natural ; the element of lon0 immediately before n
      ;; rsf is Boolean
      ;; true if every element of lon0 before n is in sequence, else false
      (local [(define prev (first lon0))
              (define rsf true)]
        (begin
          (for-each (λ (n)
                      (local [(define old-prev prev)]
                        (begin
                          (set! prev n)
                          (set! rsf (and (= n (add1 old-prev)) rsf)))))
                    (rest lon0))
          rsf))))


;; Compare to the regular (tail-recursive) accumulator version:
#;
(define (sequence? lon0)
  ;; prev is Natural
  ;; Invariant: the element of lon0 immediately before lon
  ;; (sequence? (list 2 3 4))
  ;; (fn-for-lon (list 2 3 4) ???)
  ;; (fn-for-lon (list   3 4) 2)
  ;; (fn-for-lon (list     4) 3)
  ;; (fn-for-lon (list      ) 4)  ==> true
  (local [(define (fn-for-lon lon prev)
            (cond [(empty? lon) true]
                  [else (if (= (first lon) (add1 prev))  
                            (fn-for-lon (rest lon) (first lon))
                            false)]))]
    (if (empty? lon0)
        true
        (fn-for-lon (rest lon0) (first lon0)))))

;; actually, even though this is already tail recursive
;; adding an rsf accumulator helps
#;
(define (sequence? lon0)
  ;; prev is Natural ; the element of lon0 immediately before lon
  ;; rsf is Boolean
  ;; true if every element of lon0 before lon is in sequence, else false
  (local [(define (fn-for-lon lon prev rsf)
            (cond [(empty? lon) rsf]
                  [else
                   (fn-for-lon (rest lon)
                               (first lon)
                               (and (= (first lon) (add1 prev)) rsf))]))]
    (if (empty? lon0)
        true
        (fn-for-lon (rest lon0) (first lon0) true))))




