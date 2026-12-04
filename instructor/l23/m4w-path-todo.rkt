;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-intermediate-lambda-reader.ss" "lang")((modname m4w-path-todo) (read-case-sensitive #t) (teachpacks ()) (htdp-settings #(#t constructor repeating-decimal #f #t none #f () #t)))
(require spd/tags)


;; 4-way Maze: Solves mazes with leftist (or uppity) tendencies
;; Version 4: Produce the path to the solution
;;            path accumulator is result so far
;;            tandem worklist (todo+paths) for tail recursion and rsf

;; READY-4-PYTHON: solve calls solve--todo in its trampoline (which
;;                 corresponds to starting a while loop)

;; Data definitions:

(@htdd Maze)
;; Maze is (listof Boolean)
;; interp. a square maze
;;         each side length is (sqrt (length <maze>))
;;         true  means open, can move through this
;;         false means a wall, cannot move into or through a wall
;;
(define (open? v) v)
(define (wall? v) (not v))

(define O true) ;Open
(define W false) ;Wall

(define M1
  (list O W W W W
        O O W O O
        W O W W W 
        W O W W W
        W O O O O))

(define M2
  (list O O O O O
        O W W W O
        O W W W O
        O W W W O
        O W W W O))

(define M3             ;forces backtracking in this solver
  (list O O O O O
        O W W W W
        O W W W W
        O W W W W 
        O O O O O))

(define M4
  (list O O O O O
        O W W W O
        O W O O O
        O W O W W
        W W O O O))

(define M5
  (list O O O O O
        O W O W O
        O O O O O
        O W O W O
        W O O W W))

(define M6
  (list O O O O O
        O W W W O
        O W O O O
        O W O W W
        W O O O O))

(define M7
  (list O O O O O O O O O O
        W W O W W O W W W O
        O O O W W O W O O O
        O W O O W O W O W W
        O W W O W O W O O O
        O W W O W O W W W O
        O W W O W O W O O O
        O W W O O O W O W W
        O O O O W W W O O O
        W W W W W O O W W O))

(define M8
  (list O O O O W
        O W W W O
        O W O O O
        O W O W O
        O O O W O))


(@htdd Pos)
(define-struct pos (x y))
;; Pos is (make-pos Integer Integer)
;; interp. an x, y position in the maze.
;;         0, 0 is upper left.
;;         the SIZE of a maze is (sqrt (length m))
;;         a position is only valid for a given maze if:
;;            - (<= 0 x (sub1 SIZE))
;;            - (<= 0 y (sub1 SIZE))
;;            - there is a true in the given cell
;;                         ;in a 5x5 maze:
(define P0 (make-pos 0 0)) ;upper left
(define P1 (make-pos 4 0)) ;upper right
(define P2 (make-pos 0 4)) ;lower left
(define P3 (make-pos 4 4)) ;lower right

;; Functions

(@htdf solve)
(@signature Maze -> Path)
;; produce a path through the maze if it is solvable, false otherwise
;; CONSTRAINT maze has a true at least in the upper left
(check-expect (solve M1) (list
                          (make-pos 0 0)
                          (make-pos 0 1)
                          (make-pos 1 1)
                          (make-pos 1 2)
                          (make-pos 1 3)
                          (make-pos 1 4)
                          (make-pos 2 4)
                          (make-pos 3 4)
                          (make-pos 4 4)))
(check-expect (solve M2) (list
                          (make-pos 0 0)
                          (make-pos 1 0)
                          (make-pos 2 0)
                          (make-pos 3 0)
                          (make-pos 4 0)
                          (make-pos 4 1)
                          (make-pos 4 2)
                          (make-pos 4 3)
                          (make-pos 4 4)))
(check-expect (solve M5) false)

(@template-origin encapsulated genrec arb-tree accumulator)

;; Termination Argument
;; trival: reaches lower right, or no more moves
;; reduction: add position to path, and move up,down,left,right maybe
;; argument: the longest possible acyclic path in a maze is
;;           finite, and the number of paths is finite, and
;;           we at most try each possible path once	  
#;
(define (solve m)
  ;; path (listof Pos)
  ;; the path taken from (0,0) to p
  ;; todo is (listof Pos)
  ;; work to do
  ;; paths is (listof (listof Pos))
  ;; the path corresponding to each entry in todo
  ;; CONSTRAINT: todo and paths must be the same length
  (local [(define (solve--p p path todo paths) 
            (cond [(solved? m p) (append path (list p))]
                  [else
                   (if (member? p path)
                       (solve--todo todo paths)
                       (local [(define ps (next-ps m p))
                               (define new-path (append path (list p)))]
                         (solve--todo (append ps todo)
                                      (append (n-copies (length ps) new-path)
                                              paths))))]))
          
          (define (solve--todo todo paths)
            (cond [(empty? todo) false]
                  [else
                   (solve--p (first todo)
                             (first paths)
                             (rest todo)
                             (rest paths))]))]
    (solve--todo (list (make-pos 0 0)) (list empty))))

;; the following version squishes solve--p into solve--todo to form one
;; tail-recursive function, which translates almost directly into a while loop
;; in Python
(define (solve m)
  ;; path (listof Pos)
  ;; the path taken from (0,0) to p
  ;; todo is (listof Pos)
  ;; work to do
  ;; paths is (listof (listof Pos))
  ;; the path corresponding to each entry in todo
  ;; CONSTRAINT: todo and paths must be the same length
  (local [(define (solve--todo todo paths)
            (cond [(empty? todo) false]
                  [else
                   ;the following inlines the result of calling solve--p
                   ;so we no longer have mutual recursion, just one big function:
                   #;
                   (solve--p (first todo)
                             (first paths)
                             (rest todo)
                             (rest paths))
                   (local [(define p^ (first todo))
                           (define path^ (first paths))
                           (define todo^ (rest todo))
                           (define paths^ (rest paths))]
                     (cond [(solved? m p^) (append path^ (list p^))]
                           [else
                            (if (member? p^ path^)
                                (solve--todo todo^ paths^)
                                (local [(define ps (next-ps m p^))
                                        (define new-path (append path^ (list p^)))]
                                  (solve--todo (append ps todo^)
                                               (append (n-copies (length ps) new-path)
                                                       paths^))))]))]))]
    (solve--todo (list (make-pos 0 0)) (list empty))))



(@htdf solved?)
(@signature Maze Pos -> Boolean)
;; produce true if pos is at the lower right
(check-expect (solved? M7 (make-pos 0 0)) false)
(check-expect (solved? M7 (make-pos 9 9)) true)

(@template-origin Pos)
(define (solved? m p)
  (and (= (pos-x p) (sub1 (maze-length m)))
       (= (pos-y p) (sub1 (maze-length m)))))


(@htdf next-ps)
(@signature Maze Pos -> (listof Pos))
;; produce next legal positions
(check-expect (next-ps M7 (make-pos 0 0))
              (list (make-pos 1 0)))
(check-expect (next-ps M8 (make-pos 0 0))
              (list (make-pos 0 1)
                    (make-pos 1 0)))

(@template-origin encapsulated use-abstract-fn)
(define (next-ps m p)
  (local [(define x (pos-x p))
          (define y (pos-y p))
          (@signature Pos -> Boolean)
          (@template-origin Pos)
          (define legal-pos?
            (lambda (p1)
              (and (<= 0 (pos-x p1) (sub1 (maze-length m)))  ;legal x
                   (<= 0 (pos-y p1) (sub1 (maze-length m)))  ;legal y
                   (open? (maze-ref m p1)))))]               ;open
    (filter legal-pos?   
            (list 
             (make-pos x (add1 y))        ;down
             (make-pos (add1 x) y)        ;right
             (make-pos (sub1 x) y)        ;left
             (make-pos x (sub1 y))))))    ;up


(@htdf maze-length)
(@signature Maze -> Natural)
;; produce the side length of the given maze
(check-expect (maze-length M8) 5)
(check-expect (maze-length M7) 10)

(define (maze-length m)
  (sqrt (length m)))


(@htdf maze-ref)
(@signature Maze Pos -> Boolean)
;; produce contents of maze at location p
;; CONSTRAINT: p is within bounds of maze
(check-expect (maze-ref M7 (make-pos 0 0)) O)
(check-expect (maze-ref M7 (make-pos 1 1)) W)

(@template-origin Pos)
(define (maze-ref m p)
  (list-ref m (+ (pos-x p) (* (maze-length m) (pos-y p)))))


(@htdf n-copies)
(@signature Natural Y -> (listof Y))
;; produce a list of n copies of y
(check-expect (n-copies 3 "yo") (list "yo" "yo" "yo"))
(check-expect (n-copies 2 "kanye") (list "kanye" "kanye"))

(@template-origin use-abstract-fn)
(define (n-copies n y)
  (build-list n (λ (_) y)))
