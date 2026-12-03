#/usr/bin/env python3 -B


"""
m4w-path-loop.py - 4-way Maze, transliterated from tail-recursive Racket
                   into Python
"""

from collections import namedtuple
from math import isqrt

# TODO - Add CPSC107 Design Elements (Python style)


# Maze is (listof Boolean)
# interp. a square maze
#         each side length is (sqrt (length <maze>))
#         true  means open, can move through this
#         false means a wall, cannot move into or through a wall
#

def isOpen(v):
    return v

def isWall(v):
    return not v

O = True # Open
W = False # Wall

M1 = [O, W, W, W, W,
      O, O, W, O, O,
      W, O, W, W, W, 
      W, O, W, W, W,
      W, O, O, O, O,]

M2 = [O, O, O, O, O,
      O, W, W, W, O,
      O, W, W, W, O,
      O, W, W, W, O,
      O, W, W, W, O,]

M3 = [O, O, O, O, O,         # forces backtracking in this solver
      O, W, W, W, W,
      O, W, W, W, W,
      O, W, W, W, W, 
      O, O, O, O, O,]

M4 = [O, O, O, O, O,
      O, W, W, W, O,
      O, W, O, O, O,
      O, W, O, W, W,
      W, W, O, O, O,]

M5 = [O, O, O, O, O,
      O, W, O, W, O,
      O, O, O, O, O,
      O, W, O, W, O,
      W, O, O, W, W,]

M6 = [O, O, O, O, O,
      O, W, W, W, O,
      O, W, O, O, O,
      O, W, O, W, W,
      W, O, O, O, O,]

M7 = [O, O, O, O, O, O, O, O, O, O,
      W, W, O, W, W, O, W, W, W, O,
      O, O, O, W, W, O, W, O, O, O,
      O, W, O, O, W, O, W, O, W, W,
      O, W, W, O, W, O, W, O, O, O,
      O, W, W, O, W, O, W, W, W, O,
      O, W, W, O, W, O, W, O, O, O,
      O, W, W, O, O, O, W, O, W, W,
      O, O, O, O, W, W, W, O, O, O,
      W, W, W, W, W, O, O, W, W, O,]

M8 = [O, O, O, O, W,
      O, W, W, W, O,
      O, W, O, O, O,
      O, W, O, W, O,
      O, O, O, W, O,]


Pos = namedtuple('Pos', 'x y')
# Pos is Pos(Integer, Integer)
# interp. an x, y position in the maze.
#         0, 0 is upper left.
#         the SIZE of a maze is (sqrt (length m))
#         a position is only valid for a given maze if:
#            - (<= 0 x (sub1 SIZE))
#            - (<= 0 y (sub1 SIZE))
#            - there is a true in the given cell
#                         ;in a 5x5 maze:
P0 = Pos(0, 0) #upper left
P1 = Pos(4, 0) #upper right
P2 = Pos(0, 4) #lower left
P3 = Pos(4, 4) #lower right

# Functions

#(@htdf solve)
#(@signature Maze -> Path)
# produce a path through the maze if it is solvable, false otherwise
# CONSTRAINT maze has a true at least in the upper left

#(check-expect (solve M1)
M1s = [Pos(0,0),
       Pos(0,1),
       Pos(1,1),
       Pos(1,2),
       Pos(1,3),
       Pos(1,4),
       Pos(2,4),
       Pos(3,4),
       Pos(4,4),]

#(check-expect (solve M2) 
M2s = [Pos(0,0),
       Pos(1,0),
       Pos(2,0),
       Pos(3,0),
       Pos(4,0),
       Pos(4,1),
       Pos(4,2),
       Pos(4,3),
       Pos(4,4),]

#(check-expect (solve M5)
M5s = False

#(@template encapsulated genrec arb-tree accumulator)

# Termination Argument
# trival: reaches lower right, or no more moves
# reduction: add position to path, and move up,down,left,right maybe
# argument: the longest possible acyclic path in a maze is
#           finite, and the number of paths is finite, and
#           we at most try each possible path once	  

def solve(m):
    # path (listof Pos)
    # the path taken from (0,0) to p
    # todo is (listof Pos)
    # work to do
    # paths is (listof (listof Pos))
    # the path corresponding to each entry in todo
    # CONSTRAINT: todo and paths must be the same length
    
    # solve--todo is the while loop header and first line,
    # solve--p is the rest of the loop
    
    # We treat worklists the same as in Racket, (push and pop from the front)
    # which is NOT what a Python programmer would do, though it works

    # next two lines (and subsequent while header) are analogous to a trampoline
    todo = [Pos(0,0)]
    paths = [[]]
    
    while(len(todo) != 0):  # checks if todo is empty: if not, run the body
        # next two lines are analogous to
        # (define p^ (first todo))
        # (define path^ (first paths))
        # (define todo^ (rest todo))
        # (define paths^ (rest paths))
        # but using mutable accumulators
        p = todo.pop(0)
        path = paths.pop(0)
        
        if isSolved(m,p):
            return path + [p]
        elif p in path:
            # next line is analogous to (solve--todo todo^ paths^)
            continue  
        else:
            ps = nextPs(m,p)
            newPath = path + [p]
            # next 3 lines are analogous to (solve--todo (append ps todo^) ...)
            todo = ps + todo
            paths = nCopies(len(ps),newPath) + paths
            continue
    # worklist is empty
    return False




# (@htdf solved?)
# (@signature Maze Pos -> Boolean)
# # produce true if pos is at the lower right
# (check-expect (solved? M7 (make-pos 0 0)) false)
# (check-expect (solved? M7 (make-pos 9 9)) true)

#(@template Pos)
def isSolved(m,p):
    return p.x == mazeLength(m) - 1 and p.y == mazeLength(m) - 1


# (@htdf next-ps)
# (@signature Maze Pos -> (listof Pos))
# # produce next legal positions
# (check-expect (next-ps M7 (make-pos 0 0))
#               (list (make-pos 1 0)))
# (check-expect (next-ps M8 (make-pos 0 0))
#               (list (make-pos 0 1)
#                     (make-pos 1 0)))

# (@template encapsulated use-abstract-fn)

def isLegalPos(m,p1):
    return 0 <= p1.x and p1.x <= mazeLength(m)-1 and \
        0 <= p1.y and p1.y <= mazeLength(m)-1 and \
        isOpen(mazeRef(m,p1))


def nextPs(m,p):
    x = p.x
    y = p.y
    return list(filter(lambda p1: isLegalPos(m,p1),
                       [Pos(x,y+1),
                        Pos(x+1,y),
                        Pos(x-1,y),
                        Pos(x,y-1),]))
    


# (@htdf maze-length)
# (@signature Maze -> Natural)
# # produce the side length of the given maze
# (check-expect (maze-length M8) 5)
# (check-expect (maze-length M7) 10)

def mazeLength(m):
    return isqrt(len(m))


# (@htdf maze-ref)
# (@signature Maze Pos -> Boolean)
# # produce contents of maze at location p
# # CONSTRAINT: p is within bounds of maze
# (check-expect (maze-ref M7 (make-pos 0 0)) O)
# (check-expect (maze-ref M7 (make-pos 1 1)) W)

# (@template Pos)
def mazeRef(m,p):
    return m[ p.x + mazeLength(m) * p.y ]


# (@htdf n-copies)
# (@signature Natural Y -> (listof Y))
# # produce a list of n copies of y
# (check-expect (n-copies 3 "yo") (list "yo" "yo" "yo"))
# (check-expect (n-copies 2 "kanye") (list "kanye" "kanye"))

# (@template use-abstract-fn)
def nCopies(n,y):
    return [ y for i in range(n) ]

