(in-package #:generix.mahjong)

;; The reviewed Turtle position and one complete sequence of legal removals.
(defparameter *first-faces*
  #(34 7 31 2 28 33 6 10 25 33 10 37 30 23 25 21
    8 17 21 1 18 22 6 7 32 12 1 7 4 30 27 30
    19 27 19 9 6 21 2 12 11 2 0 14 9 14 29 14
    10 20 13 19 16 31 4 23 3 24 5 23 32 22 8 27
    0 15 1 16 17 8 27 4 7 19 13 40 20 3 28 1
    12 6 24 28 26 15 41 36 31 13 18 29 32 16 8 3
    25 22 20 5 30 21 0 32 29 15 26 28 17 5 26 25
    16 24 26 14 17 0 29 31 11 9 35 38 11 23 39 10
    33 2 13 18 22 11 18 33 20 3 12 4 15 24 5 9))
(defparameter *first-route*
  #(143 44 117 42 11 0 127 10 130 74 123 75 118 104 66 19
    134 20 135 9 126 86 98 76 105 85 97 21 141 57 110 84
    122 87 140 65 99 58 100 29 142 109 45 43 133 124 119 88
    139 28 129 41 93 67 108 68 103 92 120 40 111 8 138 39
    94 69 137 77 95 56 125 55 27 1 70 30 91 46 131 90
    83 78 79 26 71 54 53 2 112 52 73 51 31 12 59 13
    96 14 80 25 81 22 60 24 38 3 37 18 116 17 115 47
    102 64 114 106 48 7 136 49 113 82 36 6 132 61 107 4
    128 5 62 16 89 50 101 15 121 35 34 32 72 23 63 33))

;; Name, illustration, example and result. Examples are printed, never evaluated.
(defparameter *tiles*
  #(("1 of atoms" "A blossom sits at the centre of a single atom." "(atom 'lilac)" "T")
    ("2 of atoms" "Every little flower is an atom inside the parentheses." "(count-if #'atom '(a b))" "2")
    ("3 of atoms" "Every little flower is an atom inside the parentheses." "(count-if #'atom '(a b c))" "3")
    ("4 of atoms" "Every little flower is an atom inside the parentheses." "(count-if #'atom '(a b c d))" "4")
    ("5 of atoms" "Every little flower is an atom inside the parentheses." "(count-if #'atom '(a b c d e))" "5")
    ("6 of atoms" "Every little flower is an atom inside the parentheses." "(count-if #'atom '(a b c d e f))" "6")
    ("7 of atoms" "Every little flower is an atom inside the parentheses." "(count-if #'atom '(a b c d e f g))" "7")
    ("8 of atoms" "Every little flower is an atom inside the parentheses." "(count-if #'atom '(a b c d e f g h))" "8")
    ("9 of atoms" "Every little flower is an atom inside the parentheses." "(count-if #'atom '(a b c d e f g h i))" "9")
    ("Lambda bird" "One bird, one cons cell. Look for the gold lambda on its wing." "(cons 'bird nil)" "(BIRD)")
    ("2 of lists" "Follow the links to the blue slash. It marks the end of the list." "(length '(a b))" "2")
    ("3 of lists" "Follow the links to the blue slash. It marks the end of the list." "(length '(a b c))" "3")
    ("4 of lists" "Follow the links to the blue slash. It marks the end of the list." "(length '(a b c d))" "4")
    ("5 of lists" "Follow the links to the blue slash. It marks the end of the list." "(length '(a b c d e))" "5")
    ("6 of lists" "Follow the links to the blue slash. It marks the end of the list." "(length '(a b c d e f))" "6")
    ("7 of lists" "Follow the links to the blue slash. It marks the end of the list." "(length '(a b c d e f g))" "7")
    ("8 of lists" "Follow the links to the blue slash. It marks the end of the list." "(length '(a b c d e f g h))" "8")
    ("9 of lists" "Follow the links to the blue slash. It marks the end of the list." "(length '(a b c d e f g h i))" "9")
    ("CAR" "The bird lends its head to CAR, the first item in a list." "(car '(head wing tail))" "HEAD")
    ("CDR" "CDR gets the rest of the bird." "(cdr '(head wing tail))" "(WING TAIL)")
    ("CONS" "Two cherries on one stem make a dotted pair." "(cons 'cherry 'cherry)" "(CHERRY . CHERRY)")
    ("LIST" "Four peas tucked into one pod." "(list 'pea 'pea 'pea 'pea)" "(PEA PEA PEA PEA)")
    ("IF" "Two branches bloom. Only one is chosen." "(if t 'poppy 'marigold)" "POPPY")
    ("LET" "A small red ribbon binds a name to a flower." "(let ((gift 'lilac)) gift)" "LILAC")
    ("MAP" "Each stop on this map moves one step forward." "(map 'list #'1+ '(2 3 4))" "(3 4 5)")
    ("APPLY" "The bee gathers nectar from three flowers and adds it all up." "(apply #'+ '(1 2 3))" "6")
    ("QUOTE" "QUOTE lets a name stand for itself." "(quote rose)" "ROSE")
    ("READ" "The first wind reads a symbol from the page." "(read-from-string \"lily\")" "LILY, 4")
    ("EVAL" "The second wind evaluates the form it sees." "(eval '(+ 2 3))" "5")
    ("PRINT" "The third wind puts a value on the page. PRINT also returns it." "(print 'iris)" "IRIS")
    ("LOOP" "Two koi circle back to the beginning." "(loop repeat 2 collect 'koi)" "(KOI KOI)")
    ("NIL" "The red dragon holds the empty list." "(cdr '(last-petal))" "NIL")
    ("T" "The green dragon grows into the symbol for true." "(listp '(oak elm))" "T")
    ("Lambda" "The white dragon carries an anonymous function." "((lambda (x) (* x x)) 7)" "49")
    ("Quote - plum" "The plum blossom bears a single quote." "'(plum blossom)" "(PLUM BLOSSOM)")
    ("Backquote - orchid" "The orchid carries a backquote. A comma lets an expression bloom inside it." "`(orchid ,(+ 1 2))" "(ORCHID 3)")
    ("Comma - chrysanthemum" "The comma evaluates one expression inside a backquote." "`(chrysanthemum ,(* 3 3))" "(CHRYSANTHEMUM 9)")
    ("Splice - bamboo" "Comma-at splices the leaves into the surrounding list." "`(stem ,@'(leaf leaf))" "(STEM LEAF LEAF)")
    (":spring" "The first keyword of the year." "(first '(:spring :summer))" ":SPRING")
    (":summer" "The lotus blooms in the second season." "(second '(:spring :summer))" ":SUMMER")
    (":autumn" "A fallen leaf from a pair of seasons." "(car '(:autumn :winter))" ":AUTUMN")
    (":winter" "The final season stands alone." "(car (last '(:autumn :winter)))" ":WINTER")))
