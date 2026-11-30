-- https://lean-lang.org/functional_programming_in_lean/Getting-to-Know-Lean/Evaluating-Expressions/#evaluating

#eval 42 + 19
#eval String.append "A" (String.append "B" "C")
#eval if 3 == 3 then 5 else 7

#eval (1 + 2 : Nat)
#eval (1 - 2 : Nat) -- 0

#check (1 - 2 : Int) -- prints 1 - 2 as a type, without computing the subtraction

-- #check String.append ["hello", " "] "world" -- a wrong program can't be given a type

def hello := "Hello"
def lean : String := "Lean"

#eval String.append hello (String.append " " lean)

def add1 (n : Nat) : Nat := n + 1 

#eval add1 5

def maximum (n : Nat) (k : Nat) : Nat :=
  if n < k then
    k
  else 
    n

#eval maximum 5 6

def spaceBetween (before : String) (after : String) : String :=
  String.append before (String.append " " after)

#eval spaceBetween "Hello" "World!"

-- of course, the type of maximum is Nat -> Nat -> Nat
-- it takes a Nat and returns a function that maps a Nat to a Nat;
-- using a function that returns a function to implement multiple-argument 
-- functions is called currying, after the mathematician Haskell Curry
#check (maximum) 

def joinStringsWith (a : String) (b : String) (c : String) : String :=
  String.append b (String.append a c)

#eval joinStringsWith ", " "one" "and another" -- one and another

def Str : Type := String -- just a more succint renaming
def aStr : Str := "This is a string."

#check 1.2
#check -454.342
#check 0.0

#check 0

structure Point where
  x : Float 
  y : Float

def origin : Point := { x := 0.0, y := 0.0 }

#eval origin
#eval origin.x
#eval origin.y

def addPoints (p1 : Point) (p2 : Point) : Point :=
  { x := p1.x + p2.x, y := p1.y + p2.y }

#eval addPoints { x := 1.0, y := 1.0 } { x := 5.0, y := -0.5 }

def distance (p1 : Point) (p2 : Point) : Float :=
  Float.sqrt ((p2.x - p1.x)^2 + (p2.y - p1.y)^2) 

#eval distance { x := 1, y := 2} { x := 5,  y := -1 }

structure Point3D where
  x : Float
  y : Float
  z : Float 

def origin3D : Point3D := { x := 0.0, y := 0.0, z := 0.0 }

-- #check { x := 0.0, y := 0.0 } -- type is not known! could be a Point
#check { x := 0.0, y := 0.0 : Point } -- better

def zeroXNaive (p : Point) : Point :=
  { x := 0, y := p.y }

def zeroX (p : Point) : Point :=
  -- creates a completely new structure as in the case of zeroXNaive,
  -- but at least we don't have to copy paste any argument apart from the 
  -- one that actually gets manipulated
  { p with x := 0 }

def fourAndThree : Point := { x := 4.3, y := 3.4 }

#eval fourAndThree
#eval zeroX fourAndThree 
#eval fourAndThree -- zeroX returned its own value and this is unaffected

#check Point.mk 1.5 2.8 -- default constructor is .mk

#check (Point.mk)

structure Point2 where 
  point2 :: -- Point2.mk default constructor is replaced with Point2.point2
    x : Float 
    y : Float

#check (Point2.x)
#check (Point2.y)

#check Point2.point2 0.2 0.3

inductive MyNat where 
  | zero : MyNat
  | succ (n : MyNat) : MyNat

def isZero (n : MyNat) : Bool :=
  match n with 
  | MyNat.zero => true
  | MyNat.succ k => false

def pred (n : MyNat) : MyNat :=
  match n with
  | MyNat.zero => MyNat.zero
  | MyNat.succ k => k

def even (n : Nat) : Bool :=
  match n with
  | Nat.zero => true 
  | Nat.succ k => not (even k)

def plus (n : Nat) (k : Nat) : Nat :=
  match k with
  | Nat.zero => n
  | Nat.succ k' => Nat.succ (n + k')

#eval plus 2 1

def times (n : Nat) (k : Nat) : Nat :=
  match k with
  | Nat.zero => 0
  | Nat.succ k' => plus n ( times n k' )

#eval times 3 5

-- checkpoint: https://lean-lang.org/functional_programming_in_lean/Getting-to-Know-Lean/Polymorphism/#polymorphism
