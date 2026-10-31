{-# OPTIONS_GHC -Wall #-}

import Data.List (sort, group, maximumBy)
import Data.Ord (comparing)

-- Syntax

newtype Loc = Loc Integer
  deriving (Eq, Show)

newtype ListLoc = ListLoc Integer
  deriving (Eq, Show)

type Number = Integer
type ListVal = [Number]

data AExp
  = ANum Number | ALoc Loc | APlus AExp AExp | ASub AExp AExp | AMult AExp AExp | ADiv AExp AExp
  | AListLength LExp | AListElem LExp AExp | AListMean LExp | AListMedian LExp | AListMode LExp
  deriving (Eq, Show)

data BExp = BTrue | BFalse | BEq AExp AExp | BLeq AExp AExp | BNot BExp | BAnd BExp BExp | BOr BExp BExp
  deriving (Eq, Show)

data LExp = LEmpty | LLoc ListLoc | LVal ListVal | LAppend LExp AExp
  deriving (Eq, Show)

data Com
  = CSkip | CAssignNum Loc AExp | CAssignList ListLoc LExp | CSeq Com Com
  | CIf BExp Com Com | CWhile BExp Com
  | CUniform Loc AExp AExp | CChoose Loc LExp
  deriving (Eq, Show)

infixr 1 `CSeq`

-- Semantics

type State = (Loc -> Number, ListLoc -> ListVal)

s0 :: State
s0 = (\_ -> 0, \_ -> [])

updateStateNum :: State -> Loc -> Number -> State
updateStateNum (sn, sl) l n = (\l' -> if l == l' then n else sn l', sl)

updateStateList :: State -> ListLoc -> ListVal -> State
updateStateList (sn, sl) l n = (sn, \l' -> if l == l' then n else sl l')

evalAExp :: State -> AExp -> Number
evalAExp _        (ANum n)          = n
evalAExp (sn, _)  (ALoc loc)        = sn loc
evalAExp s        (APlus a b)       = evalAExp s a + evalAExp s b
evalAExp s        (ASub a b)        = evalAExp s a - evalAExp s b
evalAExp s        (AMult a b)       = evalAExp s a * evalAExp s b
evalAExp s        (ADiv a b)        = evalAExp s a `div` evalAExp s b -- (DIV)
evalAExp s        (AListLength lst) = toInteger (length (evalLExp s lst)) -- (LEN)
evalAExp s        (AListElem lst a) = (evalLExp s lst) !! fromInteger (evalAExp s a) -- (IDX)

evalAExp s        (AListMean lst)   = -- (MEAN)
  let ns = evalLExp s lst
  in sum ns `div` toInteger (length ns)

evalAExp s        (AListMedian lst) = -- (MEDIAN)
  let ns = sort (evalLExp s lst); k = length ns
  in if odd k then ns !! (k `div` 2)
    else (ns !! (k `div` 2 - 1) + ns !! (k `div` 2)) `div` 2

evalAExp s        (AListMode lst)   = -- (MODE)
  let groups = group (sort (evalLExp s lst))
  in head (maximumBy (comparing length) (reverse groups))

evalBExp :: State -> BExp -> Bool
evalBExp _ (BTrue)    = True
evalBExp _ (BFalse)   = False
evalBExp s (BEq a b)  = evalAExp s a == evalAExp s b
evalBExp s (BLeq a b) = evalAExp s a <= evalAExp s b
evalBExp s (BNot a)   = not (evalBExp s a)
evalBExp s (BAnd a b) = evalBExp s a && evalBExp s b
evalBExp s (BOr a b)  = evalBExp s a || evalBExp s b

evalLExp :: State -> LExp -> ListVal
evalLExp _        (LEmpty)          = []
evalLExp (_, sl)  (LLoc loc)        = sl loc -- (LVAR)
evalLExp _        (LVal lst)        = lst
evalLExp s        (LAppend lst val) = (evalLExp s lst) ++ [evalAExp s val] -- (APPEND)

execCom :: Com -> State -> State
execCom (CSkip)               s = s
execCom (CAssignNum loc val)  s = updateStateNum s loc (evalAExp s val)
execCom (CAssignList loc val) s = updateStateList s loc (evalLExp s val) -- (LASSIGN)
execCom (CSeq c1 c2)          s = execCom c2 (execCom c1 s)
execCom (CIf b c1 c2)         s = if (evalBExp s b) then (execCom c1 s) else (execCom c2 s)
execCom (CWhile b c)          s = if (evalBExp s b) then (execCom (CWhile b c) (execCom c s)) else s
execCom (CUniform loc a b)    s = undefined -- (UNIFORM)
execCom (CChoose loc lst)     s = undefined -- (CHOOSE)

-- Examples

exampleAExp :: AExp
exampleAExp = APlus (ANum 4) (ANum 5)

exampleBExp :: BExp
exampleBExp =
  BEq
    (AMult (ANum 3) (ANum 6))
    (ALoc (Loc 3))

exampleCom :: Com
exampleCom =
  let x = Loc 0
      y = Loc 1
      (.<=.) = BLeq
      (.:=.) = CAssignNum
   in CIf
        (ALoc x .<=. ALoc y)
        (x .:=. ALoc y)
        CSkip

-- factorial function
exampleProgram1 :: Com
exampleProgram1 =
  CAssignNum (Loc 0) (ANum 5) `CSeq`
  CAssignNum (Loc 1) (ANum 1) `CSeq`
  CWhile (BNot (BEq (ALoc (Loc 0)) (ANum 0))) (
    CAssignNum (Loc 1) (AMult (ALoc (Loc 1)) (ALoc (Loc 0))) `CSeq`
    CAssignNum (Loc 0) (ASub (ALoc (Loc 0)) (ANum 1))
  ) `CSeq`
  CAssignNum (Loc 0) (ALoc (Loc 1))

-- (fst (execCom exampleProgram2 s0)) (Loc 1) -> 120

-- factorial function but keeping track of calculations in a list
exampleProgram2 :: Com
exampleProgram2 =
  CAssignList (ListLoc 1) (LEmpty) `CSeq`
  CAssignNum (Loc 0) (ANum 5) `CSeq`
  CAssignNum (Loc 1) (ANum 1) `CSeq`
  CWhile (BNot (BEq (ALoc (Loc 0)) (ANum 0))) (
    CAssignNum (Loc 1) (AMult (ALoc (Loc 1)) (ALoc (Loc 0))) `CSeq`
    CAssignNum (Loc 0) (ASub (ALoc (Loc 0)) (ANum 1)) `CSeq`
    CAssignList (ListLoc 1) (LAppend (LLoc (ListLoc 1)) (ALoc (Loc 1)))
  ) `CSeq`
  CAssignNum (Loc 0) (ALoc (Loc 1))

-- (snd (execCom exampleProgram2 s0)) (ListLoc 1) -> [5,20,60,120,120]
