{-# OPTIONS_GHC -Wall #-}

import Data.List (group, maximumBy, sort)
import Data.Ord (comparing)
import System.Random (StdGen, mkStdGen, newStdGen, randomR)

-- Syntax

newtype Loc = Loc String
  deriving (Eq, Show)

newtype ListLoc = ListLoc String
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
  | CFor Loc LExp Com | CWith AExp AExp Com Com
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
      result = case maximumBy (comparing length) (reverse groups) of
        (m:_) -> m
        [] -> error "mode: empty list"
  in if null groups then error "mode: empty list" else result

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

execCom :: Com -> (State, StdGen) -> (State, StdGen)
execCom (CSkip)               (s, g)    = (s, g)
execCom (CAssignNum loc val)  (s, g)    = (updateStateNum s loc (evalAExp s val), g)
execCom (CAssignList loc val) (s, g)    = (updateStateList s loc (evalLExp s val) , g) -- (LASSIGN)
execCom (CSeq c1 c2)          (s, g)    = execCom c2 (execCom c1 (s, g))
execCom (CIf b c1 c2)         (s, g)    = if (evalBExp s b) then (execCom c1 (s, g)) else (execCom c2 (s, g))
execCom (CWhile b c)          (s, g)    = if (evalBExp s b) then (execCom (CWhile b c) (execCom c (s, g))) else (s, g)

execCom (CUniform loc a1 a2)  (s, g)    = -- (UNIFORM)
  let n1 = evalAExp s a1
      n2 = evalAExp s a2
      (n, g') | n1 <= n2  = randomR (n1, n2) g
              | otherwise = error "uniform: empty range"
  in (updateStateNum s loc n, g')

execCom (CChoose loc lst)     (s, g)    = -- (CHOOSE)
  let ns = evalLExp s lst
      (i, g') | null ns   = error "choose: empty list"
              | otherwise = randomR (0, length ns - 1) g
  in (updateStateNum s loc (ns !! i), g')

-- The list is evaluated once up front (FOR-EVAL), so changes the body makes to
-- the list don't affect iteration. Each element is then assigned to the loop
-- variable and the body run (FOR-STEP), until the list is exhausted (FOR-EMPTY).
-- The StdGen is threaded through every iteration.
execCom (CFor loc lst c)      (s, g)    =
  let go []     st = st -- (FOR-EMPTY)
      go (n:ns) (st, gen) = -- (FOR-STEP)
        go ns (execCom c (updateStateNum st loc n, gen)) -- recursively exec c for the rest of the list on a state where we put n in loc and exec c on it
  in go (evalLExp s lst) (s, g) -- evaluate the list expression before passing it in

execCom (CWith a1 a2 c1 c2) (s, g) =
  let n1 = evalAExp s a1 -- (WITH-L)
      n2 = evalAExp s a2 -- (WITH-R)
      (val, g')
        | n2 < 1    = error "with: second value must be >= 1"
        | n1 < 0    = error "with: first value must be >= 0"
        | n1 > n2   = error "with: n1 must be <= n2"
        | otherwise = randomR (1, n2) g
      (s', g'') = if val <= n1 then execCom c1 (s, g') else execCom c2 (s, g') -- (WITH-THEN), (WITH-ELSE)
   in (s', g'')

-- Helpers

-- reproducible: same seed, same result
runSeed :: Int -> Com -> State
runSeed seed c = fst (execCom c (s0, mkStdGen seed))

-- fresh randomness each time
runIO :: Com -> IO State
runIO c = do
  g <- newStdGen
  return (fst (execCom c (s0, g)))

-- Examples

exampleAExp :: AExp
exampleAExp = APlus (ANum 4) (ANum 5)

exampleBExp :: BExp
exampleBExp =
  BEq
    (AMult (ANum 3) (ANum 6))
    (ALoc (Loc "x"))

exampleCom :: Com
exampleCom =
  let x = Loc "x"
      y = Loc "y"
      (.<=.) = BLeq
      (.:=.) = CAssignNum
   in CIf
        (ALoc x .<=. ALoc y)
        (x .:=. ALoc y)
        CSkip


-- FACTORIAL FUNCTION
exampleProgram1 :: Com
exampleProgram1 =
  CAssignNum (Loc "n") (ANum 5) `CSeq`
  CAssignNum (Loc "acc") (ANum 1) `CSeq`
  CWhile (BNot (BEq (ALoc (Loc "n")) (ANum 0))) (
    CAssignNum (Loc "acc") (AMult (ALoc (Loc "acc")) (ALoc (Loc "n"))) `CSeq`
    CAssignNum (Loc "n") (ASub (ALoc (Loc "n")) (ANum 1))
  ) `CSeq`
  CAssignNum (Loc "n") (ALoc (Loc "acc"))


-- FACTORIAL FUNCTION but keeping track of calculations in a list
exampleProgram2 :: Com
exampleProgram2 =
  CAssignList (ListLoc "steps") (LEmpty) `CSeq`
  CAssignNum (Loc "n") (ANum 5) `CSeq`
  CAssignNum (Loc "acc") (ANum 1) `CSeq`
  CWhile (BNot (BEq (ALoc (Loc "n")) (ANum 0))) (
    CAssignNum (Loc "acc") (AMult (ALoc (Loc "acc")) (ALoc (Loc "n"))) `CSeq`
    CAssignNum (Loc "n") (ASub (ALoc (Loc "n")) (ANum 1)) `CSeq`
    CAssignList (ListLoc "steps") (LAppend (LLoc (ListLoc "steps")) (ALoc (Loc "acc")))
  ) `CSeq`
  CAssignNum (Loc "n") (ALoc (Loc "acc"))


-- RANDOM NUMBER GENERATOR
exampleProgram3 :: Com
exampleProgram3 = CUniform (Loc "r") (ANum 0) (ANum 1000)


-- SUM OF A RANDOMLY GENERATED LIST (uses list and for loop)
exampleProgram4 :: Com
exampleProgram4 =
  -- list generation
  CAssignList (ListLoc "xs") (LEmpty) `CSeq`
  CAssignNum (Loc "count") (ANum 10) `CSeq`
  CWhile (BNot (BEq (ALoc (Loc "count")) (ANum 0))) (
    CAssignNum (Loc "count") (ASub (ALoc (Loc "count")) (ANum 1)) `CSeq`
    CUniform (Loc "r") (ANum 0) (ANum 1000) `CSeq`
    CAssignList (ListLoc "xs") (LAppend (LLoc (ListLoc "xs")) (ALoc (Loc "r")))
  ) `CSeq`
  -- sum operation
  CAssignNum (Loc "sum") (ANum 0) `CSeq`
  CFor (Loc "x") (LLoc (ListLoc "xs")) (
    CAssignNum (Loc "sum") (APlus (ALoc (Loc "sum")) (ALoc (Loc "x")))
  )


-- PROBABILISTIC BRANCH (with ... in ... do ... else ...)
-- rolls "1 in 6" 10000 times and counts how many times it hits
-- "rolls" = rolls remaining, "hits" = hits
exampleProgram5 :: Com
exampleProgram5 =
  CAssignNum (Loc "rolls") (ANum 10000) `CSeq`
  CAssignNum (Loc "hits") (ANum 0) `CSeq`
  CWhile (BNot (BEq (ALoc (Loc "rolls")) (ANum 0))) (
    CAssignNum (Loc "rolls") (ASub (ALoc (Loc "rolls")) (ANum 1)) `CSeq`
    CWith (ANum 1) (ANum 6)
      (CAssignNum (Loc "hits") (APlus (ALoc (Loc "hits")) (ANum 1)))
      CSkip
  )
