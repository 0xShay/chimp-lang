{-# OPTIONS_GHC -Wall #-}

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
  | CUniform AExp AExp AExp | CChoose AExp LExp
  deriving (Eq, Show)

infixr 1 `CSeq`

-- Semantics

type State = (Loc -> Number, ListLoc -> ListVal)

initialState :: State
initialState = (\_ -> 0, \_ -> [])
s0 = initialState

updateStateNum :: State -> Loc -> Number -> State
updateStateNum (sn, sl) l n = (\l' -> if l == l' then n else sn l', sl)

updateStateList :: State -> ListLoc -> ListVal -> State
updateStateList (sn, sl) l n = (sn, \l' -> if l == l' then n else sl l')

evalAExp :: State -> AExp -> Number
evalAExp s (ANum n) = n
evalAExp (sn, sl) (ALoc loc) = sn loc
evalAExp s (APlus a b) = evalAExp s a + evalAExp s b
evalAExp s (ASub a b) = evalAExp s a - evalAExp s b
evalAExp s (AMult a b) = evalAExp s a * evalAExp s b

evalBExp :: State -> BExp -> Bool
evalBExp s (BTrue) = True
evalBExp s (BFalse) = False
evalBExp s (BEq a b) = evalAExp s a == evalAExp s b
evalBExp s (BLeq a b) = evalAExp s a <= evalAExp s b
evalBExp s (BNot a) = not (evalBExp s a)
evalBExp s (BAnd a b) = evalBExp s a && evalBExp s b
evalBExp s (BOr a b) = evalBExp s a || evalBExp s b

evalLExp :: State -> LExp -> ListVal
evalLExp s (LEmpty) = []
evalLExp (sn, sl) (LLoc loc) = sl loc
evalLExp s (LVal lst) = lst
evalLExp s (LAppend lst val) = (evalLExp s lst) ++ [evalAExp s val]

execCom :: Com -> State -> State
execCom (CSkip) s = s
execCom (CAssignNum loc val) s = updateStateNum s loc (evalAExp s val)
execCom (CAssignList loc val) s = updateStateList s loc (evalLExp s val)
execCom (CSeq c1 c2) s = execCom c2 (execCom c1 s)
execCom (CIf b c1 c2) s = if (evalBExp s b) then (execCom c1 s) else (execCom c2 s)
execCom (CWhile b c) s = if (evalBExp s b) then (execCom (CWhile b c) (execCom c s)) else s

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
