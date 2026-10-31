-- Syntax

newtype Loc = Loc Integer
  deriving (Eq, Show)

type Number = Integer

data AExp = ANum Number | ALoc Loc | APlus AExp AExp | ASub AExp AExp | AMult AExp AExp
  deriving (Eq, Show)

data BExp = BTrue | BFalse | BEq AExp AExp | BLeq AExp AExp | BNot BExp | BAnd BExp BExp | BOr BExp BExp
  deriving (Eq, Show)

data Com = CSkip | CAssign Loc AExp | CSeq Com Com | CIf BExp Com Com | CWhile BExp Com
  deriving (Eq, Show)

infixr 1 `CSeq`

-- Semantics

type State = Loc -> Number

initialState :: State
initialState _ = 0

update :: State -> Loc -> Number -> State
update s l n l' = if l == l' then n else s l'

evalAExp :: State -> AExp -> Number
evalAExp s (ANum n) = n
evalAExp s (ALoc l) = s l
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

execCom :: Com -> State -> State
execCom (CSkip) s = s
execCom (CAssign l a) s = update s l (evalAExp s a)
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
      (.:=.) = CAssign
   in CIf
        (ALoc x .<=. ALoc y)
        (x .:=. ALoc y)
        CSkip

-- factorial function
exampleProgram =
  CAssign (Loc 1) (ANum 1) `CSeq`
  CWhile (BNot (BEq (ALoc (Loc 0)) (ANum 0))) (
    CAssign (Loc 1) (AMult (ALoc (Loc 1)) (ALoc (Loc 0))) `CSeq`
    CAssign (Loc 0) (ASub (ALoc (Loc 0)) (ANum 1))
  ) `CSeq`
  CAssign (Loc 0) (ALoc (Loc 1))
