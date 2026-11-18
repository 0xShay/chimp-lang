import Data.Char (isSpace, isDigit, isAlpha, isAlphaNum, isAsciiUpper)

data Token
  = TInt Integer | TNumIdent String | TPlus | TMinus | TMul | TDiv
  | TListIdent String | TLength | TLSqParen | TRSqParen | TMean | TMedian | TMode | TLParen | TRParen
  | TTrue | TFalse | TEq | TLeq | TNot | TAnd | TOr
  | TComma | TAppend
  | TSkip | TAssign | TSeq
  | TIf | TThen | TElse | TWhile | TDo | TFor | TIn | TWith
  | TUniform | TChoose
  deriving (Show, Eq)

-- Lexer

keywordMap :: String -> Maybe Token
keywordMap "length"  = Just TLength
keywordMap "mean"    = Just TMean
keywordMap "median"  = Just TMedian
keywordMap "mode"    = Just TMode
keywordMap "true"    = Just TTrue
keywordMap "false"   = Just TFalse
keywordMap "and"     = Just TAnd
keywordMap "or"      = Just TOr
keywordMap "skip"    = Just TSkip
keywordMap "if"      = Just TIf
keywordMap "then"    = Just TThen
keywordMap "else"    = Just TElse
keywordMap "while"   = Just TWhile
keywordMap "do"      = Just TDo
keywordMap "for"     = Just TFor
keywordMap "in"      = Just TIn
keywordMap "with"    = Just TWith
keywordMap "uniform" = Just TUniform
keywordMap "choose"  = Just TChoose
keywordMap _ = Nothing

lexer :: String -> Either String [Token]
lexer [] = Right []
lexer ('+':'+':cs) = (TAppend :) <$> lexer cs -- placed above '+' for maximal munch
lexer ('/':'/':cs) = (TDiv :) <$> lexer cs
lexer (':':'=':cs) = (TAssign :) <$> lexer cs
lexer ('<':'=':cs) = (TLeq :) <$> lexer cs
lexer ('+':cs)     = (TPlus :) <$> lexer cs
lexer ('-':cs)     = (TMinus :) <$> lexer cs
lexer ('*':cs)     = (TMul :) <$> lexer cs
lexer ('[':cs)     = (TLSqParen :) <$> lexer cs
lexer (']':cs)     = (TRSqParen :) <$> lexer cs
lexer ('(':cs)     = (TLParen :) <$> lexer cs
lexer (')':cs)     = (TRParen :) <$> lexer cs
lexer (',':cs)     = (TComma :) <$> lexer cs
lexer ('=':cs)     = (TEq :) <$> lexer cs
lexer ('!':cs)     = (TNot :) <$> lexer cs
lexer (';':cs)     = (TSeq :) <$> lexer cs
lexer s@(c:cs)
  | isSpace c = lexer cs
  | isDigit c = let (d, rest) = span isAlphaNum s
                in case (all isDigit d) of
                  True -> (TInt (read d) :) <$> lexer rest
                  False -> Left ("invalid number '" ++ d ++ "'")
  | isAlpha c = let (w, rest) = span isAlphaNum s
                in case keywordMap w of
                  Just token -> (token :) <$> lexer rest
                  Nothing ->
                    if isAsciiUpper c
                    then (TListIdent w :) <$> lexer rest
                    else (TNumIdent w :) <$> lexer rest
  | otherwise = Left ("unexpected " ++ show c)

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

-- data Token
--   = TInt Integer | TNumIdent String | TPlus | TMinus | TMul | TDiv
--   | TListIdent String | TLength | TLSqParen | TRSqParen | TMean | TMedian | TMode | TLParen | TRParen
--   | TTrue | TFalse | TEq | TLeq | TNot | TAnd | TOr
--   | TComma | TAppend
--   | TSkip | TAssign | TSeq
--   | TIf | TThen | TElse | TWhile | TDo | TFor | TIn | TWith
--   | TUniform | TChoose
--   deriving (Show, Eq)

-- Parser

consume :: Token -> [Token] -> Maybe [Token]
consume t (t' : ts) | t == t' = Just ts
consume _ _ = Nothing

-- Parsing AExp

listFn :: (LExp -> AExp) -> [Token] -> Maybe (AExp, [Token])
listFn con ts = do
  ts1      <- consume TLParen ts
  (l, ts2) <- parseLExp ts1
  ts3      <- consume TRParen ts2
  Just (con l, ts3)

parseAtom :: [Token] -> Maybe (AExp, [Token])
parseAtom (TInt n : ts) = Just (ANum n, ts)
parseAtom (TNumIdent x : ts) = Just (ALoc (Loc x), ts)

parseAtom (TLParen : ts) = do
  (a, ts1) <- parseAExp ts
  ts2 <- consume TRParen ts1
  Just (a, ts2)

parseAtom (TLength : ts) = listFn AListLength ts
parseAtom (TMean   : ts) = listFn AListMean ts
parseAtom (TMedian : ts) = listFn AListMedian ts
parseAtom (TMode   : ts) = listFn AListMode ts

parseAtom ts = do
  (l, ts1)  <- parseLExp ts
  ts2       <- consume TLSqParen ts1
  (ix, ts3) <- parseAExp ts2
  ts4       <- consume TRSqParen ts3
  Just (AListElem l ix, ts4)

termLoop :: AExp -> [Token] -> Maybe (AExp, [Token])
termLoop lhs (TMul : ts) = do
  (rhs, rest) <- parseAtom ts
  termLoop (AMult lhs rhs) rest
termLoop lhs (TDiv : ts) = do
  (rhs, rest) <- parseAtom ts
  termLoop (ADiv lhs rhs) rest
termLoop lhs ts = Just (lhs, ts)

parseTerm :: [Token] -> Maybe (AExp, [Token])
parseTerm ts = do
  (lhs, rest) <- parseAtom ts
  termLoop lhs rest

sumLoop :: AExp -> [Token] -> Maybe (AExp, [Token])
sumLoop lhs (TPlus : ts) = do
  (rhs, rest) <- parseTerm ts
  sumLoop (APlus lhs rhs) rest
sumLoop lhs (TMinus : ts) = do
  (rhs, rest) <- parseTerm ts
  sumLoop (ASub lhs rhs) rest
sumLoop lhs ts = Just (lhs, ts)

parseAExp :: [Token] -> Maybe (AExp, [Token])
parseAExp ts = do
  (lhs, rest) <- parseTerm ts
  sumLoop lhs rest

-- Parsing BExp

parseParenB :: [Token] -> Maybe (BExp, [Token])
parseParenB (TLParen : ts) = do
  (b, ts1) <- parseBExp ts
  ts2 <- consume TRParen ts1
  Just (b, ts2)
parseParenB _ = Nothing

parseBAtom :: [Token] -> Maybe (BExp, [Token])
parseBAtom (TTrue  : ts) = Just (BTrue, ts)
parseBAtom (TFalse : ts) = Just (BFalse, ts)
parseBAtom ts = case parseCmp ts of
  Just r -> Just r
  Nothing -> parseParenB ts

parseCmp :: [Token] -> Maybe (BExp, [Token])
parseCmp ts = do
  (lhs, ts1) <- parseAExp ts
  case ts1 of
    TEq : ts2 -> do
      (rhs, ts3) <- parseAExp ts2
      Just (BEq lhs rhs, ts3)
    TLeq : ts2 -> do
      (rhs, ts3) <- parseAExp ts2
      Just (BLeq lhs rhs, ts3)
    _ -> Nothing

parseNot :: [Token] -> Maybe (BExp, [Token])
parseNot (TNot : ts) = do
  (b, ts1) <- parseNot ts
  Just (BNot b, ts1)
parseNot ts = parseBAtom ts

andLoop :: BExp -> [Token] -> Maybe (BExp, [Token])
andLoop lhs (TAnd : ts) = do
  (rhs, rest) <- parseNot ts
  andLoop (BAnd lhs rhs) rest
andLoop lhs ts = Just (lhs, ts)

parseAnd :: [Token] -> Maybe (BExp, [Token])
parseAnd ts = do
  (lhs, rest) <- parseNot ts
  andLoop lhs rest

orLoop :: BExp -> [Token] -> Maybe (BExp, [Token])
orLoop lhs (TOr : ts) = do
  (rhs, rest) <- parseAnd ts
  orLoop (BOr lhs rhs) rest
orLoop lhs ts = Just (lhs, ts)

parseBExp :: [Token] -> Maybe (BExp, [Token])
parseBExp ts = do
  (lhs, rest) <- parseAnd ts
  orLoop lhs rest

-- Parsing LExp

-- parses [], L, [n,...,n]
parseLAtom :: [Token] -> Maybe (LExp, [Token])
parseLAtom (TLSqParen : TRSqParen : ts) = Just (LEmpty, ts)
parseLAtom (TLSqParen : ts) = do
  (ns, ts1) <- parseNums ts
  Just (LVal ns, ts1)
parseLAtom (TListIdent x : ts) = Just (LLoc (ListLoc x), ts)
parseLAtom _ = Nothing

-- parses n,n,...,n]
parseNums :: [Token] -> Maybe ([Number], [Token])
parseNums (TInt n : TComma : ts) = do
  (ns, ts1) <- parseNums ts
  Just (n:ns, ts1)
parseNums (TInt n : TRSqParen : ts) = Just ([n], ts)
parseNums _ = Nothing

-- parse each ++ [a]
appendLoop :: LExp -> [Token] -> Maybe (LExp, [Token])
appendLoop lhs (TAppend : ts) = do
  ts1      <- consume TLSqParen ts
  (a, ts2) <- parseAExp ts1
  ts3      <- consume TRSqParen ts2
  appendLoop (LAppend lhs a) ts3
appendLoop lhs ts = Just (lhs, ts)

-- the full list expression
parseLExp :: [Token] -> Maybe (LExp, [Token])
parseLExp ts = do
  (lhs, rest) <- parseLAtom ts
  appendLoop lhs rest

-- Parsing Com

parseStmt :: [Token] -> Maybe (Com, [Token])
parseStmt (TSkip : ts) = Just (CSkip, ts)
parseStmt (TNumIdent x : TAssign : rest) = case rest of
  TUniform : TLParen : ts -> do
    (a1, ts1) <- parseAExp ts
    ts2       <- consume TComma ts1
    (a2, ts3) <- parseAExp ts2
    ts4       <- consume TRParen ts3
    Just (CUniform (Loc x) a1 a2, ts4)
  TChoose : TLParen : ts -> do
    (l, ts1) <- parseLExp ts
    ts2      <- consume TRParen ts1
    Just (CChoose (Loc x) l, ts2)
  ts -> do
    (a, ts1) <- parseAExp ts
    Just (CAssignNum (Loc x) a, ts1)

parseStmt (TListIdent x : TAssign : ts) = do
  (l, ts1) <- parseLExp ts
  Just (CAssignList (ListLoc x) l, ts1)

parseStmt (TIf : ts) = do
  (cond, ts1) <- parseBExp ts
  ts2         <- consume TThen ts1
  (c1, ts3)   <- parseStmt ts2
  ts4         <- consume TElse ts3
  (c2, ts5)   <- parseStmt ts4
  Just (CIf cond c1 c2, ts5)

parseStmt (TWhile : ts) = do
  (cond, ts1) <- parseBExp ts
  ts2         <- consume TDo ts1
  (c, ts3)    <- parseStmt ts2
  Just (CWhile cond c, ts3)

parseStmt (TFor : TNumIdent x : ts) = do
  ts1      <- consume TIn ts
  (l, ts2) <- parseLExp ts1
  ts3      <- consume TDo ts2
  (c, ts4) <- parseStmt ts3
  Just (CFor (Loc x) l c, ts4)

parseStmt (TWith : ts) = do
  (a1, ts1) <- parseAExp ts
  ts2       <- consume TIn ts1
  (a2, ts3) <- parseAExp ts2
  ts4       <- consume TDo ts3
  (c1, ts5) <- parseStmt ts4
  ts6       <- consume TElse ts5
  (c2, ts7) <- parseStmt ts6
  Just (CWith a1 a2 c1 c2, ts7)

parseStmt (TLParen : ts) = do
  (c, ts1) <- parseCom ts
  ts2      <- consume TRParen ts1
  Just (c, ts2)

parseStmt _ = Nothing

parseCom :: [Token] -> Maybe (Com, [Token])
parseCom ts = do
  (c1, rest) <- parseStmt ts
  case rest of
    TSeq : ts' -> do
      (c2, rest') <- parseCom ts'
      Just (CSeq c1 c2, rest')
    _ -> Just (c1, rest)

-- Parsing a program

parse :: [Token] -> Maybe Com
parse ts = case parseCom ts of
  Just (c, []) -> Just c
  _ -> Nothing
