module Parser (parse, parseProgram) where

import Data.Bifunctor (first)

import Lexer
import Syntax

-- Errors

-- An error records how many tokens remained when it occurred.
-- Fewer remaining tokens means that the parser got further.
data ParseError = ParseError Int String

type Parser a = [Token] -> Either ParseError (a, [Token])

expected :: [Token] -> String -> ParseError
expected ts what = ParseError (length ts) ("expected " ++ what ++ ", found " ++ found ts)
  where
    found []      = "end of input"
    found (t : _) = "'" ++ showToken t ++ "'"

failAt :: [Token] -> String -> Either ParseError b
failAt ts what = Left (expected ts what)

-- try p; if it fails, try q on the same tokens
-- if both fail, keep the error that got further
orElse :: Parser a -> Parser a -> Parser a
orElse p q ts = case p ts of
  Right r -> Right r
  Left e1 -> case q ts of
    Right r -> Right r
    Left e2 -> Left (furthest e1 e2)
  where
    furthest e1@(ParseError n1 _) e2@(ParseError n2 _) = if n1 <= n2 then e1 else e2

-- the message, plus up to 4 tokens before the error for context
render :: [Token] -> ParseError -> String
render ts (ParseError n msg)
  | null before = msg
  | otherwise   = msg ++ " (after '" ++ unwords (map showToken before) ++ "')"
  where
    used   = length ts - n
    before = drop (used - 4) (take used ts)

showToken :: Token -> String
showToken (TInt n)       = show n
showToken (TNumIdent x)  = x
showToken (TListIdent x) = x
showToken TPlus     = "+"
showToken TMinus    = "-"
showToken TMul      = "*"
showToken TDiv      = "//"
showToken TLength   = "length"
showToken TLSqParen = "["
showToken TRSqParen = "]"
showToken TMean     = "mean"
showToken TMedian   = "median"
showToken TMode     = "mode"
showToken TLParen   = "("
showToken TRParen   = ")"
showToken TTrue     = "true"
showToken TFalse    = "false"
showToken TEq       = "="
showToken TLeq      = "<="
showToken TNot      = "!"
showToken TAnd      = "and"
showToken TOr       = "or"
showToken TComma    = ","
showToken TAppend   = "++"
showToken TSkip     = "skip"
showToken TAssign   = ":="
showToken TSeq      = ";"
showToken TIf       = "if"
showToken TThen     = "then"
showToken TElse     = "else"
showToken TWhile    = "while"
showToken TDo       = "do"
showToken TFor      = "for"
showToken TIn       = "in"
showToken TWith     = "with"
showToken TUniform  = "uniform"
showToken TChoose   = "choose"

-- Parser

consume :: Token -> [Token] -> Either ParseError [Token]
consume t (t' : ts) | t == t' = Right ts
consume t ts = failAt ts ("'" ++ showToken t ++ "'")

-- Parsing AExp

listFn :: (LExp -> AExp) -> Parser AExp
listFn con ts = do
  ts1      <- consume TLParen ts
  (l, ts2) <- parseLExp ts1
  ts3      <- consume TRParen ts2
  Right (con l, ts3)

-- tokens that can start a list expression
startsList :: Token -> Bool
startsList TLSqParen      = True
startsList (TListIdent _) = True
startsList _              = False

parseAtom :: Parser AExp
parseAtom (TInt n : ts) = Right (ANum n, ts)
parseAtom (TNumIdent x : ts) = Right (ALoc (Loc x), ts)

parseAtom (TLParen : ts) = do
  (a, ts1) <- parseAExp ts
  ts2 <- consume TRParen ts1
  Right (a, ts2)

parseAtom (TLength : ts) = listFn AListLength ts
parseAtom (TMean   : ts) = listFn AListMean ts
parseAtom (TMedian : ts) = listFn AListMedian ts
parseAtom (TMode   : ts) = listFn AListMode ts

parseAtom ts@(t : _) | startsList t = do
  (l, ts1)  <- parseLExp ts
  ts2       <- consume TLSqParen ts1
  (ix, ts3) <- parseAExp ts2
  ts4       <- consume TRSqParen ts3
  Right (AListElem l ix, ts4)

parseAtom ts = failAt ts "an arithmetic expression"

termLoop :: AExp -> Parser AExp
termLoop lhs (TMul : ts) = do
  (rhs, rest) <- parseAtom ts
  termLoop (AMult lhs rhs) rest
termLoop lhs (TDiv : ts) = do
  (rhs, rest) <- parseAtom ts
  termLoop (ADiv lhs rhs) rest
termLoop lhs ts = Right (lhs, ts)

parseTerm :: Parser AExp
parseTerm ts = do
  (lhs, rest) <- parseAtom ts
  termLoop lhs rest

sumLoop :: AExp -> Parser AExp
sumLoop lhs (TPlus : ts) = do
  (rhs, rest) <- parseTerm ts
  sumLoop (APlus lhs rhs) rest
sumLoop lhs (TMinus : ts) = do
  (rhs, rest) <- parseTerm ts
  sumLoop (ASub lhs rhs) rest
sumLoop lhs ts = Right (lhs, ts)

parseAExp :: Parser AExp
parseAExp ts = do
  (lhs, rest) <- parseTerm ts
  sumLoop lhs rest

-- Parsing BExp

parseParenB :: Parser BExp
parseParenB (TLParen : ts) = do
  (b, ts1) <- parseBExp ts
  ts2 <- consume TRParen ts1
  Right (b, ts2)
parseParenB ts = failAt ts "'('"

parseBAtom :: Parser BExp
parseBAtom (TTrue  : ts) = Right (BTrue, ts)
parseBAtom (TFalse : ts) = Right (BFalse, ts)
parseBAtom ts = case orElse parseCmp parseParenB ts of
  -- both failed at the first token: give a general message
  Left (ParseError n _) | n == length ts -> failAt ts "a boolean expression"
  r -> r

parseCmp :: Parser BExp
parseCmp ts = do
  (lhs, ts1) <- parseAExp ts
  case ts1 of
    TEq : ts2 -> do
      (rhs, ts3) <- parseAExp ts2
      Right (BEq lhs rhs, ts3)
    TLeq : ts2 -> do
      (rhs, ts3) <- parseAExp ts2
      Right (BLeq lhs rhs, ts3)
    _ -> failAt ts1 "'=' or '<='"

parseNot :: Parser BExp
parseNot (TNot : ts) = do
  (b, ts1) <- parseNot ts
  Right (BNot b, ts1)
parseNot ts = parseBAtom ts

andLoop :: BExp -> Parser BExp
andLoop lhs (TAnd : ts) = do
  (rhs, rest) <- parseNot ts
  andLoop (BAnd lhs rhs) rest
andLoop lhs ts = Right (lhs, ts)

parseAnd :: Parser BExp
parseAnd ts = do
  (lhs, rest) <- parseNot ts
  andLoop lhs rest

orLoop :: BExp -> Parser BExp
orLoop lhs (TOr : ts) = do
  (rhs, rest) <- parseAnd ts
  orLoop (BOr lhs rhs) rest
orLoop lhs ts = Right (lhs, ts)

parseBExp :: Parser BExp
parseBExp ts = do
  (lhs, rest) <- parseAnd ts
  orLoop lhs rest

-- Parsing LExp

-- parses [], L, [n,...,n]
parseLAtom :: Parser LExp
parseLAtom (TLSqParen : TRSqParen : ts) = Right (LEmpty, ts)
parseLAtom (TLSqParen : ts) = do
  (ns, ts1) <- parseNums ts
  Right (LVal ns, ts1)
parseLAtom (TListIdent x : ts) = Right (LLoc (ListLoc x), ts)
parseLAtom ts = failAt ts "a list expression"

-- parses n,n,...,n]
parseNums :: Parser [Number]
parseNums (TInt n : TComma : ts) = do
  (ns, ts1) <- parseNums ts
  Right (n:ns, ts1)
parseNums (TInt n : TRSqParen : ts) = Right ([n], ts)
parseNums (TInt _ : ts) = failAt ts "',' or ']'"
parseNums ts = failAt ts "a number"

-- parse each ++ [a]
appendLoop :: LExp -> Parser LExp
appendLoop lhs (TAppend : ts) = do
  ts1      <- consume TLSqParen ts
  (a, ts2) <- parseAExp ts1
  ts3      <- consume TRSqParen ts2
  appendLoop (LAppend lhs a) ts3
appendLoop lhs ts = Right (lhs, ts)

-- the full list expression
parseLExp :: Parser LExp
parseLExp ts = do
  (lhs, rest) <- parseLAtom ts
  appendLoop lhs rest

-- Parsing Com

parseStmt :: Parser Com
parseStmt (TSkip : ts) = Right (CSkip, ts)
parseStmt (TNumIdent x : TAssign : rest) = case rest of
  TUniform : TLParen : ts -> do
    (a1, ts1) <- parseAExp ts
    ts2       <- consume TComma ts1
    (a2, ts3) <- parseAExp ts2
    ts4       <- consume TRParen ts3
    Right (CUniform (Loc x) a1 a2, ts4)
  TChoose : TLParen : ts -> do
    (l, ts1) <- parseLExp ts
    ts2      <- consume TRParen ts1
    Right (CChoose (Loc x) l, ts2)
  ts -> do
    (a, ts1) <- parseAExp ts
    Right (CAssignNum (Loc x) a, ts1)

parseStmt (TListIdent x : TAssign : ts) = do
  (l, ts1) <- parseLExp ts
  Right (CAssignList (ListLoc x) l, ts1)

-- a variable that is not followed by :=
parseStmt (TNumIdent _ : ts)  = failAt ts "':='"
parseStmt (TListIdent _ : ts) = failAt ts "':='"

parseStmt (TIf : ts) = do
  (cond, ts1) <- parseBExp ts
  ts2         <- consume TThen ts1
  (c1, ts3)   <- parseStmt ts2
  ts4         <- consume TElse ts3
  (c2, ts5)   <- parseStmt ts4
  Right (CIf cond c1 c2, ts5)

parseStmt (TWhile : ts) = do
  (cond, ts1) <- parseBExp ts
  ts2         <- consume TDo ts1
  (c, ts3)    <- parseStmt ts2
  Right (CWhile cond c, ts3)

parseStmt (TFor : TNumIdent x : ts) = do
  ts1      <- consume TIn ts
  (l, ts2) <- parseLExp ts1
  ts3      <- consume TDo ts2
  (c, ts4) <- parseStmt ts3
  Right (CFor (Loc x) l c, ts4)

parseStmt (TFor : ts) = failAt ts "a number variable"

parseStmt (TWith : ts) = do
  (a1, ts1) <- parseAExp ts
  ts2       <- consume TIn ts1
  (a2, ts3) <- parseAExp ts2
  ts4       <- consume TDo ts3
  (c1, ts5) <- parseStmt ts4
  ts6       <- consume TElse ts5
  (c2, ts7) <- parseStmt ts6
  Right (CWith a1 a2 c1 c2, ts7)

parseStmt (TLParen : ts) = do
  (c, ts1) <- parseCom ts
  ts2      <- consume TRParen ts1
  Right (c, ts2)

parseStmt ts = failAt ts "a command"

parseCom :: Parser Com
parseCom ts = do
  (c1, rest) <- parseStmt ts
  case rest of
    TSeq : ts' -> do
      (c2, rest') <- parseCom ts'
      Right (CSeq c1 c2, rest')
    _ -> Right (c1, rest)

-- Parsing a program

parse :: [Token] -> Either String Com
parse ts = case parseCom ts of
  Right (c, [])   -> Right c
  Right (_, rest) -> Left (render ts (expected rest "';' or end of input"))
  Left e          -> Left (render ts e)

-- Lex and parse source text
parseProgram :: String -> Either String Com
parseProgram s = do
  ts <- first ("lexical error: " ++) (lexer s)
  first ("parse error: " ++) (parse ts)
