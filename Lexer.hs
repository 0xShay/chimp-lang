module Lexer (Token (..), lexer) where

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
