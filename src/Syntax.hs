{-# OPTIONS_GHC -Wall #-}

module Syntax
  ( Loc (..)
  , ListLoc (..)
  , Number
  , ListVal
  , AExp (..)
  , BExp (..)
  , LExp (..)
  , Com (..)
  ) where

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
