{-# OPTIONS_GHC -Wall #-}

-- An interactive REPL for chIMP. Each line is lexed, parsed and executed.
-- The state stays between lines.
--
-- Build: ghc -package haskeline -outputdir build -o chimp Main.hs

module Main (main) where

import Control.Exception (ArithException, ErrorCall (..), Handler (..), IOException, catches, evaluate, try)
import Control.Monad.IO.Class (liftIO)
import Data.Char (isSpace)
import Data.List (dropWhileEnd, isPrefixOf, nub, stripPrefix)
import System.Console.Haskeline
import System.Random (StdGen, mkStdGen, newStdGen)
import Text.Read (readMaybe)

import Interpreter (State, execCom, s0)
import Lexer (lexer)
import Parser (parseProgram)
import Syntax

-- The state, the random generator, and the names of all the
-- locations that a program has assigned (the state is a function,
-- so the REPL must record the names to show them)
data Session = Session
  { sessState :: State
  , sessGen   :: StdGen
  , numLocs   :: [Loc]
  , listLocs  :: [ListLoc]
  }

main :: IO ()
main = do
  g <- newStdGen
  putStrLn "chIMP REPL. Type :help for the commands, :quit to exit."
  runInputT defaultSettings (withInterrupt (loop (Session s0 g [] [])))

loop :: Session -> InputT IO ()
loop sess = do
  -- Ctrl-C at the prompt gives an empty line
  minput <- handleInterrupt (return (Just "")) (getInputLine "chimp> ")
  case fmap trim minput of
    Nothing -> return ()                         -- Ctrl-D
    Just "" -> loop sess
    Just input -> do
      -- Ctrl-C while a program runs: keep the old session
      next <- handleInterrupt (outputStrLn "interrupted" >> return (Just sess))
                              (command sess input)
      maybe (return ()) loop next

-- Do one line of input. Nothing means quit.
command :: Session -> String -> InputT IO (Maybe Session)
command sess input
  | input `elem` [":quit", ":q"] = return Nothing
  | input == ":help"  = outputStr helpText >> continue
  | input == ":state" = do
      mapM_ outputStrLn (showVars (sessState sess) (numLocs sess) (listLocs sess))
      continue
  | input == ":reset" = do
      outputStrLn "state cleared"
      return (Just sess { sessState = s0, numLocs = [], listLocs = [] })
  | Just arg <- argOf ":seed" = case readMaybe arg of
      Just n -> do
        outputStrLn ("seed set to " ++ show n)
        return (Just sess { sessGen = mkStdGen n })
      Nothing -> outputStrLn "usage: :seed <integer>" >> continue
  | Just arg <- argOf ":tokens" = do
      outputStrLn (either ("lexical error: " ++) show (lexer arg))
      continue
  | Just arg <- argOf ":ast" = do
      outputStrLn (either id show (parseProgram arg))
      continue
  | Just path <- argOf ":load" = do
      r <- liftIO (try (readFile path >>= \s -> evaluate (length s) >> return s))
      case r of
        Left e    -> outputStrLn ("cannot read " ++ path ++ ": " ++ show (e :: IOException)) >> continue
        Right src -> run src
  | ":" `isPrefixOf` input = outputStrLn ("unknown command " ++ input ++ ", type :help") >> continue
  | otherwise = run input
  where
    continue = return (Just sess)

    -- the argument of a REPL command, for example ":seed 4" gives "4"
    argOf name
      | input == name = Just ""
      | otherwise     = fmap trim (stripPrefix (name ++ " ") input)

    run src = case parseProgram src of
      Left err -> outputStrLn err >> continue
      Right c  -> do
        result <- liftIO (execute sess c)
        case result of
          Left err -> outputStrLn ("runtime error: " ++ err) >> continue
          Right (sess', out) -> do
            mapM_ outputStrLn out
            return (Just sess')

-- Run a program. On success, give the new session and the
-- variables that the program assigned.
execute :: Session -> Com -> IO (Either String (Session, [String]))
execute sess c = do
  let (st, g)  = execCom c (sessState sess, sessGen sess)
      (xs, ls) = assigned c
      sess'    = sess { sessState = st
                      , sessGen   = g
                      , numLocs   = nub (numLocs sess ++ xs)
                      , listLocs  = nub (listLocs sess ++ ls)
                      }
      out      = showVars st (nub xs) (nub ls)
      allVars  = showVars st (numLocs sess') (listLocs sess')
  -- Force all the values now. If a runtime error occurs, it occurs
  -- here, and the old session stays. If the values stay lazy,
  -- the error can occur later in a different command.
  (evaluate (length (concat allVars) + length (show g)) >> return (Right (sess', out)))
    `catches`
      [ Handler (\(ErrorCall msg) -> return (Left msg))
      , Handler (\e -> return (Left (show (e :: ArithException))))
      ]

-- The locations that a program assigns
assigned :: Com -> ([Loc], [ListLoc])
assigned c = case c of
  CSkip           -> ([], [])
  CAssignNum x _  -> ([x], [])
  CAssignList l _ -> ([], [l])
  CSeq c1 c2      -> both c1 c2
  CIf _ c1 c2     -> both c1 c2
  CWhile _ body   -> assigned body
  CUniform x _ _  -> ([x], [])
  CChoose x _     -> ([x], [])
  CFor x _ body   -> let (xs, ls) = assigned body in (x : xs, ls)
  CWith _ _ c1 c2 -> both c1 c2
  where
    both p q = let (x1, l1) = assigned p
                   (x2, l2) = assigned q
               in (x1 ++ x2, l1 ++ l2)

showVars :: State -> [Loc] -> [ListLoc] -> [String]
showVars (sn, sl) xs ls =
  [ x ++ " = " ++ show (sn (Loc x)) | Loc x <- xs ] ++
  [ l ++ " = " ++ show (sl (ListLoc l)) | ListLoc l <- ls ]

trim :: String -> String
trim = dropWhileEnd isSpace . dropWhile isSpace

helpText :: String
helpText = unlines
  [ "Type a chIMP program to run it. The variables stay between programs."
  , ""
  , "  :state          show all the variables"
  , "  :reset          clear all the variables"
  , "  :seed <n>       use a fixed random seed"
  , "  :tokens <prog>  show the tokens of a program"
  , "  :ast <prog>     show the abstract syntax of a program"
  , "  :load <file>    run a program from a file (it can have more than one line)"
  , "  :help           show this help"
  , "  :quit           exit (or press Ctrl-D)"
  , ""
  , "Press Ctrl-C to stop a program that does not end."
  ]
