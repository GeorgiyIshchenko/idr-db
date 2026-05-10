module Core

import Data.String
import Database.Types
import Database.Engine

{- REPL -}

public export
interface Show st => Evaluator st where
  evaluate : st -> List String -> (Either String st)
  evaluate _ _ = Left "Default evaluator called!"

public export
Read : IO (List String)
Read =
  do
    putStr "z--> "
    map words getLine

public export
Write : String -> IO ()
Write = putStrLn

partial public export
Loop : Evaluator st => st -> IO ()
Loop st =
  do
    input <- Read
    let res = evaluate st input
    case res of
      Left error => 
        do
          putStrLn ("Error: " ++ error)
          Loop st
      Right right =>
        do
          Write (show right)
          Loop right

Evaluator AppState where
  evaluate st commands = runInput st commands

main : IO()
main = Loop initialState
