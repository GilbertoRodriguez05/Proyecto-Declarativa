module Main where

import AI
import Board
import Rules
import System.IO (hFlush, stdout)
import Text.Read (readMaybe)
import UI

data GameMode
  = TwoPlayers
  | VsAI
  deriving (Eq, Show)

data AIStrategy
  = StratRandom
  | StratGreedy
  | StratMinimax Int
  deriving (Eq, Show)

promptDepth :: IO Int
promptDepth = do
  putStr "Enter Minimax search depth (e.g. 2, 3, 4): "
  hFlush stdout
  input <- getLine
  case readMaybe input of
    Just d | d >= 1 && d <= 8 -> return d
    _ -> do
      putStrLn "Please enter a valid depth between 1 and 8."
      promptDepth

promptStrategy :: IO AIStrategy
promptStrategy = do
  choice <- promptChoice "Select AI strategy:"
    [ ("Random", StratRandom)
    , ("Greedy", StratGreedy)
    , ("Minimax (Alpha-Beta)", StratMinimax 3)
    ]
  case choice of
    StratMinimax _ -> do
      d <- promptDepth
      return (StratMinimax d)
    other -> return other

chooseAIMove :: AIStrategy -> Board -> Player -> IO (Maybe Move)
chooseAIMove StratRandom        b p = randomMove b p
chooseAIMove StratGreedy        b p = return (greedyMove b p)
chooseAIMove (StratMinimax d) b p = return (minimaxMove d b p)

gameLoop :: GameMode -> Player -> AIStrategy -> Board -> Player -> IO ()
gameLoop mode humanSide aiStrat b currentPlayer = do
  putStrLn ""
  putStr (renderBoard b)
  case gameStatus b currentPlayer of
    Won winner ->
      putStrLn $ "Game over! Winner: " ++ show winner
    InProgress -> do
      let moves = legalMoves b currentPlayer
      let isAITurn = (mode == VsAI) && (currentPlayer /= humanSide)
      if isAITurn
        then do
          putStrLn $ "AI (" ++ show currentPlayer ++ ", " ++ show aiStrat ++ ") is thinking..."
          hFlush stdout
          mMove <- chooseAIMove aiStrat b currentPlayer
          case mMove of
            Nothing ->
              putStrLn $ "Game over! Winner: " ++ show (opponentOf currentPlayer)
            Just chosen -> do
              putStrLn $ "AI plays: " ++ renderMoveLabel chosen
              let nextBoard = applyMove b chosen
              gameLoop mode humanSide aiStrat nextBoard (opponentOf currentPlayer)
        else do
          chosen <- promptMove currentPlayer moves
          let nextBoard = applyMove b chosen
          gameLoop mode humanSide aiStrat nextBoard (opponentOf currentPlayer)

renderMoveLabel :: Move -> String
renderMoveLabel (Move from to caps) =
  let capTxt = if null caps then "" else " captures " ++ show caps
  in show from ++ " -> " ++ show to ++ capTxt

main :: IO ()
main = do
  putStrLn "=== Spanish Checkers ==="
  mode <- promptChoice "Select game mode:"
    [ ("2 Players", TwoPlayers)
    , ("Player vs AI", VsAI)
    ]
  humanSide <- promptChoice "Choose your side:"
    [ ("White (moves first)", White)
    , ("Black (moves second)", Black)
    ]
  aiStrat <- case mode of
    TwoPlayers -> return StratGreedy
    VsAI       -> promptStrategy
  gameLoop mode humanSide aiStrat initialBoard White
