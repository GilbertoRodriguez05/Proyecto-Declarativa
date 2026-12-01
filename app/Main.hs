module Main where

import Board
import Rules
import UI

gameLoop :: Board -> Player -> IO ()
gameLoop b currentPlayer = do
  putStrLn ""
  putStr (renderBoard b)
  case gameStatus b currentPlayer of
    Won winner ->
      putStrLn $ "Game over! Winner: " ++ show winner
    InProgress -> do
      let moves = legalMoves b currentPlayer
      chosen <- promptMove currentPlayer moves
      let nextBoard = applyMove b chosen
      gameLoop nextBoard (opponentOf currentPlayer)

main :: IO ()
main = do
  putStrLn "=== Spanish Checkers (2 Players) ==="
  gameLoop initialBoard White