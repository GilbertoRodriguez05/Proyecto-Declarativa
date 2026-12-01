module UI
  ( renderBoard
  , renderMoves
  , promptMove
  ) where

import Board
import Rules
import Text.Read (readMaybe)

renderSquare :: Square -> String
renderSquare Empty                       = "."
renderSquare (Occupied (Piece White Normal)) = "w"
renderSquare (Occupied (Piece White King))   = "W"
renderSquare (Occupied (Piece Black Normal)) = "b"
renderSquare (Occupied (Piece Black King))   = "B"

renderBoard :: Board -> String
renderBoard b =
  let header = "    0 1 2 3 4 5 6 7"
      rows   =
        [ show r ++ " | " ++ unwords [ renderSquare sq | sq <- row ]
        | (r, row) <- zip [0 .. boardSize - 1] b
        ]
  in unlines (header : "  +----------------" : rows)

renderMove :: Int -> Move -> String
renderMove idx (Move from to caps) =
  let capInfo =
        if null caps
          then ""
          else " (captures: " ++ show caps ++ ")"
  in "  " ++ show idx ++ ") " ++ show from ++ " -> " ++ show to ++ capInfo

renderMoves :: [Move] -> String
renderMoves [] = "  (no legal moves)"
renderMoves ms =
  unlines [ renderMove i m | (i, m) <- zip [1..] ms ]

promptMove :: Player -> [Move] -> IO Move
promptMove p moves = do
  putStrLn $ "Turn for " ++ show p ++ ". Legal moves:"
  putStr (renderMoves moves)
  putStr "Select move number: "
  input <- getLine
  case readMaybe input of
    Just idx
      | idx >= 1 && idx <= length moves -> return (moves !! (idx - 1))
    _ -> do
      putStrLn "Invalid selection. Please enter a valid move number."
      promptMove p moves