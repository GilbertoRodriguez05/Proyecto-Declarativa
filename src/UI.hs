module UI
  ( renderBoard
  , renderMoves
  , promptMove
  , promptChoice
  ) where

import Board
import Rules
import Text.Read (readMaybe)

renderSquare :: Coord -> Square -> String
renderSquare coord Empty
  | isDarkSquare coord                     = "#"
  | otherwise                              = "."
renderSquare _ (Occupied (Piece White Normal)) = "w"
renderSquare _ (Occupied (Piece White King))   = "W"
renderSquare _ (Occupied (Piece Black Normal)) = "b"
renderSquare _ (Occupied (Piece Black King))   = "B"

renderBoard :: Board -> String
renderBoard b =
  let header = "    0 1 2 3 4 5 6 7"
      rows   =
        [ show r ++ " | " ++ unwords [ renderSquare (r, c) sq | (c, sq) <- zip [0 .. boardSize - 1] row ]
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

promptChoice :: String -> [(String, a)] -> IO a
promptChoice title options = do
  putStrLn ""
  putStrLn title
  mapM_ (\(i, (label, _)) -> putStrLn ("  " ++ show i ++ ") " ++ label)) (zip [(1 :: Int)..] options)
  putStr "Select an option: "
  input <- getLine
  case readMaybe input of
    Just idx
      | idx >= 1 && idx <= length options -> return (snd (options !! (idx - 1)))
    _ -> do
      putStrLn "Invalid selection. Please enter a valid option number."
      promptChoice title options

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