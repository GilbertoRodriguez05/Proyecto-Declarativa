module AI
  ( evaluate
  , greedyMove
  , minimaxMove
  , randomMove
  ) where

import Board
import Rules
import System.Random(randomRIO)

pieceValue :: Rank -> Int
pieceValue Normal = 100
pieceValue King   = 180

scoreForPlayer :: Board -> Player -> Int
scoreForPlayer b p =
  sum [ pieceValue (rank pc) | (_, pc) <- piecesOf b p ]

evaluate :: Board -> Player -> Int
evaluate b p =
  case gameStatus b p of
    Won winner
      | winner == p            -> 100000
      | otherwise              -> -100000
    InProgress                 -> scoreForPlayer b p - scoreForPlayer b (opponentOf p)

greedyMove :: Board -> Player -> Maybe Move
greedyMove b p =
  case legalMoves b p of
    [] -> Nothing
    (m:ms) -> Just (foldl pickBest m ms)
  where
    pickBest best m =
      if evaluate (applyMove b m) p > evaluate (applyMove b best) p
        then m
        else best

alphaBeta :: Board -> Player -> Player -> Int -> Int -> Int -> Int
alphaBeta b rootPlayer currentPlayer depth alpha beta
  | depth == 0 || null moves = evaluate b rootPlayer
  | currentPlayer == rootPlayer = maximize moves alpha
  | otherwise                   = minimize moves beta
  where
    moves = legalMoves b currentPlayer
    nextPlayer = opponentOf currentPlayer

    maximize [] bestSoFar = bestSoFar
    maximize (m:ms) bestSoFar =
      let val     = alphaBeta (applyMove b m) rootPlayer nextPlayer (depth - 1) newAlpha beta
          newBest = max bestSoFar val
          newAlpha = max alpha newBest
      in if beta <= newAlpha
           then newBest
           else maximize ms newBest

    minimize [] bestSoFar = bestSoFar
    minimize (m:ms) bestSoFar =
      let val     = alphaBeta (applyMove b m) rootPlayer nextPlayer (depth - 1) alpha newBeta
          newBest = min bestSoFar val
          newBeta = min beta newBest
      in if newBeta <= alpha
           then newBest
           else minimize ms newBest

minimaxMove :: Int -> Board -> Player -> Maybe Move
minimaxMove depth b p =
  case legalMoves b p of
    [] -> Nothing
    (m:ms) -> Just (snd (foldl step (evalMove m, m) ms))
  where
    inf = 1000000
    evalMove mv = alphaBeta (applyMove b mv) p (opponentOf p) (depth - 1) (-inf) inf
    step (bestScore, bestM) mv =
      let score = evalMove mv
      in if score > bestScore then (score, mv) else (bestScore, bestM)

randomMove :: Board -> Player -> IO (Maybe Move)
randomMove b p =
  case legalMoves b p of
    [] -> return Nothing
    ms -> do
      idx <- randomRIO (0, length ms - 1)
      return (Just (ms !! idx))