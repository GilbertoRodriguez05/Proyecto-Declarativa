module AI
  ( evaluate
  , greedyMove
  , minimaxMove
  , randomMove
  ) where

import Board
import Rules
import System.Random(randomRIO)
import Data.List (foldl', partition)

pieceValue :: Rank -> Int
pieceValue Normal = 100
pieceValue King   = 180

scoreForPlayer :: Board -> Player -> Int
scoreForPlayer b p =
  sum [ pieceValue (rank pc) | (_, pc) <- piecesOf b p ]

orderMoves :: [Move] -> [Move]
orderMoves ms =
  let (caps, nonCaps) = partition isCapture ms
  in caps ++ nonCaps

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
  | depth <= 0 || null moves = evaluate b rootPlayer
  | currentPlayer == rootPlayer = maximize orderedMoves alpha alpha
  | otherwise                   = minimize orderedMoves beta beta
  where
    moves        = legalMoves b currentPlayer
    orderedMoves = orderMoves moves
    nextPlayer   = opponentOf currentPlayer

    maximize [] _ bestSoFar = bestSoFar
    maximize (m:ms) a bestSoFar =
      let val      = alphaBeta (applyMove b m) rootPlayer nextPlayer (depth - 1) a beta
          newBest  = max bestSoFar val
          newAlpha = max a newBest
      in newBest `seq` newAlpha `seq`
           if beta <= newAlpha
             then newBest
             else maximize ms newAlpha newBest

    minimize [] _ bestSoFar = bestSoFar
    minimize (m:ms) bBound bestSoFar =
      let val     = alphaBeta (applyMove b m) rootPlayer nextPlayer (depth - 1) alpha bBound
          newBest = min bestSoFar val
          newBeta = min bBound newBest
      in newBest `seq` newBeta `seq`
           if newBeta <= alpha
             then newBest
             else minimize ms newBeta newBest

minimaxMove :: Int -> Board -> Player -> Maybe Move
minimaxMove depth b p =
  case orderMoves (legalMoves b p) of
    []     -> Nothing
    (m0:ms) ->
      let firstScore = alphaBeta (applyMove b m0) p (opponentOf p) (depth - 1) (-inf) inf
          (_, bestMove) = foldl' step (firstScore, m0) ms
      in Just bestMove
  where
    inf = 1000000
    step (bestScore, bestM) m =
      let score = alphaBeta (applyMove b m) p (opponentOf p) (depth - 1) (-inf) inf
      in score `seq` if score > bestScore then (score, m) else (bestScore, bestM)

randomMove :: Board -> Player -> IO (Maybe Move)
randomMove b p =
  case legalMoves b p of
    [] -> return Nothing
    ms -> do
      idx <- randomRIO (0, length ms - 1)
      return (Just (ms !! idx))