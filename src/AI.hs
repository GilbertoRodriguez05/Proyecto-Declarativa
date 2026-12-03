module AI
  ( evaluate
  , greedyMove
  , minimaxMove
  , randomMove
  ) where

import Board
import Rules

pieceValue :: Rank -> Int
pieceValue Normal = 100
pieceValue King   = 180

scoreForPlayer :: Board -> Player -> Int
scoreForPlayer b p =
  sum [ pieceValue (rank pc) | (_, pc) <- piecesOf b p ]

evaluate :: Board -> Player -> Int
evaluate b p = scoreForPlayer b p - scoreForPlayer b (opponentOf p)

greedyMove :: Board -> Player -> Maybe Move
greedyMove b p =
  case legalMoves b p of
    [] -> Nothing
    ms -> Just (bestMove ms)
  where
    bestMove (m:rest) = foldl pickBest m rest
    pickBest best m =
      if evaluate (applyMove b m) p > evaluate (applyMove b best) p
        then m
        else best