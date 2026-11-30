module Rules
  ( Move(..)
  , forwardRowDelta
  , promotePiece
  , simpleMovesFor
  , captureMovesFor
  , legalMovesForPiece
  , isCapture
  , legalMoves
  , applyMove
  ) where

import Board

data Move = Move
  { fromCoord :: Coord
  , toCoord   :: Coord
  , captures  :: [Coord]
  } deriving (Eq, Show)

forwardRowDelta :: Player -> Int
forwardRowDelta White = -1
forwardRowDelta Black = 1

promotePiece :: Coord -> Piece -> Piece
promotePiece (r, _) piece@(Piece p _)
  | p == White && r == 0             = Piece White King
  | p == Black && r == boardSize - 1 = Piece Black King
  | otherwise                        = piece

isEmptySquare :: Board -> Coord -> Bool
isEmptySquare b coord =
  case getSquare b coord of
    Just Empty -> True
    _          -> False

hasOpponentAt :: Board -> Player -> Coord -> Bool
hasOpponentAt b p coord =
  case getSquare b coord of
    Just (Occupied (Piece ownerPiece _)) -> ownerPiece == opponentOf p
    _                                    -> False

simpleMovesFor :: Board -> Coord -> Piece -> [Move]
simpleMovesFor b coord@(r, c) (Piece p rk) =
  [ Move coord target []
  | dr <- drs
  , dc <- [-1, 1]
  , let target = (r + dr, c + dc)
  , inBounds target
  , isEmptySquare b target
  ]
  where
    drs = case rk of
      King   -> [-1, 1]
      Normal -> [forwardRowDelta p]

captureMovesFor :: Board -> Coord -> Piece -> [Move]
captureMovesFor b coord@(r, c) (Piece p rk) =
  [ Move coord landing [mid]
  | dr <- drs
  , dc <- [-1, 1]
  , let mid     = (r + dr, c + dc)
  , let landing = (r + 2 * dr, c + 2 * dc)
  , inBounds mid
  , hasOpponentAt b p mid
  , inBounds landing
  , isEmptySquare b landing
  ]
  where
    drs = case rk of
      King   -> [-1, 1]
      Normal -> [forwardRowDelta p]

legalMovesForPiece :: Board -> Coord -> Piece -> [Move]
legalMovesForPiece b coord piece =
  captureMovesFor b coord piece ++ simpleMovesFor b coord piece

isCapture :: Move -> Bool
isCapture m = not (null (captures m))

legalMoves :: Board -> Player -> [Move]
legalMoves b p =
  let candidates = concatMap (\(coord, piece) -> legalMovesForPiece b coord piece) (piecesOf b p)
  in if any isCapture candidates
       then filter isCapture candidates
       else candidates

applyMove :: Board -> Move -> Board
applyMove b (Move from to caps) =
  case getSquare b from of
    Just (Occupied piece) ->
      let bClearedFrom = setSquare b from Empty
          bClearedCaps = foldl (\acc capCoord -> setSquare acc capCoord Empty) bClearedFrom caps
          promoted     = promotePiece to piece
      in setSquare bClearedCaps to (Occupied promoted)
    _ -> b