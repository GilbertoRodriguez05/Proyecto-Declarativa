module Rules
  ( Move(..)
  , GameStatus(..)
  , gameStatus
  , forwardRowDelta
  , promotePiece
  , reachedPromotionRow
  , simpleMovesFor
  , captureMovesFor
  , legalMovesForPiece
  , isCapture
  , legalMoves
  , applyMove
  , singleCaptureMovesFor
  , extendCapture
  ) where

import Board

data Move = Move
  { fromCoord :: Coord
  , toCoord   :: Coord
  , captures  :: [Coord]
  } deriving (Eq, Show)

data GameStatus
  = InProgress
  | Won Player
  deriving (Eq, Show)

gameStatus :: Board -> Player -> GameStatus
gameStatus b currentPlayer =
  if null (legalMoves b currentPlayer)
    then Won (opponentOf currentPlayer)
    else InProgress

forwardRowDelta :: Player -> Int
forwardRowDelta White = -1
forwardRowDelta Black = 1

promotePiece :: Coord -> Piece -> Piece
promotePiece (r, _) piece@(Piece p _)
  | p == White && r == 0             = Piece White King
  | p == Black && r == boardSize - 1 = Piece Black King
  | otherwise                        = piece

reachedPromotionRow :: Player -> Coord -> Bool
reachedPromotionRow White (r, _) = r == 0
reachedPromotionRow Black (r, _) = r == boardSize - 1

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
  case rk of
    King ->
      concat
        [ kingSimpleFrom b coord coord (dr, dc)
        | dr <- [-1, 1]
        , dc <- [-1, 1]
        ]
    Normal ->
      [ Move coord target []
      | dr <- [forwardRowDelta p]
      , dc <- [-1, 1]
      , let target = (r + dr, c + dc)
      , inBounds target
      , isEmptySquare b target
      ]

captureMovesFor :: Board -> Coord -> Piece -> [Move]
captureMovesFor b coord piece =
  concatMap (extendCapture b) (singleCaptureMovesFor b coord piece)

kingSimpleFrom :: Board -> Coord -> Coord -> (Int, Int) -> [Move]
kingSimpleFrom b origin curr dir@(dr, dc)
  | not (inBounds next) || not (isEmptySquare b next) = []
  | otherwise = Move origin next [] : kingSimpleFrom b origin next dir
  where
    next = (fst curr + dr, snd curr + dc)

kingCaptureFrom :: Board -> Coord -> Player -> Coord -> (Int, Int) -> [Move]
kingCaptureFrom b origin p curr dir@(dr, dc)
  | not (inBounds next) = []
  | isEmptySquare b next = kingCaptureFrom b origin p next dir
  | hasOpponentAt b p next = landingsFrom next
  | otherwise = []
  where
    next = (fst curr + dr, snd curr + dc)
    landingsFrom afterEnemy =
      let after = (fst afterEnemy + dr, snd afterEnemy + dc)
      in if inBounds after && isEmptySquare b after
           then Move origin after [next] : landingsFrom after
           else []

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

singleCaptureMovesFor :: Board -> Coord -> Piece -> [Move]
singleCaptureMovesFor b coord@(r, c) (Piece p rk) =
  case rk of
    King ->
      concat
        [ kingCaptureFrom b coord p coord (dr, dc)
        | dr <- [-1, 1]
        , dc <- [-1, 1]
        ]
    Normal ->
      [ Move coord landing [mid]
      | dr <- [forwardRowDelta p]
      , dc <- [-1, 1]
      , let mid     = (r + dr, c + dc)
      , let landing = (r + 2 * dr, c + 2 * dc)
      , inBounds mid
      , hasOpponentAt b p mid
      , inBounds landing
      , isEmptySquare b landing
      ]

extendCapture :: Board -> Move -> [Move]
extendCapture b stepMove@(Move orig landing caps) =
  case getSquare b orig of
    Just (Occupied (Piece p Normal)) | reachedPromotionRow p landing ->
      [stepMove]
    _ ->
      let bAfter = applyMove b stepMove
          continuations =
            case getSquare bAfter landing of
              Just (Occupied pNow) ->
                concatMap (extendCapture bAfter) (singleCaptureMovesFor bAfter landing pNow)
              _ -> []
      in if null continuations
           then [stepMove]
           else [ Move orig (toCoord cont) (caps ++ captures cont)
                | cont <- continuations
                ]