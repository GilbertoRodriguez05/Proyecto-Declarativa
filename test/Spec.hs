module Main where

import Board
import Rules
import Test.HUnit
import Test.QuickCheck

emptyBoard :: Board
emptyBoard = replicate boardSize (replicate boardSize Empty)

placePieces :: Board -> [(Coord, Piece)] -> Board
placePieces = foldl (\b (coord, p) -> setSquare b coord (Occupied p))

-- HUnit: captura encadenada de White Normal
testChainedCapture :: Test
testChainedCapture = TestCase $ do
  let b0 = placePieces emptyBoard
        [ ((5, 2), Piece White Normal)
        , ((4, 3), Piece Black Normal)
        , ((2, 5), Piece Black Normal)
        ]
      moves = captureMovesFor b0 (5, 2) (Piece White Normal)
  assertBool "Should find chained capture to (1,6)" $
    any (\m -> toCoord m == (1, 6) && captures m == [(4, 3), (2, 5)]) moves

-- HUnit: promoción al llegar a fila 0 durante una captura
testPromotionOnCapture :: Test
testPromotionOnCapture = TestCase $ do
  let b0 = placePieces emptyBoard
        [ ((2, 1), Piece White Normal)
        , ((1, 2), Piece Black Normal)
        ]
      moves = captureMovesFor b0 (2, 1) (Piece White Normal)
  case moves of
    (m0 : _) -> do
      let b1 = applyMove b0 m0
      assertEqual "Landing row should be 0" (0, 3) (toCoord m0)
      assertEqual "Piece should promote to King" (Just (Occupied (Piece White King))) (getSquare b1 (0, 3))
    [] -> assertFailure "Expected at least one capture move to promotion row"

-- HUnit: captura obligatoria filtra movimientos simples
testMandatoryCapture :: Test
testMandatoryCapture = TestCase $ do
  let b0 = placePieces emptyBoard
        [ ((5, 0), Piece White Normal)
        , ((5, 2), Piece White Normal)
        , ((4, 3), Piece Black Normal)
        ]
      moves = legalMoves b0 White
  assertBool "All legal moves must be captures when capture is available" $
    not (null moves) && all isCapture moves

-- HUnit: sin movimientos legales gana el oponente
testGameOverWhenNoMoves :: Test
testGameOverWhenNoMoves = TestCase $ do
  let b0 = placePieces emptyBoard
        [ ((0, 1), Piece White Normal)
        ]
  assertEqual "Black should win when White has no legal moves" (Won Black) (gameStatus b0 White)

-- Generador QuickCheck: estados alcanzables desde initialBoard
newtype ReachableState = ReachableState (Board, Player)
  deriving (Show)

instance Arbitrary ReachableState where
  arbitrary = sized (go initialBoard White)
    where
      go b _ 0 = return (ReachableState (b, White))
      go b p n = do
        let ms = legalMoves b p
        if null ms
          then return (ReachableState (b, p))
          else do
            idx <- choose (0, length ms - 1)
            let chosen = ms !! idx
            go (applyMove b chosen) (opponentOf p) (n - 1)

-- Generador QuickCheck: tablero y movimiento legal válido
data LegalStep = LegalStep Board Move
  deriving (Show)

instance Arbitrary LegalStep where
  arbitrary = do
    ReachableState (b, p) <- arbitrary
    let ms = legalMoves b p
    case ms of
      [] -> arbitrary
      _  -> do
        m <- elements ms
        return (LegalStep b m)

totalPieces :: Board -> Int
totalPieces b = length (piecesOf b White) + length (piecesOf b Black)

-- Propiedad: el número de piezas nunca aumenta
prop_piecesNeverIncrease :: LegalStep -> Bool
prop_piecesNeverIncrease (LegalStep b m) =
  let beforeCount = totalPieces b
      afterCount  = totalPieces (applyMove b m)
  in if isCapture m
       then afterCount < beforeCount
       else afterCount == beforeCount

-- Propiedad: todo movimiento generado es legal y pertenece a una ficha del jugador
prop_allLegalMovesAreFromOwnPiece :: ReachableState -> Bool
prop_allLegalMovesAreFromOwnPiece (ReachableState (b, p)) =
  all validMove (legalMoves b p)
  where
    validMove m =
      case getSquare b (fromCoord m) of
        Just (Occupied piece@(Piece ownerPiece _)) ->
          ownerPiece == p && m `elem` legalMovesForPiece b (fromCoord m) piece
        _ -> False

main :: IO ()
main = do
  _ <- runTestTT $ TestList
    [ TestLabel "chainedCapture" testChainedCapture
    , TestLabel "promotionOnCapture" testPromotionOnCapture
    , TestLabel "mandatoryCapture" testMandatoryCapture
    , TestLabel "gameOverWhenNoMoves" testGameOverWhenNoMoves
    ]
  quickCheck prop_piecesNeverIncrease
  quickCheck prop_allLegalMovesAreFromOwnPiece