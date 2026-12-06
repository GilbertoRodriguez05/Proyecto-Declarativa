module Main where

import AI (greedyMove, minimaxMove, randomMove)
import Board (Board, Player (..), initialBoard, opponentOf)
import Control.Monad (foldM)
import Rules (GameStatus (..), Move, applyMove, gameStatus)
import System.CPUTime (getCPUTime)
import System.IO (hFlush, stdout)
import Text.Printf (printf)

data Strategy
  = RandomStrat
  | GreedyStrat
  | MinimaxStrat Int
  deriving (Eq, Show)

data Outcome
  = WinBy Player
  | DrawLimit
  deriving (Eq, Show)

data MatchResult = MatchResult
  { mrOutcome :: Outcome
  , mrTurns   :: Int
  , mrCpuMs   :: Double
  } deriving (Show)

data Stats = Stats
  { stWhiteWins :: Int
  , stBlackWins :: Int
  , stDraws     :: Int
  , stTotalTurn :: Int
  , stTotalMs   :: Double
  , stMaxMs     :: Double
  , stCount     :: Int
  } deriving (Show)

emptyStats :: Stats
emptyStats = Stats 0 0 0 0 0.0 0.0 0

addResult :: Stats -> MatchResult -> Stats
addResult s r = Stats
  { stWhiteWins = stWhiteWins s + (if mrOutcome r == WinBy White then 1 else 0)
  , stBlackWins = stBlackWins s + (if mrOutcome r == WinBy Black then 1 else 0)
  , stDraws     = stDraws s + (if mrOutcome r == DrawLimit then 1 else 0)
  , stTotalTurn = stTotalTurn s + mrTurns r
  , stTotalMs   = stTotalMs s + mrCpuMs r
  , stMaxMs     = max (stMaxMs s) (mrCpuMs r)
  , stCount     = stCount s + 1
  }

pickMove :: Strategy -> Board -> Player -> IO (Maybe Move)
pickMove RandomStrat      b p = randomMove b p
pickMove GreedyStrat      b p = pure (greedyMove b p)
pickMove (MinimaxStrat d) b p = pure (minimaxMove d b p)

playMatch :: Int -> Strategy -> Strategy -> Board -> Player -> Int -> IO (Outcome, Int)
playMatch maxTurns whiteStrat blackStrat b turn turnsPlayed
  | turnsPlayed >= maxTurns = pure (DrawLimit, turnsPlayed)
  | otherwise =
      case gameStatus b turn of
        Won w -> pure (WinBy w, turnsPlayed)
        InProgress -> do
          let strat = if turn == White then whiteStrat else blackStrat
          mMove <- pickMove strat b turn
          case mMove of
            Nothing -> pure (WinBy (opponentOf turn), turnsPlayed)
            Just mv ->
              let nextB = applyMove b mv
              in playMatch maxTurns whiteStrat blackStrat nextB (opponentOf turn) (turnsPlayed + 1)

runSingleMatch :: Int -> Strategy -> Strategy -> IO MatchResult
runSingleMatch maxTurns whiteStrat blackStrat = do
  t0 <- getCPUTime
  (outcome, turns) <- playMatch maxTurns whiteStrat blackStrat initialBoard White 0
  t1 <- getCPUTime
  let ms = fromIntegral (t1 - t0) / (1e9 :: Double)
  pure (MatchResult outcome turns ms)

runSeries :: String -> Int -> Int -> Strategy -> Strategy -> IO ()
runSeries label numGames maxTurns whiteStrat blackStrat = do
  putStrLn $ "Corriendo: " ++ label ++ " (" ++ show numGames ++ " partidas)..."
  hFlush stdout
  finalStats <- foldM step emptyStats [1 .. numGames]
  let n = fromIntegral (stCount finalStats) :: Double
      avgTurns = if stCount finalStats == 0 then 0.0 else fromIntegral (stTotalTurn finalStats) / n
      avgMs    = if stCount finalStats == 0 then 0.0 else stTotalMs finalStats / n
  printf
    "%-28s | W: %2d | B: %2d | Emp/Lim: %2d | Turnos: %5.1f | Med: %7.1f ms | Max: %7.1f ms\n"
    label
    (stWhiteWins finalStats)
    (stBlackWins finalStats)
    (stDraws finalStats)
    avgTurns
    avgMs
    (stMaxMs finalStats)
  where
    step acc _ = do
      r <- runSingleMatch maxTurns whiteStrat blackStrat
      pure (addResult acc r)

main :: IO ()
main = do
  let games    = 10
      maxTurns = 200
  putStrLn "=== Torneo IA vs IA ==="
  runSeries "Greedy vs Random"         games maxTurns GreedyStrat RandomStrat
  runSeries "Minimax(2) vs Greedy"     games maxTurns (MinimaxStrat 2) GreedyStrat
  runSeries "Minimax(3) vs Greedy"     games maxTurns (MinimaxStrat 3) GreedyStrat
  runSeries "Greedy vs Minimax(3)"     games maxTurns GreedyStrat (MinimaxStrat 3)
  runSeries "Minimax(4) vs Minimax(2)" games maxTurns (MinimaxStrat 4) (MinimaxStrat 2)