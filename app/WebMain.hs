{-# LANGUAGE OverloadedStrings #-}

module Main where

import AI (greedyMove, minimaxMove, randomMove)
import Board
  ( Board
  , Coord
  , Player (..)
  , initialBoard
  , opponentOf
  )
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (object, (.=))
import Data.IORef (newIORef, readIORef, writeIORef)
import qualified Data.Text.Lazy as TL
import Network.HTTP.Types.Status (status400, status404)
import qualified Rules
import Rules (GameStatus (..), Move (..), applyMove, gameStatus)
import qualified Web.Scotty as Scotty
import WebTypes
  ( GameModeDTO (..)
  , GameStateDTO (..)
  , MoveRequest (..)
  , NewGameRequest (..)
  , StrategyDTO (..)
  )

data ServerSession = ServerSession
  { ssMode      :: GameModeDTO
  , ssHumanSide :: Player
  , ssStrategy  :: StrategyDTO
  , ssDepth     :: Int
  , ssBoard     :: Board
  , ssPlayer    :: Player
  , ssLastMove  :: Maybe Move
  }

defaultSession :: ServerSession
defaultSession = ServerSession
  { ssMode      = TwoPlayersDTO
  , ssHumanSide = White
  , ssStrategy  = GreedyDTO
  , ssDepth     = 3
  , ssBoard     = initialBoard
  , ssPlayer    = White
  , ssLastMove  = Nothing
  }

buildStateDTO :: ServerSession -> GameStateDTO
buildStateDTO ss =
  let b  = ssBoard ss
      p  = ssPlayer ss
      st = gameStatus b p
      ms = case st of
             InProgress -> Rules.legalMoves b p
             Won _      -> []
  in GameStateDTO
       { WebTypes.board         = b
       , WebTypes.currentPlayer = p
       , WebTypes.status        = st
       , WebTypes.legalMoves    = ms
       , WebTypes.lastMove      = ssLastMove ss
       }

runAIStep :: ServerSession -> IO ServerSession
runAIStep ss =
  let b  = ssBoard ss
      p  = ssPlayer ss
      d  = max 1 (min 8 (ssDepth ss))
  in case gameStatus b p of
       Won _ -> return ss
       InProgress -> do
         mMove <- case ssStrategy ss of
           RandomDTO  -> randomMove b p
           GreedyDTO  -> return (greedyMove b p)
           MinimaxDTO -> return (minimaxMove d b p)
         case mMove of
           Nothing -> return ss
           Just chosen ->
             let nextB = applyMove b chosen
                 nextP = opponentOf p
             in return ss
                  { ssBoard    = nextB
                  , ssPlayer   = nextP
                  , ssLastMove = Just chosen
                  }

advanceUntilHumanOrEnd :: ServerSession -> IO ServerSession
advanceUntilHumanOrEnd ss =
  case (ssMode ss, gameStatus (ssBoard ss) (ssPlayer ss)) of
    (VsAIDTO, InProgress) | ssPlayer ss /= ssHumanSide ss -> do
      ssAfterAI <- runAIStep ss
      if ssBoard ssAfterAI == ssBoard ss
        then return ssAfterAI
        else advanceUntilHumanOrEnd ssAfterAI
    _ -> return ss

findMatchingMove :: [Move] -> Coord -> Coord -> Maybe Move
findMatchingMove ms f t =
  case [ m | m <- ms, fromCoord m == f, toCoord m == t ] of
    (m:_) -> Just m
    []    -> Nothing

main :: IO ()
main = do
  ref <- newIORef defaultSession
  putStrLn "Servidor web de Damas Españolas escuchando en http://localhost:3000"
  Scotty.scotty 3000 $ do
    Scotty.get "/" $
      Scotty.file "web/index.html"

    Scotty.get "/styles.css" $ do
      Scotty.setHeader "Content-Type" "text/css; charset=utf-8"
      Scotty.file "web/styles.css"

    Scotty.get "/app.js" $ do
      Scotty.setHeader "Content-Type" "application/javascript; charset=utf-8"
      Scotty.file "web/app.js"

    Scotty.get "/api/state" $ do
      ss <- liftIO (readIORef ref)
      Scotty.json (buildStateDTO ss)

    Scotty.post "/api/new-game" $ do
      req <- Scotty.jsonData :: Scotty.ActionM NewGameRequest
      let baseSession = ServerSession
            { ssMode      = mode req
            , ssHumanSide = humanSide req
            , ssStrategy  = strategy req
            , ssDepth     = depth req
            , ssBoard     = initialBoard
            , ssPlayer    = White
            , ssLastMove  = Nothing
            }
      finalSession <- liftIO (advanceUntilHumanOrEnd baseSession)
      liftIO (writeIORef ref finalSession)
      Scotty.json (buildStateDTO finalSession)

    Scotty.post "/api/move" $ do
      mReq <- Scotty.jsonData :: Scotty.ActionM MoveRequest
      ss <- liftIO (readIORef ref)
      case gameStatus (ssBoard ss) (ssPlayer ss) of
        Won _ -> do
          Scotty.status status400
          Scotty.json $ object ["error" .= ("La partida ya terminó" :: TL.Text)]
        InProgress -> do
          let ms = Rules.legalMoves (ssBoard ss) (ssPlayer ss)
          case findMatchingMove ms (from mReq) (to mReq) of
            Nothing -> do
              Scotty.status status400
              Scotty.json $ object ["error" .= ("Movimiento ilegal o fuera de turno" :: TL.Text)]
            Just chosen -> do
              let afterHuman = ss
                    { ssBoard    = applyMove (ssBoard ss) chosen
                    , ssPlayer   = opponentOf (ssPlayer ss)
                    , ssLastMove = Just chosen
                    }
              finalSession <- liftIO (advanceUntilHumanOrEnd afterHuman)
              liftIO (writeIORef ref finalSession)
              Scotty.json (buildStateDTO finalSession)

    Scotty.notFound $ do
      Scotty.status status404
      Scotty.text "Ruta no encontrada"