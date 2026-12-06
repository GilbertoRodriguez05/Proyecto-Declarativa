{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

module WebTypes
  ( GameModeDTO(..)
  , StrategyDTO(..)
  , NewGameRequest(..)
  , MoveRequest(..)
  , GameStateDTO(..)
  ) where

import Board (Board, Coord, Piece (..), Player (..), Rank (..), Square (..))
import Data.Aeson (FromJSON (..), ToJSON (..), object, withObject, (.:), (.=))
import GHC.Generics (Generic)
import Rules (GameStatus (..), Move (..))

data GameModeDTO
  = TwoPlayersDTO
  | VsAIDTO
  deriving (Eq, Show, Generic)

data StrategyDTO
  = RandomDTO
  | GreedyDTO
  | MinimaxDTO
  deriving (Eq, Show, Generic)

data NewGameRequest = NewGameRequest
  { mode      :: GameModeDTO
  , humanSide :: Player
  , strategy  :: StrategyDTO
  , depth     :: Int
  } deriving (Eq, Show, Generic)

data MoveRequest = MoveRequest
  { from :: Coord
  , to   :: Coord
  } deriving (Eq, Show, Generic)

data GameStateDTO = GameStateDTO
  { board         :: Board
  , currentPlayer :: Player
  , status        :: GameStatus
  , legalMoves    :: [Move]
  , lastMove      :: Maybe Move
  } deriving (Eq, Show, Generic)

instance ToJSON Player where
  toJSON White = "White"
  toJSON Black = "Black"

instance FromJSON Player where
  parseJSON v = do
    s <- parseJSON v
    case (s :: String) of
      "White" -> return White
      "Black" -> return Black
      _       -> fail ("Invalid Player: " ++ s)

instance ToJSON Rank where
  toJSON Normal = "Normal"
  toJSON King   = "King"

instance FromJSON Rank where
  parseJSON v = do
    s <- parseJSON v
    case (s :: String) of
      "Normal" -> return Normal
      "King"   -> return King
      _        -> fail ("Invalid Rank: " ++ s)

instance ToJSON Piece where
  toJSON (Piece p r) = object ["owner" .= p, "rank" .= r]

instance FromJSON Piece where
  parseJSON = withObject "Piece" $ \o ->
    Piece <$> o .: "owner" <*> o .: "rank"

instance ToJSON Square where
  toJSON Empty        = object ["tag" .= ("Empty" :: String)]
  toJSON (Occupied p) = object ["tag" .= ("Occupied" :: String), "piece" .= p]

instance FromJSON Square where
  parseJSON = withObject "Square" $ \o -> do
    tag <- o .: "tag"
    case (tag :: String) of
      "Empty"    -> return Empty
      "Occupied" -> Occupied <$> o .: "piece"
      _          -> fail ("Invalid Square tag: " ++ tag)

instance ToJSON Move where
  toJSON (Move f t caps) = object
    [ "fromCoord" .= f
    , "toCoord"   .= t
    , "captures"  .= caps
    ]

instance FromJSON Move where
  parseJSON = withObject "Move" $ \o ->
    Move <$> o .: "fromCoord" <*> o .: "toCoord" <*> o .: "captures"

instance ToJSON GameStatus where
  toJSON InProgress = object ["tag" .= ("InProgress" :: String)]
  toJSON (Won p)    = object ["tag" .= ("Won" :: String), "winner" .= p]

instance FromJSON GameStatus where
  parseJSON = withObject "GameStatus" $ \o -> do
    tag <- o .: "tag"
    case (tag :: String) of
      "InProgress" -> return InProgress
      "Won"        -> Won <$> o .: "winner"
      _            -> fail ("Invalid GameStatus tag: " ++ tag)

instance ToJSON GameModeDTO
instance FromJSON GameModeDTO

instance ToJSON StrategyDTO
instance FromJSON StrategyDTO

instance ToJSON NewGameRequest
instance FromJSON NewGameRequest

instance ToJSON MoveRequest
instance FromJSON MoveRequest

instance ToJSON GameStateDTO
instance FromJSON GameStateDTO