{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
module Decoy.CapturedRequest
  ( CapturedRequest(..)
  ) where

import           Control.DeepSeq (NFData)
import           Data.Aeson
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import           GHC.Generics (Generic)

-- | A request retained by a server for a rule that has a
-- 'Decoy.Rule.CaptureRequest' specified.
--
-- @since 0.1.0.0
data CapturedRequest = MkCapturedRequest
  { crMethod :: T.Text
  , crPath :: T.Text
    -- ^ The raw URL path, excluding the query string
  , crPathParams :: M.Map T.Text T.Text
  , crQuery :: M.Map T.Text (Maybe T.Text)
  , crHeaders :: M.Map T.Text T.Text
    -- ^ Header names are lowercased. Values of repeated headers are joined
    -- with @", "@.
  , crBody :: Value
    -- ^ The request body. Bodies are only parsed as JSON if the request's
    -- @Content-Type@ contains @json@. Otherwise they are represented as a JSON
    -- string, or @null@ if empty.
  } deriving (Show, Eq, Generic)

instance NFData CapturedRequest

instance ToJSON CapturedRequest where
  toJSON cr = object
    [ "method" .= crMethod cr
    , "path" .= crPath cr
    , "pathParams" .= crPathParams cr
    , "query" .= crQuery cr
    , "headers" .= crHeaders cr
    , "body" .= crBody cr
    ]

instance FromJSON CapturedRequest where
  parseJSON = withObject "captured request" $ \o ->
    MkCapturedRequest
    <$> o .: "method"
    <*> o .: "path"
    <*> o .: "pathParams"
    <*> o .: "query"
    <*> o .: "headers"
    <*> o .: "body"
