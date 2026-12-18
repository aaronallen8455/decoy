{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
module Decoy.RecordedRequest
  ( RecordedRequest(..)
  ) where

import           Control.DeepSeq (NFData)
import           Data.Aeson
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import           GHC.Generics (Generic)

-- | A request retained by a server for a rule that has a
-- 'Decoy.Rule.RecordRequests' specified.
--
-- @since 0.1.0.0
data RecordedRequest = MkRecordedRequest
  { rrMethod :: T.Text
  , rrPath :: T.Text
    -- ^ The raw URL path, excluding the query string
  , rrPathParams :: M.Map T.Text T.Text
  , rrQuery :: M.Map T.Text (Maybe T.Text)
  , rrHeaders :: M.Map T.Text T.Text
    -- ^ Header names are lowercased. Values of repeated headers are joined
    -- with @", "@.
  , rrBody :: Value
    -- ^ The request body. Bodies are only parsed as JSON if the request's
    -- @Content-Type@ contains @json@. Otherwise they are represented as a JSON
    -- string, or @null@ if empty.
  } deriving (Show, Eq, Generic)

instance NFData RecordedRequest

instance ToJSON RecordedRequest where
  toJSON rr = object
    [ "method" .= rrMethod rr
    , "path" .= rrPath rr
    , "pathParams" .= rrPathParams rr
    , "query" .= rrQuery rr
    , "headers" .= rrHeaders rr
    , "body" .= rrBody rr
    ]

instance FromJSON RecordedRequest where
  parseJSON = withObject "recorded request" $ \o ->
    MkRecordedRequest
    <$> o .: "method"
    <*> o .: "path"
    <*> o .: "pathParams"
    <*> o .: "query"
    <*> o .: "headers"
    <*> o .: "body"
