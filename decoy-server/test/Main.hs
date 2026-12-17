{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import qualified Data.Aeson as Aeson
import           Data.Aeson.Patch
import           Data.Aeson.Pointer
import           Data.Aeson.QQ
import           Data.Either
import           Data.Foldable (for_)
import qualified Data.Map.Strict as M
import qualified Data.ByteString.Lazy.Char8 as LBS8
import           Control.Exception (finally)
import           System.Directory (removeFile)
import           Test.Tasty
import           Test.Tasty.HUnit
import           Network.HTTP.Simple
import qualified Network.HTTP.Types.Header as H

import           Decoy

main :: IO ()
main = withDecoyServer 9000 ["test_rules.json"] NoLogging $ defaultMain . tests

tests :: DecoyCtx -> TestTree
tests dc = testGroup "Tests"
  [ testCase "Add rule via request" addRulesByRequest
  , testCase "Add rule via API" (addRulesByApi dc)
  , testCase "Add modifier via request" addModifiersByRequest
  , testCase "add modifier via API" (addModifiersByApi dc)
  , testCase "Body regex rule" bodyRegex
  , testCase "JSON body regex" jsonRegex
  , testCase "Request method" requestMethod
  , testCase "Request content type" reqCT
  , testCase "Response content type" respCT
  , testCase "Status code" respStatus
  , testCase "Path param" pathParam
  , testCase "Query string match" queryStringMatch
  , testCase "Query string arg" queryStringArg
  , testCase "Remove rule via request" removeRuleByRequest
  , testCase "Deals with slashes" slashes
  , testCase "Empty component" emptyComponent
  , testCase "Header rules" headerMatch
  , testCase "Rules file" rulesFile
  , testCase "Capture request via request" captureRequestByRequest
  , testCase "Capture request via API" (captureRequestByApi dc)
  , testCase "Clear captured requests" (clearCaptured dc)
  , testCase "Capture via modifier" (captureViaModifier dc)
  , testCase "Accept header negotiation" acceptNegotiation
  , testCase "Invalid rules are rejected" invalidRules
  , testCase "no_body without body field" noBodyField
  , testCase "IDs are not reused" idsNotReused
  , testCase "Malformed JSON body" malformedJson
  , testCase "Remove single ID" removeSingleId
  , testCase "Method is case-insensitive" methodCaseInsensitive
  , testCase "Repeated query params" repeatedQueryParams
  , testCase "Reset" resetServer
  ]

addRulesByRequest :: Assertion
addRulesByRequest = do
  let rule = mkRuleSpec "add/rules/request" (Template "This is a response")
  ruleIds <- getResponseBody <$>
    httpJSON (setRequestBodyJSON [rule] "POST http://localhost:9000/_add-rules")
  resp <- httpBS "GET http://localhost:9000/add/rules/request"
  _ <- httpNoBody (setRequestBodyJSON (ruleIds :: Aeson.Value) "POST http://localhost:9000/_remove-rules")
  getResponseBody resp @?= "This is a response"

addRulesByApi :: DecoyCtx -> Assertion
addRulesByApi dc = do
  let rule = fromRight undefined . compileRule $ mkRuleSpec "add/rules/api" $ Template "This is another response"
  [rId] <- map ruleId <$> addRules dc [rule]
  resp <- httpBS "GET http://localhost:9000/add/rules/api"
  getResponseBody resp @?= "This is another response"

  removeRules dc [rId]
  resp2 <- httpBS "GET http://localhost:9000/add/rules/api"
  getResponseStatusCode resp2 @?= 404

addModifiersByRequest :: Assertion
addModifiersByRequest = do
  let rule = mkRuleSpec "add/mods/request" (Template "{\"foo\":true}")
  [ruleId] <- getResponseBody <$> httpJSON (setRequestBodyJSON [rule] "POST http://localhost:9000/_add-rules")
  let modifiers =
        [ mkModifierSpec (ByRequest $ request rule) (Patch [Add (Pointer [OKey "bar"]) (Aeson.String "bar")])
        , mkModifierSpec (ById ruleId) (Patch [Add (Pointer [OKey "baz"]) (Aeson.String "baz")])
        ]
  modIds <- getResponseBody <$> httpJSON (setRequestBodyJSON modifiers "POST http://localhost:9000/_add-modifiers")
  resp <- httpBS "GET http://localhost:9000/add/mods/request"
  getResponseBody resp @?= "{\"bar\":\"bar\",\"baz\":\"baz\",\"foo\":true}"
  _ <- httpNoBody (setRequestBodyJSON (modIds :: Aeson.Value) "POST http://localhost:9000/_remove-modifiers")
  resp2 <- httpBS "GET http://localhost:9000/add/mods/request"
  getResponseBody resp2 @?= "{\"foo\":true}"

addModifiersByApi :: DecoyCtx -> Assertion
addModifiersByApi dc = do
  let ruleSpec = mkRuleSpec "add/mods/api" $ Template "{\"foo\":true}"
  let rule = fromRight undefined $ compileRule ruleSpec
  [ruleId] <- map ruleId <$> addRules dc [rule]
  let modifiers = fromRight undefined $ traverse compileModifier
        [ mkModifierSpec (ByRequest $ request ruleSpec) (Patch [Add (Pointer [OKey "bar"]) (Aeson.String "bar")])
        , mkModifierSpec (ById ruleId) (Patch [Add (Pointer [OKey "baz"]) (Aeson.String "baz")])
        ]
  modIds <- map modifierId <$> addModifiers dc modifiers
  resp <- httpBS "GET http://localhost:9000/add/mods/api"
  getResponseBody resp @?= "{\"bar\":\"bar\",\"baz\":\"baz\",\"foo\":true}"

  removeModifiers dc modIds
  resp2 <- httpBS "GET http://localhost:9000/add/mods/api"
  getResponseBody resp2 @?= "{\"foo\":true}"

bodyRegex :: Assertion
bodyRegex = do
  let rule = addBodyRule MkBodyRule { regex = "test.ng"
                                    , jsonPathOpts = Nothing
                                    }
           $ mkRuleSpec "body/regex" (Template "regex matched")
  _ <- httpNoBody (setRequestBodyJSON [rule] "POST http://localhost:9000/_add-rules")
  resp <- httpBS (setRequestBody "testing" "GET http://localhost:9000/body/regex")
  getResponseBody resp @?= "regex matched"

jsonRegex :: Assertion
jsonRegex = do
  let rule = addBodyRule MkBodyRule
                { regex = "^hello$"
                , jsonPathOpts = Just MkJsonPathOpts
                  { jsonPath = "$.field.field2"
                  , allMatch = True
                  }
                }
           $ mkRuleSpec "json/regex" $ Template "json regex matched"
  _ <- httpNoBody (setRequestBodyJSON [rule] "POST http://localhost:9000/_add-rules")
  resp <- httpBS (setRequestBodyJSON
                    [aesonQQ| {field:{field2:"hello"}} |]
                    "POST http://localhost:9000/json/regex")
  getResponseBody resp @?= "json regex matched"

requestMethod :: Assertion
requestMethod = do
  let rules =
        [ setReqMethod "GET" . mkRuleSpec "reqmeth" $ Template "get"
        , setReqMethod "POST" . mkRuleSpec "reqmeth" $ Template "post"
        ]
  _ <- httpNoBody (setRequestBodyJSON rules "POST http://localhost:9000/_add-rules")
  resp <- httpBS "POST http://localhost:9000/reqmeth"
  getResponseBody resp @?= "post"

reqCT :: Assertion
reqCT = do
  let rules =
        [ setReqContentType "text/plain" . mkRuleSpec "reqct" $ Template "text"
        , setReqContentType "application/json" . mkRuleSpec "reqct" $ Template "json"
        ]
  _ <- httpNoBody (setRequestBodyJSON rules "POST http://localhost:9000/_add-rules")
  resp <- httpBS (setRequestBodyJSON [aesonQQ| {field: true} |] "POST http://localhost:9000/reqct")
  getResponseBody resp @?= "json"

respCT :: Assertion
respCT = do
  let rules =
        [ setRespContentType "text/plain" . mkRuleSpec "respct" $ Template "text"
        , setRespContentType "application/json" . mkRuleSpec "respct" $ Template "\"json\""
        ]
  _ <- httpNoBody (setRequestBodyJSON rules "POST http://localhost:9000/_add-rules")
  resp <- httpJSON "GET http://localhost:9000/respct"
  getResponseBody resp @?= Aeson.String "json"
  resp2 <- httpBS (addRequestHeader H.hAccept "text/plain" "GET http://localhost:9000/respct")
  getResponseBody resp2 @?= "text"

respStatus :: Assertion
respStatus = do
  let rule = setStatusCode 500 . mkRuleSpec "statusc" $ Template "text"
  _ <- httpNoBody (setRequestBodyJSON [rule] "POST http://localhost:9000/_add-rules")
  resp <- httpBS "GET http://localhost:9000/statusc"
  getResponseStatusCode resp @?= 500

pathParam :: Assertion
pathParam = do
  let rule = mkRuleSpec "param/path/:param" $ Template "param: {{path.param}}"
  _ <- httpNoBody (setRequestBodyJSON [rule] "POST http://localhost:9000/_add-rules")
  resp <- httpBS "GET http://localhost:9000/param/path/yo"
  getResponseBody resp @?= "param: yo"

queryStringMatch :: Assertion
queryStringMatch = do
  let rules =
        [ addQueryRule (MkKeyValRule "query" (Just "one")) . mkRuleSpec "query/string" $ Template "one"
        , addQueryRule (MkKeyValRule "query" (Just "two")) . mkRuleSpec "query/string" $ Template "two"
        ]
  _ <- httpNoBody (setRequestBodyJSON rules "POST http://localhost:9000/_add-rules")
  resp <- httpBS "GET http://localhost:9000/query/string?query=two"
  getResponseBody resp @?= "two"

queryStringArg :: Assertion
queryStringArg = do
  let rule = mkRuleSpec "query/string/arg" $ Template "query: {{query.arg}}"
  _ <- httpNoBody (setRequestBodyJSON [rule] "POST http://localhost:9000/_add-rules")
  resp <- httpBS "GET http://localhost:9000/query/string/arg?arg=sup"
  getResponseBody resp @?= "query: sup"

removeRuleByRequest :: Assertion
removeRuleByRequest = do
  let rules =
        [ mkRuleSpec "delete/me" $ Template "one"
        , mkRuleSpec "delete/me2" $ Template "two"
        ]
  rIds :: [RuleId] <- getResponseBody <$>
    httpJSON (setRequestBodyJSON rules "POST http://localhost:9000/_add-rules")
  resp <- httpBS "GET http://localhost:9000/delete/me"
  getResponseBody resp @?= "one"
  _ <- httpNoBody (setRequestBodyJSON rIds "POST http://localhost:9000/_remove-rules")
  resp2 <- httpBS "GET http://localhost:9000/delete/me2"
  getResponseStatusCode resp2 @?= 404

slashes :: Assertion
slashes = do
  let rules =
        [ mkRuleSpec "trail/slash/" $ Template "one"
        , mkRuleSpec "/lead/slash" $ Template "two"
        ]
  _ <- httpNoBody (setRequestBodyJSON rules "POST http://localhost:9000/_add-rules")
  resp <- httpBS "GET http://localhost:9000/trail/slash"
  getResponseBody resp @?= "one"
  resp3 <- httpBS "GET http://localhost:9000/trail/slash/"
  getResponseBody resp3 @?= "one"
  resp4 <- httpBS "GET http://localhost:9000/lead/slash"
  getResponseBody resp4 @?= "two"
  resp5 <- httpBS "GET http://localhost:9000/lead/slash/"
  getResponseBody resp5 @?= "two"

emptyComponent :: Assertion
emptyComponent = do
  let rules =
        [ mkRuleSpec "empty//component" $ Template "one"
        , mkRuleSpec "empty/component//" $ Template "two"
        , mkRuleSpec "//empty/component" $ Template "three"
        , mkRuleSpec "/" $ Template "four"
        , mkRuleSpec "//" $ Template "five"
        ]
  _ <- httpNoBody (setRequestBodyJSON rules "POST http://localhost:9000/_add-rules")
  resp <- httpBS "GET http://localhost:9000/empty//component"
  getResponseBody resp @?= "one"
  resp2 <- httpBS "GET http://localhost:9000/empty/component/"
  getResponseStatusCode resp2 @?= 404
  resp3 <- httpBS "GET http://localhost:9000/empty/component//"
  getResponseBody resp3 @?= "two"
  resp4 <- httpBS "GET http://localhost:9000//empty/component"
  getResponseBody resp4 @?= "three"
  resp5 <- httpBS "GET http://localhost:9000/"
  getResponseBody resp5 @?= "four"
  resp6 <- httpBS "GET http://localhost:9000///"
  getResponseBody resp6 @?= "five"

headerMatch :: Assertion
headerMatch = do
  let rules =
        [ addHeaderRule (MkKeyValRule "header" (Just "one")) . mkRuleSpec "header/check" $ Template "one"
        , addHeaderRule (MkKeyValRule "header" (Just "two")) . mkRuleSpec "header/check" $ Template "two"
        , addHeaderRule (MkKeyValRule "header" Nothing) . mkRuleSpec "header/check2" $ Template "ok"
        ]
  _ <- httpNoBody (setRequestBodyJSON rules "POST http://localhost:9000/_add-rules")
  resp <- httpBS $ addRequestHeader "header" "two" "GET http://localhost:9000/header/check/"
  getResponseBody resp @?= "two"
  resp2 <- httpBS $ addRequestHeader "header" "blah" "GET http://localhost:9000/header/check2"
  getResponseBody resp2 @?= "ok"
  resp3 <- httpBS "GET http://localhost:9000/header/check2"
  getResponseStatusCode resp3 @?= 404

rulesFile :: Assertion
rulesFile = do
  resp <- httpBS "GET http://localhost:9000/path/of/righteousness"
  getResponseBody resp @?= "hey"

captureRequestByRequest :: Assertion
captureRequestByRequest = do
  let rule = setCaptureRequest (MkCaptureRequest "capture1" (Just "$.body.id"))
           . mkRuleSpec "capture/:param" $ Template "captured"
  _ <- httpNoBody (setRequestBodyJSON [rule] "POST http://localhost:9000/_add-rules")
  let bodies =
        [ [aesonQQ| {id: "a", n: 1} |]
        , [aesonQQ| {id: "b", n: 2} |]
        , [aesonQQ| {id: "a", n: 3} |]
        , [aesonQQ| {n: 4} |]
        ]
  for_ bodies $ \b ->
    httpNoBody
      . addRequestHeader "X-Test" "one"
      . addRequestHeader "x-test" "two"
      $ setRequestBodyJSON b "POST http://localhost:9000/capture/foo?q=1&flag"
  allResp <- httpJSON "GET http://localhost:9000/_captured-requests/capture1"
  let captured = getResponseBody allResp
  map crBody captured @?= bodies
  case captured of
    cr : _ -> do
      crMethod cr @?= "POST"
      crPath cr @?= "/capture/foo"
      crPathParams cr @?= M.fromList [("param", "foo")]
      crQuery cr @?= M.fromList [("q", Just "1"), ("flag", Nothing)]
      M.lookup "x-test" (crHeaders cr) @?= Just "one, two"
    [] -> assertFailure "no captured requests"
  keyResp <- httpJSON "GET http://localhost:9000/_captured-requests/capture1/a"
  map crBody (getResponseBody keyResp) @?= [bodies !! 0, bodies !! 2]
  missingResp <- httpJSON "GET http://localhost:9000/_captured-requests/capture1/zzz"
  getResponseBody missingResp @?= ([] :: [CapturedRequest])
  unknownResp <- httpJSON "GET http://localhost:9000/_captured-requests/unknown"
  getResponseBody unknownResp @?= ([] :: [CapturedRequest])

captureRequestByApi :: DecoyCtx -> Assertion
captureRequestByApi dc = do
  let rule = fromRight undefined . compileRule
           . setCaptureRequest (MkCaptureRequest "capture2" (Just "$.body.items[*].id"))
           . mkRuleSpec "capture/body2" $ Template "captured"
      queryRule = fromRight undefined . compileRule
           . setCaptureRequest (MkCaptureRequest "capture3" (Just "$.query.id"))
           . mkRuleSpec "capture/query" $ Template "captured"
  _ <- addRules dc [rule, queryRule]
  let body1 = [aesonQQ| {items: [{id: 1}, {id: 2}]} |]
      body2 = [aesonQQ| {items: [{id: 2}]} |]
  for_ [body1, body2] $ \b ->
    httpNoBody (setRequestBodyJSON b "POST http://localhost:9000/capture/body2")
  -- Not parsed as JSON without a JSON Content-Type
  let rawJson = "{\"items\":[{\"id\":1}]}"
  _ <- httpNoBody (setRequestBodyLBS rawJson "POST http://localhost:9000/capture/body2")
  allReqs <- getCapturedRequests dc "capture2"
  map crBody allReqs @?= [body1, body2, Aeson.String "{\"items\":[{\"id\":1}]}"]
  byKey1 <- getCapturedRequestsByKey dc "capture2" "1"
  map crBody byKey1 @?= [body1]
  byKey2 <- getCapturedRequestsByKey dc "capture2" "2"
  map crBody byKey2 @?= [body1, body2]

  for_ ["x", "y", "x"] $ \i ->
    httpNoBody . setRequestQueryString [("id", Just i)]
      $ "GET http://localhost:9000/capture/query"
  byQuery <- getCapturedRequestsByKey dc "capture3" "x"
  length byQuery @?= 2
  map crBody byQuery @?= [Aeson.Null, Aeson.Null]

clearCaptured :: DecoyCtx -> Assertion
clearCaptured dc = do
  let rules = fromRight undefined $ traverse compileRule
        [ setCaptureRequest (MkCaptureRequest "clear1" (Just "$.query.id"))
            . mkRuleSpec "clear/one" $ Template "ok"
        , setCaptureRequest (MkCaptureRequest "clear2" Nothing)
            . mkRuleSpec "clear/two" $ Template "ok"
        ]
      hitBoth = do
        _ <- httpNoBody "GET http://localhost:9000/clear/one?id=x"
        _ <- httpNoBody "GET http://localhost:9000/clear/two"
        pure ()
      counts = do
        c1 <- length <$> getCapturedRequests dc "clear1"
        k1 <- length <$> getCapturedRequestsByKey dc "clear1" "x"
        c2 <- length <$> getCapturedRequests dc "clear2"
        pure (c1, k1, c2)
  _ <- addRules dc rules
  hitBoth
  _ <- httpNoBody "POST http://localhost:9000/_clear-captured-requests/clear1"
  counts >>= (@?= (0, 0, 1))

  hitBoth
  clearCapturedRequests dc "clear2"
  counts >>= (@?= (1, 1, 0))

  hitBoth
  _ <- httpNoBody "POST http://localhost:9000/_clear-captured-requests"
  counts >>= (@?= (0, 0, 0))

  hitBoth
  clearAllCapturedRequests dc
  counts >>= (@?= (0, 0, 0))

  -- Capturing still works after clearing
  hitBoth
  counts >>= (@?= (1, 1, 1))

captureViaModifier :: DecoyCtx -> Assertion
captureViaModifier dc = do
  let ruleSpec = mkRuleSpec "modcap/:ruleParam" $ Template "{\"foo\":true}"
      rule = fromRight undefined $ compileRule ruleSpec
      modReq = (mkRequestSpec "modcap/:modParam")
        { reqCaptureRequest = Just (MkCaptureRequest "modcap" (Just "$.pathParams.modParam")) }
      modifier = fromRight undefined . compileModifier
        $ mkModifierSpec (ByRequest modReq) (Patch [Add (Pointer [OKey "bar"]) (Aeson.Bool True)])
  _ <- addRules dc [rule]
  [modId] <- map modifierId <$> addModifiers dc [modifier]
  resp <- httpBS "GET http://localhost:9000/modcap/abc"
  getResponseBody resp @?= "{\"bar\":true,\"foo\":true}"
  _ <- httpNoBody "GET http://localhost:9000/modcap/def"
  captured <- getCapturedRequests dc "modcap"
  map crPathParams captured @?= [M.fromList [("modParam", "abc")], M.fromList [("modParam", "def")]]
  byKey <- getCapturedRequestsByKey dc "modcap" "abc"
  map crPath byKey @?= ["/modcap/abc"]

  -- No longer captured once the modifier is removed
  removeModifiers dc [modId]
  _ <- httpNoBody "GET http://localhost:9000/modcap/ghi"
  length <$> getCapturedRequests dc "modcap" >>= (@?= 2)

addRulesRaw :: LBS8.ByteString -> IO (Network.HTTP.Simple.Response LBS8.ByteString)
addRulesRaw body =
  httpLBS
    . setRequestHeader H.hContentType ["application/json"]
    $ setRequestBodyLBS body "POST http://localhost:9000/_add-rules"

acceptNegotiation :: Assertion
acceptNegotiation = do
  let rule = setRespContentType "application/json" . mkRuleSpec "accept/neg" $ Template "{}"
  _ <- httpNoBody (setRequestBodyJSON [rule] "POST http://localhost:9000/_add-rules")
  let statusWithAccept accept =
        getResponseStatusCode <$> httpBS
          (setRequestHeader H.hAccept accept "GET http://localhost:9000/accept/neg")
  statusWithAccept [] >>= (@?= 200)
  statusWithAccept ["*/*"] >>= (@?= 200)
  statusWithAccept ["text/html, application/*;q=0.9"] >>= (@?= 200)
  statusWithAccept ["application/json"] >>= (@?= 200)
  statusWithAccept ["text/plain"] >>= (@?= 404)
  statusWithAccept ["text/*"] >>= (@?= 404)

invalidRules :: Assertion
invalidRules = do
  let badRegex = addBodyRule (MkBodyRule Nothing "((") . mkRuleSpec "invalid/regex" $ Template "x"
  isLeft (compileRule badRegex) @?= True
  resp <- httpBS (setRequestBodyJSON [badRegex] "POST http://localhost:9000/_add-rules")
  getResponseStatusCode resp @?= 400
  let badStatus = setStatusCode 5 . mkRuleSpec "invalid/status" $ Template "x"
  isLeft (compileRule badStatus) @?= True
  let badDelay = (mkRuleSpec "invalid/delay" $ Template "x")
  isLeft (compileRule badDelay { response = (response badDelay) { respDelayMillis = Just (-1) } }) @?= True
  isLeft (compileRule badDelay { response = (response badDelay) { respDelayMillis = Just 1e1000 } }) @?= True

noBodyField :: Assertion
noBodyField = do
  resp <- addRulesRaw "[{\"request\":{\"path\":\"no/body\"},\"response\":{\"type\":\"no_body\",\"statusCode\":204}}]"
  getResponseStatusCode resp @?= 200
  resp2 <- httpBS "GET http://localhost:9000/no/body"
  getResponseStatusCode resp2 @?= 204

idsNotReused :: Assertion
idsNotReused = do
  let rule = mkRuleSpec "ids/not/reused" $ Template "x"
  [rId] :: [RuleId] <- getResponseBody <$>
    httpJSON (setRequestBodyJSON [rule] "POST http://localhost:9000/_add-rules")
  _ <- httpNoBody (setRequestBodyJSON [rId] "POST http://localhost:9000/_remove-rules")
  [rId2] :: [RuleId] <- getResponseBody <$>
    httpJSON (setRequestBodyJSON [rule] "POST http://localhost:9000/_add-rules")
  assertBool "rule ID reused" (rId2 > rId)

malformedJson :: Assertion
malformedJson = do
  let rule = setCaptureRequest (MkCaptureRequest "malformed" Nothing)
           . mkRuleSpec "malformed/json" $ Template "ok"
  _ <- httpNoBody (setRequestBodyJSON [rule] "POST http://localhost:9000/_add-rules")
  resp <- httpBS
    . setRequestHeader H.hContentType ["application/json"]
    $ setRequestBodyLBS "{bad" "POST http://localhost:9000/malformed/json"
  getResponseBody resp @?= "ok"
  captured <- getResponseBody <$> httpJSON "GET http://localhost:9000/_captured-requests/malformed"
  map crBody captured @?= [Aeson.String "{bad"]

removeSingleId :: Assertion
removeSingleId = do
  let rule = mkRuleSpec "remove/single" $ Template "x"
  [rId] :: [RuleId] <- getResponseBody <$>
    httpJSON (setRequestBodyJSON [rule] "POST http://localhost:9000/_add-rules")
  resp <- httpBS (setRequestBodyJSON rId "POST http://localhost:9000/_remove-rules")
  getResponseStatusCode resp @?= 200
  resp2 <- httpBS "GET http://localhost:9000/remove/single"
  getResponseStatusCode resp2 @?= 404

methodCaseInsensitive :: Assertion
methodCaseInsensitive = do
  let rule = setReqMethod "post" . mkRuleSpec "method/case" $ Template "ok"
  _ <- httpNoBody (setRequestBodyJSON [rule] "POST http://localhost:9000/_add-rules")
  resp <- httpBS "POST http://localhost:9000/method/case"
  getResponseBody resp @?= "ok"

repeatedQueryParams :: Assertion
repeatedQueryParams = do
  let rule = addQueryRule (MkKeyValRule "q" (Just "2"))
           . mkRuleSpec "repeated/query" $ Template "q: {{query.q}}"
  _ <- httpNoBody (setRequestBodyJSON [rule] "POST http://localhost:9000/_add-rules")
  resp <- httpBS "GET http://localhost:9000/repeated/query?q=1&q=2"
  getResponseBody resp @?= "q: 1"
  resp2 <- httpBS "GET http://localhost:9000/repeated/query?q=1&q=3"
  getResponseStatusCode resp2 @?= 404

resetServer :: Assertion
resetServer = do
  let resetRulesFile = "reset_test_rules.json"
      templateFile = "reset_test_template.txt"
  writeFile templateFile "before"
  writeFile resetRulesFile
    "[{\"request\":{\"path\":\"from/file\"},\"response\":{\"type\":\"file\",\"body\":\"reset_test_template.txt\"}}]"
  flip finally (removeFile resetRulesFile >> removeFile templateFile) $
    withDecoyServer 9001 [resetRulesFile] NoLogging $ \dc -> do
      let rule = fromRight undefined . compileRule
               . setCaptureRequest (MkCaptureRequest "reset" Nothing)
               . mkRuleSpec "added/rule" $ Template "{}"
      [rId] <- map ruleId <$> addRules dc [rule]
      _ <- httpNoBody "GET http://localhost:9001/added/rule"
      fileResp <- httpBS "GET http://localhost:9001/from/file"
      getResponseBody fileResp @?= "before"
      writeFile templateFile "after"

      resp <- httpNoBody "GET http://localhost:9001/_reset"
      getResponseStatusCode resp @?= 200

      getCapturedRequests dc "reset" >>= (@?= [])
      addedResp <- httpBS "GET http://localhost:9001/added/rule"
      getResponseStatusCode addedResp @?= 404
      fileResp2 <- httpBS "GET http://localhost:9001/from/file"
      getResponseBody fileResp2 @?= "after"
      [rId2] <- map ruleId <$> addRules dc [rule]
      assertBool "rule ID reused after reset" (rId2 > rId)
