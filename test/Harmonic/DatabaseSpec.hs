-- |
-- Module      : Harmonic.DatabaseSpec
-- Description : What the graph connection makes of the graph's answers, and of no answer
module Harmonic.DatabaseSpec (spec) where

import Test.Hspec
import Control.Exception (IOException, try)
import Data.List (isInfixOf)

import qualified Data.Aeson as A
import qualified Data.ByteString.Lazy.Char8 as BL
import qualified Data.Map.Strict as Map

import Harmonic.Database (connectNeo4jAt, decodeRows, emptyGraphNote)

spec :: Spec
spec = do
  unreachableSpec
  decodeSpec
  emptySpec

-- The live probe's answer on whether the classical graph holds a cadence.
emptySpec :: Spec
emptySpec = describe "a graph that answers but holds no classical cadence" $ do
  let answer held = [Map.singleton "cadence" (A.Bool held)]

  it "is reported in one line that names it and the way out" $ do
    let Just said = emptyGraphNote "127.0.0.1:7474" (answer False)
    said `shouldSatisfy` isInfixOf "Neo4j at 127.0.0.1:7474 holds no classical graph"
    said `shouldSatisfy` isInfixOf "Add the composer graph"
    said `shouldSatisfy` isInfixOf "seek \"none\""
    length (lines said) `shouldBe` 1

  it "says nothing of a graph that holds one, or of an answer it cannot read" $ do
    emptyGraphNote "127.0.0.1:7474" (answer True) `shouldBe` Nothing
    emptyGraphNote "127.0.0.1:7474" [] `shouldBe` Nothing
    emptyGraphNote "127.0.0.1:7474" [Map.singleton "1" (A.Number 1)] `shouldBe` Nothing

-- What the query endpoint answers, read as rows or as one failure line.
decodeSpec :: Spec
decodeSpec = describe "decodeRows" $ do
  it "keys each row by the RETURN field names, in order" $
    decodeRows "{\"data\":{\"fields\":[\"s\",\"n\"],\"values\":[[\"( pedal -> m7 )\",3],[\"( asc 5 -> 7 )\",1]]},\"bookmarks\":[]}"
      `shouldBe` Right
        [ Map.fromList [("s", A.String "( pedal -> m7 )"), ("n", A.Number 3)]
        , Map.fromList [("s", A.String "( asc 5 -> 7 )"), ("n", A.Number 1)] ]

  it "reads an answer with no rows as no rows" $
    decodeRows "{\"data\":{\"fields\":[\"s\"],\"values\":[]}}" `shouldBe` Right []

  it "turns the server's errors into one line carrying its message" $
    decodeRows "{\"errors\":[{\"code\":\"Neo.ClientError.Security.Unauthorized\",\"message\":\"bad credentials\"}]}"
      `shouldBe` Left "Neo4j query failed: bad credentials"

  it "refuses a body that is not the query API's JSON, quoting its start" $ do
    let Left said = decodeRows (BL.pack ("<html><body>502 Bad Gateway</body></html>" ++ replicate 500 ' '))
    said `shouldSatisfy` isInfixOf "unparseable response: <html><body>502 Bad Gateway"
    length said `shouldSatisfy` (< 300)
    decodeRows "{\"nothing\":1}" `shouldSatisfy` either (isInfixOf "unexpected response shape") (const False)

unreachableSpec :: Spec
unreachableSpec = describe "a graph that cannot be reached" $ do
  -- nothing listens on port 9 of this machine
  let refused = connectNeo4jAt "http://127.0.0.1:9"
      message io = either (\e -> show (e :: IOException)) (const "connected") <$> try io

  it "is reported in one line that names it and the way out" $ do
    said <- message refused
    said `shouldSatisfy` isInfixOf "Neo4j at 127.0.0.1:9 is not reachable"
    said `shouldSatisfy` isInfixOf "docker compose up -d neo4j"
    said `shouldSatisfy` isInfixOf "seek \"none\""
    length (lines said) `shouldBe` 1

  it "is addressed the same with or without a trailing slash" $ do
    a <- message refused
    b <- message (connectNeo4jAt "http://127.0.0.1:9/")
    b `shouldBe` a
