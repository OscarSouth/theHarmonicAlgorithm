-- |
-- Module      : Harmonic.LayerSpec
-- Description : The layer rule, read from the imports of every source file
module Harmonic.LayerSpec (spec) where

import Test.Hspec
import Data.List (isPrefixOf, sort)
import System.Directory (doesDirectoryExist, listDirectory)
import System.FilePath ((</>), takeExtension)

-- Every Haskell file under a directory.
sources :: FilePath -> IO [FilePath]
sources dir = do
  names <- listDirectory dir
  fmap concat . mapM (below . (dir </>)) $ names
  where
    below path = do
      isDir <- doesDirectoryExist path
      if isDir then sources path else pure [ path | takeExtension path == ".hs" ]

-- The library modules a file imports.
importsOf :: FilePath -> IO [String]
importsOf path = do
  text <- readFile path
  pure [ m | l <- lines text, "import" `isPrefixOf` l
           , m <- take 1 (filter ("Harmonic." `isPrefixOf`) (words l)) ]

-- The imports of the files under some directories that reach into some layers.
reaching :: [FilePath] -> [String] -> IO [(FilePath, String)]
reaching dirs layers = do
  files <- concat <$> mapM (sources . ("src/Harmonic" </>)) dirs
  found <- mapM (\f -> map ((,) f) <$> importsOf f) files
  pure (sort [ (f, m) | (f, m) <- concat found, any (`isPrefixOf` m) layers ])

spec :: Spec
spec = describe "the layer rule" $ do
  let hands = ["Harmonic.Evaluation", "Harmonic.Traversal", "Harmonic.Framework"]
      voice = ["Harmonic.Interface"]

  it "the types and the constraints import nothing from above them" $
    reaching ["Rules/Types", "Rules/Constraints"] (hands ++ voice) `shouldReturn` []

  it "evaluation, traversal and the framework import nothing from the interface" $
    reaching ["Evaluation", "Traversal", "Framework"] voice `shouldReturn` []

  it "ingestion reads the evaluation and nothing above it" $
    reaching ["Rules/Import"] (["Harmonic.Traversal", "Harmonic.Framework"] ++ voice) `shouldReturn` []
