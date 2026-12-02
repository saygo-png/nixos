{-# LANGUAGE TemplateHaskell #-}

-- | Bakes in the tools a program runs, like writeShellApplication's
-- runtimeInputs. A program can only run tools from the packages in its
-- x-runtime-inputs in saygo-utils.cabal, whose paths default.nix gives in
-- RUNTIME_INPUTS, one "<package> <path>" line each.
module Bin (bin) where

import Data.List (groupBy, lookup)
import Data.Text qualified as T
import Language.Haskell.TH qualified as TH
import Language.Haskell.TH.Syntax qualified as TH
import Relude
import System.Directory (doesFileExist, makeAbsolute)
import System.FilePath (makeRelative, normalise, takeDirectory, (</>))

-- | @$(bin "fd") :: String@ is the path of fd when the program was built.
bin :: String -> TH.Q TH.Exp
bin name = do
  (root, file) <- TH.runIO . packageFile . TH.loc_filename =<< TH.location
  packages <- runtimeInputs root file
  paths <- storePaths
  found <- TH.runIO $ filterM doesFileExist [path </> "bin" </> name | Just path <- (`lookup` paths) <$> packages]
  case found of
    path : _ -> TH.lift path
    [] -> fail $ name <> " isn't in " <> file <> "'s x-runtime-inputs: " <> toString (T.intercalate ", " packages)

-- | The package's directory, and the file relative to it. A build gives the
-- file relative to the package already, HLS gives it absolute.
packageFile :: FilePath -> IO (FilePath, FilePath)
packageFile location = do
  absolute <- makeAbsolute location
  root <- findRoot (takeDirectory absolute)
  pure (root, normalise (makeRelative root absolute))
  where
    findRoot dir
      | takeDirectory dir == dir = fail (cabalFile <> " isn't above " <> location)
      | otherwise = ifM (doesFileExist (dir </> cabalFile)) (pure dir) (findRoot (takeDirectory dir))

-- | The x-runtime-inputs of the executable whose main-is is this file, or next to it.
runtimeInputs :: FilePath -> FilePath -> TH.Q [Text]
runtimeInputs root file = do
  TH.addDependentFile (root </> cabalFile)
  -- A stanza starts at a line that isn't indented.
  stanzas <- groupBy (\_ line -> T.null line || " " `T.isPrefixOf` line) . lines . decodeUtf8 <$> TH.runIO (readFileBS (root </> cabalFile))
  let mainIs = fmap (normalise . toString) . field "main-is"
  case find ((== Just file) . mainIs) stanzas <|> find ((== Just (takeDirectory file)) . fmap takeDirectory . mainIs) stanzas of
    Nothing -> fail $ "No executable in " <> cabalFile <> " has main-is: " <> file <> ", or one next to it"
    Just stanza -> pure $ maybe [] (map T.strip . T.splitOn ",") (field "x-runtime-inputs" stanza)
  where
    field name stanza = viaNonEmpty head [T.strip value | Just value <- T.stripPrefix (name <> ":") . T.strip <$> stanza]

cabalFile :: FilePath
cabalFile = "saygo-utils.cabal"

storePaths :: TH.Q [(Text, FilePath)]
storePaths = do
  inputs <- maybe (fail "RUNTIME_INPUTS is not set") (pure . toText) =<< TH.runIO (lookupEnv "RUNTIME_INPUTS")
  pure [(package, toString (T.drop 1 path)) | (package, path) <- T.breakOn " " <$> lines inputs]
