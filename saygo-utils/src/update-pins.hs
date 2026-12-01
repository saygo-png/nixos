{-# LANGUAGE ExtendedDefaultRules #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_GHC -Wno-type-defaults #-}

-- Rewrites nix-meta/pins.json from the flake's inputs, see nix-meta/pins.nix.
-- A pin missing from the cache gets no path, so its package is evaluated.

import Bin
import Data.Aeson.Micro (Value (..), decode, encode)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Options.Applicative
import Relude
import Shh
import System.FilePath ((</>))

default (ByteString)

nix :: Cmd
nix = exe $(bin "nix") ["--extra-experimental-features", "nix-command flakes fetch-closure"]

main :: IO ()
main = do
  flake <- execParser parserInfo
  pins <-
    (nix "eval" "--json" (flake <> "#pins") |> capture) <&> decode >>= \case
      Just (Object pins) -> pure pins
      _ -> die "nix eval didn't give the pins as a JSON object"
  checked <- traverse onCache pins
  writeFileText (flake </> "nix-meta/pins.json") (render "" (Object checked) <> "\n")
  for_ (Map.toList checked) $ \(name, pin) -> case pin of
    Object fields | Just Null <- Map.lookup "path" fields -> putTextLn $ name <> ": not on the cache, evaluated instead"
    _ -> putTextLn $ name <> ": pinned"

parserInfo :: ParserInfo FilePath
parserInfo =
  info (helper <*> strOption (long "flake" <> metavar "DIR" <> value "." <> showDefault <> help "The config's flake"))
    $ progDesc "Pin nix-meta/pins.nix's packages to their store paths on cache.nixos.org"

-- | The pin, with a null path if cache.nixos.org doesn't have it.
onCache :: Value -> IO Value
onCache = \case
  Object fields | Just (String path) <- Map.lookup "path" fields -> do
    found <- tryFailure $ nix "path-info" "--store" "https://cache.nixos.org" (toString path) &> devNull &!> devNull
    pure . Object $ if isRight found then fields else Map.insert "path" Null fields
  pin -> pure pin

-- | Each field on its own line, so a changed pin is a small diff.
render :: Text -> Value -> Text
render indent = \case
  Object fields | not (Map.null fields) -> "{\n" <> T.intercalate ",\n" (map field (Map.toList fields)) <> "\n" <> indent <> "}"
  value -> decodeUtf8 (encode value)
  where
    field (key, value) = indent <> "  " <> decodeUtf8 (encode (String key)) <> ": " <> render (indent <> "  ") value
