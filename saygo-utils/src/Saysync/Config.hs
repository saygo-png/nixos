import Relude
import Saysync.Sync

main :: IO ()
main = saysync $ do
  project "builds/sayland" standard
  project "builds/pekka-kana-2-nix" standard
  project "builds/neovim-config" standard
  project "builds/saywallpaper" standard
  project "builds/drugTracker2" standard
  project "builds/simple-tree-sitter-haskell" standard
  project "builds/saybar" $ do
    standard
    update bindings
  project "nixos" $ do
    update flakeUpdate
    update pins
    check flakeCheck
    check buildPc

standard :: Hooks
standard = do
  update flakeUpdate
  check flakeCheck
  check buildPackages

-- | Rewrites nix-meta/pins.json.
pins :: Hook
pins = hook "pins" (cmd "update-pins" [])

buildPc :: Hook
buildPc = hook "build pc" (nix ["build", "--no-link", ".#nixosConfigurations.pc.config.system.build.toplevel"])

-- | Regenerates saybar's bindings when hs-bindgen or fcft changed.
bindings :: Hook
bindings = whenChanged bindgenAndFcft (hook "bindings" (nix ["develop", ".#bindings", "-c", "generate-bindings"]))
  where
    bindgenAndFcft = do
      bindgen <- inputRev "hs-bindgen"
      fcft <- version "fcft"
      pure (bindgen <> " " <> fcft)
