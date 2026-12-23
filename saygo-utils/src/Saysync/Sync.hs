{-# LANGUAGE ExtendedDefaultRules #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_GHC -Wno-type-defaults #-}

-- | Updates, checks, commits and pushes my projects' flakes, in the config's order.
module Saysync.Sync (
  saysync,
  Projects,
  project,
  Hooks,
  update,
  check,
  Hook,
  hook,
  whenChanged,
  flakeUpdate,
  flakeCheck,
  buildPackages,
  inputRev,
  version,
  nix,
  cmd,
) where

import Bin
import Control.Concurrent.Async (forConcurrently)
import Control.Exception (bracket_, try)
import Data.Aeson.Micro (Value (..), decodeStrict, encode)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Time.Clock.POSIX (getPOSIXTime)
import Options.Applicative (CommandFields, Mod, Parser, ParserInfo, command, execParser, help, helper, hsubparser, info, long, metavar, progDesc, strArgument, switch)
import Relude
import Shh
import System.Directory (doesFileExist, getHomeDirectory, withCurrentDirectory)
import System.Environment (setEnv)
import System.FilePath (takeFileName, (</>))
import System.IO (hIsTerminalDevice, hSetEncoding, utf8)
import System.IO.Temp (withSystemTempDirectory)

default (ByteString)

-- * Running programs

git, nixCmd :: Cmd
git = exe $(bin "git")
nixCmd = exe $(bin "nix") ["--extra-experimental-features", "nix-command flakes"]

nix :: [Text] -> IO ()
nix args = nixCmd (map toString args)

-- | Runs a program from PATH.
cmd :: Text -> [Text] -> IO ()
cmd program args = exe (toString program) (map toString args)

gitOutput :: FilePath -> [String] -> IO Text
gitOutput dir args = decodeUtf8 <$> (git "-C" dir args |> captureTrim)

-- * Config

-- | The projects, in update order.
type Projects = State [(FilePath, Steps)] ()

-- | A project's hooks.
type Hooks = State Steps ()

data Steps = Steps
  { updates :: [Hook]
  -- ^ Run in order.
  , checks :: [Hook]
  -- ^ Must all pass for the updates to be committed.
  }

-- | A project, by its directory from home.
project :: FilePath -> Hooks -> Projects
project dir hooks = modify (<> [(dir, execState hooks (Steps [] []))])

update :: Hook -> Hooks
update step = modify (\steps -> steps{updates = steps.updates <> [step]})

check :: Hook -> Hooks
check step = modify (\steps -> steps{checks = steps.checks <> [step]})

-- * Hooks

-- | A step run in a temporary worktree of the project, so without its ignored
-- files. A failing command fails it.
data Hook = Hook
  { name :: Text
  , run :: IO ()
  , watched :: Maybe (IO Text)
  -- ^ If set, the hook only runs when this changed during the hooks before it.
  }

hook :: Text -> IO () -> Hook
hook name run = Hook{name, run, watched = Nothing}

whenChanged :: IO Text -> Hook -> Hook
whenChanged value step = step{watched = Just value}

-- | --refresh, to see what was pushed a moment ago.
flakeUpdate :: Hook
flakeUpdate = hook "flake update" (nixCmd "flake" "update" "--refresh")

flakeCheck :: Hook
flakeCheck = hook "flake check" (nixCmd "flake" "check")

-- | Builds the flake's packages for this system.
buildPackages :: Hook
buildPackages = hook "build packages" $ do
  json <- nixCmd "eval" "--impure" "--json" ".#packages" "--apply" installables |> capture
  case decodeStrict (toStrict json) of
    Just (Array packages@(_ : _)) -> nixCmd "build" "--no-link" [toString package | String package <- packages]
    _ -> pass
  where
    installables :: String
    installables = "ps: map (n: \".#packages.${builtins.currentSystem}.${n}\") (builtins.attrNames (ps.${builtins.currentSystem} or {}))"

-- | The locked revision of the flake's input.
inputRev :: Text -> IO Text
inputRev name = do
  inputs <- readLock "."
  pure $ maybe "" (.rev) (find (\input -> input.name == name) inputs)

-- | A package's version in the flake's nixpkgs.
version :: Text -> IO Text
version package = decodeUtf8 <$> (nixCmd "eval" "--raw" "--inputs-from" "." (toString ("nixpkgs#" <> package <> ".version")) |> captureTrim)

-- | Runs the hooks in order, and gives the name of the first one that fails.
runHooks :: [Hook] -> IO (Maybe Text)
runHooks hooks = do
  before <- traverse watch hooks
  go (zip hooks before)
  where
    watch step = sequence step.watched
    go [] = pure Nothing
    go ((step, old) : rest) = do
      new <- watch step
      let unchanged = isJust old && new == old
      succeeded <- if unchanged then pure True else runHook step
      if succeeded then go rest else pure (Just step.name)
    runHook step = do
      say (paint blue "→ " <> step.name)
      isRight <$> try @Failure step.run

-- * Projects

data Repo = Repo {dir :: FilePath, name :: Text, inputs :: [Input], steps :: Steps}

data Input = Input
  { name :: Text
  , source :: Text
  -- ^ Where it's fetched from, to find it in other projects.
  , rev :: Text
  , modified :: Int
  -- ^ When the locked revision was made, in seconds.
  }
  deriving stock (Eq)

-- | The projects, or only those named.
discover :: Projects -> [Text] -> IO [Repo]
discover projects names = do
  home <- getHomeDirectory
  let wanted (path, _) = null names || toText (takeFileName path) `elem` names
  forM (filter wanted (execState projects [])) $ \(path, steps) -> do
    let dir = home </> path
    hasLock <- doesFileExist (dir </> "flake.lock")
    unless hasLock $ die (dir <> " has no flake.lock")
    inputs <- readLock dir
    pure Repo{dir, name = toText (takeFileName dir), inputs, steps}

-- | The flake's direct inputs that can update: not pinned to a revision in
-- flake.nix, and with revisions, unlike paths.
readLock :: FilePath -> IO [Input]
readLock dir = do
  json <- readFileBS (dir </> "flake.lock")
  lock <- maybe (die (dir </> "flake.lock isn't JSON")) pure (decodeStrict json)
  let rootInputs = case at ["nodes", "root", "inputs"] lock of
        Just (Object inputs) -> Map.toList inputs
        _ -> []
  pure (mapMaybe (toInput lock) rootInputs)
  where
    toInput lock (name, node) = do
      -- An input that follows another one is a list instead.
      String nodeName <- Just node
      locked <- at ["nodes", nodeName, "locked"] lock
      original <- at ["nodes", nodeName, "original"] lock
      String rev <- at ["rev"] locked
      Number modified <- at ["lastModified"] locked
      guard (isNothing (at ["rev"] original))
      pure Input{name, source = T.toLower (decodeUtf8 (encode original)), rev, modified = round modified}

-- | The JSON value at this path of keys.
at :: [Text] -> Value -> Maybe Value
at keys value = foldlM field value keys
  where
    field (Object object) key = Map.lookup key object
    field _ _ = Nothing

-- * Git

branch :: FilePath -> IO Text
branch dir = gitOutput dir ["branch", "--show-current"]

-- | Has uncommitted changes, or untracked files.
isDirty :: FilePath -> IO Bool
isDirty dir = not . T.null <$> gitOutput dir ["status", "--porcelain"]

-- | How many commits `to` has that `from` doesn't. Nothing if git doesn't have
-- one of them.
commitsBetween :: FilePath -> Text -> Text -> IO (Maybe Int)
commitsBetween dir from to = do
  result <- tryFailure (git "-C" dir "rev-list" "--count" (toString (from <> ".." <> to)) &!> devNull |> captureTrim)
  pure $ case result of
    Right count -> readMaybe (decodeUtf8 count)
    Left _ -> Nothing

-- | Commits to push.
unpushed :: FilePath -> IO Int
unpushed dir = fromMaybe 0 <$> commitsBetween dir "@{upstream}" "HEAD"

-- | Commits to pull.
unpulled :: FilePath -> IO Int
unpulled dir = fromMaybe 0 <$> commitsBetween dir "HEAD" "@{upstream}"

-- | Fetches without asking for credentials, which would wait on a terminal or browser.
fetch :: FilePath -> IO ()
fetch dir = void . tryFailure $ git "-c" "credential.helper=" "-C" dir "fetch" "--quiet" &!> devNull

-- * Commands

data Action = Status | Update Bool | Push

saysync :: Projects -> IO ()
saysync projects = do
  -- For the table's lines and arrows, whatever the locale.
  hSetEncoding stdout utf8
  (wanted, names) <- execParser parserInfo
  repos <- discover projects names
  case wanted of
    Status -> status repos
    Update push -> report repos (updateRepo push)
    Push -> report repos pushRepo

-- | A table of the projects, with their out of date inputs under each.
status :: [Repo] -> IO ()
status repos = do
  setEnv "GIT_TERMINAL_PROMPT" "0"
  now <- round <$> getPOSIXTime
  projects <- forConcurrently repos $ \repo -> do
    fetch repo.dir
    row <- summary now repo
    lags <- catMaybes <$> traverse (lag now repos) repo.inputs
    pure (row, lags)
  let header = map (dim,) ["PROJECT", "BRANCH", "TREE", "REMOTE", "OLDEST INPUT"] :: [Cell]
  for_ (zip (table (header : map fst projects)) ([] : map snd projects)) $ \(line, lags) -> do
    say line
    traverse_ say (table (underneath lags))

-- | The branch, uncommitted changes, commits to push and pull, and the oldest input.
summary :: Int -> Repo -> IO [Cell]
summary now repo = do
  current <- branch repo.dir
  dirty <- isDirty repo.dir
  toPush <- unpushed repo.dir
  toPull <- unpulled repo.dir
  let oldest = foldr (min . (.modified)) now repo.inputs
      remote = T.unwords (["↑" <> show toPush | toPush > 0] <> ["↓" <> show toPull | toPull > 0])
  pure
    [ (bold, repo.name)
    , (blue, current)
    , if dirty then (yellow, "dirty") else (green, "clean")
    , if T.null remote then (dim, "synced") else (cyan, remote)
    , (staleness now oldest, age now oldest)
    ]

-- | How the input is out of date, if it is: behind the project it comes from,
-- or older than the same input in another project.
lag :: Int -> [Repo] -> Input -> IO (Maybe [Cell])
lag now repos input = do
  -- Only the project the revision comes from has it.
  counts <- forM repos $ \repo -> fmap (repo.name,) <$> commitsBetween repo.dir input.rev "HEAD"
  let newer = sortOn (Down . snd) [(other.name, same.modified) | other <- repos, same <- other.inputs, same.source == input.source, same.modified > input.modified]
  pure $ case (catMaybes counts, newer) of
    ((source, commits) : _, _)
      | commits > 0 -> Just [(plain, input.name), (yellow, show commits <> if commits == 1 then " commit" else " commits"), (dim, "behind " <> source)]
      | otherwise -> Nothing
    ([], (holder, time) : _) -> Just [(plain, input.name), (staleness now input.modified, age now input.modified), (dim, holder <> " has " <> age now time)]
    ([], []) -> Nothing

-- | Rows drawn as a tree's branches.
underneath :: [[Cell]] -> [[Cell]]
underneath rows = zipWith (:) (replicate (length rows - 1) (dim, "  ├") <> [(dim, "  └")]) rows

age :: Int -> Int -> Text
age now time = show ((now - time) `div` 86400) <> "d"

-- | Green for two weeks, yellow for two months, red after.
staleness :: Int -> Int -> Style
staleness now time
  | days < 14 = green
  | days < 60 = yellow
  | otherwise = red
  where
    days = (now - time) `div` 86400

-- | Skips a project with uncommitted changes, which the update wouldn't include.
updateRepo :: Bool -> Repo -> IO Cell
updateRepo push repo = ifM (isDirty repo.dir) (pure (yellow, "skipped, it has uncommitted changes")) $ do
  say ""
  say (paint bold ("━━ " <> repo.name))
  result <- withWorktree repo (runSteps repo)
  case result of
    Left failed -> pure (red, failed <> ", nothing was changed")
    Right updated
      | push -> pushRepo repo
      | updated -> pure (green, "committed")
      | otherwise -> pure (dim, "up to date")

-- | Runs this in a temporary worktree of the project's last commit, which is
-- removed after, even when interrupted.
withWorktree :: Repo -> (FilePath -> IO a) -> IO a
withWorktree repo act = withSystemTempDirectory "saysync" $ \temporary -> do
  let worktree = temporary </> toString repo.name
      add = git "-C" repo.dir "worktree" "add" "--quiet" "--detach" worktree "HEAD"
      remove = void . tryFailure $ git "-C" repo.dir "worktree" "remove" "--force" worktree
  bracket_ add remove (withCurrentDirectory worktree (act worktree))

-- | Runs the updates in the worktree, and once the checks pass, commits them and
-- moves the project to that commit. Gives whether there was anything to commit,
-- or what failed.
runSteps :: Repo -> FilePath -> IO (Either Text Bool)
runSteps repo worktree = runExceptT $ do
  hooks repo.steps.updates
  changed <- lift (isDirty worktree)
  when changed $ do
    hooks repo.steps.checks
    step "commit" (commit repo worktree)
    new <- lift (gitOutput worktree ["rev-parse", "HEAD"])
    -- Fails without changing anything if the project got other commits, or
    -- changes to the same files, in the meantime.
    step "fast-forward" (git "-C" repo.dir "merge" "--quiet" "--ff-only" (toString new))
  pure changed
  where
    hooks = ExceptT . fmap (maybe (Right ()) (Left . (<> " failed"))) . runHooks
    step name = ExceptT . fmap (first (const (name <> " failed"))) . try @Failure

-- | Commits everything in the worktree, with the updated inputs in the message.
commit :: Repo -> FilePath -> IO ()
commit repo worktree = do
  newInputs <- readLock worktree
  let updated = [input.name | input <- newInputs, input `notElem` repo.inputs]
      message = "update " <> if null updated then "inputs" else T.intercalate ", " updated
  git "-C" worktree "add" "--all"
  git "-C" worktree "commit" "--quiet" "--message" (toString message)

pushRepo :: Repo -> IO Cell
pushRepo repo = do
  dirty <- isDirty repo.dir
  toPush <- unpushed repo.dir
  if
    | dirty -> pure (yellow, "not pushed, it has uncommitted changes")
    | toPush == 0 -> pure (dim, "up to date")
    | otherwise -> do
        pushed <- tryFailure (git "-C" repo.dir "push" "--quiet")
        pure (if isRight pushed then (green, "pushed") else (red, "push failed"))

-- | Runs this on each project, then a table of what happened to each.
report :: [Repo] -> (Repo -> IO Cell) -> IO ()
report repos perRepo = do
  outcomes <- traverse perRepo repos
  say ""
  traverse_ say (table [[(bold, repo.name), outcome] | (repo, outcome) <- zip repos outcomes])

-- * Output

-- | An SGR code, like "1" for bold.
type Style = Text

plain, bold, dim, red, green, yellow, blue, cyan :: Style
plain = ""
bold = "1"
dim = "2"
red = "31"
green = "32"
yellow = "33"
blue = "34"
cyan = "36"

type Cell = (Style, Text)

paint :: Style -> Text -> Text
paint style text
  | T.null style = text
  | otherwise = "\ESC[" <> style <> "m" <> text <> "\ESC[0m"

-- | The rows' cells padded to line up in columns.
table :: [[Cell]] -> [Text]
table rows = map (T.intercalate "  " . zipWith cell widths) rows
  where
    widths = map (foldr (max . T.length . snd) 0) (transpose rows)
    cell width (style, text) = paint style (T.justifyLeft width ' ' text)

-- | Prints the line, without colors when it doesn't go to a terminal or
-- NO_COLOR is set.
say :: Text -> IO ()
say line = do
  terminal <- hIsTerminalDevice stdout
  noColor <- isJust <$> lookupEnv "NO_COLOR"
  putTextLn (if terminal && not noColor then line else uncolored line)

uncolored :: Text -> Text
uncolored line = case T.splitOn "\ESC[" line of
  start : rest -> start <> foldMap (T.drop 1 . T.dropWhile (/= 'm')) rest
  [] -> ""

parserInfo :: ParserInfo (Action, [Text])
parserInfo = info (helper <*> hsubparser commands) (progDesc "Update, check and push my projects' flakes")
  where
    commands :: Mod CommandFields (Action, [Text])
    commands =
      subcommand "status" (pure Status) "How out of date and in sync the projects are"
        <> subcommand "update" (Update <$> switch (long "push" <> help "Push each project once committed")) "Update each project, and commit once its checks pass"
        <> subcommand "push" (pure Push) "Push the projects' commits"
    subcommand name parser description =
      command name (info ((,) <$> parser <*> projectNames) (progDesc description))
    projectNames :: Parser [Text]
    projectNames = many (strArgument (metavar "PROJECT..." <> help "Only these projects"))
