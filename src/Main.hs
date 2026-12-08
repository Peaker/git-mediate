{-# LANGUAGE NoImplicitPrelude, OverloadedRecordDot, FlexibleContexts #-}

module Main (main) where

import           Conflict (Conflict(..))
import qualified Conflict
import qualified Control.Exception as E
import           Control.Monad (when, unless)
import           Data.Algorithm.Diff (Diff, PolyDiff(..))
import           Data.Either (rights)
import           Data.Foldable (traverse_)
import           Data.Char (toLower)
import           Data.List (isPrefixOf, nub)
import           Environment (checkConflictStyle, openEditor, shouldUseColorByTerminal)
import qualified Git
import qualified Opts
import           Opts (Options(..))
import           PPDiff (ppDiff, ppUnifiedDiff, ColorEnable(..))
import           Resolution (Result(..), NewContent(..))
import qualified Resolution
import qualified ResolutionOpts
import           SideDiff (Side(..), SideDiff(..), getConflictDiffs, getConflictDiff2s)
import           StrUtils ((</>), ensureNewline)
import           System.Directory (renameFile, removeFile, getPermissions, setPermissions)
import           System.Exit (ExitCode(..), exitWith)
import           System.FilePath ((<.>))
import           System.IO (hFlush, hIsEOF, hIsTerminalDevice, hPutStr, hPutStrLn, readFile', stderr, stdin)
import           System.Process (callProcess, rawSystem, readProcess)

import           Prelude.Compat

-- '>' -> ">>>>>>>"
markerPrefix :: Char -> String
markerPrefix = replicate 7

markerLine :: Char -> String -> String
markerLine c str = markerPrefix c ++ " " ++ str ++ "\n"

trimDiff :: Int -> [Diff a] -> [Diff a]
trimDiff contextLen =
    reverse . f . reverse . f
    where
        f l = drop (leadingContextToTrim contextLen l) l

leadingContextToTrim :: Int -> [Diff a] -> Int
leadingContextToTrim contextLen = max 0 . subtract contextLen . length . takeWhile both
    where
        both Both{} = True
        both _ = False

dumpDiffs :: ColorEnable -> Options -> FilePath -> Int -> (Int, Conflict) -> IO ()
dumpDiffs colorEnable opts filePath count (idx, conflict) =
    do
        putStrLn $ unwords ["### Conflict", show idx, "of", show count]
        when opts.shouldDumpDiffs $ traverse_ dumpDiff $ getConflictDiffs conflict
        when opts.shouldDumpDiff2 $ dumpDiff2 $ getConflictDiff2s conflict
    where
        baseStart = (Conflict.lineNo . Conflict.sideBase . markers) conflict + 1
        incomingStart = (Conflict.lineNo . Conflict.sideB . markers) conflict + 1
        printDiff oldStart newStart d
            | opts.shouldUseUnifiedDiff = putStr $ ppUnifiedDiff filePath oldStart newStart d
            | otherwise = putStr $ unlines $ map (ppDiff colorEnable) d
        dumpDiff d =
            do
                putStrLn $ concat
                    [filePath, ":", show d.marker.lineNo, ":Diff", show d.side, ": ", d.marker.content]
                printDiff (baseStart + skipped) (sideStart + skipped) (trimDiff context d.diff)
            where
                requestedContext = opts.envOptions.diffsContext
                context
                    | opts.shouldUseUnifiedDiff = max 0 requestedContext
                    | otherwise = requestedContext
                skipped = leadingContextToTrim context d.diff
                sideStart = case d.side of
                    A -> d.marker.lineNo + 1
                    B -> incomingStart
        dumpDiff2 (markerA, markerB, d) =
            do
                putStrLn $ concat [filePath, ":", show markerA.lineNo, " <->", markerA.content]
                putStrLn $ concat [filePath, ":", show markerB.lineNo, ": ", markerB.content]
                printDiff (markerA.lineNo + 1) (markerB.lineNo + 1) d

dumpAndOpenEditor :: ColorEnable -> Options -> FilePath -> [Conflict] -> IO ()
dumpAndOpenEditor colorEnable opts path conflicts =
    do
        when (opts.shouldDumpDiffs || opts.shouldDumpDiff2) $
            traverse_ (dumpDiffs colorEnable opts path (length conflicts)) (zip [1 ..] conflicts)
        case conflicts of
            [] -> pure ()
            c:_ -> openEditor opts path ((Conflict.lineNo . Conflict.sideA . markers) c)

overwrite :: FilePath -> String -> IO ()
overwrite fileName content =
    do
        oldPermissions <- getPermissions fileName
        renameFile fileName bkup
        writeFile fileName content
        setPermissions fileName oldPermissions
        removeFile bkup
    where
        bkup = fileName <.> "bk"

handleFileResult :: ColorEnable -> Options -> FilePath -> NewContent -> IO ()
handleFileResult colorEnable opts fileName res
    | successes == 0 && allGood =
        do
            putStrLn $ fileName ++ ": No conflicts, " ++ indexAction
            updateIndex fileName
    | successes == 0 && reductions == 0 =
        do
            putStrLn $ concat
                [ fileName
                , if ResolutionOpts.isResolving opts.envOptions.resolution
                        then ": Failed to resolve any of the " else ": "
                , show failures
                , " conflicts"
                ]
            doDump
    | successes == 0 =
        do
            putStrLn $ concat
                [fileName, ": Reduced ", show reductions, " conflicts"]
            overwrite fileName res.newContent
            doDump
    | otherwise =
        do
            putStrLn $ concat
                [ fileName, ": Successfully resolved ", show successes
                , " conflicts (failed to resolve ", show (reductions + failures), " conflicts)"
                , if allGood then ", " ++ indexAction else ""
                ]
            overwrite fileName res.newContent
            if allGood
                then updateIndex fileName
                else doDump
    where
        (indexAction, updateIndex)
            | opts.shouldResetIndex = ("resetting index", Git.resetIndex)
            | otherwise = ("git adding", Git.add)
        allGood = Resolution.fullySuccessful res.result
        doDump =
            dumpAndOpenEditor colorEnable opts fileName
            (rights (Conflict.parse res.newContent))
        Result
            { resolvedSuccessfully = successes
            , reducedConflicts = reductions
            , failedToResolve = failures
            } = res.result

-- | Whether the sides of a conflict have different types (e.g. a file changed
-- to a symlink on one side and modified on the other). Git may leave only one
-- side in the working tree without conflict markers, which isn't a resolution.
hasTypeConflict :: FilePath -> IO Bool
hasTypeConflict path =
    (> 1) . length . nub . map normalize <$> Git.getUnmergedModes path
    where
        -- Executable bit differences aren't type differences
        normalize "100755" = "100644"
        normalize mode = mode

resolve :: ColorEnable -> Options -> FilePath -> IO Result
resolve colorEnable opts fileName =
    do
        typeConflict <- hasTypeConflict fileName
        if typeConflict
            then do
                hPutStrLn stderr $ show fileName
                    ++ " has sides of different types (e.g. a file and a symlink), resolve it manually."
                pure (Result 0 0 1)
            else resolveFile colorEnable opts fileName

resolveFile :: ColorEnable -> Options -> FilePath -> IO Result
resolveFile colorEnable opts fileName =
    do
        input <- readFile' fileName
        if Conflict.hasTwoWayConflict input
            then do
                recreated <- recreateConflictMarkers fileName
                if recreated
                    then do
                        regenerated <- readFile' fileName
                        if Conflict.hasTwoWayConflict regenerated
                            then do
                                hPutStrLn stderr "Git still produced two-way conflict markers."
                                pure (Result 0 0 1)
                            else resolveInput regenerated
                    else pure (Result 0 0 1)
            else resolveInput input
    where
        resolveInput input =
            let resolutions = Resolution.resolveContent opts.envOptions.resolution fileName
                    (Conflict.parse input)
            in resolutions.result <$ handleFileResult colorEnable opts fileName resolutions

recreateConflictMarkers :: FilePath -> IO Bool
recreateConflictMarkers path =
    do
        hPutStrLn stderr $ show path ++ " has two-way conflict markers."
        unmerged <- readProcess "git" ["--literal-pathspecs", "ls-files", "--unmerged", "--", path] ""
        interactive <- hIsTerminalDevice stdin
        if null unmerged
            then do
                hPutStrLn stderr "An unmerged index entry is required to recreate the markers."
                pure False
            else if interactive
                then do
                    hPutStr stderr "Recreate markers in diff3 style? This discards all working-tree edits to this file. [y/N] "
                    hFlush stderr
                    eof <- hIsEOF stdin
                    answer <- if eof then pure "" else getLine
                    if map toLower answer `elem` ["y", "yes"]
                        then do
                            callProcess "git" ["--literal-pathspecs", "checkout", "-m", "--conflict=diff3", "--", path]
                            pure True
                        else pure False
                else do
                    hPutStrLn stderr "Run git-mediate in a terminal to confirm recreating the markers in diff3 style."
                    pure False

withAllStageFiles ::
    FilePath -> (FilePath -> Maybe FilePath -> Maybe FilePath -> IO b) -> IO b
withAllStageFiles path action =
    do
        [baseTmpRaw, localTmpRaw, remoteTmpRaw] <-
            take 3 . words
                <$> readProcess "git" ["checkout-index", "--stage=all", "--", path] ""
        cdup <- Git.getCdUp
        let maybePath "." = Nothing
            maybePath p = Just (cdup </> p)
        let mLocalTmp = maybePath localTmpRaw
            mRemoteTmp = maybePath remoteTmpRaw
            baseTmp = cdup </> baseTmpRaw
        action baseTmp mLocalTmp mRemoteTmp
            `E.finally` do
                removeFile baseTmp
                traverse_ removeFile mLocalTmp
                traverse_ removeFile mRemoteTmp

deleteModifyConflictAddMarkers :: FilePath -> IO ()
deleteModifyConflictAddMarkers path =
    withAllStageFiles path $ \baseTmp mLocalTmp mRemoteTmp ->
    do
        baseContent <- readFile baseTmp
        localContent <- foldMap readFile mLocalTmp
        remoteContent <- foldMap readFile mRemoteTmp
        overwrite path $
            concat
            [ markerLine '<' "LOCAL"
            , ensureNewline localContent
            , markerLine '|' "BASE"
            , ensureNewline baseContent
            , markerLine '=' ""
            , ensureNewline remoteContent
            , markerLine '>' "REMOTE"
            ]

deleteModifyConflictHandle :: FilePath -> IO ()
deleteModifyConflictHandle path =
    do
        marked <-
            any (markerPrefix '<' `isPrefixOf`) . lines <$> readFile path
        unless marked $
            do
                putStrLn $ show path ++ " has a delete/modify conflict. Adding conflict markers"
                deleteModifyConflictAddMarkers path

removeFileIfEmpty :: FilePath -> IO ()
removeFileIfEmpty path =
    do
        isEmpty <- null <$> readFile path
        when isEmpty $
            do
                removeFile path
                callProcess "git" ["add", "-u", "--", path]

statusCodes :: Char -> Char -> [Git.StatusCode]
statusCodes x y
    | x == y = [(x, y)]
    | otherwise = [(x, y), (y, x)]

mediateAll :: ColorEnable -> Options -> IO Result
mediateAll colorEnable opts =
    do
        filesMatchingPrefixes <- Git.makeFilesMatchingPrefixes

        -- from git-diff manpage:
        -- Added (A), Copied (C), Deleted (D), Modified (M), Renamed (R),
        -- have their type (i.e. regular file, symlink, submodule, ...) changed (T),
        -- are Unmerged (U), are Unknown (X), or have had their pairing Broken (B)

        deleteModifyConflicts <- filesMatchingPrefixes (statusCodes 'D' 'U')

        traverse_ deleteModifyConflictHandle deleteModifyConflicts

        res <-
            filesMatchingPrefixes
            ([('U', 'U'), ('A', 'A'), ('D', 'A'), ('D', 'U')] >>= uncurry statusCodes)
             >>= foldMap (resolve colorEnable opts)

        -- Heuristically delete files that were remove/modify conflict
        -- and ended up with empty content
        traverse_ removeFileIfEmpty deleteModifyConflicts
        pure res

exitCodeOf :: Result -> ExitCode
exitCodeOf res
    | Resolution.fullySuccessful res = ExitSuccess
    | otherwise = ExitFailure 111

exitProcess :: Result -> IO ()
exitProcess = exitWith . exitCodeOf

runMergeDriver :: ResolutionOpts.ResolutionOptions -> Opts.MergeDriver -> IO ()
runMergeDriver opts driver =
    do
        status <- rawSystem "git"
            [ "merge-file", "--zdiff3", "--marker-size=" ++ show driver.markerSize
            , "-L", "ours", "-L", "base", "-L", "theirs"
            , "--", driver.currentFile, driver.baseFile, driver.incomingFile
            ]
        case status of
            ExitFailure n | n >= 1 && n <= 127 ->
                do
                    input <- readFile' driver.currentFile
                    let chunks = Conflict.parseWithMarkerSize driver.markerSize input
                    case rights chunks of
                        [] -> exitWith (ExitFailure 129)
                        _ -> do
                            let resolved = Resolution.resolveContent opts driver.targetPath chunks
                            -- Git owns the index and the temporary files in driver mode.
                            when (resolved.result.resolvedSuccessfully + resolved.result.reducedConflicts > 0) $
                                writeFile driver.currentFile resolved.newContent
                            exitWith $ if Resolution.fullySuccessful resolved.result
                                then ExitSuccess else ExitFailure 1
            _ -> exitWith status

main :: IO ()
main =
    do
        opts <- Opts.getOpts
        case opts.mergeDriver of
            Just driver -> runMergeDriver opts.envOptions.resolution driver
            Nothing -> runMediate opts

runMediate :: Options -> IO ()
runMediate opts =
    do
        colorEnable <- maybe shouldUseColorByTerminal pure opts.shouldUseColor
        checkConflictStyle opts
        case opts.mergeSpecificFile of
            Nothing -> mediateAll colorEnable opts
            Just path -> resolve colorEnable opts path
            >>= exitProcess
