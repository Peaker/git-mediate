module PPDiff
    ( ColorEnable (..)
    , ppDiff
    , ppUnifiedDiff
    ) where

import Data.Algorithm.Diff (Diff, PolyDiff(..))
import System.Console.ANSI

data ColorEnable = EnableColor | DisableColor

wrap :: ColorEnable -> Color -> String -> String
wrap DisableColor _ str = str
wrap EnableColor color str = setSGRCode [SetColor Foreground Vivid color] ++ str ++ setSGRCode [Reset]

ppDiff :: ColorEnable -> Diff String -> String
ppDiff c (First x)  = wrap c Red   $ '-':x
ppDiff c (Second x) = wrap c Green $ '+':x
ppDiff _ (Both x _) =                ' ':x

ppUnifiedDiff :: FilePath -> Int -> Int -> [Diff String] -> String
ppUnifiedDiff path oldStart newStart diff
    | all unchanged diff = ""
    | otherwise = unlines $
        [ "--- " ++ fileLabel "a/"
        , "+++ " ++ fileLabel "b/"
        , "@@ -" ++ range oldStart oldCount ++ " +" ++ range newStart newCount ++ " @@"
        ] ++ map (ppDiff DisableColor) diff
    where
        unchanged Both{} = True
        unchanged _ = False
        oldCount = length diff - length [() | Second{} <- diff]
        newCount = length diff - length [() | First{} <- diff]
        range start 0 = show (start - 1) ++ ",0"
        range start count = show start ++ "," ++ show count
        fileLabel prefix
            | any (`elem` "\t\r\n") path = show (prefix ++ path)
            | otherwise = prefix ++ path
