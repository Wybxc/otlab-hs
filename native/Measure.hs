module Main where

import Control.Monad (unless)
import qualified Data.ByteString as B
import Data.List (find, isInfixOf)
import System.Environment (getArgs)
import System.Exit (die)
import System.IO (hSetBuffering, BufferMode(LineBuffering), stdout)
import Calibration
import qualified HarfBuzz as HB
import OTLab.Pipeline
import OTLab.Profile
import Programs
import Timing

runTrial :: Bool -> String -> FilePath -> Maybe FilePath -> IO ()
runTrial review key prefix prices = do
  version <- HB.version
  e <- maybe (die "unknown program") pure (find ((==key) . name) catalog)
  (model,description) <- case prices of
    Nothing -> pure (workUnits,"relative work")
    Just file -> do
      p <- readFile file >>= either die pure . readProfile
      unless (version `isInfixOf` environment p)
        (putStrLn "Warning: calibration from a different engine. Confirm choices by measurement.")
      pure (calibrated p,"weighted picoseconds, " ++ environment p)
  let opts = defaults {familyName="OTLab " ++ key, costModel=model}
  -- Generate more than six linked candidates so the measured set can
  -- include structurally different alternatives beyond the first six.
  pool <- either die pure (search 16 opts (example e))
  logbook <- if review
    then audit (inputsUsed pool) (ranked pool)
    else do
      (winner,report) <- race (inputsUsed pool) (ranked pool)
      B.writeFile (prefix ++ ".ttf") (fontBytes winner)
      writeFile (prefix ++ ".otir") (renderIR (lookupIR winner))
      pure (report ++ ["",explain (selectCandidate pool winner)])
  let report = unlines (["HarfBuzz " ++ version ++ "    model units: " ++ description,
                         "Workload: " ++ show (inputsUsed pool)] ++ logbook)
  writeFile (prefix ++ ".txt") report
  putStr (unlines (takeWhile (not . null) (lines report)))

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  args <- getArgs
  case args of
    ["fit",out] -> record >>= results out
    ["refit",file,out] -> readFile file >>= either die (results out) . refit
    [verb,key,out] | verb `elem` ["race","audit"] -> runTrial (verb=="audit") key out Nothing
    [verb,key,out,model] | verb `elem` ["race","audit"] -> runTrial (verb=="audit") key out (Just model)
    _ -> die (unlines ["otlab-measure fit OUTPUT_PREFIX",
          "otlab-measure refit INPUT.pairs OUTPUT_PREFIX",
          "otlab-measure race|audit PROGRAM OUTPUT_PREFIX [PRICES.profile]"])
