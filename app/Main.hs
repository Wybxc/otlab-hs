module Main where

import Control.Monad (forM, forM_, unless)
import qualified Data.ByteString as B
import Data.List (find, intercalate)
import qualified Data.Map.Strict as M
import System.Directory (createDirectoryIfMissing)
import System.Environment (getArgs)
import System.Exit (die)
import System.FilePath ((</>), (<.>))
import Text.Read (readMaybe)
import Gallery (writeGallery)
import OTLab
import OTLab.Pipeline
import OTLab.Profile (calibrated, readProfile)
import Programs

usage :: String
usage = unlines
  [ "otlab-hs list"
  , "otlab-hs build NAME [options]"
  , "otlab-hs trace NAME TEXT [options]"
  , "otlab-hs demo [DIRECTORY]"
  , "otlab-hs run-ir FILE.otir TEXT"
  , "otlab-hs link FILE.otir FILE.ttf FAMILY"
  , ""
  , "Options: --out DIR --objective work|passes|size --fusion N --paths N"
  , "         --lookups N --glyphs N --radius N --rules N --bytes N"
  , "         --input TEXT     extend the pricing corpus, repeatable"
  , "         --family NAME --profile FILE"
  ]

data Args = Args FilePath Options (Maybe FilePath)

parse :: Args -> [String] -> Either String Args
parse acc [] = Right acc
parse (Args dir opts prices) (key:val:rest) = case key of
  "--out" -> parse (Args val opts prices) rest
  "--profile" -> parse (Args dir opts (Just val)) rest
  "--family" -> next opts {familyName=val}
  "--input" -> next opts {corpus=corpus opts ++ [(1,val)]}
  "--objective" -> case val of
    "work" -> next opts {objective=LeastWork}
    "passes" -> next opts {objective=FewestPasses}
    "size" -> next opts {objective=SmallestFont}
    _ -> Left usage
  "--fusion" -> number (\n -> next opts {maxFusion=n})
  "--paths" -> number (\n -> next opts {pathLimit=n})
  "--lookups" -> number (\n -> limit b {maxLookups=Just n})
  "--glyphs" -> number (\n -> limit b {maxGlyphs=Just n})
  "--radius" -> number (\n -> limit b {maxRadius=Just n})
  "--rules" -> number (\n -> limit b {maxRules=Just n})
  "--bytes" -> number (\n -> limit b {maxBytes=Just n})
  _ -> Left ("unexpected option " ++ key ++ "\n" ++ usage)
  where
    b = budget opts
    next o = parse (Args dir o prices) rest
    limit caps = next opts {budget=caps}
    number f = case readMaybe val of
      Just n | n >= 0 -> f n
      _ -> Left ("expected a nonnegative integer after " ++ key)
parse _ _ = Left usage

optionsFor :: Example -> Options
optionsFor e = defaults {familyName="OTLab " ++ name e}

load :: String -> [String] -> IO (Example, FilePath, Compilation)
load key args = do
  e <- maybe (die ("unknown example " ++ key ++ ", use list")) pure
             (find ((==key) . name) catalog)
  Args dir plainOpts file <- either die pure (parse (Args "build" (optionsFor e) Nothing) args)
  opts <- case file of
    Nothing -> pure plainOpts
    Just path' -> do
      prices <- readFile path' >>= either die pure . readProfile
      pure plainOpts {costModel=calibrated prices}
  job <- either die pure (compile opts (example e))
  pure (e,dir,job)

projected :: IR -> Buffer -> String
projected ir buf =
  let cells = visible ir buf
      describe (i,k) = show i ++ "=" ++ symbol k ++ " " ++ show (dx k, dy k, advance k)
   in "visible   " ++ concatMap (symbol . snd) cells
       ++ "\norigin, symbol, (dx, dy, advance)\n" ++ intercalate "  " (map describe cells)

traceIR :: IR -> String -> Either String String
traceIR ir t = do
  frames <- snapshots ir t
  let (subs,pos) = span substitution (lookups ir)
      numbered startAt = zipWith (\i l -> "L" ++ show i ++ " " ++ encoding l) [startAt::Int ..]
      labels = ["cmap"] ++ numbered 0 subs ++ ["hmtx"] ++ numbered (length subs) pos
      ids = glyphIds ir
      outlineCell cell = show (owner cell) ++ ":g" ++ show (ids M.! tag cell)
      line label (buf,work) = label ++ "   " ++ unwords (map outlineCell buf)
                           ++ maybe "" (("\n  "++) . show) work
  pure (unlines (("Input " ++ show t ++ "   origin:gid") : zipWith line labels frames)
        ++ projected ir (fst (last frames)) ++ "\n")

traceJob :: Example -> Compilation -> String -> IO String
traceJob e job t = do
  let c = selected job
  _ <- either die pure (verify (example e) c t)
  report <- either die pure (traceIR (lookupIR c) t)
  pure (explain job ++ "\n7  Execution\n" ++ report)

save :: FilePath -> Example -> Compilation -> IO ()
save dir e job = do
  let c = selected job
      file ext = dir </> name e <.> ext
  report <- traceJob e job (sample e)
  createDirectoryIfMissing True dir
  writeFont (file "ttf") job
  writeFile (file "otir") (renderIR (lookupIR c))
  writeFile (file "txt") report
  putStrLn (file "ttf" ++ "   " ++ summary c)
  unless (null (notes job)) (putStrLn ("  " ++ show (length (notes job)) ++ " search notes in " ++ file "txt"))

demo :: FilePath -> IO ()
demo dir = do
  programs <- forM catalog $ \e -> do
    job <- either die pure (compile (optionsFor e) (example e))
    save dir e job
    pure (e,job)
  writeGallery (dir </> "index.html") programs
  putStrLn (dir </> "index.html")

loadIR :: FilePath -> IO IR
loadIR file = readFile file >>= either die pure . readIR

main :: IO ()
main = do
  args <- getArgs
  case args of
    [] -> putStr usage
    ["--help"] -> putStr usage
    ["list"] -> forM_ catalog $ \e -> putStrLn (name e ++ "\t" ++ sample e)
    "build":key:rest -> do
      (e,dir,job) <- load key rest
      save dir e job
    "trace":key:t:rest -> do
      (e,_,job) <- load key rest
      traceJob e job t >>= putStr
    ["demo"] -> demo "demo"
    ["demo",dir] -> demo dir
    ["run-ir",file,t] -> do
      ir <- loadIR file
      either die putStr (traceIR ir t)
    ["link",file,output,family] -> do
      ir <- loadIR file
      either die (B.writeFile output) (font family ir)
    _ -> die usage
