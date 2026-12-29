{-# LANGUAGE ScopedTypeVariables #-}
-- | The orchestration layer owns choices and provenance. The emitter only
-- accepts standalone lookup IR; neither the emitter nor the planner sees a demo name.
module OTLab.Compiler where

import Control.Monad (forM_, unless, when)
import Data.List (intercalate, nub, sortOn)
import Data.Either (partitionEithers)
import qualified Data.ByteString as B
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import OTLab.Cost
import OTLab.Cover
import OTLab.Font (font)
import OTLab.Graph
import OTLab.Language
import OTLab.Types
import OTLab.Lower
import qualified OTLab.Lookup as L
import qualified OTLab.Machine as VM
import OTLab.Optimize
import OTLab.Plan
import qualified OTLab.Primitive as P
import OTLab.Reference
import OTLab.Schedule

data Candidate = Candidate
  { strategy :: String, graphText :: [String], schedulePlan :: P.Plan
  , dag :: DAG, path :: Path, lookupIR :: L.IR, fontBytes :: B.ByteString }

data Compilation = Compilation
  { original :: [String], selected :: Candidate, alternativesTried :: [String]
  , workload :: Corpus, notes :: [String] }

data Search = Search
  { sourceGraph :: [String], inputsUsed :: Corpus, ranked :: [Candidate], diagnostics :: [String] }

-- Font size and encodability participate in selection. Supplying a linker
-- here keeps a custom outline provider inside the same budgeted search.
type Linker = String -> L.IR -> Check B.ByteString

checkInput :: TypedGraph s -> Options -> Check Corpus
checkInput g opts = do
  (_,alphabet) <- inputInfo g
  unless (maxFusion opts > 0 && pathLimit opts > 0) (Left "search limits must be positive")
  let inputs' = if null (corpus opts) then defaultCorpus alphabet else corpus opts
  unless (all (\(w,t) -> w>0 && not (null t) && all (`elem` alphabet) t) inputs')
    (Left "workload needs positive weights and nonempty strings over the source alphabet")
  pure inputs'

-- Compare at actual boundaries, not at internal cuts removed by fusion.
verify :: Program -> Candidate -> String -> Check Result
verify program' candidate text = do
  expected <- observe program' text
  let p = schedulePlan candidate
      ir = lookupIR candidate
  result <- P.interpret p text
  unless (result == expected) (Left ("plan differs from source at " ++ show text))
  tapes' <- P.tapes p text
  steps' <- VM.snapshots ir text
  let ofLookup = [buf | (buf,Just _) <- steps']
  forM_ (bindings (path candidate)) $ \(ss,ls) -> case reverse ls of
    [] -> pure ()
    l:_ -> do
      let logical = tapes' !! (1 + last ss)
          actual = [(VM.owner c,decode (VM.tag c)) | c <- ofLookup !! l]
      unless (logical == actual) (Left ("cover diverged at lookup " ++ show l ++ " on " ++ show text))
  let actual = VM.visible ir (fst (last steps'))
  unless (actual == expected) (Left ("lookup IR differs from source on " ++ show text
                                 ++ "\nexpected " ++ show expected ++ "\nactual " ++ show actual))
  pure actual

candidateRank :: Options -> Candidate -> (Integer,Integer,Int,Int)
candidateRank opts c =
  let p = path c
      w = score p
      n = passes p
      size = B.length (fontBytes c)
   in case objective opts of
      LeastWork -> (w,fromIntegral n,ruleTotal p,size)
      FewestPasses -> (fromIntegral n,w,ruleTotal p,size)
      SmallestFont -> (fromIntegral size,w,n,ruleTotal p)

summary :: Candidate -> String
summary c = strategy c ++ "   score=" ++ show (score (path c))
         ++ "   passes=" ++ show (passes (path c))
         ++ "   glyphs=" ++ show (M.size (L.metrics (lookupIR c)))
         ++ "   bytes=" ++ show (B.length (fontBytes c))
         ++ "   cuts=" ++ show (map fst (bindings (path c)))

-- keepPerPlan controls the number of linked runner-ups. A byte objective
-- needs all paths up to the explicit search cap. Score order alone cannot
-- exclude a smaller binary.
search :: Int -> Options -> Program -> Check Search
search = searchWith font

searchWith :: Linker -> Int -> Options -> Program -> Check Search
searchWith linkFont keepPerPlan opts src@(Program raw) = do
  g <- checkedGraph raw
  ws <- checkInput g opts
  let makeSchedules (Alternative name graph) =
        let jobs = [(name ++ "/" ++ show mode, plan (tableLimits opts) mode graph) |
                     mode <- [Serial,Together,Latest]]
            unique _ [] = []
            unique seen ((label,Right p):more)
              | p `elem` seen = unique seen more
              | otherwise = (label,Right p):unique (p:seen) more
            unique seen (x:xs) = x : unique seen xs
         in [(label,graphText',one) | (label,one) <- unique [] jobs, let graphText' = graphLines graph]
      work = concatMap makeSchedules (alternatives g)
      run (name,lines',generation) = case generate of
        Left msg -> ([name ++ ": " ++ msg],[])
        Right res -> res
        where
          generate = do
            p <- generation
            graph <- coverGraph opts ws p
            let paths = solve opts p graph
                link candidatePath = do
                  let ir = materialize p (map fragment (steps candidatePath))
                  unless (M.size (L.metrics ir) == S.size (used candidatePath))
                    (Left "glyph accounting disagreement")
                  bytes <- linkFont (familyName opts) ir
                  unless (within (maxBytes (budget opts)) (B.length bytes))
                    (Left ("linked size " ++ show (B.length bytes) ++ " exceeds budget"))
                  let c = Candidate name lines' p graph candidatePath ir bytes
                  forM_ (nub (map snd ws)) (verify src c)
                  pure c
                wanted = if objective opts == SmallestFont then maxBound :: Int else max 1 keepPerPlan
                collect _ _ [] = []
                collect 0 _ _ = []
                collect _ 0 (_:_) = [Left "path limit reached before exhausting the search"]
                collect k n (v:vs) = case link v of
                  Left problem -> Left problem : collect k (n-1) vs
                  Right candidate -> Right candidate : collect (k-1) (n-1) vs
                (bad,good) = partitionEithers (collect wanted (pathLimit opts) paths)
                rejected = ["no path within structural budgets" | null paths] ++ nub bad
            pure (map (\m -> name ++ ": " ++ m) rejected,good)
      (warnings,groups) = unzip (map run work)
      ordered = sortOn (candidateRank opts) (concat groups)
      messages = concat warnings
  when (null ordered) (Left ("no viable candidate\n" ++ unlines (take 16 messages)))
  pure (Search (graphLines g) ws ordered messages)

selectCandidate :: Search -> Candidate -> Compilation
selectCandidate result c = Compilation (sourceGraph result) c
  (map summary (ranked result)) (inputsUsed result) (diagnostics result)

compile :: Options -> Program -> Check Compilation
compile = compileWith font

compileWith :: Linker -> Options -> Program -> Check Compilation
compileWith linkFont opts p = do
  result <- searchWith linkFont 1 opts p
  case ranked result of
    c:_ -> pure (selectCandidate result c)
    [] -> Left "no viable candidate"

explain :: Compilation -> String
explain job = unlines $
    ["1  Source graph"] ++ original job
    ++ ["","2  Specialized graph   " ++ strategy c] ++ graphText c
    ++ ["","3  Plan & liveness","static nodes " ++ show (P.atInput p)]
    ++ ["S" ++ show i ++ "   " ++ P.brief (P.primitive stage)
          ++ "   " ++ P.purpose stage ++ "   nodes=" ++ show (P.made stage)
          ++ "   live=" ++ show (P.live stage) |
         (i,stage) <- zip [0::Int ..] (P.stages p)]
    ++ ["","4  Linked candidates   (weighted model score)"] ++ alternativesTried job
    ++ ["","5  Covers for chosen plan   paths=" ++ show (countPaths (dag c))]
    ++ [flag e ++ node (from e) ++ " -> " ++ node (to e) ++ "   "
       ++ unwords (map L.encoding (code (fragment e))) ++ "  score=" ++ show (weight e)
        | e <- concat (M.elems (outgoingEdges (dag c)))]
    ++ ["","6  Selected lookup IR"]
    ++ ["S" ++ show ss ++ " -> " ++ if null ls then "static hmtx" else
         intercalate ", " ["L" ++ show l ++ " " ++ L.encoding op ++ " rows=" ++ show (L.ruleCount op)
                         | l <- ls, let op = L.lookups (lookupIR c) !! l] | (ss,ls) <- bindings (path c)]
    ++ ["",summary c] ++ notes job ++ omitted (dag c)
  where
    c = selected job
    p = schedulePlan c
    node (V i v) = show (i,v)
    flag edge = if edge `elem` steps (path c) then "* " else "  "
