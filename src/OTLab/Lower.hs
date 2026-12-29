-- | Compose adjacent machines, allocate physical state variants, then emit
-- ordered lookup rules. This is the only module aware of both instruction sets.
module OTLab.Lower where

import Control.Monad (unless)
import qualified Data.IntMap.Strict as I
import Data.IntMap.Strict (IntMap)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import OTLab.Types (Check, Direction(..), symbol)
import OTLab.Lookup
import qualified OTLab.Primitive as P
import OTLab.Table

-- Sparse description of the physical variants present at one boundary.
-- Ordinary labels have just their canonical glyph. Decoding ignores variant.
newtype Rep = Rep (IntMap Group) deriving (Eq,Ord,Show)
plain :: Rep
plain = Rep I.empty

canonical :: P.Label -> Glyph
canonical n = G n 0

decode :: Glyph -> P.Label
decode (G n _) = n

variants :: Rep -> P.Label -> Group
variants (Rep groups) n = I.findWithDefault (S.singleton (canonical n)) n groups

expandKeys :: Rep -> IntMap a -> M.Map Glyph a
expandKeys rep m = M.fromList [(g,t) | (n,t) <- I.toList m, g <- S.toList (variants rep n)]

-- Exactly one preview can be threaded through preceding same-direction
-- scans. The trial state's output is used, but its new state is discarded.
compose :: Limits -> [P.Machine] -> Check P.Machine
compose _ [] = Left "empty machine interval"
compose _ [single] = Right single
compose lim ms@(first:_) = do
  let dir = P.direction first
      radiusNeeded = sum (map P.distance ms)
      view = case filter (/= P.None) (map P.look ms) of
        [] -> P.None
        v:_ -> v
      inputs = P.alphabet first
  unless (all ((==dir) . P.direction) ms && radiusNeeded <= 1) (Left "incompatible direction or preview")
  table <- enumerate lim inputs view (replicate (length ms) 0) $ \states g r ->
    pure (step states ms g r)
  pure (P.Machine dir view inputs (minimize table))
  where
    step (q:qs) (m:more) x r =
      let (t,y) = P.stepAt m q x r
          r' = if P.distance m == 0 then fmap (\n -> snd (P.stepAt m t n Nothing)) r else Nothing
          (rest,out) = step qs more y r'
       in (t:rest,out)
    step _ _ y _ = ([],y)

-- Partition outputs by their (emitted logical label, continuing state).
-- A logical 0 can have several physical spellings. Only consumers of the
-- unread side accept incoming variants. History guards use this machine's
-- OWN newly emitted state classes.
emitMachine :: Rep -> P.Machine -> (Rep,[Lookup])
emitMachine entry m = (exit,[result])
  where
    table = P.rows m
    letters = P.alphabet m
    pairs = I.fromListWith S.union
      [(g,S.singleton t) | row <- I.elems table, (t,g) <- M.elems row]
    allocated = [((t,g),G g v) | (g,ts) <- I.toList pairs, (v,t) <- zip [0..] (S.toAscList ts)]
    assigned = M.fromList allocated
    classes = I.fromListWith S.union [(t,S.singleton h) | ((t,_),h) <- allocated]
    exit = Rep (I.filter ((>1) . S.size) (I.fromListWith S.union
                  [(g,S.singleton h) | ((_,g),h) <- allocated]))
    allInput = S.unions (map (variants entry) letters)
    makeRule history next mapping =
      let h = maybe [] (:[]) history
          p = case next of
            Nothing -> []
            Just group -> replicate (P.distance m - 1) allInput ++ [group]
       in if P.direction m == Forward then Rule h mapping p else Rule p mapping h
    states = filter (/=0) (I.keys table) ++ [0]
    forState q =
      let history = if q == 0 then Nothing else I.lookup q classes
          mapping r = expandKeys entry (I.fromList
            [(x,assigned M.! P.stepAt m q x r) | x <- letters])
          fallback = mapping Nothing
          groupFor y = if P.look m == P.HasNext then allInput else variants entry y
          grouped = M.fromListWith S.union
            [(v,groupFor y) | y <- P.representatives (P.look m) letters,
                              let v = mapping (Just y), v /= fallback]
       in [makeRule history (Just group) v | (v,group) <- M.toList grouped]
          ++ [makeRule history Nothing fallback]
    rs = concatMap forState states
    result = case rs of
      [Rule [] f []] -> Single f
      _ | P.direction m == Backward -> Reverse rs
        | otherwise -> Chain rs

data Fragment = Fragment
  { exitRep :: Rep, code :: [Lookup] } deriving (Eq,Show)

lower :: Limits -> Rep -> [P.Primitive] -> Check Fragment
lower lim rep prims = prepare lim prims >>= ($ rep)

-- Composition depends on the interval only. A cut can have several
-- incoming encodings; share the closure and minimization work across them.
prepare :: Limits -> [P.Primitive] -> Check (Rep -> Check Fragment)
prepare lim prims = case traverse P.machine prims of
  Just ms -> do
    m <- compose lim ms
    pure (\rep -> pure (uncurry Fragment (emitMachine rep m)))
  Nothing -> pure (\rep -> structural rep prims)

structural :: Rep -> [P.Primitive] -> Check Fragment
structural rep prims = case prims of
    [P.Rewrite op] -> rewriteOp op
    [P.Advance{}] -> pure (Fragment rep [])
    [P.Offset d] -> pure (Fragment rep [Adjust (expandKeys rep d)])
    [P.Attach (P.Marks bases marks children)] ->
      pure (Fragment rep [MarkAttach mode (expandKeys rep ds) (expandKeys rep children)
                        | (mode,ds) <- [(Base,bases),(Mark,marks)], not (I.null ds)])
    [P.Attach (P.Cursive exits entries)] ->
      pure (Fragment rep [Connect (expandKeys rep exits) (expandKeys rep entries)])
    _ -> Left "structural or layout stage interrupts a joint scan"
  where
    rewriteOp (P.Unpack m) =
      let Rep old = rep
       in pure (Fragment (Rep (old `I.difference` m)) [Expand (fmap (map canonical) (expandKeys rep m))])
    rewriteOp (P.Capture pats) =
      pure (Fragment rep [Capture (map (map (fmap canonical . expandKeys rep)) pats)])
    rewriteOp (P.Contract entries) = do
      unless (rep == plain) (Left "contraction requires canonical input")
      pure (Fragment plain [Ligate [(map canonical w,canonical out) | (w,out) <- entries]])

-- The final static widths are taken from the Advance primitive. Every
-- glyph variant for one final label gets the same outline and metric.
glyphMetric :: P.Plan -> Glyph -> Metric
glyphMetric plan g = Metric name (I.findWithDefault 0 k widths)
  where
    k = decode g
    name = symbol <$> I.findWithDefault Nothing k (P.artwork plan)
    widths = I.unions [w | P.Stage _ _ _ (P.Advance w) <- P.stages plan]

materialize :: P.Plan -> [Fragment] -> IR
materialize plan fs = IR chars ms ls
  where
    chars = fmap canonical (P.inputMap plan)
    ls = concatMap code fs
    glyphs = S.unions (S.fromList (notdef:M.elems chars) : map references ls)
    ms = M.fromSet (glyphMetric plan) glyphs
