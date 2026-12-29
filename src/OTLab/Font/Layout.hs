-- | Physical OpenType layout packing. It sees only the closed lookup IR.
module OTLab.Font.Layout (layoutTables) where

import Data.List (partition,sortOn)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import OTLab.Font.Binary
import OTLab.Lookup

type Gid = Glyph -> Int

coverage :: Gid -> Group -> Block
coverage gid gs = block (U 1 : U (S.size gs) : map (U . gid) (S.toAscList gs))

lookupBlock :: Int -> [Block] -> Block
lookupBlock typ subs = block (U typ : U 0 : offsetArray subs)

single :: Gid -> Mapping -> Block
single gid m = block ([U 2, Link (coverage gid (M.keysSet m)),U (M.size m)]
                    ++ map (U . gid) (M.elems m))

-- Keep features in alphabetical order. Only top-level indices occur here.
-- A shared auxiliary lookup executes exclusively through context records.
layout :: Gid -> [Lookup] -> Block
layout gid tops = block [U 1,U 0,Link scripts,Link features,Link lookups']
  where
    tags = M.toAscList (M.fromListWith (flip (++)) [(feature l,[i]) | (i,l) <- zip [0..] tops])
    lang = block (map U ([0,0xffff,length tags] ++ [0..length tags-1]))
    script = block [Link lang,U 0]
    scripts = block [U 2,Raw (ascii "DFLT"), Link script,Raw (ascii "latn"),Link script]
    features = block (U (length tags) : concat
      [[Raw (ascii name),Link (block (map U (0:length ids:ids)))] | (name,ids) <- tags])
    calls (Chain rs) = map change rs
    calls (Capture pats) = concat pats
    calls _ = []
    helpers = S.toAscList (S.fromList (concatMap calls tops))
    indices = M.fromList (zip helpers [length tops..])
    lookups' = block (offsetArray (map (packLookup gid (indices M.!)) tops
                             ++ [lookupBlock 1 [single gid m] | m <- helpers]))

packLookup :: Gid -> (Mapping -> Int) -> Lookup -> Block
packLookup gid helper op = case op of
  Single m -> lookupBlock 1 [single gid m]
  Expand m -> lookupBlock 2 [block (U 1 : cover m : offsetArray
      [block (map U (length word : map gid word)) | word <- M.elems m])]
  Ligate rules ->
    let ligatures = M.fromListWith (flip (++)) [(g,[(more,out)]) | (g:more,out) <- rules]
        set entries = block (offsetArray
          [block (map U (gid out : 1+length rest : map gid rest)) | (rest,out) <- entries])
     in lookupBlock 4 [block (U 1 : cover ligatures : offsetArray (map set (M.elems ligatures)))]
  Capture pats -> lookupBlock 5
    [block ([U 3,U (length pat),U (length pat)] ++ map cover pat
           ++ concat [[U slot,U (helper m)] | (slot,m) <- zip [0..] pat]) | pat <- pats]
  Chain rules -> lookupBlock 6
    [block ([U 3] ++ groups left ++ [U 1,cover m] ++ groups right ++ [U 1,U 0,U (helper m)])
          | Rule left m right <- rules]
  Reverse rules -> lookupBlock 8
    [block ([U 1,cover m] ++ groups left ++ groups right
                          ++ [U (M.size m)] ++ map (U . gid) (M.elems m))
          | Rule left m right <- rules]
  Adjust shifts -> lookupBlock 1 [block ([U 2,cover shifts,U 3,U (M.size shifts)]
                                  ++ concat [[Signed x,Signed y] | (x,y) <- M.elems shifts])]
  MarkAttach parent ps cs ->
    let marks = block (U (M.size cs) : concat [[U 0,Link (anchor p)] | p <- M.elems cs])
        parents = block (offsetArray (map anchor (M.elems ps)))
     in lookupBlock (if parent == Base then 4 else 6)
        [block [U 1,cover cs,cover ps,U 1,Link marks,Link parents]]
  Connect exits entries ->
    let gs = M.keysSet exits <> M.keysSet entries
        pin g tbl = maybe (U 0) (Link . anchor) (M.lookup g tbl)
     in lookupBlock 3 [block ([U 1,Link (coverage gid gs),U (S.size gs)]
             ++ concat [[pin g entries,pin g exits] | g <- S.toAscList gs])]
  where
    cover :: M.Map Glyph a -> Field
    cover = Link . coverage gid . M.keysSet
    groups = offsetArray . map (coverage gid)
    anchor (x,y) = block [U 1,Signed x,Signed y]

layoutTables :: IR -> [(String,Block)]
layoutTables ir =
  [("GSUB",layout gid subs) | not (null subs)] ++
  [("GPOS",layout gid pos) | not (null pos)] ++
  [("GDEF",gdef) | not (M.null classes)]
  where
    gid = (glyphIds ir M.!)
    (subs,pos) = partition substitution (lookups ir)
    classify (MarkAttach mode parents children) =
      M.union (3 <$ children) ((if mode == Base then 1 else 3) <$ parents)
    classify _ = M.empty
    classes = M.unions (map classify pos)
    defs = block ([U 2,U (M.size classes)] ++ concat
          [[U (gid g),U (gid g),U v] | (g,v) <- sortOn (gid . fst) (M.toList classes)])
    gdef = block [U 1,U 0,Link defs,U 0,U 0,U 0]
