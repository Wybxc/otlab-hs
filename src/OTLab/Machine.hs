{-# LANGUAGE BangPatterns #-}
-- | Independent lookup interpreter. Its zipper explicitly distinguishes
-- already-written text from unread text, unlike the source snapshot semantics.
module OTLab.Machine where

import Data.List (mapAccumL)
import qualified Data.Map.Strict as M
import Data.Maybe (mapMaybe)
import qualified Data.Set as S
import OTLab.Types (Ink(..),ink)
import OTLab.Lookup

data Cell = Cell { owner :: !Int, tag :: !Glyph, xPos :: !Int, yPos :: !Int, adv :: !Int }
  deriving (Eq, Show)
type Buffer = [Cell]
data Work = Work
  { sizeIn :: !Int, cursors :: !Int, covered :: !Int, hits :: !Int
  , rejects :: !Int, passedReads :: !Int, failedReads :: !Int
  , boundaries :: !Int, switches :: !Int, helpers :: !Int
  , writes :: !Int, added :: !Int, removed :: !Int, travel :: !Int
  } deriving (Eq,Show)

start :: Buffer -> Work
start xs = Work (length xs) 0 0 0 0 0 0 0 0 0 0 0 0 0

inputBuffer :: M.Map Char Glyph -> String -> Either String Buffer
inputBuffer alphabet t
  | null t = Left "empty input"
  | otherwise = traverse get (zip [0..] t)
  where get (i,c) = case M.lookup c alphabet of
          Nothing -> Left ("outside input domain: " ++ show c)
          Just g -> Right (Cell i g 0 0 0)

loadWidths :: M.Map Glyph Metric -> Buffer -> Buffer
loadWidths ms = map (\c -> c {adv=width (ms M.! tag c)})

snapshots :: IR -> String -> Either String [(Buffer,Maybe Work)]
snapshots ir text = do
  validate ir
  input <- inputBuffer (cmap ir) text
  let (subs,pos) = span substitution (lookups ir)
      advanceOne xs op = let (ys,w) = execute op xs in (ys,(ys,Just w))
      (out,passes) = mapAccumL advanceOne input subs
      withWidths = loadWidths (metrics ir) out
  pure ([(input,Nothing)] ++ passes ++ [(withWidths,Nothing)] ++ snd (mapAccumL advanceOne withWidths pos))

runIR :: IR -> String -> Either String Buffer
runIR ir text = fst . last <$> snapshots ir text

visible :: IR -> Buffer -> [(Int,Ink)]
visible ir = mapMaybe draw
  where
    draw c = do
      code <- outline (metrics ir M.! tag c)
      pure (owner c,(ink code){dx=xPos c,dy=yPos c,advance=adv c})

-- The integer is the number of *actual* reads. Missing neighbours fail
-- at the boundary without counting a nonexistent read.
data Failure = No !Int !Bool

probe :: Int -> [Group] -> Buffer -> Either Failure Int
probe n [] _ = Right n
probe n _ [] = Left (No n True)
probe n (set:sets) (c:more)
  | S.member (tag c) set = probe (n+1) sets more
  | otherwise = Left (No (n+1) False)

type Attempt = Buffer -> Buffer -> Either Failure (Int,Buffer,Buffer,Int)
-- result = reads, emitted prefix (in traversal order), remaining input, helper count

-- Split the candidate list by the first covered letter once. Within one
-- letter its priority is exactly the input order.
rules :: Lookup -> [(Group,Attempt)]
rules op = case op of
  Single f -> [context False False (Rule [] f [])]
  Chain rs -> map (context False True) rs
  Reverse rs -> map (context True False) rs
  Expand f -> [(M.keysSet f,\_ rest -> case rest of
    c:cs -> Right (0,[c {tag=g} | g <- f M.! tag c],cs,0)
    [] -> Left (No 0 True))]
  Ligate entries -> [(S.singleton g,consume (map S.singleton more)
                         (map (\c -> c {tag=out}) . take 1) 0) | (g:more,out) <- entries]
  Capture ps -> [(M.keysSet first,consume (map M.keysSet more)
                 (zipWith (\m c -> c {tag=m M.! tag c}) pat) (length pat))
                | pat@(first:more) <- ps]
  _ -> []
  where
    context rev nested (Rule back f front) = (M.keysSet f,attempt)
      where
        attempt past (c:cs) =
          let (left,right) = if rev then (cs,past) else (past,cs)
           in case probe 0 front right of
                Right n -> case probe n back left of
                  Right k -> Right (k,[c {tag=f M.! tag c}],cs,fromEnum nested)
                  Left failure -> Left failure
                Left failure -> Left failure
        attempt _ [] = Left (No 0 True)
    consume groups emit count _ rest = case probe 0 groups (drop 1 rest) of
      Right n -> let (chunk,remaining) = splitAt (1+length groups) rest
                in Right (n,emit chunk,remaining,count)
      Left failure -> Left failure

-- Most scan rules share their entire centre coverage. Share a single
-- ordered list in that case instead of indexing every rule under every
-- physical variant. Nonuniform rewrites still have an ordinary index.
dispatch :: Lookup -> Glyph -> [(Int,Attempt)]
dispatch op = case rules op of
  [] -> const []
  allRules@((first,_):rest)
    | all ((==first) . fst) rest ->
        let actions = zip [0..] (map snd allRules)
         in \g -> if S.member g first then actions else []
    | otherwise ->
        let index = fmap reverse $ M.fromListWith (++)
              [(g,[(i,try)]) | (i,(group,try)) <- zip [0..] allRules, g <- S.toList group]
         in \g -> M.findWithDefault [] g index

execute :: Lookup -> Buffer -> (Buffer, Work)
execute (Adjust offsets) xs =
  let update w c = case M.lookup (tag c) offsets of
        Nothing -> (w,c)
        Just (x,y) -> (w {covered=covered w+1,hits=hits w+1,writes=writes w+1},
                       c {xPos=xPos c+x,yPos=yPos c+y})
      (total,ys) = mapAccumL update (start xs) xs
   in (ys,total {cursors=sizeIn total})
execute (Connect exits entries) xs = link (start xs) xs
  where
    link w (c:n:cs) =
      let (a,b,w') = case (M.lookup (tag c) exits,M.lookup (tag n) entries) of
            (Just (u,v),Just (_,y)) ->
              (c {adv=u},n {yPos=yPos c+v-y},w {hits=hits w+1,passedReads=passedReads w+1})
            _ -> (c,n,w)
          (rest,done) = link w' (b:cs)
       in (a:rest,done)
    link w end = (end,w {cursors=sizeIn w,covered=sizeIn w,writes=hits w})
execute (MarkAttach mode parents children) xs = (ys,total {cursors=sizeIn total})
  where
    ((_,_,_,total),ys) = mapAccumL place (0,Nothing,Nothing,start xs) xs
    place (pen,base,prev,w) c = case M.lookup (tag c) children of
      Nothing -> let candidate = Just (pen,c,1) in ((pen+adv c,candidate,candidate,w),c)
      Just (u,v) ->
        let parent = if mode == Base then base else prev
            attach (p,q,k) = do
              (x,y) <- M.lookup (tag q) parents
              pure (c {xPos=p+xPos q+x-u-pen,yPos=yPos q+y-v},k)
            (new,ok,dist) = case parent >>= attach of
              Just (d,k) -> (d,1,k)
              Nothing -> (c,0,0)
            w' = w {covered=covered w+1,hits=hits w+ok,travel=travel w+dist,
                    writes=writes w+ok,rejects=rejects w+1-ok}
            next = fmap (\(p,q,k) -> (p,q,k+1)) base
         in ((pen+adv c,next,Just (pen,new,1),w'),new)
execute op xs = walk (start xs) (-1) [] (if rev then reverse xs else xs)
  where
    rev = case op of Reverse{} -> True; _ -> False
    findRules = dispatch op
    walk !w !_ past [] = (if rev then past else reverse past,w)
    walk !w !lastHit past todo@(c:more) =
      let candidates = findRules (tag c)
          attempt !v [] = walk v lastHit (c:past) more
          attempt !v ((i,match):other) = case match past todo of
            Left (No n edge) -> attempt (v {rejects=rejects v+1,failedReads=failedReads v+n,
                                             boundaries=boundaries v + fromEnum edge}) other
            Right (n,out,rest,k) ->
              let delta = case op of
                    Expand{} -> length out-1
                    Ligate{} -> -n
                    _ -> 0
                  v' = v {hits=hits v+1,passedReads=passedReads v+n,helpers=helpers v+k,
                          switches=switches v + fromEnum (lastHit >= 0 && lastHit /= i),
                          writes=writes v+length out,added=added v+max 0 delta,
                          removed=removed v+max 0 (-delta)}
               in walk v' i (reverse out ++ past) rest
       in attempt (w {cursors=cursors w+1,covered=covered w+fromEnum (not (null candidates))}) candidates
