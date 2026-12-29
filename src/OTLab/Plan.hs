{-# LANGUAGE GADTs, DataKinds, ScopedTypeVariables, LambdaCase #-}
-- | Realize one schedule as label tables. Fresh names are for logical rows;
-- physical glyph selection is deliberately postponed until cover generation.
module OTLab.Plan (plan) where

import Control.Monad (foldM, forM, unless, when)
import Control.Monad.State.Strict (StateT, get, put, runStateT, lift)
import qualified Data.IntMap.Strict as I
import qualified Data.IntSet as S
import Data.List (intercalate,nubBy)
import qualified Data.Map.Strict as M
import Data.Maybe (isJust)
import OTLab.Graph
import OTLab.Language
import OTLab.Types
import qualified OTLab.Primitive as P
import OTLab.Schedule
import OTLab.Table

type Labels = I.IntMap Row
data Builder = Builder !Int [P.Stage]
type BuildPlan = StateT Builder Check

reserve :: Int -> BuildPlan Int
reserve n = do
  Builder next acc <- get
  put (Builder (next+n) acc)
  pure next

push :: [Id] -> [Id] -> String -> P.Primitive -> BuildPlan ()
push nodes live title p = do
  Builder next acc <- get
  put (Builder next (P.Stage nodes live title p:acc))

batchStage :: Batch s -> String -> P.Primitive -> BuildPlan ()
batchStage batch = push (map nid (stateful batch ++ points batch)) (S.toList (retained batch))

plan :: Limits -> Policy -> TypedGraph s -> Check P.Plan
plan lim policy graph = do
  (i,chars) <- inputInfo graph
  batches <- schedule policy graph
  case batches of
    [] -> Left "no input"
    begin:rest -> do
      let cmap = M.fromList (zip chars [1..])
          scene@(Scene body _) = sceneOf graph
      initialRows <- traverse (project begin . I.singleton i . Box) (I.fromList (zip [1..] chars))
      (art,Builder _ rev) <- flip runStateT (Builder (1+length chars) []) $ do
        final <- case body of
          Fragments x -> case I.lookup (nodeId x) (nodesOf graph) of
            Just (Node _ (Replace own ps _)) -> patterns cmap (nodeId x) own (rankPatterns ps)
            _ -> lift (Left "invalid fragment root")
          _ -> foldM (realize lim) initialRows rest >>= finish lim scene
        layout final
        pure final
      pure (P.Plan cmap (i : map nid (points begin)) (reverse rev) art)

makeRows :: Ord q => Limits -> Labels -> Direction -> Int -> q
         -> (q -> Row -> Maybe Row -> Check (q,Row)) -> BuildPlan (P.Machine,Labels)
makeRows lim labels dir look q f = do
  base <- reserve 0
  let view = if look == 0 then P.None else P.ReadAt look
  (m,out) <- lift $ make lim base dir view (I.keys labels) q $ \s g other ->
    f s (labels I.! g) (fmap (labels I.!) other)
  _ <- reserve (I.size out)
  pure (m,out)

realize :: Limits -> Labels -> Batch s -> BuildPlan Labels
realize lim labels batch = case stateful batch of
  [Node ref (Shift k fill x)] -> do
    when (k > 1024) (lift (Left "direct shift exceeds the prototype context limit (1024)"))
    (m,out) <- makeRows lim labels Backward k () $ \_ row earlier -> do
      v <- maybe (pure fill) (`getValue` x) earlier
      ((),) <$> project batch (I.insert (nodeId ref) (Box v) row)
    batchStage batch ("shift " ++ show k) (P.Local m)
    pure out
  [Node ref (Local f x)] ->
    window lim labels batch (nodeId ref) f x
  group -> do
    start <- lift (traverse initial group)
    dir <- case group of
      n:_ | Just d <- flow n -> pure d
      _ -> lift (Left "no traversal for this stage")
    (m,out) <- makeRows lim labels dir 0 start $ \s row _ -> runBatch batch s row
    batchStage batch (intercalate " + " [opName op | Node _ op <- group]) (P.Scan m)
    pure out

-- Eliminate a side only after checking *every* finite input class, including
-- the missing-neighbor case. Two-sided windows use a left-state + preview.
window :: forall s k a b. (Value a, Value b) => Limits -> Labels -> Batch s -> Id
       -> (Maybe a -> a -> Maybe a -> b) -> Expr s k a -> BuildPlan Labels
window lim labels batch dest f x
  | shapeOf x == Selected = selected
  | otherwise = do
    let n = I.size labels
    when (n*(n+1)*(n+1) > 4 * maxCells lim) (lift (Left "local domain too large"))
    cs <- lift (mapM (`getValue` x) (I.elems labels))
    let side = Nothing : map Just cs
        noLeft  = and [f l c r == f Nothing c r | c <- cs, r <- side, l <- side]
        noRight = and [f l c r == f l c Nothing | c <- cs, l <- side, r <- side]
        dist = if noRight && noLeft then 0 else 1
        dir = if noRight && not noLeft then Backward else Forward
        carry = not noLeft && not noRight
    (m,out) <- makeRows lim labels dir dist Nothing $ \prior row other -> do
      c <- getValue row x
      neighbor <- traverse (`getValue` x) other
      let value = if dir == Forward then f prior c neighbor else f neighbor c Nothing
      projected <- project batch (I.insert dest (Box value) row)
      pure (if carry then Just c else Nothing,projected)
    batchStage batch "snapshot window" (P.Local m)
    pure out
  where
    -- A selected subsequence has logical neighbours across arbitrary gaps.
    selected = do
      (l,before) <- makeRows lim labels Forward 0 Missing $ \prev row _ -> do
        now <- getBox row x
        pure (if now == Missing then prev else now,I.insert (-1) prev row)
      push [] (I.keys (snd (I.findMin labels))) "remember selected left" (P.Scan l)
      (r,out) <- makeRows lim before Backward 0 Missing $ \next row _ -> do
        current <- getBox row x
        (q,v) <- if current == Missing then pure (next,Missing) else do
          let opt Missing = pure Nothing
              opt t = Just <$> unbox t
          y <- f <$> opt (row I.! (-1)) <*> unbox current <*> opt next
          pure (current,Box y)
        (q,) <$> project batch (I.insert dest v row)
      batchStage batch "selected window" (P.Scan r)
      pure out

-- Materialization is independent of the producer of each root. All tails
-- become valid together at the last position, even for a one-item input.
finish :: Limits -> Scene s -> Labels -> BuildPlan (I.IntMap (Maybe Ink))
finish lim (Scene body ts) labels = do
  chunks <- lift (traverse packet labels)
  withTails <- if null ts then pure chunks else do
    when (2 * I.size labels > maxCells lim) (lift (Left "end test exceeds the transition limit"))
    lastPackets <- lift (I.traverseWithKey (\g row ->
      (chunks I.! g ++) <$> mapM (getValue row) ts) labels)
    let unique = M.keys (M.fromList [(v,()) | v <- I.elems chunks])
    base <- reserve (length unique)
    let slots = M.fromList (zip unique [base..])
        ids = I.keys labels
        tab = M.fromList [((g,other),(0,if isJust other then slots M.! (chunks I.! g) else g))
                         | g <- ids, other <- Nothing : map Just (P.representatives P.HasNext ids)]
    push [] [] "retain tails only at the end" (P.Local (P.Machine Forward P.HasNext ids (I.singleton 0 tab)))
    pure (I.union lastPackets (I.fromList [(i,v) | (v,i) <- M.toList slots]))
  unpack withTails
  where
    packet row = case body of
      NoBody -> pure []
      Single x -> (:[]) <$> getValue row x
      Several x -> do
        v <- getValue row x
        when (null v) (Left "each body position needs at least one Ink")
        pure v
      Visible x -> do
        val <- getBox row x
        if val == Missing then pure [] else (:[]) <$> unbox val
      Fragments{} -> Left "fragments require pattern lowering"

unpack :: I.IntMap [Ink] -> BuildPlan (I.IntMap (Maybe Ink))
unpack outputs = do
  let small = I.mapMaybe (\case [] -> Just Nothing; [x] -> Just (Just x); _ -> Nothing) outputs
      many = I.filter ((>1) . length) outputs
      inks = M.keys (M.fromList [(v,()) | chunk <- I.elems many, v <- chunk])
  start <- reserve (length inks)
  let tags = M.fromList (zip inks [start..])
  unless (I.null many) $
    push [] [] "expand owned fragments" (P.Rewrite (P.Unpack (fmap (map (tags M.!)) many)))
  pure (I.union small (I.fromList [(i,Just v) | (v,i) <- M.toList tags]))

patterns :: M.Map Char P.Label -> Id -> Ownership -> [Pattern] -> BuildPlan (I.IntMap (Maybe Ink))
patterns cmap dest own ps = do
  let pieces = M.keys (M.fromList [(f c,()) | Pattern cs <- ps, Column chars f <- cs,
                                                  c <- chars, not (null (f c))])
  start <- reserve (length pieces)
  let tags = M.fromList (zip pieces [start..])
      tag (Column chars f) = I.fromList [(cmap M.! c,tags M.! f c) | c <- chars]
      tagOutput = [(v,map glyph word) | (word,v) <- M.toList tags]
      passthrough = [(v,[glyph c]) | (c,v) <- M.toList cmap]
  case own of
    First -> do
      words' <- forM ps $ \(Pattern cs) -> case cs of
        Column (c:_) f : _ -> pure ([cmap M.! a | Column [a] _ <- cs],tags M.! f c)
        _ -> lift (Left "empty literal rule")
      let multi = nubBy (\a b -> fst a == fst b) (filter ((>1) . length . fst) words')
          single = I.fromListWith (flip const) [(g,y) | ([g],y) <- words']
      unless (null multi) (push [dest] [dest] "longest literal" (P.Rewrite (P.Contract multi)))
      unless (I.null single) $ do
        -- Previously consumed words carry fresh tags. The fallback is
        -- total on its physical input and never re-consumes these tags.
        let ids = M.elems cmap ++ M.elems tags
            tab = M.fromList [((g,Nothing),(0,I.findWithDefault g g single)) | g <- ids]
        push [dest] [dest] "unconsumed literals" (P.Local (P.Machine Forward P.None ids (I.singleton 0 tab)))
    PerColumn ->
      push [dest] [dest] "ordered capture" (P.Rewrite (P.Capture [map tag cs | Pattern cs <- ps]))
  unpack (I.fromList (passthrough ++ tagOutput))

layout :: I.IntMap (Maybe Ink) -> BuildPlan ()
layout art = do
  let visible = I.mapMaybe id art
      widths = fmap (maybe 0 advance) art
      offsets = I.filter (/=(0,0)) (fmap (\a -> (dx a,dy a)) visible)
      entries = I.mapMaybe incoming visible
      exits = I.mapMaybe outgoing visible
      marks = I.intersection exits entries
      bases = I.difference exits entries
  unless (all (\n -> n >= 0 && n <= 65535) widths) (lift (Left "advance outside unsigned 16-bit range"))
  push [] [] "static widths" (P.Advance widths)
  unless (I.null offsets) (push [] [] "ink placement" (P.Offset offsets))
  unless (I.null entries) $ do
    unless (I.size art == I.size exits && I.null offsets) $
      lift (Left "anchor chains require consecutive glyphs with exits and no other offsets")
    if all (==0) (I.intersection widths entries)
      then push [] [] "base and mark anchors" (P.Attach (P.Marks bases marks entries))
      else do
        unless (I.size entries == I.size art && all ((==0) . fst) entries) $
          lift (Left "cursive connection requires an entry with x=0 on each glyph")
        -- Cursive positioning replaces the first glyph's advance with its
        -- exit x. A terminal glyph keeps its static width. A forward window
        -- supplies a proof of which labels may occur before the end.
        Builder _ built <- get
        let previous = dropWhile static built
            static (P.Stage _ _ _ P.Advance{}) = True
            static _ = False
            nonterminal = case previous of
              (P.Stage _ _ _ op):_ | Just m <- P.machine op,
                  P.direction m == Forward, P.distance m == 1 ->
                S.fromList [g | row <- I.elems (P.rows m), ((_,Just _),(_,g)) <- M.toList row]
              _ -> I.keysSet art
            compatible g = fmap fst (I.lookup g exits) == I.lookup g widths
        unless (all compatible (S.toList nonterminal)) $
          lift (Left "a non-final cursive glyph must advance to its exit x")
        push [] [] "entry/exit connection" (P.Attach (P.Cursive exits entries))
