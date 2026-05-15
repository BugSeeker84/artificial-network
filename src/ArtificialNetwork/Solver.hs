module ArtificialNetwork.Solver
  ( solve
  ) where

import           Data.List               (sort)
import qualified Data.Set                as Set

import           ArtificialNetwork.Types

-- | Given an input value and a network, return the IDs of a minimum-size
--   subset of insurers whose percentages sum to exactly @100@ and whose
--   conditions are all satisfied.  Returns @[]@ if no such subset exists.
--
--   The returned IDs are sorted ascending.
solve :: Int -> Network -> [InsurerId]
solve input network =
  case findMinimum available of
    Just ids -> ids
    Nothing  -> []
  where
    -- Pre-filter on conditions that depend only on the input: an insurer whose
    -- input-conditions are not satisfied can never be in a valid solution.
    -- Then iteratively drop any insurer whose @DependsOn@ targets have all
    -- been pruned away, since such an insurer can never be closed.
    available = pruneUnreachable (filter (inputConditionsMet input) network)

-- | Whether every condition that depends purely on the input is satisfied.
--   @DependsOn@ conditions are not evaluated here; they are handled later by
--   the closure check on a candidate subset.
inputConditionsMet :: Int -> Insurer -> Bool
inputConditionsMet input ins = all ok (conditions ins)
  where
    ok (LessThan    x) = input <  x
    ok (GreaterThan x) = input >  x
    ok (EqualsTo    x) = input == x
    ok (DependsOn   _) = True

-- | Repeatedly drop any insurer whose @DependsOn@ list references an
--   insurer that is no longer in the candidate set.  Such an insurer can
--   never participate in a closed subset, so removing it shrinks the search
--   space without affecting correctness.
pruneUnreachable :: [Insurer] -> [Insurer]
pruneUnreachable xs =
  let ids = Set.fromList (map insurerId xs)
      xs' = filter (all (`Set.member` ids) . dependencies) xs
  in if length xs' == length xs then xs else pruneUnreachable xs'

-- | Insurer IDs referenced from the @DependsOn@ conditions of a single insurer.
dependencies :: Insurer -> [InsurerId]
dependencies i = [d | DependsOn d <- conditions i]

--------------------------------------------------------------------------------
-- Search
--------------------------------------------------------------------------------

-- | Search for a minimum-size subset of @available@ summing to exactly @100@
--   that is closed under @DependsOn@.  Iterates over subset sizes from @1@
--   upwards and returns the first match.
findMinimum :: [Insurer] -> Maybe [InsurerId]
findMinimum available = go 1
  where
    n = length available

    go k
      | k > n = Nothing
      | otherwise =
          case search k 100 n available [] of
            Just chosen -> Just (sort (map insurerId chosen))
            Nothing     -> go (k + 1)

-- | DFS: build subsets of exactly @size@ insurers drawn from a left-to-right
--   pool, whose percentages sum to @target@ and which are closed.
--
--   The @poolLen@ argument is the (precomputed) length of the remaining pool,
--   used to prune branches where we no longer have enough insurers left to
--   reach @size@.
search
  :: Int        -- ^ Number of insurers still to choose
  -> Int        -- ^ Remaining percentage budget
  -> Int        -- ^ Length of the remaining pool (for pruning)
  -> [Insurer]  -- ^ Remaining pool, in fixed order
  -> [Insurer]  -- ^ Insurers chosen so far
  -> Maybe [Insurer]
search 0 0 _ _ acc
  | isClosed acc = Just acc
  | otherwise    = Nothing
search 0 _ _ _ _ = Nothing
search size target poolLen pool acc
  | poolLen < size = Nothing
  | otherwise = case pool of
      []     -> Nothing
      (i:rs) ->
        let skip = search size target (poolLen - 1) rs acc
        in if percent i > target
             then skip  -- including i would overshoot
             else case search (size - 1) (target - percent i)
                              (poolLen - 1) rs (i : acc) of
                    Just s  -> Just s
                    Nothing -> skip

-- | A subset is closed when every insurer's @DependsOn@ targets are also in
--   the subset.
isClosed :: [Insurer] -> Bool
isClosed subset = all hasAllDeps subset
  where
    ids = Set.fromList (map insurerId subset)
    hasAllDeps i = all (`Set.member` ids) (dependencies i)
