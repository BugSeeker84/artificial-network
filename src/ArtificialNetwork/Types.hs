module ArtificialNetwork.Types
  ( InsurerId
  , Percent
  , Network
  , Insurer (..)
  , Condition (..)
  ) where

type InsurerId = Int
type Percent   = Int

-- | A network is an ordered list of insurer definitions, as it appears in the
--   source file.  Order is preserved purely for stable output when multiple
--   minimum-size solutions exist.
type Network = [Insurer]

data Insurer = Insurer
  { insurerId  :: !InsurerId
  , percent    :: !Percent
  , conditions :: ![Condition]
  } deriving (Eq, Show)

data Condition
  = LessThan    !Int
  | GreaterThan !Int
  | EqualsTo    !Int
  | DependsOn   !InsurerId
  deriving (Eq, Show)
