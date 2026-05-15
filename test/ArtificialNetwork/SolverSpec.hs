module ArtificialNetwork.SolverSpec (spec) where

import           Test.Hspec

import           ArtificialNetwork.Solver (solve)
import           ArtificialNetwork.Types

-- | The network used in the task description.
exampleNetwork :: Network
exampleNetwork =
  [ Insurer 1 50 []
  , Insurer 2 50 [LessThan 5]
  , Insurer 3 40 [DependsOn 1]
  , Insurer 4 30 [DependsOn 2, LessThan 5]
  , Insurer 5 10 [DependsOn 3, DependsOn 4]
  , Insurer 6 10 [DependsOn 3]
  ]

spec :: Spec
spec = describe "solve" $ do

  describe "examples from the task description" $ do
    it "input 3 → [1, 2]" $
      solve 3 exampleNetwork `shouldBe` [1, 2]

    it "input 6 → [1, 3, 6]" $
      solve 6 exampleNetwork `shouldBe` [1, 3, 6]

  describe "trivial cases" $ do
    it "an empty network has no solution" $
      solve 0 [] `shouldBe` []

    it "a single 100% insurer is its own solution" $
      solve 0 [Insurer 1 100 []] `shouldBe` [1]

    it "two insurers summing to 100% are picked" $
      solve 0 [Insurer 1 60 [], Insurer 2 40 []] `shouldBe` [1, 2]

    it "returns [] when no subset sums to 100" $
      solve 0 [Insurer 1 60 [], Insurer 2 30 []] `shouldBe` []

    it "returns [] when the only candidate is over 100" $
      solve 0 [Insurer 1 200 []] `shouldBe` []

  describe "input conditions" $ do
    it "satisfies a less-than condition" $
      solve 4 [Insurer 1 100 [LessThan 5]] `shouldBe` [1]

    it "fails a less-than condition" $
      solve 5 [Insurer 1 100 [LessThan 5]] `shouldBe` []

    it "satisfies a greater-than condition" $
      solve 11 [Insurer 1 100 [GreaterThan 10]] `shouldBe` [1]

    it "fails a greater-than condition" $
      solve 10 [Insurer 1 100 [GreaterThan 10]] `shouldBe` []

    it "satisfies an equals condition" $
      solve 5 [Insurer 1 100 [EqualsTo 5]] `shouldBe` [1]

    it "fails an equals condition" $
      solve 6 [Insurer 1 100 [EqualsTo 5]] `shouldBe` []

  describe "dependency conditions" $ do
    it "drops an insurer whose dependency is unavailable" $
      solve 10
        [ Insurer 1 50 [LessThan 5]
        , Insurer 2 50 [DependsOn 1]
        ]
        `shouldBe` []

    it "drops an insurer whose dependency is missing entirely" $
      solve 0 [Insurer 1 100 [DependsOn 99]] `shouldBe` []

    it "accepts a mutual dependency cycle when both fit" $
      solve 0
        [ Insurer 1 50 [DependsOn 2]
        , Insurer 2 50 [DependsOn 1]
        ]
        `shouldBe` [1, 2]

    it "prefers a smaller subset over a larger one" $
      solve 0
        [ Insurer 1 100 []
        , Insurer 2 60  []
        , Insurer 3 40  []
        ]
        `shouldBe` [1]

    it "picks a 3-insurer solution when no smaller one exists" $
      solve 0
        [ Insurer 1 40 []
        , Insurer 2 30 []
        , Insurer 3 30 []
        ]
        `shouldBe` [1, 2, 3]

  describe "0% insurers" $
    it "includes a 0% insurer when a dependency requires it" $
      solve 0
        [ Insurer 1 100 [DependsOn 2]
        , Insurer 2 0   []
        ]
        `shouldBe` [1, 2]
