module ArtificialNetwork.ParserSpec (spec) where

import           Test.Hspec

import           ArtificialNetwork.Parser (parseNetwork)
import           ArtificialNetwork.Types

spec :: Spec
spec = describe "parseNetwork" $ do

  it "parses a single unconditional insurer" $
    parseNetwork "I1: 50%"
      `shouldBe` Right [Insurer 1 50 []]

  it "parses a less-than condition" $
    parseNetwork "I2: 50% if <5"
      `shouldBe` Right [Insurer 2 50 [LessThan 5]]

  it "parses a greater-than condition" $
    parseNetwork "I7: 20% if >10"
      `shouldBe` Right [Insurer 7 20 [GreaterThan 10]]

  it "parses an equals condition" $
    parseNetwork "I8: 25% if =3"
      `shouldBe` Right [Insurer 8 25 [EqualsTo 3]]

  it "parses an insurer dependency" $
    parseNetwork "I3: 40% if I1"
      `shouldBe` Right [Insurer 3 40 [DependsOn 1]]

  it "parses multiple conditions joined by 'and'" $
    parseNetwork "I4: 30% if I2 and <5"
      `shouldBe` Right [Insurer 4 30 [DependsOn 2, LessThan 5]]

  it "parses three conditions joined by 'and'" $
    parseNetwork "I5: 10% if I3 and I4 and >0"
      `shouldBe` Right [Insurer 5 10 [DependsOn 3, DependsOn 4, GreaterThan 0]]

  it "parses several lines" $
    parseNetwork "I1: 50%\nI2: 50% if <5"
      `shouldBe` Right
        [ Insurer 1 50 []
        , Insurer 2 50 [LessThan 5]
        ]

  it "tolerates a trailing newline" $
    parseNetwork "I1: 50%\n"
      `shouldBe` Right [Insurer 1 50 []]

  it "tolerates blank lines between definitions" $
    parseNetwork "I1: 50%\n\n   \nI2: 30%\n"
      `shouldBe` Right [Insurer 1 50 [], Insurer 2 30 []]

  it "tolerates extra horizontal whitespace inside a line" $
    parseNetwork "I1   :   50%   if   I2  and  <5"
      `shouldBe` Right [Insurer 1 50 [DependsOn 2, LessThan 5]]

  it "parses the example network from the task description" $
    parseNetwork example `shouldBe` Right
      [ Insurer 1 50 []
      , Insurer 2 50 [LessThan 5]
      , Insurer 3 40 [DependsOn 1]
      , Insurer 4 30 [DependsOn 2, LessThan 5]
      , Insurer 5 10 [DependsOn 3, DependsOn 4]
      , Insurer 6 10 [DependsOn 3]
      ]

  it "rejects a line missing its colon" $
    parseNetwork "I1 50%" `shouldSatisfy` isLeft

  it "rejects a missing percent sign" $
    parseNetwork "I1: 50" `shouldSatisfy` isLeft

  it "rejects a missing percent value" $
    parseNetwork "I1: %" `shouldSatisfy` isLeft

  it "rejects a missing insurer prefix" $
    parseNetwork "1: 50%" `shouldSatisfy` isLeft

  it "rejects 'if' with no conditions" $
    parseNetwork "I1: 50% if" `shouldSatisfy` isLeft

  it "rejects a trailing 'and'" $
    parseNetwork "I1: 50% if I2 and" `shouldSatisfy` isLeft

example :: String
example = unlines
  [ "I1: 50%"
  , "I2: 50% if <5"
  , "I3: 40% if I1"
  , "I4: 30% if I2 and <5"
  , "I5: 10% if I3 and I4"
  , "I6: 10% if I3"
  ]

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _        = False
