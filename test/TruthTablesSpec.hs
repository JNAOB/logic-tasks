module TruthTablesSpec where

import Test.Hspec (Spec, describe, it, shouldBe)
import TruthTables
import Formula.Types (TruthValue (TruthValue))
import TestHelpers (doesNotRefuse)
import Data.Text (pack)
import Trees.Types (SynTree (..))
import Control.OutputCapable.Blocks (LangM')

zero, one :: Maybe TruthValue
zero = Just (TruthValue False)
one  = Just (TruthValue True)

doesNotRefuseCheck :: LangM' Maybe a -> Bool
doesNotRefuseCheck = doesNotRefuse

spec :: Spec
spec = do
  describe "printAllocation" $ do
    it "prints an empty allocation" $
      printAllocation [] `shouldBe` ""

    it "prints a true value" $
      printAllocation [('A', True)] `shouldBe` "A=1"

    it "prints a false value" $
      printAllocation [('A', False)] `shouldBe` "A=0"

    it "prints multiple values" $
      printAllocation [('A', True), ('B', False), ('C', True)]
        `shouldBe` "A=1, B=0, C=1"

    it "preserves the order of the allocation" $
      printAllocation [('B', True), ('A', False)]
        `shouldBe` "B=1, A=0"

  describe "startingTable" $ do
    it "generates a table for one atomic formula" $
      toStartingTable 1 `shouldBe`
        [[zero, one]]

    it "generates a table for two atomic formulas" $
      toStartingTable 2 `shouldBe`
        [ [zero, zero, one, one]
        , [zero, one, zero, one]
        ]

    it "generates a table for three atomic formulas" $
      toStartingTable 3 `shouldBe`
        [ [zero, zero, zero, zero, one, one, one, one]
        , [zero, zero, one, one, zero, zero, one, one]
        , [zero, one, zero, one, zero, one, zero, one]
        ]

    it "generates eight rows for three atomic formulas" $
      map length (toStartingTable 3) `shouldBe` [8, 8, 8]

    it "generates four columns for four atomic formulas" $
      length (toStartingTable 4) `shouldBe` 4

  describe "correctColumn" $ do
    it "accepts a correct column" $
      correctColumn
        (Leaf 'A', [zero, zero, one, one])
        (toStartingTable 2)
        `shouldBe` True

    it "accepts a correct column with explicit atomic order" $
      correctColumn'
        ['B', 'A']
        (Leaf 'B', [zero, zero, one, one])
        (toStartingTable 2)
        `shouldBe` True

    it "rejects an incorrect column" $
      correctColumn
        (Leaf 'A', [zero, one, one, one])
        (toStartingTable 2)
        `shouldBe` False

    it "accepts another correct atomic column" $
      correctColumn
        (Leaf 'B', [zero, one, zero, one])
        (toStartingTable 2)
        `shouldBe` True

    it "accepts a partially filled correct column" $
      correctColumn
        (Leaf 'A', [zero, Nothing, one, Nothing])
        (toStartingTable 2)
        `shouldBe` True

    it "rejects a partially filled incorrect column" $
      correctColumn
        (Leaf 'A', [one, Nothing, one, Nothing])
        (toStartingTable 2)
        `shouldBe` False

    it "accepts an empty column" $
      correctColumn
        (Leaf 'A', replicate 4 Nothing)
        (toStartingTable 2)
        `shouldBe` True

    it "accepts a correct column with reversed atomic order" $
      correctColumn'
        ['B', 'A']
        (Leaf 'A', [zero, one, zero, one])
        (toStartingTable 2)
        `shouldBe` True

    it "rejects an incorrect column with explicit atomic order" $
      correctColumn'
        ['B', 'A']
        (Leaf 'B', [zero, one, zero, one])
        (toStartingTable 2)
        `shouldBe` False

    it "accepts non-consecutive atomic formulas" $
      correctColumn'
        ['A', 'C']
        (Leaf 'C', [zero, one, zero, one])
        (toStartingTable 2)
        `shouldBe` True

  describe "isSubFormula" $ do
    it "recognizes a formula as a subformula of itself" $
      isSubFormula (Leaf 'A') (Leaf 'A')
        `shouldBe` True

    it "rejects an unrelated atomic formula" $
      isSubFormula (Leaf 'A') (Leaf 'B')
        `shouldBe` False

  describe "noDuplicateColumns" $ do
    it "accepts distinct additional columns" $
      noDuplicateColumns "AB"
        [Leaf 'C', Leaf 'D']
        `shouldBe` True

    it "rejects duplicate additional columns" $
      noDuplicateColumns "AB"
        [Leaf 'C', Leaf 'C']
        `shouldBe` False

    it "rejects an already existing atomic column" $
      noDuplicateColumns "AB"
        [Leaf 'A']
        `shouldBe` False

    it "accepts an empty list of additional columns" $
      noDuplicateColumns "AB" []
        `shouldBe` True

    it "accepts a single new column" $
      noDuplicateColumns "AB"
        [Leaf 'C']
        `shouldBe` True

  describe "checkTruthTable" $ do
    it "accepts a correctly ordered truth table" $ do
      let table = toStartingTable 3
      doesNotRefuseCheck (checkTruthTable table table)
      `shouldBe` True

    it "rejects a truth table with duplicate allocations" $ do
      let table = toStartingTable 3
          duplicateTable = map (take 8 . concatMap (replicate 2)) table
      doesNotRefuseCheck (checkTruthTable duplicateTable table)
      `shouldBe` False

    it "rejects a truth table with inverted atomic columns" $ do
      let table = toStartingTable 3
      doesNotRefuseCheck (checkTruthTable (map reverse table) table)
      `shouldBe` False

  describe "findContradictions" $ do
    let allocation = [('A', True)]
        identified = ['A']
        hints = [pack "Example hint"]

    it "does not refuse if there are no contradictions" $ do
      doesNotRefuseCheck
        (findContradictions True allocation
          [Leaf 'A'] [Leaf 'A'] identified hints)
        `shouldBe` True

    it "refuses if a submitted formula contradicts the allocation" $ do
      doesNotRefuseCheck
        (findContradictions True allocation
          [Not (Leaf 'A')] [Leaf 'A'] identified hints)
        `shouldBe` False

    it "refuses if a hint contradicts the allocation" $ do
      doesNotRefuseCheck
        (findContradictions True allocation
          [Leaf 'A'] [Not (Leaf 'A')] identified hints)
        `shouldBe` False

    it "does not refuse a contradiction in a submitted formula if refusal is disabled" $ do
      doesNotRefuseCheck
        (findContradictions False allocation
          [Not (Leaf 'A')] [Leaf 'A'] identified hints)
        `shouldBe` True

    it "does not refuse a contradiction in a hint if refusal is disabled" $ do
      doesNotRefuseCheck
        (findContradictions False allocation
          [Leaf 'A'] [Not (Leaf 'A')] identified hints)
        `shouldBe` True
