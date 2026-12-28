{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE FlexibleContexts #-}

module TruthTables where
import Formula.Types (TruthValue (TruthValue, truth), ToSAT (convert))
import Data.Char (digitToInt)
import Data.List (transpose, isInfixOf, intercalate, delete)
import Numeric (showBin)
import Control.OutputCapable.Blocks
import Control.Monad (when)
import Data.List.Extra (nubOrd)
import Trees.Types (SynTree (Leaf), BinOp)
import Trees.Formula ()
import Data.Text (Text, unpack)
import Data.Maybe (fromJust)
import LogicTasks.Formula (evaluate)
import Trees.Print (simplestDisplay)
import qualified SAT.MiniSat as Sat
import Data.Map (fromList)
import Data.Foldable (toList)

printAllocation :: [(Char,Bool)] -> String
printAllocation =
  intercalate ", " . map (\(a,b) ->
    [a] ++ "=" ++ show (if b then (1 :: Int) else (0 :: Int)))

toStartingTable :: Int -> [[Maybe TruthValue]]
toStartingTable staticColumns = map (Just . TruthValue . toEnum . digitToInt) <$>
    transpose (pad . (`showBin` "") <$> [0..rows -1])
  where
    rows :: Int
    rows = 2 ^ staticColumns
    pad s = replicate (staticColumns - length s) '0' ++ s

checkTruthTable :: OutputCapable m => [[Maybe TruthValue]] -> [[Maybe TruthValue]] -> LangM m
checkTruthTable atomicColumns expectedTable = do
  when (nubOrd atomicRows /= atomicRows) $
    refuse $ indent $ text $
      "Mindestens eine Belegung kommt in der Wahrheitstafel mehrfach vor. " ++
      "Es müssen alle Belegungen genau einmal vorkommen."

  when (atomicColumns == map reverse expectedTable) $
    refuse $ indent $ text $
      "Die Spalten der atomaren Formeln sind invertiert. " ++
      "Bitte legen Sie die Tafel so an wie in der Vorlesung vorgegeben."
  pure ()
  where
    atomicRows =
      filter (notElem Nothing) $ transpose atomicColumns

feedbackCompareSelection :: OutputCapable m => [(Char, Bool)] -> SynTree BinOp Char -> LangM m
feedbackCompareSelection allocation wrong = do
  indent $ text $
    "Widerspruch gefunden: Die zu der getroffenen Personenauswahl gehörende Belegung ist " ++
    printAllocation allocation ++ "." ++
    " Jedoch wertet die angegebene Teilformel " ++
    simplestDisplay wrong ++
    " unter dieser Belegung zu 0 (falsch) aus."

feedbackCompareHints :: (OutputCapable m, Show a) => Text -> [a] -> LangM m
feedbackCompareHints unmatchedHint identified = do
  indent $ text $
    "Widerspruch gefunden. " ++
    selectionDisplay ++
    " Das passt jedoch nicht zu dem folgenden Hinweis: " ++
    unpack unmatchedHint
  where
    selectionDisplay = if null identified
      then
        "Es ist niemand ausgewählt."
      else
        "Die ausgewählten Personen sind: " ++
        show identified ++ "."

findContradictions
  :: (OutputCapable m, Show a)
  => Bool
  -> [(Char, Bool)]
  -> [SynTree BinOp Char]
  -> [SynTree BinOp Char]
  -> [a]
  -> [Text]
  -> LangM m
findContradictions refusal allocation submittedTrees formulaParts identified hints = do
  let evaluated      = not . fromJust . evaluate allocation
      wrong          = [formula | formula <- submittedTrees, evaluated formula]
  case wrong of
    person:_ -> mode $ feedbackCompareSelection allocation person
    [] -> pure ()
  let unmatchedHints = [hint | (formula, hint) <- zip formulaParts hints, evaluated formula]
  case unmatchedHints of
    hint:_ -> mode $ feedbackCompareHints hint identified
    [] -> pure ()
  pure ()
  where
    mode = if refusal then refuse else id

correctColumn :: (SynTree BinOp Char,[Maybe TruthValue]) -> [[Maybe TruthValue]] -> Bool
correctColumn = correctColumn' ['A'..'Z']

correctColumn' :: [Char]-> (SynTree BinOp Char,[Maybe TruthValue]) -> [[Maybe TruthValue]] -> Bool
correctColumn' atomicOrder (f,bs) startingTable = all lookFor allocationsAndValues
  where
    ones = Sat.solve_all $ convert f
    allocations = filter ((`elem` atoms) . fst) <$>
      map (zip atomicOrder . map (truth . fromJust)) (transpose startingTable)
    allocationsAndValues = [(truth a,b) | (Just a,b) <- zip bs allocations]
    lookFor (True,a) = fromList a `elem` ones
    lookFor (False,a) = fromList a `notElem` ones
    atoms = toList f

isSubFormula :: SynTree BinOp Char -> SynTree BinOp Char -> Bool
isSubFormula a b = noSpaces a `isInfixOf` noSpaces b
  where
    noSpaces = filter (/=' ') . show

noDuplicateColumns
  :: [Char]
  -> [SynTree BinOp Char]
  -> Bool
noDuplicateColumns atoms entered =
  all noDuplicate entered
  where
    noDuplicate formula =
      formula `notElem`
        (map Leaf atoms ++ delete formula entered)
