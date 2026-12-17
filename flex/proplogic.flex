
taskName: Concert
validation: Validate
============================================

{-# language DeriveDataTypeable #-}

module Global where


import Data.Data (Data)
import Data.Text (Text)
import FlexTask.Form (MultipleChoice)
import LogicTasks.Formula (TruthValue(..))
import Trees.Types (SynTree, BinOp)


newtype Table = Table [(Maybe (SynTree BinOp Char), [Maybe TruthValue])] deriving (Eq,Show)

data Namen = A | B | C | D deriving (Data,Eq,Enum,Bounded,Show)

type FormType = (Text,MultipleChoice Namen)

allNamen :: [Namen]
allNamen = [minBound .. maxBound]

type TaskData = (String,[String],[Namen])
type Submission = (Table,SynTree BinOp Char,[Namen])



============================================

module TaskSettings where

-- 2025: Weight 1.0 (in Logik, Task14)

import Control.OutputCapable.Blocks (
  LangM,
  OutputCapable,
  indent,
  refuse,
  text,
  )

import Global                           (Namen)


emptyColumns, staticColumns, totalColumns, rows :: Int
emptyColumns  = 13
staticColumns = length [minBound .. maxBound :: Namen]
totalColumns  = staticColumns + emptyColumns
rows          = 2^staticColumns

showSolution, printFeedbackImmediately, tableRequired :: Bool
showSolution             = True
printFeedbackImmediately = False
tableRequired            = True


validateSettings :: OutputCapable m => LangM m
validateSettings
  | emptyColumns < 5 = refuse $ indent $ text
      "Die Anzahl der leeren Spalten ist kleiner als die Anzahl der Hinweise."
  | totalColumns > 18 = refuse $ indent $ text $
      "Die Tabelle enthält zu viele Spalten. " ++
      "Das Eingabeformular kann bei über 18 Spalten nicht mehr korrekt angezeigt werden."
  | otherwise = pure ()

=============================================

{-# language OverloadedStrings #-}
{-# language QuasiQuotes #-}

module TaskData (getTask) where


import Control.Monad.Random    (MonadRandom)
import Data.Char               (digitToInt)
import Data.Foldable           (toList)
import Data.List               (transpose)
import Data.Maybe              (fromJust)
import Data.Text               (Text)
import Data.String.Interpolate (i)
import FlexTask.Form
import FlexTask.GenUtil        (fromGen)
import LogicTasks.Forms        (tableForm)
import LogicTasks.Formula      (TruthValue(..))
import Numeric                 (showBin)
import Test.QuickCheck.Arbitrary (arbitrary)
import Test.QuickCheck.Gen
import Yesod

import Trees.Types (BinOp(..), SynTree(..))
import Trees.Print (simplestDisplay)

import Global
import TaskSettings



instance MonadFail Gen where
  fail = error


formulaClass :: Text
formulaClass = "formula"


getParticipants :: Gen [Bool]
getParticipants = vectorOf 4 arbitrary `suchThat` \bs -> or bs && not (and bs)


getTask :: MonadRandom m => m (TaskData, String, Rendered Widget)
getTask = fromGen $ do
    [a,b,c,d] <- getParticipants
    names <- getNames
    (formula, legend, hints, parts) <- formulaAndHints a b c d names
    let
      zipped = [(a, A), (b, B), (c, C), (d, D)]
      coming = [ n | (True,n) <- zipped ]
    pure ((legend, hints, coming), checkers formula parts, form names)
  where
    form :: (String,String,String,String) -> Rendered Widget
    form n = addCss formulaCss $
      tableForm emptyColumns rows ["A","B","C","D"] [] $$>
      formify Nothing (nonTableFields n)

    getNames :: Gen (String,String,String,String)
    getNames = do
      a <- elements ["Astrid","Anna"]
      b <- elements ["Ben","Bernd"]
      c <- elements ["Claudia","Carla"]
      d <- elements ["David","Daniel"]
      return (a,b,c,d)

    formulaCss = [cassius|
      .flex-form-span
        > label
          display:block
          margin-bottom: 1em
          margin-top: 2em

        .#{formulaClass}
          display:block
          width: 95%
          margin-left: auto
          margin-right: auto
          margin-bottom: 0.5em
    |]

formulaAndHints
  :: Bool
  -> Bool
  -> Bool
  -> Bool
  -> (String,String,String,String)
  -> Gen (SynTree BinOp Char, String, [String], [SynTree BinOp Char])
formulaAndHints a b c d (aN,bN,cN,dN) = do
    shuffled <- shuffle (zip [part1,part2,part3,part4,part5] [hint1,hint2,hint3,hint4,hint5])
    let (parts,hints) = unzip shuffled
    let formula = foldr1 (Binary And) parts
    pure (formula, namesLegend, hints, parts)
  where
    namesLegend = [i|Sie fragt ihre Bekannten #{aN} (A), #{bN} (B), #{cN} (C) und #{dN} (D), |]
    hint1 = (if b == d
              then [i|Falls #{bN} und #{dN}#{nicht b} mitkommen,|]
              else
                if b
                  then [i|Falls #{bN} nicht, aber #{dN} mitkommt,|]
                  else [i|Falls #{bN}, aber nicht #{dN} mitkommt,|]
            )
            ++ [i| kommt #{cN}#{nicht (not c)} mit.|]
    hint2 = [i|#{bN} kommt#{nicht b} mit, wenn #{aN}#{nicht a} mitkommt.|]
    hint3 = [i|Wenn #{bN}#{nicht b} mitkommt, kommt #{if b == c then auch else ""} #{cN}#{nicht c} mit.|]
    hint4 = [i|Wenn #{cN}#{nicht c} mitkommt, kommt #{if c == d then auch else ""} #{dN}#{nicht d} mit.|]
    hint5 = [i|Wenn #{dN}#{nicht d} mitkommt, |]
         ++ if a == b
              then [i|kommen #{if d == a then auch else ""} #{aN} oder #{bN}#{nicht a} mit.|]
              else
                if a
                  then [i|kommt #{if d then auch else ""} #{aN} nicht mit oder #{bN} kommt mit.|]
                  else [i|kommt #{if d then "" else auch} #{aN} mit oder #{bN} kommt nicht mit.|]

    nicht :: Bool -> String
    nicht f = if f then " nicht" else ""

    -- to avoid inline type annotations due to String vs Text
    auch :: String
    auch = " auch"

    neg expr x = if expr then Not (Leaf x) else Leaf x
    part1 = Binary Impl
             (Binary And (neg b 'B') (neg d 'D'))
             (neg (not c) 'C')
    part2 = Binary Impl (neg a 'A') (neg b 'B')
    part3 = Binary Impl (neg b 'B') (neg c 'C')
    part4 = Binary Impl (neg c 'C') (neg d 'D')
    part5 = Binary Impl
             (neg d 'D')
             (Binary Or (neg a 'A') (neg b 'B'))



nonTableFields :: (String,String,String,String) -> CompleteForm FormType
nonTableFields (a,b,c,d) =
    basic (addCssClass formulaClass "Formel F =")
    >-
    multipleChoiceEnum (Buttons Vertical) "Wer kommt mit?" getName
  where
    nameMatching = [(A, a), (B, b), (C, c), (D, d)]
    getName = universalLabel . fromJust . flip lookup nameMatching



startingTable :: [[Maybe TruthValue]]
startingTable = map (Just . TruthValue . toEnum . digitToInt) <$>
    transpose (pad . (`showBin` "") <$> [0..rows -1])
  where pad s = replicate (staticColumns - length s) '0' ++ s



checkers :: SynTree BinOp Char -> [SynTree BinOp Char] -> String
checkers fSol formulaParts = [i|

{-\# language ApplicativeDo \#-}
{-\# language TupleSections \#-}

module Check (checkSemantics, checkSyntax) where


import Control.Monad                    (when, unless)
import Control.OutputCapable.Blocks
import Data.Containers.ListUtils        (nubOrd)
import Data.Foldable                    (toList)
import Data.List (
  delete,
  isInfixOf,
  transpose,
  intercalate,
  )
import Data.Maybe                       (catMaybes, fromJust)
import Data.Map                         (fromList)
import Data.Ratio                       ((%))
import Data.Text (Text, unpack, pack)

import LogicTasks.Formula (
  TruthValue(..),
  isSemanticEqual,
  convert,
  evaluate,
  )
import Trees.Types (
  SynTree(..),
  BinOp(..),
  )
import Trees.Print (simplestDisplay)
import Trees.Formula ()

import qualified SAT.MiniSat            as Sat

import Global
import TaskSettings (tableRequired)

toAllocation :: [Namen] -> [(Char,Bool)]
toAllocation companion =
  map (\\x -> (nameMatch x,  x `elem` companion)) allNamen
  where
    nameMatch A = 'A'
    nameMatch B = 'B'
    nameMatch C = 'C'
    nameMatch D = 'D'

printAllocation :: [(Char,Bool)] -> String
printAllocation =
  intercalate ", " . map (\\(a,b) ->
    [a] ++ "=" ++ show (if b then (1 :: Int) else (0 :: Int)))

feedbackCompareHints :: OutputCapable m => Text -> [Namen] -> LangM m
feedbackCompareHints unmatchedHint identifiedCompanions = do
  indent $ text $
    "Widerspruch gefunden. " ++
    selectionDisplay ++
    " Das passt jedoch nicht zu dem folgenden Hinweis: " ++
    unpack unmatchedHint
  where
    selectionDisplay = if null identifiedCompanions
      then
        "Laut Auswahl kommt niemand mit."
      else
        "Die ausgewählten Begleiter sind: " ++
        show identifiedCompanions ++ "."


feedbackCompareChosenCompanions :: OutputCapable m => [(Char, Bool)] -> SynTree BinOp Char -> LangM m
feedbackCompareChosenCompanions allocationFromCompanions wrongCompanions = do
  indent $ text $
    "Widerspruch gefunden: Die zu der getroffenen Begleiter-Auswahl gehörende Belegung ist " ++
    printAllocation allocationFromCompanions ++ "." ++
    " Jedoch wertet die angegebene Formel " ++
    simplestDisplay wrongCompanions ++
    " unter dieser Belegung zu 0 (falsch) aus."


correctColumn :: (SynTree BinOp Char,[Maybe TruthValue]) -> Bool
correctColumn (f,bs) = all lookFor allocationsAndValues
  where
    ones = Sat.solve_all $ convert f
    allocations = filter ((`elem` atoms) . fst) <$>
      #{map (zip "ABCD" . map (truth . fromJust)) $ transpose startingTable} --ignore-length
    allocationsAndValues = [(truth a,b) | (Just a,b) <- zip bs allocations]
    lookFor (True,a) = fromList a `elem` ones
    lookFor (False,a) = fromList a `notElem` ones
    atoms = toList f



isSubFormula :: SynTree BinOp Char -> SynTree BinOp Char -> Bool
isSubFormula a b = noSpaces a `isInfixOf` noSpaces b
  where
    noSpaces = filter (/=' ') . show


dropStatic :: [a] -> [a]
dropStatic = drop #{staticColumns}


startingTable :: [[Maybe TruthValue]]
startingTable = #{startingTable} --ignore-length


splitConjunctions :: SynTree BinOp Char -> [SynTree BinOp Char]
splitConjunctions (Binary And l r) = splitConjunctions l ++ splitConjunctions r
splitConjunctions f = [f]

checkSyntax :: OutputCapable m => TaskData -> Submission -> LangM m
checkSyntax (_, hints, _) (Table xs,f,n) = do
    #{if tableRequired then checkTruthTable else ""}
    assertion (notElem 'E' $ concatMap toList $ f : entered) $ text
      "Eva (E) kommt nicht in Formeln vor?"
    assertion (
      all (`elem` ('F': solutionAtoms)) (concatMap toList entered) &&
      all (`elem` solutionAtoms) (toList f)
      )
      $ text "Es wurden nur bekannte atomare Formeln genutzt?"
    unless (not tableRequired && all (all (==Nothing)) atomicRows) $ assertion (nubOrd atomicRows == atomicRows) $ text
      "Alle vollständig eingetragenen Belegungen kommen nur einmal in Tafel vor?"
    unless (not tableRequired && all (== Nothing) mColumns) $ assertion (all noDuplicate entered) $ text
      "Tabellenspalten existieren nur einmal?"
    assertion (not (null n)) $ text
      "Es wurde mindestens ein Name angekreuzt? (Alleine gehen ist ausgeschlossen.)"
    #{if printFeedbackImmediately then findContradictions True else ""}
    pure ()
  where
    fs = map fst xs
    atomicColumns = take #{staticColumns} $ map snd xs
    mColumns = dropStatic fs
    entered = catMaybes mColumns
    noDuplicate formula = formula `notElem` (map Leaf "ABCD" ++ delete formula entered)
    atomicRows = filter (notElem Nothing) $ transpose atomicColumns
    solutionAtoms = #{show $ toList fSol} --ignore-length


checkSemantics :: OutputCapable m => a -> (b,[String],[Namen]) -> Submission -> Rated m
checkSemantics _ (_,hints,nSol) (Table xs,f,n) = do
    #{if tableRequired then checkTruthTableSemantic else ""}
    let subFormulas = all (\\e -> e `isSubFormula` f || e `elem` negations) $ catMaybes $ dropStatic replaceFAll
    unless (not tableRequired && all (== Nothing) (dropStatic headers)) $ #{checkType} subFormulas $ text
      "Als weitere Tabellenspalten kommen (neben negierten atomaren Formeln) nur Teilformeln der Gesamtformel vor?"
    let correctValues = all correctColumn zippedEntries && not (all (null . catMaybes . snd) zippedEntries)
    unless (not tableRequired && all (all (== Nothing)) (dropStatic columns)) $ #{checkType} correctValues $ text
      "Tafel ist gefüllt und Tabellenspalten enthalten nur korrekt ermittelte Wahrheitswerte?"
    yesNo (all (`elem` f) "ABCD") $ text
       "Gesamtformel enthält alle vorkommenden atomaren Formeln?"
    let correctFormula = isSemanticEqual (#{fSol}) f --ignore-length
    yesNo correctFormula $ text "Gesamtformel ist korrekt?"
    let correctNames = n == nSol
    yesNo correctNames $ text "Die Auflistung der Begleitenden ist korrekt?"
    #{if not printFeedbackImmediately then findContradictions False else ""}
    #{correctTask}
    res <- printSolutionAndAssertWithMinimum (MinimumThreshold (1 % 4)) maybeAnswer points
    pure res
  where
    (headers,columns) = unzip xs
    maybeAnswer =
      (False,IndefiniteArticle,) . flip (++) (show nSol) <$>
        #{if showSolution
            then Just ("Formel: " ++ simplestDisplay fSol ++ "\n"
                  ++ (if tableRequired then "Korrekte" else "Optional korrekte")
                  ++ " Einträge in Wahrheitstafel.\nBegleitende: ")
            else Nothing
         } --ignore-length
    replaceF (Just (Leaf 'F')) = Just f
    replaceF a                   = a

    replaceFAll = map replaceF headers
    zippedEntries = [(sf,b)| (Just sf,b) <- dropStatic $ zip replaceFAll columns]
    negations = map (Not . Leaf) ['A'..'D']


|]
  where
    checkType :: String
    checkType = if tableRequired then "assertion" else "yesNo"

    findContradictions :: Bool -> String
    findContradictions refusal =
      let mode = if refusal then "refuse $" else "" :: String
      in [i|
    let submittedParts = splitConjunctions f
    let allocationFromCompanions = toAllocation n
        evaluated           = not . fromJust . evaluate allocationFromCompanions
        wrongParts          = [formula | formula <- submittedParts, evaluated formula]
    case wrongParts of
      companion:_ -> #{mode} feedbackCompareChosenCompanions allocationFromCompanions companion
      [] -> pure ()
    let unmatchedHints = [hint | (formula, hint) <- zip #{formulaParts} (map pack hints), evaluated formula]
    case unmatchedHints of
      hint:_ -> #{mode} feedbackCompareHints hint n
      [] -> pure ()
    |]

    checkTruthTable :: String
    checkTruthTable =
      [i|
    when (atomicColumns == map reverse startingTable) $ refuse $ indent $ text $
      "Die Spalten der atomaren Formeln sind invertiert. " ++
      "Bitte legen Sie die Tafel so an wie in der Vorlesung vorgegeben."
    assertion (nubOrd atomicRows == atomicRows) $ text
      "Alle vollständig eingetragenen Belegungen kommen nur einmal in Tafel vor?"
    |]

    correctTask :: String
    correctTask = if tableRequired then
      [i|
    let correct = filter id [correctStart, correctFormula, correctNames, correctValues]
    let points = fromIntegral (length correct) % 4
    |]
    else
      [i|
    let correct = filter id [correctFormula, correctNames]
    let points = fromIntegral (length correct) % 2
    |]

    checkTruthTableSemantic :: String
    checkTruthTableSemantic =
      [i|
    let correctStart = take #{staticColumns} columns == startingTable
    assertion correctStart $ text
      "Spalten der atomaren Formeln ergeben sinnvolle Wahrheitstafel?"
    |]
=============================================

{-# Language ApplicativeDo #-}

module Description (description) where


import Control.OutputCapable.Blocks
import LogicTasks.Keys                  (basicOpKey, arrowsKey)
import TaskSettings (tableRequired)



description :: OutputCapable m => a -> (String,[String],b) -> LangM m
description _ (legend,hints,_) = do
    paragraph $ text
      ( "Eva möchte gerne auf ein Konzert ihrer Lieblingsband gehen. " ++
        legend ++
        "ob sie mitkommen wollen. Leider sind die Antworten etwas seltsam."
      )
    itemizeM $ map text hints
    paragraph $ text $
      "Übersetzen Sie die Kombination der Antworten in eine aussagenlogische Formel. " ++
      "Geben Sie diese Formel in das entsprechend benannte Textfeld ein. " ++
      "Verwenden Sie dabei die atomaren Formeln A, B, C, D mit der Interpretation, " ++
      "dass eine Zuordnung von 'wahr' dafür steht, dass die entsprechende Person mitkommt."
    collapsed True (translations $ do
      english "Notes on notation:"
      german "Notationshinweise:")
      (do
        basicOpKey True
        arrowsKey
        pure()
      )
    case tableRequired of
      True ->
        paragraph $ text
          ("Wer geht mit Eva zum Konzert? Leiten Sie Ihr Ergebnis mittels der Wahrheitstafel her. " ++
            "Kreuzen Sie dann alle Begleitenden in der Namensliste an.")
      False ->
        paragraph $ text
          ( "Wer geht mit Eva zum Konzert? Kreuzen Sie alle Begleitenden in der Namensliste an. " ++
            "Sie dürfen die bereitgestellte Wahrheitstafel nutzen, um das Ergebnis herzuleiten. " ++
            "Das Ausfüllen der Tafel ist allerdings nicht verpflichtend und hat keinen Einfluss auf die Punktzahl. " ++
            "Sie dürfen diese auch leer lassen, wenn Sie die Aufgabe anderweitig lösen können."
          )
    paragraph $ text $
      "Beim " ++ (if tableRequired then "" else "eventuellen ") ++ "Ausfüllen der Wahrheitstafel können Spalten leer gelassen werden. " ++
      "Sollten Sie für die Eingabe einer Formelüberschrift mehr Platz benötigen, " ++
      "können Sie die kleineren Eingabefelder überspringen und eines der größeren nutzen."
    pure ()


=============================================

module Parse (parseSubmission) where


import Control.OutputCapable.Blocks (LangM', OutputCapable, ReportT)
import Control.OutputCapable.Blocks.Generic (($>>=))
import Data.List.Extra        (chunksOf, transpose)
import FlexTask.Parser (
  MultipleChoice(..),
  Parse(..),
  parseInstanceMultiChoice,
  displayInputAnd,
  escaped,
  parseWithFallback,
  parseWithOrReport,
  reportWithFieldNumber,
  )
import Formula.Parsing.Delayed (
  complainAboutMissingParenthesesIfNotFailingOn,
  )
import LogicTasks.Formula      (TruthValue)
import LogicTasks.Parsing      (formulaSymbolParser, parser)
import ParsingHelpers          (fully)
import Trees.Parsing           (liberalParser)
import Trees.Types             (BinOp, SynTree(Leaf))

import Global
import TaskSettings


instance Parse TruthValue where
  formParser = escaped parser


instance Parse (MultipleChoice Namen) where
  formParser = parseInstanceMultiChoice


makeTable :: [Maybe (SynTree BinOp Char)] -> [Maybe TruthValue] -> Table
makeTable headers values = Table $ zip allHeaders formattedTruthValues
  where
    allHeaders = map (Just . Leaf) "ABCD" ++ headers
    formattedTruthValues = transpose $ chunksOf totalColumns values


parseSubmission :: (Monad m, OutputCapable (ReportT o m)) => String -> LangM' (ReportT o m) Submission
parseSubmission input =
    parseWithOrReport formParser reportWithFieldNumber input $>>= \(headerStrings,columns,formulaString,names) ->
      traverse (traverse parseIt) headerStrings $>>= \parsedHeaders ->
        parseIt formulaString $>>= \parsedFormula ->
          pure (makeTable parsedHeaders columns, parsedFormula, getChoices names)
  where
    parseIt =
      parseWithFallback
        (fully liberalParser)
        (displayInputAnd complainAboutMissingParenthesesIfNotFailingOn)
        (fully formulaSymbolParser)
