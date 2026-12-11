{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE RecordWildCards #-}

module LogicTasks.Syntax.TreeToFormula where

import Capabilities.Cache (MonadCache, cache)
import Capabilities.LatexSvg (MonadLatexSvg, renderLatexSvg)
import Control.OutputCapable.Blocks (
  GenericOutputCapable (..),
  LangM,
  OutputCapable,
  extra,
  ($=<<),
  english,
  german,
  collapsed,
  translations
  )
import Data.ByteString.Lazy.UTF8 (fromString)
import Data.Digest.Pure.SHA (sha1, showDigest)
import Data.Maybe (fromJust, isNothing)
import Image.LaTeX.Render (FormulaOptions(..))

import LogicTasks.Helpers (
  arrowsKey',
  basicOpKey,
  example,
  instruct,
  keyHeading,
  reject,
  )
import Tasks.SynTree.Config (checkSynTreeConfig, SynTreeConfig, checkArrowOperatorsToShow)
import Trees.Types (TreeFormulaAnswer(..))
import Formula.Util (isSemanticEqual)
import Control.Monad (when)
import Trees.Print (transferToPicture)
import Tasks.TreeToFormula.Config (TreeToFormulaInst(..))
import Formula.Parsing.Delayed (Delayed, withDelayedSucceeding, parseDelayedWithAndThen, complainAboutMissingParenthesesIfNotFailingOn)
import Formula.Parsing (Parse(..), formulaSymbolParser)
import Trees.Parsing()
import Formula.Types (Formula(atomics))
import Data.List ((\\), intercalate)
import Data.List.Extra (notNull)


description :: (OutputCapable m, MonadCache m, MonadLatexSvg m) => FilePath -> TreeToFormulaInst -> LangM m
description path TreeToFormulaInst{..} = do
    instruct $ do
      english "Give the propositional logic formula that is represented by the following syntax tree:"
      german "Geben Sie die aussagenlogische Formel an, die von folgendem Syntaxbaum dargestellt wird:"

    image $=<< cacheTree latexImage path

    collapsed False (translations $ do
      english "Hints:"
      german "Hinweise:")
      (do

        instruct $ do
          english ("The exact formula of the syntax tree must be given. "
            ++ "Other formulas that are semantically equivalent to this formula are incorrect solutions! "
            ++ "But you are allowed to add arbitrarily many additional pairs of brackets.")
          german ("Es muss die exakte Formel des Syntaxbaums angegeben werden. "
            ++ "Andere, selbst zu dieser Formel semantisch äquivalente Formeln sind keine korrekte Lösung! "
            ++ "Sie dürfen aber beliebig viele zusätzliche Klammerpaare hinzufügen.")
          pure()

        keyHeading
        basicOpKey unicodeAllowed
        arrowsKey' arrowOperatorsToShow

        pure()
      )

    extra addText
    pure ()



verifyInst :: OutputCapable m => TreeToFormulaInst -> LangM m
verifyInst TreeToFormulaInst {..}
  | not $ checkArrowOperatorsToShow arrowOperatorsToShow = reject $ do
      english "The field arrowOperatorsToShow contains a binary operator which is no arrow."
      german "Das Feld arrowOperatorsToShow enthält einen binären Operator, der kein Pfeil ist."
  | otherwise = pure ()



verifyConfig :: OutputCapable m => SynTreeConfig -> LangM m
verifyConfig = checkSynTreeConfig



start :: TreeFormulaAnswer
start = TreeFormulaAnswer Nothing

partialGrade :: OutputCapable m => TreeToFormulaInst -> Delayed TreeFormulaAnswer -> LangM m
partialGrade = parseDelayedWithAndThen parser complainAboutMissingParenthesesIfNotFailingOn formulaSymbolParser . partialGrade'

partialGrade' :: OutputCapable m => TreeToFormulaInst -> TreeFormulaAnswer -> LangM m
partialGrade' inst sol
        | isNothing $ maybeTree sol = reject $ do
          english "You did not submit a solution."
          german "Die eingereichte Lösung ist leer."
        | notNull atomicsDiff = reject $ do
          english $ "The submitted solution contains unknown atomic formulas: " ++ diffDisplay
          german $ "Die eingereichte Lösung enthält unbekannte atomare Formeln: " ++ diffDisplay
        | otherwise = pure ()
  where treeAtomics = atomics $ tree inst
        solTreeAtomics = atomics $ fromJust $ maybeTree sol
        atomicsDiff = solTreeAtomics \\ treeAtomics
        diffDisplay = intercalate ", " (map show atomicsDiff)

completeGrade
  :: (OutputCapable m, MonadCache m, MonadLatexSvg m)
  => FilePath
  -> TreeToFormulaInst
  -> Delayed TreeFormulaAnswer
  -> LangM m
completeGrade path inst = completeGrade' path inst `withDelayedSucceeding` parser

completeGrade'
  :: (OutputCapable m, MonadCache m, MonadLatexSvg m)
  => FilePath
  -> TreeToFormulaInst
  -> TreeFormulaAnswer
  -> LangM m
completeGrade' path inst sol
    | treeAnswer /= correctTree = refuse $ do
        instruct $ do
          english "The submitted solution is not correct. The syntax tree for your submitted formula looks like this:"
          german "Die eingereichte Lösung ist nicht die korrekte Lösung. Der Syntaxbaum zu Ihrer eingegebenen Formel sieht so aus:"

        image $=<< cacheTree (transferToPicture treeAnswer) path

        when (isSemanticEqual treeAnswer correctTree) $
          instruct $ do
            english "This syntax tree is semantically equivalent to the original one, but not identical."
            german "Dieser Syntaxbaum ist semantisch äquivalent zum ursprünglich gegebenen, aber nicht identisch."

        when (showSolution inst) $
          example (correct inst) $ do
            english "A possible solution for this task is:"
            german "Eine mögliche Lösung für diese Aufgabe ist:"

        pure ()

    | otherwise =
        instruct $ do
          english "The submitted solution is correct."
          german "Die eingereichte Lösung ist korrekt."

  where treeAnswer = fromJust (maybeTree sol)
        correctTree = tree inst


cacheTrees :: (MonadCache m, MonadLatexSvg m) => String -> String -> FilePath -> m FilePath
cacheTrees leftTree rightTree path = cache path ext "trees-" withTreeEnv $ renderLatexSvg Nothing (Just treeOptions)
  where
    ext = showDigest (sha1 . fromString $ withTreeEnv) ++ ".svg"

    withTreeEnv =
      "\\setlength{\\fboxsep}{5mm}"
      ++ "\\setlength{\\fboxrule}{0.4pt}"
      ++ "\\begin{tabular}{c@{\\hspace{10mm}}c}"
      ++ "1. & 2. \\\\[3mm]"
      ++ "\\fbox{\\begin{forest}" ++ leftTree ++ "\\end{forest}}"
      ++ " & "
      ++ "\\fbox{\\begin{forest}" ++ rightTree ++ "\\end{forest}}"
      ++ "\\end{tabular}"

    treeOptions =
      FormulaOptions "\\usepackage[linguistics]{forest}" Nothing

cacheTree :: (MonadCache m, MonadLatexSvg m) => String -> FilePath -> m FilePath
cacheTree tree path = cache path ext "tree-" withTreeEnv $ renderLatexSvg Nothing $ Just treeOptions
  where
    ext = showDigest (sha1 . fromString $ tree) ++ ".svg"
    withTreeEnv = "\\begin{forest}" ++ tree ++ "\\end{forest}"
    treeOptions = FormulaOptions "\\usepackage[linguistics]{forest}" Nothing
