{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE NoMonomorphismRestriction #-}
{-# LANGUAGE FlexibleContexts          #-}

module Figures.PaperValidation
    ( expMimicDia
    , conExpNAltText
    , nodeAltText
    , obsPairStatTest
    ) where

import Types.Simulation
import Types.Figures
import Types.DMInvestigation.TimeCourse
import Types.DMInvestigation.PaperValidation
import Constants (seabornDeep)
import Utilities
import Graphics.Rendering.Chart.Plot.BarErrBars
import Graphics.Rendering.Chart hiding (scale)
import Graphics.Rendering.Chart.Backend.Diagrams
import Diagrams.Prelude
import Diagrams.Backend.Cairo
import qualified Graphics.SVGFonts as F
import qualified Data.Bimap as BM
import qualified Data.Vector as B
import qualified Data.Vector.Unboxed as U
import qualified Data.Text as T
import TextShow
import Statistics.Test.Types
import Statistics.Types
import Statistics.Distribution.StudentT
import Statistics.Test.StudentT
import Control.Spoon (spoon)
import qualified Data.HashMap.Strict as M
-- import qualified Data.HashMap.Lazy as ML
import qualified Data.List as L
import qualified Data.Bifunctor as BF
import qualified Data.List.NonEmpty as NL
import GHC.IO (unsafePerformIO)
import Control.DeepSeq

-- I need this to make spoon work for StudentTs
instance NFData StudentT

-- Make bar charts comparing the average values of a selected DMNode, Phenotype,
-- or PhenotypeError in two different PulseSpacings of a General experiment. 
expMimicDia :: TCExpMeta
            -> LayerNameIndexBimap
            -> PaperValidation
            -> ValidationData
            -> Diagram B
expMimicDia exMeta lniBMap pVal dataBundle = vsep 5.0 legendChartFigs
    where
        legendChartFigs = zipWith (|||) figs legendFigs
        legendFigs = pValFigDia lniBMap pmid <$> (NL.toList obsPs)
        figs = (fst . runBackendR dEnv . toRenderable) <$> layouts
        dEnv = unsafePerformIO $ monoFontEnv vectorAlignmentFns 1600 800
        monoFontEnv alignFns w h = do
            fontSelector <- loadCommonFonts
            return (createEnv alignFns w h fontSelector)
        layouts = obsPairLayout exMeta lniBMap dataBundle
            <$> (NL.toList obsPs)
        PaperValidation obsPs pmid _ = pVal

-- Use color to denote DMNode vs Phenotype response. 
-- Labels must have the DMNode or Phenotype name and the response result below
-- that. 
obsPairLayout :: TCExpMeta
              -> LayerNameIndexBimap
              -> ValidationData
              -> ObservationPair
              -> Layout PlotIndex Double
obsPairLayout exMeta lniBMap dataBundle obsP =
      layout_title .~ (T.unpack . tcExpName) exMeta
    $ layout_all_font_styles . font_size .~ 18
    $ layout_y_axis . laxis_title .~ "Average Expression/Prevalence"
    $ layout_y_axis . laxis_override .~ axisGridHide
    $ layout_x_axis . laxis_override .~ axisLabelsStack xAxisLabels
    $ layout_left_axis_visibility . axis_show_ticks .~ False
    $ layout_plots .~ ((toPlot starLabels):(phPlots <> nPlots))
    $ def
    where
        xAxisLabels = [(zip indicies nameLabels), simRespLabels]
        simRespLabels = simRespLabel <$> (zip indicies simInfo)
        simInfo = (uncurry3 responseResults) <<$>> statTriples
        statTriples :: [Maybe (ExpectedResponse, (Double, Double)
                                               , Maybe (Test StudentT))]
        statTriples = zipWith3 deepTupleF bareResps controlExpPairs statTests
        deepTupleF x y z = ((,,) x y) <$> z
        controlExpPairs = isoBimap fst <$> (preppedNVs <> preppedPhVs)
        bareResps = (nRespResponse <$> nResps) <> (phRespResponse <$> phResps)
        starLabels = plot_annotation_values .~ zip3 [0..] statMaxes statStrings
                    $ plot_annotation_style . font_weight .~ FontWeightBold
                    $ plot_annotation_style . font_name .~ "monospace"
                    $ def
        statStrings = statString <$> statTests
        statMaxes = statMaxF <$> (preppedNVs <> preppedPhVs)
        statMaxF = (0.05 +) . uncurry max . isoBimap fst
        statTests :: [Maybe (Maybe (Test StudentT))]
        statTests = obsPairStatTest lniBMap dataBundle obsP
        phPlots = obsPairPlot "Phenotype" sDeepPhControl sDeepPhExperiment
            phIndices preppedPhVs
        nPlots = obsPairPlot "Node" sDeepNodeControl sDeepNodeExperiment
            nIndices preppedNVs
        preppedPhVs = prepPhValue <$> phRespNames
        prepPhValue phN = isoBimap (flip (M.!) phN . 
            ((phenotypeStatsVD dataBundle) L.!!)) tWindows
        preppedNVs = prepNValue <$> nRespNames
        prepNValue nodeN = isoBimap (flip (B.!) (lniBMap BM.! nodeN) . 
            ((nodeStatsVD dataBundle) L.!!)) tWindows
        nameLabels = T.unpack <$> (nRespNames <> phRespNames)
        phRespNames = phRespName <$> phResps
        nRespNames = nRespName <$> nResps
        phIndices = (take (length phResps) . drop (length nResps)) indicies
        nIndices = take (length nResps) indicies
        indicies = PlotIndex <$> [0..]
        (nResps, phResps) = (nodeResponses obsP, phenotypeResponses obsP)
        tWindows = timeWindows obsP
        sDeepNodeControl = seabornDeep L.!! 0
        sDeepNodeExperiment = seabornDeep L.!! 1
        sDeepPhControl = seabornDeep L.!! 2
        sDeepPhExperiment = seabornDeep L.!! 3

axisLabelsStack :: [[(x, String)]] -> AxisData x -> AxisData x
axisLabelsStack os ad = ad{ _axis_labels = os }

statString :: Maybe (Maybe (Test StudentT)) -> String
statString Nothing = "Samples Too Small"
statString (Just Nothing) = "Sample Variances Zero"
statString (Just (Just stTest)) = starF statPVal <> barString
    where
        barString = "\n┌───────────────┐"
        starF :: Double -> String
        starF pv
            | pv <= 0.0001 = "****"
            | pv <= 0.001 = "***"
            | pv <= 0.01 = "**"
            | pv <= 0.05 = "*"
            | otherwise = "ns"
        statPVal = (pValue . testSignificance) stTest

simRespLabel :: (PlotIndex
                    , Maybe (ExpDirectionOK, ExpSignificant, SimulatedResponse))
             -> (PlotIndex, String)
simRespLabel (i, Nothing) = (i, "Failed match")
simRespLabel (i, (Just (simDOK, simSig, _))) = (,) i $
    case (simDOK, simSig) of
    (DirOK, ExpSig) -> "OK"
    (DirOK, ExpAcceptable) -> "Acceptable"
    (DirOK, ExpNotAcceptabe) -> "Failed match (dir OK)"
    (DirNotOK, ExpSig) -> "Failed match"
    (DirNotOK, ExpAcceptable) ->  "Acceptable"
    (DirNotOK, ExpNotAcceptabe) -> "Failed match"

obsPairStatTest :: LayerNameIndexBimap
                -> ValidationData
                -> ObservationPair
                -> [Maybe (Maybe (Test StudentT))]
obsPairStatTest lniBMap dataBundle obsP = spoon <<$>> (nodeTests <> phTests)
    where
        phTests = uncurry (welchTTest SamplesDiffer) <$> phSamplePairs
        phSamplePairs = zip phControlVecs phExperimentVecs
        phExperimentVecs = (M.!) phExperimentData <$> phNames
        phControlVecs = (M.!) phControlData <$> phNames
        phExperimentData = phData L.!! experimentTW
        phControlData = phData L.!! controlTW
        nodeTests = uncurry (welchTTest SamplesDiffer) <$> nodeSamplePairs
        nodeSamplePairs = zip nodeControlVecs nodeExperimentVecs
        nodeExperimentVecs = (nodeExperimentData B.!) <$> nodeIndices
        nodeControlVecs = (nodeControlData B.!) <$> nodeIndices
        nodeIndices = (lniBMap BM.!) <$> nNames
        nodeExperimentData = nodeData L.!! experimentTW
        nodeControlData = nodeData L.!! controlTW
        (nodeData, phData) = (nodeRawVD dataBundle, phenotypeRawVD dataBundle)
        (nNames, phNames) = (nRespName <$> nResps, phRespName <$> phResps)
        (controlTW, experimentTW) = timeWindows obsP
        (nResps, phResps) = (nodeResponses obsP, phenotypeResponses obsP)

-- DMNode or Phenptype plots, with their error bar plots. 
obsPairPlot :: String
            -> LocalAlphaColor
            -> LocalAlphaColor
            -> [PlotIndex]
--            ((controlAvg, controlStdD),(experimentAvg, experimentStdD))
            -> [((RealNodeState, StdDev), (RealNodeState, StdDev))]
            -> [Plot PlotIndex Double]
obsPairPlot nOrPhStr controlC experimentC pIndices pValues =
    [plotBars avgPlot, plotBEBs errPlot]
    where
        avgPlot = plot_bars_values .~ (zip pIndices controlExperimentValues)
            $ plot_bars_item_styles .~ pStyles
            $ plot_bars_titles .~[nOrPhStr ++ " - " ++ "Control", 
                nOrPhStr ++ " - " ++ "Experiment"]
            $ plot_bars_style .~ BarsClustered
            $ plot_bars_spacing .~ BarsFixWidth 100
            $ def
        pStyles = mkStyle <$> [controlC, experimentC]
        mkStyle c = (solidFillStyle c, Just (solidLine 0.5 $ opaque black))
--         controlExperimentVss :: [[(RealNodeState, String)]]
--         controlExperimentVss = (flip zip controlExperimentStrings) <$>
--             controlExperimentValues
--         controlExperimentStrings = show <$> [(1::Int)..]
        controlExperimentValues = (listify . isoBimap fst) <$> pValues
        errPlot =  plot_bebs_values .~ (zip pIndices errVals)
                 $ plot_bebs_spacing .~  BEBsFixWidth 100
                 $ plot_bebs_tick_length .~ 10
                 $ def
        errVals = (fmap (uncurry symBEBPoint) . listify) <$> pValues
        listify (x, y) = [x, y]

-- Legends have the PMID, node vs Ph avg and pulse difference changes via color
-- choice, and a description of the expected changes for each pair. 
pValFigDia :: LayerNameIndexBimap
           -> PMID
           -> ObservationPair
           -> Diagram B
pValFigDia lniBMap pmid obsP = (vcat . fmap alignL) finalLabels
    where
        finalLabels = pmidLabel:spacerL:backgroundEnvLabel:
            bgNAltLabel:spacerL:ctLabel:expLabel:spacerL:expectedCHAll
        spacerL = strutY (0.75 * lScale)
        expLabel = tText'' black
            ((("EXP: " <>) . T.intercalate ", ") expNAltDiffTs)
        ctLabel = tText'' black
            ((("CT: " <>) . T.intercalate ", ") conNAltDiffTs)
        (conNAltDiffTs, expNAltDiffTs) = 
                        (unzip . fmap conExpNAltText . nodeAlterationDiff) obsP
        bgNAltLabel = tText'' black bgNAltT
        bgNAltT = "B_G: " <> (T.intercalate ", " . fmap nodeAltText) bgNAlts
        bgNAlts = backgroundNodeAlts obsP
        backgroundEnvLabel = tText'' black bgEnvT
        bgEnvT = "B_E: " <> ((T.intercalate "; " . fmap pairTLF) namedBGEnvL)
            where pairTLF (nName, iVal) = nName <> ":" <> showt iVal
        namedBGEnvL = (fmap  (BF.first (lniBMap BM.!>)) . U.toList) bgEnvVec
        bgEnvVec = backgroundEnvironment obsP
        expectedCHAll = expectedChangeT:expectedChLabels
        expectedChLabels = tText'' black <$> exChs
        expectedChangeT = tText'' black "Expected Changes: "
        exChs = nExChs <> phExChs
        phExChs = phExChF <$> phResps
        nExChs = nExChF <$> nResps
        phExChF phResp = phRespName phResp <> ": "
            <> (showt . phRespResponse) phResp <> " -- Fig " <>
            phRespFigureRef phResp
        nExChF nResp = nRespName nResp <> ": " <> (showt . nRespResponse) nResp
            <> " -- Fig " <> nRespFigureRef nResp
        (nResps, phResps) = (nodeResponses obsP, phenotypeResponses obsP)
        pmidLabel = tText'' black $ "PMID: " <> showt pmid
        tText'' c t = F.svgText def (T.unpack t) # F.fit_height (0.75 * lScale)
                                                 # F.set_envelope
                                                 # bold
                                                 # fillColor c
                                                 # lineWidth none
                                                 # center
        lScale = 35.0 :: Double

nodeAltText :: NodeAlteration -> T.Text
nodeAltText (NodeLock nName nState lProb) = "Lock " <> nName <> " to " <>
    showt nState <> "@" <> showt (100 * lProb) <> "%"
nodeAltText (GradientNudge nName nDirection lProb) = "Nudge " <> nName <>
    dirT <> " @" <> showt (100 * lProb) <> "%"
    where
        dirT = case nDirection of
            NudgeUp -> "Up"
            NudgeDown -> "Down"
    
conExpNAltText :: (Maybe NodeAlteration, Maybe NodeAlteration)
               -> (T.Text, T.Text)
conExpNAltText (Just conNAlt, Just expnAlt) =
    (nodeAltText conNAlt, nodeAltText expnAlt)
conExpNAltText (Nothing, Nothing) = ("", "")
conExpNAltText (Just conNAlt, Nothing) = (nodeAltText conNAlt, "")
conExpNAltText (Nothing, Just expnAlt) = ("", nodeAltText expnAlt)