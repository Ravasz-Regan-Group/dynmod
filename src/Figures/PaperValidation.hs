{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE NoMonomorphismRestriction #-}
{-# LANGUAGE FlexibleContexts          #-}

module Figures.PaperValidation
    ( expMimicDia
    ) where

import Types.DMModel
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
import qualified Data.Bimap as BM
import qualified Data.Colour as C
import qualified Data.Vector as B
import qualified Data.Text as T
import qualified Data.HashMap.Strict as M
import qualified Data.List as L
import qualified Data.List.NonEmpty as NL
import GHC.IO (unsafePerformIO)

-- Make bar charts comparing the average values of a selected DMNode, Phenotype,
-- or PhenotypeError in two different PulseSpacings of a General experiment. 
expMimicDia :: TCExpMeta
            -> LayerNameIndexBimap
            -> PaperValidation
            -> ( [B.Vector (RealNodeState, StdDev)]
               , [M.HashMap PhenotypeName (Double, StdDev)])
            -> Diagram B
expMimicDia exMeta lniBMap pVal runData = {-titleFig === -}(vsep 5.0 figs)
    where
--         legendFs = zipwith (\l f -> layout_legend .~ l $ f) figs legends
        figs = (fst . runBackendR dEnv . toRenderable) <$> layouts
        dEnv = unsafePerformIO $ defaultEnv vectorAlignmentFns 1600 1200
        layouts = obsPairLayout exMeta lniBMap runData <$> (NL.toList obsPs)
-- Legends have the PMID, node vs Ph avg and pulse diffence changes via color
-- choice, and a description of the expected changes for each pair. 
--         legends = undefined
        PaperValidation obsPs pmid cellTypes = pVal

-- Use color to denote DMNode vs Phenotype response. 
-- Labels must have the DMNode or Phenotype name and the response result below
-- that. 
obsPairLayout :: TCExpMeta
              -> LayerNameIndexBimap
              -> ( [B.Vector (RealNodeState, StdDev)]
                 , [M.HashMap PhenotypeName (Double, StdDev)])
              -> ObservationPair
              -> Layout PlotIndex Double
obsPairLayout exMeta lniBMap (pulseStats, statMs) obsP =
      layout_title .~ (T.unpack . tcExpName) exMeta
    $ layout_y_axis . laxis_override .~ axisGridHide
--     $ layout_x_axis . laxis_generate .~ autoIndexAxis xAxisNs
    $ layout_left_axis_visibility . axis_show_ticks .~ False
    $ layout_plots .~ (concat (nPlots <> phPlots))
    $ def
    where
        phPlots = obsPairPlot sDeepPhAvg sDeepPhStd <$> preppedPhVs
        nPlots = obsPairPlot sDeepNodeAvg sDeepNodeStd <$> preppedNVs
        preppedPhVs = zip phIndices $ (prepPhValue . phRespName) <$> phResps
        prepPhValue phN = isoBimap (flip (M.!) phN . (statMs L.!!))
            (initialTW, compareTW)
        preppedNVs = zip nIndices $ (prepNValue . nRespName) <$> nResps
        prepNValue nodeN = isoBimap (flip (B.!) (lniBMap BM.! nodeN) . 
            (pulseStats L.!!)) (initialTW, compareTW)
        phIndices = (take (length phResps) . drop (length nResps)) indicies
        nIndices = take (length nResps) indicies
        indicies = PlotIndex <$> [0..]
        (nResps, phResps) = (nodeResponses obsP, phenotypeResponses obsP)
        (initialTW, compareTW) = timeWindows obsP
        sDeepNodeAvg = seabornDeep L.!! 0
        sDeepNodeStd = seabornDeep L.!! 1
        sDeepPhAvg = seabornDeep L.!! 2
        sDeepPhStd = seabornDeep L.!! 3

-- Each individual pair of bars. 
obsPairPlot :: C.AlphaColour Double
            -> C.AlphaColour Double
            -> (PlotIndex, ((RealNodeState, StdDev), (RealNodeState, StdDev)))
            -> [Plot PlotIndex Double]
obsPairPlot avgC stdDevC (pIndex, ((initAvg, initStdD),(comAvg, compStdD))) =
    [plotBars avgPlot, plotBEBs errPlot]
    where
        avgPlot = plot_bars_values .~ [(pIndex, [initAvg, comAvg])]
                 $ plot_bars_item_styles .~ pStyles
                 $ plot_bars_style .~ BarsClustered
                 $ plot_bars_spacing .~ BarsFixWidth 50
                 $ def
        pStyles = mkStyle <$> [avgC, stdDevC]
        mkStyle c = (solidFillStyle c, Just (solidLine 0.5 $ opaque black))
        errPlot = plot_bebs_values .~ [(pIndex, errVals)]
                 $ plot_bebs_spacing .~  BEBsFixWidth 50
                 $ plot_bebs_tick_length .~ 5
                 $ def
        errVals = (uncurry symBEBPoint) <$>
                                    [(initAvg, initStdD), (comAvg, compStdD)]




-- sDeepNodeAvg, sDeepNodeStd, sDeepPhAvg, sDeepPhStd :: C.AlphaColour Double
-- sDeepNodeAvg = seabornDeep L.!! 0
-- sDeepNodeStd = seabornDeep L.!! 1
-- sDeepPhAvg = seabornDeep L.!! 2
-- sDeepPhStd = seabornDeep L.!! 3
-- 
-- sDarkNodeAvg, sDarkNodeStd, sDarkPhAvg, sDarkPhStd :: C.AlphaColour Double
-- sDarkNodeAvg = seabornDark L.!! 0
-- sDarkNodeStd = seabornDark L.!! 1
-- sDarkPhAvg = seabornDark L.!! 2
-- sDarkPhStd = seabornDark L.!! 3

