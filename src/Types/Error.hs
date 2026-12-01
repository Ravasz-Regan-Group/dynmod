{-# LANGUAGE OverloadedStrings #-}

module Types.Error where

import Types.DMModel
import Types.Figures
import TextShow
import qualified Data.Text as T

-- Errors go here to avoid circular import issues. 

-- Errors that might occur when combining parsed VEXLayerExpSpecs with a parsed
-- DMModel in order to make DMExperiments. 
data VEXInvestigationInvalid =
      DuplicatedLayerNames [NodeName]
    | VEXLayerNameNotInDMModel T.Text
    | MatchedModelIsCoarsest T.Text
    | AxesOrderHasRepeats [NodeName]
    | UnknownNodesInAxesOrder [NodeName]
    | NonInputOrPinnedNodesInAxesOrder [NodeName]
    | MultipleAxesNodesFromSingleInput [[NodeName]]
    | ISDPinnedInputsHaveRepeats [NodeName]
    | UnknownNodesInISDPinnedInputs [NodeName]
    | NonInputNodesInISDPinnedInput [NodeName]
    | InValidISDPinnedInputs [(NodeName, NodeState)] T.Text
    | ExcessUnpinnedISDInputs T.Text
--     | BCFSwitchRepeats [NodeName]
    | BCFPhenotypeRepeats [NodeName]
    | UnknownSwitchesInBCFilter [NodeName]
    | UnknownPhenotypesInBCFilter [(NodeName, PhenotypeName)]
    | MismatchedBCFPhenotypes [(PhenotypeName, NodeName, T.Text)]
    | Pulse1FlipDoesNotChangeStartingModelState (NodeName, RealNodeState) 
    | SMSPinnedInputsHaveRepeats [NodeName]
    | UnknownNodesInSMSPinnedInputs [NodeName]
    | NonInputNodesInSMSPinnedInput [NodeName]
    | InValidSMSPinnedInputs [(NodeName, NodeState)] T.Text
    | UnpinnedSMSInputs T.Text
    | NodeAltPinnedInputsHaveRepeats [NodeName]
    | UnknownNodesInNodeAltPinnedInputs [NodeName]
    | NonInputNodesInNodeAltPinnedInput [NodeName]
    | InValidRealPinnedInputs [(NodeName, RealNodeState)] T.Text
    | NodeAltsRepeat [NodeName]
    | UnknownNodesInNodeAlts [NodeName]
    | InputsInNodeAlts [NodeName]
    | InvalidNodeAltLocks [(NodeName, NodeState)] T.Text
    | AbsentSwitchProfiles
    | LimitedInputNodesRepeat [NodeName]
    | UnknownNodesInLimitedInputs [NodeName]
    | LimitedInputsNotInputs [NodeName]
    | LimitedInputsNotTopLevel [NodeName]
    | InvalidInputLimits [(NodeName, [Int], [Int])]
    | KDOEATFlipDoesNotChangeStartingModelState (NodeName, RealNodeState)
    | UnknownNodesInNodeBarChart [NodeName]
    | UnknownOrNonPhenotypedSwitchesInPHBarChart [NodeName]
    | NonInputNodeInInputScan NodeName
    | UnknownNodeInInputScan NodeName
    | DuplicateEnvScanNodeInScan NodeName
    | InputScanNodeNotTopLevel NodeName
    | InValidInputScanStart NodeName Double (Int, Int)
    | InValidInputScanEnd NodeName Double (Int, Int)
    | InvalidInputScanValues NodeName [Double] (Int, Int)
    | KDOEScanLocksRepeat [NodeName]
    | UnknownNodesInKDOEScanLocks [NodeName]
    | InputsInKDOEScanLocks [NodeName]
    | InvalidKDOEScanLocks [(NodeName, NodeState)] T.Text
    | KDOESharedNodesInSteppedAndAlts [NodeName]
    | KDOESharedNodesIn3DVSAndAlts [NodeName]
    | ScanSwitchRepeats [NodeName]
    | UnknownSwitchesInScan [NodeName]
    | NonPhenotypedSwitchesInScan [NodeName]
    | ScanNodeRepeats [NodeName]
    | UnknownScanNodes [NodeName]
--     | StopSwitchRepeats [NodeName]
    | StopPhenotypeRepeats [NodeName]
    | UnknownSwitchesInStopPhenotype [NodeName]
    | UnknownPhenotypesInStopPhenotype [(NodeName, PhenotypeName)]
    | MismatchedStopPhenotypes [(PhenotypeName, NodeName, T.Text)]
    | LoopStopPhenotypes [NodeName]
    | EmptyScanSwitchesAndScanNodes
    | ValidationOutputWithNoPaperValidations
    | PaperValidationsWithNoValidationOutput
    | MissingNodeResponsesAndPhenotypeResponses
    | DuplicateNodeResponseNames [NodeName]
    | DuplicatePhResponseNames [PhenotypeName]
    | DuplicateMatchCommentReferences [T.Text]
    | UnmatchedNamesInMatchComments [T.Text]
    | ObservationTimeWindowsIdentical (Int, Int)
    | ObservationTimeWindowOutsidePulseRange (Int, Int) Int
    | UnknownNodeResponseNode NodeName
    | UnknownPhentoypeResponseSwitch SwitchName
    | UnknownPhentoypeResponsePhenotype PhenotypeName
    | EnvironmentalDefaultHasRepeats [NodeName]
    | UnknownNodesInEnvironmentalDefault [NodeName]
    | NonInputNodesInEnvironmentalDefault [NodeName]
    | InValidRealEnvironmentalDefaultInputs [(NodeName, NodeState)] T.Text
    | MissingEnvironmentalDefaultInputs T.Text
    deriving (Eq, Show, Ord)

vexErrorPrep :: VEXInvestigationInvalid -> T.Text
vexErrorPrep (DuplicatedLayerNames nNames) = "DuplicatedLayerNames: " <>
    T.intercalate ", " nNames
vexErrorPrep (VEXLayerNameNotInDMModel vLN) =
    "VEXLayerNameNotInDMModel: " <> vLN
vexErrorPrep (MatchedModelIsCoarsest mN) = "MatchedModelIsCoarsest: " <> mN
vexErrorPrep (AxesOrderHasRepeats nNms) = "AxesOrderHasRepeats: " <>
    T.intercalate ", " nNms
vexErrorPrep (UnknownNodesInAxesOrder nNms) = "UnknownNodesInAxesOrder: " <>
    T.intercalate ", " nNms
vexErrorPrep (NonInputOrPinnedNodesInAxesOrder nNms) =
    "NonInputOrPinnedNodesInAxesOrder: " <> T.intercalate ", " nNms
vexErrorPrep (MultipleAxesNodesFromSingleInput nNmss) =
    "MultipleAxesNodesFromSingleInput: " <>
        (T.intercalate "\n" . fmap (T.intercalate ", ")) nNmss
vexErrorPrep (ISDPinnedInputsHaveRepeats nNms) =
    "ISDPinnedInputsHaveRepeats: " <> T.intercalate ", " nNms
vexErrorPrep (UnknownNodesInISDPinnedInputs nNms) =
    "UnknownNodesInISDPinnedInputs: " <> T.intercalate ", " nNms
vexErrorPrep (NonInputNodesInISDPinnedInput nNms) =
    "NonInputNodesInISDPinnedInput: " <> T.intercalate ", " nNms
vexErrorPrep (InValidISDPinnedInputs badPairs properPairText) =
    "InValidISDPinnedInputs: " <>
        T.intercalate ", " (showt <$> badPairs) <> properPairText
vexErrorPrep (ExcessUnpinnedISDInputs pChs) =
    "ExcessUnpinnedISDInputs: " <> pChs
-- vexErrorPrep (BCFSwitchRepeats nNms) = "BCFSwitchRepeats: " <>
--     T.intercalate ", " nNms
vexErrorPrep (BCFPhenotypeRepeats nNms) = "BCFPhenotypeRepeats: " <>
    T.intercalate ", " nNms
vexErrorPrep (UnknownSwitchesInBCFilter nNms) =
    "UnknownSwitchesInBCFilter: " <> T.intercalate ", " nNms
vexErrorPrep (UnknownPhenotypesInBCFilter badPairs) =
    "UnknownPhenotypesInBCFilter: " <> T.intercalate ", " (showt <$> badPairs)
vexErrorPrep (MismatchedBCFPhenotypes mismatches) =
    "MismatchedBCFPhenotypes: " <> T.intercalate ", " (showt <$> mismatches)
vexErrorPrep (Pulse1FlipDoesNotChangeStartingModelState badPair) =
    "Pulse1FlipDoesNotChangeStartingModelState: " <> showt badPair
vexErrorPrep (SMSPinnedInputsHaveRepeats nNms) =
    "SMSPinnedInputsHaveRepeats: " <> T.intercalate ", " nNms
vexErrorPrep (UnknownNodesInSMSPinnedInputs nNms) =
    "UnknownNodesInSMSPinnedInputs: " <> T.intercalate ", " nNms
vexErrorPrep (NonInputNodesInSMSPinnedInput nNms) =
    "NonInputNodesInSMSPinnedInput: " <> T.intercalate ", " nNms
vexErrorPrep (InValidSMSPinnedInputs badPairs properPairText) =
    "InValidSMSPinnedInputs: " <>
        T.intercalate ", " (showt <$> badPairs) <> properPairText
vexErrorPrep (UnpinnedSMSInputs pChs) = "UnpinnedSMSInputs: " <> pChs
vexErrorPrep (NodeAltPinnedInputsHaveRepeats nNms) =
    "NodeAltPinnedInputsHaveRepeats: " <> T.intercalate ", " nNms
vexErrorPrep (UnknownNodesInNodeAltPinnedInputs nNms) =
    "UnknownNodesInNodeAltPinnedInputs: " <> T.intercalate ", " nNms
vexErrorPrep (NonInputNodesInNodeAltPinnedInput nNms) =
    "NonInputNodesInNodeAltPinnedInput: " <> T.intercalate ", " nNms
vexErrorPrep (InValidRealPinnedInputs badPairs properPairText) =
    "InValidRealPinnedInputs: " <>
        T.intercalate ", " (showt <$> badPairs) <> properPairText
vexErrorPrep (NodeAltsRepeat nNms) = "NodeAltsRepeat" <> T.intercalate ", " nNms
vexErrorPrep (UnknownNodesInNodeAlts nNms) = "UnknownNodesInNodeAlts: " <>
    T.intercalate ", " nNms
vexErrorPrep (InputsInNodeAlts nNms) = "InputsInNodeAlts: " <>
    T.intercalate ", " nNms
vexErrorPrep (InvalidNodeAltLocks badPairs properPairText) =
    "InvalidNodeAltLocks: " <>
        T.intercalate ", " (showt <$> badPairs) <> properPairText
vexErrorPrep AbsentSwitchProfiles =
    "AbsentSwitchProfiles: " <>
        "There are no SwitchProfiles in the DMMS file, so we cannot make an \
            \environmental input figure. "
vexErrorPrep (LimitedInputNodesRepeat limRepeats) = "LimitedInputNodesRepeat: "
    <> "There are repeats in the LimitedTo nodes: " <>
    T.intercalate ", " limRepeats
vexErrorPrep (UnknownNodesInLimitedInputs nonPresLim) =
    "UnknownNodesInLimitedInputs: " <> T.intercalate ", " nonPresLim
vexErrorPrep (LimitedInputsNotInputs nonInput) = "LimitedInputsNotInputs: " <>
    T.intercalate ", " nonInput
vexErrorPrep (LimitedInputsNotTopLevel nonTopLevel) =
    "LimitedInputsNotTopLevel; The following are part, but not the top level \
    \of, their respective inputs:\n" <> T.intercalate ", " nonTopLevel
vexErrorPrep (InvalidInputLimits oobLimitations) = "InvalidInputLimits; The \
    \following are out-of-bounds for their inputs, together with the ranges \
    \of those inputs: " <> oobText
    where
        oobText = T.intercalate "\n" oobTexts
        oobTexts = oobPrep <$> oobLimitations
        oobPrep :: (NodeName, [Int], [Int]) -> T.Text
        oobPrep (x, y, z) = x <> ", " <> psh y <> ", " <> psh z
            where
                psh = T.pack . show
vexErrorPrep (KDOEATFlipDoesNotChangeStartingModelState (pN, pSt)) =
    "KDOEATFlipDoesNotChangeStartingModelState: " <> showt (pN, pSt)
vexErrorPrep (UnknownNodesInNodeBarChart nNms) =
    "UnknownNodesInNodeBarChart: " <> T.intercalate ", " nNms
vexErrorPrep (UnknownOrNonPhenotypedSwitchesInPHBarChart nNms) =
    "UnknownOrNonPhenotypedSwitchesInPHBarChart: " <> T.intercalate ", " nNms
vexErrorPrep (NonInputNodeInInputScan nName) =
    "NonInputNodeInInputScan: " <> nName
vexErrorPrep (UnknownNodeInInputScan nName) =
    "UnknownNodeInInputScan: " <> nName
vexErrorPrep (DuplicateEnvScanNodeInScan nName) =
    "DuplicateEnvScanNodeInScan: " <> nName
vexErrorPrep (InputScanNodeNotTopLevel nName) =
    "InputScanNodeNotTopLevel: " <> nName
vexErrorPrep (InValidInputScanStart nName startSt rnge) =
    "InValidInputScanStart: " <> nName <> ": " <> showt startSt <>
        "; actual range: " <> showt rnge
vexErrorPrep (InValidInputScanEnd nName startSt rnge) =
    "InValidInputScanEnd: " <> nName <> ": " <> showt startSt <>
        "; actual range: " <> showt rnge
vexErrorPrep (InvalidInputScanValues nName oobSteps rnge) =
    "InvalidInputScanValues: " <> nName <> ": " <> showt oobSteps <>
        "; actual range: " <> showt rnge
vexErrorPrep (KDOEScanLocksRepeat nNms) =
    "KDOEScanLocksRepeat" <> T.intercalate ", " nNms
vexErrorPrep (UnknownNodesInKDOEScanLocks nNms) =
    "UnknownNodesInKDOEScanLocks: " <> T.intercalate ", " nNms
vexErrorPrep (InputsInKDOEScanLocks nNms) = "InputsInKDOEScanLocks: " <>
    T.intercalate ", " nNms
vexErrorPrep (InvalidKDOEScanLocks badPairs properPairText) =
    "InvalidKDOEScanLocks: " <>
        T.intercalate ", " (showt <$> badPairs) <> properPairText
vexErrorPrep (KDOESharedNodesInSteppedAndAlts sharedNodeAlts) =
    "KDOESharedNodesInSteppedAndAlts: " <>
        T.intercalate ", " sharedNodeAlts
vexErrorPrep (KDOESharedNodesIn3DVSAndAlts sharedNodeAlts) =
    "KDOESharedNodesIn3DVSAndAlts: " <>
        T.intercalate ", " sharedNodeAlts
vexErrorPrep (ScanSwitchRepeats nNms) = "ScanSwitchRepeats: " <>
    T.intercalate ", " nNms
vexErrorPrep (UnknownSwitchesInScan nNms) =
    "UnknownSwitchesInScan: " <> T.intercalate ", " nNms
vexErrorPrep (NonPhenotypedSwitchesInScan nNms) =
    "NonPhenotypedSwitchesInScan: " <> T.intercalate ", " nNms
vexErrorPrep (ScanNodeRepeats nNms) =
    "ScanNodeRepeats: " <> T.intercalate ", " nNms
vexErrorPrep (UnknownScanNodes nNms) =
    "UnknownScanNodes: " <> T.intercalate ", " nNms
-- vexErrorPrep (StopSwitchRepeats nNms) = "StopSwitchRepeats: " <>
--     T.intercalate ", " nNms
vexErrorPrep (StopPhenotypeRepeats nNms) = "StopPhenotypeRepeats: " <>
    T.intercalate ", " nNms
vexErrorPrep (UnknownSwitchesInStopPhenotype nNms) =
    "UnknownSwitchesInStopPhenotype: " <> T.intercalate ", " nNms
vexErrorPrep (UnknownPhenotypesInStopPhenotype badPairs) =
    "UnknownPhenotypesInStopPhenotype: " <>
        T.intercalate ", " (showt <$> badPairs)
vexErrorPrep (MismatchedStopPhenotypes mismatches) =
    "MismatchedStopPhenotypes: " <> T.intercalate ", " (showt <$> mismatches)
vexErrorPrep (LoopStopPhenotypes loopPhNames) = "LoopStopPhenotypes: " <> 
    "Only point phenotypes may be stop conditions: " <>
    T.intercalate ", " (showt <$> loopPhNames)
vexErrorPrep EmptyScanSwitchesAndScanNodes = "EmptyScanSwitchesAndScanNodes: "
    <> "At least one ScanSwitch or ScanNode is needed"
vexErrorPrep ValidationOutputWithNoPaperValidations =
    "ValidationOutputWithNoPaperValidations: "
    <> "Add a Validation blocks to at least one experiment"
vexErrorPrep PaperValidationsWithNoValidationOutput =
    "PaperValidationsWithNoValidationOutput: "
    <> "Add a Validation output to this LayerParameters block"
vexErrorPrep MissingNodeResponsesAndPhenotypeResponses =
    "MissingNodeResponsesAndPhenotypeResponses: "
    <> "A Validation block need at least one NodeResponse or one\
        \ PhenotypeResponse"
vexErrorPrep (DuplicateNodeResponseNames nNames) ="DuplicateNodeResponseNames: "
    <> T.intercalate ", " (showt <$> nNames)
vexErrorPrep (DuplicatePhResponseNames phNames) = "DuplicatePhResponseNames: "
    <> T.intercalate ", " (showt <$> phNames)
vexErrorPrep (DuplicateMatchCommentReferences refs) =
    "DuplicateMatchCommentReferences: "
    <> T.intercalate ", " (showt <$> refs)
vexErrorPrep (UnmatchedNamesInMatchComments refs) =
    "UnmatchedNamesInMatchComments: "
    <> T.intercalate ", " (showt <$> refs)
vexErrorPrep (ObservationTimeWindowsIdentical intP) =
    "ObservationTimeWindowsIdentical: " <> showt intP
vexErrorPrep (ObservationTimeWindowOutsidePulseRange iptRange i) =
    "ObservationTimeWindowOutsidePulseRange: " <> showt iptRange <> " " <>
        showt i
vexErrorPrep (UnknownNodeResponseNode nName) =
    "UnknownNodeResponseNode: " <> showt nName
vexErrorPrep (UnknownPhentoypeResponseSwitch swName) =
    "UnknownPhentoypeResponseSwitch: " <> showt swName
vexErrorPrep (UnknownPhentoypeResponsePhenotype phName) =
    "UnknownPhentoypeResponsePhenotype: " <> showt phName
vexErrorPrep (EnvironmentalDefaultHasRepeats defERepeats) =
    "EnvironmentalDefaultHasRepeats: " <> T.intercalate ", "
        (showt <$> defERepeats)
vexErrorPrep (UnknownNodesInEnvironmentalDefault nonPresentDefE) =
    "UnknownNodesInEnvironmentalDefault: " <> T.intercalate ", "
        (showt <$> nonPresentDefE)
vexErrorPrep (NonInputNodesInEnvironmentalDefault nonInputNs) =
    "NonInputNodesInEnvironmentalDefault: " <> T.intercalate ", "
        (showt <$> nonInputNs)
vexErrorPrep (InValidRealEnvironmentalDefaultInputs oobInputs properInputs) =
    "InValidRealEnvironmentalDefaultInputs: " <>
        T.intercalate ", " (showt <$> oobInputs) <> properInputs
vexErrorPrep (MissingEnvironmentalDefaultInputs missingInputErrT) =
    "MissingEnvironmentalDefaultInputs: " <> missingInputErrT





