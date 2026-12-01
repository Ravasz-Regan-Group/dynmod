{-# LANGUAGE OverloadedStrings #-}

module Types.VEXInvestigation where

import Utilities
import Types.DMModel
import Types.Simulation
import TextShow
import TextShow.Data.Char (showbLitString)
import Types.Figures
import qualified Data.Text as T
import qualified Data.Bimap as BM
import qualified Data.Vector.Unboxed as U
import qualified Data.Bifunctor as BF
import qualified Data.List.NonEmpty as NL
import qualified Data.List as L
import Data.Maybe (fromJust)

-- Parsed types from VEX files, before validation with a parsed DMMS file.

type VEXInvestigation = (FilePath, [VEXLayerExpSpec])

data VEXLayerExpSpec = VEXLayerExpSpec {
      vexLayerName :: ModelName
    , sampling :: Sampling
    , vexISpaceSpec :: Maybe ISFSpec -- Should dynmod create a 5D figure?
    , vexExperiments :: [VEXExperiment]
    , vexValidationOP :: Maybe VEXValidationOutput
    } deriving (Eq, Show)

-- How should dynmod handle finding or loading the attractors of the DMModel?
data Sampling = SampleOnly SamplingParameters
              | ReadOnly FilePath
              | ReadAndSample SamplingParameters FilePath
              deriving (Eq, Show)

-- In a 5D figure, the order of axes is: x, y, z, w, v. The first five elements
-- of the [NodeName] will be so assigned. Any excess will be ignored and any
-- unspecified axes will be assigned by parsing order of the relevant DMNodes
data ISFSpec = ISFSpec { axesOrdering :: [NodeName]
                       , bcFilter :: Maybe BarcodeFilter
                       , pinnedInputs :: [(NodeName, Int)]
                       } deriving (Eq, Show)

data VEXExperiment = VXTC VEXTimeCourse
                   | TXSC VEXScan
                   deriving (Eq, Show)

-- TimeCourses
data VEXTimeCourse =
-- A parsed GeneralExperiment{}.
    GeneralTC InitialEnvironment
              ExperimentStep
             [VEXInputPulse]
             (Maybe VEXPaperValidation)
              VEXTCCommonMeta
-- A parsed Pulse1{}.
    | Pulse1 (Duration, Duration) -- t_0 and t_end
              InitialEnvironment
              Duration -- pulse duration
             (NodeName, RealNodeState)
              VEXTCCommonMeta
-- A parsed KDOE{}.
    | KnockDOverE (Duration, Duration) -- t_0 and t_end
                   InitialEnvironment
                   Duration -- pulse duration
                  [NodeAlteration]
                   VEXTCCommonMeta
-- A parsed KDOEAtTransition
    | KDOEAtTransition (Duration, Duration) -- t_0 and t_end
                        InitialEnvironment
                        Duration -- pulse duration
                       (NodeName, RealNodeState)
                       [NodeAlteration]
                        VEXTCCommonMeta
    deriving (Eq, Show)

data VEXTCCommonMeta = VEXTCCMeta ExperimentReps
                                  FigKinds
                                  ManualSeed
                                  ManualName
                                  DoWriteResults
    deriving (Eq, Show)

-- An integer suppllied when the user wants to manually specify an experiment's
-- RPNG seed for reproducibility purposes. 
type ManualSeed = Maybe Int
type ManualName = Maybe T.Text
-- Do we write the DMExperiment results to a csv?
type DoWriteResults = Bool

data VEXInputPulse = VEXInPt
    { vexRealInputCoord :: [(NodeName, RealNodeState)]
    , vexNodeAlterations :: [NodeAlteration]
    , vexInputDuration :: Duration
    } deriving (Eq, Show)

data VEXValidationOutput = VEXValidationOutput {
-- The inputs, and their states, which are set as the default across all of the
-- PaperValidations in the VEX file, so we know to display any chages to this
-- default environment in output figures. As a reminder: some inputs are
-- composed of mutiple boolean DMNodes as opposed to a single integer valued
-- DMNodes for bullshit legacy reasons. Note that these defaults must be
-- integer-valued. 
      vexEnvDefault :: [(NodeName, NodeState)]
    , vexDoAllFigures :: Bool
    , vexDoFailureFigures :: Bool
    } deriving (Eq, Show)

data VEXPaperValidation = VEXPValue (NL.NonEmpty VEXObservationPair)
                                    Int
                                    T.Text
                          deriving (Eq, Show)

data VEXTCExpKind =
      VP1
    | VKDOE
    | VKDOEAtTr
    | VGenExp (Maybe (VEXPaperValidation, VEXValidationOutput, [VEXInputPulse]))
    deriving (Eq, Show)

-- We don't know which NodeResponses or PhenotypeResponse will have 
-- MatchComments in the VEX file, so the initial parse puts them in the
-- VEXObservationPair
data VEXObservationPair = VEXObsPair 
    T.Text -- vexObsPairName
    (Int, Int) -- timeWindows
    [VEXNodeResponse] -- nodeResponses
    [VEXPhenotypeResponse] -- phenotypeResponses
    T.Text -- GeneralNotes
    [(T.Text, T.Text)] -- [DMNode or Phenotype name and their MatchComment]
    deriving (Eq, Show)

data VEXPhenotypeResponse = VPhResp SwitchName
                                    PhenotypeName
                                    VEXResponse
                                    T.Text
                                    T.Text
                    deriving (Eq, Show)

data VEXNodeResponse = VNResp NodeName
                              VEXResponse
                              T.Text
                              T.Text
                    deriving (Eq, Show)
                              
data VEXResponse = VUp
                 | VUpNs
                 | VDown
                 | VDownNs
                 | VNoChange
                 deriving (Eq, Show)

instance TextShow VEXResponse where
    showb VUp = "UP"
    showb VUpNs = "UP_NS"
    showb VDown = "DOWN"
    showb VDownNs = "DOWN_NS"
    showb VNoChange = "NO_CHANGE"


-- Scans
data VEXScan = VEXScan
    ScanKind
    InitialEnvironment
    (Maybe ScanName)
    [NodeAlteration]
    [(NodeName, RealNodeState)]-- Start runs at real-valued inputs. 
    Max_N
    Relevant_N
    -- StopPhenotypes: Stop a run and restart if you hit one. 
    [(NodeName, PhenotypeName)]
    ExperimentStep
    PlottingNodes
    DoWriteResults
    deriving (Eq, Show)

-- Optional manual Scan name.
type ScanName = T.Text

-- Maximum length of a given run. 
type Max_N = Int
-- The number of total network steps we need to collect. Restart the scan as
-- many times as necessary to reach requiredSteps. 
type Relevant_N = Int

-- Types for figures. Also, for EnvScan, KDOEScan, and EnvKDOEScan Scans, always
-- plot the average time-to-stop for each stop Phenotype. The x-axis for these
-- is always the scan steps, whatever those are. TwoDEnvScan and ThreeDEnvScan
-- are heat maps. 

type PlottingNodes = ([ScanSwitch], [ScanNode])

-- Which Switches' time-spent in each Phenotype distribution figure to plot. 
-- If some of the Phenotypes are loops, also plot how many loops were completed.
type ScanSwitch = NodeName
-- Which loop-Phenotype-and-errors' time-spent distribution figure to plot over
-- the course of the Scan. (Implement later --Pete Regan, April 2nd, 2024). 
-- type CycleErrors = (Phenotype, (CycleErrorName, [SubSpace]))
-- type CycleErrorName = T.Text

-- Which DMNodes average values to plot. 
type ScanNode = NodeName

data ScanKind =
      EnvSc EnvScan
    | KDOESc KDOEScan
    | EnvKDOEScan EnvScan KDOEScan XAxis
    | TwoDEnvScan EnvScan EnvScan DoOverlayValues (Maybe KDOEScan)
    | ThreeDEnvScan EnvScan
                    EnvScan
                    EnvScan
                    DoOverlayValues
                    [WildTypeVsMutantAlt]
    deriving (Eq, Show)

-- Do we overlay the values of a heat map onto the figure?
type DoOverlayValues = Bool

-- To distinguish from the Scan's regular node alterations
type WildTypeVsMutantAlt = NodeAlteration

-- In the list of 2D figures produced in a EnvKDOEScan, which variable is the
-- x-axis in each figure. The other will then be the variable which increments
-- in each figure. Defaults to KDOEX
data XAxis = EnvX
           | KDOEX
            deriving (Eq, Show)

instance TextShow XAxis where
    showb EnvX = showbLitString "EnvX"
    showb KDOEX = showbLitString "KDOEX"


data EnvScan =
-- Specify directly which input levels to scan. 
-- NodeName of the first DMNode in an input [[DMNode]]
    StepSpecESC NodeName [Double]
  | RangeESC NodeName
-- Start state, which might be any on the whole range of the input, and so not
-- necessarily a valid NodeState. 
             Double
             Double -- End state, ditto
             ScanSteps -- Steps to get there
  | WholeESC NodeName ScanSteps -- Scan over the whole input range. 
    deriving (Eq, Show)

envScanInputName :: EnvScan -> NodeName
envScanInputName (StepSpecESC nName _) = nName
envScanInputName (RangeESC nName _ _ _) = nName
envScanInputName (WholeESC nName _) = nName

-- All of the DMNodes in the ScanSteps Tuple will be probabilistically locked to
-- the specified states in sync, at the number of probabilities specified. 
data KDOEScan =
-- Specify directly which probabilities to scan. 
    StepSpecKDOESC [(NodeName, NodeState)] [Probability]
-- Pick two probabilities and the number of steps to get from one to the other. 
  | RangeKDOESC [(NodeName, NodeState)] Probability Probability ScanSteps
-- Start at 0% and get to 100% over the number of steps specified. 
  | WholeKDOESC [(NodeName, NodeState)] ScanSteps
    deriving (Eq, Show)

-- Sometimes VEX file will an ExperimentStep of NonBiasedAsynchronousExpStepper,
-- and we will ignore and BiasOrderFirst or BiasOrderLast from the DMMS file. 
-- We will alewt the user that we are doing this so that no confusion ensues. 
-- vexExpStepper extracts the ExperimentStep for us. 

vexExpStepper :: VEXExperiment -> ExperimentStep
vexExpStepper (VXTC (GeneralTC _ expStep _ _ _)) = expStep
vexExpStepper (VXTC _) = SynchronousExpStepper
vexExpStepper (TXSC (VEXScan _ _ _ _ _ _ _ _ expStep _ _)) = expStep

type ScanSteps = Int -- The number of steps from min to max in a Scan. 

-- Base types needed in all of Types.DMInvestigation

data InitialEnvironment = InEnv
    { initCoord :: [(NodeName, NodeState)] -- Every input, pinned
-- BarcodeFilter to set the starting Attractor(s) for the experiment. 
    , initFilters :: Maybe BarcodeFilter
    } deriving (Eq, Show)

data ExperimentStep = SynchronousExpStepper
                    | NoisyExpStepper Probability
                    | BiasedAsynchronousExpStepper
                    | NonBiasedAsynchronousExpStepper
                    | AsynchronousSingleExpStepper
                    deriving (Eq, Show, Ord)

instance TextShow ExperimentStep where
    showb SynchronousExpStepper = showbLitString "SynchronousExpStepper"
    showb (NoisyExpStepper prob) = showbLitString "NoisyExpStepper " <>
                                                                    showb prob
    showb BiasedAsynchronousExpStepper =
        showbLitString "BiasedAsynchronousExpStepper"
    showb NonBiasedAsynchronousExpStepper =
        showbLitString "NonBiasedAsynchronousExpStepper"
    showb AsynchronousSingleExpStepper =
        showbLitString "AsynchronousSingleExpStepper"

type ExperimentReps = Int

data FigKinds = FigKinds {
      nodeTimeCourse :: DoNodeTimeCourse
    , phenotypeTimeCourse :: DoPhenotypeTimeCourse
    , nodeAvgBars :: AvgBChartNodes
    , phenotypeAvgBars :: AvgBChartSwitches
    } deriving (Eq, Show)

type DoNodeTimeCourse = Bool
type DoPhenotypeTimeCourse = Bool
type AvgBChartNodes = [NodeName]
type AvgBChartSwitches = [NodeName]

-- Default FigKinds
defFigKinds :: FigKinds
defFigKinds = FigKinds True False [] []

-- Necessary functions

-- Consume a stack of environmental inputs, a LayerNameIndexBimap, and a list of
-- user pinning choices, and produce a Vector to set those inputs in a LayerVec,
-- optionally after a real-valued input is stochastically set. 
mkPinnedVec :: (Num a, U.Unbox a)
            => [[DMNode]]
            -> LayerNameIndexBimap
            -> [(NodeName, a)]
            -> U.Vector (NodeIndex, a)
mkPinnedVec inPts lniBMap pinnedIs = pinnedVec
    where
        pinnedVec = U.fromList $ (BF.first (lniBMap BM.!)) <$> choiceAssocs
        choiceAssocs = concat $ pickStates pinnedIs <$> fixedINs
        fixedINs = L.filter (picker pinnedIs) inPts
        picker pIs nodeStack = any (`elem` (fst <$> pIs)) $
            (nodeName . nodeMeta) <$> nodeStack

-- Consume a List of user pinning choices, a [DMNode] which constitutes a
-- single pinned environmental input, and produce the NodeName-NodeState pairs
-- which represent that pinning in the in the input nodes. 
pickStates :: (Num a, U.Unbox a)
           => [(NodeName, a)]
           -> [DMNode]
           -> [(NodeName, a)]
pickStates inputChoices nodeStack = pickState keyChoice nodeStack
    where
        -- Find the pinning choice relevant to this input
        keyChoice = fromJust $ L.find (findChoice stackNames) inputChoices
        findChoice nNames (nName, _) = nName `elem` nNames
        stackNames = (nodeName . nodeMeta) <$> nodeStack

-- Remember that single-node inputs might be integer-valued, and so must be
-- dealt with separately. 
pickState :: (Num a, U.Unbox a) => (NodeName, a) -> [DMNode] -> [(NodeName, a)]
pickState iChoice@(inputName, _) ns = case L.length ns of
    1 -> [iChoice]
    _ -> (zip zeroNodes $ repeat 0) <> [iChoice] <> (zip oneNodes $ repeat 1)
        where
            zeroNodes = take choiceIndex stackNames
            oneNodes = drop (choiceIndex + 1) stackNames
            choiceIndex = (fromJust . L.findIndex (== inputName)) stackNames
            stackNames = (nodeName . nodeMeta) <$> ns

-- Pretty print the possible real-valued pinnings for environmental inputs. 
realTextInputOptions :: [[DMNode]] -> T.Text
realTextInputOptions inPtNDs = T.intercalate "\n" $ realTxtInputOpt <$> inPtNDs
    where
        realTxtInputOpt :: [DMNode] -> T.Text
        realTxtInputOpt [] = T.empty
        realTxtInputOpt [n] = nName <> theRange
            where
                theRange = ":x, x ∈ [0, " <> showt nRange <> "]"
                (nName, nRange) = nodeRange n
        realTxtInputOpt ns = T.intercalate "\n" $ firstRange:
            (otherOpts <$> rNS)
            where
                otherOpts nN = nN <> ":x, x ∈ (0,1]"
                firstRange = head rNS <> ":x, x ∈ [0,1]"
                rNS = L.reverse $ (nodeName . nodeMeta) <$> ns

-- Pretty print the possible integer-valued pinnings for environmental inputs. 
intTextInputOptions :: [[DMNode]] -> T.Text
intTextInputOptions inPtNDs = T.intercalate "\n" $ intTxtInputOpt <$> inPtNDs
    where
        intTxtInputOpt :: [DMNode] -> T.Text
        intTxtInputOpt [] = T.empty
        intTxtInputOpt [n] = nName <> theRange
            where
                theRange = ":x, x ∈ " <> showt [0..nRange]
                (nName, nRange) = nodeRange n
        intTxtInputOpt ns = T.intercalate "\n" $ firstRange:
            (otherOpts <$> rNS)
            where
                otherOpts nN = nN <> ":x, x ∈ (0,1]"
                firstRange = head rNS <> ":x, x ∈ [0,1]"
                rNS = L.reverse $ (nodeName . nodeMeta) <$> ns

-- Is an input pinned within its valid range?
isInBand :: (Num a, Ord a)
         => [[(NodeName, Int)]]
         -> (NodeName, a)
         -> Bool
isInBand inOpts (pinName, pinState) = case nodeOptsStates of
    [] -> False
-- If there is only one NodeName match, that means it is a binary node which is
-- part of a mulit-node input, and also not the bottom of such an input stack.
-- Otherwise it would show up at least twice. Thus, the bottom of the range is
-- taken by the node below it in the stack and the correct range is exclusive on
-- that end. 
    [i] -> pinState > (fromIntegral i - 1) &&
           pinState <= (fromIntegral i)
    is -> pinState >= ((fromIntegral . minimum) is) &&
          pinState <= ((fromIntegral . maximum) is) 
    where
        nodeOptsStates = snd <$> nodeOpts
        nodeOpts = filter ((==) pinName . fst) $ mconcat inOpts

-- Calculate the possible integer pinnings for environmental inputs. 
inputOptions :: [[DMNode]] -> [[(NodeName, Int)]]
inputOptions inPtNDs = inputOpt <$> inPtNDs
    where
        inputOpt :: [DMNode] -> [(NodeName, Int)]
        inputOpt [] = []
        inputOpt [n] = zip (repeat nName) [0..nRange]
            where (nName, nRange) = nodeRange n
        inputOpt ns = (head rNS, 0):(zip rNS $ L.repeat 1)
            where rNS = L.reverse $ (nodeName . nodeMeta) <$> ns


