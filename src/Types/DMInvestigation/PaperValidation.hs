{-# LANGUAGE OverloadedStrings #-}


module Types.DMInvestigation.PaperValidation
    ( PaperValidation(..)
    , ObservationPair(..)
    , ValidationOutput(..)
    , NodeResponse(..)
    , PhenotypeResponse(..)
    , ExpectedResponse(..)
    , SimulatedResponse(..)
    , ExpSignificant(..)
    , ExpDirectionOK(..)
    , PMID
    , IntNodeAlteration(..)
    , InputPulse(..)
    , responseResults
    , ValidationData(..)
    , mkInputPulse
    , mkRealInputCoordinate
    , mkIntNodeAlterations
    , nodeAltName
    , txtNodeLockOpts
    , mkPaperValidation
    , mkValidationOutput
    ) where

import Types.DMModel
import Types.Simulation
import Types.Figures
import Types.VEXInvestigation
import Utilities
import Types.Error
import Data.Validation
import qualified Data.HashMap.Strict as M
import qualified Data.Bimap as BM
import qualified Data.Vector as B
import qualified Data.Vector.Unboxed as U
import qualified Data.Text as T
import TextShow
import TextShow.Data.Char (showbLitString)
import Statistics.Types
import Statistics.Test.Types
import Statistics.Distribution.StudentT
import qualified Data.List.NonEmpty as NL
import qualified Data.List as L
import Data.Maybe (mapMaybe, catMaybes, fromJust)
import Data.Tuple (swap)
import qualified Data.Bifunctor as BF


-- A PaperValidation is a validation of our model against a paper, referenced
-- by PubMed ID and using at least one figure as our basis of comparison. A VEX
-- file may have a PaperValidation attached to any of its General TimeCourse
-- experiments, but if any PaperValidations exist, there must also be a
-- ValidationOutput in its local VEXLayerExpSpec, to coordinate what figures get
-- produced from the PaperValidation checks. 
data PaperValidation = PaperValidation {
      obsPairs :: NL.NonEmpty ObservationPair -- Must not be empty
    , pValPMID :: PMID
    , pValCellTypes :: T.Text -- The cell types involved in this paper
    } deriving (Eq, Show)

instance TextShow PaperValidation where
    showb (PaperValidation obsPs pmid pVCTs) = showbLitString "PaperValidation"
        <> showbSpace <> showbLitString "{"
        <> showbLitString "obsPairs = " <> (showbList . NL.toList) obsPs
        <> showbCommaSpace
        <> showbLitString "pValPMID = " <> showb pmid <> showbCommaSpace
        <> showbLitString "pValCellTypes = " <> showb pVCTs
        <> showbLitString "}"

type PMID = Int -- PubMed ID

-- An ObservationPair is an encoding of a figure from a paper, that we will
-- check when we run the GeneralTC it is attached to. 
-- The [NodeResponse] and [PhenotypeResponse] may not both be empty. 
data ObservationPair = ObservationPair {
      obsPairName :: T.Text
    , timeWindows :: (Int, Int)
    , nodeResponses :: [NodeResponse]
    , phenotypeResponses :: [PhenotypeResponse]
    , obsPairNotes :: T.Text
-- Which inputs do the control and experimental InputPulses have in common, but
-- which are different from the VEX file EnvironmentalDefault? 
    , backgroundEnvironment :: RealInputCoord
-- Which inputs are different from the VEX file EnvironmentalDefault, and
-- also change from the control to environment time windows? 
    , backgroundEnvDiff :: (RealInputCoord, RealInputCoord)
-- What NodeAlterations are the same in the control and experiment time windows?
    , backgroundNodeAlts :: [NodeAlteration]
-- What NodeAlterations are different from the control time window to the
-- experiment time window? 
    , nodeAlterationDiff :: [(Maybe NodeAlteration, Maybe NodeAlteration)]
    } deriving (Eq, Show)

instance TextShow ObservationPair where
  showb (ObservationPair obsPName
                         (i, j)
                         nResps
                         phResps
                         obsPNotes
                         bgEnv
                         bgDiff
                         bgNAlts
                         nAlts) =
    showbLitString "ObservationPair" <> showbSpace <> showbLitString "{" <>
    showbLitString "obsPairName = " <> showb obsPName <> showbCommaSpace <>
    showbLitString "timeWindows = " <> showbParen True twshb <>
    showbCommaSpace <>
    showbLitString "nodeResponses = " <> showbList nResps <>
    showbCommaSpace <>
    showbLitString "phenotypeResponses = " <> showbList phResps <>
    showbCommaSpace <>
    showbLitString "obsPairNotes = " <> showb obsPNotes <>
    showbCommaSpace <>
    showbLitString "backgroundEnvironment = " <> showb bgEnv <>
    showbCommaSpace <>
    showbLitString "backgroundEnvDiff = " <> showb bgDiff <>
    showbCommaSpace <>
    showbLitString "backgroundNodeAlts = " <> showbList bgNAlts <>
    showbCommaSpace <>
    showbLitString "nodeAlterationDiff = " <> showbList nAlts <>
    showbLitString "}"
      where
        twshb = showb i <> showbCommaSpace <> showb j


-- The expected response of a DMNode, Phenotye, or PhenotypeError in a
-- PaperValidation. 
data NodeResponse = NodeResponse {
      nRespName :: NodeName
    , nRespResponse :: ExpectedResponse
    , nRespFigureRef :: T.Text
    , nRespFigComment :: T.Text
    , nMatchComment :: Maybe T.Text
    } deriving (Eq, Show)

instance TextShow NodeResponse where
    showb (NodeResponse nName resp figRef figComment mMComm) =
        showbLitString "NodeResponse" <> showbSpace <> showbLitString "{" <>
        showbLitString "nRespName = " <> showb nName <> showbCommaSpace <>
        showbLitString "nRespResponse = " <> showb resp <> showbCommaSpace <>
        showbLitString "nRespFigureRef = " <> showb figRef <> showbCommaSpace <>
        showbLitString "nRespFigComment = " <> showb figComment <>
        showbCommaSpace <> (maybe (showbLitString "") showb mMComm) <>
        showbLitString "}"
        

data PhenotypeResponse = PhenotypeResponse {
      phRespSwitch :: SwitchName
    , phRespName :: PhenotypeName
    , phRespResponse :: ExpectedResponse
    , phRespFigureRef :: T.Text
    , phRespFigComment :: T.Text
    , phMatchComment :: Maybe T.Text
    } deriving (Eq, Show)

instance TextShow PhenotypeResponse where
    showb (PhenotypeResponse swName phName resp fRef figComment mMComm) =
        showbLitString "PhenotypeResponse" <> showbSpace <>
        showbLitString "{" <>
        showbLitString "phRespSwitch = " <> showb swName <> showbCommaSpace <>
        showbLitString "phRespName = " <> showb phName <> showbCommaSpace <>
        showbLitString "phRespResponse = " <> showb resp <> showbCommaSpace <>
        showbLitString "phRespFigureRef = " <> showb fRef <> showbCommaSpace <>
        showbLitString "phRespFigComment = " <> showb figComment <>
        showbCommaSpace <> (maybe (showbLitString "") showb mMComm) <>
        showbLitString "}"

-- The expected response of the simulated DMNode or Phenotype to the experiment. 
data ExpectedResponse = Up
              | UpNs
              | Down
              | DownNs
              | NoChange
              deriving (Eq, Show)

instance TextShow ExpectedResponse where
    showb Up = "UP"
    showb UpNs = "UP_NS"
    showb Down = "DOWN"
    showb DownNs = "DOWN_NS"
    showb NoChange = "NO_CHANGE"

-- The simulated response of an experiment. 
data SimulatedResponse = SUp
                       | SUpSmall
                       | SUpNs
                       | SDown
                       | SDownSmall
                       | SDownNs
                       | SNoChange
              deriving (Eq, Show)

instance TextShow SimulatedResponse where
    showb SUp = "SUp"
    showb SUpSmall = "SUpSmall"
    showb SUpNs = "SUpNs"
    showb SDown = "SDown"
    showb SDownSmall = "SDownSmall"
    showb SDownNs = "SDownNs"
    showb SNoChange = "SNoChange"

data ValidationOutput = ValidationOutput {
-- The inputs, and their states, which are set as the default across all of the
-- PaperValidations in the LayerExpSpec, so we know to display any chages to
-- this default environment in output figures. As a reminder: some inputs are
-- composed of mutiple boolean DMNodes as opposed to a single integer valued
-- DMNodes for bullshit legacy reasons. Note that these defaults must be
-- integer-valued. 
      envDefault :: U.Vector (NodeIndex, NodeState)
    , doAllFigures :: Bool
    , doFailureFigures :: Bool
    } deriving (Eq, Show)

-- The bundle of data and averages we need to make PaperValidation figures. The
-- Lists are the separate pulses of the experiment. 
data ValidationData = ValData {
      nodeRawVD :: [B.Vector (U.Vector RealNodeState)]
    , nodeStatsVD :: [B.Vector (RealNodeState, StdDev)]
    , phenotypeRawVD :: [M.HashMap PhenotypeName (U.Vector Double)]
    , phenotypeStatsVD :: [M.HashMap PhenotypeName (Double, StdDev)]
    } deriving (Eq, Show)

-- data LayerResult = LayerResult
--     { layerResultMM :: ModelMapping
--     , layerResultML :: ModelLayer
--     , layerResultERs :: [ExperimentResult]
--     , layerResultIB :: Maybe InputBundle -- Should dynmod create a 5D figure?
--     } deriving (Eq, Show)

mkPaperValidation :: ModelMapping
                  -> ModelLayer
                  -> (VEXPaperValidation, VEXValidationOutput, [VEXInputPulse])
                  -> Validation [VEXInvestigationInvalid] PaperValidation
mkPaperValidation mM mL (vexPVal, vexValOp, vexIptPulses) = PaperValidation
     <$> traverse (mkObservationPair mM mL vexValOp vexIptPulses) vexObsPs
     <*> pure pMID
     <*> pure cTypes
    where
        VEXPValue vexObsPs pMID cTypes = vexPVal

mkObservationPair :: ModelMapping
                  -> ModelLayer
                  -> VEXValidationOutput
                  -> [VEXInputPulse]
                  -> VEXObservationPair
                  -> Validation [VEXInvestigationInvalid] ObservationPair
mkObservationPair mM mL vexValOP vexPlss vObsPair = case (valOPVal, plssVal) of
  (Failure _, Failure _) -> Failure []
  (Success _, Failure _) -> Failure []
  (Failure _, Success _) -> Failure []
  (Success valOP, Success iptPulses) -> ObservationPair
    <$> pure vObsPN
    <*> pure vTWs
    <*> traverse (uncurry (mkNodeResponses mL)) vNRespPairs
    <*> traverse (uncurry (mkPhResponses mM)) vPhRespPairs
    <*> pure vGNotes
    <*> pure (mkBackgroundEnv envDefVec controlRICoord experimentRICoord)
    <*> pure (U.foldr (findEnvDiff controlRICoord experimentRICoord)
                                                            accPair envDefVec)
    <*> pure (nodeAltBackground lniBMap controlINAlt experimentINAlt)
    <*> pure (mkNodeAltDiff lniBMap controlINAlt experimentINAlt)
    where
      accPair = (U.empty, U.empty)
      (controlINAlt, experimentINAlt) = isoBimap intNodeAlterations conExpPulses
      (controlRICoord, experimentRICoord) = isoBimap realInputCoord conExpPulses
      conExpPulses = isoBimap (iptPulses L.!!) vTWs
      envDefVec = envDefault valOP
      vPhRespPairs = (\x -> (((matchMap M.!?) . getVRPhNm) x, x)) <$> vPhResps
      getVRPhNm (VPhResp _ phNm _ _ _) = phNm
      vNRespPairs = (\x -> (((matchMap M.!?) . getVRNNm) x, x)) <$> vNResps
      getVRNNm (VNResp nNm _ _ _) = nNm
      matchMap = M.fromList matchComments
      VEXObsPair vObsPN vTWs vNResps vPhResps vGNotes matchComments = vObsPair
      LayerSpecs lniBMap _ _ _ = layerPrep mL
  where
    plssVal = traverse (mkInputPulse mL) vexPlss
    valOPVal = mkValidationOutput mL vexValOP


mkNodeResponses :: ModelLayer -> Maybe T.Text -> VEXNodeResponse
                -> Validation [VEXInvestigationInvalid] NodeResponse
mkNodeResponses mL mMatchComment (VNResp nName vResp figRef figComment)
    | (nName `notElem` mlNodeNames) = Failure [UnknownNodeResponseNode nName]
    | otherwise = Success $
        NodeResponse nName (toResp vResp) figRef figComment mMatchComment
    where
        mlNodeNames = (fmap (nodeName . nodeMeta) . layerNodes) mL

toResp :: VEXResponse -> ExpectedResponse
toResp VUp = Up
toResp VUpNs = UpNs
toResp VDown = Down
toResp VDownNs = DownNs
toResp VNoChange = NoChange

mkPhResponses :: ModelMapping -> Maybe T.Text -> VEXPhenotypeResponse
              -> Validation [VEXInvestigationInvalid] PhenotypeResponse
mkPhResponses mM mMatchComment (VPhResp swName phName vResp figRef figComment)
    | (swName `notElem` mMSwitchNames) = Failure
        [UnknownPhentoypeResponseSwitch swName]
    | (phName `notElem` mMPhNames ) = Failure
        [UnknownPhentoypeResponsePhenotype phName]
    | otherwise = Success $
        PhenotypeResponse swName phName resp figRef figComment mMatchComment
    where
        resp = toResp vResp
        mMSwitchNames = fst <$> mM
        mMPhNames = (concatMap allPhNames . concatMap (snd . snd)) mM


-- Which inputs do the control and experimental InputPulses have in common, but
-- which are different from the VEX file EnvironmentalDefault? 
mkBackgroundEnv :: U.Vector (NodeIndex, NodeState)
                -> RealInputCoord
                -> RealInputCoord
                -> RealInputCoord
mkBackgroundEnv envDefVec controlRICoord experimentRICoord =
    (U.fromList . catMaybes) diffInputL
    where
        diffInputL = zipWith3 findDiffInputs commonConL commonExpL commonDefEnvL
        findDiffInputs (i, conPin) (_, expPin) (_, defEnvPin)
            | conPin /= expPin = Nothing
            | conPin == (fromIntegral defEnvPin) = Nothing
            | otherwise = Just (i, conPin)
        commonDefEnvL = filter (flip elem commonIndices . fst) sortedDefEnvL
        sortedDefEnvL = toSortedList envDefVec
        commonExpL = filter (flip elem commonIndices . fst) sortedExpL
        commonConL = filter (flip elem commonIndices . fst) sortedConL
        commonIndices = L.intersect conIndices expIndices
        (conIndices, expIndices) = isoBimap (fmap fst) (sortedConL, sortedExpL)
        sortedExpL = toSortedList experimentRICoord
        sortedConL = toSortedList controlRICoord

toSortedList :: (Ord a, U.Unbox a, U.Unbox b) => U.Vector (a, b) -> [(a, b)]
toSortedList = L.sortBy (\x y -> compare (fst x) (fst y)) . U.toList


-- Which inputs are different from the VEX file EnvironmentalDefault, and
-- also change from the control to environment time windows? 
findEnvDiff :: RealInputCoord -> RealInputCoord
           -> (NodeIndex, NodeState)
           -> (RealInputCoord, RealInputCoord)
           -> (RealInputCoord, RealInputCoord)
findEnvDiff conRIC expRIC (nIndex, nState) diffAcc = case ricPair of
    (Nothing, Nothing) -> diffAcc
    (Just (_, conState), Just (_, expState))
        | conState == expState -> diffAcc
        | conState == rNState -> (U.cons (nIndex, expState)) <$> diffAcc
        | expState == rNState -> BF.first (U.cons (nIndex, conState)) diffAcc
        | otherwise -> BF.bimap (U.cons (nIndex, conState))
                                (U.cons (nIndex, expState)) diffAcc
    (Nothing, Just (_, expState))
        | expState == rNState -> diffAcc
        | otherwise -> (U.cons (nIndex, expState)) <$> diffAcc
    (Just (_, conState), Nothing)
        | conState == rNState -> diffAcc
        | otherwise -> BF.first (U.cons (nIndex, conState)) diffAcc
    where
        rNState = fromIntegral nState
        ricPair :: (Maybe (NodeIndex, RealNodeState), 
                    Maybe (NodeIndex, RealNodeState))
        ricPair = (findF conRIC, findF expRIC)
        findF = U.find ((== nIndex) . fst) 

-- 
nodeAltBackground :: LayerNameIndexBimap
                  -> [IntNodeAlteration]
                  -> [IntNodeAlteration]
                  -> [NodeAlteration]
nodeAltBackground lniBMap controlINAlt experimentINAlt =
    intNodeAlt2NodeAlt lniBMap <$> backgroundNAlts
    where
        backgroundNAlts = foldr (altBGF experimentINAlt) [] controlINAlt
        altBGF compareNAlts nAlt accDupes = case mOtherNAlt of
            Nothing -> accDupes
            Just otherAlt
                | nAlt == otherAlt -> nAlt:accDupes
                | otherwise -> accDupes
            where
                mOtherNAlt = L.find ((== nAltI) . intNodeAltIndex) compareNAlts
                nAltI = intNodeAltIndex nAlt

mkNodeAltDiff :: LayerNameIndexBimap
              -> [IntNodeAlteration]
              -> [IntNodeAlteration]
              -> [(Maybe NodeAlteration, Maybe NodeAlteration)]
mkNodeAltDiff lniBMap controlINAlt experimentINAlt =
            fmap (isoBimap (fmap (intNodeAlt2NodeAlt lniBMap))) mINodeAltPairs
    where
-- We want the first in each pair to be a control NodeAlteration, and the
-- second an experiment NodeAlteration, so we swap the pairs in expConFold.
        mINodeAltPairs = conExpFold <> (swap <$> expConFold)
        expConFold = foldr (altDiffOnlyNewF controlINAlt) [] experimentINAlt
        altDiffOnlyNewF compareNAlts nAlt accComps = case mOtherNAlt of
            Nothing -> (Just nAlt, Nothing):accComps
            Just _ -> accComps
            where
                mOtherNAlt = L.find ((== nAltN) . intNodeAltIndex) compareNAlts
                nAltN = intNodeAltIndex nAlt
        conExpFold = foldr (altDiffF experimentINAlt) [] controlINAlt
        altDiffF compareNAlts nAlt accComps = case mOtherNAlt of
            Nothing -> (Just nAlt, Nothing):accComps
            Just otherAlt
                | nAlt == otherAlt -> accComps
                | otherwise -> (Just nAlt, Just otherAlt):accComps
            where
                mOtherNAlt = L.find ((== nAltN) . intNodeAltIndex) compareNAlts
                nAltN = intNodeAltIndex nAlt

mkValidationOutput :: ModelLayer -> VEXValidationOutput
                   -> Validation [VEXInvestigationInvalid] ValidationOutput
mkValidationOutput mL (VEXValidationOutput vEnvDef vDoAllFigs vDoFailFigs) =
    ValidationOutput <$> mkDefaultEnvironment mL vEnvDef
                     <*> pure vDoAllFigs
                     <*> pure vDoFailFigs

mkDefaultEnvironment :: ModelLayer -> [(NodeName, NodeState)]
                     -> Validation [VEXInvestigationInvalid]
                                   (U.Vector (NodeIndex, NodeState))
mkDefaultEnvironment mL vexEnvDef
    | (not . L.null) defERepeats = Failure
        [EnvironmentalDefaultHasRepeats defERepeats]
    | (not . L.null) nonPresentDefE =
        Failure [UnknownNodesInEnvironmentalDefault nonPresentDefE]
    | (not . L.null) nonInputNs = Failure
        [NonInputNodesInEnvironmentalDefault nonInputNs]
    | (not . L.null) oobInputs = Failure
        [InValidRealEnvironmentalDefaultInputs oobInputs properInputs]
    | (not . L.null) missingInputs = Failure
        [MissingEnvironmentalDefaultInputs missingInputErrT]
    | otherwise = Success $ mkPinnedVec inPts lniBMap vexEnvDef
    where
        LayerSpecs lniBMap _ _ _ = layerPrep mL
        missingInputErrT = "\nSpecify missing inputs form the following\
            \ ranges:n" <> intTextInputOptions missingInputs
        missingInputs :: [[DMNode]]
        missingInputs = filter (extInputsFF defEnvNames) inPts
        properInputs = "\nEnvironmentalDefault Node(s) must be from the\
            \ following ranges:\n" <> txtInOpts
        txtInOpts = intTextInputOptions inPts
        oobInputs = L.filter (not . isInBand (inputOptions inPts)) vexEnvDef
        nonInputNs = L.filter (flip notElem inputNodeNames) defEnvNames
        inputNodeNames = mconcat $ (nodeName . nodeMeta) <<$>> inPts
        inPts = (inputs . modelGraph) mL
        nonPresentDefE = L.filter (flip notElem mlNodeNames) defEnvNames
        defEnvNames = fst <$> vexEnvDef
        mlNodeNames = (fmap (nodeName . nodeMeta) . layerNodes) mL
        defERepeats = (repeated . fmap fst) vexEnvDef

-- Are any of the given NodeNames a part of the given input?
extInputsFF :: [NodeName] -> [DMNode] -> Bool
extInputsFF nNames dmNodes = L.null $ L.filter (flip elem inputNodeNames) nNames
    where inputNodeNames = (nodeName . nodeMeta) <$> dmNodes

-- Compute a (ExpDirectionOK, ExpSignificant) from simulation expectations and
-- results. 
responseResults :: ExpectedResponse
            -> (Double, Double)
            -> Maybe (Test StudentT)
            -> (ExpDirectionOK, ExpSignificant, SimulatedResponse)
responseResults eResp (controlAvg, experimentAvg) mStTest = results
  where
    results = (simDOK, simSig, simResp)
    simDOK = simDirOK eResp simResp clearAnyTh pV
    simSig = simSignificant eResp simResp clearAnyTh
    clearAnyTh = or pThresholds || or nThresholds
    simResp
      | controlAvg > experimentAvg && pV <= 0.05 && and pThresholds = SDown
      | controlAvg > experimentAvg && pV <= 0.05 && or pThresholds = SDownSmall
      | controlAvg > experimentAvg && (pV > 0.05 || (not . or) pThresholds) =
        SDownNs
      | controlAvg < experimentAvg && pV <= 0.05 && and nThresholds = SUp
      | controlAvg < experimentAvg && pV <= 0.05 && or nThresholds = SUpSmall
      | controlAvg < experimentAvg && (pV > 0.05 || (not . or) nThresholds) =
        SUpNs
      | otherwise = SNoChange
    pV = maybe fakePV (pValue . testSignificance) mStTest
    fakePV | controlAvg /= experimentAvg = 0 | otherwise = 1
    nThresholds = [nFoldChangeTh, nRelativeChangeTh, absChangeTh]
    nFoldChangeTh = (controlAvg > 0 && ((negAvgDiff / controlAvg) > 0)) || 
      (controlAvg == 0 && experimentAvg > 0)
    nRelativeChangeTh = controlAvg > 0 && experimentAvg > 0 &&
      ((negAvgDiff / (controlAvg + experimentAvg)) > 0.05)
    negAvgDiff = controlAvg - experimentAvg
    pThresholds = [pFoldChangeTh, pRelativeChangeTh, absChangeTh]
    pFoldChangeTh = (controlAvg > 0 && ((posAvgDiff / controlAvg) > 0)) || 
      (controlAvg == 0 && experimentAvg > 0)
    pRelativeChangeTh = controlAvg > 0 && experimentAvg > 0 &&
      ((posAvgDiff / (controlAvg + experimentAvg)) > 0.05)
    absChangeTh = abs posAvgDiff > 0.05
    posAvgDiff = experimentAvg - controlAvg

data ExpSignificant = ExpSig
                    | ExpAcceptable
                    | ExpNotAcceptabe
                    deriving (Eq, Show)

data ExpDirectionOK = DirOK
                    | DirNotOK
                    deriving (Eq, Show)

simSignificant :: ExpectedResponse
               -> SimulatedResponse
               -> Bool
               -> ExpSignificant
simSignificant eResp sResp clearAnyTh
    | (eResp == Up && (sResp == SUp || sResp == SUpSmall)) ||
        (eResp == Down && (sResp == SDown || sResp == SDownSmall)) ||
        (eResp == UpNs && (sResp == SUpNs || sResp == SNoChange)) ||
        (eResp == DownNs && (sResp == SDownNs || sResp == SNoChange)) ||
        (eResp == NoChange && ((sResp == SDownNs || sResp == SNoChange ||
        sResp == SUpNs) && not clearAnyTh)) = ExpSig
    | (eResp == UpNs && (sResp == SUpSmall || sResp == SDownNs)) ||
        (eResp == DownNs && (sResp == SDownSmall || sResp == SUpNs)) ||
        (eResp == NoChange && (sResp == SUpSmall || sResp == SDownSmall ||
        sResp == SUpNs || sResp == SDownNs)) = ExpAcceptable
    | otherwise = ExpNotAcceptabe

simDirOK :: ExpectedResponse
         -> SimulatedResponse
         -> Bool
         -> Double
         -> ExpDirectionOK
simDirOK eResp sResp clearAnyTh pV
    | (eResp == Up || eResp == UpNs) &&
        (sResp == SUp || sResp == SUpSmall || sResp == SUpNs) = DirOK
    | (eResp == Down || eResp == DownNs) &&
        (sResp == SDown || sResp == SDownSmall || sResp == SDownNs) = DirOK
    | eResp == NoChange && (sResp == SNoChange || (sResp /= SNoChange && 
        pV > 0.05 && not clearAnyTh)) = DirOK
    | otherwise = DirNotOK

-- These are here for importing purposes.

-- The inner run of stepping through the network should be fast-ish, so looking
-- up the NodeIndex each time for node alterations is a bad idea. 
data IntNodeAlteration = IntNodeLock NodeIndex NodeState LockProbability
                       | IntGradientNudge NodeIndex
                                          RangeTop
                                          BoolNudgeDirection
                                          NudgeProbability
                       deriving (Eq, Show, Ord)

intNodeAltIndex :: IntNodeAlteration -> NodeIndex
intNodeAltIndex (IntNodeLock i _ _) = i
intNodeAltIndex (IntGradientNudge i _ _ _) = i


instance TextShow IntNodeAlteration where
  showb (IntNodeLock nIndex nState lockProb) = showbLitString "IntNodeLock " <>
    showb nIndex <> showbSpace <> showb nState <> showbSpace <> showb lockProb
  showb (IntGradientNudge nIndex rangeTop nudgeBool nudgeProb) = 
    showbLitString "IntGradientNudge " <> showb nIndex <> showbSpace <>
    showb rangeTop <> showbSpace <> showb nudgeBool <> showbSpace <>
    showb nudgeProb

mkInputPulse :: ModelLayer -> VEXInputPulse
             -> Validation [VEXInvestigationInvalid] InputPulse
mkInputPulse mL (VEXInPt vexRICs vexNAlts vexDuration) =
    InputPulse <$> mkRealInputCoordinate mL vexRICs
               <*> mkIntNodeAlterations mL vexNAlts
               <*> pure vexDuration

data InputPulse = InputPulse { realInputCoord :: RealInputCoord
                             , intNodeAlterations :: [IntNodeAlteration]
                             , inputDuration :: Duration
                             } deriving (Eq, Show)


-- Construct a RealInputCoord that pins inputs. This follows the convention that
-- each level of a multi-node input is indicated by a one of the nodenames
-- in its DMNode stack. 
mkRealInputCoordinate :: ModelLayer
                      -> [(NodeName, RealNodeState)]
                      -> Validation [VEXInvestigationInvalid] RealInputCoord
mkRealInputCoordinate mL vexRealPIs
    | (not . null) pinnedRepeats = Failure
        [NodeAltPinnedInputsHaveRepeats pinnedRepeats]
    | (not . null) nonPresentPinned =
        Failure [UnknownNodesInNodeAltPinnedInputs nonPresentPinned]
    | (not . null) nonInputNs = Failure
        [NonInputNodesInNodeAltPinnedInput nonInputNs]
    | (not . null) oobInputs = Failure
        [InValidRealPinnedInputs oobInputs properInputs]
    | otherwise = Success $ mkPinnedVec inPts lniBMap vexRealPIs
    where
        LayerSpecs lniBMap _ _ _ = layerPrep mL
        properInputs = "\nPinned Node(s) must be real values from the following\
            \ ranges:\n" <> txtInOpts
        txtInOpts = realTextInputOptions inPts
        oobInputs = filter (not . isInBand (inputOptions inPts)) vexRealPIs
        nonInputNs = (fst <$> vexRealPIs) L.\\ inputNodeNames
        inputNodeNames = mconcat $ (nodeName . nodeMeta) <<$>> inPts
        inPts = (inputs . modelGraph) mL
        nonPresentPinned = (fst <$> vexRealPIs) L.\\ mlNodeNames
        mlNodeNames = (fmap (nodeName . nodeMeta) . layerNodes) mL
        pinnedRepeats = (repeated . fmap fst) vexRealPIs

mkIntNodeAlterations :: ModelLayer -> [NodeAlteration]
                     -> Validation [VEXInvestigationInvalid] [IntNodeAlteration]
mkIntNodeAlterations mL nAlts
    | (not . null) altRepeats = Failure [NodeAltsRepeat altRepeats]
    | (not . null) nonPresentAlts =
        Failure [UnknownNodesInNodeAlts nonPresentAlts]
    | (not . null) inputAlts = Failure [InputsInNodeAlts inputAlts]
    | (not . null) oobLocks = Failure [InvalidNodeAltLocks oobLocks properLocks]
    | otherwise = Success intAlts
    where
        intAlts = nodeAltTo2IntNodeAlt mL <$> nAlts
        properLocks = "\nLocked Node(s) must be integer values from the\
            \ following options\n" <> txtNodeLockOpts oobLocks mlNodeRanges
        oobLocks = filter (flip notElem mlNodeStates) lockAltStates
        lockAltStates = mapMaybe lockState nAlts
        lockState (GradientNudge _ _ _) = Nothing
        lockState (NodeLock nName nState _) = Just (nName, nState)
        mlNodeStates = concatMap rangeSpread mlNodeRanges
        rangeSpread (nN, nR) = zip (L.repeat nN) [0..nR]
        mlNodeRanges = nodeRange <$> mlNodes
        inputAlts = altNodeNames `L.intersect` mlInputNodeNames
        mlInputNodeNames =
            (fmap (nodeName . nodeMeta) . mconcat . inputs . modelGraph) mL
        nonPresentAlts = altNodeNames L.\\ mlNodeNames
        mlNodeNames = (nodeName . nodeMeta) <$> mlNodes
        mlNodes = layerNodes mL
        altRepeats = repeated altNodeNames
        altNodeNames = nodeAltName <$> nAlts

txtNodeLockOpts :: [(NodeName, NodeState)] -> [NodeRange] -> T.Text
txtNodeLockOpts oobLocks mlNodeRanges =
    T.intercalate "\n" $ txtNodeLockOpt mlNodeRanges <$> oobLocks
    where
        txtNodeLockOpt :: [NodeRange] -> (NodeName, NodeState) -> T.Text
        txtNodeLockOpt nRanges (altName, _) = altName <> theRange
            where
                theRange = ":x, x ∈ " <> showt [0..rTop]
                -- txtNodeLockOpts is never evaluated unless I already know that
                -- the node in the NodeLock exists in the ModelLayer
                rTop = (snd . fromJust . L.find ((==) altName . fst)) nRanges

nodeAltTo2IntNodeAlt :: ModelLayer -> NodeAlteration -> IntNodeAlteration
nodeAltTo2IntNodeAlt mL (NodeLock nName nState lProb) =
    IntNodeLock nIndex nState lProb
    where
        nIndex = lniBMap BM.! nName
        LayerSpecs lniBMap _ _ _ = layerPrep mL
nodeAltTo2IntNodeAlt mL (GradientNudge nName nDirection lProb) =
    IntGradientNudge nIndex rangeTop boolND lProb
    where
        rangeTop = snd $ lrVec U.! nIndex
        nIndex = lniBMap BM.! nName
        boolND = nDirection == NudgeUp
        LayerSpecs lniBMap lrVec _ _ = layerPrep mL

intNodeAlt2NodeAlt :: LayerNameIndexBimap -> IntNodeAlteration -> NodeAlteration
intNodeAlt2NodeAlt lniBMap (IntNodeLock nIndex nState lockProb) =
    NodeLock (lniBMap BM.!> nIndex) nState lockProb
intNodeAlt2NodeAlt lniBMap (IntGradientNudge nIndex _ bNudgeD nudgeProb) =
    GradientNudge (lniBMap BM.!> nIndex) nDir nudgeProb
    where
        nDir
            | bNudgeD = NudgeUp
            | otherwise = NudgeDown


nodeAltName :: NodeAlteration -> NodeName
nodeAltName (NodeLock nName _ _) = nName
nodeAltName (GradientNudge nName _ _) = nName


