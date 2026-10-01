{-# LANGUAGE OverloadedStrings #-}


module Types.DMInvestigation.PaperValidation
    ( PaperValidation(..)
    , ObservationPair(..)
    , ValidationOutput(..)
    , NodeResponse(..)
    , PhenotypeResponse(..)
    , Response(..)
    , PMID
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
import Data.HashMap.Strict as M
import qualified Data.Text as T
import TextShow
import TextShow.Data.Char (showbLitString)
import qualified Data.List.NonEmpty as NL
import qualified Data.List as L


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
    } deriving (Eq, Show)

instance TextShow ObservationPair where
    showb (ObservationPair obsPName (i, j) nResps phResps obsPNotes) =
        showbLitString "ObservationPair" <> showbSpace <> showbLitString "{" <>
        showbLitString "obsPairName = " <> showb obsPName <> showbCommaSpace <>
        showbLitString "timeWindows = " <> showbParen True twshb <>
        showbCommaSpace <>
        showbLitString "nodeResponses = " <> showbList nResps <>
        showbCommaSpace <>
        showbLitString "phenotypeResponses = " <> showbList phResps <>
        showbCommaSpace <>
        showbLitString "obsPairNotes = " <> showb obsPNotes <>
        showbLitString "}"
            where
                twshb = showb i <> showbCommaSpace <> showb j


-- The expected response of a DMNode, Phenotye, or PhenotypeError in a
-- PaperValidation. 
data NodeResponse = NodeResponse {
      nRespName :: NodeName
    , nRespResponse :: Response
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
    , phRespResponse :: Response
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

-- The expected response of the observed DMNode or Phenotype to the experiment. 
data Response = Up
              | UpSmall
              | UpNs
              | Down
              | DownSmall
              | DownNs
              | NoChange
              deriving (Eq, Show)

instance TextShow Response where
    showb Up = "UP"
    showb UpSmall = "UP_small"
    showb UpNs = "UP_NS"
    showb Down = "DOWN"
    showb DownSmall = "DOWN_small"
    showb DownNs = "DOWN_NS"
    showb NoChange = "NO_CHANGE"

data ValidationOutput = ValidationOutput {
-- The inputs, and their states, which are set as the default across all of the
-- PaperValidations in the LayerExpSpec, so we know to display any chages to
-- this default environment in output figures. As a reminder: some inputs are
-- composed of mutiple boolean DMNodes as opposed to a single integer valued
-- DMNodes for bullshit legacy reasons. 
      envDefault :: RealInputCoord
    , doAllFigures :: Bool
    , doFailureFigures :: Bool
    } deriving (Eq, Show)

-- data LayerResult = LayerResult
--     { layerResultMM :: ModelMapping
--     , layerResultML :: ModelLayer
--     , layerResultERs :: [ExperimentResult]
--     , layerResultIB :: Maybe InputBundle -- Should dynmod create a 5D figure?
--     } deriving (Eq, Show)

mkPaperValidation :: ModelMapping
                  -> ModelLayer
                  -> VEXPaperValidation
                  -> Validation [VEXInvestigationInvalid] PaperValidation
mkPaperValidation mM mL (VEXPValue vexObsPs pMID cTypes) = PaperValidation
    <$> traverse (mkObservationPair mM mL) vexObsPs
    <*> pure pMID
    <*> pure cTypes

mkObservationPair :: ModelMapping -> ModelLayer -> VEXObservationPair
                  -> Validation [VEXInvestigationInvalid] ObservationPair
mkObservationPair mM mL vObsPair = ObservationPair
  <$> pure vObsPN
  <*> pure vTWs
  <*> traverse (uncurry (mkNodeResponses mL)) vNRespPairs
  <*> traverse (uncurry (mkPhResponses mM)) vPhRespPairs
  <*> pure vGNotes
  where
    vPhRespPairs = (\x -> (((matchMap M.!?) . getVRPhNm) x, x)) <$> vPhResps
    getVRPhNm (VPhResp _ phNm _ _ _) = phNm
    vNRespPairs = (\x -> (((matchMap M.!?) . getVRNNm) x, x)) <$> vNResps
    getVRNNm (VNResp nNm _ _ _) = nNm
    matchMap = M.fromList matchComments
    VEXObsPair vObsPN vTWs vNResps vPhResps vGNotes matchComments = vObsPair

mkNodeResponses :: ModelLayer -> Maybe T.Text -> VEXNodeResponse
                -> Validation [VEXInvestigationInvalid] NodeResponse
mkNodeResponses mL mMatchComment (VNResp nName vResp figRef figComment)
    | (nName `notElem` mlNodeNames) = Failure [UnknownNodeResponseNode nName]
    | otherwise = Success $
        NodeResponse nName (toResp vResp) figRef figComment mMatchComment
    where
        mlNodeNames = (fmap (nodeName . nodeMeta) . layerNodes) mL

toResp :: VEXResponse -> Response
toResp VUp = Up
toResp VUpSmall = UpSmall
toResp VUpNs = UpNs
toResp VDown = Down
toResp VDownSmall = DownSmall
toResp VDownNs = DownNs
toResp VNoChange = NoChange

mkPhResponses :: ModelMapping -> Maybe T.Text -> VEXPhenotypeResponse
              -> Validation [VEXInvestigationInvalid] PhenotypeResponse
mkPhResponses mM mMatchComment (VPhResp swName phName vResp figRef figComment)
    | (phName `notElem` mMSwitchNames) = Failure
        [UnknownPhentoypeResponseSwitch swName]
    | (phName `notElem` mMPhNames ) = Failure
        [UnknownPhentoypeResponsePhenotype phName]
    | otherwise = Success $
        PhenotypeResponse swName phName resp figRef figComment mMatchComment
    where
        resp = toResp vResp
        mMSwitchNames = fst <$> mM
        mMPhNames = (concatMap allPhNames . concatMap (snd . snd)) mM
        -- (fmap phenotypeName . concatMap (snd . snd)) mM

mkValidationOutput :: ModelLayer -> VEXValidationOutput
                   -> Validation [VEXInvestigationInvalid] ValidationOutput
mkValidationOutput mL (VEXValidationOutput vEnvDef vDoAllFigs vDoFailFigs) =
    ValidationOutput <$> mkRealDefaultEnvironment mL vEnvDef
                     <*> pure vDoAllFigs
                     <*> pure vDoFailFigs

mkRealDefaultEnvironment :: ModelLayer -> [(NodeName, RealNodeState)]
             -> Validation [VEXInvestigationInvalid] RealInputCoord
mkRealDefaultEnvironment mL vexEnvDef
    | (not . L.null) defERepeats = Failure
        [EnvironmentalDefaultHasRepeats defERepeats]
    | (not . L.null) nonPresentDefE =
        Failure [UnknownNodesInEnvironmentalDefault nonPresentDefE]
    | (not . L.null) nonInputNs = Failure
        [NonInputNodesInEnvironmentalDefault nonInputNs]
    | (not . L.null) oobInputs = Failure
        [InValidRealEnvironmentalDefaultInputs oobInputs properInputs]
    | otherwise = Success $ mkPinnedVec inPts lniBMap vexEnvDef
    where
        LayerSpecs lniBMap _ _ _ = layerPrep mL
        properInputs = "\nEnvironmentalDefault Node(s) must be real values from\
            \ the following ranges:\n" <> txtInOpts
        txtInOpts = realTextInputOptions inPts
        oobInputs = L.filter (not . isInBand (inputOptions inPts)) vexEnvDef
        nonInputNs = L.filter (flip notElem inputNodeNames) defEnvNames
        inputNodeNames = mconcat $ (nodeName . nodeMeta) <<$>> inPts
        inPts = (inputs . modelGraph) mL
        nonPresentDefE = L.filter (flip notElem mlNodeNames) defEnvNames
        defEnvNames = fst <$> vexEnvDef
        mlNodeNames = (fmap (nodeName . nodeMeta) . layerNodes) mL
        defERepeats = (repeated . fmap fst) vexEnvDef


-- 
-- mimicSignificance :: PaperValidation


