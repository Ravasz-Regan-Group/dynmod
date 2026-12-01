{-# LANGUAGE OverloadedStrings #-}

module Render 
    ( renderGML
    , renderDMMS
    , renderDMMSDiff
    , renderDMMSSwitch
    , purgeTableRenderDMMS
    , renderDMExpOutput
    , renderNBCData
    , renderPhBCData
    , renderPValData
    )
    where

import Types
import Figures.PaperValidation
import Constants
import Compare
import Utilities
import qualified Data.Text as T
import qualified Data.Text.Lazy as TL
import qualified Data.HashMap.Strict as Map
import qualified Data.HashSet as Set
import qualified Data.Bimap as BM
import qualified Data.Versions as Ver
import qualified Data.Colour.SRGB as SC
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector as B
import TextShow
import Statistics.Types
import Statistics.Distribution.StudentT
import Statistics.Test.StudentT
import qualified Data.HashMap.Strict as M
import qualified Data.List as L
import qualified Data.List.NonEmpty as NL
import Data.Function (on)
import Data.Maybe (fromJust, isNothing)
import qualified Data.Bifunctor as BF

renderGML :: GML -> T.Text
renderGML = flip gmlListRender 0

gmlListRender :: [(GKey, GValue)] -> Int -> T.Text
gmlListRender kvPs tabDepth = T.intercalate "\n" $ pairRender <$> kvPs
  where
      tabber i = T.replicate i "\t"
      pairRender (k, v) = case v of
          GInt  i -> tabber tabDepth <> k <> "\t" <> showt i
          GReal r -> tabber tabDepth <> k <> "\t" <> showt r
          GStr  x -> tabber tabDepth <> k <> "\t" <> "\"" <> x <> "\""
          GList g ->   tabber tabDepth <> k <> "\n"
                    <> tabber tabDepth <> "[\n" 
                                       <> gmlListRender g (tabDepth + 1) <> "\n"
                    <> tabber tabDepth <> "]"

renderDMMS :: FileFormatVersion -> DMModel -> CitationDictionary -> T.Text
renderDMMS ver dmm cDict =
    T.intercalate "\n\n" [ "FormatVersion: " <> (Ver.prettySemVer ver)
                         , renderDMModel dmm
                         , renderCDict cDict
                         ]

renderDMModel :: DMModel -> T.Text
renderDMModel (Fine (ModelLayer mg mmd)) = dmmsWrap "Model" entries Nothing
    where
        entries = renderMMeta mmd <> "\n\n"
               <> renderMGraph mg
renderDMModel (LayerBinding mm (ModelLayer mg mmd) dmm) =
    dmmsWrap "Model" entries Nothing
        where
            entries = renderMMeta mmd <> "\n\n"
                   <> renderMMaping mm <> "\n\n"
                   <> renderMGraph mg  <> "\n\n"
                   <> renderDMModel dmm


renderMMeta :: ModelMeta -> T.Text
renderMMeta (ModelMeta mName mVer paper bOF bOL mInfo) =
    dmmsWrap "ModelMetaData" entries Nothing
        where
            entries = T.intercalate "\n"
                [rMName, rMVer, rPaper, rMDesc, rMNotes, rBOF, rBOL]
            rMName = "ModelName: " <> mName
            rMVer = "ModelVersion: " <> Ver.prettySemVer mVer
            rPaper = "ModelPaper: " <> T.intercalate "," paper
            rMDesc = "ModelDescription: " <> desc mInfo
            rMNotes = "ModelNotes: " <> note mInfo
            rBOF = "BiasOrderFirst: " <> (T.intercalate ", " $ boShow <$> bOF)
            rBOL = "BiasOrderLast: " <> (T.intercalate ", " $ boShow <$> bOL)
            boShow (WholeNode n) = n
            boShow (SpecificState n i) = "(" <> n <> ", " <> showt i <> ")"

renderMMaping :: ModelMapping -> T.Text
renderMMaping mm = (dmmsWrap "ModelMapping" dmmsMMEntries Nothing) <>
    switchProfilesText
    where
        switchProfilesText
            | L.null switchProfiles = ""
            | otherwise = "\n\n" <>
                            (dmmsWrap "SwitchProfiles" spEntries Nothing)
        (dmmsMMaping, switchProfiles) = modelMappingSplit mm
        dmmsMMEntries = T.intercalate "\n" $ renderDMMSSwitch <$> dmmsMMaping
        spEntries = T.intercalate "\n" $ renderSwitchProfile <$> switchProfiles

renderDMMSSwitch :: (NodeName, [NodeName]) -> T.Text
renderDMMSSwitch (s, ns) =
    "Switch: " <> s <> " (" <> (T.intercalate ", " ns) <> ")"

renderSwitchProfile :: SwitchProfile -> T.Text
renderSwitchProfile (nN, phs) = dmmsWrap "SwitchPhenotypes" entry (Just nN)
    where
        entry = "SwitchName: " <> nN <> "\n" <> entries
        entries = T.intercalate "\n" $ renderPhenotype <$> phs

renderPhenotype :: Phenotype -> T.Text
renderPhenotype ph =
    "            " <>
    phenotypeName ph <>
    ":" <>
    ((showt . switchNodeState) ph) <>
    " *= " <>
    (T.intercalate " -> " $ renderSubSpace <$> (fingerprint ph))

renderSubSpace :: SubSpace -> T.Text
renderSubSpace (mNotanySS, sSp) = notanyE <> "(" <> wrapRSSElem sSp <> ")"
    where
        notanyE = case mNotanySS of
            Nothing -> ""
            Just notanySS -> " -> notany(" <> wrapRSSElem notanySS <> ")"
        wrapRSSElem = T.intercalate ", " . fmap renderSSElem
        renderSSElem (nN, nS) = nN <> ":" <> showt nS

renderMGraph :: ModelGraph -> T.Text
renderMGraph mg = dmmsWrap "ModelGraph" entries Nothing
    where
        entries = T.intercalate "\n\n" nodes
        nodes = renderDMMSNode ranges <$> dmmsNS
        ranges = Map.fromList $ (nodeRange . fst) <$> dmmsNS
        dmmsNS = dmmsNodes mg

renderDMMSNode :: LayerRange -> DMMSNode -> T.Text
renderDMMSNode r (n, ls) = dmmsWrap "Node" entries (Just nName)
    where
        entries = T.intercalate "\n\n" $ [meta, gate] <> links
        meta = renderNMeta $ nodeMeta n
        gate = renderGate r n
        links = renderNamedLink <$> ls
        nName = (nodeName . nodeMeta) n

renderNMeta :: NodeMeta -> T.Text
renderNMeta nm = dmmsWrap "NodeMetaData" entries Nothing
    where
        entries = T.intercalate "\n"
            [rName, rGene, rType, rColor, rCoord, rDesc, rNotes]
        rName = "NodeName: " <> (nodeName nm)
        rGene = "NodeGenes: " <>
            (T.intercalate ", " $ showt <$> (nodeGenes nm))
        rType = "NodeType: " <> ((showt . nodeType) nm)
        rColor = "NodeColor: " <> (renderColor . nodeColor) nm
        rCoord = "NodeCoordinate: " <>
            (T.intercalate ", " $ showt <$> ((U.toList . nodeCoordinate) nm))
        rDesc = "NodeDescription: " <> desc nInfo
        rNotes = "NodeNotes: " <> note nInfo
        nInfo = nodeInfo nm

renderColor :: LocalColor -> T.Text
renderColor c = case L.lookup c cPairs of
    Just svgText -> svgText
    Nothing   -> (T.pack . SC.sRGB24show) c
    where
        cPairs = zip svgLocalColors svgColors

renderGate :: LayerRange -> DMNode -> T.Text
renderGate lr n = dmmsWrap "NodeGate" entries Nothing
    where
        entries = case gateOrigin nGate of
            DMMSTruthTable -> renderTableG nGate
            LogicalExpression -> renderDiscreteG lr nGate
            Both -> renderDiscreteG lr nGate <> "\n" <> renderTableG nGate
        nGate = nodeGate n

renderGate' :: LayerRange -> NodeGate -> T.Text
renderGate' lr nGate = dmmsWrap "NodeGate" entries Nothing
    where
        entries = case gateOrigin nGate of
            DMMSTruthTable -> renderTableG nGate
            LogicalExpression -> renderDiscreteG lr nGate
            Both -> renderDiscreteG lr nGate <> "\n" <> renderTableG nGate

renderDiscreteG :: LayerRange -> NodeGate -> T.Text
renderDiscreteG r ng = dmmsWrap "DiscreteLogic" entries Nothing
    where
        entries
            | length assigns == 1
                = "\t" <> nName <> " *= " <> (renderExpr boolNS $ last exprs)
            | otherwise = T.intercalate "\n" rExprs
        rExprs = ("\t" <>) <$> (zipWith ((<> ) . (<> " *= "))
                            gStates $ renderExpr boolNS <$> exprs)
        gStates = ((assignName <>) . showt . fst) <$> assigns
        exprs = snd <$> assigns
--      We never write out the zeroth state in a dmms, so only take the tail
--      of the gate assignments. 
        assigns = (tail . gateAssigns) ng
        assignName = nName <> ":"
        nName = gNodeName ng
        boolNS = Map.keysSet $ Map.filter (== 1) r

renderExpr :: Set.HashSet NodeName -> NodeExpr -> T.Text
renderExpr _ (GateLit b) = showt b
renderExpr s (GateConst n st) = case Set.member n s of
    True -> case st of
        0 -> "not " <> n
        _ -> n
    False -> n <> ":" <> showt st
renderExpr s (Not expr) = "not " <> renderExpr s expr
renderExpr s (Pars expr) = "(" <> renderExpr s expr <> ")"
renderExpr s (Binary And expr1 expr2) =
    (renderExpr s expr1) <> " and " <> (renderExpr s expr2)
renderExpr s (Binary Or expr1 expr2) =
    (renderExpr s expr1) <> " or " <> (renderExpr s expr2)


renderTableG :: NodeGate -> T.Text
renderTableG ng = dmmsWrap "TruthTable" entries Nothing
    where
        entries = topLine <> "\n" <> (T.intercalate "\n" rows)
        topLine = T.intercalate "\t" $ gateOrder ng <> [gNodeName ng]
        rows = L.sort $ zipWith (<>) inputRows tOutputs
        inputRows = (T.intercalate "\t" . fmap showt . U.toList) <$> vecs
        tOutputs = ((<>) "\t" . showt) <$> outputs
        (vecs, outputs) = (unzip . Map.toList . gateTable) ng

renderNamedLink :: (NodeName, DMLink) -> T.Text
renderNamedLink (inName, dmL) =
    dmmsWrap "InLink" (renderNamedLinkContent (dmL, inName)) Nothing <>
        " //" <> inName

renderNamedLinkContent :: (DMLink, NodeName) -> T.Text
renderNamedLinkContent (dmL, inName) = entries
    where
        entries = T.intercalate "\n"
            [rInNode, rEffect, rType, rDesc, rNotes]
        rInNode = "InputNode: " <> inName
        rEffect = "LinkEffect: " <> ((showt . linkEffect) dmL)
        rType = "LinkType: " <> ((showt . linkType) dmL)
        rDesc = "LinkDescription: " <> desc lInfo
        rNotes = "LinkNotes: " <> note lInfo
        lInfo = linkInfo dmL

-- Consume a dmms keyword, the content for that keyword, and properly wrap the
-- second in the first. Optionally add a commented note at the end. 
dmmsWrap :: T.Text -> T.Text -> Maybe T.Text -> T.Text
dmmsWrap keyword body Nothing =
    keyword <> "{\n" <> body <> "\n" <> keyword <> "}"
dmmsWrap keyword body (Just cNote) = 
    keyword <> "{\n" <> body <> "\n" <> keyword <> "}"  <> " // " <> cNote

renderCDict :: CitationDictionary -> T.Text
renderCDict dict = dmmsWrap "CitationDictionary" entries Nothing
    where
        entries = T.intercalate "\n\n" $ renderCitation <$> (Map.toList dict)

renderCitation :: (BibTeXKey, BibTeXEntry) -> T.Text
renderCitation (_,(BibTeXEntry eKey eType fields)) = opener <> entries <> closer
    where
        opener = "@" <> eType <> "{" <> eKey <> ",\n  "
        closer = "\n}"
        entries = T.intercalate ",\n  " $ fieldRender <$> fields

fieldRender :: (BibTeXField, BibTeXRecord) -> T.Text
fieldRender (k, r) = k <> " = " <> r


-- Consumes the names, in order, of the  compared DMMS files, and their diff. 
renderDMMSDiff :: T.Text -> T.Text -> DMModelDiff -> T.Text
renderDMMSDiff dmms1 dmms2 dmMDiff =
    dmms1 <> " vs " <> dmms2 <> "\n\n" <> renderDMModelDiff dmMDiff

renderDMModelDiff :: DMModelDiff -> T.Text
renderDMModelDiff (CoarseDiff (mmD, spD) (((lN1, lR1), (lN2, lR2)), lD) dmD) =
    "Layers " <> lN1 <> " and " <> lN2 <> ":\n" <>
    dmmsMMDRenderWrapped <>
    spDRenderWrapped <>
    mlDRenderWrapped <>
    "\n****************************************\n" <>
    renderDMModelDiff dmD
    where
        dmmsMMDRenderWrapped
            | T.null dmmsMMDRender = ""
            | otherwise = "ModelMapping diff:\n" <> dmmsMMDRender <> "\n"
        dmmsMMDRender = renderDMMSMappingDiff mmD
        spDRenderWrapped
            | T.null spDRender = ""
            | otherwise = "SwitchProfiles diff:\n" <> spDRender <> "\n"
        spDRender = renderSPDiff spD
        mlDRenderWrapped
            | T.null mlDRender = ""
            | otherwise = "ModelLayer diff:\n" <> mlDRender <> "\n"
        mlDRender = renderLayerDiff (lR1, lR2) lD
renderDMModelDiff (FineDiff (((lN1, lR1), (lN2, lR2)), lD)) =
    "Layers " <> lN1 <> " and " <> lN2 <> ":\n" <>
    "ModelLayer diff:\n" <> renderLayerDiff (lR1, lR2) lD <> "\n"

renderDMMSMappingDiff :: DMMSMappingDiff -> T.Text
renderDMMSMappingDiff (SD (LD ldSwitchNames)
                      (RD rdSwitchNames)
                      (FC (SD (LD ldSwitchContent)
                              (RD rdSwitchContent)
                              _
                          )
                      )
                  ) = ldSN <> rdSN <> ldSC <> rdSC -- <> fcSC
    where
        ldSN | null ldSwitchNames = ""
             | otherwise = "Left unique Switch names:\n" <>
                T.intercalate "\n" (renderDMMSSwitch <$> ldSwitchNames) <> "\n"
        rdSN | null rdSwitchNames = ""
             | otherwise = "Right unique Switch names:\n" <>
                T.intercalate "\n" (renderDMMSSwitch <$> rdSwitchNames) <> "\n"
        ldSC | null ldSwitchContent = ""
             | otherwise = "Left shared Switch names but unique content:\n" <>
                 T.intercalate "\n" (renderDMMSSwitch <$> ldSwitchContent) <>
                    "\n"
        rdSC | null rdSwitchContent = ""
             | otherwise = "Right shared Switch names but unique content:\n" <>
                 T.intercalate "\n" (renderDMMSSwitch <$> rdSwitchContent) <>
                    "\n"
--         fcSC | null fcNameContent = ""
--              | otherwise = "Identical Switches:\n" <>
--                  T.intercalate "\n" (renderDMMSSwitch <$> fcNameContent) <>
--                     "\n"

renderSPDiff :: SwitchProfilesDiff -> T.Text
renderSPDiff (SD (LD lSProfiles) (RD rSProfiles) (FC switchDiffs)) =
    lSProfilesRender <> rSProfilesRender <> switchDiffsRender
    where
        lSProfilesRender
            | null lSProfiles = ""
            | otherwise = "Left unique SwitchNames:\n" <>
                T.intercalate "\n" (fst <$> lSProfiles) <> "\n"
        rSProfilesRender
            | null rSProfiles = ""
            | otherwise = "Right unique SwitchNames:\n" <>
                T.intercalate "\n" (fst <$> rSProfiles) <> "\n"
        switchDiffsRender = T.intercalate "\n"
            (renderSwitchDiff <$> switchDiffs) <> "\n"

renderSwitchDiff :: SwitchDiff -> T.Text
renderSwitchDiff (nN, (SD (LD phsL) (RD phsR) (FC phDiffs))) =
    phsLRender <> phsRRender <> phDiffsRender
    where
        phsLRender
            | null phsL = ""
            | otherwise = "Left unique Phenotype names for Switch " <>
                nN <> ":\n" <> T.intercalate "\n" (phenotypeName <$> phsL) <>
                "\n"
        phsRRender
            | null phsR = ""
            | otherwise = "Right unique Phenotype names for Switch " <>
                nN <> ":\n" <> T.intercalate "\n" (phenotypeName <$> phsR) <>
                "\n"
        phDiffsRender = T.intercalate "\n" (renderPhDiff <$> phDiffs) <> "\n"

renderPhDiff :: PhDiff -> T.Text
renderPhDiff (PhDiff phDName mSWND mFPD mMkdSSD phErrD) = phDNameT <> otherT
    where
        otherT = mSWNDT <> mFPDT <> mMkdSSDT <> phErrDT
        phDNameT
            | T.null otherT = ""
            | otherwise = "Shared PhenotypeName (" <> phDName <> "), but with \
                \the following differences:\n"
        mSWNDT = maybe "" (\swStateDiff -> "Differing SwitchNodeStates: " <>
            showt swStateDiff <> "\n") mSWND
        mFPDT = maybe "" (\_ -> "Differing fingerPrints" <> "\n") mFPD
        mMkdSSDT = maybe "" (\(mkdSSL, mkdSSR) ->
            "Differing Marked SubSpaces: \n" <> showt mkdSSL <> "\n" <>
            showt mkdSSR <> "\n") mMkdSSD
        phErrDT = renderPhErrorSplitDiff phErrD
        
renderPhErrorSplitDiff :: SplitDiff [PhenotypeError] [PhErrorDiff] -> T.Text
renderPhErrorSplitDiff (SD (LD phErrsL) (RD phErrsR) (FC phErrDiffs)) =
    phErrsLRender <> phErrsRRender <> phEDNameRender
    where
        phErrsLRender
            | null phErrsL = ""
            | otherwise = "Left unique PhenotypeErrorNames:\n" <>
                T.intercalate "\n" (phErrorName <$> phErrsL) <> "\n"
        phErrsRRender
            | null phErrsL = ""
            | otherwise = "Right unique PhenotypeErrorNames:\n" <>
                T.intercalate "\n" (phErrorName <$> phErrsR) <> "\n"
        phEDNameRender = T.intercalate "\n" (renderPhErrorDiff <$> phErrDiffs)
            <> "\n"

renderPhErrorDiff :: PhErrorDiff -> T.Text
renderPhErrorDiff (PhErrorDiff phEDName mPhErrID mPhErrFPD) = 
    phEDNameRender <> otherRender
    where
        phEDNameRender
            | T.null otherRender = ""
            | otherwise = "Shared PhenotypeErrorName (" <> phEDName <> "), but\
                \ with the following differences:\n "
        otherRender = mPhErrIDRender <> mPhErrFPDRender
        mPhErrIDRender = maybe "" (\phEIndexDiff ->
            "Differing PHEIndices: " <> showt phEIndexDiff) mPhErrID
        mPhErrFPDRender = maybe "" (\_ ->
            "Differing PhenotypeError fingerprints: \n") mPhErrFPD

renderLayerDiff :: (LayerRange, LayerRange)
                -> SplitDiff [NodeName] [NodeDiff]
                -> T.Text
renderLayerDiff lRs (SD (LD lNNames) (RD rNNames) (FC nDiffs)) =
    lUNs <> rUNs <> sharedNodeDiffRenders
    where
        lUNs
            | null lNNames = ""
            | otherwise = "Left unique NodeNames:\n" <>
                T.intercalate ", " lNNames <> "\n"
        rUNs
            | null rNNames = ""
            | otherwise = "Right unique NodeNames:\n" <>
                T.intercalate ", " rNNames <> "\n"
        sharedNodeDiffRenders
            | all T.null nDiffRenders = ""
            | otherwise = "Shared DMNode diffs:\n" <> T.concat nDiffRenders
                where
                    nDiffRenders = renderNodeDiff lRs <$> nDiffs

renderNodeDiff :: (LayerRange, LayerRange) -> NodeDiff -> T.Text
renderNodeDiff (lRangeL, lRangeR) (NodeDiff nN nTD lDs tD)
    | (T.null typesMaybe) && (T.null rLinkDiffs) && (T.null tablesMaybe) = ""
    | otherwise =
        "Node: " <> nN <>
        typesMaybe <>
        rLinkDiffs <>
        tablesMaybe <>
            "\n--------------------------------------------------\n"
    where
    typesMaybe = case nTD of
        Nothing -> ""
        Just (lType, rType) -> "\n" <> "NodeTypes vary: " <> showt lType <>
            " vs " <> showt rType <> "\n"
    rLinkDiffs = renderLinkDiff lDs
    tablesMaybe = case tD of
        Left gates -> "\n" <> "Gate Inlinks differ, so comparing the gate\
                \ outputs is nonsensical. " <>
            "The gates follow, if their GateOrigins were LogicalExpressions. "
            <> maybeLeftGate <> maybeRightGate
                where
                    maybeLeftGate
                        | (gateOrigin . fst) gates == DMMSTruthTable = ""
                        | otherwise = "\n" <> (renderGate' lRangeL (fst gates))
                    maybeRightGate
                        | (gateOrigin . snd) gates == DMMSTruthTable = ""
                        | otherwise = "\n" <> (renderGate' lRangeR (snd gates))
        Right tDiff -> case renderedTD of
            ""  -> ""
            _ -> "\nGate diff:\n" <> renderedTD
            where renderedTD = renderTableDiff tDiff

renderLinkDiff :: LinkDiff -> T.Text
renderLinkDiff (SD (LD lLinks) (RD rLinks) (FC lteDiffs))
    | (T.null lU) && (T.null rU) && (T.null lteDiffRenders) = ""
    | otherwise = "\nInLink diffs:\n" <> lU <> rU <> lteDiffRenders
    where
        lU
            | null lLinks = ""
            | otherwise = "\nLeft unique InLinks: " <> 
                T.intercalate "," (snd <$> lLinks) <> "\n"
        rU
            | null rLinks = ""
            | otherwise = "\nRight unique InLinks: " <> 
                T.intercalate "," (snd <$> rLinks) <> "\n"
        lteDiffRenders
            | all nullLTEDiff lteDiffs = ""
            | otherwise = "Shared InLink diffs:\n" <>
                T.intercalate "\n" (renderLTEDiff <$> lteDiffs)

nullLTEDiff :: LTEDiff -> Bool
nullLTEDiff (LTEDiff _ Nothing Nothing) = True
nullLTEDiff _ = False

renderLTEDiff :: LTEDiff -> T.Text
renderLTEDiff (LTEDiff nN lT lE) = case (lT, lE) of
    (Nothing, Nothing) -> "Inlink " <> nN <> " perfectly shared."
    (Just t, Nothing) -> "Inlink " <> nN <> " has differing NodeTypes: " <>
        ((showt . fst) t) <> " vs " <> ((showt . fst) t)
    (Nothing, Just e) -> "Inlink " <> nN <> " has differing NodeEffects: " <>
        ((showt . fst) e) <> " vs " <> ((showt . fst) e)
    (Just t, Just e) -> "Inlink " <> nN <>
        " has differing NodeTypes: " <>
        ((showt . fst) t) <> " vs " <> ((showt . fst) t) <>
        "\n" <> "and NodeEffects: " <>
        ((showt . fst) e) <> " vs " <> ((showt . fst) e)

renderTableDiff :: TableDiff -> T.Text
renderTableDiff (nodes, (SD (LD lTable) (RD rTable) _)) = case rows of
    []  -> ""
    mis -> topLine <> "\n" <> (T.intercalate "\n" mis)
    
    where
        rows = zipWith (<>) inputRows tOutputs
        topLine = T.intercalate "\t" $ fst orders <> [nN]
        orders = isoBimap (gateOrder . nodeGate) nodes
        nN = (nodeName . nodeMeta . fst) nodes
        inputRows =
            (T.intercalate "\t" . fmap showt . U.toList) <$> vecs
        tOutputs = ((<>) "\t") <$> outs
        (vecs, outs) = unzip $ L.sortBy (compare `on` fst) $ zipdLR
        zipdLR = ((<>) "\t" . showt) <<$>> (zipWith zipper lList rList)
        zipper (x, y) (_, b) = (x, (y, b))
        lList = L.sortBy (compare `on` fst) $ Map.toList lTable
        rList = L.sortBy (compare `on` fst) $ Map.toList rTable

-- Write out a DMModel to Text, but do not write out a TruthTable if the
-- GateOrigin is LogicalExpression OR Both. 
purgeTableRenderDMMS :: FileFormatVersion
                     -> DMModel
                     -> CitationDictionary
                     -> T.Text
purgeTableRenderDMMS ver dmm cDict =
    T.intercalate "\n\n" [ "FormatVersion: " <> (Ver.prettySemVer ver)
                         , purgeTableRenderDMModel dmm
                         , renderCDict cDict
                         ]

purgeTableRenderDMModel :: DMModel -> T.Text
purgeTableRenderDMModel (Fine (ModelLayer mg mmd)) =
    dmmsWrap "Model" entries Nothing
    where
        entries = renderMMeta mmd <> "\n\n"
               <> purgeTableRenderMGraph mg
purgeTableRenderDMModel (LayerBinding mm (ModelLayer mg mmd) dmm) =
    dmmsWrap "Model" entries Nothing
        where
            entries = renderMMeta mmd <> "\n\n"
                   <> renderMMaping mm <> "\n\n"
                   <> purgeTableRenderMGraph mg  <> "\n\n"
                   <> purgeTableRenderDMModel dmm

purgeTableRenderMGraph :: ModelGraph -> T.Text
purgeTableRenderMGraph mg = dmmsWrap "ModelGraph" entries Nothing
    where
        entries = T.intercalate "\n\n" nodes
        nodes = purgeTableRenderDMMSNode ranges <$> dmmsNS
        ranges = Map.fromList $ (nodeRange . fst) <$> dmmsNS
        dmmsNS = dmmsNodes mg

purgeTableRenderDMMSNode :: LayerRange -> DMMSNode -> T.Text
purgeTableRenderDMMSNode r (n, ls) = dmmsWrap "Node" entries (Just nName)
    where
        entries = T.intercalate "\n\n" $ [meta, gate] <> links
        meta = renderNMeta $ nodeMeta n
        gate = purgeTableRenderGate r n
        links = renderNamedLink <$> ls
        nName = (nodeName . nodeMeta) n

purgeTableRenderGate :: LayerRange -> DMNode -> T.Text
purgeTableRenderGate lr n = dmmsWrap "NodeGate" entries Nothing
    where
        entries = case gateOrigin nGate of
            DMMSTruthTable -> renderTableG nGate
            _ -> renderDiscreteG lr nGate
        nGate = nodeGate n


----------------------------------------------------------------------------
-- Render DMExperiment output. Note the use of Data.Text.Lazy to try to clear
-- the result from memory as quickly as possible. 

renderDMExpOutput :: DMExpOutput -> TL.Text
renderDMExpOutput dmExpOP = expOPT <> "\n" <> layerGatesT <> "\n" <> lniBMapT
    where
        expOPT = (renderSingleExpOP mM lniBMap . dmExpOutput) dmExpOP
        layerGatesT = "Layer Gates: " <> TL.intercalate "\n" gateTs
        lRange = opLayerRange dmExpOP
        gateTs = renderDiscreteGL lRange <$> (layerGateSet dmExpOP)
        lniBMapT = "LayerNameIndexBimap: " <> TL.intercalate ", " lniBMapPairTs
        lniBMapPairTs = (fmap (TL.pack . show) . BM.toList) lniBMap
        lniBMap = layerNIBM dmExpOP
        mM = layerMM dmExpOP

renderDiscreteGL :: LayerRange -> NodeGate -> TL.Text
renderDiscreteGL r ng
    | length assigns == 1
                = "\t" <> nName <>" *= " <> (renderExprL boolNS $ last exprs)
    | otherwise = TL.intercalate "\n" rExprs
    where
        rExprs = ("\t" <>) <$> (zipWith ((<> ) . (<> " *= "))
                            gStates $ renderExprL boolNS <$> exprs)
        gStates = ((assignName <>) . showtl . fst) <$> assigns
        exprs = snd <$> assigns
--      We never write out the zeroth state in a dmms, so only take the tail
--      of the gate assignments. 
        assigns = (tail . gateAssigns) ng
        assignName = nName <> ":"
        nName = (TL.fromStrict . gNodeName) ng
        boolNS = (Map.keysSet . Map.filter (== 1)) r

renderExprL :: Set.HashSet NodeName -> NodeExpr -> TL.Text
renderExprL _ (GateLit b) = showtl b
renderExprL s (GateConst n st) = case Set.member n s of
    True -> case st of
        0 -> "not " <> tlN
        _ -> tlN
    False -> tlN <> ":" <> showtl st
    where
        tlN = TL.fromStrict n
renderExprL s (Not expr) = "not " <> renderExprL s expr
renderExprL s (Pars expr) = "(" <> renderExprL s expr <> ")"
renderExprL s (Binary And expr1 expr2) =
    (renderExprL s expr1) <> " and " <> (renderExprL s expr2)
renderExprL s (Binary Or expr1 expr2) =
    (renderExprL s expr1) <> " or " <> (renderExprL s expr2)

renderSingleExpOP :: ModelMapping -> LayerNameIndexBimap -> ExpOutput -> TL.Text
renderSingleExpOP mM lniBMap expOutPut = outputT <> "\n" <> "Experiment: \n" <>
    vexExpT <> "\n" <> "ExperimentMark: " <> expMarkT
    where
        vexExpT = (renderVEXExperiment . opVexExp) expOutPut
        expMarkT = (showtl . expMark) expOutPut
        outputT = (renderExpOP mM lniBMap . expOP) expOutPut

renderVEXExperiment :: VEXExperiment -> TL.Text
renderVEXExperiment (VXTC vexTC) = renderTCVEXExperiment vexTC
renderVEXExperiment (TXSC vexScan) = renderScanVEXExperiment vexScan


-- Render TimeCourse experiments. 
renderTCVEXExperiment :: VEXTimeCourse -> TL.Text
renderTCVEXExperiment tcExp = case tcExp of
    GeneralTC inEnv 
              expStep
              vexPlss
              mVPVal
             (VEXTCCMeta exReps fkds mPRMNGSeed mExNm doWriteRs) ->
        vexWrap "GeneralExperiment" bLines $ Just $
            TL.fromStrict (fromJust mExNm)
        where
            bLines = [
                  "ExperimentName: " <> TL.fromStrict (fromJust mExNm)
                , renderVexVar "SampleSize" showtl Nothing exReps
                , renderManualSeed mPRMNGSeed
                , renderDoWriteResults doWriteRs
                , renderExperimentStep expStep
                , renderInitialEnvironment inEnv
                , renderFigKinds fkds
                , maybe "" renderVEXPaperValidation mVPVal
                ] <> fmap renderVEXInputPulse vexPlss
    Pulse1 (t_0, t_end) inEnv dur (pName, pState)
        (VEXTCCMeta exReps fkds mPRMNGSeed mManualName doWriteRs) ->
        vexWrap "Pulse1" bLines Nothing
        where
            bLines = [
                  renderUserDuration "t_0" t_0
                , renderInitialEnvironment inEnv
                , renderUserDuration "Duration" dur
                , "FlipTo: " <> TL.fromStrict pName <> ", " <> showtl pState
                , renderVexVar "SampleSize" showtl (Just 1) exReps
                , renderFigKinds fkds
                , renderManualSeed mPRMNGSeed
                , renderManualName mManualName
                , renderDoWriteResults doWriteRs
                , renderUserDuration "t_end" t_end
                ]
    KnockDOverE (t_0, t_end) inEnv dur nAlts
        (VEXTCCMeta exReps fkds mPRMNGSeed mManualName doWriteRs) ->
        vexWrap "KDOE" bLines Nothing
        where
            bLines = [
                  renderUserDuration "t_0" t_0
                , renderInitialEnvironment inEnv
                , renderUserDuration "Duration" dur
                , renderNodeAlterations nAlts
                , renderVexVar "SampleSize" showtl (Just 1) exReps
                , renderFigKinds fkds
                , renderManualSeed mPRMNGSeed
                , renderManualName mManualName
                , renderDoWriteResults doWriteRs
                , renderUserDuration "t_end" t_end
                ]
    KDOEAtTransition (t_0, t_end) inEnv pDur (pN, pSt) nAlts
        (VEXTCCMeta exReps fkds mPRMNGSeed mManualName doWriteRs) ->
        vexWrap "KDOEAtTransition" bLines Nothing
        where
            bLines =[
                  renderUserDuration "t_0" t_0
                , renderInitialEnvironment inEnv
                , renderUserDuration "Duration" pDur
                , "FlipTo: " <> TL.fromStrict pN <> ", " <> showtl pSt
                , renderVexVar "SampleSize" showtl (Just 1) exReps
                , renderNodeAlterations nAlts
                , renderFigKinds fkds
                , renderManualSeed mPRMNGSeed
                , renderManualName mManualName
                , renderDoWriteResults doWriteRs
                , renderUserDuration "t_end" t_end
                ]

-- Consume a vex keyword, the content for that keyword, and properly wrap the
-- second in the first. Optionally add a commented note at the end. 
vexWrap :: TL.Text -> [TL.Text] -> Maybe TL.Text -> TL.Text
vexWrap keyword bLines mComment =
    keyword <> "{\n" <> body <> "\n" <> keyword <> "}" <> commentT
    where
        body = (TL.intercalate "\n" . filter (not . TL.null)) bLines
        commentT = maybe "" (\cNote -> " // " <> cNote) mComment

-- Render a VEX file assignment that might have a default value that we
-- want rewritten. 
renderVexVar :: (Show a, Eq a)
              => TL.Text
              -> (a -> TL.Text)
              -> Maybe a
              -> a
              -> TL.Text
renderVexVar vName renderF mDefault vexV = case (vexV ==) <$> mDefault of
    Nothing -> vName <> ": " <> renderF vexV
    Just False -> vName <> ": " <> renderF vexV
    Just True -> ""

renderManualSeed :: ManualSeed -> TL.Text
renderManualSeed = maybe "" (\sd -> "ManualPRNGSeed: " <> showtl sd)

renderDoWriteResults :: DoWriteResults -> TL.Text
renderDoWriteResults doWriteRs
    | doWriteRs = "WriteResults: True"
    | otherwise = ""

renderManualName :: ManualName -> TL.Text
renderManualName = maybe "" (\x -> "ExperimentName: " <> showtl x)

renderExperimentStep :: ExperimentStep -> TL.Text
renderExperimentStep = showtl

renderInitialEnvironment :: InitialEnvironment -> TL.Text
renderInitialEnvironment inEnv = vexWrap "StartingModelState" bLines Nothing
    where
        bLines = "InputCoordinate: " : ((fmap coordF . initCoord) inEnv)
            <> [(maybe "" renderBarcodeFilter . initFilters) inEnv]
        coordF (nName, nState) = TL.fromStrict nName <> ":" <> showtl nState

renderBarcodeFilter :: BarcodeFilter -> TL.Text
renderBarcodeFilter bcFilt = case bcFilt of 
    (OnlyBarCodesWithAny flts) -> "OnlyBarCodesWithAny: " <>
        (TL.intercalate ", " . fmap renderF) flts
    (OnlyBarCodesWithAll flts) -> "OnlyBarCodesWithAll: " <>
        (TL.intercalate ", " . fmap renderF) flts
    (ExcludeBarCodesWithAny flts) -> "ExcludeBarCodesWithAny: " <>
        (TL.intercalate ", " . fmap renderF) flts
    (ExcludeBarCodesWithAll flts) -> "ExcludeBarCodesWithAll: " <>
        (TL.intercalate ", " . fmap renderF) flts
    where
        renderF (nName, phName) = TL.fromStrict (nName <> ":" <> phName)


renderFigKinds :: FigKinds -> TL.Text
renderFigKinds fgKinds
    | L.null bLines = ""
    | otherwise = vexWrap "Figures" bLines Nothing
    where
        bLines = [nTCText, phTCText, nAvgNodeNames, phAvgSwitchNames]
        nTCText = (nodeTCF . nodeTimeCourse) fgKinds
        nodeTCF = renderVexVar "NodeTimeCourse" showtl (Just True)
        phTCText = (phTCF . phenotypeTimeCourse) fgKinds
        phTCF = renderVexVar "PhenotypeTimeCourse" showtl (Just False)
        nAvgNodeNames = (nodeAvgTCF . nodeAvgBars) fgKinds
        nodeAvgTCF = renderVexVar "AvgBarChartNodes" renderTList (Just [])
        phAvgSwitchNames = (phAvgTCF . phenotypeAvgBars) fgKinds
        phAvgTCF = renderVexVar "AvgBarChartSwitches" renderTList (Just [])

renderTList :: [T.Text] -> TL.Text
renderTList = TL.fromStrict . T.intercalate ", "

renderVEXPaperValidation :: VEXPaperValidation -> TL.Text
renderVEXPaperValidation (VEXPValue vObsPs pMID vPVCTypes) =
    vexWrap "Validation" bLines Nothing
    where
        bLines = (renderVEXObservationPair <$> (NL.toList vObsPs)) <> [
              renderVexVar "PMID" showtl Nothing pMID
            , renderVexVar "CellTypes" TL.fromStrict Nothing vPVCTypes
            ]

renderVEXObservationPair :: VEXObservationPair -> TL.Text
renderVEXObservationPair vObsPair = vexWrap "ObservationPair" bLines Nothing
    where
        bLines = [obsNText, twText, nodeResponsesT, phResponsesT, 
            TL.fromStrict gNotes, renderMatchComments mComms]
        phResponsesT = renderVexVar "PhenotypeResponses" renderVEXPhResponses
            (Just []) vPhResps
        nodeResponsesT = renderVexVar "NodeResponses" renderVEXNodeResponses
            (Just []) vNResps
        twText = renderVexVar "TimeWindows" twTextF Nothing tws
        twTextF (i, j) = showtl i <> ", " <> showtl j
        obsNText = renderVexVar "ClusterName" TL.fromStrict Nothing vObsPN
        VEXObsPair vObsPN tws vNResps vPhResps gNotes mComms = vObsPair

renderVEXNodeResponses :: [VEXNodeResponse] -> TL.Text
renderVEXNodeResponses vNResps = TL.intercalate ", " $
    renderVEXNodeResponse <$> vNResps
    where
        renderVEXNodeResponse (VNResp nName vResp figRef figComment) =
            TL.fromStrict nName <> showtl vResp <> ":" <> TL.fromStrict figRef
            <> "(" <> TL.fromStrict figComment <> ")"

renderVEXPhResponses :: [VEXPhenotypeResponse] -> TL.Text
renderVEXPhResponses vPhResps = TL.intercalate ", " $
    renderVEXPhResponse <$> vPhResps
    where
        renderVEXPhResponse (VPhResp swName phName vResp figRef figComment) =
            TL.fromStrict swName <> ":" <> TL.fromStrict phName  <> ":"
            <> showtl vResp <> ":" <> TL.fromStrict figRef
            <> "(" <> TL.fromStrict figComment <> ")"

renderMatchComments :: [(T.Text, T.Text)] -> TL.Text
renderMatchComments [] = ""
renderMatchComments rPairs =
    vexWrap "MatchComments" (pairTLF <$> rPairs) Nothing
    where
        pairTLF (rN, rMComm) = TL.fromStrict rN <> ":" <> TL.fromStrict rMComm

renderVEXInputPulse :: VEXInputPulse -> TL.Text
renderVEXInputPulse (VEXInPt vexRIC vexNodeAlts vexDur) =
    vexWrap "Pulse" [ipFixText, durText, nAltsWrapL] Nothing
    where
        ipFixText = renderVexVar "InputFix" renderPairsTL Nothing vexRIC
        durText = renderUserDuration "Duration" vexDur
        nAltsWrapL = renderNodeAlterations vexNodeAlts

renderNodeAlterations :: [NodeAlteration] -> TL.Text
renderNodeAlterations [] = ""
renderNodeAlterations nAlts = vexWrap "NodeAlterations" nAltLines Nothing
    where
        nAltLines = fmap renderNAlts nAlts
        renderNAlts (NodeLock nName nState lockProb) = TL.fromStrict nName <>
            ": " <> showtl nState <> ", " <> showtl lockProb
        renderNAlts (GradientNudge nName NudgeUp nudgeProp) =
            TL.fromStrict nName <> ": Up, " <> showtl nudgeProp
        renderNAlts (GradientNudge nName NudgeDown nudgeProp) =
            TL.fromStrict nName <> ": Down, " <> showtl nudgeProp

-- When rendering a VEX file, we only ever want to write out a UserD Duration. 
renderUserDuration :: TL.Text -> Duration -> TL.Text
renderUserDuration _ (DefaultD _) = ""
renderUserDuration vexVarName (UserD i) = vexVarName <> ": " <> showtl i <> "\n"


-- Render Scans
renderScanVEXExperiment :: VEXScan -> TL.Text
renderScanVEXExperiment (VEXScan
    scKind
    inEnv
    mScNm
    nAlts
    iFix
    maxN
    relN
    stopPhs
    expStep
    (plottingSws, plottingNs)
    doWriteRs) = vexWrap "Scan" bLines Nothing
    where
        bLines = [
              renderInitialEnvironment inEnv
            , renderVexVar "Max_T" showtl Nothing maxN
            , renderVexVar "Relevant_T" showtl Nothing relN
            , maybe "" (renderVexVar "ScanName" showtl Nothing) mScNm
            , renderVexVar "InputFix" renderPairsTL (Just []) iFix
            , renderVexVar "StopPhenotypes" renderPairsTL (Just []) stopPhs
            , renderExperimentStep expStep
            , renderVexVar "ScanSwitches" renderTList (Just []) plottingSws
            , renderVexVar "ScanNodes" renderTList (Just []) plottingNs
            , renderScanKind scKind
            , renderNodeAlterations nAlts
            , renderDoWriteResults doWriteRs
            ]

renderPairsTL :: (TextShow a, TextShow b) => [(a, b)] -> TL.Text
renderPairsTL = TL.intercalate ", " . fmap pairTLF
    where pairTLF (x, y) = showtl x <> ":" <> showtl y

renderScanKind :: ScanKind -> TL.Text
renderScanKind (EnvSc envScan) = renderEnvScan envScan
renderScanKind (KDOESc kdoeScan) = renderKDOEScan kdoeScan
renderScanKind (EnvKDOEScan envScan kdoeScan x_Axis) =
    vexWrap "EnvKDOEScan" bLines Nothing
    where
        bLines = [
              renderEnvScan envScan
            , renderKDOEScan kdoeScan
            , renderVexVar "X_Axis" showtl Nothing x_Axis
            ]
renderScanKind (TwoDEnvScan envScan1 envScan2 doOverLayVs mKDOeScan) =
    vexWrap "TwoDEnvScan" bLines Nothing
    where
        bLines = [
              renderEnvScan envScan1
            , renderEnvScan envScan2
            , renderVexVar "ValuesOnHeatMap" showtl (Just False) doOverLayVs
            , maybe "" renderKDOEScan mKDOeScan
            ]
renderScanKind (ThreeDEnvScan envScan1 envScan2 envScan3 doOverLayVs nAlts) =
    vexWrap "ThreeDEnvScan" bLines Nothing
    where
        bLines = [
              renderEnvScan envScan1
            , renderEnvScan envScan2
            , renderEnvScan envScan3
            , renderVexVar "ValuesOnHeatMap" showtl (Just False) doOverLayVs
            , renderNodeAlterations nAlts
            ]

renderEnvScan :: EnvScan -> TL.Text
renderEnvScan envScan = renderVexVar "EnvironmentalScan" envScF Nothing envScan
  where
    envScF (StepSpecESC nName stepLevels) =
      TL.fromStrict nName <> ": " <> showtl stepLevels
    envScF (RangeESC nName stState endState scSteps) = TL.fromStrict nName <>
      ":" <> showtl stState <> "," <> showtl endState <> "," <> showtl scSteps
    envScF (WholeESC nName scSteps) =
      TL.fromStrict nName <> ":" <> showtl scSteps


renderKDOEScan :: KDOEScan -> TL.Text
renderKDOEScan kdoeScan = renderVexVar "KDOEScan" kdoeScF Nothing kdoeScan
  where
    kdoeScF (StepSpecKDOESC kdoes lockProbs) =
      renderKDOEs kdoes <> ": " <> showtl lockProbs
    kdoeScF (RangeKDOESC kdoes stLockProb endLockProb scSteps) = 
      renderKDOEs kdoes <> ":" <> showtl stLockProb <> "," <> showtl endLockProb
      <> "," <> showtl scSteps
    kdoeScF (WholeKDOESC kdoes scSteps) =
      renderKDOEs kdoes <> ":" <> showtl scSteps
    renderKDOEs kds = "(" <> renderPairsTL kds <> ")"

-- Render experiment results
renderExpOP :: ModelMapping -> LayerNameIndexBimap -> ExpOP -> TL.Text
renderExpOP mM lniBMap (TCO ress) =
    (TL.intercalate "\n" . fmap (renderTCOutput mM lniBMap)) ress
renderExpOP mM lniBMap (SCO ress) = case ress of
    ScRe rawRess ->
        (TL.intercalate "\n" . fmap (renderRawScanResult mM lniBMap)) rawRess
    ScPr preppedRess ->
        (TL.intercalate "\n" . fmap renderScanResult) preppedRess
    

renderTCOutput :: ModelMapping
               -> LayerNameIndexBimap
               -> (Barcode, RepResults)
               -> TL.Text
renderTCOutput mM lniBMap (bc, rRess) = "Barcode, " <>
    (TL.intercalate ", " . fmap renderBar) bc <> "\n" <>
    "RepResults \n" <> renderRepResults mM lniBMap rRess

renderBar :: Bar -> TL.Text
renderBar br = TL.intercalate ", " [bKindT, aSizeT, sNameT, phNamesT]
    where
        bKindT = "BarKind:" <> (renderBarKind . barKind) br
        aSizeT = "AttSize:" <> (showtl . attractorSize) br
        sNameT = "SwitchName:" <> (TL.fromStrict . switchName) br
        phNamesT = "PhenotypeNames:" <> TL.intercalate "-" phNamesTs
        phNamesTs = (fmap TL.fromStrict . phenotypeNames) br

renderBarKind :: BarKind -> TL.Text
renderBarKind (FullMiss bHeight) = "FullMiss " <> showtl bHeight
renderBarKind (MatchBar slices lColor) =
    "MatchBar " <> slicesT <> " Bar color: " <> lColorT
    where
        slicesT = TL.intercalate "-" $ renderSlice <$> slices
        lColorT = (TL.pack . SC.sRGB24show) lColor

renderSlice :: Slice -> TL.Text
renderSlice (Miss attSize) = "\n    Miss " <> showtl attSize
renderSlice (Match _ attMatchIndices phName) = "\n    Match " <> 
    attMatchIndicesT <>  " " <> "PhenotypeName: " <>
    TL.fromStrict phName
    where
        attMatchIndicesT = "attMatchIndices: " <> (TL.intercalate ", " .
            fmap attMatchIndicesTF . NL.toList) attMatchIndices
        attMatchIndicesTF (matchPhName, matchInts, mPHEIErrorLength) =
            TL.fromStrict matchPhName <> " matches: " <> showtl matchInts <>
            mPHEIErrorLengthT
            where
                mPHEIErrorLengthT = maybe "" phEIF mPHEIErrorLength
                phEIF (phEI, errL) = ", PHEIndex: " <> showtl phEI <>
                    ", PhenotypeError length: " <> showtl errL

-- Render bare results 
renderRepResults :: ModelMapping -> LayerNameIndexBimap -> RepResults -> TL.Text
renderRepResults mM lniBMap (timelinesss, _) = inCF3 timelineTsss
  where
    timelineTsss = (fmap . fmap . fmap) (renderTimeline mM lniBMap) timelinesss

renderTimeline :: ModelMapping -> LayerNameIndexBimap -> Timeline -> TL.Text
renderTimeline mM lniBMap tmln = nodeT <> "\n" <> phenotypeT
    where
        phenotypeT = TL.intercalate "\n" $ renderPhPrevalence <$> phList
        phList = concatMap snd switchList
        nodeT = TL.intercalate "\n" $ renderNodeHistory <$> nodeList
        (nodeList, switchList) = tpTimeline mM lniBMap tmln

renderNodeHistory :: NodeHistory -> TL.Text
renderNodeHistory (nName, tmln) = TL.fromStrict nName <> ", " <> tmlnT
    where
        tmlnT = TL.intercalate ", " $ tmlnF <$> tmln
        tmlnF (nSt, wFcd)
            | wFcd = showtl nSt <> ":T"
            | otherwise = showtl nSt <> ":F"

renderPhPrevalence :: PhenotypePrevalence -> TL.Text
renderPhPrevalence (phName, phPrevs) = TL.fromStrict phName <> ", " <> phPrevT
    where
        phPrevT = TL.intercalate ", " $ phPrevF <$> phPrevs
        phPrevF True = "T"
        phPrevF False = "F"

-- Timelines are vectors of whole network states. Often, we need vectors of
-- DMNode time sequences with accompanying Phenotype prevalences. 
tpTimeline :: ModelMapping -> LayerNameIndexBimap -> Timeline -> TPTimeLine
tpTimeline mM lniBMap tmln = (namedNodeFirstLists, phPrevalences)
    where
        phPrevalences = (fmap . fmap . fmap) annotatorF nonEmptySwPhNs
        annotatorF phName = (phName,(B.toList . B.map (elem phName)) presPhsVec)
        nonEmptySwPhNs :: [(SwitchName, [PhenotypeName])]
        nonEmptySwPhNs = (fmap . fmap . concatMap) allPhNames nonEmptySwPhs
        nonEmptySwPhs = snd <<$>> (nonEmptyPhenotypes mM)
        namedNodeFirstLists :: [(NodeName, [(NodeState, WasForced)])]
        namedNodeFirstLists = zipWith namerF [0..] nodeFirstLists
        namerF i x = (lniBMap BM.!> i, x)
        nodeFirstLists = L.transpose annoLists
        annoLists :: [[(NodeState, WasForced)]]
        annoLists = (B.toList . B.map U.toList) anolVecs
        (anolVecs, presPhsVec) = B.unzip tmln


-- Vectors of DMNode time sequences with accompanying Phenotype prevalences. 
type TPTimeLine = ([NodeHistory], [(SwitchName, [PhenotypePrevalence])])
type NodeHistory = (NodeName, [(NodeState, WasForced)])
type PhenotypePrevalence = (PhenotypeName, [WasPresent])

type WasPresent = Bool

-- Render the results of a DMScan, after being processed down to stop phenotype
-- distributions, phenotype prevelances, and node averages. 
renderScanResult :: (Barcode, ScanPrep) -> TL.Text
renderScanResult (bc, scPrep) =  body <> "\n\n\n\n\n" <> barcodeInfo
  where
    barcodeInfo = "Barcode: \n" <> (TL.intercalate "\n" . fmap renderBar) bc <>
      "\n"
    body = case scPrep of
      SPREnv (stopDs, phDists, nodeStats) inptName spread -> topRow <> "\n" <>
        TL.intercalate "\n" (zipWith stitch2 inputRows dataRows)
        where
          dataRows = zipWith3 stitch3 phStopDataRows phDataRows nodeDataRows
          phStopDataRows = mkPhStopMapDataRow <$> stopDs
          phDataRows = mkPhMapDataRow <$> phDists
          nodeDataRows = mkNodeMapDataRow <$> nodeStats
          inputRows = showtl <$> spread
          topRow = mkTopRow [inptName] (stopDs, phDists, nodeStats)            
      SPRKDOE (stopDs, phDists, nodeStats) lockNodes probValues -> topRow <>
        "\n" <> TL.intercalate "\n" (zipWith stitch2 inputRows dataRows)
        where
          dataRows = zipWith3 stitch3 phStopDataRows phDataRows nodeDataRows
          phStopDataRows = mkPhStopMapDataRow <$> stopDs
          phDataRows = mkPhMapDataRow <$> phDists
          nodeDataRows = mkNodeMapDataRow <$> nodeStats
          inputRows = prependValues <$> probValues
          prependValues = (TL.intercalate ", " . fmap showtl . 
            L.replicate (length lockNodes))
          topRow = mkTopRow mergedLockNodes (stopDs, phDists, nodeStats)
          mergedLockNodes = mergeLockP <$> lockNodes
      SPREnvKDOE scanStatss inptName spread lockNodes probValues -> topRow <>
        "\n" <> TL.intercalate "\n" (zipWith stitch2 inputRows dataRows)
        where
          dataRows = zipWith3 stitch3 phStopDataRows phDataRows nodeDataRows
          phStopDataRows = concat $ mkPhStopMapDataRow <<$>> stopDss
          phDataRows = concat $ mkPhMapDataRow <<$>> phDistss
          nodeDataRows = concat $ mkNodeMapDataRow <<$>> nodeStatsss
          inputRows = (TL.intercalate ", " . fmap showtl) <$> spacedInputRowVs
          spacedInputRowVs = insertF <$> (sequenceA [spread, probValues])
          insertF [] = []
          insertF (v:vs) = (L.replicate (length lockNodes) v) <> vs
          topRow = maybe "" mkTopRowF (L.uncons scanStatss)
          mkTopRowF = mkTopRow (inptName:(mergeLockP <$> lockNodes)) . fst
          (stopDss, phDistss, nodeStatsss) = unzip3 scanStatss
      SPRTwoEnvWithoutKDOE scanStatss inptName1 spread1 inptName2 spread2 ->
        topRow <> "\n" <> TL.intercalate "\n"
          (zipWith stitch2 inputRows dataRows)
        where
          dataRows = zipWith3 stitch3 phStopDataRows phDataRows nodeDataRows
          phStopDataRows = concat $ mkPhStopMapDataRow <<$>> stopDss
          phDataRows = concat $ mkPhMapDataRow <<$>> phDistss
          nodeDataRows = concat $ mkNodeMapDataRow <<$>> nodeStatsss
          inputRows = (TL.intercalate ", " . fmap showtl) <$> inputRowVs
          inputRowVs = sequenceA [spread1, spread2]
          topRow = maybe "" mkTopRowF (L.uncons scanStatss)
          mkTopRowF = mkTopRow [inptName1, inptName2] . fst
          (stopDss, phDistss, nodeStatsss) = unzip3 scanStatss
      SPRTwoEnvWithKDOE scanStatsss inptName1 spread1
                                    inptName2 spread2
                                    lockNodes probValues ->
        topRow <> "\n" <> TL.intercalate "\n"
          (zipWith stitch2 inputRows dataRows)
        where
          dataRows = zipWith3 stitch3 phStopDataRows phDataRows nodeDataRows
          phStopDataRows = (concat2 . fmap3 mkPhStopMapDataRow) stopDsss
          phDataRows = (concat2 . fmap3 mkPhMapDataRow) phDistsss
          nodeDataRows = (concat2 . fmap3 mkNodeMapDataRow) nodeStatssss
          inputRows = (TL.intercalate ", " . fmap showtl) <$> inputRowVs
          inputRowVs = sequenceA [spread1, spread2, probValues]
          topRow :: TL.Text
          topRow = (maybe "" . maybe "") (mkTopRow nNames) mmScanStat
          mmScanStat ::  Maybe (Maybe ScanStats)
          mmScanStat = ((fmap . fmap) fst . fmap fst . L.uncons . fmap L.uncons)
                        scanStatsss
          nNames = inptName1 : inptName2 : (mergeLockP <$> lockNodes)
          (stopDsss, phDistsss, nodeStatssss) =
                                        (unzip3 . fmap unzip3) scanStatsss
      SPRThreeEnv scanStatsss inptName1 spread1
                              inptName2 spread2
                              inptName3 spread3
                  (mScanStatsss, nAlts) -> topRow <> "\n" <> TL.intercalate "\n"
        (zipWith stitch2 inputRows dataRows)
        where
          dataRows = zipWith3 stitch3 phStopDataRows phDataRows nodeDataRows
          phStopDataRows = (concat2 . fmap3 mkPhStopMapDataRow) stopDsss
          phDataRows = (concat2 . fmap3 mkPhMapDataRow) phDistsss
          nodeDataRows = (concat2 . fmap3 mkNodeMapDataRow) nodeStatssss
          inputRows
            | isNothing mScanStatsss = TL.intercalate ", " <$> inputRowTs
            | otherwise = TL.intercalate ", " <$> doubledInptRTs
          doubledInptRTs = ((addWT <$> inputRowTs) <> (addMUT <$> inputRowTs))
          addMUT ts = ts <> ["MUT"]
          addWT ts = ts <> ["WT"]
          inputRowTs = showtl <<$>> (sequenceA [spread1, spread2, spread3])
          topRow :: TL.Text
          topRow = (maybe "" . maybe "") (mkTopRow nNames) mmScanStat
          mmScanStat ::  Maybe (Maybe ScanStats)
          mmScanStat = ((fmap . fmap) fst . fmap fst . L.uncons . fmap L.uncons)
                        scanStatsss
          nNames
            | null nAlts = [inptName1, inptName2, inptName3]
            | otherwise = [inptName1, inptName2, inptName3, "Mutation Status"]
          (stopDsss, phDistsss, nodeStatssss) =
            ((unzip3 . fmap unzip3) scanStatsss) <> mTripletsss
          mTripletsss = maybe ([],[],[]) (unzip3 . fmap unzip3) mScanStatsss
    concat2 = concat . concat
    fmap3 = fmap . fmap . fmap
    stitch2 xs ys = xs <> ", " <> ys
    stitch3 phSDR phDR nDR = phSDR <> ", " <> phDR <> ", " <> nDR
    mergeLockP (lN, lockV) = lN <> ":" <> showt lockV

-- Useful recursive intercalation functions:
inCF :: [TL.Text] -> TL.Text
inCF = TL.intercalate "\n"

inCF2 :: [[TL.Text]] -> TL.Text
inCF2 = inCF . fmap inCF

inCF3 :: [[[TL.Text]]] -> TL.Text
inCF3 = inCF2 . (fmap . fmap) inCF

inCF4 :: [[[[TL.Text]]]] -> TL.Text
inCF4 = inCF3 . (fmap . fmap . fmap) inCF

mkPhStopMapDataRow :: StopDistribution -> TL.Text
mkPhStopMapDataRow (stopDM, noStopFrac) = (showtl noStopFrac) <> ", " <>
    mkPhMapDataRow stopDM

mkPhMapDataRow :: PhDistribution -> TL.Text
mkPhMapDataRow = TL.intercalate ", " . fmap showtl . Map.elems

mkNodeMapDataRow :: ScanNodeStats -> TL.Text
mkNodeMapDataRow = TL.intercalate ", " . fmap (showtl . fst) . Map.elems

mkTopRow :: [NodeName]
         -> ([StopDistribution], [PhDistribution], [ScanNodeStats])
         -> TL.Text
mkTopRow nNames (stopDs, phDists, nodeStats) = TL.intercalate ", " $
    [nNamesT, "noStop", phStopTopRow, phTopRow, nodeTopRow]
    where
        nNamesT = (TL.intercalate ", " . fmap TL.fromStrict) nNames
        phStopTopRow = maybe "" phStopTopRowF (L.uncons stopDs)
        phStopTopRowF = mapTRF . fst
        phTopRow = mkMapTopRow phDists
        nodeTopRow = mkMapTopRow nodeStats
        mkMapTopRow maps = maybe "" mapTRF (L.uncons maps)
        mapTRF = TL.intercalate ", " . fmap TL.fromStrict . Map.keys . fst

-- Render the unprocessed recsults of a DMScan. 
renderRawScanResult :: ModelMapping
                    -> LayerNameIndexBimap
                    -> (Barcode, ScanResult)
                    -> TL.Text
renderRawScanResult mM lniBMap (bc, scRes) = preface <> body
    where
        preface = "Barcode, " <> (TL.intercalate ", " . fmap renderBar) bc <>
            "\n" <> "ScanResults\n"
        body = case scRes of
            (SKREnv tmlnss) -> inCF2 $ renderTimeline mM lniBMap <<$>> tmlnss
            (SKRKDOE tmlnss) -> inCF2 $ renderTimeline mM lniBMap <<$>> tmlnss
            (SKREnvKDOE tmlnsss) -> inCF3 $ (fmap . fmap . fmap)
                 (renderTimeline mM lniBMap) tmlnsss
            (SKRTwoEnvWithoutKDOE tmlnsss) -> inCF3 $ (fmap . fmap . fmap)
                (renderTimeline mM lniBMap) tmlnsss
            (SKRTwoEnvWithKDOE tmlnssss) -> inCF4 $ (fmap . fmap . fmap . fmap)
                (renderTimeline mM lniBMap) tmlnssss
            (SKRThreeEnv (tmlnssss, maybeTmlnssss)) -> case maybeTmlnssss of
                Nothing -> inCF4 $ (fmap . fmap . fmap . fmap)
                    (renderTimeline mM lniBMap) tmlnssss
                Just mutTmlnssss -> wildTypeF <> "\n" <> mutantTypeF
                    where
                        wildTypeF = "Wild type:\n" <>
                            (inCF4 . (fmap . fmap . fmap . fmap)
                            (renderTimeline mM lniBMap)) tmlnssss
                        mutantTypeF = "Mutants:\n" <>
                            (inCF4 . (fmap . fmap . fmap . fmap)
                            (renderTimeline mM lniBMap)) mutTmlnssss


-- Render out the data used to make node barcharts.
renderNBCData :: [[[(NodeName, U.Vector RealNodeState)]]] -> TL.Text
renderNBCData pairedVecsss = (TL.intercalate "\n" . fmap fDataF1) indexedPVecsss
  where
    indexer = showtl <$> [(0 :: Int)..]
    indexedPVecsss = zip indexer pairedVecsss
    fDataF1 (j, pairedVecss) = "Chart " <> j <> ":\n" <> body1
      where
        body1 = (TL.intercalate "\n" . fmap fDataF2) indexedPVecss
        indexedPVecss = zip indexer pairedVecss
        fDataF2 (k, pairedVecs) = "Pulse " <> k <> ":\n" <> body2
          where
            body2 = (TL.intercalate "\n" . fmap fDataF3) pairedVecs
            fDataF3 (nN, nVec) = (TL.fromStrict nN) <> ", " <>
              (TL.intercalate ", " . fmap showtl . U.toList) nVec

renderPhBCData :: [[(SwitchName, [[(PhenotypeName, U.Vector Double)]])]]
               -> TL.Text
renderPhBCData pairss = (TL.intercalate "\n" . fmap fDataF1) indexedPairss
  where
    indexer = showtl <$> [(0 :: Int)..]
    indexedPairss = zip indexer pairss
    fDataF1 (j, pairs) = "Chart " <> j <> ":\n" <> body1
      where
        body1 = (TL.intercalate "\n" . fmap fDataF2) indexedByPulsePairs
        indexedByPulsePairs = zip indexer (byPulseData pairs)
        fDataF2 (k, phD) = "Pulse " <> k <> ":\n" <> body2
          where
            body2 = (TL.intercalate "\n" . fmap fDataF3) phD
            fDataF3 (swN, phs) = (TL.fromStrict swN) <> ":\n" <> body3
              where
                body3 = (TL.intercalate "\n" . fmap fDataF4) phs
                fDataF4 (phN, avgs) = (TL.fromStrict phN) <> ", " <>
                  (TL.intercalate ", " ((fmap showtl . U.toList) avgs))

-- Rearrange Phenotype Barchart data so that it is ordered first by Pulse, 
-- rather than Switch. 
byPulseData :: [(NodeName, [[(PhenotypeName, U.Vector Double)]])]
            -> [[(NodeName, [(PhenotypeName, U.Vector Double)])]]
byPulseData pairs = zip swNames <$> phData
    where (swNames, phData) = (fmap L.transpose . unzip) pairs

-- Render csv rows for all the Node and Phenotype Responses of the
-- ObservationPairs of one PaperValidation. Include all the inputs that make
-- up the barcode we're in, as well as the attID. 
renderPValData :: LayerNameIndexBimap
               -> TCExpMeta
               -> Int
               -> Barcode
               -> PaperValidation
               -> ValidationData
               -> TL.Text
renderPValData lniBMap expMeta attID bc pVal dataBundle =
    (TL.intercalate "\n" . fmap (TL.intercalate ", ")) rowsWPMID
    where
        rowsWPMID :: [[TL.Text]]
        rowsWPMID = (((showtl . pValPMID) pVal) :) <$> rowsWBCPartial
        rowsWBCPartial = (<> bcPartialRowWAttID) <$> obsPartialRows
        bcPartialRowWAttID = (showtl attID):bcPartialRow
        bcPartialRow = renderBarPartialRow <$> bc
        obsPartialRows :: [[TL.Text]]
        obsPartialRows = concatMap renderObsPairDataF obsPairsL
        obsPairsL = (NL.toList . obsPairs) pVal
        renderObsPairDataF = renderObsPairData lniBMap expName cTypes dataBundle
        cTypes = pValCellTypes pVal
        expName = tcExpName expMeta

renderObsPairData :: LayerNameIndexBimap
                  -> T.Text
                  -> T.Text
                  -> ValidationData
                  -> ObservationPair
                  -> [[TL.Text]]
renderObsPairData lniBMap expName cTypes dataBundle obsPair = rows
    where
        rows = (frontObsRow <>) <$> rows1
        rows1 = (<> backObsRow) <$> respRows
        frontObsRow = [bgEnvC, envChangeC, nodeBGC, nodeChangeC]
        backObsRow = [showtl cTypes, showtl expName, twConC,
            twExpC, obsPNameC]
        obsPNameC = (TL.fromStrict . obsPairName) obsPair
        (twExpC, twConC) = isoBimap showtl tWindows
        nodeChangeC = case (controlNodeCh, experimentNodeCh) of
            ("", "") -> ""
            _ -> controlNodeCh <> " -> " <> experimentNodeCh
        (controlNodeCh, experimentNodeCh) = (bimapF . linearF) obsPair
        bimapF = isoBimap (TL.fromStrict . T.intercalate "; ")
        linearF = unzip . fmap conExpNAltText . nodeAlterationDiff
        nodeBGC = "B_G: " <> (TL.intercalate "; " . fmap TL.fromStrict) bgNAltTs
        bgNAltTs = (fmap nodeAltText . backgroundNodeAlts) obsPair
        envChangeC = case (fst conEnvDiffTLSs, snd conEnvDiffTLSs) of
            ("", "") -> ""
            _ -> fst conEnvDiffTLSs <> " -> " <> snd conEnvDiffTLSs
        conEnvDiffTLSs = isoBimap (showtlRIC . nameRICF) bgDiff
        bgDiff = backgroundEnvDiff obsPair
        nameRICF =  fmap (BF.first (lniBMap BM.!>)) . U.toList
        bgEnvC = "B_E: " <> showtlRIC namedBGEnvL
        showtlRIC = TL.intercalate "; " . fmap pairTLF
        pairTLF (nName, iVal) = (TL.fromStrict nName) <> ":" <> showtl iVal
        namedBGEnvL = (fmap  (BF.first (lniBMap BM.!>)) . U.toList) bgEnvVec
        bgEnvVec = backgroundEnvironment obsPair
        respRows = nRespRows <> phRespRows
        nRespRows = (uncurry renderNodeResponseRow) <$> (zip nodePairs nResps)
        phRespRows = (uncurry renderPhResponseRow) <$> (zip phPairs phResps)
        (nodePairs, phPairs) = splitAt (length nResps) statPairs
        statPairs :: [((Double, Double), Maybe (Maybe (Test StudentT)))]
        statPairs = zip preppedValues statTests
        preppedValues = (concatPair . BF.bimap (fmap (prepNValue . nRespName)) 
            (fmap (prepPhValue . phRespName))) (nResps, phResps)
        prepPhValue phN = isoBimap (fst . flip (M.!) phN . 
            ((phenotypeStatsVD dataBundle) L.!!)) tWindows
        prepNValue nodeN = isoBimap (fst . flip (B.!) (lniBMap BM.! nodeN) . 
            ((nodeStatsVD dataBundle) L.!!)) tWindows
        (nResps, phResps) = (nodeResponses obsPair, phenotypeResponses obsPair)
        statTests = obsPairStatTest lniBMap dataBundle obsPair
        tWindows = timeWindows obsPair

renderBarPartialRow :: Bar -> TL.Text
renderBarPartialRow b = maybe "FullMiss" TL.fromStrict (barPhenotype b)

renderNodeResponseRow :: ((Double, Double), Maybe (Maybe (Test StudentT)))
                      -> NodeResponse
                      -> [TL.Text]
renderNodeResponseRow ((controlAvg, experimentAvg), mmStTest) nResp = rows
    where
        rows = [nodeNmC, switchNmC, phNameC, figRefC,
            expectedResponseC, simulatedResponseC, matchDirOKC,
            matchSignificantC, matchAcceptableC, pValueC, meanConC, meanExpC,
            observedChValueC, foldChC, figureCommentC, matchCommentC]
        matchCommentC = maybe "" showtl (nMatchComment nResp)
        figureCommentC = (showtl . nRespFigureRef) nResp
        foldChC = showtl ((experimentAvg - controlAvg) / controlAvg)
        observedChValueC = showtl (experimentAvg - controlAvg)
        meanExpC = showtl experimentAvg
        meanConC = showtl controlAvg
        pValueC = case mmStTest of
            Nothing -> sSmallTL
            Just Nothing -> showtl fakePV
                where
                    fakePV :: Double
                    fakePV | controlAvg /= experimentAvg = 0 | otherwise = 1
            Just (Just stTest) -> (showtl . pValue . testSignificance) stTest
        matchAcceptableC = maybe sSmallTL (showtl . matchAcceptableCF . sndOf3)
            mSimResp
        matchSignificantC = maybe sSmallTL (showtl . matchSignificantF . sndOf3)
            mSimResp
        matchDirOKC = maybe sSmallTL (showtl . matchDirOKF . fstOf3) mSimResp
        sSmallTL = "Sample Size Too Small"
        simulatedResponseC = maybe sSmallTL (showtl . thdOf3) mSimResp
        expectedResponseC = showtl expR
        figRefC = (TL.fromStrict . nRespFigureRef) nResp
        phNameC = ""
        switchNmC = ""
        mSimResp = case mmStTest of
            Nothing -> Nothing
            Just mStTest -> Just $
                responseResults expR (controlAvg, experimentAvg) mStTest
        expR = nRespResponse nResp
        nodeNmC = (TL.fromStrict . nRespName) nResp

matchAcceptableCF :: ExpSignificant -> Bool
matchAcceptableCF ExpNotAcceptabe = False
matchAcceptableCF _ = True

matchSignificantF :: ExpSignificant -> Bool
matchSignificantF ExpSig = True
matchSignificantF _ = False

matchDirOKF :: ExpDirectionOK -> Bool
matchDirOKF DirOK = True
matchDirOKF DirNotOK = False

renderPhResponseRow :: ((Double, Double), Maybe (Maybe (Test StudentT)))
                    -> PhenotypeResponse
                    -> [TL.Text]
renderPhResponseRow ((controlAvg, experimentAvg), mmStTest) phResp = rows
    where
        rows = [nodeNmC, switchNmC, phNameC, figRefC,
            expectedResponseC, simulatedResponseC, matchDirOKC,
            matchSignificantC, matchAcceptableC,pValueC, meanConC, meanExpC,
            observedChValueC, foldChC, figureCommentC, matchCommentC]
        matchCommentC =  maybe "" showtl (phMatchComment phResp)
        figureCommentC = (showtl . phRespFigureRef) phResp
        foldChC = showtl ((experimentAvg - controlAvg) / controlAvg)
        observedChValueC = showtl (experimentAvg - controlAvg)
        meanExpC = showtl experimentAvg
        meanConC = showtl controlAvg
        pValueC = case mmStTest of
            Nothing -> sSmallTL
            Just Nothing -> showtl fakePV
                where
                    fakePV :: Double
                    fakePV | controlAvg /= experimentAvg = 0 | otherwise = 1
            Just (Just stTest) -> (showtl . pValue . testSignificance) stTest
        matchAcceptableC = maybe sSmallTL (showtl . matchAcceptableCF . sndOf3)
            mSimResp
        matchSignificantC = maybe sSmallTL (showtl . matchSignificantF . sndOf3)
            mSimResp
        matchDirOKC = maybe sSmallTL (showtl . matchDirOKF . fstOf3) mSimResp
        sSmallTL = "Sample Size Too Small"
        simulatedResponseC = maybe sSmallTL (showtl . thdOf3) mSimResp
        expectedResponseC = showtl expR
        figRefC = (TL.fromStrict . phRespFigureRef) phResp
        phNameC = (TL.fromStrict . phRespName) phResp
        switchNmC = (TL.fromStrict . phRespSwitch) phResp
        mSimResp = case mmStTest of
            Nothing -> Nothing
            Just mStTest -> Just $
                responseResults expR (controlAvg, experimentAvg) mStTest
        expR = phRespResponse phResp
        nodeNmC = ""
