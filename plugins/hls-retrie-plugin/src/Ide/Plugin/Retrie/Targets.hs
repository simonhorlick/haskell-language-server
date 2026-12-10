-- | Determines which modules a rewrite will apply to.
--
-- Retrie looks for files that could possibly match by grepping the codebase
-- for names in the pattern. This module provides an alternative lookup that
-- better integrates with the rest of HLS. The rewrite patterns are
-- constructed from the parsed source before name resolution, but identifiers
-- can be looked up in the renamed source as the spans containing the
-- identifiers are passed along unmodified. We use the 'RenameInfo' to map
-- back to 'Name's and check the hiedb to determine which modules reference
-- these 'Name's.
module Ide.Plugin.Retrie.Targets (getTargets) where

import           Control.Concurrent.STM      (readTVarIO)
import           Data.Generics               (listify)
import           Data.Hashable               (unhashed)
import qualified Data.HashMap.Strict         as HashMap
import qualified Data.HashSet                as Set
import           Data.List.Extra             (nubOrd)
import qualified Data.Map                    as Map
import           Data.Maybe                  (catMaybes, mapMaybe)
import           Data.Traversable            (for)
import           Development.IDE
import           Development.IDE.Core.Shake
import           Development.IDE.GHC.Compat
import           Development.IDE.Types.Shake (WithHieDb)
import           GHC.Parser.Annotation       (LocatedN)
import           HieDb                       (RefRow, Res, findReferences,
                                              modInfoSrcFile, (:.) (..))
import           Retrie                      (RenameInfo, Rewrite, astA)
import           Retrie.Quantifiers          (isQ)
import           Retrie.RenameInfo           (lookupName)
import           Retrie.Types                (Query (..))
import           Retrie.Universe             (Universe)

-- | The files that refer to a name.
type ReferenceIndex = Map.Map Name (Set.HashSet NormalizedFilePath)

-- | Lists the known files that the rewrites can match in.
getTargets
  :: IdeState
  -> RenameInfo -- ^ of the module the rewrites were built from
  -> [Rewrite Universe]
  -> IO [NormalizedFilePath]
getTargets state ri rewrites = do
  let extras = shakeExtras state
      names = map (groundNames ri) rewrites
  known <- toKnownFiles . unhashed <$> readTVarIO (knownTargetsVar extras)
  open <- runAction "Retrie.openReferences" state openHieAsts
  index <- referenceIndex (withHieDb extras) open (nubOrd $ concat names)
  pure $ Set.toList $ selectTargets known index names

-- | The files a set of rewrites can match in, given the names each rewrite
-- refers to. A rewrite can only match a file that contains all of the names
-- it references, or any file if no names are referenced.
--
-- For example, with @f@ referenced in A and B, and @g@ in B and C, a rewrite
-- of @f g@ can match in B.
selectTargets
  :: Set.HashSet NormalizedFilePath -- ^ the files that may be rewritten
  -> ReferenceIndex
  -> [[Name]]
  -> Set.HashSet NormalizedFilePath
selectTargets known index = foldMap matching
  where
    matching :: [Name] -> Set.HashSet NormalizedFilePath
    matching = foldr Set.intersection known . mapMaybe (`Map.lookup` index)

-- | The names a rewrite's pattern refers to. See 'Retrie.GroundTerms'.
groundNames :: RenameInfo -> Rewrite Universe -> [Name]
groundNames ri Query{qQuantifiers, qPattern} =
  mapMaybe (lookupName ri) $ listify isGround (astA qPattern)
  where
    isGround :: LocatedN RdrName -> Bool
    isGround (L _ rdr) = not $ isQ rdr qQuantifiers

-- | The HIE ASTs of the open files.
openHieAsts :: Action [(NormalizedFilePath, HieAstResult)]
openHieAsts = do
  files <- HashMap.keys <$> getFilesOfInterestUntracked
  asts <- usesWithStale GetHieAst files
  pure [(file, ast) | (file, Just (ast, _)) <- zip files asts]

-- | Look up the files that refer to each of the names. hiedb does not index
-- unsaved edits, so open files are answered from their HIE ASTs instead.
referenceIndex
  :: WithHieDb
  -> [(NormalizedFilePath, HieAstResult)] -- ^ the open files
  -> [Name]
  -> IO ReferenceIndex
referenceIndex withHieDb open names =
  fmap (Map.fromList . catMaybes) $ for names $ \ name ->
    for (nameModule_maybe name) $ \ m -> do
      rows <- withHieDb $ \ db ->
        findReferences db True (nameOccName name) (Just $ moduleName m) (Just $ moduleUnit m) openFiles
      pure (name, Set.fromList $ openReferences name ++ mapMaybe rowFile rows)
  where
    openFiles :: [FilePath]
    openFiles = map (fromNormalizedFilePath . fst) open

    openReferences :: Name -> [NormalizedFilePath]
    openReferences name =
      [file | (file, HAR{refMap}) <- open, Map.member (Right name) refMap]

    rowFile :: Res RefRow -> Maybe NormalizedFilePath
    rowFile (_ :. info) = toNormalizedFilePath' <$> modInfoSrcFile info
