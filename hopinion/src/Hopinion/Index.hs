{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Folding package facts into the tables the project layer reads.
--
-- Absent input is an error, never an empty set: every failure mode here would
-- otherwise turn into a silently satisfied obligation.
module Hopinion.Index
  ( ProjectIndex (..),
    buildProjectIndex,
  )
where

import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T
import Hopinion.Facts

data ProjectIndex = ProjectIndex
  { projectIndexPackages :: !(Map PackageName PackageFacts),
    projectIndexPairs :: ![PackagePair],
    -- | Carried in the index so the completeness assertion cannot be skipped by
    -- forgetting to call it.
    projectIndexExpected :: !(NonEmpty PackageName)
  }

buildProjectIndex :: NonEmpty PackageName -> [PackageFacts] -> Either Text ProjectIndex
buildProjectIndex expected factsList = do
  let byName = M.fromList [(packageFactsName p, p) | p <- factsList]
  mapM_ (checkPresent byName) (NE.toList expected)
  mapM_ checkPackage factsList
  let mains = [packageFactsName p | p <- factsList, packageFactsRole p == RoleMain]
  let pairs =
        [ PackagePair
            { packagePairMain = m,
              packagePairGen =
                let g = PackageName (T.pack (T.unpack (packageNameText m) ++ "-gen"))
                 in if M.member g byName then GenPackage g else NoGenPackage
            }
        | m <- mains
        ]
  pure
    ProjectIndex
      { projectIndexPackages = byName,
        projectIndexPairs = pairs,
        projectIndexExpected = expected
      }
  where
    checkPresent :: Map PackageName PackageFacts -> PackageName -> Either Text ()
    checkPresent byName name =
      if M.member name byName
        then Right ()
        else Left (T.pack (unwords ["No facts for expected package", T.unpack (packageNameText name)]))

    checkPackage :: PackageFacts -> Either Text ()
    checkPackage p = do
      let name = T.unpack (packageNameText (packageFactsName p))
      if packageFactsFormat p /= currentFormatVersion
        then Left (T.pack (unwords ["Fact format version mismatch for package", name]))
        else Right ()
      if packageFactsTool p /= currentToolVersion
        then Left (T.pack (unwords ["Tool version mismatch for package", name]))
        else Right ()
      let covered = map moduleFactsModule (packageFactsModules p)
      case filter (`notElem` covered) (packageFactsExpectedModules p) of
        [] -> Right ()
        (m : _) ->
          Left
            ( T.pack
                ( unwords
                    [ "Package",
                      name,
                      "declares module",
                      T.unpack (moduleKeyText m),
                      "but its facts do not cover it"
                    ]
                )
            )
      case [m | m <- packageFactsModules p, isParseFailure (moduleFactsOutcome m)] of
        [] -> Right ()
        (m : _) -> Left (T.pack (unwords ["Module", T.unpack (moduleKeyText (moduleFactsModule m)), "failed to parse"]))

    isParseFailure :: ParseOutcome -> Bool
    isParseFailure = \case
      ParsedOk -> False
      NotHaskellSource -> False
      ParseFailed _ _ -> True
