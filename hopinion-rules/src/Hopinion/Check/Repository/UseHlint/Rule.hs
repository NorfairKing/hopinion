{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TemplateHaskell #-}

module Hopinion.Check.Repository.UseHlint.Rule (rule) where

import Hopinion.Facts.Place (wholeFileSpan)
import Hopinion.Repository (Repository, readRepositoryFile)
import Hopinion.Rule
import Hopinion.Rule.Id
import Hopinion.Rule.Prose (proseBeside)
import Path (File, Path, Rel, relfile)

rule :: Rule
rule =
  Rule
    { ruleId = RuleId "HsUseHlint",
      ruleText = "The repository has a .hlint.yaml at its root.",
      ruleWhy = $(proseBeside "why.txt"),
      ruleFix = $(proseBeside "fix.txt"),
      ruleImpl = RuleImplRepository (RepositoryCheck check)
    }

-- | Whether the file is there, and nothing about what it says.
--
-- Which functions a repository bans is its own decision, and hlint is what
-- holds the code to it, so a check of the contents here would be a second copy
-- of a list that already has one.
check :: Repository -> IO [RepositoryFinding]
check repo = do
  contents <- readRepositoryFile repo hlintYaml
  pure $ case contents of
    Just _ -> []
    Nothing ->
      [ RepositoryFinding
          { repositoryFindingRule = ruleId rule,
            repositoryFindingSpan = wholeFileSpan hlintYaml,
            repositoryFindingMessage = "There is no .hlint.yaml at the repository root."
          }
      ]

-- | Where hlint looks for its configuration when it is not told where.
hlintYaml :: Path Rel File
hlintYaml = [relfile|.hlint.yaml|]
