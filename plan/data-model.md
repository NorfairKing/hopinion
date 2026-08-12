# Data model

The types. Everything else in hopinion is a function between these, so they are
the real interface. Written to the standards the tool enforces: prefix naming,
strict fields, closed sums, newtypes over domain scalars, no `Bool` for domain
flags.

## Locations

```haskell
newtype RelPath = RelPath Text          -- always repo-relative, never absolute
newtype ModuleKey = ModuleKey Text      -- "NixCI.Common.Slug"

data Position = Position
  { positionLine :: !Int
  , positionCol :: !Int
  }

data Span = Span
  { spanFile :: !RelPath
  , spanStart :: !Position
  , spanEnd :: !Position
  }
```

Own types rather than `ghc-lib-parser`'s `SrcSpan`, because these are serialised
and must not carry a GHC-version-dependent shape across the fact boundary.

The file is on the span rather than on each end, which an earlier draft had the
other way round. Both ends of a span are always in the same file, so carrying it
twice made a disagreement between them representable without making it mean
anything, and it was most of what the fact files weighed: nix-ci-leader's facts
came to 2.8 MB against 1.8 MB of source, and moving the path up shrank them by
21 percent without dropping a single fact.

## Rules

```haskell
data RuleId
  = HsNewtypeNotSynonym
  | HsRecordFieldPrefix
  | CommentBareTodo
  | CommentDanglingHaddockRef
  -- ... one constructor per rule in rule-triage.md, all of them
  deriving (Eq, Ord, Show, Enum, Bounded)

data Level = LevelModule | LevelPackage | LevelProject
data Class = ClassError | ClassWarn | ClassRatchet

data Rule = Rule
  { ruleId :: !RuleId
  , ruleLevel :: !Level
  , ruleClass :: !Class
  , ruleGuide :: !GuideRef
  , ruleImpl :: !RuleImpl
  }

data RuleImpl
  = ImplModule (ModuleFacts -> CheckResult)
  | ImplPackage (PackageFacts -> CheckResult)
  | ImplProject (ProjectIndex -> CheckResult)
  | ImplUnimplemented !Milestone
```

`RuleId` carries every rule, including the unimplemented ones, from M0. That is
what makes the registry completeness check meaningful, and it forces an honest
answer to a problem the earlier documents skated over: with every rule on by
default, an unimplemented rule is a silent lie. `ImplUnimplemented` makes the gap
a value, `list-rules` shows it, and every run prints how many rules of the total
are implemented. Nothing pretends a rule passed when it never ran.

Each rule's metadata lives in the rule's own module rather than in central tables,
per modularity.md, and the registry is a single `LambdaCase`:

```haskell
ruleFor :: RuleId -> Rule
ruleFor = \case
  CommentBareTodo -> BareTodo.rule
  HsNewtypeNotSynonym -> NewtypeNotSynonym.rule
  -- one line per rule, exhaustiveness enforced by -Wincomplete-patterns
```

That shape is load-bearing twice over. It keeps registration to one compiler-demanded
line per rule, and it keeps `ruleLevel` **total**, which is what makes the split in
levels.md sound: each layer judges exactly the annotations naming its own rules. A
`Map RuleId Rule` assembled from a list would have made the lookup partial and
turned that guarantee into a runtime assertion.

## Findings and abstentions

```haskell
data Finding = Finding
  { findingRule :: !RuleId
  , findingScope :: !ScopeKey     -- coarse, portable across the fact boundary
  , findingSpan :: !Span          -- precise, for the report and for matching
  , findingMessage :: !Text
  }

data Abstention = Abstention
  { abstentionRule :: !RuleId
  , abstentionSpan :: !Span
  , abstentionReason :: !AbstentionReason
  }

data AbstentionReason
  = AbstainedAmbiguousName !Text
  | AbstainedMissingTypeInfo
  | AbstainedUnparsedModule

data CheckResult = CheckResult
  { checkResultFindings :: ![Finding]
  , checkResultAbstentions :: ![Abstention]
  }
```

Abstentions are a first-class output, not a log line. `--stats` reports them per
rule, which is the measurement that decides whether a rule needs the types tier.

Every finding carries both a coarse portable scope key and a precise span, and the
two serve different purposes. See comment-attachment.md for why both are needed.

## Scope keys

```haskell
data ModuleRef = ModuleRef !ComponentName !ModuleKey

data ScopeKey
  = ScopeOfFile !ModuleRef
  | ScopeOfDecl !ModuleRef !DeclName
```

A module is named by its component as well as by itself, because a module name
is not an identity. Every component with a `main-is` has one called `Main`, so a
package with an executable and a test suite has two and a package with four test
suites has four. Eighteen packages in the corpus have more than one. Naming only
the module lets a suppression written against `main` in one test suite answer
for a finding about `main` in another, and lets one component's facts overwrite
another's, which is what the two-test-suite case under
`test_resources/Rule/TestGenValidSpecPerGenValid` exists to catch.

Deliberately only two constructors, and deliberately no statement-level variant.
Statement-level annotation matching happens at the module level where real spans
are available, and every project-level rule attaches to a declaration or a file.
A portable statement address would have to be an index path into a syntax tree,
which is exactly the kind of positional identifier that breaks under editing.

## Module facts

```haskell
data ModuleFacts = ModuleFacts
  { moduleFactsFormat :: !FormatVersion
  , moduleFactsTool :: !ToolVersion
  , moduleFactsModule :: !ModuleKey
  , moduleFactsPath :: !RelPath
  , moduleFactsComponent :: !ComponentKind
  , moduleFactsExtensions :: !(Set Text)
  , moduleFactsExports :: !ExportSpec
  , moduleFactsImports :: ![ImportFact]
  , moduleFactsDecls :: ![DeclFact]        -- source order, load-bearing
  , moduleFactsInstances :: ![InstanceFact]
  , moduleFactsComments :: ![CommentFact]
  , moduleFactsAnnotations :: ![AnnotationFact]
  , moduleFactsTypeApps :: ![TypeAppFact]
  , moduleFactsOutcome :: !ParseOutcome
  }

data ComponentKind = ComponentLib | ComponentApp | ComponentTest | ComponentBench
data ParseOutcome = ParsedOk | ParseFailed !Loc !Text
```

`moduleFactsDecls` is in source order and that order is data, not incidental:
four rules read nothing else.

`ParseOutcome` is in the facts rather than thrown away, because the project layer
must treat an unparsed module as an error rather than as a module with no
declarations. That is the same principle as absent input being an error.

```haskell
data DeclFact = DeclFact
  { declFactName :: !DeclName
  , declFactKind :: !DeclKind
  , declFactSpan :: !Span
  , declFactSignature :: !(Maybe SigFact)
  , declFactReferences :: !(Set Text)   -- every identifier occurring inside
  , declFactFields :: ![FieldFact]
  }

data DeclKind
  = DeclValue | DeclSignature | DeclData | DeclNewtype
  | DeclTypeSynonym | DeclClass | DeclInstance | DeclPattern | DeclForeign

data FieldFact = FieldFact
  { fieldFactName :: !Text
  , fieldFactStrict :: !Strictness
  , fieldFactType :: !Text
  , fieldFactSpan :: !Span
  }

data Strictness = Strict | Lazy
```

`declFactReferences` is the single most reused fact in the design. It answers
`CommentDanglingName` without any name resolution, it feeds the module-local
call graph for the ordering rules, and it is what makes the open-import problem
from corpus.md irrelevant to the comment tier.

`Strictness` rather than `Bool`, per the tool's own rules.

## Instances

The obligation engine lives or dies on this type, because 177 instances in the
corpus arrive through `DerivingVia`.

```haskell
data InstanceFact = InstanceFact
  { instanceFactClass :: !Text
  , instanceFactType :: !TypeHead
  , instanceFactOrigin :: !InstanceOrigin
  , instanceFactSpan :: !Span
  }

data InstanceOrigin
  = OriginInstanceDecl
  | OriginStandaloneDeriving
  | OriginDerivingStock
  | OriginDerivingNewtype
  | OriginDerivingAnyclass
  | OriginDerivingVia !TypeHead

newtype TypeHead = TypeHead Text   -- the head type constructor, applied args dropped
```

Enumerating the origins as a closed sum is the point: adding a seventh form forces
every site to be reconsidered, which is exactly the discipline the standards
prescribe and exactly the failure mode obligations.md warns about.

## Comments and annotations

```haskell
data CommentFact = CommentFact
  { commentFactSpan :: !Span
  , commentFactStyle :: !CommentStyle
  , commentFactText :: !Text
  , commentFactAttachment :: !Attachment
  , commentFactIdentRefs :: ![Text]   -- Haddock 'name' and `name` references
  }

data CommentStyle
  = StyleLine | StyleBlock
  | StyleHaddockNext | StyleHaddockPrev | StyleHaddockNamed
  | StylePragma

data Attachment
  = AttachedToDecl !DeclName
  | AttachedToStatement !Span
  | AttachedToFile
  | AttachedToExportList
  | Unattached
```

`AttachedToExportList` exists for one reason: `-- * Section` headers are correct
inside an export list and wrong in code, and corpus.md showed the regex cannot
tell the difference (172 of 261 hits were legitimate export-list headers). The
parser can, so the distinction becomes a constructor.

`commentFactIdentRefs` is precomputed because it is the highest-confidence signal
in the whole comment tier: 2,500 machine-readable identifier claims across the
corpus.

```haskell
data AnnotationFact = AnnotationFact
  { annotationFactRule :: !RuleId
  , annotationFactScope :: !ScopeKey
  , annotationFactPrecision :: !AnnotationPrecision
  , annotationFactReason :: !Reason
  , annotationFactSpan :: !Span
  }

data AnnotationPrecision = PrecisionFile | PrecisionDecl | PrecisionStatement !Span

data Reason
  = ReasonAdoption                 -- written when a repository adopted the tool
  | ReasonGiven !NonEmptyText      -- written by a person
```

`Reason` as a two-constructor type rather than a `Text` with a magic string is
what lets the adoption-debt meta-check be a pattern match instead of a comparison
against `"pre-existing at adoption"`.

`NonEmptyText` with a smart constructor is how the mandatory-reason rule becomes
unrepresentable to violate rather than checked at runtime.

## Package and project

```haskell
data PackageFacts = PackageFacts
  { packageFactsName :: !PackageName
  , packageFactsRole :: !PackageRole
  , packageFactsDir :: !RelPath
  , packageFactsCabal :: !CabalFacts
  , packageFactsModules :: ![ModuleFacts]
  }

data PackageRole = RoleMain | RoleGen

data ProjectIndex = ProjectIndex
  { projectIndexPackages :: !(Map PackageName PackageFacts)
  , projectIndexInstances :: ![OwnedInstance]
  , projectIndexTypeApps :: !(Map Text [OwnedSpan])
  , projectIndexExpected :: !(NonEmpty PackageName)
  }
```

`projectIndexExpected` is the package list the project layer was told to expect,
carried in the index so that the completeness assertion cannot be skipped by
forgetting to call it. Absent input is an error, never an empty set.

Pairing `foo` with `foo-gen` is what the obligation engine resolves against, and
the built tool asks it of the store one package at a time rather than holding a
table of every pair. A package with no gen package is a distinct case the answer
type must represent rather than silently drop, since 13 of nix-ci's 23 packages
have no gen package.

## Serialisation

Facts cross a process boundary, so per the standards they get `HasCodec`
instances via autodocodec, a `jsonSpec`, roundtrip property tests, and golden
tests. `FormatVersion` and `ToolVersion` are checked on read, and a mismatch is a
hard error.

Both producer and consumer are always the same binary within one Nix evaluation,
so there is no compatibility window to maintain. The version fields exist to turn
a mismatch into a loud failure, not to support reading old facts.
