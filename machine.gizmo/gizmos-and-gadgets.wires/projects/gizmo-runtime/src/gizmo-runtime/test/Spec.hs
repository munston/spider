module Main where

import Control.Exception
import GizmoRuntime
import GizmoRuntime.BinSurface
import GizmoRuntime.CabalProject
import GizmoRuntime.Context
import GizmoRuntime.InstallFreshness
import GizmoRuntime.Model
import GizmoRuntime.Onepush
import GizmoRuntime.Parser
import GizmoRuntime.Programs
import qualified Data.Map.Strict as M
import Data.Time.Clock
import System.Directory
import System.Exit
import System.FilePath

main :: IO ()
main = do
  testParseAndPlan
  testUseGizmoParse
  testContext
  testCabalRenderKeepsConsumerPackages
  testMissingExposure
  testExposedSurfaceBoundaries
  testDuplicateAuthorityDeclarations
  testDirectiveFieldValidation
  testAuthorityNameValidation
  testScriptProgramCheck
  testOnepushAddressability
  testOnepushBareTarget
  testProgramProvisioning
  testAccessClassification
  testGadgetEndpoints
  testGeneratedUninstallerLifecycle
  testJunctionButtonRelocatable
  testMissingUninstallerIsRegenerated
  testInstallFreshnessCabalParse
  testInstallFreshnessBuildStamp
  testAgentGizmoAuthorityExposeBin
  testSplitCarriesRequiredImports
  testEmptyAuthorityOnlyGizmo
  testEstablishedLibraryGadgetHasNoSyntheticBin
  testMergeGizmoRefusesMultiGadgetSource
  testExternalGizmoSiloization
  testGizmosCreationModes
  putStrLn "gizmo-runtime contract passed"

testParseAndPlan :: IO ()
testParseAndPlan = case parseGizmoText "machine.gadgets" sample of
    Left e -> fail e
    Right g -> case junctionPlanFor g (GadgetName "gizmos-and-gadgets") of
      Left e -> fail e
      Right plan -> do
        let selfLib = normalise "self.wires/projects/self/wires"
            selfBin = normalise "self.wires/bin"
        assert "package path planned" (selfLib `elem` planLibraryPaths plan)
        assert "bin surface planned" (selfBin `elem` planBinPaths plan)
        assert "no missing packages" (null (planMissingPackages plan))
        assert "no missing programs" (null (planMissingBins plan))
        assert "cabal render contains package" (contains selfLib (renderEffectiveCabalProject plan))
        assert "bin surface render contains source" (contains selfBin (renderBinSurface plan))

testUseGizmoParse :: IO ()
testUseGizmoParse = case parseGizmoText "consumer.gadgets" sampleCrossGizmo of
  Left e -> fail e
  Right g -> do
    assert "import alias parsed" (M.lookup "wires" (gizmoImports g) == Just "..\\wires.gizmo\\wires.gadgets")
    assert "qualified provider remains in junction" (map junctionProvider (gizmoJunctions g) == [GadgetName "wires:self"])

testContext :: IO ()
testContext = case parseGizmoText "machine.gadgets" sample of
  Left e -> fail e
  Right g -> case buildGadgetContext g (GadgetName "gizmos-and-gadgets") of
    Left e -> fail e
    Right context -> do
      assert "context selects gadget root" (contextGadgetRoot context == normalise "gizmos-and-gadgets.wires")
      assert "context includes owned root" (contextOwnedRoots context == [normalise "gizmos-and-gadgets.wires"])
      assert "context includes junction library" (normalise "self.wires/projects/self/wires" `elem` contextJunctionLibraryPaths context)
      assert "context includes junction bin surface" (normalise "self.wires/bin" `elem` contextJunctionBinSurface context)
      assert "owned file allowed" (guardOwnedPath context "projects/host/file.txt" == Right "gizmos-and-gadgets.wires\\projects\\host\\file.txt")
      assert "foreign file rejected" (isLeft (guardOwnedPath context "../self.wires/projects/self/file.txt"))
      absRoot <- makeAbsolute (contextGadgetRoot context)
      let absoluteContext = context {contextGadgetRoot = absRoot, contextOwnedRoots = [absRoot]}
          ownedAbsolute = absRoot </> "projects" </> "host" </> "file.txt"
          foreignAbsolute = takeDirectory absRoot </> "self.wires" </> "projects" </> "self" </> "file.txt"
      assert "owned absolute file allowed" (guardOwnedPath absoluteContext ownedAbsolute == Right (normalise ownedAbsolute))
      assert "foreign absolute file rejected" (isLeft (guardOwnedPath absoluteContext foreignAbsolute))

testCabalRenderKeepsConsumerPackages :: IO ()
testCabalRenderKeepsConsumerPackages = case parseGizmoText "machine.gadgets" sample of
  Left e -> fail e
  Right g -> case junctionPlanFor g (GadgetName "gizmos-and-gadgets") of
    Left e -> fail e
    Right plan -> do
      let rendered = renderEffectiveCabalProjectWithBase consumerCabal plan
      assert "consumer package remains visible" (contains "gizmos-and-gadgets.wires/projects/host/gizmo-runtime/src/gizmo-runtime" rendered)
      assert "provider package is junctioned" (contains (normalise "self.wires/projects/self/wires") rendered)

testMissingExposure :: IO ()
testMissingExposure = case parseGizmoText "machine.gadgets" sampleMissing of
  Left e -> fail e
  Right g -> case junctionPlanFor g (GadgetName "gizmos-and-gadgets") of
    Left e -> fail e
    Right plan -> assert "missing package classified" (planMissingPackages plan == [PackageName "not-exposed"])

testExposedSurfaceBoundaries :: IO ()
testExposedSurfaceBoundaries = do
  case parseGizmoText "machine.gadgets" samplePackageOutsideRoot of
    Left e -> assert "package outside root rejected" ("exposed package path is outside gadget root" `containsText` e)
    Right _ -> fail "expected package outside root to be rejected"
  case parseGizmoText "machine.gadgets" sampleBinOutsideRoot of
    Left e -> assert "bin outside root rejected" ("exposed bin path is outside gadget root" `containsText` e)
    Right _ -> fail "expected bin outside root to be rejected"

testDuplicateAuthorityDeclarations :: IO ()
testDuplicateAuthorityDeclarations = do
  expectParseFailure "duplicate gizmo rejected" "duplicate gizmo declaration" sampleDuplicateGizmo
  expectParseFailure "duplicate import rejected" "duplicate use-gizmo alias" sampleDuplicateImport
  expectParseFailure "duplicate gadget rejected" "duplicate gadget declaration" sampleDuplicateGadget
  expectParseFailure "duplicate package rejected" "duplicate exposed package" sampleDuplicatePackage
  expectParseFailure "duplicate program rejected" "duplicate exposed program" sampleDuplicateProgram

testDirectiveFieldValidation :: IO ()
testDirectiveFieldValidation = do
  expectParseFailure "unknown field rejected" "unknown field: extra" sampleUnknownField
  expectParseFailure "duplicate field rejected" "duplicate field: path" sampleDuplicateField
  expectParseFailure "malformed field rejected" "malformed field, expected key=value" sampleMalformedField
  expectParseFailure "duplicate junction library rejected" "duplicate list entry: folders" sampleDuplicateJunctionLibrary
  expectParseFailure "duplicate junction program rejected" "duplicate list entry: buttons" sampleDuplicateJunctionProgram

testAuthorityNameValidation :: IO ()
testAuthorityNameValidation = do
  expectParseFailure "qualified local gadget rejected" "invalid gadget name" sampleQualifiedLocalGadget
  expectParseFailure "qualified import alias rejected" "invalid use-gizmo alias name" sampleQualifiedImportAlias
  expectParseFailure "bad provider qualification rejected" "invalid junction provider name" sampleBadProviderQualification
  expectParseFailure "qualified consumer rejected" "invalid junction consumer name" sampleQualifiedConsumer
  expectParseFailure "bad package name rejected" "invalid package name" sampleBadPackageName
  expectParseFailure "bad program name rejected" "invalid program name" sampleBadProgramName

testScriptProgramCheck :: IO ()
testScriptProgramCheck = do
  let names = expectedProgramNames "onepush"
  assert "bare program accepted" ("onepush" `elem` names)
  assert "exe program accepted" ("onepush.exe" `elem` names)
  assert "bat program accepted" ("onepush.bat" `elem` names)
  assert "cmd program accepted" ("onepush.cmd" `elem` names)
  assert "sh program accepted" ("onepush.sh" `elem` names)

-- onepush is addressable from a gadget's .wires identity alone: no junction, no
-- exposed bin surface. A non-.wires root must be rejected as not addressable.
testOnepushAddressability :: IO ()
testOnepushAddressability = do
  let wiresGadget = Gadget (GadgetName "self") "self.wires" "self.wires/cabal.project" [] []
      plainGadget = Gadget (GadgetName "plain") "plain-folder" "plain-folder/cabal.project" [] []
  located <- locateOnepush wiresGadget
  case located of
    Left e -> fail ("expected .wires gadget to be addressable: " ++ e)
    Right loc -> do
      assert "locate keeps gadget identity" (onepushGadget loc == GadgetName "self")
      assert "locate offers bat candidate" (any ((== "onepush.bat") . candidateScript) (onepushCandidates loc))
      assert "locate offers sh candidate" (any ((== "onepush.sh") . candidateScript) (onepushCandidates loc))
      assert "locate resolves nothing off-tree" (onepushResolved loc == Nothing)
  rejected <- locateOnepush plainGadget
  assert "non-.wires root is not addressable" (isLeft rejected)

-- A bare .wires target that was never promoted into a gizmo is still addressable
-- for its own onepush, with no .gadgets authority involved.
testOnepushBareTarget :: IO ()
testOnepushBareTarget = do
  let gadget = gadgetFromWiresRoot "some/place/machine.wires"
  assert "bare target name strips .wires" (gadgetName gadget == GadgetName "machine")
  located <- locateOnepush gadget
  case located of
    Left e -> fail ("bare .wires target must be addressable without authority: " ++ e)
    Right loc -> assert "bare target keeps derived identity" (onepushGadget loc == GadgetName "machine")
  rejected <- locateOnepush (gadgetFromWiresRoot "some/place/not-promoted")
  assert "bare non-.wires target is not addressable" (isLeft rejected)

-- A program is provisioned directly from the bin of the gadget that owns it,
-- selected through the authority's junctions. A consumer reaches a provider's
-- program only when a junction grants it; nothing is reachable otherwise.
testProgramProvisioning :: IO ()
testProgramProvisioning = case parseGizmoText "machine.gadgets" sample of
  Left e -> fail e
  Right g -> do
    case programCandidates g (GadgetName "gizmos-and-gadgets") (ExeName "onepush") of
      Left e -> fail e
      Right cands -> do
        assert "program provisioned from one owner bin" (length cands == 1)
        assert "owner is self" (fst (head cands) == GadgetName "self")
        assert "directly from self's bin" (snd (head cands) == normalise "self.wires/bin")
    case programCandidates g (GadgetName "gizmos-and-gadgets") (ExeName "not-granted") of
      Left e -> fail e
      Right cands -> assert "ungranted program has no owner bin" (null cands)
    case programCandidates g (GadgetName "gizmos-and-gadgets") (ExeName "operations-hs") of
      Left e -> fail e
      Right cands -> do
        assert "forks host surface is owned by gizmos-and-gadgets" (fst (head cands) == GadgetName "gizmos-and-gadgets")
        assert "forks host surface points at gadget bin" (snd (head cands) == normalise "gizmos-and-gadgets.wires/bin")

-- A gadget's own surface is owned (editable); anything from another gadget is
-- use-only. Junction grants discovery + use, never edit.
testAccessClassification :: IO ()
testAccessClassification = do
  assert "own surface is owned" (accessFor (GadgetName "self") (GadgetName "self") == Owned)
  assert "junctioned surface is use-only" (accessFor (GadgetName "gizmos-and-gadgets") (GadgetName "self") == UseOnly)
  assert "owned renders owned" (renderAccess Owned == "owned")
  assert "use-only renders use-only" (renderAccess UseOnly == "use-only")

testAgentGizmoAuthorityExposeBin :: IO ()
testAgentGizmoAuthorityExposeBin = do
  let atlasAuth =
        agentGizmoAuthority "atlas" "atlas" "atlas.wires/projects/atlas/cabal.project"
      dexterAuth =
        agentGizmoAuthority "dexter" "atlas" "dexter.wires/projects/atlas/cabal.project"
  assert "agent emitter exposes matching engine bin" ("expose-bin atlas atlas path=atlas.wires/bin" `elem` lines atlasAuth)
  assert "agent emitter uses engine name not gadget name when they differ" ("expose-bin dexter atlas path=dexter.wires/bin" `elem` lines dexterAuth)

testSplitCarriesRequiredImports :: IO ()
testSplitCarriesRequiredImports = do
  let gadgetLines =
        [ "gadget buffer root=buffer.wires cabal=buffer.wires/projects/cabal.project"
        , "junction buffer machine:self libs=folders bins=buttons"
        , "junction buffer machine:gizmos-and-gadgets bins=gizmo-runtime"
        , "junction buffer local-provider libs=local"
        ]
      sourceLines =
        [ "gizmo scanning"
        , "use-gizmo machine path=../machine.gizmo/machine.gadgets"
        , "use-gizmo unused path=../unused.gizmo/unused.gadgets"
        ]
  assert
    "split carries imports referenced by qualified junction providers"
    ( splitImportLinesFor gadgetLines sourceLines
        == ["use-gizmo machine path=../machine.gizmo/machine.gadgets"]
    )
  assert
    "split does not carry unrelated source imports"
    ( "use-gizmo unused path=../unused.gizmo/unused.gadgets"
        `notElem` splitImportLinesFor gadgetLines sourceLines
    )

testEmptyAuthorityOnlyGizmo :: IO ()
testEmptyAuthorityOnlyGizmo = do
  assert
    "empty gizmo authority permits imports"
    ( emptyAuthorityOnlyGizmo
        "scanning"
        (unlines ["gizmo scanning", "", "use-gizmo machine path=../machine.gizmo/machine.gadgets", ""])
    )
  assert
    "empty gizmo authority rejects gadgets"
    ( not
        ( emptyAuthorityOnlyGizmo
            "scanning"
            (unlines ["gizmo scanning", "gadget buffer root=buffer.wires"])
        )
    )
  assert
    "empty gizmo authority rejects mismatched header"
    ( not
        ( emptyAuthorityOnlyGizmo
            "scanning"
            (unlines ["gizmo other", "use-gizmo machine path=../machine.gizmo/machine.gadgets"])
        )
    )

testEstablishedLibraryGadgetHasNoSyntheticBin :: IO ()
testEstablishedLibraryGadgetHasNoSyntheticBin = do
  let rendered =
        renderEstablishedGadgetLines
          "machine:"
          "components"
          ("wallace.gizmo" </> "components.wires")
          ("components.wires" </> "projects" </> "cabal.project")
          ["wallace.gizmo" </> "components.wires" </> "projects" </> "buffer"]
  assert
    "established library gadget exposes its package"
    ( any ("expose-lib components buffer " `isPrefixOf`) rendered
    )
  assert
    "established library gadget does not invent an executable"
    ( not (any ("expose-bin components " `isPrefixOf`) rendered)
    )

testMergeGizmoRefusesMultiGadgetSource :: IO ()
testMergeGizmoRefusesMultiGadgetSource = do
  root <- freshFixtureRoot "gizmo-runtime-merge-refusal"
  let collection = root </> "machine.gizmos"
      targetDir = collection </> "machine.gizmo"
      targetAuth = targetDir </> "machine.gadgets"
      selfRoot = targetDir </> "self.wires"
      sourceDir = collection </> "nvidia.gizmo"
      sourceAuth = sourceDir </> "nvidia.gadgets"
      nvidiaRoot = sourceDir </> "nvidia.wires"
      supportRoot = sourceDir </> "support.wires"
      movedNvidia = targetDir </> "nvidia.wires"
      movedSupport = targetDir </> "support.wires"
      targetText =
        unlines
          [ "gizmo machine"
          , "gadget self root=" ++ selfRoot ++ " cabal=" ++ selfRoot </> "cabal.project"
          ]
      sourceText =
        unlines
          [ "gizmo nvidia"
          , "use-gizmo machine path=" ++ targetAuth
          , "gadget nvidia root=" ++ nvidiaRoot ++ " cabal=" ++ nvidiaRoot </> "cabal.project"
          , "gadget support root=" ++ supportRoot ++ " cabal=" ++ supportRoot </> "cabal.project"
          ]
  mapM_ (createDirectoryIfMissing True) [selfRoot, nvidiaRoot, supportRoot]
  writeFile (selfRoot </> "cabal.project") "packages:\n"
  writeFile (nvidiaRoot </> "cabal.project") "packages:\n"
  writeFile (supportRoot </> "cabal.project") "packages:\n"
  writeFile targetAuth targetText
  writeFile sourceAuth sourceText
  err <- expectFailure (mergeGizmo targetAuth sourceDir)
  assert "multi-gadget source is refused" ("merge-gizmo refuses multi-gadget source nvidia.gizmo" `containsText` err)
  targetAfter <- readFile targetAuth
  assert "target authority unchanged after refusal" (targetAfter == targetText)
  sourceStillExists <- doesDirectoryExist sourceDir
  nvidiaStillExists <- doesDirectoryExist nvidiaRoot
  supportStillExists <- doesDirectoryExist supportRoot
  movedNvidiaExists <- doesDirectoryExist movedNvidia
  movedSupportExists <- doesDirectoryExist movedSupport
  assert "source gizmo remains after refusal" sourceStillExists
  assert "source nvidia gadget remains after refusal" nvidiaStillExists
  assert "source support gadget remains after refusal" supportStillExists
  assert "nvidia gadget was not moved" (not movedNvidiaExists)
  assert "support gadget was not moved" (not movedSupportExists)

testExternalGizmoSiloization :: IO ()
testExternalGizmoSiloization = do
  root <- freshFixtureRoot "gizmo-runtime-silo"
  let machineRoot = root </> "machine.gizmos"
      scratchRoot = root </> "scratch.gizmos"
      machineGizmo = machineRoot </> "machine.gizmo"
      toyGizmo = scratchRoot </> "toy.gizmo"
      middleGizmo = scratchRoot </> "middle.gizmo"
      cycleAGizmo = scratchRoot </> "cycle-a.gizmo"
      cycleBGizmo = scratchRoot </> "cycle-b.gizmo"
      machineAuth = machineGizmo </> "machine.gadgets"
      toyAuth = toyGizmo </> "toy.gadgets"
      badToyAuth = toyGizmo </> "bad-toy.gadgets"
      badRootAuth = toyGizmo </> "bad-root.gadgets"
      badCabalAuth = toyGizmo </> "bad-cabal.gadgets"
      badCabalEntryAuth = toyGizmo </> "bad-cabal-entry.gadgets"
      middleAuth = middleGizmo </> "middle.gadgets"
      transitiveAuth = toyGizmo </> "transitive.gadgets"
      cycleAAuth = cycleAGizmo </> "cycle-a.gadgets"
      cycleBAuth = cycleBGizmo </> "cycle-b.gadgets"
      selfRoot = machineGizmo </> "self.wires"
      selfLib = selfRoot </> "projects" </> "self" </> "wires"
      selfCabal = selfRoot </> "projects" </> "self" </> "cabal.project"
      selfBin = selfRoot </> "bin"
      helloRoot = toyGizmo </> "hello.wires"
      helloPkg = helloRoot </> "projects" </> "hello" </> "src" </> "hello"
      helloCabal = helloRoot </> "projects" </> "hello" </> "cabal.project"
      badEntryRoot = toyGizmo </> "bad-entry.wires"
      badEntryPkg = badEntryRoot </> "projects" </> "bad-entry" </> "src" </> "bad-entry"
      badEntryCabal = badEntryRoot </> "projects" </> "bad-entry" </> "cabal.project"
      middleRoot = middleGizmo </> "middle.wires"
      middlePkg = middleRoot </> "projects" </> "middle" </> "src" </> "middle"
      middleCabal = middleRoot </> "projects" </> "middle" </> "cabal.project"
      hiddenPkg = machineGizmo </> "hidden.wires" </> "projects" </> "hidden" </> "src" </> "hidden"
      outsideRoot = scratchRoot </> "outside.wires"
      outsideCabal = toyGizmo </> "outside" </> "cabal.project"
  mapM_ (createDirectoryIfMissing True) [selfLib, selfBin, takeDirectory selfCabal, helloPkg, badEntryPkg, middlePkg, hiddenPkg, outsideRoot, takeDirectory outsideCabal, cycleAGizmo, cycleBGizmo]
  writeFile (selfLib </> "package.nut") "name: folders\n"
  writeFile (helloPkg </> "package.nut") "name: hello\n"
  writeFile (badEntryPkg </> "package.nut") "name: bad-entry\n"
  writeFile (middlePkg </> "package.nut") "name: middle\n"
  writeFile (hiddenPkg </> "package.nut") "name: hidden\n"
  writeFile (selfBin </> "buttons.exe") ""
  writeFile (selfBin </> "codfish.exe") ""
  writeFile selfCabal (unlines ["packages:", "  wires"])
  writeFile helloCabal (unlines ["packages:", "  projects/hello/src/hello"])
  writeFile badEntryCabal (unlines ["packages:", "  src/bad-entry", "  " ++ hiddenPkg])
  writeFile middleCabal (unlines ["packages:", "  projects/middle/src/middle"])
  writeFile (outsideRoot </> "cabal.project") (unlines ["packages:", "  ."])
  writeFile outsideCabal (unlines ["packages:", "  ."])
  writeFile machineAuth (foundationAuthority selfRoot selfLib selfBin)
  writeFile toyAuth (toyAuthority machineAuth helloRoot helloCabal)
  writeFile badToyAuth (badToyAuthority machineAuth helloRoot helloCabal)
  writeFile badRootAuth (badRootAuthority outsideRoot)
  writeFile badCabalAuth (badCabalAuthority helloRoot outsideCabal)
  writeFile badCabalEntryAuth (badCabalEntryAuthority badEntryRoot badEntryCabal)
  writeFile middleAuth (middleAuthority machineAuth middleRoot middlePkg middleCabal)
  writeFile transitiveAuth (transitiveToyAuthority middleAuth helloRoot helloCabal)
  writeFile cycleAAuth (cycleAuthority "cycle-a" "b" cycleBAuth)
  writeFile cycleBAuth (cycleAuthority "cycle-b" "a" cycleAAuth)
  cleanCheck <- go "check" [toyAuth]
  assert "external gizmo checker accepts declared junctions" ("gizmo check ok" `containsText` cleanCheck)
  badCheck <- expectFailure (go "check" [badToyAuth])
  assert "external gizmo checker reports unexposed package" ("asks for unexposed package: hidden" `containsText` badCheck)
  assert "external gizmo checker reports unexposed program" ("asks for unexposed program: ghost" `containsText` badCheck)
  badRootCheck <- expectFailure (go "check" [badRootAuth])
  assert "external gizmo checker rejects gadget roots outside the gizmo" ("gadget root is outside owning gizmo" `containsText` badRootCheck)
  badCabalCheck <- expectFailure (go "check" [badCabalAuth])
  assert "external gizmo checker rejects cabal outside gadget root" ("cabal.project is outside gadget root" `containsText` badCabalCheck)
  badCabalEntryCheck <- expectFailure (go "check" [badCabalEntryAuth])
  assert "external gizmo checker rejects unauthorized cabal package entries" ("unauthorized cabal package entry" `containsText` badCabalEntryCheck)
  cycleCheck <- expectFailure (go "check" [cycleAAuth])
  assert "external gizmo checker rejects import cycles" ("use-gizmo import cycle" `containsText` cycleCheck)
  transitiveInspect <- go "inspect" [transitiveAuth]
  assert "direct imported gadget is visible" ("mid:middle" `containsText` transitiveInspect)
  assert "transitive imported gadget is not re-exported" (not ("mid:machine:self" `containsText` transitiveInspect))
  rendered <- go "render-cabal" [toyAuth, "hello"]
  assert "external render keeps own package" ("projects/hello/src/hello" `containsText` rendered)
  assert "external render includes declared foundation library" ("machine.gizmos" `containsText` rendered && "self.wires" `containsText` rendered)
  assert "external render excludes undeclared adjacent package" (not ("hidden.wires" `containsText` rendered))
  surface <- go "render-bin-surface" [toyAuth, "hello"]
  assert "external bin surface includes declared foundation bin" (normalise selfBin `containsText` surface)
  buttonsPath <- go "resolve-program-path" [toyAuth, "hello", "buttons"]
  assert "declared binary resolves from scoped surface" (normalise (selfBin </> "buttons.exe") `containsText` normalise buttonsPath)
  rejected <- expectFailure (go "resolve-program-path" [toyAuth, "hello", "codfish"])
  assert "undeclared binary is rejected despite existing in foundation bin" ("no authority grants program codfish" `containsText` rejected)
  badWorkdir <- expectFailure (go "run-program-in" [toyAuth, "hello", "buttons", helloRoot </> "missing-workdir"])
  assert "run-program-in rejects missing workdir before launch" ("program workdir is not a directory" `containsText` badWorkdir)
  guarded <- go "guard-path" [toyAuth, "hello", "projects/hello/src/hello/Main.hs"]
  assert "owned path is guarded inside hello root" (normalise (helloRoot </> "projects" </> "hello" </> "src" </> "hello" </> "Main.hs") `containsText` normalise guarded)
  guardedAbsolute <- go "guard-path" [toyAuth, "hello", helloRoot </> "projects" </> "hello" </> "src" </> "hello" </> "Main.hs"]
  assert "absolute owned path is guarded inside hello root" (normalise (helloRoot </> "projects" </> "hello" </> "src" </> "hello" </> "Main.hs") `containsText` normalise guardedAbsolute)
  escaped <- expectFailure (go "guard-path" [toyAuth, "hello", ".." </> ".." </> "machine.gizmos" </> "machine.gizmo"])
  assert "foreign path is rejected" ("outside gadget owned roots" `containsText` escaped)
  escapedAbsolute <- expectFailure (go "guard-path" [toyAuth, "hello", selfLib </> "Foreign.hs"])
  assert "absolute provider path is rejected" ("outside gadget owned roots" `containsText` escapedAbsolute)

-- The gate targets a known set of gadget endpoints, each a <base>.{bat,sh} script
-- at the gadget root. onepush is one of them; installer and uninstaller are peers.
testInstallFreshnessCabalParse :: IO ()
testInstallFreshnessCabalParse = do
  let dirs = exeSourceDirsFromCabal elliotCabalSample "elliot"
  assert "executable hs-source-dirs parsed" ("exe" `elem` dirs)
  assert "library hs-source-dirs parsed" ("lib" `elem` dirs)
  let blankDirs = exeSourceDirsFromCabal blankLineCabalSample "foo"
  assert "hs-source-dirs survives interior blank line" ("src" `elem` blankDirs)
  let fallbackDirs = exeSourceDirsFromCabal noDirsCabalSample "foo"
  assert "no parsed dirs falls back to package root" (fallbackDirs == ["."])

testInstallFreshnessBuildStamp :: IO ()
testInstallFreshnessBuildStamp = do
  root <- freshFixtureRoot "gizmo-runtime-install-freshness"
  let artifact = root </> "bin" </> "elliot.exe"
      stamp =
        root
          </> ".wires-verification"
          </> "elliot"
          </> "src"
          </> "elliot"
          </> "build.stamp"
  createDirectoryIfMissing True (takeDirectory artifact)
  createDirectoryIfMissing True (takeDirectory stamp)
  writeFile artifact "old binary"
  writeFile stamp "490100855"
  now <- getCurrentTime
  setModificationTime artifact (addUTCTime (-120) now)
  setModificationTime stamp now
  stamps <- verificationBuildStamps root "elliot"
  assert "nested verification build stamp discovered" (stamps == [stamp])
  stale <- classifyExistingBin "elliot" artifact stamps
  assert
    "binary older than successful build stamp is stale"
    ( case stale of
        BinStale {} -> True
        _ -> False
    )
  setModificationTime artifact (addUTCTime 120 now)
  freshResult <- classifyExistingBin "elliot" artifact stamps
  assert
    "binary newer than successful build stamp is fresh"
    ( case freshResult of
        BinFresh {} -> True
        _ -> False
    )

elliotCabalSample :: String
elliotCabalSample = unlines
  [ "library",
    "  hs-source-dirs: lib",
    "executable elliot",
    "  hs-source-dirs: exe"
  ]

blankLineCabalSample :: String
blankLineCabalSample = unlines
  [ "executable foo",
    "  exposed-modules: Bar",
    "",
    "  hs-source-dirs: src"
  ]

noDirsCabalSample :: String
noDirsCabalSample = unlines
  [ "executable foo",
    "  main-is: Main.hs"
  ]

testGizmosCreationModes :: IO ()
testGizmosCreationModes = do
  fixture <- freshFixtureRoot "gizmo-runtime-creation-modes"
  let sourceRoot = fixture </> "source.gizmos"
      authority = sourceRoot </> "machine.gizmo" </> "machine.gadgets"
      micronSource = sourceRoot </> "llambda-site.gizmo" </> "llambda-micron.wires" </> "bin" </> "llambda-micron.exe"
      machineTarget = fixture </> "machine-target.gizmos"
      micronTarget = fixture </> "micron-target.gizmos"
  createDirectoryIfMissing True (takeDirectory authority)
  createDirectoryIfMissing True (takeDirectory micronSource)
  writeFile authority sample
  writeFile (sourceRoot </> "machine.gizmo" </> "machine-only.txt") "machine source"
  writeFile (sourceRoot </> "installer.bat") "machine installer"
  writeFile micronSource "micron binary"
  _ <- createGizmosRoot authority machineTarget "machine"
  _ <- createGizmosRoot authority micronTarget "micron"
  machineCopied <- doesFileExist (machineTarget </> "machine.gizmo" </> "machine-only.txt")
  installerCopied <- doesFileExist (machineTarget </> "installer.bat")
  micronCopied <- doesFileExist (micronTarget </> "bin" </> "llambda-micron.exe")
  micronHasMachine <- doesDirectoryExist (micronTarget </> "machine.gizmo")
  micronHasInstaller <- doesFileExist (micronTarget </> "installer.bat")
  assert "machine mode copies machine source" machineCopied
  assert "machine mode copies lifecycle endpoints" installerCopied
  assert "micron mode copies micron into root bin" micronCopied
  assert "micron mode omits machine source" (not micronHasMachine)
  assert "micron mode omits machine installer" (not micronHasInstaller)

testGadgetEndpoints :: IO ()
testGadgetEndpoints = do
  assert "onepush is an endpoint" ("onepush" `elem` gadgetEndpoints)
  assert "installer is an endpoint" ("installer" `elem` gadgetEndpoints)
  assert "uninstaller is an endpoint" ("uninstaller" `elem` gadgetEndpoints)
  assert "installer candidates include the bat" ("installer.bat" `elem` endpointCandidateNames "installer")
  assert "uninstaller candidates include the sh" ("uninstaller.sh" `elem` endpointCandidateNames "uninstaller")

testGeneratedUninstallerLifecycle :: IO ()
testGeneratedUninstallerLifecycle = do
  fixture <- freshFixtureRoot "gizmo-runtime-generated-uninstaller"
  let gizmoRoot = fixture </> "machine.gizmo"
      authority = gizmoRoot </> "machine.gadgets"
      providerRoot = gizmoRoot </> "runtime.wires"
      targetRoot = gizmoRoot </> "target.wires"
      runtime = providerRoot </> "bin" </> "gizmo-runtime.exe"
      authorityText = unlines
        [ "gizmo machine"
        , "gadget runtime root=runtime.wires cabal=runtime.wires/projects/cabal.project"
        , "gadget target root=target.wires cabal=target.wires/projects/cabal.project"
        , "expose-bin runtime gizmo-runtime path=runtime.wires/bin"
        , "junction target runtime bins=gizmo-runtime"
        ]
  createDirectoryIfMissing True (takeDirectory runtime)
  createDirectoryIfMissing True targetRoot
  writeFile authority authorityText
  writeFile runtime "fixture executable"
  writeGadgetLifecycleEndpoints authority "target" targetRoot
  bat <- readFile (targetRoot </> "uninstaller.bat")
  sh <- readFile (targetRoot </> "uninstaller.sh")
  onepushBat <- readFile (targetRoot </> "onepush.bat")
  onepushSh <- readFile (targetRoot </> "onepush.sh")
  batExists <- doesFileExist (targetRoot </> "uninstaller.bat")
  shExists <- doesFileExist (targetRoot </> "uninstaller.sh")
  assert "lifecycle generation writes Windows uninstaller" batExists
  assert "lifecycle generation writes POSIX uninstaller" shExists
  assert "Windows uninstaller delegates to scoped clean" (contains " clean " bat && contains " target" bat)
  assert "POSIX uninstaller delegates to scoped clean" (contains " clean " sh && contains "target" sh)
  assert "Windows uninstaller persists no fixture root" (not (contains fixture bat))
  assert "POSIX uninstaller persists no fixture root" (not (contains (toPosixPath fixture) sh))
  assert "Windows onepush repairs missing lifecycle aggregates" (contains "refresh-gadget-lifecycle" onepushBat)
  assert "POSIX onepush repairs missing lifecycle aggregates" (contains "refresh-gadget-lifecycle" onepushSh)
  assert "Windows onepush refresh is unconditional" (not (contains "goto regenerate_lifecycle" onepushBat))
  assert "POSIX onepush refresh is unconditional" (not (contains "if [ ! -f \"$ROOT/.build/build.buttons\" ]" onepushSh))
  assert "Windows onepush persists no fixture root" (not (contains fixture onepushBat))
  assert "POSIX onepush persists no fixture root" (not (contains (toPosixPath fixture) onepushSh))

testJunctionButtonRelocatable :: IO ()
testJunctionButtonRelocatable = do
  let collection = normalise "C:/fixture/collection.gizmos"
      runtime = collection </> "machine.gizmo/gizmos-and-gadgets.wires/bin/gizmo-runtime.exe"
      authority = collection </> "machine.gizmo/machine.gadgets"
      wiresRoot = collection </> "machine.gizmo/gizmos-and-gadgets.wires"
      rendered = junctionButtonTuple collection runtime authority "gizmos-and-gadgets" wiresRoot "garrage" "--build {{wires-root}} operations-hs/src/operations-hs"
  assert "junctioned button contains collection anchor" (contains "{{collection-root}}" rendered)
  assert "junctioned button persists no collection path" (not (contains collection rendered))

testMissingUninstallerIsRegenerated :: IO ()
testMissingUninstallerIsRegenerated = do
  fixture <- freshFixtureRoot "gizmo-runtime-regenerate-uninstaller"
  let gizmoRoot = fixture </> "machine.gizmo"
      authority = gizmoRoot </> "machine.gadgets"
      providerRoot = gizmoRoot </> "runtime.wires"
      targetRoot = gizmoRoot </> "target.wires"
      runtime = providerRoot </> "bin" </> "gizmo-runtime.exe"
      bat = targetRoot </> "uninstaller.bat"
      sh = targetRoot </> "uninstaller.sh"
      authorityText = unlines
        [ "gizmo machine"
        , "gadget runtime root=runtime.wires cabal=runtime.wires/projects/cabal.project"
        , "gadget target root=target.wires cabal=target.wires/projects/cabal.project"
        , "expose-bin runtime gizmo-runtime path=runtime.wires/bin"
        , "junction target runtime bins=gizmo-runtime"
        ]
  createDirectoryIfMissing True (takeDirectory runtime)
  createDirectoryIfMissing True targetRoot
  writeFile authority authorityText
  writeFile runtime "fixture executable"
  result <- dispatch ["locate-endpoint", authority, "target", "uninstaller"]
  batExists <- doesFileExist bat
  shExists <- doesFileExist sh
  assert "missing uninstaller preflight regenerates Windows endpoint" batExists
  assert "missing uninstaller preflight regenerates POSIX endpoint" shExists
  assert "regenerated uninstaller is returned as resolved" (contains "resolved-onepush:" result && not (contains "<none>" result))

sample :: String
sample = unlines
  [ "gizmo machine",
    "gadget self root=self.wires cabal=self.wires/cabal.project",
    "gadget gizmos-and-gadgets root=gizmos-and-gadgets.wires cabal=gizmos-and-gadgets.wires/cabal.project",
    "expose-lib self wires-core path=self.wires/projects/self/wires",
    "expose-bin self onepush path=self.wires/bin",
    "expose-bin gizmos-and-gadgets operations-hs path=gizmos-and-gadgets.wires/bin",
    "junction gizmos-and-gadgets self libs=wires-core bins=onepush"
  ]

sampleMissing :: String
sampleMissing = unlines
  [ "gizmo machine",
    "gadget self root=self.wires cabal=self.wires/cabal.project",
    "gadget gizmos-and-gadgets root=gizmos-and-gadgets.wires cabal=gizmos-and-gadgets.wires/cabal.project",
    "junction gizmos-and-gadgets self libs=not-exposed"
  ]

samplePackageOutsideRoot :: String
samplePackageOutsideRoot = unlines
  [ "gizmo machine",
    "gadget self root=self.wires cabal=self.wires/cabal.project",
    "expose-lib self outside path=other.wires/projects/outside"
  ]

sampleBinOutsideRoot :: String
sampleBinOutsideRoot = unlines
  [ "gizmo machine",
    "gadget self root=self.wires cabal=self.wires/cabal.project",
    "expose-bin self outside path=other.wires/bin"
  ]

sampleDuplicateGizmo :: String
sampleDuplicateGizmo = unlines
  [ "gizmo machine",
    "gizmo machine"
  ]

sampleDuplicateImport :: String
sampleDuplicateImport = unlines
  [ "gizmo machine",
    "use-gizmo base path=../base.gizmo/base.gadgets",
    "use-gizmo base path=../other.gizmo/other.gadgets"
  ]

sampleDuplicateGadget :: String
sampleDuplicateGadget = unlines
  [ "gizmo machine",
    "gadget self root=self.wires cabal=self.wires/cabal.project",
    "gadget self root=other.wires cabal=other.wires/cabal.project"
  ]

sampleDuplicatePackage :: String
sampleDuplicatePackage = unlines
  [ "gizmo machine",
    "gadget self root=self.wires cabal=self.wires/cabal.project",
    "expose-lib self folders path=self.wires/projects/self/folders",
    "expose-lib self folders path=self.wires/projects/self/folders-again"
  ]

sampleDuplicateProgram :: String
sampleDuplicateProgram = unlines
  [ "gizmo machine",
    "gadget self root=self.wires cabal=self.wires/cabal.project",
    "expose-bin self buttons path=self.wires/bin",
    "expose-bin self buttons path=self.wires/other-bin"
  ]

sampleUnknownField :: String
sampleUnknownField = unlines
  [ "gizmo machine",
    "gadget self root=self.wires cabal=self.wires/cabal.project extra=nope"
  ]

sampleDuplicateField :: String
sampleDuplicateField = unlines
  [ "gizmo machine",
    "gadget self root=self.wires cabal=self.wires/cabal.project",
    "expose-bin self buttons path=self.wires/bin path=self.wires/other-bin"
  ]

sampleMalformedField :: String
sampleMalformedField = unlines
  [ "gizmo machine",
    "use-gizmo machine path"
  ]

sampleDuplicateJunctionLibrary :: String
sampleDuplicateJunctionLibrary = unlines
  [ "gizmo machine",
    "gadget self root=self.wires cabal=self.wires/cabal.project",
    "gadget consumer root=consumer.wires cabal=consumer.wires/cabal.project",
    "expose-lib self folders path=self.wires/projects/self/folders",
    "junction consumer self libs=folders,folders"
  ]

sampleDuplicateJunctionProgram :: String
sampleDuplicateJunctionProgram = unlines
  [ "gizmo machine",
    "gadget self root=self.wires cabal=self.wires/cabal.project",
    "gadget consumer root=consumer.wires cabal=consumer.wires/cabal.project",
    "expose-bin self buttons path=self.wires/bin",
    "junction consumer self bins=buttons,buttons"
  ]

sampleQualifiedLocalGadget :: String
sampleQualifiedLocalGadget = unlines
  [ "gizmo machine",
    "gadget machine:self root=self.wires cabal=self.wires/cabal.project"
  ]

sampleQualifiedImportAlias :: String
sampleQualifiedImportAlias = unlines
  [ "gizmo machine",
    "use-gizmo machine:base path=../machine.gizmo/machine.gadgets"
  ]

sampleBadProviderQualification :: String
sampleBadProviderQualification = unlines
  [ "gizmo machine",
    "gadget consumer root=consumer.wires cabal=consumer.wires/cabal.project",
    "junction consumer machine:self:extra libs=folders"
  ]

sampleQualifiedConsumer :: String
sampleQualifiedConsumer = unlines
  [ "gizmo machine",
    "junction machine:consumer self libs=folders"
  ]

sampleBadPackageName :: String
sampleBadPackageName = unlines
  [ "gizmo machine",
    "gadget self root=self.wires cabal=self.wires/cabal.project",
    "expose-lib self bad/name path=self.wires/projects/self/bad"
  ]

sampleBadProgramName :: String
sampleBadProgramName = unlines
  [ "gizmo machine",
    "gadget self root=self.wires cabal=self.wires/cabal.project",
    "expose-bin self bad/name path=self.wires/bin"
  ]

sampleCrossGizmo :: String
sampleCrossGizmo = unlines
  [ "gizmo hello",
    "use-gizmo wires path=../wires.gizmo/wires.gadgets",
    "gadget hello root=hello.wires cabal=hello.wires/cabal.project",
    "junction hello wires:self libs=folders bins=buttons"
  ]

consumerCabal :: String
consumerCabal = unlines
  [ "packages:",
    "  gizmos-and-gadgets.wires/projects/host/gizmo-runtime/src/gizmo-runtime"
  ]

assert :: String -> Bool -> IO ()
assert name ok = if ok then pure () else putStrLn ("FAIL: " ++ name) >> exitFailure

contains :: String -> String -> Bool
contains needle haystack = any (== needle) (words haystack)

containsText :: String -> String -> Bool
containsText needle haystack = any (needle `prefixOf`) (tailsText haystack)
  where
    tailsText [] = [""]
    tailsText whole@(_ : rest) = whole : tailsText rest

prefixOf :: String -> String -> Bool
prefixOf [] _ = True
prefixOf _ [] = False
prefixOf (x : xs) (y : ys) = x == y && prefixOf xs ys

freshFixtureRoot :: FilePath -> IO FilePath
freshFixtureRoot name = do
  tmp <- getTemporaryDirectory
  let root = tmp </> name
  ignoreFailure (removePathForcibly root)
  createDirectoryIfMissing True root
  pure root

ignoreFailure :: IO () -> IO ()
ignoreFailure action = do
  result <- try action :: IO (Either SomeException ())
  case result of
    Left _ -> pure ()
    Right () -> pure ()

expectFailure :: IO String -> IO String
expectFailure action = do
  result <- try action :: IO (Either SomeException String)
  case result of
    Left err -> pure (show err)
    Right value -> fail ("expected command to fail, but it returned: " ++ value)

expectParseFailure :: String -> String -> String -> IO ()
expectParseFailure label needle sampleText =
  case parseGizmoText "machine.gadgets" sampleText of
    Left e -> assert label (needle `containsText` e)
    Right _ -> fail ("expected parse failure: " ++ label)

foundationAuthority :: FilePath -> FilePath -> FilePath -> String
foundationAuthority selfRoot selfLib selfBin =
  let selfCabal = selfRoot </> "projects" </> "self" </> "cabal.project"
   in unlines
    [ "gizmo machine",
      "gadget self root=" ++ selfRoot ++ " cabal=" ++ selfCabal,
      "expose-lib self folders path=" ++ selfLib,
      "expose-bin self buttons path=" ++ selfBin,
      "expose-bin self codfish path=" ++ selfBin
    ]

toyAuthority :: FilePath -> FilePath -> FilePath -> String
toyAuthority machineAuth helloRoot helloCabal =
  unlines
    [ "gizmo toy",
      "use-gizmo machine path=" ++ machineAuth,
      "gadget hello root=" ++ helloRoot ++ " cabal=" ++ helloCabal,
      "junction hello machine:self libs=folders bins=buttons"
    ]

badToyAuthority :: FilePath -> FilePath -> FilePath -> String
badToyAuthority machineAuth helloRoot helloCabal =
  unlines
    [ "gizmo toy",
      "use-gizmo machine path=" ++ machineAuth,
      "gadget hello root=" ++ helloRoot ++ " cabal=" ++ helloCabal,
      "junction hello machine:self libs=folders,hidden bins=buttons,ghost"
    ]

badRootAuthority :: FilePath -> String
badRootAuthority outsideRoot =
  let outsideCabal = outsideRoot </> "cabal.project"
   in unlines
        [ "gizmo toy",
          "gadget escaped root=" ++ outsideRoot ++ " cabal=" ++ outsideCabal
        ]

badCabalAuthority :: FilePath -> FilePath -> String
badCabalAuthority helloRoot outsideCabal =
  unlines
    [ "gizmo toy",
      "gadget hello root=" ++ helloRoot ++ " cabal=" ++ outsideCabal
    ]

badCabalEntryAuthority :: FilePath -> FilePath -> String
badCabalEntryAuthority badEntryRoot badEntryCabal =
  unlines
    [ "gizmo toy",
      "gadget bad-entry root=" ++ badEntryRoot ++ " cabal=" ++ badEntryCabal
    ]

middleAuthority :: FilePath -> FilePath -> FilePath -> FilePath -> String
middleAuthority machineAuth middleRoot middlePkg middleCabal =
  unlines
    [ "gizmo middle",
      "use-gizmo machine path=" ++ machineAuth,
      "gadget middle root=" ++ middleRoot ++ " cabal=" ++ middleCabal,
      "expose-lib middle middle path=" ++ middlePkg,
      "junction middle machine:self libs=folders bins=buttons"
    ]

transitiveToyAuthority :: FilePath -> FilePath -> FilePath -> String
transitiveToyAuthority middleAuth helloRoot helloCabal =
  unlines
    [ "gizmo toy",
      "use-gizmo mid path=" ++ middleAuth,
      "gadget hello root=" ++ helloRoot ++ " cabal=" ++ helloCabal,
      "junction hello mid:middle libs=middle"
    ]

cycleAuthority :: String -> String -> FilePath -> String
cycleAuthority name alias target =
  unlines
    [ "gizmo " ++ name,
      "use-gizmo " ++ alias ++ " path=" ++ target
    ]

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft (Right _) = False
