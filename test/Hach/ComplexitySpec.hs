{-# LANGUAGE OverloadedStrings #-}

module Hach.ComplexitySpec (spec) where

import Control.Exception (bracket)
import Data.List (isInfixOf)
import System.Directory (getTemporaryDirectory, removeDirectoryRecursive)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Posix.Temp (mkdtemp)
import System.Process (readProcessWithExitCode)
import Test.Hspec

runChecker :: [String] -> IO (ExitCode, String, String)
runChecker extraArgs =
  readProcessWithExitCode
    "runghc"
    (["-package=ghc", "scripts/check-complexity.hs"] ++ extraArgs)
    ""

withTempFixture :: String -> (FilePath -> IO a) -> IO a
withTempFixture source action = do
  tmp <- getTemporaryDirectory
  bracket (mkdtemp (tmp </> "hach-complexity-")) removeDirectoryRecursive $ \dir -> do
    let fp = dir </> "Fixture.hs"
    writeFile fp source
    action fp

spec :: Spec
spec = describe "Production complexity ceilings" $ do
  it "keeps every production function in src/ and app/ at CC <= 10 and NPath <= 200" $ do
    (exitCode, stdoutText, stderrText) <-
      runChecker ["--max-cc", "10", "--max-npath", "200", "src", "app"]
    case exitCode of
      ExitSuccess -> pure ()
      ExitFailure code ->
        expectationFailure $
          "Complexity check exited with " <> show code <> ":\n" <> stdoutText <> stderrText

  describe "checker soundness unit tests" $ do
    it "counts comma-separated boolean guards accurately (10 guards => CC 11, NPath 11)" $ do
      let src =
            unlines
              [ "module Fixture where"
              , "tenGuards :: Int -> Int"
              , "tenGuards x"
              , "  | x > 1, x > 2, x > 3, x > 4, x > 5, x > 6, x > 7, x > 8, x > 9, x > 10 = 1"
              , "  | otherwise = 0"
              ]
      withTempFixture src $ \fp -> do
        (code, out, _) <- runChecker ["--max-cc", "10", "--max-npath", "200", fp]
        code `shouldNotBe` ExitSuccess
        out `shouldSatisfy` ("CC= 11" `isInfixOf`)
        out `shouldSatisfy` ("NPath=          11" `isInfixOf`)

    it "counts refutable do-block pattern binds (10 binds => CC 11)" $ do
      let src =
            unlines
              [ "module Fixture where"
              , "tenBinds :: Maybe Int -> Maybe Int"
              , "tenBinds m = do"
              , "  Just a1 <- Just m; Just a2 <- Just a1; Just a3 <- Just a2; Just a4 <- Just a3; Just a5 <- Just a4"
              , "  Just a6 <- Just a5; Just a7 <- Just a6; Just a8 <- Just a7; Just a9 <- Just a8; Just a10 <- Just a9"
              , "  Just a10"
              ]
      withTempFixture src $ \fp -> do
        (code, out, _) <- runChecker ["--max-cc", "10", "--max-npath", "200", fp]
        code `shouldNotBe` ExitSuccess
        out `shouldSatisfy` ("CC= 11" `isInfixOf`)

    it "computes exact outcome-specific NPath for nested if conditions (4x => NPath 256)" $ do
      let src =
            unlines
              [ "module Fixture where"
              , "nestedIfs :: Bool -> Bool -> Bool -> Int"
              , "nestedIfs a b c ="
              , "  (if (if a then b else c) then 0 else 1)"
              , "  + (if (if a then b else c) then 0 else 1)"
              , "  + (if (if a then b else c) then 0 else 1)"
              , "  + (if (if a then b else c) then 0 else 1)"
              ]
      withTempFixture src $ \fp -> do
        (code, out, _) <- runChecker ["--max-cc", "10", "--max-npath", "200", fp]
        code `shouldNotBe` ExitSuccess
        out `shouldSatisfy` ("NPath=         256" `isInfixOf`)

    it "counts prefix (&&) applications and short-circuit NPath (7x => CC 15, NPath 2187)" $ do
      let src =
            unlines
              [ "module Fixture where"
              , "prefixAnds :: Bool -> Bool -> Int"
              , "prefixAnds a b ="
              , "  (if (&&) a b then 1 else 0) + (if (&&) a b then 1 else 0) + (if (&&) a b then 1 else 0)"
              , "  + (if (&&) a b then 1 else 0) + (if (&&) a b then 1 else 0) + (if (&&) a b then 1 else 0)"
              , "  + (if (&&) a b then 1 else 0)"
              ]
      withTempFixture src $ \fp -> do
        (code, out, _) <- runChecker ["--max-cc", "10", "--max-npath", "200", fp]
        code `shouldNotBe` ExitSuccess
        out `shouldSatisfy` ("CC= 15" `isInfixOf`)
        out `shouldSatisfy` ("NPath=        2187" `isInfixOf`)

    it "counts literal and/or predicate lists (11 predicates => CC 11)" $ do
      let src =
            unlines
              [ "module Fixture where"
              , "elevenAnds :: Bool -> Bool"
              , "elevenAnds x = and [x, x, x, x, x, x, x, x, x, x, x]"
              ]
      withTempFixture src $ \fp -> do
        (code, out, _) <- runChecker ["--max-cc", "10", "--max-npath", "200", fp]
        code `shouldNotBe` ExitSuccess
        out `shouldSatisfy` ("CC= 11" `isInfixOf`)

    it "fails visibly when given a missing scan path" $ do
      (code, _, err) <- runChecker ["--max-cc", "10", "--max-npath", "200", "nonexistent-dir-xyz"]
      code `shouldNotBe` ExitSuccess
      err `shouldSatisfy` ("does not exist" `isInfixOf`)

    it "scores ordinary two-argument when calls accurately (10x => CC 11, NPath 1024)" $ do
      let src =
            unlines
              [ "module Fixture where"
              , "import Control.Monad (when)"
              , "tenWhens :: Bool -> IO ()"
              , "tenWhens p = do"
              , "  when p (pure ()); when p (pure ()); when p (pure ()); when p (pure ()); when p (pure ())"
              , "  when p (pure ()); when p (pure ()); when p (pure ()); when p (pure ()); when p (pure ())"
              ]
      withTempFixture src $ \fp -> do
        (code, out, _) <- runChecker ["--max-cc", "10", "--max-npath", "200", fp]
        code `shouldNotBe` ExitSuccess
        out `shouldSatisfy` ("CC= 11" `isInfixOf`)
        out `shouldSatisfy` ("NPath=        1024" `isInfixOf`)

    it "scores unless polarity accurately (unless (a && b) over 7 ifs => NPath 257)" $ do
      let src =
            unlines
              [ "module Fixture where"
              , "import Control.Monad (unless)"
              , "unlessBody :: Bool -> Bool -> IO ()"
              , "unlessBody a b = unless (a && b) $ do"
              , "  _ <- pure (if a then 1 else 0); _ <- pure (if a then 1 else 0); _ <- pure (if a then 1 else 0)"
              , "  _ <- pure (if a then 1 else 0); _ <- pure (if a then 1 else 0); _ <- pure (if a then 1 else 0)"
              , "  _ <- pure (if a then 1 else 0)"
              , "  pure ()"
              ]
      withTempFixture src $ \fp -> do
        (code, out, _) <- runChecker ["--max-cc", "10", "--max-npath", "200", fp]
        code `shouldNotBe` ExitSuccess
        out `shouldSatisfy` ("NPath=         257" `isInfixOf`)

    it "threads failed guard paths across subsequent equations (NPath 7)" $ do
      let src =
            unlines
              [ "module Fixture where"
              , "fallthrough :: Bool -> Bool -> Bool -> Bool -> Int"
              , "fallthrough a b _ _ | a && b = 0"
              , "fallthrough _ _ c d = if c || d then 1 else 2"
              ]
      withTempFixture src $ \fp -> do
        (code, out, _) <- runChecker ["--all", fp]
        code `shouldBe` ExitSuccess
        out `shouldSatisfy` ("NPath=           7" `isInfixOf`)

    it "scores if (and $ [a, b]) identically to if (and [a, b]) (both NPath 3)" $ do
      let src =
            unlines
              [ "module Fixture where"
              , "withDollar :: Bool -> Bool -> Int"
              , "withDollar a b = if and $ [a, b] then 1 else 0"
              , "withoutDollar :: Bool -> Bool -> Int"
              , "withoutDollar a b = if and [a, b] then 1 else 0"
              ]
      withTempFixture src $ \fp -> do
        (code, out, _) <- runChecker ["--all", fp]
        code `shouldBe` ExitSuccess
        let ls = lines out
        any (\l -> "withDollar" `isInfixOf` l && "NPath=           3" `isInfixOf` l) ls `shouldBe` True
        any (\l -> "withoutDollar" `isInfixOf` l && "NPath=           3" `isInfixOf` l) ls `shouldBe` True

    it "detects CPP after leading block comments and on multiline LANGUAGE pragmas" $ do
      let src =
            unlines
              [ "{- leading block comment mentioning"
              , "module Fake where"
              , "-}"
              , "{-# LANGUAGE"
              , "    OverloadedStrings,"
              , "    CPP"
              , "#-}"
              , "module Fixture where"
              , "#if 1"
              , "ok :: Int"
              , "ok = 1"
              , "#endif"
              ]
      withTempFixture src $ \fp -> do
        (code, out, _) <- runChecker ["--all", fp]
        code `shouldBe` ExitSuccess
        out `shouldSatisfy` ("1 functions/methods" `isInfixOf`)

    it "does not treat a shadowed otherwise parameter as unconditional (CC 3, NPath 3)" $ do
      let src =
            unlines
              [ "module Fixture where"
              , "shadowed :: Bool -> Bool -> Int"
              , "shadowed otherwise _ | otherwise = 0"
              , "shadowed _ p = if p then 1 else 2"
              ]
      withTempFixture src $ \fp -> do
        (code, out, _) <- runChecker ["--all", fp]
        code `shouldBe` ExitSuccess
        out `shouldSatisfy` ("CC=  3" `isInfixOf`)
        out `shouldSatisfy` ("NPath=           3" `isInfixOf`)

    it "counts distinct failure paths for multiple refutable patterns (NPath 257)" $ do
      let src =
            unlines
              [ "module Fixture where"
              , "twoBools :: Bool -> Bool -> Int"
              , "twoBools True True = 0"
              , "twoBools a b ="
              , "  (if a then 1 else 0) + (if a then 1 else 0) + (if a then 1 else 0)"
              , "  + (if b then 1 else 0) + (if b then 1 else 0) + (if b then 1 else 0)"
              , "  + (if a then 1 else 0)"
              ]
      withTempFixture src $ \fp -> do
        (code, out, _) <- runChecker ["--max-cc", "10", "--max-npath", "200", fp]
        code `shouldNotBe` ExitSuccess
        out `shouldSatisfy` ("NPath=         257" `isInfixOf`)

    it "discovers parameterized local helpers inside view patterns in do-binds" $ do
      let src =
            unlines
              [ "{-# LANGUAGE ViewPatterns #-}"
              , "module Fixture where"
              , "inDoView :: Maybe Bool -> Maybe Int"
              , "inDoView m = do"
              , "  (let helper x = (if x then 1 else 0) + (if x then 1 else 0) + (if x then 1 else 0) + (if x then 1 else 0) + (if x then 1 else 0) + (if x then 1 else 0) + (if x then 1 else 0) + (if x then 1 else 0) in helper -> n) <- m"
              , "  pure n"
              ]
      withTempFixture src $ \fp -> do
        (code, out, _) <- runChecker ["--max-cc", "10", "--max-npath", "200", fp]
        code `shouldNotBe` ExitSuccess
        out `shouldSatisfy` ("inDoView.helper" `isInfixOf`)

    it "rejects splices even inside unreachable equations" $ do
      let src =
            unlines
              [ "{-# LANGUAGE TemplateHaskell #-}"
              , "module Fixture where"
              , "unreachableSplice :: Int -> Int"
              , "unreachableSplice _ = 1"
              , "unreachableSplice _ = $$([|| 2 ||])"
              ]
      withTempFixture src $ \fp -> do
        (code, _, err) <- runChecker ["--max-cc", "10", "--max-npath", "200", fp]
        code `shouldNotBe` ExitSuccess
        err `shouldSatisfy` ("unsupported" `isInfixOf`)

    it "detects otherwise shadowed in a where clause (CC 3, NPath 3)" $ do
      let src =
            unlines
              [ "module Fixture where"
              , "whereShadow :: Bool -> Int"
              , "whereShadow p | otherwise = 0"
              , "  where otherwise = p"
              , "whereShadow p = if p then 1 else 2"
              ]
      withTempFixture src $ \fp -> do
        (code, out, _) <- runChecker ["--all", fp]
        code `shouldBe` ExitSuccess
        out `shouldSatisfy` ("CC=  3" `isInfixOf`)
        out `shouldSatisfy` ("NPath=           3" `isInfixOf`)

    it "counts distinct failure paths inside tuple patterns (NPath 257)" $ do
      let src =
            unlines
              [ "module Fixture where"
              , "tupleBools :: (Bool, Bool) -> Int"
              , "tupleBools (True, True) = 0"
              , "tupleBools (a, b) ="
              , "  (if a then 1 else 0) + (if a then 1 else 0) + (if a then 1 else 0)"
              , "  + (if b then 1 else 0) + (if b then 1 else 0) + (if b then 1 else 0)"
              , "  + (if a then 1 else 0)"
              ]
      withTempFixture src $ \fp -> do
        (code, out, _) <- runChecker ["--max-cc", "10", "--max-npath", "200", fp]
        code `shouldNotBe` ExitSuccess
        out `shouldSatisfy` ("NPath=         257" `isInfixOf`)

    it "rejects type-position splices visibly" $ do
      let src =
            unlines
              [ "{-# LANGUAGE TemplateHaskell #-}"
              , "module Fixture where"
              , "f :: $([t| Int |])"
              , "f = 1"
              ]
      withTempFixture src $ \fp -> do
        (code, _, err) <- runChecker ["--max-cc", "10", "--max-npath", "200", fp]
        code `shouldNotBe` ExitSuccess
        err `shouldSatisfy` ("unsupported" `isInfixOf`)

    it "discovers local helpers inside pattern synonym defining patterns" $ do
      let src =
            unlines
              [ "{-# LANGUAGE PatternSynonyms, ViewPatterns #-}"
              , "module Fixture where"
              , "pattern P n <- ((let helper x = (if x then 1 else 0) + (if x then 1 else 0) + (if x then 1 else 0) + (if x then 1 else 0) + (if x then 1 else 0) + (if x then 1 else 0) + (if x then 1 else 0) + (if x then 1 else 0) in helper) -> n)"
              ]
      withTempFixture src $ \fp -> do
        (code, out, _) <- runChecker ["--max-cc", "10", "--max-npath", "200", fp]
        code `shouldNotBe` ExitSuccess
        out `shouldSatisfy` ("pattern(P).helper" `isInfixOf`)

    it "tracks sibling where-shadowed otherwise in nested helpers (CC 3, NPath 3)" $ do
      let src =
            unlines
              [ "module Fixture where"
              , "outer :: Bool -> Bool -> Int"
              , "outer p q = helper q"
              , "  where"
              , "    otherwise = p"
              , "    helper x | otherwise = 0"
              , "    helper x = if x then 1 else 2"
              ]
      withTempFixture src $ \fp -> do
        (code, out, _) <- runChecker ["--all", fp]
        code `shouldBe` ExitSuccess
        let ls = lines out
        any (\l -> "outer.helper" `isInfixOf` l && "CC=  3" `isInfixOf` l && "NPath=           3" `isInfixOf` l) ls `shouldBe` True

    it "scores binder-free lazy patterns without false constructor tests (CC 1, NPath 1)" $ do
      let src =
            unlines
              [ "module Fixture where"
              , "lazyTuple :: (Bool, Bool) -> Int"
              , "lazyTuple ~(True, True) = 0"
              , "eightLazy :: Bool -> Bool -> Bool -> Bool -> Bool -> Bool -> Bool -> Bool -> Int"
              , "eightLazy ~True ~True ~True ~True ~True ~True ~True ~True = 0"
              ]
      withTempFixture src $ \fp -> do
        (code, out, _) <- runChecker ["--all", fp]
        code `shouldBe` ExitSuccess
        let ls = lines out
        any (\l -> "lazyTuple" `isInfixOf` l && "CC=  1" `isInfixOf` l && "NPath=           1" `isInfixOf` l) ls `shouldBe` True
        any (\l -> "eightLazy" `isInfixOf` l && "CC=  1" `isInfixOf` l && "NPath=           1" `isInfixOf` l) ls `shouldBe` True

    it "does not let an unrelated otherwise parameter poison Prelude.otherwise elsewhere (CC 10, NPath 10)" $ do
      let src =
            unlines
              [ "module Fixture where"
              , "identity :: a -> a"
              , "identity otherwise = otherwise"
              , "nineGuards :: Bool -> Bool -> Bool -> Bool -> Bool -> Bool -> Bool -> Bool -> Bool -> Int"
              , "nineGuards a b c d e g h i j"
              , "  | a, b, c, d, e, g, h, i, j = 1"
              , "  | otherwise = 0"
              ]
      withTempFixture src $ \fp -> do
        (code, out, _) <- runChecker ["--all", fp]
        code `shouldBe` ExitSuccess
        let ls = lines out
        any (\l -> "nineGuards" `isInfixOf` l && "CC= 10" `isInfixOf` l && "NPath=          10" `isInfixOf` l) ls `shouldBe` True

    it "does not treat qualified alias Flags as Prelude (otherwise) as unconditional (NPath 257)" $ do
      let src =
            unlines
              [ "module Fixture where"
              , "import Prelude hiding (otherwise)"
              , "import qualified Flags as Prelude (otherwise)"
              , "aliased :: Bool -> Bool -> Bool -> Bool -> Bool -> Bool -> Bool -> Bool -> Int"
              , "aliased otherwise _ _ _ _ _ _ _ | Prelude.otherwise = 0"
              , "aliased a b c d e f g h ="
              , "  (if a then 1 else 0) + (if b then 1 else 0) + (if c then 1 else 0) + (if d then 1 else 0)"
              , "  + (if e then 1 else 0) + (if f then 1 else 0) + (if g then 1 else 0) + (if h then 1 else 0)"
              ]
      withTempFixture src $ \fp -> do
        (code, out, _) <- runChecker ["--max-cc", "10", "--max-npath", "200", fp]
        code `shouldNotBe` ExitSuccess
        out `shouldSatisfy` ("NPath=         257" `isInfixOf`)

    it "does not treat explicitly imported unqualified Flags.otherwise as unconditional (NPath 257)" $ do
      let src =
            unlines
              [ "module Fixture where"
              , "import Prelude hiding (otherwise)"
              , "import Flags (otherwise)"
              , "imported :: Bool -> Bool -> Bool -> Bool -> Bool -> Bool -> Bool -> Bool -> Int"
              , "imported _ _ _ _ _ _ _ _ | otherwise = 0"
              , "imported a b c d e f g h ="
              , "  (if a then 1 else 0) + (if b then 1 else 0) + (if c then 1 else 0) + (if d then 1 else 0)"
              , "  + (if e then 1 else 0) + (if f then 1 else 0) + (if g then 1 else 0) + (if h then 1 else 0)"
              ]
      withTempFixture src $ \fp -> do
        (code, out, _) <- runChecker ["--max-cc", "10", "--max-npath", "200", fp]
        code `shouldNotBe` ExitSuccess
        out `shouldSatisfy` ("NPath=         257" `isInfixOf`)

    it "tracks forward-bound otherwise in recursive mdo blocks (NPath 257)" $ do
      let src =
            unlines
              [ "{-# LANGUAGE RecursiveDo #-}"
              , "module Fixture where"
              , "inMdo :: Bool -> Bool -> Bool -> Bool -> Bool -> Bool -> Bool -> Bool -> Bool -> Maybe Int"
              , "inMdo p a b c d e f g h = mdo"
              , "  let r = case () of"
              , "            _ | otherwise -> 0"
              , "            _ -> (if a then 1 else 0) + (if b then 1 else 0) + (if c then 1 else 0) + (if d then 1 else 0)"
              , "               + (if e then 1 else 0) + (if f then 1 else 0) + (if g then 1 else 0) + (if h then 1 else 0)"
              , "  otherwise <- Just p"
              , "  pure r"
              ]
      withTempFixture src $ \fp -> do
        (code, out, _) <- runChecker ["--max-cc", "10", "--max-npath", "200", fp]
        code `shouldNotBe` ExitSuccess
        out `shouldSatisfy` ("NPath=         257" `isInfixOf`)

    it "tracks as-pattern otherwise inside view patterns (NPath 257)" $ do
      let src =
            unlines
              [ "{-# LANGUAGE ViewPatterns #-}"
              , "module Fixture where"
              , "asView :: Bool -> Bool -> Bool -> Bool -> Bool -> Bool -> Bool -> Bool -> Bool -> Int"
              , "asView a b c d e f g h otherwise@((\\x -> case x of"
              , "  _ | otherwise -> 0"
              , "  _ -> (if a then 1 else 0) + (if b then 1 else 0) + (if c then 1 else 0) + (if d then 1 else 0)"
              , "     + (if e then 1 else 0) + (if f then 1 else 0) + (if g then 1 else 0) + (if h then 1 else 0)) -> n) = n"
              ]
      withTempFixture src $ \fp -> do
        (code, out, _) <- runChecker ["--max-cc", "10", "--max-npath", "200", fp]
        code `shouldNotBe` ExitSuccess
        out `shouldSatisfy` ("NPath=         257" `isInfixOf`)

    it "treats Data.Bool (otherwise) re-export identically to Prelude.otherwise (CC 10, NPath 10)" $ do
      let src =
            unlines
              [ "module Fixture where"
              , "import Data.Bool (otherwise)"
              , "nineGuards :: Bool -> Bool -> Bool -> Bool -> Bool -> Bool -> Bool -> Bool -> Bool -> Int"
              , "nineGuards a b c d e g h i j"
              , "  | a, b, c, d, e, g, h, i, j = 1"
              , "  | otherwise = 0"
              ]
      withTempFixture src $ \fp -> do
        (code, out, _) <- runChecker ["--all", fp]
        code `shouldBe` ExitSuccess
        let ls = lines out
        any (\l -> "nineGuards" `isInfixOf` l && "CC= 10" `isInfixOf` l && "NPath=          10" `isInfixOf` l) ls `shouldBe` True

    it "keeps outer Prelude.otherwise for mdo bind-pattern views (CC 10, NPath 10)" $ do
      let src =
            unlines
              [ "{-# LANGUAGE RecursiveDo, ViewPatterns #-}"
              , "module Fixture where"
              , "mdoView :: Bool -> Bool -> Bool -> Bool -> Bool -> Bool -> Bool -> Bool -> Bool -> Bool -> Maybe Int"
              , "mdoView p a b c d e g h i j = mdo"
              , "  ((\\x -> case x of"
              , "     _ | a, b, c, d, e, g, h, i, j -> (1 :: Int)"
              , "     _ | otherwise -> 0) -> y) <- Just ()"
              , "  otherwise <- Just p"
              , "  pure y"
              ]
      withTempFixture src $ \fp -> do
        (code, out, _) <- runChecker ["--all", fp]
        code `shouldBe` ExitSuccess
        let ls = lines out
        any (\l -> "mdoView" `isInfixOf` l && "CC= 10" `isInfixOf` l && "NPath=          10" `isInfixOf` l) ls `shouldBe` True

    it "does not trust un-package-qualified Data.Bool after hiding Prelude.otherwise (NPath 257)" $ do
      let src =
            unlines
              [ "module Fixture where"
              , "import Prelude hiding (otherwise)"
              , "import Data.Bool (otherwise)"
              , "localDataBool :: Bool -> Bool -> Bool -> Bool -> Bool -> Bool -> Bool -> Bool -> Int"
              , "localDataBool _ _ _ _ _ _ _ _ | otherwise = 0"
              , "localDataBool a b c d e f g h ="
              , "  (if a then 1 else 0) + (if b then 1 else 0) + (if c then 1 else 0) + (if d then 1 else 0)"
              , "  + (if e then 1 else 0) + (if f then 1 else 0) + (if g then 1 else 0) + (if h then 1 else 0)"
              ]
      withTempFixture src $ \fp -> do
        (code, out, _) <- runChecker ["--max-cc", "10", "--max-npath", "200", fp]
        code `shouldNotBe` ExitSuccess
        out `shouldSatisfy` ("NPath=         257" `isInfixOf`)

    it "recognizes package-qualified ghc-internal GHC.Internal.Base otherwise (CC 10, NPath 10)" $ do
      let src =
            unlines
              [ "{-# LANGUAGE PackageImports #-}"
              , "module Fixture where"
              , "import Prelude hiding (otherwise)"
              , "import \"ghc-internal\" GHC.Internal.Base (otherwise)"
              , "nineGuards :: Bool -> Bool -> Bool -> Bool -> Bool -> Bool -> Bool -> Bool -> Bool -> Int"
              , "nineGuards a b c d e g h i j"
              , "  | a, b, c, d, e, g, h, i, j = 1"
              , "  | otherwise = 0"
              ]
      withTempFixture src $ \fp -> do
        (code, out, _) <- runChecker ["--all", fp]
        code `shouldBe` ExitSuccess
        let ls = lines out
        any (\l -> "nineGuards" `isInfixOf` l && "CC= 10" `isInfixOf` l && "NPath=          10" `isInfixOf` l) ls `shouldBe` True

    it "preserves outer Prelude.otherwise through nested rec inside mdo (CC 10, NPath 10)" $ do
      let src =
            unlines
              [ "{-# LANGUAGE RecursiveDo, ViewPatterns #-}"
              , "module Fixture where"
              , "nestedRecView :: Bool -> Bool -> Bool -> Bool -> Bool -> Bool -> Bool -> Bool -> Bool -> Bool -> Maybe Int"
              , "nestedRecView p a b c d e g h i j = mdo"
              , "  rec"
              , "    ((\\x -> case x of"
              , "       _ | a, b, c, d, e, g, h, i, j -> (1 :: Int)"
              , "       _ | otherwise -> 0) -> y) <- Just ()"
              , "  otherwise <- Just p"
              , "  pure y"
              ]
      withTempFixture src $ \fp -> do
        (code, out, _) <- runChecker ["--all", fp]
        code `shouldBe` ExitSuccess
        let ls = lines out
        any (\l -> "nestedRecView" `isInfixOf` l && "CC= 10" `isInfixOf` l && "NPath=          10" `isInfixOf` l) ls `shouldBe` True
