{-# LANGUAGE CPP #-}
module Main(main) where

import Control.Monad ((>=>), filterM)
import Data.List (isPrefixOf, nub, sort, stripPrefix)
import Data.Maybe (mapMaybe)
#if __GLASGOW_HASKELL__ >= 908
import GHC.Driver.DynFlags
#else
import GHC.Driver.Session
#endif
import GHC.Driver.Backend
import GHC
import GHC.Utils.Logger
import GHC.Paths ( libdir )
import Test.Hspec

import System.Directory
import System.Environment (lookupEnv)
import System.FilePath

ghcVersion :: String
ghcVersion = major ++ "." ++ minor ++ "." ++ patch1
-- #ifdef __GLASGOW_HASKELL_PATCHLEVEL2__
--     ++ "." ++ patch2
-- #endif
  where
    versionMajor :: Int
    versionMajor = __GLASGOW_HASKELL__

    patchLevel1 :: Int
    patchLevel1 = __GLASGOW_HASKELL_PATCHLEVEL1__

    major :: String
    major = show $! versionMajor `div` 100

    minor = show $! versionMajor `mod` 100

    patch1 :: String
    patch1 = show $! patchLevel1

#ifdef __GLASGOW_HASKELL_PATCHLEVEL2__
    patchLevel2 :: Int
    patchLevel2 = __GLASGOW_HASKELL_PATCHLEVEL2__

    patch2 :: String
    patch2 = show $! patchLevel2
#endif

-- Package databases of the current cabal context, in increasing priority:
-- the cabal store, the project's own dist-newstyle and, when running under
-- `cabal exec`/`cabal run`, whatever GHC_ENVIRONMENT points to.
getSandboxPackageDb :: IO (Maybe [FilePath])
getSandboxPackageDb = do
    pwd <- getCurrentDirectory
    store <- cabalStoreDir
    fromEnv <- environmentPackageDbs
    storeDbs <- map (</> "package.db") <$> ghcDirsIn store
    print (store, storeDbs)
    inplaceDbs <- ghcDirsIn $ pwd </> "dist-newstyle" </> "packagedb"
    pkgs <- nub <$> filterM doesDirectoryExist (storeDbs ++ inplaceDbs ++ fromEnv)
    case pkgs of
        [] -> putStrLn "using default package database" >> return Nothing
        _ -> do
            putStrLn "using package database:"
            mapM_ putStrLn pkgs
            return $! Just pkgs

-- Subdirectories named "ghc-<version>", possibly followed by an extra
-- suffix such as "-inplace" or an ABI hash.
ghcDirsIn :: FilePath -> IO [FilePath]
ghcDirsIn parent = do
    exists <- doesDirectoryExist parent
    if not exists
        then return []
        else do
            names <- sort <$> listDirectory parent
            print (parent, ghcDir, map isGhcDir names)
            return [parent </> n | n <- names, isGhcDir n]
  where
    ghcDir = "ghc-" ++ ghcVersion
    isGhcDir n = n == ghcDir || (ghcDir ++ "-") `isPrefixOf` n

cabalStoreDir :: IO FilePath
cabalStoreDir = do
    cabalDir <- lookupEnv "CABAL_DIR"
    case cabalDir of
        Just d -> return $ d </> "store"
        Nothing -> do
            legacy <- getAppUserDataDirectory "cabal"
            hasLegacy <- doesDirectoryExist legacy
            if hasLegacy
                then return $ legacy </> "store"
                else (</> "store") <$> getXdgDirectory XdgState "cabal"

-- Reads the "package-db" entries of the GHC environment file, if any.
environmentPackageDbs :: IO [FilePath]
environmentPackageDbs = do
    envFile <- lookupEnv "GHC_ENVIRONMENT"
    case envFile of
        Nothing -> return []
        Just f -> do
            exists <- doesFileExist f
            if exists
                then mapMaybe (stripPrefix "package-db ") . lines <$> readFile f
                else return []

main :: IO ()
main = getSandboxPackageDb >>= runTests

data ResultExpectation = Good | Bad

runTests :: Maybe [FilePath] -> IO ()
runTests pkgs = hspec $ do
    describe "Compile-time behaviour: correct samples" $ do
        it "compiles multiplication" $ do
            tryCompile Good "tests/cases/Multiply.hs" `shouldReturn` True
        it "compiles division" $ do
            tryCompile Good "tests/cases/Divide.hs" `shouldReturn` True
        it "compiles sum" $ do
            tryCompile Good "tests/cases/Sum.hs" `shouldReturn` True
        it "compiles difference" $ do
            tryCompile Good "tests/cases/Diff.hs" `shouldReturn` True
        it "compiles exponentiation" $ do
            tryCompile Good "tests/cases/Exp.hs" `shouldReturn` True
        it "compiles square roots" $ do
            tryCompile Good "tests/cases/Sqrt.hs" `shouldReturn` True
        it "compiles quantities fractional exponents" $ do
            tryCompile Good "tests/cases/QuExp.hs" `shouldReturn` True
        it "compiles sum of tagged and untagged quantities" $ do
            tryCompile Good "tests/cases/MixedTagSum.hs" `shouldReturn` True
        it "compiles difference of tagged and untagged quantities" $ do
            tryCompile Good "tests/cases/MixedTagDiff.hs" `shouldReturn` True
        it "compiles multiplication of tagged and untagged quantities" $ do
            tryCompile Good "tests/cases/MixedTagMultiply.hs" `shouldReturn` True
        it "compiles division of tagged and untagged quantities" $ do
            tryCompile Good "tests/cases/MixedTagDivide.hs" `shouldReturn` True
        it "reduces repetition to exponentiation" $ do
            tryCompile Good "tests/cases/MultipleRepetitions.hs" `shouldReturn` True
        it "reduces nested exponentiation" $ do
            tryCompile Good "tests/cases/NestedExp.hs" `shouldReturn` True
        it "reduces inner nested exponentiation" $ do
            tryCompile Good "tests/cases/InnerNestedExp.hs" `shouldReturn` True
        it "converts raw value to dimensionless one" $ do
            tryCompile Good "tests/cases/DimensionlessConstant.hs" `shouldReturn` True
    describe "Compile-time behaviour: malformed samples" $ do
        it "rejects malformed sum" $ do
            tryCompile Bad "tests/cases/MalformedSum.hs" `shouldReturn` False
        it "rejects sum of mixture of raw and dimensional entities" $ do
            tryCompile Bad "tests/cases/MixedSum.hs" `shouldReturn` False
  where
    tryCompile = case pkgs of
        Just ps -> tryCompileWithPkg ps
        Nothing -> tryCompileWithPkg []

-- We are not interested in the actual text of compile errors, just
-- in ghc's return code.
messager :: FatalMessager
messager _ = return ()

silentLogAction :: LogAction
silentLogAction _ _ _ _ = return ()

tryCompileWithPkg :: [FilePath] -> ResultExpectation -> String -> IO Bool
tryCompileWithPkg pkgs Good = tryCompileG pkgs defaultLogAction
tryCompileWithPkg pkgs Bad = tryCompileG pkgs silentLogAction

tryCompileG :: [FilePath] -> LogAction -> String -> IO Bool
tryCompileG pkgs logAction = compile >=> toBool
  where
    toBool Succeeded = return True
    toBool Failed = return False

    compile test = defaultErrorHandler messager defaultFlushOut $ do
        runGhc (Just libdir) $ do
            dflags <- getSessionDynFlags
            let dflags' = dflags{
                  ghcLink = NoLink
#if __GLASGOW_HASKELL__ >= 908
                , backend = noBackend
#else
                , backend = NoBackend
#endif
                , packageDBFlags = map (PackageDB . PkgDbPath) pkgs
                , includePaths = let incs=includePaths dflags in incs{includePathsQuote= "src/" : includePathsQuote incs}
                , importPaths = "src/" : importPaths dflags
                }
            _ <- setSessionDynFlags dflags'
            _ <- modifyLogger $ pushLogHook (\_ -> logAction)
            target <- guessTarget test Nothing Nothing
            setTargets [target]
            r <- load LoadAllTargets
            setTargets []
            _ <- load LoadAllTargets
            return r