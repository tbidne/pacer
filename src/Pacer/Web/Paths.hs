{-# LANGUAGE QuasiQuotes #-}

module Pacer.Web.Paths
  ( -- * Internal paths
    webInternalDirs,
    webInternalFiles,

    -- * Paths
    webDir,
    distDir,
    getWebPath,

    -- * Functions
    readWebDirTH,
  )
where

import Effectful.FileSystem.PathReader.Dynamic qualified as PR
import FileSystem.OsPath (decodeLenient)
import Language.Haskell.TH (Code, Q)
import Language.Haskell.TH qualified as TH
import Language.Haskell.TH.Syntax qualified as THS
import Pacer.Prelude

-- | Reads the web directory at compile-time.
readWebDirTH :: Code Q (List (Tuple2 (Path Rel File) ByteString))
readWebDirTH = TH.bindCode q THS.liftTyped
  where
    q = do
      results <- TH.runIO readWebDirIO

      -- To force the pacer to acknowledge frontend changes, we need to
      --
      --   1. Make the frontend change, run 'npm run build'.
      --   2. Delete the cache (~/.cache/pacer/web) (or run w/ --clean).
      --
      -- addDependentFile ensures that cabal recognizes 1.
      for_ results $ \(path, _) -> do
        let fp = decodeLenient $ toOsPath (webDir <</>> path)
        THS.addDependentFile fp

      pure results

readWebDirIO :: IO (List (Tuple2 (Path Rel File) ByteString))
readWebDirIO = runner $ do
  for webInternalFiles $ \fileName -> do
    let path = webDir <</>> fileName
        osPath = toOsPath path
    exists <- PR.doesFileExist (toOsPath path)

    unless exists $ do
      let msg =
            mconcat
              [ "Required build file '",
                packText $ decodeLenient osPath,
                "' does not exist. Has the nodejs frontend been built first? ",
                "Run 'npm install --save && npm run build' from the web/ ",
                "directory."
              ]
      throwString $ unpackText msg

    c <- readBinaryFile (toOsPath path)
    pure (fileName, c)
  where
    runner =
      runEff
        . runFileReader
        . runPathReader

-- | List of all dirs used in frontend build. Nested dirs are only included
-- once e.g. @a/b@ instead of @[a, a/b]@.
webInternalDirs :: List (Path Rel Dir)
webInternalDirs = [[reldirPathSep|dist|]]

-- | List of all files used in frontend build.
webInternalFiles :: List (Path Rel File)
webInternalFiles =
  [ [relfilePathSep|dist/index.html|],
    [relfilePathSep|dist/bundle.js|]
  ]

-- | Web dir name.
webDir :: Path Rel Dir
webDir = [reldir|web|]

-- | Web output dir relative to 'webDir'.
distDir :: Path Rel Dir
distDir = [reldir|dist|]

-- | Web destination dir.
getWebPath ::
  ( HasCallStack,
    PathReader :> es
  ) =>
  Eff es (Path Abs Dir)
getWebPath = (<</>> webDir) <$> getXdgCachePath
