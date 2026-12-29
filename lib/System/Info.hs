{-# LANGUAGE CPP #-}

module System.Info (os, arch, compilerName, compilerVersion, fullCompilerVersion) where

import Data.Version

os, arch, compilerName :: String
#if defined(darwin_HOST_OS)
os = "darwin"
#else
os = "linux"
#endif
#if defined(aarch64_HOST_ARCH)
arch = "aarch64"
#else
arch = "x86_64"
#endif
compilerName = "shsc"

-- | The version of GHC whose language and libraries this one follows.
compilerVersion, fullCompilerVersion :: Version
compilerVersion = Version [9, 10] []
fullCompilerVersion = Version [9, 10, 3] []
