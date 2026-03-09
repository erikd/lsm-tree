-- | A minimal test suite for GHC 9.14 containing only the
-- 'propLockstep_RealImpl_RealFS_IO' test.
--
module Main (main) where

import           Control.Tracer (nullTracer)
import           Test.Database.LSMTree.StateMachine (propLockstep_RealImpl_RealFS_IO)
import           Test.Tasty
import           Test.Tasty.QuickCheck (testProperty)

main :: IO ()
main = defaultMain $ testGroup "lsm-tree-ghc9.14"
    [ testProperty "propLockstep_RealImpl_RealFS_IO" $
        propLockstep_RealImpl_RealFS_IO nullTracer
    ]
