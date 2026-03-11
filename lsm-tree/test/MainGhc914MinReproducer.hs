-- | Minimal reproducer for the GHC 9.14 CPR / strictness bug.
--
-- The pattern mirrors the real failure path in buildLookupTree:
--
--   dupRun r = withRollback reg (dupRef r) releaseRef
--
-- GHC 9.14 inlines dupRef1 (IO-specialised dupRef, StableSystem unfolding),
-- exposing a call to the cross-module opaque CPR worker $w$sdupRef. After
-- withRollback's modifyMutVar' (writeMutVar#) on the registry MutVar,
-- GHC 9.14 defers Ref re-assembly into a lazy thunk.
--
-- GHC 9.12 does not exhibit this behaviour.
--
-- The key to reproducing the bug is the cross-module boundary: dupRef's CPR
-- return worker ($w$sdupRef) is compiled in lsm-tree:ghc914-min-lib, which
-- is a separate library component from this test suite, so it remains opaque.
module Main (main) where

import           Control.ActionRegistry   (withActionRegistry, withRollback)
import           Control.RefCount         (RefCounted (..), RefCounter, RefCtx,
                                           withRefCtx, newRef, dupRef,
                                           releaseRef)
import           NoThunks.Class           (OnlyCheckWhnf (..), noThunks)
import           Test.Tasty
import           Test.Tasty.HUnit

-- | Minimal concrete object type for 'RefCounted IO'.
newtype TestObj = TestObj { _refCounter :: RefCounter IO }

instance RefCounted IO TestObj where
    getRefCounter = _refCounter

main :: IO ()
main = defaultMain $
    testCase "no thunks in dupRef result" $
        withRefCtx $ \(refCtx :: RefCtx) -> do
            ref    <- newRef refCtx (pure ()) TestObj
            result <- withActionRegistry $ \reg -> do
                dup_ref <- withRollback reg (dupRef ref) releaseRef
                r       <- noThunks [] (OnlyCheckWhnf dup_ref)
                -- Release dup_ref inside the registry body so that on success
                -- the registered rollback is a no-op at commit/abort time.
                releaseRef dup_ref
                return r
            releaseRef ref
            case result of
                Nothing -> return ()
                Just ti -> assertFailure $ "Found thunk: " ++ show ti
