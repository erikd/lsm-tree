-- | Minimal reproducer for the GHC 9.14 CPR / strictness bug.
--
-- The pattern mirrors the real failure path in buildLookupTree:
--
--   dupRun r = withRollback reg (dupRef r) releaseRef
--
--   buildLookupTree reg (CompletedTreeMerge r) =
--     LookupBatch . V.singleton <$!> dupRun r
--
-- GHC 9.14 inlines dupRef1 (IO-specialized dupRef, StableSystem unfolding),
-- exposing a call to the cross-module opaque CPR worker $w$sdupRef. After
-- consAction's writeMutVar# on the shared registry MutVar (inside
-- withRollback), GHC 9.14 defers Ref re-assembly into a lazy thunk.
--
-- GHC 9.12 does not exhibit this behaviour.
module Main (main) where

import           Control.ActionRegistry (withActionRegistry, withRollback)
import           Control.RefCount       (RefCounted (..), RefCounter, dupRef,
                                         newRef, releaseRef, withRefCtx)
import           NoThunks.Class         (OnlyCheckWhnf (..), noThunks)
import           Test.Tasty
import           Test.Tasty.HUnit

-- | Minimal object type: just wraps a RefCounter.
-- Mirrors Run IO h (the object stored in a Ref): an object that has a
-- RefCounter (obtained via the RefCounted class).
newtype MinObj = MinObj { minRefCounter :: RefCounter IO }

instance RefCounted IO MinObj where
  getRefCounter = minRefCounter

main :: IO ()
main = defaultMain $
    testCase "no thunks in dupRef result" $
        withRefCtx $ \refCtx -> do
            -- Create a minimal Ref MinObj (mirrors an existing Ref (Run IO h))
            ref <- newRef refCtx (pure ()) MinObj
            -- Mirror the buggy production pattern:
            --   dupRun r = withRollback reg (dupRef r) releaseRef
            -- On GHC 9.14: dupRef1 (IO-specialised dupRef, SPECIALISE pragma)
            -- inlines at the call site, exposing the cross-module CPR worker
            -- $w$sdupRef. After consAction's writeMutVar# on the registry,
            -- GHC 9.14 defers Ref/RefTracker re-assembly to a lazy thunk.
            -- OnlyCheckWhnf detects this without recursing into RefTracker
            -- fields (which lack NoThunks instances).
            result <- withActionRegistry $ \reg -> do
                dup_ref <- withRollback reg (dupRef ref) releaseRef
                r <- noThunks [] (OnlyCheckWhnf dup_ref)
                -- Release dup_ref inside the action registry body so that
                -- on success the registered rollback is a no-op at abort time.
                releaseRef dup_ref
                return r
            releaseRef ref
            case result of
                Nothing -> return ()
                Just ti -> assertFailure $ "Found thunk: " ++ show ti
