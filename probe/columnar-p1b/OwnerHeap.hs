{-# LANGUAGE CPP #-}
{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE ForeignFunctionInterface #-}

module OwnerHeap (Root(..), census) where

#ifdef COLUMNAR
import Control.Exception (bracket)
import Data.Word (Word64)
import Foreign.C.String (CString, withCString)
import Foreign.C.Types (CInt(..))
import Foreign.Marshal.Array (withArray)
import Foreign.Marshal.Utils (withMany)
import Foreign.Ptr (Ptr)
import Foreign.StablePtr
import System.IO (stdout, hFlush)
#endif

-- Keep the field lazy: making a stable pointer must not enter an index thunk.
data Root = forall a. Root String a

#ifdef COLUMNAR
foreign import ccall unsafe "owner_census" walk
    :: CInt -> CString -> CInt -> Ptr (StablePtr ()) -> Ptr CString -> IO Word64

census :: Int -> String -> [Root] -> IO Integer
census term stage roots = withMany withRoot roots $ \pointers ->
    withMany withCString [label | Root label _ <- roots] $ \labels ->
    withArray pointers $ \ps -> withArray labels $ \ls -> withCString stage $ \s -> do
        hFlush stdout
        toInteger <$> walk (fromIntegral term) s (fromIntegral (length roots)) ps ls
  where
    withRoot (Root _ value) action = bracket (newStablePtr value) freeStablePtr
        (action . castPtrToStablePtr . castStablePtrToPtr)
#else
census :: Int -> String -> [Root] -> IO Integer
census _ _ _ = pure 0
#endif
