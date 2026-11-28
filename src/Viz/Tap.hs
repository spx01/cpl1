{-# LANGUAGE OverloadedStrings, ScopedTypeVariables, LambdaCase #-}
-- Author: Claude Opus 5.5
-- | Fire-and-forget taps into a running Portal instance.
--
--   Portal's remote clients POST the encoded value to @/submit@ with a
--   Content-Type naming the encoding; JSON uses @application/json@.
--   URL defaults to Portal's client default (localhost:53755); override
--   with the PORTAL_URL environment variable.
module Viz.Tap
  ( tap, tapL, tapShow, tapTree, tapJson
  , tapM, traceTap
  ) where

import Control.Exception (SomeException, try)
import Control.Monad (void)
import qualified Data.Aeson as J
import qualified Data.ByteString.Lazy as BL
import qualified Data.ByteString.Lazy.Char8 as BLC
import qualified Data.ByteString.Builder as BB
import Data.IORef
import Network.HTTP.Simple
import System.Environment (lookupEnv)
import System.IO (hPutStrLn, stderr)
import System.IO.Unsafe (unsafePerformIO)

import Viz.Edn (toEdn)
import Viz.Encode (Tree (..), showToTree)

portalUrl :: IORef (Maybe String)
portalUrl = unsafePerformIO (newIORef Nothing)
{-# NOINLINE portalUrl #-}

getUrl :: IO String
getUrl = readIORef portalUrl >>= \case
  Just u  -> pure u
  Nothing -> do
    u <- maybe "http://localhost:53755/submit" id <$> lookupEnv "PORTAL_URL"
    writeIORef portalUrl (Just u)
    pure u

-- | Send an already-encoded tree as EDN (so Portal sees viewer metadata,
--   keywords and symbols). Never throws: a debugging aid must not take
--   your ghci session (or compiler run) down with it.
tapTree :: Tree -> IO ()
tapTree t = post "application/edn" (BB.toLazyByteString (BB.stringUtf8 (toEdn t)))

-- | Plain JSON, for when you want Portal's generic viewers.
tapJson :: Tree -> IO ()
tapJson t = post "application/json" (J.encode t)   -- toEncoding: field order kept

post :: BLC.ByteString -> BL.ByteString -> IO ()
post ctype body = do
  r <- try $ do
    url <- getUrl
    req <- parseRequest ("POST " ++ url)
    void . httpNoBody
      . setRequestBodyLBS body
      . setRequestHeader "Content-Type" [BL.toStrict ctype]
      $ req
  case r of
    Left (_ :: SomeException) -> getUrl >>= \u -> hPutStrLn stderr ("[tap] Portal unreachable at " ++ u)
    Right () -> pure ()

-- | Tap an encoded value (e.g. @tap (encodeSyntax ast)@).
tap :: Tree -> IO ()
tap = tapTree

-- | Tap with a label, so the Portal history reads like a log.
tapL :: String -> Tree -> IO ()
tapL lbl t = tapTree (Obj [("@label", Str lbl), ("value", t)])

-- | Anything with a derived Show instance.
tapShow :: Show a => a -> IO ()
tapShow = tapTree . showToTree

-- | Tap and pass through, for monadic pipelines: @parse src >>= tapM enc >>= check@.
tapM :: (a -> Tree) -> a -> IO a
tapM enc x = x <$ tapTree (enc x)

-- | Debug.Trace-style tap for pure code (compiler passes).
--   Same caveats as Debug.Trace: fires when (and if) the result is forced.
traceTap :: Tree -> b -> b
traceTap t b = unsafePerformIO (tapTree t) `seq` b
{-# NOINLINE traceTap #-}
