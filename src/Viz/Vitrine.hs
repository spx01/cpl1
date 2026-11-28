{-# LANGUAGE OverloadedStrings, ScopedTypeVariables, LambdaCase #-}
-- Author: Claude Opus 5.5
-- | Client for vitrine (~/dev/vitrine), a local inspector with a canvas.
--
--   Every post names *what* the data is (a list of types, most specific
--   first) and optionally *which object* it is (an id). Posting to the same
--   id again makes a new revision of that object instead of a new card, so
--   e.g. one id per compiler pass gives you a history you can step through.
--
--   URL defaults to http://localhost:7979; override with VITRINE_URL.
--   Nothing here throws: a debugging aid must not take ghci down with it.
module Viz.Vitrine
  ( -- * Posting values
    Post (..), defPost, putWith
  , put, tap, tapL, tapShow
    -- * Streams
  , append, logLine
    -- * Housekeeping
  , delete, clearSession, clearAll
    -- * Pipelines and pure code
  , tapM, putM, traceTap, tracePut
  ) where

import Control.Exception (SomeException, try)
import Control.Monad (unless)
import qualified Data.Aeson as J
import qualified Data.Aeson.Encoding as JE
import qualified Data.ByteString.Lazy.Char8 as BLC
import Data.IORef
import Data.Maybe (catMaybes, fromMaybe)
import Network.HTTP.Simple
import System.Environment (lookupEnv)
import System.IO (hPutStrLn, stderr)
import System.IO.Unsafe (unsafePerformIO)

import Viz.Encode (Tree (..), showToTree)

-- | Everything about a post except the data.
data Post = Post
  { pId      :: Maybe String   -- ^ entity id; Nothing = a fresh anonymous object
  , pTypes   :: [String]       -- ^ most specific first, e.g. ["t1.cool.ast", "tree", "json"]
  , pLabel   :: Maybe String   -- ^ card title
  , pSession :: Maybe String   -- ^ lets 'clearSession' drop a whole run
  , pHint    :: Maybe String   -- ^ preferred renderer id ("tree", "outline", "json", ...)
  }

defPost :: Post
defPost = Post Nothing ["tree", "json"] Nothing Nothing Nothing

-- | The general form: put a tree with full control over the envelope.
putWith :: Post -> Tree -> IO ()
putWith p t = send (envelope "put" p (Just t))

-- | Put under a stable id. Re-posting the same id makes a new revision
--   (or nothing, if the content didn't change).
put :: String -> Tree -> IO ()
put i = putWith defPost { pId = Just i, pLabel = Just i }

-- | Anonymous: a new card every time.
tap :: Tree -> IO ()
tap = putWith defPost

tapL :: String -> Tree -> IO ()
tapL lbl = putWith defPost { pLabel = Just lbl }

-- | Anything with a (derived) Show instance.
tapShow :: Show a => a -> IO ()
tapShow = tap . showToTree

-- | Add one item to the stream (log) @id@.
append :: String -> Tree -> IO ()
append i t = send (envelope "append" defPost { pId = Just i, pTypes = ["stream"] } (Just t))

logLine :: String -> String -> IO ()
logLine i = append i . Str

delete :: String -> IO ()
delete i = send (JE.pairs ("v" J..= (1 :: Int) <> "op" J..= ("delete" :: String) <> "id" J..= i))

clearSession :: String -> IO ()
clearSession s = send (JE.pairs ("v" J..= (1 :: Int) <> "op" J..= ("clear" :: String) <> "session" J..= s))

clearAll :: IO ()
clearAll = send (JE.pairs ("v" J..= (1 :: Int) <> "op" J..= ("clear" :: String) <> "all" J..= True))

-- | Tap and pass through: @parse src >>= tapM enc >>= check@.
tapM :: (a -> Tree) -> a -> IO a
tapM enc x = x <$ tap (enc x)

-- | Like 'tapM', under a stable id.
putM :: String -> (a -> Tree) -> a -> IO a
putM i enc x = x <$ put i (enc x)

-- | Debug.Trace-style, for pure code. Same caveat: fires when (and if) forced.
traceTap :: Tree -> b -> b
traceTap t b = unsafePerformIO (tap t) `seq` b
{-# NOINLINE traceTap #-}

tracePut :: String -> Tree -> b -> b
tracePut i t b = unsafePerformIO (put i t) `seq` b
{-# NOINLINE tracePut #-}

---------------------------------------------------------------------------
-- wire

-- | Built with 'JE.pairs' rather than 'J.object' so the tree keeps its field order.
envelope :: String -> Post -> Maybe Tree -> J.Encoding
envelope op p t = JE.pairs $ mconcat $ catMaybes
  [ Just ("v" J..= (1 :: Int))
  , Just ("op" J..= op)
  , ("id" J..=) <$> pId p
  , Just ("types" J..= pTypes p)
  , Just ("meta" `JE.pair` JE.pairs (mconcat (catMaybes
      [ Just ("source" J..= ("t1" :: String))
      , ("label" J..=) <$> pLabel p
      , ("session" J..=) <$> pSession p ])))
  , (\h -> "hint" `JE.pair` JE.pairs ("renderer" J..= h)) <$> pHint p
  , ("data" J..=) <$> t
  ]

baseUrl :: IORef (Maybe String)
baseUrl = unsafePerformIO (newIORef Nothing)
{-# NOINLINE baseUrl #-}

getUrl :: IO String
getUrl = readIORef baseUrl >>= \case
  Just u  -> pure u
  Nothing -> do
    u <- fromMaybe "http://localhost:7979" <$> lookupEnv "VITRINE_URL"
    writeIORef baseUrl (Just u)
    pure u

send :: J.Encoding -> IO ()
send body = do
  url <- getUrl
  r <- try $ do
    req <- parseRequest ("POST " ++ url ++ "/api/post")
    httpLBS
      . setRequestBodyLBS (JE.encodingToLazyByteString body)
      . setRequestHeader "Content-Type" ["application/json"]
      $ req
  case r of
    Left (_ :: SomeException) -> hPutStrLn stderr ("[vitrine] unreachable at " ++ url)
    Right resp -> unless (getResponseStatusCode resp == 200) $
      hPutStrLn stderr ("[vitrine] " ++ BLC.unpack (getResponseBody resp))
