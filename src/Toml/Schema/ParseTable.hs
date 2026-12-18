{-# LANGUAGE GADTs #-}

{-|
Module      : Toml.Schema.ParseTable
Description : A type for matching keys out of a table
Copyright   : (c) Eric Mertens, 2023
License     : ISC
Maintainer  : emertens@gmail.com

This module provides utilities for matching key-value pairs
out of tables while building up application-specific values.

It will help generate warnings for unused keys, help select
between multiple possible keys, and emit location-specific
error messages when keys are unavailable.

-}
module Toml.Schema.ParseTable (
    -- * Base interface
    ParseTable,
    KeyAlt(..),
    pickKey,
    parseTable,

    -- * Primitives
    liftMatcher,
    warnTable,
    warnTableAt,
    failTableAt,
    setTable,
    getTable,
    getTableAnn,
    ) where

import Control.Applicative (Alternative, empty)
import Control.Monad (MonadPlus)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Reader (ReaderT(..), ask)
import Control.Monad.Trans.State.Strict (StateT(..), get, put)
import Data.Foldable (for_)
import Data.List (intercalate)
import Data.Map qualified as Map
import Data.Text (Text)
import Toml.Schema.Matcher (Matcher, inKey, failAt, warn, warnAt)
import Toml.Semantics (Table'(..), Value')
import Toml.Pretty

-- | Parser that tracks a current set of unmatched key-value
-- pairs from a table.
--
-- Use 'Toml.Schema.optKey' and 'Toml.Schema.reqKey' to extract keys.
--
-- Use 'getTable' and 'setTable' to override the table and implement
-- other primitives.
newtype ParseTable l a = ParseTable (ReaderT l (StateT (Table' l) (Matcher l)) a)
    deriving (Functor, Applicative, Monad, Alternative, MonadPlus)

-- | Implemented in terms of 'fail' on 'Matcher'
instance MonadFail (ParseTable l) where
    fail = ParseTable . fail

-- | Lift a matcher into the current table parsing context.
liftMatcher :: Matcher l a -> ParseTable l a
liftMatcher = ParseTable . lift . lift

-- | Run a 'ParseTable' computation with a given starting 'Table''.
-- Unused tables will generate a warning. To change this behavior
-- 'getTable' and 'setTable' can be used to discard or generate
-- error messages.
parseTable :: ParseTable l a -> l -> Table' l -> Matcher l a
parseTable (ParseTable p) l t =
 do (x, MkTable t') <- runStateT (runReaderT p l) t
    for_ (Map.assocs t') \(k, (a, _)) ->
        warnAt a ("unexpected key: " ++ show (prettySimpleKey k))
    pure x

-- | Return the remaining portion of the table being matched.
getTable :: ParseTable l (Table' l)
getTable = ParseTable (lift get)

-- | Replace the remaining portion of the table being matched.
setTable :: Table' l -> ParseTable l ()
setTable = ParseTable . lift . put

-- | Emit a warning without an annotation.
warnTable :: String -> ParseTable l ()
warnTable = liftMatcher . warn

-- | Emit a warning with the given annotation.
warnTableAt :: l -> String -> ParseTable l ()
warnTableAt l = liftMatcher . warnAt l

-- | Abort the current table matching with an error message at the given annotation.
failTableAt :: l -> String -> ParseTable l a
failTableAt l = liftMatcher . failAt l

-- | Key and value matching function
data KeyAlt l a where
    -- | Pick an alternative and parse its value under the selected key's scope.
    Key :: Text -> (Value' l -> Matcher l a) -> KeyAlt l a

    -- | Pick an alternative, parse its value under the selected key's scope,
    -- then continue parsing sibling keys in the containing table's scope.
    KeyThen ::
        Text ->
        (Value' l -> Matcher l b) ->
        (b -> ParseTable l a) ->
        KeyAlt l a

    -- | Default matcher used when no preceding key is present.
    Else :: Matcher l a -> KeyAlt l a

-- | Take the first option from a list of table keys and matcher functions.
-- This operation will commit to the first table key that matches. If the
-- associated matcher fails, only that error will be propagated and the
-- other alternatives will not be matched.
--
-- 'Key' returns the selected value directly. 'KeyThen' parses the selected
-- value under its key's scope and then continues in the containing table,
-- allowing an alternative to consume sibling keys without misattributing
-- their errors to the selected key.
--
-- If no keys match, an error message is generated explaining which keys
-- would have been accepted.
--
-- This is provided as an alternative to chaining multiple
-- 'Toml.Schema.reqKey' cases together with 'Control.Applicative.Alternative'
-- which will fall-through as a result of any failure to the next case.
pickKey :: [KeyAlt l a] -> ParseTable l a
pickKey xs =
 do table <- getTable
    foldr (applyKeyAlt table) errCase xs
    where
        errCase =
         do l <- getTableAnn
            case [k | Just k <- keyAltName <$> xs] of
                []        -> empty -- there's nothing a user can do here
                [k] -> failTableAt l ("missing key: " ++ show (prettySimpleKey k))
                keys -> failTableAt l ("possible keys: " ++ intercalate ", " (map (show . prettySimpleKey) keys))

-- | Apply one key alternative or continue searching when its key is absent.
applyKeyAlt ::
    Table' l ->
    KeyAlt l a ->
    ParseTable l a ->
    ParseTable l a
applyKeyAlt _ (Else matcher) _ = liftMatcher matcher
applyKeyAlt table (Key key matchValue) continue =
    case takeKey key table of
        Nothing -> continue
        Just (value, remaining) ->
         do setTable remaining
            liftMatcher (inKey key (matchValue value))
applyKeyAlt table (KeyThen key matchValue continueTable) continue =
    case takeKey key table of
        Nothing -> continue
        Just (value, remaining) ->
         do setTable remaining
            matched <- liftMatcher (inKey key (matchValue value))
            continueTable matched

-- | Remove a named key from a table and return its value and the remainder.
takeKey :: Text -> Table' l -> Maybe (Value' l, Table' l)
takeKey key (MkTable table) =
    case Map.lookup key table of
        Nothing -> Nothing
        Just (_, value) ->
            Just (value, MkTable (Map.delete key table))

-- | Return the key selected by an alternative, if it has one.
keyAltName :: KeyAlt l a -> Maybe Text
keyAltName (Key key _) = Just key
keyAltName (KeyThen key _ _) = Just key
keyAltName (Else _) = Nothing

-- | Returns the annotation of the current table being matched.
getTableAnn :: ParseTable l l
getTableAnn = ParseTable ask
