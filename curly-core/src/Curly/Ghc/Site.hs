-- |
-- Module      : Curly.Ghc.Site
-- Description : The place of a diagnostic of GHC in the syntax tree
--
-- A diagnostic of GHC has a line and a column of the @.curly@ file.  The
-- hints ("Curly.Ghc.Hint") and the rewriting of messages
-- ("Curly.Ghc.Rewrite") look at what the source has there: the token, and
-- the nodes of the syntax tree around it.
module Curly.Ghc.Site
  ( Site (..)
  , siteOf
  , siteAt
  , siteBefore
  , pathTo
  ) where

import Control.Applicative ((<|>))
import Data.List (find)

import Curly.Cst
import Curly.Ghc.Output
import Curly.Parser (ParseResult (..))
import Curly.Position
import Curly.Token

data Site = Site
  { siteDiag  :: GhcDiagnostic
  , siteToken :: Maybe Token   -- ^ the token at the start of the span
  , sitePath  :: [Node]
    -- ^ the nodes around it, innermost first; the last is the root.  Without
    -- a token at the start of the span, those around the token in front of
    -- it on the line.
  }

siteOf :: ParseResult -> GhcDiagnostic -> Site
siteOf parsed d = Site d token (maybe [] (pathTo (parseTree parsed)) (token <|> siteBefore parsed (ghcStart d)))
  where token = siteAt parsed (ghcStart d)

-- | The token at a line and a column.
siteAt :: ParseResult -> (Int, Int) -> Maybe Token
siteAt parsed (line, col) = token
  where
    -- a span can begin a column early, in the blank in front of its first
    -- token: then that token is the one
    token = case find covers (nodeTokens (parseTree parsed)) of
      Just t -> Just t
      Nothing -> find (startsAt (line, col + 1)) (nodeTokens (parseTree parsed))
    startsAt at t =
      let Span s _ = tokSpan t in tokKind t /= TkEOF && not (tokAuto t) && (posLine s, posCol s) == at
    covers t =
      let Span s e = tokSpan t
      in tokKind t /= TkEOF && not (tokAuto t)
         && (posLine s, posCol s) <= (line, col) && (line, col) < (posLine e, posCol e)

-- | The last token of a line that starts in front of a column.  What the
-- translation adds to a line stands behind the tokens of the source, so
-- GHC can name a column where the source has nothing; the token in front
-- of it is the closest there is.
siteBefore :: ParseResult -> (Int, Int) -> Maybe Token
siteBefore parsed (line, col) =
  case [ t | t <- nodeTokens (parseTree parsed), tokKind t /= TkEOF, not (tokAuto t)
           , let Span s _ = tokSpan t, posLine s == line, posCol s < col ] of
    [] -> Nothing
    ts -> Just (last ts)

pathTo :: Node -> Token -> [Node]
pathTo root t = go root []
  where
    go n acc = case [c | CNode c <- nodeChildren n, holds c] of
      (c : _) -> go c (n : acc)
      [] -> n : acc
    holds c = case (firstToken c, lastToken c) of
      (Just a, Just b) -> tokIndex a <= tokIndex t && tokIndex t <= tokIndex b
      _ -> False
