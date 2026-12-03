-- | This module performs line-wrapping of sequences of flattend inline
-- values produced by 'flattenInlineSeq'.
--
-- This process works by maintaining a 'WrapState' in the 'WrapM'
-- monad, where inline values are pushed onto the current line, and
-- line breaks are introduced as inlines exceed the available width.
-- The most important caveat of this module is that wrapping depends
-- on knowing the width of each 'FlattenedValue', which is provided
-- by the 'fvWidth' function. But 'fvWidth' must return values that
-- are consistent with the how the inlines actually get rendered by
-- 'renderFlattenedValue'. This is because there are visual aspects to
-- how some inlines get rendered that are implicit, such as user or
-- channel sigils that get added at drawing time, that have an impact on
-- their visible width.
module Matterhorn.Draw.RichText.Wrap
  ( WrappedLine
  , doLineWrapping
  , breakText
  )
where

import           Prelude ()
import           Matterhorn.Prelude

import qualified Brick as B
import           Control.Monad.State
import qualified Data.Sequence as Seq
import           Data.Sequence ( ViewL(..)
                               , (|>)
                               )
import qualified Data.Text as T

import           Matterhorn.Constants ( normalChannelSigil, userSigil )
import           Matterhorn.Draw.RichText.Flatten
import           Matterhorn.Constants ( editMarking )


type WrappedLine a = Seq (FlattenedValue a)

data WrapState a =
    WrapState { wrapCompletedLines :: Seq (WrappedLine a)
              -- ^ The completed lines so far
              , wrapCurLine :: (WrappedLine a)
              -- ^ The current line we are accumulating
              , wrapCurCol :: Int
              -- ^ The width of wrapCurLine, in columns
              , wrapWidth :: Int
              -- ^ The maximum allowable width
              }

type WrapM a b = State (WrapState b) a

-- | Push a flattened value onto the current line if possible, or add a
-- line break and add the inline value to a new line if it would cause
-- the current line width to exceed the maximum.
pushValue :: FlattenedValue a -> WrapM () a
pushValue (SingleInline fi) | FText t <- fiValue fi = pushText fi t
pushValue i = pushWhole i

-- | Push a text run, breaking it where needed. Text between spaces
-- arrives as one run, so a Chinese sentence (no spaces) is one run that
-- may be wider than the line; it is broken between CJK characters. A
-- run that is wider than a whole line and has no such break point (a
-- long URL) is split at the line width rather than running off screen.
pushText :: FlattenedInline a -> Text -> WrapM () a
pushText fi t = do
    maxWidth <- gets wrapWidth
    curWidth <- gets wrapCurCol
    let remaining = maxWidth - curWidth
        piece s = SingleInline fi { fiValue = FText s }
    if B.textWidth t <= remaining
    then pushWhole (piece t)
    else case breakText remaining t of
        Just (a, b) -> pushWhole (piece a) >> pushLine >> pushText fi b
        Nothing
            | curWidth > 0 -> pushLine >> pushText fi t
            | otherwise -> case hardSplit maxWidth t of
                (a, b) | not (T.null a), not (T.null b) ->
                    pushWhole (piece a) >> pushLine >> pushText fi b
                _ -> pushWhole (piece t)

-- | The longest prefix of the text that fits the width and ends at a
-- legal break point: next to a wide (CJK) character, but never before
-- closing punctuation or after opening punctuation.
breakText :: Int -> Text -> Maybe (Text, Text)
breakText width t = go 0 0 Nothing (T.unpack t)
    where
        go _ _ best [] = finish best
        go idx used best (c:rest)
            | used + cw > width = finish best
            | otherwise =
                let best' = case rest of
                        (n:_) | legalBreak c n -> Just (idx + 1)
                        _ -> best
                in go (idx + 1) (used + cw) best' rest
            where cw = B.textWidth (T.singleton c)
        finish = fmap (`T.splitAt` t)
        legalBreak a b = (wide a || wide b) && not (noLineStart b) && not (noLineEnd a)
        wide c = B.textWidth (T.singleton c) > 1
        noLineStart c = c `elem` (",.;:!?)]}%，。、；：！？）」』】》〉”’…·～" :: String)
        noLineEnd c = c `elem` ("([{（「『【《〈“‘" :: String)

-- | Split at the last character that fits the width.
hardSplit :: Int -> Text -> (Text, Text)
hardSplit width t = T.splitAt (go 0 0 (T.unpack t)) t
    where
        go n _ [] = n
        go n used (c:rest)
            | used + cw > width = n
            | otherwise = go (n + 1) (used + cw) rest
            where cw = B.textWidth (T.singleton c)

pushWhole :: FlattenedValue a -> WrapM () a
pushWhole i = do
    let iw = fvWidth i
        pushThisInline =
            modify $ \st -> st { wrapCurLine = wrapCurLine st |> i
                               , wrapCurCol = wrapCurCol st + iw
                               }
    maxWidth <- gets wrapWidth
    curWidth <- gets wrapCurCol
    let remaining = maxWidth - curWidth

    when (iw > remaining) pushLine

    pushThisInline

-- | Insert a new line break by moving the current accumulating line
-- onto the completed lines list and resetting it to empty.
pushLine :: WrapM () a
pushLine = do
    let trimLeadingWhitespace s =
            case Seq.viewl s of
                SingleInline i :< t | fiValue i == FSpace -> trimLeadingWhitespace t
                _ -> s

    modify $ \st ->
        st { wrapCurLine = mempty
           , wrapCompletedLines = wrapCompletedLines st |> trimLeadingWhitespace (wrapCurLine st)
           , wrapCurCol = 0
           }

-- | Given a maximum width and an inline sequence, produce a sequence of
-- lines wrapped at the specified column. Text runs are broken between
-- CJK characters, and runs wider than a whole line are split, so lines
-- only exceed the width for single non-text values (e.g. a long
-- username or emoji name).
doLineWrapping :: Int -> Seq (FlattenedValue a) -> Seq (WrappedLine a)
doLineWrapping maxCols i =
    result
    where
        result = wrapCompletedLines $ execState (mapM_ pushValue i >> pushLine) initialState
        initialState = WrapState { wrapCurLine = mempty
                                 , wrapCompletedLines = mempty
                                 , wrapCurCol = 0
                                 , wrapWidth = maxCols
                                 }

-- The widths returned by this function must match the content widths
-- rendered by renderFlattenedValue.
fvWidth :: FlattenedValue a -> Int
fvWidth (SingleInline fi) = fiWidth fi
fvWidth (NonBreaking rs) = sum $ (sum . fmap fvWidth) <$> rs

-- The widths returned by this function must match the content widths
-- rendered by renderFlattenedValue.
fiWidth :: FlattenedInline a -> Int
fiWidth fi =
    case fiValue fi of
        FText t                      -> B.textWidth t
        FSpace                       -> 1
        FUser t                      -> T.length userSigil + B.textWidth t
        FChannel t                   -> T.length normalChannelSigil + B.textWidth t
        FEmoji t                     -> B.textWidth t + 2
        FEditSentinel _              -> B.textWidth editMarking
