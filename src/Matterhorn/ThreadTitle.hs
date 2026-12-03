module Matterhorn.ThreadTitle
  ( threadTitle
  )
where

import           Prelude ()
import           Matterhorn.Prelude

import qualified Data.Text as T

-- | Extract the plugin's title and optional subtitle from a root post.
threadTitle :: Text -> (Text, Text)
threadTitle message =
    case lines' of
        [] -> ("", "")
        first : rest ->
            case boldLine first of
                Nothing -> (truncateLine first, "")
                Just title -> (title, subtitle rest)
    where
        lines' = filter (not . T.null) $ map T.strip $ T.lines message
        subtitle (line : _) = maybe "" id $ boldLine line
        subtitle [] = ""
        truncateLine line
            | T.length line > 60 = T.take 60 line <> "…"
            | otherwise = line

        boldLine line = do
            body <- T.stripPrefix "**" line >>= T.stripSuffix "**"
            if T.null body
                then Nothing
                else let content = T.strip body
                     in Just $ case T.stripPrefix "📌" content of
                         Just rest | not (T.null (T.strip rest)) -> T.strip rest
                         _ -> content
