{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module MegaparsecHighlighter
  ( megaparsecHighlighter,
  )
where

import Control.Applicative ((<|>))
import Control.Monad (guard, void)
import Data.Char (isDigit)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Void (Void)
import GHC.SyntaxHighlighter (Token (..), tokenizeHaskell)
import Lucid qualified as L
import Text.MMark.Render (Block (..), RenderExtension)
import Text.MMark.Render qualified as Render
import Text.Megaparsec qualified as M
import Text.Megaparsec.Char qualified as M

-- | Highlight code blocks with the info string @megaparsec@: GHCi sessions
-- whose input and printed values are Haskell and whose parse errors are
-- printed by @errorBundlePretty@, which are marked up by their parts.
megaparsecHighlighter :: RenderExtension
megaparsecHighlighter = Render.blockRender $ \old block ->
  case block of
    CodeBlock _ (Just "megaparsec") txt -> do
      L.div_ [L.class_ "source-code"]
        . L.pre_
        . L.code_ [L.class_ "language-megaparsec"]
        $ session (T.lines txt)
      "\n"
    other -> old other

-- | Render the lines of a session.
session :: [Text] -> L.Html ()
session = \case
  [] -> pure ()
  l : ls
    | Just input <- T.stripPrefix prompt l -> do
        line (span_ "mp-prompt" (L.toHtml prompt) >> haskell input)
        session ls
    | isPosition l -> do
        let (report, rest) = break endsReport ls
        parseError l report
        session rest
    | otherwise -> line (haskell l) >> session ls
  where
    prompt = "λ> "
    endsReport l = T.null l || prompt `T.isPrefixOf` l || isPosition l

-- | Whether a line is the position that a parse error starts with, such as
-- @1:4:@ or @file.txt:1:4:@.
isPosition :: Text -> Bool
isPosition l = case reverse (T.splitOn ":" l) of
  "" : c : r : _ -> isNumber c && isNumber r
  _ -> False
  where
    isNumber t = not (T.null t) && T.all isDigit t

-- | Render a parse error given its position and the lines after it.
parseError :: Text -> [Text] -> L.Html ()
parseError pos ls = do
  line (span_ "mp-position" (L.toHtml pos))
  case ls of
    g : s : p : rest | Just e <- excerpt g s p -> e >> messages rest
    _ -> messages ls
  where
    messages = mapM_ (line . message)

-- | Render the gutter, the line of input, and the pointer under it, if
-- the given lines are those.
excerpt :: Text -> Text -> Text -> Maybe (L.Html ())
excerpt g s p = do
  padding <- T.stripSuffix "|" g
  guard (not (T.null padding) && T.all (== ' ') padding)
  let (n, s') = T.splitAt (T.length padding - 1) s
  guard (not (T.null n) && T.all isDigit n)
  sline <- T.stripPrefix " | " s'
  (shift, pointer) <- T.breakOn "^" <$> T.stripPrefix (padding <> "| ") p
  guard (T.all (== ' ') shift && not (T.null pointer))
  guard (T.all (== '^') pointer)
  let (before, rest) = T.splitAt (T.length shift) sline
      (marked, after) = T.splitAt (T.length pointer) rest
  pure $ do
    line (span_ "mp-gutter" (L.toHtml g))
    line $ do
      span_ "mp-gutter" (L.toHtml (n <> " |"))
      " "
      if sline == "<empty line>"
        then span_ "mp-empty" (L.toHtml sline)
        else do
          L.toHtml before
          span_ "mp-mark" (L.toHtml marked)
          L.toHtml after
    line $ do
      span_ "mp-gutter" (L.toHtml (padding <> "|"))
      L.toHtml (" " <> shift)
      span_ "mp-pointer" (L.toHtml pointer)

-- | Render a line of the message of a parse error.
message :: Text -> L.Html ()
message l
  | Just xs <- T.stripPrefix "unexpected " l =
      items "unexpected" "mp-unexpected" xs
  | Just xs <- T.stripPrefix "expecting " l =
      items "expecting" "mp-expected" xs
  | otherwise = span_ "mp-fancy" (L.toHtml l)
  where
    items key cls xs = do
      span_ "mp-key" key
      " "
      case M.parseMaybe itemList xs of
        Nothing -> span_ cls (L.toHtml xs)
        Just pieces -> flip mapM_ pieces $ \case
          Separator t -> span_ "mp-sep" (L.toHtml t)
          Literal t -> span_ cls (L.toHtml t)
          Description t -> span_ (cls <> " mp-desc") (L.toHtml t)

type Parser = M.Parsec Void Text

-- | A piece of a list of items of a parse error.
data Piece
  = -- | Tokens as they are shown
    Literal Text
  | -- | A label, end of input, or indentation
    Description Text
  | -- | What separates two items
    Separator Text

-- | Parse a list of items as @orList@ in "Text.Megaparsec.Error" writes it.
itemList :: Parser [Piece]
itemList = do
  x <- item
  xs <- M.many ((\s i -> [s, i]) <$> separator <*> item)
  pure (x : concat xs)

-- | Parse an item.
item :: Parser Piece
item =
  M.choice
    [ Literal <$> quoted '\'' (void M.anySingle),
      Literal <$> quoted '"' (void (M.takeWhileP Nothing (/= '"'))),
      Description . fst <$> M.try (M.match indentation),
      Description . T.pack <$> M.someTill M.anySingle end
    ]
  where
    quoted q x = M.try (fst <$> M.match (M.char q *> x <* M.char q <* end))
    end = M.lookAhead (void separator <|> M.eof)

-- | Parse the item that stands for all the expected indentations, which is
-- a list of its own.
indentation :: Parser ()
indentation = do
  void (M.string "indentation ")
  bound <|> M.string "equal to " *> level *> M.skipMany (M.try next)
  where
    next = separator *> level
    level = number <|> bound
    bound = (M.string "greater than " <|> M.string "at least ") *> number
    number = void (M.takeWhile1P Nothing isDigit)

-- | Parse what separates two items.
separator :: Parser Piece
separator = Separator <$> M.choice (M.string <$> [", or ", ", ", " or "])

-- | Highlight a line as Haskell, unless it does not lex.
haskell :: Text -> L.Html ()
haskell t = maybe (L.toHtml t) (mapM_ token) (tokenizeHaskell t)
  where
    token (tok, s) = case tokenClass tok of
      "" -> L.toHtml s
      c -> span_ c (L.toHtml s)

-- | The class that @ghcSyntaxHighlighter@ gives to a token.
tokenClass :: Token -> Text
tokenClass = \case
  KeywordTok -> "kw"
  PragmaTok -> "pr"
  SymbolTok -> "sy"
  VariableTok -> "va"
  ConstructorTok -> "cr"
  OperatorTok -> "op"
  CharTok -> "ch"
  StringTok -> "st"
  IntegerTok -> "it"
  RationalTok -> "ra"
  CommentTok -> "co"
  SpaceTok -> ""
  OtherTok -> "ot"

span_ :: Text -> L.Html () -> L.Html ()
span_ c = L.span_ [L.class_ c]

line :: L.Html () -> L.Html ()
line h = h >> "\n"
