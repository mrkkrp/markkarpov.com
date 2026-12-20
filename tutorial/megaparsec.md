---
title: Megaparsec tutorial
desc: A comprehensive tutorial for the Megaparsec parser combinator library.
date:
  published: February 23, 2019
  updated: December 27, 2026
---

[Japanese translation][japanese], [Chinese translation][chinese].

```toc
```

Haskell is an excellent language to write parsers in, so let's start by
taking a look at the numerous libraries in the Haskell ecosystem that solve
this problem, and note the various trade-offs they make:

* [`parsec`][parsec] has been the “default” parsing library in Haskell for a
  long time. The library is said to be focused on the quality of its error
  messages. It does not, however, have good test coverage, and is currently
  in maintenance mode.
* [`attoparsec`][attoparsec] is a robust, fast parsing library with a focus on
  performance. It is the only library on this list that has full support for
  incremental parsing. Its downsides are the poor quality of its error
  messages, its inability to be used as a monad transformer, and the limited
  set of types that can be used as an input stream.
* [`trifecta`][trifecta] features good error messages but is
  under-documented and hard to figure out. It can parse `String` and
  `ByteString` out-of-the-box, but not `Text`.
* [`flatparse`][flatparse] is a newer library built for raw speed, often
  approaching the performance of hand-written parsers. It achieves this by
  giving up some conveniences: it works only with strict `ByteString`, does
  not support incremental input, and leans on Template Haskell for efficient
  matching of literals and character classes. A good choice when performance
  is the overriding concern.
* [`Earley`][earley] takes a different approach altogether. Instead of parser
  combinators with limited lookahead, it implements Earley's algorithm for
  general context-free grammars. This means it can handle left-recursive and
  ambiguous grammars—returning all possible parses when there is more than
  one—which conventional parser combinators cannot do. That generality comes
  at a price, though: it is typically slower, its error messages are less
  refined, and it does not offer the fine-grained control over backtracking
  and failure that combinator libraries provide.
* [`megaparsec`][megaparsec] is a fork of `parsec` that has been actively
  developed in the last few years. It tries to strike a balance between
  speed, flexibility, and quality of parse errors. As an unofficial
  successor of `parsec`, it stays conventional and immediately familiar for
  users who have used that library or who have read `parsec` tutorials.

All of the above are combinator libraries (or, in the case of `Earley`, an
embedded grammar description) that live inside your Haskell program. A
different tradition is that of parser *generators*, which take a grammar
written in a separate file and generate Haskell code from it:
[`happy`][happy] is the classic parser generator and [`alex`][alex] its
companion lexer generator. These tools shine for large, formally specified
grammars.

It would be impractical to try to cover all these options, and so we will
focus on Megaparsec. More precisely, we are going to cover version 10,
which is the latest major version.

## `ParsecT` and `Parsec` monads

`ParsecT` is the main parser monad transformer and the central data type in
Megaparsec. `ParsecT e s m a` is parametrized like this:

* `e` is the type of the custom component of error messages. If we do not
  want anything custom (and for now we do not), we just use `Void` from the
  `Data.Void` module.
* `s` is the type of the input stream. Megaparsec works out of the box with
  `String`, `Seq Char`, strict and lazy `Text`, and strict and lazy
  `ByteString`s. It is also possible to work with custom input streams, such
  as streams of tokens from an external lexer (see
  `Text.Megaparsec.TokenStream`).
* `m` is the inner monad of the `ParsecT` monad transformer.
* `a` is the monadic value, the result of parsing.

Since most of the time `m` is nothing but `Identity`, the `Parsec` type
synonym is quite useful:

```haskell
type Parsec e s a = ParsecT e s Identity a
```

`Parsec` is simply the non-transformer version of `ParsecT`.

We can also draw an analogy between the monad transformers in Megaparsec
and the MTL monad transformers and classes. Indeed, there is also the
`MonadParsec` type class, which is similar in its purpose to type classes
such as `MonadState` and `MonadReader`. We will return to `MonadParsec`
[later](#the-monadparsec-type-class) and discuss it in more detail.

Speaking of type synonyms, the best way to start writing a parser with
Megaparsec is to define a custom type synonym for your parser. This is a
good idea for two reasons:

* It will be easier to add top-level signatures like `Parser Int`, where
  `Parser` is your parsing monad. Without the signatures, type variables
  like `e` will often be ambiguous—it is the flip side of the polymorphic
  API of the library.
* Working with concrete types that have all type variables fixed helps GHC
  optimize a lot better. GHC cannot do much in terms of optimization if your
  parsers stay polymorphic. Although the Megaparsec API is polymorphic,
  the end user is expected to stick to a concrete type of parsing monad,
  which in combination with inlining typically allows GHC to produce
  efficient non-polymorphic code.

Let's define a type synonym (typically called `Parser`) like this:

```haskell
type Parser = Parsec Void Text
--                   ^    ^
--                   |    |
-- Custom error component Type of input stream
```

Until we start dealing with custom parsing errors, assume this type whenever
you see `Parser` in this tutorial.

## Character and binary streams

It has been said that Megaparsec can work with six types of input stream
out of the box: `String`, `Seq Char`, strict and lazy `Text`, and strict and
lazy `ByteString`s. This is possible because the library makes these types
instances of the `Stream` type class, which abstracts the functionality that
every data type should support in order to be used as input to a
Megaparsec parser.

A simplified version of `Stream` could look like this:

```haskell
class Stream s where
  type Token  s :: Type
  type Tokens s :: Type
  take1_ :: s -> Maybe (Token s, s) -- aka uncons
  tokensToChunk :: [Token s] -> Tokens s
```

The real definition of `Stream` has more methods, but knowing about them is
not necessary for using the library. Methods such as `tokensToChunk`, whose
types mention `s` only through `Token` and `Tokens`, take the stream type as
a type application: `tokensToChunk @Text "foo"`.

Note that the type class has two type functions associated with it:

* `Token s` for a stream `s` is the type of a single token. Common examples
  are `Char` and `Word8`, although it may be something else for custom
  streams.
* `Tokens s` for a stream `s` is the type of a “chunk” of the stream. The
  concept of *chunk* was introduced only for performance reasons. Indeed, it
  is often possible to have a more efficient representation of part of a
  stream that is isomorphic to a list of tokens `[Token s]`. For example, an
  input stream of type `Text` has `Tokens s ~ Text`: a chunk of `Text` is
  just `Text`. Although the type equality `Tokens s ~ s` often holds, `Tokens
  s` and `s` may differ for custom streams, and so we separate these types in
  Megaparsec.

We can put all the default input streams into a single table like this:

| `s`                 | `Token s` | `Tokens s`          |
|---------------------|-----------|---------------------|
| `String`            | `Char`    | `String`            |
| `Seq Char`          | `Char`    | `Seq Char`          |
| strict `Text`       | `Char`    | strict `Text`       |
| lazy `Text`         | `Char`    | lazy `Text`         |
| strict `ByteString` | `Word8`   | strict `ByteString` |
| lazy `ByteString`   | `Word8`   | lazy `ByteString`   |

It is important to get used to the `Token` and `Tokens` type functions,
because they are ubiquitous in the types of the Megaparsec API.

You may have noticed that if we group all the default input streams by token
type, we get two groups:

* character streams, for which `Token s ~ Char`: `String`, `Seq Char`, and
  strict/lazy `Text`,
* binary streams, for which `Token s ~ Word8`: strict and lazy
  `ByteString`s.

It turns out that with Megaparsec it is not necessary to code the same
parsers for every type of input stream (this is the case, for example, with
the `attoparsec` library), but we still must have different code for
different token types:

* to get the common combinators for character streams, import the
  `Text.Megaparsec.Char` module;
* to get the same for binary streams, import `Text.Megaparsec.Byte`.

These modules contain two similar sets of helper parsers such as:

```haskell file=Text.Megaparsec.Char
newline :: (MonadParsec e s m, Token s ~ Char) => m (Token s)
eol     :: (MonadParsec e s m, Token s ~ Char) => m (Tokens s)
```

```haskell file=Text.Megaparsec.Byte
newline :: (MonadParsec e s m, Token s ~ Word8) => m (Token s)
eol     :: (MonadParsec e s m, Token s ~ Word8) => m (Tokens s)
```

Let's introduce a couple of primitives on which these modules are built, so
that we understand the tools we are going to use.

The first primitive is called `token`, and, correspondingly, it allows us to
parse a `Token s`:

```haskell
token :: MonadParsec e s m
  => (Token s -> Maybe a)
  -- ^ Matching function for the token to parse
  -> Set (ErrorItem 'Expected (Token s))
  -- ^ Expected items (in case of an error)
  -> m a
```

The first argument of `token` is the matching function for the token to
parse. If the function returns something in a `Just`, that value becomes the
result of parsing. `Nothing` indicates that the parser does not accept this
token, and so the primitive fails.

The second argument is a `Set` (from the `containers` package) that contains
all the expected `ErrorItem`s to be displayed to the user in case of failure.
The `'Expected` index of `ErrorItem` marks them as expected items, as
opposed to unexpected ones. We will explore the `ErrorItem` type in detail
when we discuss parse errors.

To better understand how `token` works, let's look at some definitions from
the `Text.Megaparsec` module, which contains, among other things, some
combinators that work with all types of input stream. `satisfy` is a fairly
common combinator: we give it a predicate that returns `True` for the tokens
we want to match, and it gives us a parser back:

```haskell
satisfy :: MonadParsec e s m
  => (Token s -> Bool)
  -- ^ Predicate to apply
  -> m (Token s)
satisfy f = token testToken Set.empty
  where
    testToken x = if f x then Just x else Nothing
```

The job of `testToken` is to turn the `f` function, which returns `Bool`,
into the function returning `Maybe (Token s)` that `token` expects. With
`satisfy`, we do not know the exact sequence of tokens that we expect to
match, so we pass `Set.empty` as the second argument.

`satisfy` should be understandable; let's see how it works. To play with a
parser, we need a helper function to run it. For testing in GHCi, Megaparsec
provides `parseTest`.

First, let's start GHCi and import some modules:

```megaparsec
λ> import Text.Megaparsec
λ> import Text.Megaparsec.Char
λ> import Data.Text (Text)
λ> import Data.Void
```

We add the `Parser` type synonym that we will use to resolve the ambiguity in
the types of the parsers:

```megaparsec
λ> type Parser = Parsec Void Text
```

We also need to enable the `OverloadedStrings` language extension so we can
use string literals as `Text` values:

```megaparsec
λ> :set -XOverloadedStrings

λ> parseTest (satisfy (== 'a') :: Parser Char) ""
1:1:
  |
1 | <empty line>
  | ^
unexpected end of input

λ> parseTest (satisfy (== 'a') :: Parser Char) "a"
'a'

λ> parseTest (satisfy (== 'a') :: Parser Char) "b"
1:1:
  |
1 | b
  | ^
unexpected 'b'

λ> parseTest (satisfy (> 'c') :: Parser Char) "a"
1:1:
  |
1 | a
  | ^
unexpected 'a'

λ> parseTest (satisfy (> 'c') :: Parser Char) "d"
'd'
```

*The `:: Parser Char` annotation is necessary because `satisfy` by itself is
polymorphic, so `parseTest` cannot know what to use in place of `e` and `s`
in `MonadParsec e s m` (`m` is assumed to be `Identity` with these helpers).
If we were working with a pre-existing parser that had a type signature, the
explicit clarification of the parser type would be unnecessary.*

That seems to work all right. The problem with `satisfy` is that it does not
say what is expected when it fails, because we cannot analyze the function
that the caller of `satisfy` provides. There are other combinators that are
less general but can generate more helpful error messages. For example, there
is `single` (with type-constrained synonyms called `char` in
`Text.Megaparsec.Byte` and `Text.Megaparsec.Char`), which matches a specific
token value:

```haskell
single :: MonadParsec e s m
  => Token s
  -- ^ Token to match
  -> m (Token s)
single t = token testToken expected
  where
    testToken x = if x == t then Just x else Nothing
    expected    = Set.singleton (Tokens (t:|[]))
```

The `Tokens` data constructor has nothing in common with the type function
`Tokens` that we discussed previously. In fact, `Tokens` is one of the
constructors of `ErrorItem`, and it is used to specify a concrete sequence of
tokens we expected to match.

```megaparsec
λ> parseTest (char 'a' :: Parser Char) "b"
1:1:
  |
1 | b
  | ^
unexpected 'b'
expecting 'a'

λ> parseTest (char 'a' :: Parser Char) "a"
'a'
```

We can now define `newline` from the table above:

```haskell
newline :: (MonadParsec e s m, Token s ~ Char) => m (Token s)
newline = single '\n'
```

The second primitive is called `tokens`, and it allows us to parse `Tokens
s`; that is, it can be used to match a fixed chunk of input:

```haskell
tokens :: MonadParsec e s m
  => (Tokens s -> Tokens s -> Bool)
  -- ^ Predicate to check equality of chunks
  -> Tokens s
  -- ^ Chunk of input to match against
  -> m (Tokens s)
```

There are also two parsers defined in terms of `tokens`:

```haskell file=Text.Megaparsec
chunk :: MonadParsec e s m
  => Tokens s
  -> m (Tokens s)
chunk = tokens (==)
```

```haskell file=Text.Megaparsec.Char
string' :: (MonadParsec e s m, Token s ~ Char)
  => Tokens s
  -> m (Tokens s)
string' = tokens ((==) `on` foldCase)
```

Both match fixed chunks of input: `chunk` (which has synonyms called
`string` in `Text.Megaparsec.Byte` and `Text.Megaparsec.Char`)
case-sensitively, and `string'` case-insensitively. Here `foldCase` maps
every character `c` of a chunk to `toLower (toUpper c)`, so that chunks that
differ only in case become equal, hence the `Token s ~ Char` constraint. Its
counterpart in `Text.Megaparsec.Byte` requires `Token s ~ Word8` and folds
the case of ASCII and Latin-1 letters.

Let's try to use the new combinators:

```megaparsec
λ> parseTest (string "foo" :: Parser Text) "foo"
"foo"

λ> parseTest (string "foo" :: Parser Text) "bar"
1:1:
  |
1 | bar
  | ^^^
unexpected "bar"
expecting "foo"

λ> parseTest (string' "foo" :: Parser Text) "FOO"
"FOO"

λ> parseTest (string' "foo" :: Parser Text) "FoO"
"FoO"

λ> parseTest (string' "foo" :: Parser Text) "FoZ"
1:1:
  |
1 | FoZ
  | ^^^
unexpected "FoZ"
expecting "foo"
```

Okay, we can match a single token and a chunk of input. The next step is to
learn how to combine these building blocks to write more interesting
parsers.

## Monadic and applicative syntax

The simplest way to combine parsers is to execute them in succession.
`ParsecT` and `Parsec` are monads, and monadic bind is exactly what we use
for sequencing our parsers:

```haskell
mySequence :: Parser (Char, Char, Char)
mySequence = do
  a <- char 'a'
  b <- char 'b'
  c <- char 'c'
  return (a, b, c)
```

We can run it to check that everything works as expected:

```megaparsec
λ> parseTest mySequence "abc"
('a','b','c')

λ> parseTest mySequence "bcd"
1:1:
  |
1 | bcd
  | ^
unexpected 'b'
expecting 'a'

λ> parseTest mySequence "adc"
1:2:
  |
1 | adc
  |  ^
unexpected 'd'
expecting 'b'
```

An alternative syntax for sequential execution is possible if we remember
that every monad is also an applicative functor, and so we can use
applicative syntax:

```haskell
mySequence :: Parser (Char, Char, Char)
mySequence =
  (,,) <$> char 'a'
       <*> char 'b'
       <*> char 'c'
```

The second version works just like the first. Which style to use is often a
matter of taste. Monadic style is arguably more verbose and sometimes
clearer, while applicative style is often more concise. That said, monadic
style is of course more powerful, because monads are more powerful than
applicative functors.

## Forcing consumption of input with `eof`

`Applicative` is often powerful enough to allow us to do quite interesting
things. Equipped with an associative operator that has an identity, we get a
monoid on applicative functors, expressed in Haskell via the `Alternative`
type class. The [`parser-combinators`][parser-combinators] package provides
quite a few abstract combinators built on the concepts of `Applicative` and
`Alternative`. The `Text.Megaparsec` module re-exports their versions for
monads from `Control.Monad.Combinators`, whose `many` and `some` clash with
the functions of the same names from `Control.Applicative`.

One of the most common combinators is called `many`. It allows us to run a
given parser *zero* or more times:

```haskell
λ> parseTest (many (char 'a') :: Parser [Char]) "aaa"
"aaa"

λ> parseTest (many (char 'a') :: Parser [Char]) "aabbb"
"aa"
```

The second result may be a bit surprising. The parser consumed the `a`s that
matched, but stopped after that. Well, we did not say what we want to do
after `many (char 'a')`!

Most of the time we actually want to force the parser to consume the entire
input and report parse errors, instead of being shy and stopping silently.
This is done by demanding that we reach the end of input. Happily, although
the end of input is nothing but a concept, there is a primitive called `eof
:: MonadParsec e s m => m ()` that never consumes anything and only succeeds
at the end of input. Let's add it to our parser and try again:

```megaparsec
λ> parseTest (many (char 'a') <* eof :: Parser [Char]) "aabbb"
1:3:
  |
1 | aabbb
  |   ^
unexpected 'b'
expecting 'a' or end of input
```

We did not say anything about `b`s in our parser, and they are certainly
unexpected.

## Working with alternatives

From now on we will be developing a real, useful parser that can parse URIs
of the following form:

```
scheme:[//[user:password@]host[:port]][/]path[?query][#fragment]
```

We should remember that the things in square brackets `[]` are optional; they
may or may not appear in a valid URI. `[]` may even be nested to express a
possibility inside another possibility. We will handle all of this
[1](footnote:1).

Let's start with `scheme`. We will accept only schemes that are known to us,
namely `data`, `file`, `ftp`, `http`, `https`, `irc`, and `mailto`.

To match a fixed sequence of characters we use `string`. To express a
choice, we use the `(<|>)` method from the `Alternative` type class. So we
can write:

```haskell
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards   #-}

module Main (main) where

import Control.Applicative hiding (many, some)
import Control.Monad
import Data.Text (Text)
import Data.Void
import Text.Megaparsec hiding (State)
import Text.Megaparsec.Char
import qualified Data.Text as T
import qualified Text.Megaparsec.Char.Lexer as L

type Parser = Parsec Void Text

pScheme :: Parser Text
pScheme = string "data"
  <|> string "file"
  <|> string "ftp"
  <|> string "http"
  <|> string "https"
  <|> string "irc"
  <|> string "mailto"
```

Let's try it:

```megaparsec
λ> parseTest pScheme ""
1:1:
  |
1 | <empty line>
  | ^
unexpected end of input
expecting "data", "file", "ftp", "http", "https", "irc", or "mailto"

λ> parseTest pScheme "dat"
1:1:
  |
1 | dat
  | ^^^
unexpected "dat"
expecting "data", "file", "ftp", "http", "https", "irc", or "mailto"

λ> parseTest pScheme "file"
"file"

λ> parseTest pScheme "irc"
"irc"
```

Looks good, but the definition of `pScheme` is a bit repetitive. There is a
way to write `pScheme` using the `choice` combinator:

```haskell
pScheme :: Parser Text
pScheme = choice
  [ string "data"
  , string "file"
  , string "ftp"
  , string "http"
  , string "https"
  , string "irc"
  , string "mailto" ]
```

*`choice` is just a synonym for `asum`—an operation that folds a list,
putting `(<|>)` between its elements—so the two definitions of `pScheme` are
actually the same, although the one that uses `choice` may look a bit
nicer.*

After the scheme, there should be a colon `:`. Recall that to require one
thing to follow another, we use monadic bind or `do` notation:

```haskell
data Uri = Uri
  { uriScheme :: Text
  } deriving (Eq, Show)

pUri :: Parser Uri
pUri = do
  r <- pScheme
  _ <- char ':'
  return (Uri r)
```

If we try to run `pUri`, we will see that it requires `:` to follow the
scheme name now:

```megaparsec
λ> parseTest pUri "irc"
1:4:
  |
1 | irc
  |    ^
unexpected end of input
expecting ':'

λ> parseTest pUri "irc:"
Uri {uriScheme = "irc"}
```

We are not done with parsing the scheme, though. A good Haskell programmer
tries to define types in such a way that incorrect data cannot be
represented. Not every `Text` value is a valid scheme. Let's define a data
type to represent schemes and make our `pScheme` parser return a value of
that type:

```haskell
data Scheme
  = SchemeData
  | SchemeFile
  | SchemeFtp
  | SchemeHttp
  | SchemeHttps
  | SchemeIrc
  | SchemeMailto
  deriving (Eq, Show)

pScheme :: Parser Scheme
pScheme = choice
  [ SchemeData   <$ string "data"
  , SchemeFile   <$ string "file"
  , SchemeFtp    <$ string "ftp"
  , SchemeHttp   <$ string "http"
  , SchemeHttps  <$ string "https"
  , SchemeIrc    <$ string "irc"
  , SchemeMailto <$ string "mailto" ]

data Uri = Uri
  { uriScheme :: Scheme
  } deriving (Eq, Show)
```

*The `(<$)` operator just puts the value on its left-hand side into a
functorial context, replacing whatever is there at the moment. `a <$ f` is
the same as `const a <$> f`, but can be more efficient for some functors.*

Let's continue playing with our parser:

```megaparsec
λ> parseTest pUri "https:"
1:5:
  |
1 | https:
  |     ^
unexpected 's'
expecting ':'
```

Hmm, `https` should be a valid scheme. Can you figure out what went wrong?
The parser tries the alternatives one by one, and `http` matches, so it does
not go further to try `https`. The solution is to put the `SchemeHttps <$
string "https"` line before the `SchemeHttp <$ string "http"` line.
Remember: *with alternatives, order matters!*

Now `pUri` works correctly:

```megaparsec
λ> parseTest pUri "http:"
Uri {uriScheme = SchemeHttp}

λ> parseTest pUri "https:"
Uri {uriScheme = SchemeHttps}

λ> parseTest pUri "mailto:"
Uri {uriScheme = SchemeMailto}

λ> parseTest pUri "foo:"
1:1:
  |
1 | foo:
  | ^^^^
unexpected "foo:"
expecting "data", "file", "ftp", "http", "https", "irc", or "mailto"
```

## Controlling backtracking with `try`

The next part to handle is `[//[user:password@]host[:port]]`—the authority.
Here we have nested optional parts, so let us update the `Uri` type to
reflect this:

```haskell
data Uri = Uri
  { uriScheme    :: Scheme
  , uriAuthority :: Maybe Authority
  } deriving (Eq, Show)

data Authority = Authority
  { authUser :: Maybe (Text, Text) -- (user, password)
  , authHost :: Text
  , authPort :: Maybe Int
  } deriving (Eq, Show)
```

Now we need to discuss an important concept called *backtracking*.
Backtracking is a way to travel back in time, “un-consuming” input in the
process. This matters primarily with branching. Here is an example:

```haskell
alternatives :: Parser (Char, Char)
alternatives = foo <|> bar
  where
    foo = (,) <$> char 'a' <*> char 'b'
    bar = (,) <$> char 'a' <*> char 'c'
```

Looks reasonable, let's try it:

```megaparsec
λ> parseTest alternatives "ab"
('a','b')

λ> parseTest alternatives "ac"
1:2:
  |
1 | ac
  |  ^
unexpected 'c'
expecting 'b'
```

What happens here is that the `char 'a'` part of `foo` (which is tried first)
succeeded and consumed an `a` from the input stream. `char 'b'` then failed
to match against `'c'`, and so we ended up with this error. An important
detail here is that `(<|>)` did not even try `bar`, because `foo` had
consumed some input!

This is done for performance reasons, and because it would make no sense to
run `bar`, feeding it the leftovers of `foo`, anyway. `bar` wants to be run
from the same point in the input stream as `foo`. Megaparsec does not go
back automatically, unlike, for example, `attoparsec`, so we must use a
primitive called `try` to express our wish to backtrack explicitly. `try p`
makes it so that if `p` fails after consuming input, `try p` fails as if no
input had been consumed (in fact, it backtracks the entire parser state). This
allows `(<|>)` to try its right-hand alternative:

```haskell
alternatives :: Parser (Char, Char)
alternatives = try foo <|> bar
  where
    foo = (,) <$> char 'a' <*> char 'b'
    bar = (,) <$> char 'a' <*> char 'c'
```

```haskell
λ> parseTest alternatives "ac"
('a','c')
```

All primitives that actually consume input (there are also primitives that
alter the behavior of existing parsers, such as `try` itself) are “atomic” in
terms of input consumption. This means that if they fail, they backtrack
automatically, so there is no way they can consume some input and then fail
halfway through. This is why `pScheme`, with its list of alternatives, works:
`string` is defined on top of `tokens`, and `tokens` is a primitive. We
either match the entire string with `string`, or we fail without consuming
any input at all.

Back to parsing URIs: `(<|>)` can be used to build a handy combinator called
`optional`:

```haskell
optional :: Alternative f => f a -> f (Maybe a)
optional p = (Just <$> p) <|> pure Nothing
```

If `p` in `optional p` matches, we get its result in a `Just`; otherwise
`Nothing` is returned. Just what we want! There is no need to define
`optional`—`Text.Megaparsec` re-exports this combinator for us. We can now
use it in `pUri`:

```haskell
pUri :: Parser Uri
pUri = do
  uriScheme <- pScheme
  void (char ':')
  uriAuthority <- optional . try $ do            -- (1)
    void (string "//")
    authUser <- optional . try $ do              -- (2)
      user <- T.pack <$> some alphaNumChar       -- (3)
      void (char ':')
      password <- T.pack <$> some alphaNumChar
      void (char '@')
      return (user, password)
    authHost <- T.pack <$> some (alphaNumChar <|> char '.')
    authPort <- optional (char ':' *> L.decimal) -- (4)
    return Authority {..}                        -- (5)
  return Uri {..}                                -- (6)
```

*I took the liberty of accepting any alphanumeric sequence of characters as
username and password, and made similarly arbitrary simplifications in the
format of the host.*

Some important points here:

* In (1) and (2) we need to wrap the argument of `optional` with `try`,
  because it is a composite parser, not a primitive.
* (3) `some` is just like `many`, but demands that its argument parser match
  at least once: `some p = (:) <$> p <*> many p`.
* (4) Do not use `try` unless necessary! Here, if `char ':'` succeeds (and,
  being built on top of `token`, it does not itself need a `try`), we know
  for sure that a port must follow it, so we just demand a decimal number
  with `L.decimal`. After matching `:`, we are committed and do not need a way
  to go back.
* In (5) and (6) we assemble the `Authority` and `Uri` values using the
  `RecordWildCards` language extension.
* `void :: Functor f => f a -> f ()` is used to explicitly discard the result
  of parsing; without it we would get warnings about unused values from GHC.

Play with `pUri` in GHCi and see for yourself that it works:

```megaparsec
λ> parseTest (pUri <* eof) "https://mark:secret@example.com"
Uri
  { uriScheme = SchemeHttps
  , uriAuthority = Just (Authority
    { authUser = Just ("mark","secret")
    , authHost = "example.com"
    , authPort = Nothing } ) }

λ> parseTest (pUri <* eof) "https://mark:secret@example.com:123"
Uri
  { uriScheme = SchemeHttps
  , uriAuthority = Just (Authority
    { authUser = Just ("mark","secret")
    , authHost = "example.com"
    , authPort = Just 123 } ) }

λ> parseTest (pUri <* eof) "https://example.com:123"
Uri
  { uriScheme = SchemeHttps
  , uriAuthority = Just (Authority
    { authUser = Nothing
    , authHost = "example.com"
    , authPort = Just 123 } ) }

λ> parseTest (pUri <* eof) "https://mark@example.com:123"
1:13:
  |
1 | https://mark@example.com:123
  |             ^
unexpected '@'
expecting '.', ':', alphanumeric character, or end of input
```

## Debugging parsers

However, you may find that there is a problem:

```megaparsec
λ> parseTest (pUri <* eof) "https://mark:@example.com"
1:7:
  |
1 | https://mark:@example.com
  |       ^
unexpected '/'
expecting end of input
```

The parse error could be better! What to do? The easiest way to figure out
what is going on is to use the built-in `dbg` helper from the
`Text.Megaparsec.Debug` module:

```haskell
dbg :: (MonadParsecDbg e s m, Show a)
  => String            -- ^ Debugging label
  -> m a               -- ^ Parser to debug
  -> m a               -- ^ Parser that prints debugging messages
```

`MonadParsecDbg` is the type class of parser monads that support debugging;
`ParsecT` (and thus `Parsec`) is an instance. Its whole reason for existing is
to make `dbg` work through transformer stacks: whenever you wrap `ParsecT` in
an MTL transformer such as `StateT` or `ReaderT`, there is a corresponding
`MonadParsecDbg` instance that lifts `dbg` through that layer, so you can debug
parsers no matter how the stack is assembled. If the parser's result type is
not an instance of `Show`, there is also `dbg'`, which works exactly like
`dbg` but does not print the parsed value.

Let's use it in `pUri`:

```haskell
pUri :: Parser Uri
pUri = do
  uriScheme <- dbg "scheme" pScheme
  void (char ':')
  uriAuthority <- dbg "auth" . optional . try $ do
    void (string "//")
    authUser <- dbg "user" . optional . try $ do
      user <- T.pack <$> some alphaNumChar
      void (char ':')
      password <- T.pack <$> some alphaNumChar
      void (char '@')
      return (user, password)
    authHost <- T.pack <$> dbg "host" (some (alphaNumChar <|> char '.'))
    authPort <- dbg "port" $ optional (char ':' *> L.decimal)
    return Authority {..}
  return Uri {..}
```

Then let's try running `pUri` on that unfortunate input again:

```megaparsec
λ> parseTest (pUri <* eof) "https://mark:@example.com"
scheme> IN: "https://mark:@example.com"
scheme> MATCH (COK): "https"
scheme> VALUE: SchemeHttps
scheme> HINTS: []

user> IN: "mark:@example.com"
user> MATCH (EOK): <EMPTY>
user> VALUE: Nothing
user> HINTS: []

host> IN: "mark:@example.com"
host> MATCH (COK): "mark"
host> VALUE: "mark"
host> HINTS: ['.',alphanumeric character]

port> IN: ":@example.com"
port> MATCH (CERR): ':'
port> ERROR:
port> offset=13:
port> unexpected '@'
port> expecting integer

auth> IN: "//mark:@example.com"
auth> MATCH (EOK): <EMPTY>
auth> VALUE: Nothing
auth> HINTS: []

1:7:
  |
1 | https://mark:@example.com
  |       ^
unexpected '/'
expecting end of input
```

We can now see exactly what is going on inside Megaparsec:

* `scheme` matches successfully.
* `user` fails: although there is a username, `mark`, there is no password
  after the colon `:` (we demand that the password not be empty here). We
  fail and, thanks to `try`, backtrack.
* `host` starts from the same point as `user` and now tries to interpret the
  input as a hostname. We can see that it succeeds and returns `mark` as the
  hostname.
* There may be a port number after the host, so `port` gets its chance now.
  It sees `:`, but there is no integer after it, so `port` fails as well.
* The whole `auth` parser thus fails (`port` is inside `auth`, and it has
  failed).
* The `auth` parser returns `Nothing` because it could not parse anything.
  Now `eof` demands that we have reached the end of input, but that is not the
  case, so we get the final error message.

The `HINTS` line shows, for a parser that succeeds, the items it would
also have accepted at the position where it stopped: `host` would have
taken more alphanumeric characters or dots. Should parsing fail at that
same position, these items are added to the expected items of the
error—this is where `'.'` and `alphanumeric character` came from in the
error message at the end of the previous section.

How do we fix our parser? This is an example of a situation where wrapping
large portions of code in `try` may make parse errors worse. Let us take
another look at the syntax we want to parse:

```
scheme:[//[user:password@]host[:port]][/]path[?query][#fragment]
```

What are we looking for? Something that would allow us to commit to a certain
branch of parsing—just like with the port, where seeing the colon `:` tells
us that a port number must follow. If you look carefully, you will see that
the double slash `//` is the sign that our URI has an authority part. Since
we match `//` with an “atomic” parser (`string`), matching on it backtracks
automatically, and once we have matched `//`, we can safely demand the
authority part. Let us remove the first `try` from `pUri`:

```haskell
pUri :: Parser Uri
pUri = do
  uriScheme <- pScheme
  void (char ':')
  uriAuthority <- optional $ do -- removed 'try' on this line
    void (string "//")
    authUser <- optional . try $ do
      user <- T.pack <$> some alphaNumChar
      void (char ':')
      password <- T.pack <$> some alphaNumChar
      void (char '@')
      return (user, password)
    authHost <- T.pack <$> some (alphaNumChar <|> char '.')
    authPort <- optional (char ':' *> L.decimal)
    return Authority {..}
  return Uri {..}
```

Now we get a nicer parse error:

```megaparsec
λ> parseTest (pUri <* eof) "https://mark:@example.com"
1:14:
  |
1 | https://mark:@example.com
  |              ^
unexpected '@'
expecting integer
```

It is still a bit misleading, but, well, that is a tricky example I have
picked—lots of `optional`s.

## Labeling and hiding things

Sometimes the list of expected items can get rather long. Remember what we
get when we try to use an unrecognized scheme?

```megaparsec
λ> parseTest (pUri <* eof) "foo://example.com"
1:1:
  |
1 | foo://example.com
  | ^^^^^^
unexpected "foo://"
expecting "data", "file", "ftp", "http", "https", "irc", or "mailto"
```

Megaparsec provides a way to override expected items with something
custom, typically called a *label*. This is done with the help of the
`label` primitive (which has a synonym in the form of the `(<?>)` operator):

```haskell
pUri :: Parser Uri
pUri = do
  uriScheme <- pScheme <?> "valid scheme"
  -- the rest stays the same
```

```megaparsec
λ> parseTest (pUri <* eof) "foo://example.com"
1:1:
  |
1 | foo://example.com
  | ^^^^^^
unexpected "foo://"
expecting valid scheme
```

We can go on and add more labels to make error messages more
human-readable:

```haskell
pUri :: Parser Uri
pUri = do
  uriScheme <- pScheme <?> "valid scheme"
  void (char ':')
  uriAuthority <- optional $ do
    void (string "//")
    authUser <- optional . try $ do
      user <- T.pack <$> some alphaNumChar <?> "username"
      void (char ':')
      password <- T.pack <$> some alphaNumChar <?> "password"
      void (char '@')
      return (user, password)
    authHost <- T.pack <$> some (alphaNumChar <|> char '.') <?> "hostname"
    authPort <- optional (char ':' *> label "port number" L.decimal)
    return Authority {..}
  return Uri {..}
```

For example:

```megaparsec
λ> parseTest (pUri <* eof) "https://mark:@example.com"
1:14:
  |
1 | https://mark:@example.com
  |              ^
unexpected '@'
expecting port number
```

Another primitive is called `hidden`. If `label` renames things, `hidden`
just removes them altogether. Compare:

```megaparsec
λ> parseTest (many (char 'a') >> many (char 'b') >> eof :: Parser ()) "d"
1:1:
  |
1 | d
  | ^
unexpected 'd'
expecting 'a', 'b', or end of input

λ> parseTest (many (char 'a') >> hidden (many (char 'b')) >> eof :: Parser ()) "d"
1:1:
  |
1 | d
  | ^
unexpected 'd'
expecting 'a' or end of input
```

`hidden` is useful when it is desirable to make error messages less noisy.
For example, when parsing a programming language it is a good idea to drop
“expecting white space” messages, because there can usually be white space
after each token anyway.

*EXERCISE: Now that all the necessary tools have been explained, finishing the
`pUri` parser is left as an exercise for the reader.*

## Running a parser

We explored in detail how to construct parsers, but we haven't looked at the
functions that allow us to run them, except for `parseTest`.

Traditionally, the “default” function for running a parser from your program
has been `parse`. But `parse` is actually a synonym for `runParser`:

```haskell
runParser :: Stream s
  => Parsec e s a -- ^ Parser to run
  -> String     -- ^ Name of source file
  -> s          -- ^ Input for parser
  -> Either (ParseErrorBundle s e) a
```

The second argument is just a file name that will be included in the
generated parse errors; Megaparsec is not going to read anything from that
file, because the actual input comes as the third argument of the function.

`runParser` allows us to run the `Parsec` monad which, as we already know, is
the non-transformer version of `ParsecT`:

```haskell
type Parsec e s = ParsecT e s Identity
```

`runParser` has three siblings: `runParser'`, `runParserT`, and `runParserT'`.
The versions with the `T` suffix run the `ParsecT` monad transformer, and the
“prime” versions take and return the parser state. Let's put all the functions
into a table:

| Arguments            | Runs `Parsec` | Runs `ParsecT` |
|----------------------|---------------|----------------|
| Input and file name  | `runParser`   | `runParserT`   |
| Custom initial state | `runParser'`  | `runParserT'`  |

A custom initial state may be necessary if you want, for example, to set the
tab width to some non-standard value (the default is `8`). As an example, here
is the type signature of `runParser'`:

```haskell
runParser' :: Stream s
  => Parsec e s a -- ^ Parser to run
  -> State s e  -- ^ Initial state
  -> (State s e, Either (ParseErrorBundle s e) a)
```

Instead of filling in all the fields of `State` and `PosState` by hand,
start from what `initialState` from `Text.Megaparsec.State` builds out of a
file name and the input, and change only what you need:

```haskell
import Text.Megaparsec.State (initialState)

parseWithTabWidth
  :: Pos               -- ^ Tab width
  -> Parser a          -- ^ Parser to run
  -> String            -- ^ Name of source file
  -> Text              -- ^ Input for parser
  -> Either (ParseErrorBundle Text Void) a
parseWithTabWidth w p file input = snd (runParser' p s)
  where
    s0 = initialState file input
    s  = s0{statePosState = (statePosState s0){pstateTabWidth = w}}
```

If you are wondering what `ParseErrorBundle` is, we'll discuss it in [one of
the following sections](#parse-errors).

## The `MonadParsec` type class

All the tools in Megaparsec work with any instance of the `MonadParsec`
type class. The type class abstracts the *primitive combinators*—the
elementary building blocks of all Megaparsec parsers, the combinators that
cannot be expressed in terms of other combinators.

Having the primitive combinators in a type class allows `ParsecT`, the
principal concrete monad transformer of Megaparsec, to be wrapped in the
familiar transformers of the MTL family, achieving different interactions
between the layers of a monadic stack. To better understand the motivation,
recall that the order of the layers in a monadic stack matters. If we combine
`ReaderT` and `State` like this:

```haskell
type MyStack a = ReaderT MyContext (State MyState) a
```

the outer layer, `ReaderT`, cannot inspect the internal structure of the
underlying `m` layer. The `Monad` instance for `ReaderT` describes the
binding strategy:

```haskell
newtype ReaderT r m a = ReaderT{runReaderT :: r -> m a}

instance Monad m => Monad (ReaderT r m) where
  m >>= k = ReaderT $ \r -> do
    a <- runReaderT m r
    runReaderT (k a) r
```

In fact, the only thing we know about `m` is that it is an instance of
`Monad`, and so the state of `m` can only be passed to `k` via monadic bind.
That is what we typically want from `(>>=)` of `ReaderT` anyway.

The `(<|>)` method of the `Alternative` type class works differently—it
“splits” the state, and the two branches of parsing no longer interact, so we
get *backtracking state* in the sense that if the first branch is discarded,
changes to its state are discarded as well and cannot influence the second
branch (we “backtrack” the state when the first branch fails).

To illustrate, let us see the definition of `Alternative` for `ReaderT`:

```haskell
instance Alternative m => Alternative (ReaderT r m) where
  empty = liftReaderT empty
  ReaderT m <|> ReaderT n = ReaderT $ \r -> m r <|> n r
```

This is all very nice, because `ReaderT` is a “stateless” monad transformer
and it is easy to delegate the actual work to the inner monad (the
`Alternative` instance of `m` comes in handy here) without needing to combine
the monadic state associated with `ReaderT` itself (it has none).

Now let's take a look at `State`. Since `State s a` is just a type synonym for
`StateT s Identity a`, we should look at the `Alternative` instance for
`StateT s m` itself:

```haskell
instance (Functor m, Alternative m) => Alternative (StateT s m) where
  empty = StateT $ \_ -> empty
  StateT m <|> StateT n = StateT $ \s -> m s <|> n s
```

Here we can see the splitting of the state `s`, just like we saw the sharing
of the reader context `r`. There is a difference, though, because the
expressions `m s` and `n s` produce stateful results: together with the
monadic value, they return the new state in a tuple. Here we either go with `m
s` or with `n s`, naturally achieving backtracking.

What about `ParsecT`? Let us now consider putting `State` inside `ParsecT`
like this:

```haskell
type MyStack a = ParsecT Void Text (State MyState) a
```

`ParsecT` is more complex than `ReaderT` and its implementation of `(<|>)`
has to do more:

* managing the state of the parser itself;
* merging parse errors (when appropriate), should they happen.

The implementation of `(<|>)` in `ParsecT`'s instance of `Alternative` thus
cannot delegate its work to the `Alternative` instance of the underlying
monad `State MyState`, and so no splitting of `MyState` happens—we have no
backtracking.

Let us demonstrate this with an example:

```haskell
{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Applicative
import Control.Monad.State.Strict
import Data.Text (Text)
import Data.Void
import Text.Megaparsec hiding (State)

type Parser = ParsecT Void Text (State String)

parser0 :: Parser String
parser0 = a <|> b
  where
    a = "foo" <$ put "branch A"
    b = get   <* put "branch B"

parser1 :: Parser String
parser1 = a <|> b
  where
    a = "foo" <$ put "branch A" <* empty
    b = get   <* put "branch B"

main :: IO ()
main = do
  let run p          = runState (runParserT p "" "") "initial"
      (Right a0, s0) = run parser0
      (Right a1, s1) = run parser1

  putStrLn  "Parser 0"
  putStrLn ("Result:      " ++ show a0)
  putStrLn ("Final state: " ++ show s0)

  putStrLn  "Parser 1"
  putStrLn ("Result:      " ++ show a1)
  putStrLn ("Final state: " ++ show s1)
```

Here is the result of running the program:

```
Parser 0
Result:      "foo"
Final state: "branch A"
Parser 1
Result:      "branch A"
Final state: "branch B"
```

With `parser0` we can see that the branch `b` is not tried. With `parser1`,
however, it is clear that the final result—the value returned by `get`—comes
from the branch `a`, even though it fails because of `empty` and it is the
branch `b` that succeeds (`empty` in the context of parsing means “fail
instantly and without any information about what has happened”). No
backtracking happens.

What to do if we want backtracking custom state in our parser? We can achieve
that by wrapping `ParsecT` *inside* `StateT`:

```haskell
type MyStack a = StateT MyState (ParsecT Void Text Identity) a
```

Now if we use `(<|>)` in `MyStack`, the instance used is that of `StateT`:

```haskell
StateT m <|> StateT n = StateT $ \s -> m s <|> n s
```

This gives us backtracking state and then delegates the rest of the work to
the `Alternative` instance of its inner monad, `ParsecT`. This behavior is
exactly what we want:

```haskell
{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Applicative
import Control.Monad.Identity
import Control.Monad.State.Strict
import Data.Text (Text)
import Data.Void
import Text.Megaparsec hiding (State)

type Parser = StateT String (ParsecT Void Text Identity)

parser :: Parser String
parser = a <|> b
  where
    a = "foo" <$ put "branch A" <* empty
    b = get   <* put "branch B"

main :: IO ()
main = do
  let p            = runStateT parser "initial"
      Right (a, s) = runParser p "" ""
  putStrLn ("Result:      " ++ show a)
  putStrLn ("Final state: " ++ show s)
```

The program prints:

```
Result:      "initial"
Final state: "branch B"
```

To make this approach feasible, `StateT` should support the whole set of
primitive parsers, so that we can work with it just like with `ParsecT`. In
other words, it should be an instance of `MonadParsec`, just as it is an
instance not only of `MonadState` but also, for example, of `MonadWriter` when
its inner monad is an instance of `MonadWriter` (in MTL):

```haskell
instance MonadWriter w m => MonadWriter w (StateT s m) where …
```

Indeed, we can lift primitives from the inner instance of `MonadParsec` into
`StateT`:

```haskell
instance MonadParsec e s m => MonadParsec e s (StateT st m) where …
```

Megaparsec defines instances of `MonadParsec` for `StateT`, `ReaderT`,
`WriterT`, `RWST`, and `IdentityT`, in their lazy, strict, and CPS
variants where those exist, so that the user is free to insert the
transformers inside `ParsecT` or wrap `ParsecT` in those transformers,
achieving different kinds of interaction between the layers of a monadic
stack.

## Lexing

*Lexing* is the process of transforming the input stream into a stream of
tokens—integers, keywords, symbols, etc.—which are easier to parse than the
raw input directly, or are expected as input to parsers created with parser
generators. Lexing can be performed in a separate pass with an external tool
such as `alex` (`Text.Megaparsec.TokenStream` can then turn the tokens it
produces into a stream for Megaparsec), but Megaparsec also provides
functions that should simplify writing a lexer seamlessly, as part of your
parser.

There are two lexer modules: `Text.Megaparsec.Char.Lexer` for character
streams and `Text.Megaparsec.Byte.Lexer` for byte streams. We will be using
`Text.Megaparsec.Char.Lexer` because we work with strict `Text` as the input
stream, but most functions are mirrored in `Text.Megaparsec.Byte.Lexer` as
well, should you wish to work with `ByteString`s.

### White space

The first topic we need to cover is dealing with white space. It is helpful
to consume white space in a consistent manner, either before every token or
after every token. Megaparsec's lexer modules follow the strategy “assume no
white space before a token and consume all white space after a token”.

To consume white space we need a special parser that we will refer to as a
*space consumer*. The `Text.Megaparsec.Char.Lexer` module provides a helper
for building a general space consumer:

```haskell
space :: MonadParsec e s m
  => m () -- ^ A parser for space characters which does not accept empty
          -- input (e.g. 'space1')
  -> m () -- ^ A parser for a line comment (e.g. 'skipLineComment')
  -> m () -- ^ A parser for a block comment (e.g. 'skipBlockComment')
  -> m ()
```

The documentation for the `space` function is quite comprehensive on its own,
but let us complement it with an example:

```haskell
{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Data.Text (Text)
import Data.Void
import Text.Megaparsec
import Text.Megaparsec.Char
import qualified Text.Megaparsec.Char.Lexer as L -- (1)

type Parser = Parsec Void Text

sc :: Parser ()
sc = L.space
  space1                         -- (2)
  (L.skipLineComment "//")       -- (3)
  (L.skipBlockComment "/*" "*/") -- (4)
```

Some notes:

* `Text.Megaparsec.Char.Lexer` is intended to be imported qualified, because
  it contains names that collide with names from, for example,
  `Text.Megaparsec.Char`—`space`, for one.
* The first argument of `L.space` should be a parser that is used to pick up
  white space. An important detail is that it should not accept empty input,
  because then `L.space` would go into an infinite loop. `space1` is a parser
  from `Text.Megaparsec.Char` that meets the requirements perfectly.
* The second argument of `L.space` defines how to skip line comments, that
  is, comments that start with a given sequence of tokens and end at the end
  of the line. The `skipLineComment` helper allows us to easily craft an
  auxiliary parser for line comments.
* The third argument of `L.space` in turn defines how to pick up block
  comments: everything between a starting and an ending sequence of tokens.
  The `skipBlockComment` helper allows us to deal with non-nested block
  comments. If supporting nested block comments is desirable,
  `skipBlockCommentNested` should be used instead.

Operationally, `L.space` tries all three parsers in turn, as many times as it
can, until none of them can be applied anymore, meaning that we have consumed
all the white space there is. Knowing this, it should make sense that if your
grammar does not include block or line comments, you can just pass `empty` as
the second and/or third argument of `L.space`. `empty`, being the identity of
`(<|>)`, will just cause `L.space` to try the parser for the next white space
component—exactly what is desired.

With the space consumer `sc` in hand, we can then define various white
space-related helpers:

```haskell
lexeme :: Parser a -> Parser a
lexeme = L.lexeme sc

symbol :: Text -> Parser Text
symbol = L.symbol sc
```

* `lexeme` is a wrapper for lexemes that picks up all trailing white space
  using the supplied space consumer.
* `symbol` is a parser that matches given text using `string` internally and
  then similarly picks up all trailing white space.

We will see how it all works together in a moment, but first we need to
introduce a couple more helpers from `Text.Megaparsec.Char.Lexer`.

### Char and string literals

Parsing character and string literals can be tricky because of various
escaping rules. To make life easier, Megaparsec provides the `charLiteral`
parser:

```haskell
charLiteral :: (MonadParsec e s m, Token s ~ Char) => m Char
```

The job of `charLiteral` is to parse a single character that may be escaped
according to the syntax for character literals described in the Haskell
report. Note that it does not parse the quotes around the literal, though, for
two reasons:

* so that the user can control how character literals are quoted,
* so that `charLiteral` can be used to parse string literals as well.

Here are some example parsers built on top of `charLiteral`:

```haskell
charLiteral :: Parser Char
charLiteral = between (char '\'') (char '\'') L.charLiteral

stringLiteral :: Parser String
stringLiteral = char '\"' *> manyTill L.charLiteral (char '\"')
```

* To turn `L.charLiteral` into a parser for char literals, we only need to
  add the enclosing quotes. Here we follow Haskell syntax and use single
  quotes. The `between` combinator is defined simply as `between open close p
  = open *> p <* close`.

* `stringLiteral` uses `L.charLiteral` to parse the individual characters
  inside a string literal enclosed in double quotes.

The second function is also interesting because of its use of the `manyTill`
combinator:

```haskell
manyTill :: Alternative m => m a -> m end -> m [a]
manyTill p end = go
  where
    go = ([] <$ end) <|> ((:) <$> p <*> go)
```

`manyTill` tries to apply the `end` parser on every iteration, and if it
fails, it then runs the `p` parser and accumulates the results of `p` in a
list.

There is also `someTill` for when you want to demand that at least one item be
present.

### Numbers

Finally, a very common need is parsing numbers. For integral numbers, there
are four helpers that can parse values in binary, octal, decimal, and
hexadecimal representation:

```haskell
binary, octal, decimal, hexadecimal
  :: (MonadParsec e s m, Token s ~ Char, Num a) => m a
```

Using them is easy:

```haskell
integer :: Parser Integer
integer = lexeme L.decimal
```

```megaparsec
λ> parseTest (integer <* eof) "123  "
123

λ> parseTest (integer <* eof) "12a  "
1:3:
  |
1 | 12a
  |   ^
unexpected 'a'
expecting digit or end of input
```

`scientific` accepts integer and fractional grammars, while `float` accepts
only fractional grammars. `scientific` returns the `Scientific` type from
the `scientific` package, while `float` is polymorphic in its result type
and can return any instance of `RealFloat`:

```haskell
scientific :: (MonadParsec e s m, Token s ~ Char)              => m Scientific
float      :: (MonadParsec e s m, Token s ~ Char, RealFloat a) => m a
```

For example:

```haskell
float :: Parser Double
float = lexeme L.float
```

```megaparsec
λ> parseTest (float <* eof) "123"
1:4:
  |
1 | 123
  |    ^
unexpected end of input
expecting '.', 'E', 'e', or digit

λ> parseTest (float <* eof) "123.45"
123.45

λ> parseTest (float <* eof) "123d"
1:4:
  |
1 | 123d
  |    ^
unexpected 'd'
expecting '.', 'E', 'e', or digit
```

Note that none of these parsers parse signed numbers. To make a parser for
signed numbers, we need to wrap an existing parser with the `signed`
combinator:

```haskell
signedInteger :: Parser Integer
signedInteger = L.signed sc integer

signedFloat :: Parser Double
signedFloat = L.signed sc float
```

The first argument of `signed`—the space consumer—controls how white space
is consumed between the sign and the actual numeral. If you do not want to
allow space there, just pass `pure ()` instead.

## `notFollowedBy` and `lookAhead`

There are two more primitives (in addition to `try`) that can look ahead in
the input stream without actually advancing the parsing position in it.

The first one is called `notFollowedBy`:

```haskell
notFollowedBy :: MonadParsec e s m => m a -> m ()
```

It succeeds only when its argument parser fails, and it never consumes any
input or modifies the parser state.

As an example of when you may want to use `notFollowedBy`, consider parsing
keywords:

```haskell
pKeyword :: Text -> Parser Text
pKeyword keyword = lexeme (string keyword)
```

This parser has a problem: what if the keyword we are matching against is
just a prefix of an identifier? In that case it is definitely not a keyword.
We must therefore eliminate that case by using `notFollowedBy`:

```haskell
pKeyword :: Text -> Parser Text
pKeyword keyword = lexeme (string keyword <* notFollowedBy alphaNumChar)
```

Another primitive is `lookAhead`:

```haskell
lookAhead :: MonadParsec e s m => m a -> m a
```

If the argument `p` of `lookAhead` succeeds, the whole construct `lookAhead
p` also succeeds but the input stream (and the entire parser state) stays
untouched, i.e. nothing is consumed.

One example of where this may be useful is performing a check on an
already-parsed value and then either failing or continuing successfully. The
idiom can be expressed in code like this:

```haskell
withPredicate1
  :: (a -> Bool)       -- ^ The check to perform on parsed input
  -> String            -- ^ Message to print when the check fails
  -> Parser a          -- ^ Parser to run
  -> Parser a          -- ^ Resulting parser that performs the check
withPredicate1 f msg p = do
  r <- lookAhead p
  if f r
    then p
    else fail msg
```

This demonstrates a use of `lookAhead`, but we should also note that when
the check is successful we perform the parsing twice, which is not great.
Here is an alternative solution using the `getOffset` function:

```haskell
withPredicate2
  :: (a -> Bool)       -- ^ The check to perform on parsed input
  -> String            -- ^ Message to print when the check fails
  -> Parser a          -- ^ Parser to run
  -> Parser a          -- ^ Resulting parser that performs the check
withPredicate2 f msg p = do
  o <- getOffset
  r <- p
  if f r
    then return r
    else do
      setOffset o
      fail msg
```

This way we just set the offset in the input stream to what it was before
running `p`, and then fail. There is now a mismatch between what remains
unconsumed and the offset position, but it does not matter in this case,
because we end parsing immediately by calling `fail`. It may matter in other
cases. We will see how to do better in situations like this later in this
tutorial.

## Parsing expressions

By “expression” we mean a structure formed from terms and operators applied
to those terms. Operators can be prefix, infix, or postfix, left- or
right-associative, and of different precedence. An example of such a construct
would be the arithmetic expressions familiar from school:

```
a * (b + 2)
```

Here we can see two kinds of terms: variables (`a` and `b`) and integers
(`2`). There are also two operators: `*` and `+`.

Writing an expression parser may take a while to get right. To help with
that, the [`parser-combinators`][parser-combinators] package comes with the
`Control.Monad.Combinators.Expr` module, which exports only two things: the
`Operator` data type and the `makeExprParser` helper. Both are well
documented, so in this section we will not repeat the documentation; instead,
we are going to write a simple but fully functional expression parser.

Let's start by defining a data type that represents an expression as an
[AST][ast]:

```haskell
data Expr
  = Var String
  | Int Int
  | Negation Expr
  | Sum      Expr Expr
  | Subtr    Expr Expr
  | Product  Expr Expr
  | Division Expr Expr
  deriving (Eq, Ord, Show)
```

To use `makeExprParser` we need to provide it with a term parser and an
operator table:

```haskell
makeExprParser :: MonadPlus m
  => m a               -- ^ Term parser
  -> [[Operator m a]]  -- ^ Operator table, see 'Operator'
  -> m a               -- ^ Resulting expression parser
```

Let's start with the term parser. It is helpful to think of a term as a box
that is to be treated as an indivisible whole by the expression-parsing
algorithm when it works with things like associativity and precedence. In our
case there are three things that fall into this category: variables, integers,
and entire expressions in parentheses. Using the definitions introduced
earlier, we can define the term parser as:

```haskell
pVariable :: Parser Expr
pVariable = Var <$> lexeme
  ((:) <$> letterChar <*> many alphaNumChar <?> "variable")

pInteger :: Parser Expr
pInteger = Int <$> lexeme L.decimal

parens :: Parser a -> Parser a
parens = between (symbol "(") (symbol ")")

pTerm :: Parser Expr
pTerm = choice
  [ parens pExpr
  , pVariable
  , pInteger
  ]

pExpr :: Parser Expr
pExpr = makeExprParser pTerm operatorTable

operatorTable :: [[Operator Parser Expr]]
operatorTable = undefined -- TODO
```

The definitions of `pVariable`, `pInteger`, and `parens` should be clear by
now. We are also quite lucky here in that we do not need any `try`s in
`pTerm`, because the grammars do not overlap:

* if we see an opening parenthesis `(`, we know that an expression in
  parentheses is to follow, so we commit to that branch;
* if we see a letter, we know that it is the start of an identifier;
* if we see a digit, we know that it is the start of an integer.

Finally, to finish `pExpr` we need to define the `operatorTable`. We can see
from the type that it is a nested list. Every inner list is a list of
operators we want to support; they all have equal precedence. The outer list
is ordered by descending precedence, so the higher we place a group of
operators in it, the tighter they bind:

```haskell
data Operator m a -- N.B.
  = InfixN  (m (a -> a -> a)) -- ^ Non-associative infix
  | InfixL  (m (a -> a -> a)) -- ^ Left-associative infix
  | InfixR  (m (a -> a -> a)) -- ^ Right-associative infix
  | Prefix  (m (a -> a))      -- ^ Prefix
  | Postfix (m (a -> a))      -- ^ Postfix
  | TernR   (m (m (a -> a -> a -> a))) -- ^ Right-associative ternary

operatorTable :: [[Operator Parser Expr]]
operatorTable =
  [ [ prefix "-" Negation
    , prefix "+" id
    ]
  , [ binary "*" Product
    , binary "/" Division
    ]
  , [ binary "+" Sum
    , binary "-" Subtr
    ]
  ]

binary :: Text -> (Expr -> Expr -> Expr) -> Operator Parser Expr
binary  name f = InfixL  (f <$ symbol name)

prefix, postfix :: Text -> (Expr -> Expr) -> Operator Parser Expr
prefix  name f = Prefix  (f <$ symbol name)
postfix name f = Postfix (f <$ symbol name)
```

Note how we place `Parser (Expr -> Expr -> Expr)` inside `InfixL` in
`binary`, and similarly `Parser (Expr -> Expr)` in `prefix` and `postfix`.
That is, we run `symbol name` and return a function to apply to the terms in
order to get the final result of type `Expr`.

We can now try our parser—it is ready!

```megaparsec
λ> parseTest (pExpr <* eof) "a * (b + 2)"
Product (Var "a") (Sum (Var "b") (Int 2))

λ> parseTest (pExpr <* eof) "a * b + 2"
Sum (Product (Var "a") (Var "b")) (Int 2)

λ> parseTest (pExpr <* eof) "a * b / 2"
Division (Product (Var "a") (Var "b")) (Int 2)

λ> parseTest (pExpr <* eof) "a * (b $ 2)"
1:8:
  |
1 | a * (b $ 2)
  |        ^
unexpected '$'
expecting ')', '*', '+', '-', or '/'
```

The documentation for the `Control.Monad.Combinators.Expr` module contains
some hints that are useful in certain less standard situations, so it is a
good idea to read it as well.

## Indentation-sensitive parsing

The `Text.Megaparsec.Layout` module implements the *offside rule* that Peter
Landin introduced in [The Next 700 Programming Languages][next-700]: a
construct continues as long as the lines that follow its first token are
indented further than that token. We are going to review the combinators of
the module first, and then put them to use by writing a couple of
indentation-sensitive parsers.

### The offside rule and its combinators

`Text.Megaparsec.Layout` is intended to be imported qualified:

```haskell
import qualified Text.Megaparsec.Layout as Layout
```

The module checks the offside rule before every token, so every token parser
should be wrapped in `Layout.onside`. The easiest way to achieve that is to
do it in `lexeme`:

```haskell
sc :: Parser ()
sc = L.space space1 lineComment empty

lexeme :: Parser a -> Parser a
lexeme = L.lexeme sc . Layout.onside
```

Note that there is just one space consumer and that it consumes newlines.
We do not need to keep track of where newlines may appear: the positions of
the tokens are all that matters.

The rest of the module is a handful of combinators:

* `Layout.item p` parses an *item*: a construct whose tokens must start to
  the right of its first token whenever they begin a line. A line that
  starts further to the right continues the item, while a line that starts
  at the column of the item's first token or to the left of it does not.
* `Layout.block p` parses one or more items aligned at the column of the
  first one, wrapping `p` in `Layout.item`. The block ends as soon as an
  item is not followed by a line that starts at the block's column. The
  result is a `NonEmpty` list.
* `Layout.clause p` parses a clause of the current item, such as `else`,
  whose first token may begin a line at the item's own column.
* `Layout.exempt p` lifts the offside rule of the enclosing items, which is
  what we want between brackets.
* `Layout.atLineStart` tells whether the next token begins a line.

A token that breaks the rule is reported as unexpected, and the indentation
it should have becomes one of the expected items of the error message, as we
will see shortly.

### Parsing a simple indented list

Let's parse a list of items: a header followed by items that are indented
relative to it. We begin with the import section:

```haskell
{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Applicative hiding (many, some)
import Data.Foldable (toList)
import Data.Text (Text)
import Data.Void
import Text.Megaparsec
import Text.Megaparsec.Char
import qualified Text.Megaparsec.Char.Lexer as L
import qualified Text.Megaparsec.Layout as Layout

type Parser = Parsec Void Text
```

The space consumer and `lexeme` are as above. Just for fun, we allow line
comments that start with `#`:

```haskell
lineComment :: Parser ()
lineComment = L.skipLineComment "#"

sc :: Parser ()
sc = L.space space1 lineComment empty

lexeme :: Parser a -> Parser a
lexeme = L.lexeme sc . Layout.onside
```

For our purposes, an item is a sequence of alphanumeric characters and
dashes:

```haskell
pItem :: Parser String
pItem = lexeme (some (alphaNumChar <|> char '-')) <?> "list item"
```

The list as a whole is an item that consists of the header and a block of
items, which may be absent:

```haskell
pItemList :: Parser (String, [String]) -- header and list items
pItemList = Layout.item $ do
  header <- pItem
  items <- option [] (toList <$> Layout.block pItem)
  return (header, items)
```

Since the list is an item, the items must start to the right of the header,
and since they form a block, they must be aligned with one another. Let's
load the code into GHCi and try it with the help of the built-in
`parseTest`:

```megaparsec
λ> parseTest (pItemList <* eof) ""
1:1:
  |
1 | <empty line>
  | ^
unexpected end of input
expecting list item

λ> parseTest (pItemList <* eof) "something"
("something",[])

λ> parseTest (pItemList <* eof) "something\none\ntwo\nthree"
2:1:
  |
2 | one
  | ^
unexpected 'o'
expecting end of input or indentation greater than 1
```

The last error message tells us exactly what is wrong: either the input
should end there or the next token should be indented further than the
header. Let's continue:

```megaparsec
λ> parseTest (pItemList <* eof) "something\n  one\n    two\n  three"
3:5:
  |
3 |     two
  |     ^
unexpected 't'
expecting end of input or indentation equal to 3

λ> parseTest (pItemList <* eof) "something\n  one\n  two\n three"
4:2:
  |
4 |  three
  |  ^
unexpected 't'
expecting end of input or indentation equal to 3

λ> parseTest (pItemList <* eof) "something\n  one\n  two\n  three"
("something",["one","two","three"])
```

In the first example `two` is indented further than `one`, so it would
continue the item `one` if items could consist of more than one token. They
cannot, so the block of items ends before `two`, which can be neither
another item nor the end of input.

A block may also start in the middle of a line, in which case the items
that follow align with its first item:

```megaparsec
λ> parseTest (pItemList <* eof) "something one\n          two\n          three"
("something",["one","two","three"])
```

If we want at least one item, we can use the result of `Layout.block`
directly instead of wrapping it with `option []`:

```haskell
pItemList :: Parser (String, [String])
pItemList = Layout.item $ do
  header <- pItem
  items <- Layout.block pItem
  return (header, toList items)
```

Now:

```megaparsec
λ> parseTest (pItemList <* eof) "something\n"
2:1:
  |
2 | <empty line>
  | ^
unexpected end of input
expecting list item

λ> parseTest (pItemList <* eof) "something\n  one"
("something",["one"])
```

### Nested indented list

Let's allow list items to have subitems. The new parser, `pComplexItem`, is
just like the previous version of `pItemList`:

```haskell
pComplexItem :: Parser (String, [String])
pComplexItem = Layout.item $ do
  header <- pItem
  items <- option [] (toList <$> Layout.block pItem)
  return (header, items)

pItemList :: Parser (String, [(String, [String])])
pItemList = Layout.item $ do
  header <- pItem
  items <- Layout.block pComplexItem
  return (header, toList items)
```

If we feed something like this:

```
first-chapter
  paragraph-one
      note-A # an important note here!
      note-B
  paragraph-two
    note-1
    note-2
  paragraph-three
```

into our parser, we will get:

```haskell
Right
  ( "first-chapter"
  , [ ("paragraph-one",   ["note-A","note-B"])
    , ("paragraph-two",   ["note-1","note-2"])
    , ("paragraph-three", [])
    ]
  )
```

Blocks nest without any additional state, and when a line is misplaced, the
error message lists every indentation that would have been fine:

```megaparsec
λ> parseTest (pItemList <* eof) "first-chapter\n  paragraph-one\n      note-A\n     note-B\n"
4:6:
  |
4 |      note-B
  |      ^
unexpected 'n'
expecting end of input or indentation equal to 3 or 7
```

### Line folds

A *line fold* consists of several elements that can be put on one line or
on several lines as long as the subsequent lines are indented further than
its start. This is exactly what an item is, so all we need to do is to let
an item consist of several words:

```haskell
pLineFold :: Parser String
pLineFold = Layout.item (unwords <$> some pItem)
```

and use it for the subitems in `pComplexItem`:

```haskell
pComplexItem :: Parser (String, [String])
pComplexItem = Layout.item $ do
  header <- pItem
  items <- option [] (toList <$> Layout.block pLineFold)
  return (header, items)
```

`some pItem` stops as soon as the next word begins a line at the column of
the line fold or to the left of it, because `Layout.onside` in `lexeme`
rejects such a word. If we feed this:

```
first-chapter
  paragraph-one
      note-A is long
        and continues here
      note-B
  paragraph-two
    note-1 note-2
```

into our parser, we will get:

```haskell
Right
  ( "first-chapter"
  , [ ("paragraph-one", ["note-A is long and continues here","note-B"])
    , ("paragraph-two", ["note-1 note-2"])
    ]
  )
```

### Clauses, brackets, and suites

Programming languages add a few twists. Let's write a parser for a tiny
Python-like language with assignments and `if` statements whose suites are
either indented blocks or single statements on the same line, with an
optional `else` clause aligned with its `if`, and with lists that can span
lines:

```haskell
data Stmt
  = Assign String Value
  | If String [Stmt] (Maybe [Stmt])
  deriving (Show)

data Value = Name String | List [Value]
  deriving (Show)
```

Besides `lexeme`, we need a couple more lexer helpers:

```haskell
symbol :: Text -> Parser Text
symbol = lexeme . string

keyword :: Text -> Parser Text
keyword k = lexeme (string k <* notFollowedBy alphaNumChar)

pName :: Parser String
pName = lexeme (some letterChar) <?> "name"
```

Lists are where `Layout.exempt` comes in: between brackets the elements may
be placed anywhere, so the offside rule of the enclosing statement should
not apply there. Note that the closing bracket is inside `exempt` too, since
it may well start at the first column:

```haskell
pValue :: Parser Value
pValue = Name <$> pName <|> List <$> pList
  where
    pList =
      symbol "[" *> Layout.exempt (pValue `sepBy` symbol "," <* symbol "]")
```

A statement will be an item, since `Layout.block` wraps it in one. The
`else` clause begins a line at the column of its `if`, which would normally
end the item, so we wrap it in `Layout.clause`:

```haskell
pStmt :: Parser Stmt
pStmt =
  choice
    [ If
        <$> (keyword "if" *> pName <* symbol ":")
        <*> pSuite
        <*> optional (Layout.clause (keyword "else" *> symbol ":" *> pSuite)),
      Assign <$> pName <* symbol "=" <*> pValue
    ]
```

A suite is a block when it starts on a new line and a single statement
otherwise, which `Layout.atLineStart` lets us tell apart:

```haskell
pSuite :: Parser [Stmt]
pSuite = do
  newLine <- Layout.atLineStart
  if newLine
    then toList <$> Layout.block pStmt
    else pure <$> pStmt

pProgram :: Parser [Stmt]
pProgram = sc *> (toList <$> Layout.block pStmt) <* eof
```

If we feed this program:

```
x = a
if c:
  y = [a,
b]
  if d: z = b
else:
  w = c
v = d
```

into `pProgram`, we will get:

```haskell
Right
  [ Assign "x" (Name "a")
  , If "c"
      [ Assign "y" (List [Name "a",Name "b"])
      , If "d" [Assign "z" (Name "b")] Nothing
      ]
      (Just [Assign "w" (Name "c")])
  , Assign "v" (Name "d")
  ]
```

Let's try a few more inputs in GHCi:

```megaparsec
λ> parseTest pProgram "if c: x = a\nelse: x = b\n"
[If "c" [Assign "x" (Name "a")] (Just [Assign "x" (Name "b")])]

λ> parseTest pProgram "x = a\n  y = b\n"
2:3:
  |
2 |   y = b
  |   ^
unexpected 'y'
expecting end of input or indentation equal to 1

λ> parseTest pProgram "if c:\n    x = a\n  y = b\n"
3:3:
  |
3 |   y = b
  |   ^
unexpected 'y'
expecting "else", end of input, or indentation equal to 1 or 5
```

The last message is worth a closer look. `y` begins a line at column 3,
which is not the column of the suite (5), nor the column of the top-level
statements (1), so it can start neither a statement of the suite nor a new
statement. It is to the right of `if`, though, so it may continue the `if`
statement, but only with the `else` clause.

Larger parsers built in the same way can be found in
[megaparsec-10-examples][megaparsec-10-examples]: one for a Python-like
language with `elif` and `else` clauses, and one for a Haskell-like
language whose `where`, `let`, `of`, and `do` blocks may start on the same
line as their keyword.

## Parse errors

Now that we have explored how to use most of the features of Megaparsec, it
is time to learn more about parse errors: how they are defined, how to signal
them, and how to process them inside a running parser.

### Parse error definitions

The `ParseError` type is defined like this:

```haskell
data ParseError s e
  = TrivialError
      Int
      (Maybe (ErrorItem 'Unexpected (Token s)))
      (Set (ErrorItem 'Expected (Token s)))
    -- ^ Trivial errors, generated by Megaparsec's machinery. The data
    -- constructor includes the offset of error, unexpected item (if any),
    -- and expected items.
  | FancyError Int (Set (ErrorFancy e))
    -- ^ Fancy, custom errors.
```

In English: a `ParseError` is either a `TrivialError`, with at most one
unexpected item and a (possibly empty) collection of expected items, or a
`FancyError`.

`ParseError s e` is parametrized over two type variables:

* `s` is the type of the input stream.
* `e` is the type of the custom component of the parse error.

`ErrorItem` is defined as:

```haskell
data ErrorItem (p :: Polarity) t where
  -- | Non-empty stream of tokens
  Tokens :: NonEmpty t -> ErrorItem p t
  -- | Label (cannot be empty)
  Label :: NonEmpty Char -> ErrorItem p t
  -- | End of input
  EndOfInput :: ErrorItem p t
  -- | Indentation that the next token should have
  Indentation :: ErrorIndentation -> ErrorItem 'Expected t

data Polarity = Expected | Unexpected

data ErrorIndentation
  = IndentationGreaterThan Pos -- ^ A column greater than the given one
  | IndentationEqualTo Pos     -- ^ The given column
```

`NonEmpty` is a type for non-empty lists; it comes from
`Data.List.NonEmpty`. `ErrorItem` is indexed by its `Polarity`: an
unexpected item has the type `ErrorItem 'Unexpected t` and an expected one
has the type `ErrorItem 'Expected t` (writing these types requires the
`DataKinds` extension). `Tokens`, `Label`, and `EndOfInput` can be of
either polarity, but `Indentation`, the indentation that the next token
should have, can only be expected. `Text.Megaparsec.Layout` uses it to
report tokens that break the offside rule. And here is `ErrorFancy`:

```haskell
data ErrorFancy e
  = ErrorFail String
    -- ^ 'fail' has been used in parser monad
  | ErrorCustom e
    -- ^ Custom error data, can be conveniently disabled by indexing
    -- 'ErrorFancy' by 'Void'
```

`ErrorFancy` includes a data constructor for one common case that
Megaparsec supports out of the box: the use of the `fail` function, which
causes the parser to fail, reporting an arbitrary `String`.

Finally, `ErrorCustom` is a sort of “extension slot” that allows us to embed
arbitrary data into the `ErrorFancy` type. When we do not need any custom data
in our parse errors, we parametrize `ErrorFancy` by `Void`. Since `Void` is
not inhabited by non-bottom values, `ErrorCustom` becomes “cancelled out” or,
if we follow the analogy between algebraic data types and numbers, “multiplied
by zero”.

In older versions of the library, `ParseError`s were returned directly by
functions like `parse`, but version 7 delays the calculation of the line and
column for each error, as well as the fetching of the relevant input line for
display in case of an error. This is done to make parsing faster, because all
this information is usually useful only when a parser fails. Another problem
with older versions of the library is that displaying several parse errors at
once required re-traversing the input each time to fetch the right line.

The problem is solved with the `ParseErrorBundle` data type:

```haskell
-- | A non-empty collection of 'ParseError's equipped with 'PosState' that
-- allows to pretty-print the errors efficiently and correctly.
data ParseErrorBundle s e = ParseErrorBundle
  { bundleErrors :: NonEmpty (ParseError s e)
    -- ^ A collection of 'ParseError's that is sorted by parse error offsets
  , bundlePosState :: PosState s
    -- ^ State that is used for line\/column calculation
  }
```

All parser-running functions return a `ParseErrorBundle` with a correctly set
`bundlePosState` and a collection of `ParseError`s inside.

### How to signal a parse error

Let's discuss different ways to signal a parse error. The simplest function
for that is `fail`:

```megaparsec
λ> parseTest (fail "I'm failing, help me!" :: Parser ()) ""
1:1:
  |
1 | <empty line>
  | ^
I'm failing, help me!
```

For many people who are familiar with simpler parsing libraries such as
Parsec, this is often enough. However, displaying a parse error to the user
is not everything; we may need to analyze and/or manipulate it. This is
where `String`s are not very convenient.

Trivial parse errors are usually generated by Megaparsec, but we can signal
any such error ourselves using the `failure` combinator:

```haskell
failure :: MonadParsec e s m
  => Maybe (ErrorItem 'Unexpected (Token s)) -- ^ Unexpected item (if any)
  -> Set (ErrorItem 'Expected (Token s)) -- ^ Expected items
  -> m a
```

```haskell
unfortunateParser :: Parser ()
unfortunateParser = failure (Just EndOfInput) (Set.fromList es)
  where
    es = [Tokens (NE.fromList "a"), Tokens (NE.fromList "b")]
```

```megaparsec
λ> parseTest unfortunateParser ""
1:1:
  |
1 | <empty line>
  | ^
unexpected end of input
expecting 'a' or 'b'
```

Unlike the `fail`-based approach, trivial parse errors are easy to
pattern-match on, inspect, and modify.

It is often handy to wrap `failure` in a helper. For example, this is how
`Text.Megaparsec.Layout` reports a token that breaks the offside rule:

```haskell
misindented :: MonadParsec e s m => Token s -> ErrorIndentation -> m a
misindented t i =
  failure (Just (Tokens (t :| []))) (Set.singleton (Indentation i))
```

When several indentations are expected at the same offset,
`errorBundlePretty` renders them as one item, as in “expecting indentation
equal to 1, 5, or greater than 9”.

For fancy errors we correspondingly have the `fancyFailure` combinator:

```haskell
fancyFailure :: MonadParsec e s m
  => Set (ErrorFancy e) -- ^ Fancy error components
  -> m a
```

As an example of adding a custom parse error component to your parser, let's
go through defining a special parse error that says that a given `Text` value
is not a keyword.

First, we need to define the data type, with constructors representing the
scenarios we want to support:

```haskell
data Custom = NotKeyword Text
  deriving (Eq, Show, Ord)
```

And tell Megaparsec how to display it in parse errors:

```haskell
instance ShowErrorComponent Custom where
  showErrorComponent (NotKeyword txt) = T.unpack txt ++ " is not a keyword"
```

Next we update our `Parser` type synonym:

```haskell
type Parser = Parsec Custom Text
```

After that we can define the `notKeyword` helper:

```haskell
notKeyword :: Text -> Parser a
notKeyword = customFailure . NotKeyword
```

Where `customFailure` is a useful helper that comes from the
`Text.Megaparsec` module:

```haskell
customFailure :: MonadParsec e s m => e -> m a
customFailure = fancyFailure . E.singleton . ErrorCustom
```

Finally, let us try it:

```megaparsec
λ> parseTest (notKeyword "foo" :: Parser ()) ""
1:1:
  |
1 | <empty line>
  | ^
foo is not a keyword
```

### Displaying parse errors

Displaying of `ParseErrorBundle`s is done with the `errorBundlePretty`
function:

```haskell
-- | Pretty-print a 'ParseErrorBundle'. All 'ParseError's in the bundle will
-- be pretty-printed in order together with the corresponding offending
-- lines by doing a single efficient pass over the input stream. The
-- rendered 'String' always ends with a newline.
errorBundlePretty
  :: ( VisualStream s
     , TraversableStream s
     , ShowErrorComponent e
     )
  => ParseErrorBundle s e -- ^ Parse error bundle to display
  -> String               -- ^ Textual rendition of the bundle
```

In 99% of cases this is the only function you will need.

It quotes the line on which each error starts and underlines the unexpected
tokens or, for a fancy error, as many tokens as `errorComponentLen` returns
for its custom component (1 by default). The underline ends where the last
of these tokens ends, so tabs and wide characters are taken into account,
and it runs past the end of the line if the tokens continue on the next one.

### Catching parse errors in a running parser

Another useful feature of Megaparsec is that it is possible to “catch” a
parse error, alter it in some way, and then re-throw it, [just like with
exceptions][exceptions]. This is enabled by the `observing` primitive:

```haskell
-- | @'observing' p@ allows to “observe” failure of the @p@ parser, should
-- it happen, without actually ending parsing, but instead getting the
-- 'ParseError' in 'Left'. On success parsed value is returned in 'Right'
-- as usual. Note that this primitive just allows you to observe parse
-- errors as they happen, it does not backtrack or change how the @p@
-- parser works in any way.
observing :: MonadParsec e s m
  => m a             -- ^ The parser to run
  -> m (Either (ParseError s e) a)
```

Here is a complete program demonstrating typical usage of `observing`:

```haskell
{-# LANGUAGE DataKinds         #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications  #-}

module Main (main) where

import Control.Applicative hiding (some)
import Data.List (intercalate)
import Data.Set (Set)
import Data.Text (Text)
import Data.Void
import Text.Megaparsec
import Text.Megaparsec.Char
import qualified Data.Set as Set

data Custom
  = TrivialWithLocation
    [String] -- position stack
    (Maybe (ErrorItem 'Unexpected Char))
    (Set (ErrorItem 'Expected Char))
  | FancyWithLocation
    [String] -- position stack
    (ErrorFancy Void) -- Void, because we do not want to allow to nest Customs
  deriving (Eq, Ord, Show)

instance ShowErrorComponent Custom where
  showErrorComponent (TrivialWithLocation stack us es) =
    parseErrorTextPretty (TrivialError @Text @Void undefined us es)
      ++ showPosStack stack
  showErrorComponent (FancyWithLocation stack cs) =
    parseErrorTextPretty (FancyError @Text @Void undefined (Set.singleton cs))
      ++ showPosStack stack

showPosStack :: [String] -> String
showPosStack = intercalate ", " . fmap ("in " ++)

type Parser = Parsec Custom Text

inside :: String -> Parser a -> Parser a
inside location p = do
  r <- observing p
  case r of
    Left (TrivialError _ us es) ->
      fancyFailure . Set.singleton . ErrorCustom $
        TrivialWithLocation [location] us es
    Left (FancyError _ xs) -> do
      let f (ErrorFail msg) = ErrorCustom $
            FancyWithLocation [location] (ErrorFail msg)
          f (ErrorCustom (TrivialWithLocation ps us es)) = ErrorCustom $
            TrivialWithLocation (location:ps) us es
          f (ErrorCustom (FancyWithLocation ps cs)) = ErrorCustom $
            FancyWithLocation (location:ps) cs
      fancyFailure (Set.map f xs)
    Right x -> return x

myParser :: Parser String
myParser = some (char 'a') *> some (char 'b')

main :: IO ()
main = do
  parseTest (inside "foo" myParser) "aaacc"
  parseTest (inside "foo" $ inside "bar" myParser) "aaacc"
```

*EXERCISE: Understand in detail how this program works.*

If I run this program, I see the following output:

```megaparsec
1:4:
  |
1 | aaacc
  |    ^
unexpected 'c'
expecting 'a' or 'b'
in foo
1:4:
  |
1 | aaacc
  |    ^
unexpected 'c'
expecting 'a' or 'b'
in foo, in bar
```

Thus, the feature can be used to attach location labels to parse errors, or
indeed to define *regions* in which parse errors are processed in some way.
The idiom is quite useful, so there is even a non-primitive helper called
`region`. Leaving out how it saves and restores the delayed errors and hints
that its documentation mentions, it is defined in terms of the `observing`
primitive like this:

```haskell
-- | Specify how to process 'ParseError's that happen inside of this
-- wrapper. This applies to both normal and delayed 'ParseError's.
--
-- As a side effect of the implementation, the inner computation will start
-- with an empty collection of delayed errors and no hints, and they will be
-- updated and “restored” on the way out of 'region'.
region :: MonadParsec e s m
  => (ParseError s e -> ParseError s e)
     -- ^ How to process 'ParseError's
  -> m a
     -- ^ The “region” that the processing applies to
  -> m a
region f m = do
  r <- observing m
  case r of
    Left err -> parseError (f err) -- see the next section
    Right x -> return x
```

*EXERCISE: Rewrite the `inside` function in the program above using
`region`.*

### Controlling location of parse errors

The definition of `region` uses the `parseError` primitive:

```haskell
parseError :: MonadParsec e s m => ParseError s e -> m a
```

It is the fundamental primitive for error reporting, and all the other
functions we have seen so far are defined in terms of `parseError`:

```haskell
failure
  :: MonadParsec e s m
  => Maybe (ErrorItem 'Unexpected (Token s)) -- ^ Unexpected item (if any)
  -> Set (ErrorItem 'Expected (Token s)) -- ^ Expected items
  -> m a
failure us ps = do
  o <- getOffset
  parseError (TrivialError o us ps)

fancyFailure
  :: MonadParsec e s m
  => Set (ErrorFancy e) -- ^ Fancy error components
  -> m a
fancyFailure xs = do
  o <- getOffset
  parseError (FancyError o xs)
```

One thing `parseError` allows you to do is set the error offset (that is,
position) to something other than the current position in the input stream.
Let's return to the example of rejecting parsing results retroactively:

```haskell
withPredicate2
  :: (a -> Bool)       -- ^ The check to perform on parsed input
  -> String            -- ^ Message to print when the check fails
  -> Parser a          -- ^ Parser to run
  -> Parser a          -- ^ Resulting parser that performs the check
withPredicate2 f msg p = do
  o <- getOffset
  r <- p
  if f r
    then return r
    else do
      setOffset o
      fail msg
```

We noted that `setOffset o` will make the error be located correctly, but it
will also invalidate the parser state as a side effect—the offset will no
longer reflect reality. This may be a real problem in more complex parsers.
For example, imagine that you wrap `withPredicate2` with `observing`, so that
there will be some code running after `fail`.

With `parseError` and `region` we finally have a proper solution to the
problem—either use `region` to reset the parse error location, or use
`parseError` in the first place:

```haskell
withPredicate3
  :: (a -> Bool)       -- ^ The check to perform on parsed input
  -> String            -- ^ Message to print when the check fails
  -> Parser a          -- ^ Parser to run
  -> Parser a          -- ^ Resulting parser that performs the check
withPredicate3 f msg p = do
  o <- getOffset
  r <- p
  if f r
    then return r
    else region (setErrorOffset o) (fail msg)

withPredicate4
  :: (a -> Bool)       -- ^ The check to perform on parsed input
  -> String            -- ^ Message to print when the check fails
  -> Parser a          -- ^ Parser to run
  -> Parser a          -- ^ Resulting parser that performs the check
withPredicate4 f msg p = do
  o <- getOffset
  r <- p
  if f r
    then return r
    else parseError (FancyError o (Set.singleton (ErrorFail msg)))
```

Hints, however, are added only to errors reported at the offset where they
were collected, that is, at the current offset. A trivial error that you
report with `parseError` at another offset, or move there with `region`
and `setErrorOffset`, is shown with exactly the expected items it carries.

### Reporting multiple parse errors

Finally, Megaparsec allows us to signal several parse errors in a single
run. This may be helpful for end users, because they will be able to fix
several issues at once and so will need to run your parser fewer times.

One prerequisite for a multi-error parser is that it should be possible to
skip over a problematic part of the input and resume parsing from a position
that is known to be good. This is accomplished by using the `withRecovery`
primitive:

```haskell
-- | @'withRecovery' r p@ allows us to continue parsing even if the parser
-- @p@ fails. In this case @r@ is called with the actual 'ParseError' as
-- its argument. Typical usage is to return a value signifying failure to
-- parse this particular object and to consume some part of the input up
-- to the point where the next object starts.
--
-- Note that if @r@ fails, the original error message is reported as if
-- 'withRecovery' had not been used. If @r@ succeeds, the hints of both
-- @r@ and the original error are kept.
withRecovery
  :: (ParseError s e -> m a) -- ^ How to recover from failure
  -> m a             -- ^ Original parser
  -> m a             -- ^ Parser that can recover from failures
```

The errors that we recover from still need to be reported. For that,
Megaparsec has *delayed parse errors*:

```haskell
-- | Register a 'ParseError' for later reporting. This action does not end
-- parsing and has no effect except for adding the given 'ParseError' to the
-- collection of “delayed” 'ParseError's which will be taken into
-- consideration at the end of parsing. Only if this collection is empty
-- parser will succeed. This is the main way to report several parse errors
-- at once.
registerParseError :: MonadParsec e s m => ParseError s e -> m ()

-- | Like 'failure', but for delayed 'ParseError's.
registerFailure
  :: MonadParsec e s m
  => Maybe (ErrorItem 'Unexpected (Token s)) -- ^ Unexpected item (if any)
  -> Set (ErrorItem 'Expected (Token s)) -- ^ Expected items
  -> m ()

-- | Like 'fancyFailure', but for delayed 'ParseError's.
registerFancyFailure
  :: MonadParsec e s m
  => Set (ErrorFancy e) -- ^ Fancy error components
  -> m ()
```

These errors can be registered in the error-processing callback of
`withRecovery`, making the resulting type `Maybe Result`. This takes care of
including the delayed errors in the final `ParseErrorBundle`, as well as
making the parser fail in the end if the collection of delayed errors is not
empty.

## Testing Megaparsec parsers

Testing a parser is a practical task most people face sooner or later, so we
are bound to cover it. The recommended way to test Megaparsec parsers is by
using the [`hspec-megaparsec`][hspec-megaparsec] package. The package adds
utility expectations such as `shouldParse`, `parseSatisfies`, etc., which work
with the `hspec` testing framework.

Let's start with an example:

```haskell
{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Applicative hiding (some)
import Data.Text (Text)
import Data.Void
import Test.Hspec
import Test.Hspec.Megaparsec
import Text.Megaparsec
import Text.Megaparsec.Char

type Parser = Parsec Void Text

myParser :: Parser String
myParser = some (char 'a')

main :: IO ()
main = hspec $
  describe "myParser" $ do
    it "returns correct result" $
      parse myParser "" "aaa" `shouldParse` "aaa"
    it "result of parsing satisfies what it should" $
      parse myParser "" "aaaa" `parseSatisfies` ((== 4) . length)
```

`shouldParse` accepts an `Either (ParseErrorBundle s e) a`—the result of
parsing—and a value of type `a` to compare it with. It is probably the most
common helper. `parseSatisfies` is quite similar, but instead of comparing for
equality with the expected result, it allows us to check the result by
applying an arbitrary predicate.

Other simple expectations are `shouldSucceedOn` and `shouldFailOn` (although
they are rarely used):

```haskell
    it "should parse 'a's all right" $
      parse myParser "" `shouldSucceedOn` "aaaa"
    it "should fail on 'b's" $
      parse myParser "" `shouldFailOn` "bbb"
```

With Megaparsec we want to be precise about the parse errors our parsers
produce. To test parse errors there is `shouldFailWith`, which can be used
like this:

```haskell
    it "fails on 'b's producing correct error message" $
      parse myParser "" "bbb" `shouldFailWith`
        TrivialError
          0
          (Just (Tokens ('b' :| [])))
          (Set.singleton (Tokens ('a' :| [])))
```

Writing out a `TrivialError` like this is tiresome. The definition of
`ParseError` contains “inconvenient” types like `Set` and `NonEmpty` which,
as we have just seen, are not handy to enter directly. Fortunately,
`Test.Hspec.Megaparsec` also re-exports the `Text.Megaparsec.Error.Builder`
module, which provides an API for easier construction of `ParseError`s. Let
us instead use the `err` helper:

```haskell
    it "fails on 'b's producing correct error message" $
      parse myParser "" "bbb" `shouldFailWith` err 0 (utok 'b' <> etok 'a')
```

* The first argument of `err` is the offset of the parse error (the number of
  tokens that had been consumed before we got the error). In this example it
  is simply 0.

* `utok` stands for “unexpected token”; similarly, `etok` means “expected
  token”.

*EXERCISE: Familiarize yourself with `errFancy`, which is used to construct
fancy parse errors, and with `eindentGT` and `eindentEQ`, which construct
expected indentations.*

Finally, it is possible to test what part of the input remains unconsumed
after parsing, using `failsLeaving` and `succeedsLeaving`:

```haskell
    it "consumes all 'a's but does not touch 'b's" $
      runParser' myParser (initialState "aaabbb") `succeedsLeaving` "bbb"
    it "fails without consuming anything" $
      runParser' myParser (initialState "bbbccc") `failsLeaving` "bbbccc"
```

These should be used with `runParser'` or `runParserT'`, which accept a custom
initial parser state and return its final state (this is what allows us to
check the leftovers of the input stream after parsing):

```haskell
runParser' :: Stream s
  => Parsec e s a      -- ^ Parser to run
  -> State s e         -- ^ Initial state
  -> (State s e, Either (ParseErrorBundle s e) a)

runParserT' :: (Monad m, Stream s)
  => ParsecT e s m a   -- ^ Parser to run
  -> State s e         -- ^ Initial state
  -> m (State s e, Either (ParseErrorBundle s e) a)
```

The `initialState` function from `Test.Hspec.Megaparsec` takes the input
stream and returns the initial state with that input stream and other
record fields filled with their default values. Unlike `initialState` from
`Text.Megaparsec.State`, it takes no file name.

Other sources of inspiration are:

* [Megaparsec's own test suite][megaparsec-tests], which defines its own
  `shouldParse`, `shouldFailWith`, `succeedsLeaving`, and `failsLeaving` in
  `Test.Hspec.Megaparsec.AdHoc` instead of depending on `hspec-megaparsec`.
* The [toy test suite][hspec-megaparsec-tests] that comes with
  `hspec-megaparsec` itself.

## Writing efficient parsers

Let's discuss what to try in order to improve the performance of a
Megaparsec parser. It should be noted right away that one should always
verify any improvement through profiling and benchmarking. That is the only
way to know whether we are doing the right thing when tuning performance.

Some common pieces of advice:

* Prefer the plain `Parsec` monad (recall that it is the `ParsecT` monad
  transformer over `Identity`, which is quite lightweight). The `Parsec` monad
  will always be faster than `ParsecT`-based monad transformers, so avoid
  using `StateT`, `WriterT`, and other monad transformers unless absolutely
  necessary. The more you add to the monadic stack, the slower your parser
  will be.
* Backtracking is an expensive operation. Avoid building long chains of
  alternatives where every alternative can go deep into the input before
  failing.
* Do not keep your parsers polymorphic unless you really have a reason to do
  so. It is best to fix the types of parsers by specifying concrete types,
  such as `type Parser = Parsec Void Text`, for every top-level definition.
  This way GHC will be able to optimize better.
* Inline generously (when it makes sense, of course). You may not believe your
  eyes when you see how much of a difference inlining can make, especially for
  short functions. This is particularly true for parsers that are defined in
  one module and used in another, because the `INLINE` and `INLINEABLE`
  pragmas make GHC dump function definitions into interface files, and this
  facilitates specializing.
* Use the fast primitives such as `takeWhileP`, `takeWhile1P`, and `takeP`
  whenever you can. [This blog post][more-speed-more-power-hope] explains why
  they are so fast.
* Avoid `oneOf` and `noneOf`, preferring `satisfy` and `anySingleBut`
  whenever possible.

While most of the points above do not require additional comment, I think it
would be beneficial to get into the habit of using the newer fast primitives:
`takeWhileP`, `takeWhile1P`, and `takeP`. The first two are especially common,
as they allow us to replace `many`- and `some`-based constructs, making them
faster and changing the type of the returned data to a chunk of the input
stream, i.e. the `Tokens s` type we discussed previously.

For example, recall that when we parsed URIs, we had this code for parsing the
username in the authority component:

```haskell
  user <- T.pack <$> some alphaNumChar
```

We can replace it with `takeWhile1P`:

```haskell
  user <- takeWhile1P (Just "alpha num character") isAlphaNum
  --                  ^                            ^
  --                  |                            |
  -- label for tokens we match against         predicate
```

When we parse `ByteString`s and `Text`, this will be a lot faster than the
original approach. Also note that `T.pack` is no longer necessary, as we get
`Text` directly from `takeWhile1P`.

These equations may be helpful for understanding the meaning of the `Maybe
String` argument of `takeWhileP` and `takeWhile1P`:

```haskell
takeWhileP  (Just "foo") f = many (satisfy f <?> "foo")
takeWhileP  Nothing      f = many (satisfy f)
takeWhile1P (Just "foo") f = some (satisfy f <?> "foo")
takeWhile1P Nothing      f = some (satisfy f)
```

For benchmarking, I recommend [Lynceus][lynceus], the library that
Megaparsec itself is benchmarked with. Instead of time, it measures what a
parser allocates and the instructions it retires in user space (the latter
only on Linux). Both are the same from one run to the next to a fraction of
a percent, so even a small improvement or regression shows clearly, and a
whole run usually takes about a second. A benchmark of a parser can look
like this:

```haskell
import qualified Data.Text.IO as T
import Lynceus
import MyParser (myParser)
import Text.Megaparsec (parse)

main :: IO ()
main =
  defaultMain
    "bench/bench.record"
    [ group
        "myParser"
        [ bench "sample" . withSetup (T.readFile "bench/sample.txt") $
            nf (parse myParser "")
        ]
    ]
```

`withSetup` reads the input outside of the measurement, and `nf` evaluates
the result of parsing to normal form. `LYNCEUS_ACCEPT=1 cabal bench` writes
what the benchmarks cost to the record, and from then on `cabal bench`
reports how far each benchmark has moved from it and fails if one has moved
beyond a small tolerance. Kept in the repository, the record guards against
regressions like a golden test. The documentation of [Lynceus][lynceus]
describes how to set up the benchmark in the Cabal file.

## Working with custom input streams

Megaparsec can be used to parse any input that is an instance of the
`Stream` type class. In particular, it can parse the tokens that a lexer
generated with a tool such as `alex` produces, and for this common case the
`Text.Megaparsec.TokenStream` module provides a ready-made stream.

So as not to digress from our main topic by presenting how a stream of tokens
could be generated with `alex`, we will assume that our tokens look like
this:

```haskell
{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Data.Void
import Text.Megaparsec
import Text.Megaparsec.TokenStream
import qualified Data.List.NonEmpty as NE
import qualified Data.Set           as Set

data MyToken
  = Int Int
  | Plus
  | Mul
  | Div
  | OpenParen
  | CloseParen
  deriving (Eq, Ord, Show)
```

A lexer that drops white space, as lexers normally do, produces each token
together with the positions where it starts and ends. Those positions, along
with the source text for showing offending lines in error messages, are all
that `tokenStream` needs:

```haskell
tokenStream :: Text -> [(SourcePos, t, SourcePos)] -> TokenStream t
```

The end of a token is the position right after its last character. With the
`posn` wrapper of `alex`, for example, a token starts at its `AlexPn` and,
unless it spans lines, ends as many columns later as its text is long.

Error messages show tokens with the `showTokens` method of the
`VisualStream` type class, so we write an instance for the stream of our
tokens:

```haskell
instance VisualStream (TokenStream MyToken) where
  showTokens = unwords . NE.toList . fmap showMyToken

showMyToken :: MyToken -> String
showMyToken = \case
  (Int n)    -> show n
  Plus       -> "+"
  Mul        -> "*"
  Div        -> "/"
  OpenParen  -> "("
  CloseParen -> ")"
```

Now we can define `Parser` for our stream:

```haskell
type Parser = Parsec Void (TokenStream MyToken)
```

For the streams that are supported out of the box we have the
`Text.Megaparsec.Byte` and `Text.Megaparsec.Char` modules, but if we are to
work with custom tokens, we write the basic parsers on top of the primitives
ourselves. The tokens of a `TokenStream` carry no positions, so `single`
already matches a given token, and `token` can turn a token into a value:

```haskell
pInt :: Parser Int
pInt = token test Set.empty <?> "integer"
  where
    test (Int n) = Just n
    test _ = Nothing
```

Finally, let us have a test parser that parses a sum:

```haskell
pSum :: Parser (Int, Int)
pSum = do
  a <- pInt
  _ <- single Plus
  b <- pInt
  return (a, b)
```

And an example input for it, as a lexer could produce it from `5 + 6`:

```haskell
exampleStream :: TokenStream MyToken
exampleStream =
  tokenStream
    "5 + 6"
    [ at 1 1 (Int 5)
    , at 1 3 Plus         -- (1)
    , at 1 5 (Int 6)
    ]
  where
    at l c t = (pos l c, t, pos l (c + 1))
    pos l c = SourcePos "" (mkPos l) (mkPos c)
```

Let's try it:

```megaparsec
λ> parseTest (pSum <* eof) exampleStream
(5,6)
```

If we change `Plus` on line (1) to `Div` and the source text to `5 / 6`, we
will get the correct parse error:

```megaparsec
λ> parseTest (pSum <* eof) exampleStream
1:3:
  |
1 | 5 / 6
  |   ^
unexpected /
expecting +
```

The underline goes from where the unexpected token starts to where it ends,
as the positions from the lexer say.

The rest of Megaparsec works with a `TokenStream` too. `getSourcePos`
returns where the next token starts, and `getEndPos` where the last consumed
token ends, so the two around a parser give its span in the source. The
combinators of `Text.Megaparsec.Layout` from the [section about
indentation-sensitive parsing](#indentationsensitive-parsing) work
unchanged, as long as token parsers are wrapped in `Layout.onside`. A
complete example with a lexer generated by `alex` and an
indentation-sensitive grammar can be found in
[megaparsec-10-examples][megaparsec-10-examples].

[japanese]: https://haskell.e-bigmoon.com/posts/2019/07-14-megaparsec-tutorial.html
[chinese]: https://blog.yzyzsun.me/megaparsec/
[parsec]: https://hackage.haskell.org/package/parsec
[attoparsec]: https://hackage.haskell.org/package/attoparsec
[trifecta]: https://hackage.haskell.org/package/trifecta
[flatparse]: https://hackage.haskell.org/package/flatparse
[earley]: https://hackage.haskell.org/package/Earley
[happy]: https://hackage.haskell.org/package/happy
[alex]: https://hackage.haskell.org/package/alex
[megaparsec]: https://hackage.haskell.org/package/megaparsec
[hspec-megaparsec]: https://hackage.haskell.org/package/hspec-megaparsec
[parser-combinators]: https://hackage.haskell.org/package/parser-combinators
[ast]: https://en.wikipedia.org/wiki/Abstract_syntax_tree
[more-speed-more-power]: https://markkarpov.com/post/megaparsec-more-speed-more-power.html
[more-speed-more-power-hope]: https://markkarpov.com/post/megaparsec-more-speed-more-power.html#there-is-hope
[lynceus]: https://hackage.haskell.org/package/lynceus
[megaparsec-tests]: https://github.com/mrkkrp/megaparsec/tree/master/tests
[hspec-megaparsec-tests]: https://github.com/mrkkrp/hspec-megaparsec/blob/master/tests/Main.hs
[exceptions]: /tutorial/exceptions.html
[next-700]: https://doi.org/10.1145/365230.365257
[megaparsec-10-examples]: https://github.com/mrkkrp/megaparsec-10-examples

***

> footnotes
>
> 1. There is actually a package,
>    [`modern-uri`](https://hackage.haskell.org/package/modern-uri), which
>    contains a real-world Megaparsec parser that can parse URIs according to
>    RFC 3986. The parser from that package is much more complex than the one
>    we describe here, though.
