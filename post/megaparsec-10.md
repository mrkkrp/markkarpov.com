---
title: Megaparsec 10
desc: Megaparsec 10 is now available. The article talks about how it was made and the most important changes.
date:
  published: December 27, 2026
tag: haskell
---

In the second half of 2026 I returned to actively writing Haskell in my
spare time. So far I have blogged about [Tilia][tilia], but that's not the
only project I've been working on. In parallel with Tilia I used AI to
revise all my Haskell libraries in order to improve their performance, fix
bugs, and address some long-standing feature requests. New versions of
`req`, `mmark`, `zip`, `modern-uri`, `parser-combinators`, and other popular
libraries have recently been released. Some of these projects have only now
fully become what I originally intended, and I am very happy with the
results.

One library took longer. Megaparsec dates back to pretty much the time when
I first started writing Haskell seriously. It has seen many redesigns, but
there hasn't been a new major release since 2020—that's how old Megaparsec 9
is! Megaparsec 9 wasn't particularly innovative either, so the most recent
big redesign of Megaparsec actually happened in November 2019. To be clear,
Megaparsec was never abandoned and saw five new releases in 2026 alone
(excluding 10.0.0). The 9.x.x line spanned 6 years and was mostly about
little tweaks here and there plus building genuinely new Unicode
capabilities. But even though Megaparsec got some things right, it also got
a few things wrong—and those things remained unfixed, because fixing them
required a significant amount of work and a new major version.

## Lynceus

Megaparsec 10 did not start with new features; it started with addressing
technical debt. The first thing I concentrated on was the test suite: moving
it back into Megaparsec proper from `megaparsec-tests` and improving the
coverage. Coverage was already very good, but I wanted much more thorough
testing before I started tweaking things again. Another aspect was
benchmarking.

I wanted version 10 to be automagically faster and use less memory for all
existing users. If users got, say, a 30% speedup, they surely wouldn't mind
bumping the version bound on their parsing library. But to get there I
needed a robust way to judge what my changes did to performance. Like most
of my projects, Megaparsec used `weigh` and `criterion` for benchmarking. I
have to admit that I never enjoyed using `criterion`, because a
comprehensive `criterion` benchmark would take a very long time to finish
and the results were inconclusive for small differences. In practice I ran
the `criterion` benchmarks *not often enough* (and a
[regression][performance-regression] slipped through at one point). There is
nothing very wrong with `weigh`, except I believe that allocations and
instructions have to be judged together rather than in separate benchmarks.

Fortunately, by the time I started working on Megaparsec 10 I already had a
solution to benchmarking I was happy with—[Lynceus][lynceus]. That project
germinated inside Tilia. With Tilia, I wanted to iterate quickly and have
precise feedback about the performance implications of every change, even
when I ran several agents in parallel. This led to a new[1](footnote:1)
framework that measures both allocations and the instructions retired in
user space, the latter via [perf_events][perf-events] on Linux. Both
allocations and instruction counts are reproducible to a fraction of a
percent and independent of the machine's load, so they can be recorded and
checked against like a golden test. This framework is now released on
Hackage as [`lynceus`][lynceus-hackage], and it is the mechanism by which I
keep the performance of all my projects in check. A Lynceus benchmark
typically takes about a second to run, which is crucial: it can run after
every change, and even in CI.

## Compatibility and performance

If you are happy with Megaparsec and have not hit its weaknesses, as I hope
a fair number of users are, then there is no good reason to disturb you with
a complicated migration. This was my rule when I was making the changes. In
most cases, existing users will only need to bump the bounds.

What you should notice is the efficiency. Megaparsec 10 includes a number of
improvements that together make it faster than ever, and Lynceus pins this
result so that it cannot regress even by a fraction of a percent without me
noticing.

This is the new comparison table of four popular parsing libraries. The
details of the setup can be found in [megaparsec-10-comparative-benchmarks]:

| | Parsec | Attoparsec | Megaparsec | Flatparse |
|---|---:|---:|---:|---:|
| Airport codes, time | 1.18 s | 239 ms | 147 ms | 98.6 ms |
| Airport codes, allocated | 4.36 GB | 600 MB | 448 MB | 203 MB |
| NASA access log, time | 385 ms | 35.1 ms | 19.7 ms | 8.62 ms |
| NASA access log, allocated | 1.63 GB | 149 MB | 97.7 MB | 27.2 MB |
| twitter.json, time | 50.5 ms | 6.20 ms | 6.03 ms | 2.07 ms |
| twitter.json, allocated | 306 MB | 32.1 MB | 30.6 MB | 4.84 MB |
| canada.json, time | 254 ms | 56.1 ms | 30.6 ms | 23.3 ms |
| canada.json, allocated | 1.50 GB | 225 MB | 187 MB | 91.3 MB |
| citm_catalog.json, time | 93.8 ms | 13.6 ms | 13.9 ms | 5.47 ms |
| citm_catalog.json, allocated | 783 MB | 71.9 MB | 74.4 MB | 12.3 MB |

Next, to see what upgrading costs and gains in practice, I built ten
prominent packages that depend on Megaparsec with 9.8.3 and with Megaparsec
10, using GHC 9.14.2, and measured their parsers with Lynceus. `mmark`,
`stache`, and `modern-uri` now come with Lynceus benchmarks; for the others
I added one that parses real inputs (the Dhall Prelude and test suites,
nixpkgs, Dockerfiles, TOML and Org files, and a sample hledger journal) as
well as truncated copies of them, so that error paths count too. The table
shows how many lines of each library had to change to upgrade to Megaparsec
10 and how allocations and retired instructions changed, as the geometric
mean over the parsing benchmarks:

| Package | Lines changed | Allocations | Instructions |
|---|---:|---:|---:|
| Dhall 1.42.3 | 0 | −3.6% | −18.2% |
| hledger-lib 2.0 | +9 −28 | −10.8% | −8.0% |
| MMark 0.1.0.2 | +18 −26 | −12.0% | −14.2% |
| stache 2.5.0 | +1 −1 | −40.4% | −22.3% |
| modern-uri 1.0.0.0 | 0 | −5.6% | +0.4% |
| nixfmt 1.5.0 | 0 | −2.1% | −12.7% |
| language-docker 16.0.1 | +4 −4 | −8.9% | −18.4% |
| tomland 1.3.3.3 | 0 | −32.3% | −27.2% |
| toml-reader 0.3.0.0 | 0 | −12.0% | −9.9% |
| org-mode 2.1.0 | 0 | −17.2% | −12.9% |

## Indentation-sensitive parsing, redone

For years I had been saying that Megaparsec supports indentation-sensitive
parsing. *But how well, and who is using it?* By the time I started on
Megaparsec 10, I was not the same person as the 23-year-old Haskell
enthusiast I was when I first unleashed `indentGuard` and friends on the
world. I had my doubts about the whole approach.

So, I tasked my agents with several lines of research:

1. Estimate the adoption of the existing machinery.
2. Make an overview of what real users end up doing to handle
   indentation-sensitive parsing in Haskell.
3. Make an overview of how this problem is solved in other languages.
4. Survey the relevant research papers.

Right. After 11 years, let's do it properly. But as they say, better late
than never. The results confirmed my suspicions: the adoption of the old
helpers was insignificant.

Languages with real layout rules bypass the combinators:

| Project | Approach |
|---|---|
| [Unison][unison] | Megaparsec lexer with a column stack emits virtual open, separator, and close tokens; the parser runs over a token Stream |
| [Elara][elara] | Alex lexer emits INDENT, DEDENT, and LINESEP; Megaparsec parses tokens |
| [hpython], [aihc-parser] | Megaparsec tokenizer, then a pure layout pass |
| [Idris 1][idris-1] | Own indentation and brace stacks; `)` and `in` close implicit blocks |
| [Morloc][morloc] | Left for a hand-written lexer and happy: "Megaparsecs sanctioned approach… quickly become bloated and broken" |

Those that do use them are typically parsers of configuration and data
formats: [persistent] entity definitions, [fossa-cli] lock files, and [slab]
templates.

As a result of this evaluation, I removed the old indentation combinators
altogether and instead added a new module, `Text.Megaparsec.Layout`, which
implements the *offside rule* that Peter Landin introduced in [The Next 700
Programming Languages][next-700]. This is a tried and true approach that is
used by Haskell, Python, F#, and Lean 4, among others.

Lean 4's parser in particular keeps a reference position in scope and checks
columns against it without consuming input, much like
`Text.Megaparsec.Layout` does. Hutton and Meijer [described the same design
for monadic parser combinators][hutton-meijer] in 1996, and Adams and
Ağacan, who [brought it to Parsec][adams-agacan] in 2014, ported the parser
of Idris to their combinators. That halved its indentation code and fixed
real layout bugs, and with indentation checked once per lexeme on both
sides, the new parser was only 7% slower than the original with its
hand-written checks.

In Megaparsec 10 the check lives in the lexer. Every token parser is wrapped
in `Layout.onside`, and a single space consumer skips white space after
tokens, newlines included:

```haskell
lexeme :: Parser a -> Parser a
lexeme = L.lexeme sc . Layout.onside
```

With that, here is a complete parser for a tiny Haskell-like language with
`where` and `let` blocks. `symbol`, `keyword`, and `identifier` are defined
with `lexeme` as usual, and `identifier` rejects the keywords:

```haskell
data Binding = Binding String Expr [Binding]

data Expr = Var String | App Expr Expr | Let [Binding] Expr

program :: Parser [Binding]
program = sc *> bindings <* eof

bindings :: Parser [Binding]
bindings = toList <$> Layout.block binding

binding :: Parser Binding
binding =
  Binding
    <$> identifier
    <* symbol "="
    <*> expr
    <*> option [] (keyword "where" *> bindings)

expr :: Parser Expr
expr =
  choice
    [ Let <$> (keyword "let" *> bindings) <*> (keyword "in" *> expr),
      foldl1 App <$> some atom
    ]

atom :: Parser Expr
atom = Var <$> identifier <|> parens expr

parens :: Parser a -> Parser a
parens p = symbol "(" *> Layout.exempt (p <* symbol ")")
```

Nothing here says where a block ends. `Layout.block` parses items aligned at
the column of the first one, an item continues on lines indented further
than its first token, and the block ends as soon as the next token cannot
start another item. It accepts programs like this one:

```haskell
f = g ys zs
  where ys = map h
          xs
        zs = let as = ys in as
```

The `where` block starts in the middle of a line, `xs` continues the binding
of `ys` because it is to the right of `ys`, and `in` closes the `let` block
on the same line because it cannot start another binding. Between
parentheses, `Layout.exempt` lifts the rule, so an argument may continue
anywhere.

When a line is misindented, the error says which columns would work:

```haskell
f = g ys
  where ys = map h xs
       zs = ys
```

```megaparsec
3:8:
  |
3 |        zs = ys
  |        ^
unexpected 'z'
expecting end of input or indentation equal to 1 or at least 9
```

`zs` could start a new top-level binding at column 1, a new binding of the
`where` block at column 9, or continue the binding of `ys` further to the
right. Inside a `let`, we get the following error mentioning `in` as another
possibility compared to the `where` case above, while indention equal to 1
is no longer proposed:

```haskell
f = let ys = map h xs
       zs = ys
    in zs
```

```megaparsec
2:8:
  |
2 |        zs = ys
  |        ^^
unexpected "zs"
expecting "in" or indentation at least 9
```

The old combinators checked indentation only where the user called them, and
they consumed white space before checking, which is why serious language
implementations went around them. The parser above needs only three
functions from `Text.Megaparsec.Layout`, and the larger Python-like and
Haskell-like parsers in [megaparsec-10-examples][megaparsec-10-examples] are
similarly straightforward.

## Using Megaparsec with external lexers

Another pain point in Megaparsec was using it with external lexers like
Alex. Megaparsec got somewhat better at this over time, but version 9 was
still awkward.

The key weakness was that the position-advancing machinery was designed for
tokens that are bytes or characters of ~~fixed~~ (sorry Unicode, I don't
mean to neglect you!) predictable width, not for arbitrary spans in the
input stream. `reachOffset` and `reachOffsetNoLine`, the methods of
`TraversableStream` in charge of calculating source positions, returned the
position of the next token, but not the end of the last parsed token. The
new `reachOffsetEnd` method provides that missing piece of information. It
is available during parsing via `getEndPos`:

```haskell
-- | Return the position where the last consumed token ends. For streams of
-- characters it is the same as 'getSourcePos', but for streams of tokens
-- from a lexer it does not include the white space after the last token,
-- so 'getSourcePos' and 'getEndPos' around a parser give its span.
--
-- @since 10.0.0
getEndPos :: (TraversableStream s, MonadParsec e s m) => m SourcePos
```

The error-displaying machinery makes use of this as well. Instead of asking
the stream how wide the unexpected tokens are (with the `tokensLength`
method of `VisualStream`, which defaulted to the number of tokens and is now
gone), errors of both kinds, trivial and fancy, use `reachOffsetEnd` to find
where the offending tokens end and underline exactly the columns that they
occupy. It does not matter what the tokens are: as long as the stream
implements `reachOffsetEnd` correctly, the rest of the library plays nicely
with it.

To further simplify using Megaparsec with external lexers, the new
`Text.Megaparsec.TokenStream` module is provided. Its API is minimal:

```haskell
-- | Make a 'TokenStream' from source text and the tokens that a lexer
-- produced from it, each with the position where it starts and the
-- position right after it ends.
tokenStream ::
  -- | Source text
  T.Text ->
  -- | Tokens with the positions where they start and end
  [(SourcePos, t, SourcePos)] ->
  TokenStream t
```

`TokenStream` makes it easy to plug in the tokens from your lexer and get a
`Stream` that will just work™. A complete example of a Haskell-like language
parsed with Alex and Megaparsec can be found in [megaparsec-10-examples].

Finally, let's take a look at a few examples that demonstrate the new logic.
They come from that parser, which takes its tokens from an Alex lexer. An
unexpected token is underlined in full, however many characters it spans,
and it is shown according to the stream's `VisualStream` instance:

```haskell
f :: "String"
```

```megaparsec
Main.hs:1:6:
  |
1 | f :: "String"
  |      ^^^^^^^^
unexpected string "String"
expecting type
```

Keywords are tokens too:

```haskell
f x = case x of
  Just y -> y
  Nothing -> then
```

```megaparsec
Main.hs:3:14:
  |
3 |   Nothing -> then
  |              ^^^^
unexpected "then"
expecting expression
```

An error at the end of input points right after the last token rather than
at the end of the file, since the blank line and the comment that follow
are not tokens:

```haskell
f x = if x then "yes" "no"

-- the end
```

```megaparsec
Main.hs:1:27:
  |
1 | f x = if x then "yes" "no"
  |                           ^
unexpected end of input
expecting "else", '(', '[', constructor, integer, operator, string, or variable
```

Tabs are expanded in the offending line, and the pointer still lands under
the right token. This line has a tab after `=` and another one after `+`:

```haskell
f x =	x +	* 2
```

```megaparsec
Main.hs:1:17:
  |
1 | f x =   x +     * 2
  |                 ^
unexpected "*"
expecting "\\", "case", "do", "if", "let", '(', '[', constructor, integer, string, or variable
```

The underline is measured in columns too, so a token with a tab inside is
underlined across the whole width of the tab, up to its closing quote:

```haskell
f :: "ab	c"
```

```megaparsec
Main.hs:1:6:
  |
1 | f :: "ab        c"
  |      ^^^^^^^^^^^^^
unexpected string "ab\tc"
expecting type
```

I want to thank [@Lev135][lev-135] who did not give up on using Megaparsec
with external lexers, nudged me again and again about these issues, and
proposed candidate designs for solutions.

## Documentation and the tutorial

Last but not least, the documentation has been reviewed and updated to
reflect the current state of the library, to ensure coherence, and to fix
obsolete fragments that I had overlooked in the past. Sadly, there were
quite a few because of the many changes and redesigns the library went
through over time. This kind of documentation audit is another great fit for
AI.

The [Megaparsec tutorial][tutorial] has been revised for Megaparsec 10 as
well.

## Conclusion

In my opinion, Megaparsec 10 is Parsec-style parsing taken to its logical
conclusion. This is the biggest and the best release to date. It closes the
remaining design gaps and should provide good value for both new and
existing users in a wide range of parsing tasks. I am only sorry that it
took so long and that there was a relatively dry period in Megaparsec's
evolution in the last few years. But I hope you agree that coming back to it
and making it what it should have been is better than doing nothing at all.

The changes presented in this post are only a slice of what shipped in
version 10. They were selected in order to make an enjoyable and coherent
story that reads like a blog post. The full list of changes can be found, as
usual, in the [changelog].

I have to be frank: this release would not have been possible without AI.
The main constraint is not that I am not clever enough; I simply do not have
the time anymore. At this stage in my life and career I cannot spend hours
and hours outside of my paid work in order to get some implementation
details right or to tune performance to perfection. AI does it and it does
it very well—its first attempt at a problem is often better than what mine
would have been. In some areas it is spectacular, but in others it is still
not great. High-level design is not its strong suit, at least not by
default. AI works best when it is correctly constrained, and setting up the
right constraints is a big part of software engineering—that hasn't changed.
AI also tends to pile on top rather than rethink and seek
simplifications—another reason to stay vigilant while using it, which I hope
I did while preparing this release.

I understand the tension that the Haskell community has with AI. I think it
has to do with the kind of people Haskell attracts—people who care about
their code and take it as a form of art. We humans need something to be
proud of, and it would seem that AI is taking it away from us. My position
is that, for now at least, that *something* can still be intention and
judgment, which is what I, as its human maintainer, contributed to
Megaparsec 10.

Happy parsing!

[tilia]: https://github.com/mrkkrp/tilia
[performance-regression]: https://github.com/mrkkrp/megaparsec/issues/612
[lynceus]: https://github.com/mrkkrp/lynceus
[lynceus-hackage]: https://hackage.haskell.org/package/lynceus
[perf-events]: https://en.wikipedia.org/wiki/Perf_%28Linux%29
[megaparsec-10-comparative-benchmarks]: https://github.com/mrkkrp/megaparsec-10-comparative-benchmarks
[unison]: https://github.com/unisonweb/unison/blob/HEAD/unison-syntax/src/Unison/Syntax/Lexer/Unison.hs
[elara]: https://github.com/ElaraLang/elara/blob/HEAD/src/Elara/Parse/Indents.hs
[hpython]: https://github.com/qfpl/hpython/blob/master/src/Language/Python/Internal/Lexer.hs
[aihc-parser]: https://hackage.haskell.org/package/aihc-parser-8.0.1.0/src/src/Aihc/Parser/Lex/Layout.hs
[idris-1]: https://hackage.haskell.org/package/idris-1.3.4/src/src/Idris/Parser/Helpers.hs
[morloc]: https://github.com/morloc-project/morloc/commit/5a4b4ba2dc64b4fad1a43863e6450c797629d65f
[persistent]: https://hackage-content.haskell.org/package/persistent-2.18.1.0/src/Database/Persist/Quasi/Internal/ModelParser.hs
[fossa-cli]: https://github.com/fossas/fossa-cli/blob/HEAD/src/Strategy/Ruby/GemfileLock.hs
[slab]: https://hackage.haskell.org/package/slab-0.0.3.0/src/src/Slab/Parse.hs
[next-700]: https://doi.org/10.1145/365230.365257
[hutton-meijer]: https://people.cs.nott.ac.uk/pszgmh/monparsing.pdf
[adams-agacan]: https://doi.org/10.1145/2633357.2633369
[megaparsec-10-examples]: https://github.com/mrkkrp/megaparsec-10-examples
[lev-135]: https://github.com/Lev135
[tutorial]: /tutorial/megaparsec.html
[changelog]: https://github.com/mrkkrp/megaparsec/blob/master/CHANGELOG.md#megaparsec-1000

***

> footnotes
>
> 1. But isn't there already something like Lynceus? My question exactly. I
>    did not really want to make another Haskell package—that wasn't the
>    goal. I simply could not find anything with the functionality I needed.
>    `tasty-bench` and the like measure time, so their results are affected
>    by the machine's load, which makes them unreliable in multi-agent
>    workflows, and they simply take forever to run. `tasty-papi` counts
>    instructions, but needs `libpapi`, has no check against previously
>    recorded results, and solves a different problem in general:
>    `tasty-papi` is a diagnostic tool, whereas `lynceus` is more of a
>    regression test for performance.
