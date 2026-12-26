---
title: Megaparsec 10
desc: Megaparsec 10 is now available. The article talks about how it was made and the most important changes.
date:
  published: December 30, 2026
tag: haskell
---

In the second half of 2026 I returned to actively writing Haskell in my
spare time. So far I blogged about [Tilia][tilia], but that's not the only
project I've been working on. In parallel with Tilia I used AI to revise all
my Haskell libraries in order to improve their performance, fix bugs, and
address some long-standing feature-requests. New versions of `req`, `mmark`,
`zip`, `modern-uri`, `parser-combinators`, and other popular libraries have
recently been released. Some of these projects only now fully became what I
originally intended and I am very happy with the results.

One library took longer. Megaparsec dates back to pretty much the time when
I first started writing Haskell seriously. It has seen many redesigns, but
there wasn't a new major release since 2020—that's how old Megaparsec 9 is!
Megaparsec 9 wasn't particularly innovative either, so the most recent big
redesign of Megaparsec happened in November 2019. To be clear, Megaparsec
was never abandoned and saw 5 new releases in 2026 alone (excluding 10.0.0).
The 9.x.x line spans 6 years and was mostly about little tweaks here and
there plus building genuinely new Unicode capabilities. But even though
Megaparsec has got some things right, it also got a few things wrong—it is
obvious in retrospect and I am first to admit it. Those are the things
Megaparsec 10 aims to fix.

## Lynceus

Megaparsec 10 did not start with new features, it started with addressing
technical debt. TODO elaborate what else constituted technical debt?

I wanted version 10 to be faster and use less memory by
default for most users, but first I needed a robust way to judge what my
changes did to performance. Like most of my projects Megaparsec used `weigh`
and `criterion` for benchmarking. I have to admit that I never enjoyed using
`criterion` because a comprehensive `criterion` benchmark would take a very
long time to finish and the results were not certain for small differences.
In practice I'd run `criterion` benchmarks rarely and kind of mistrusted
them anyway. There is nothing very wrong with `weigh`, except I believe both
allocations and instructions have to be judged together rather than belong
to different separate benchmarks.

Fortunately, by the time I started working on Megaparsec 10 I already had a
solution to benchmarking I was happy with—[Lynceus][lynceus]. That project
germinated inside Tilia. With Tilia, I wanted to iterate quickly and have
precise feedback about performance implications of every change, even when I
ran several agents in parallel. This led to this new framework that both
measures allocations and retired instructions in user space via
[perf_events][perf-events] on Linux. Both allocations and instruction counts
are reproducible to a fraction of a percent and independent of the machine's
load, so they can be recorded and checked against like a golden test. This
framework is now released on Hackage as [`lynceus`][lynceus-hackage] and it
is the mechanism by which I keep performance of all my projects in check. A
Lynceus benchmark typically takes one second to run.

## Compatibility and performance

TODO

The same CSV, log, and JSON parsers in Parsec, Attoparsec, Megaparsec, and
Flatparse, each written the way its library is meant to be used, take this
long and allocate this much on real documents: 8.8 MB of airport codes in
CSV, 3.3 MB of a web server's access log, and the three JSON documents of
nativejson-benchmark:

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

To see what upgrading costs and gains in practice, I built ten prominent
packages that depend on Megaparsec with 9.8.3 and with Megaparsec 10, using
GHC 9.14.2, and measured their parsers with Lynceus. MMark, stache, and
modern-uri come with Lynceus benchmarks; for the others I added one that
parses real inputs (the Dhall Prelude and test suites, nixpkgs, Dockerfiles,
TOML and Org files, and a sample hledger journal) as well as truncated
copies of them, so that error paths count too. The table shows how many
lines of each library had to change and how allocations and retired
instructions changed, as the geometric mean over the benchmarks that parse:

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

The changes were: building `State` and `PosState` by updating
`initialState` and `initialPosState` instead of with record syntax, since
both types have new fields (hledger-lib, MMark; most of the lines removed
from hledger-lib are CPP for Megaparsec versions before 8 that this made
unnecessary); `sourceColumn <$> getSourcePos` instead of the removed
`indentLevel` (MMark, stache); type applications instead of `Proxy` for
`showTokens` and the new polarity index of `ErrorItem` (MMark); and `string`
around string literals used as parsers, since `ParsecT` is no longer an
instance of `IsString` (language-docker). The one regression is in
modern-uri, which rejects malformed input such as an invalid IPv6 address
with up to 93% more instructions; that is why its mean is slightly positive.

## Indentation-sensitive parsing, redone

TODO

## Using Megaparsec with external lexers

TODO

## More on parse errors

TODO

## Documentation and the tutorial

Finally, the documentation has been reviewed and updated to reflect the
current state of the library, ensure coherence, and to fix certain obsolete
fragments that I overlooked in the past. Sadly, there were quite a few
because of the many changes and re-designs the library went through over
time. This kind of documentation audit is another great fit for AI.

## Conclusion

Megaparsec 10 is Parsec-style parsing taken to its logical conclusion. This
is the biggest and the best release to date. It closes the remaining design
gaps and should provide good value for both new and existing users in a wide
range of parsing tasks. I am only sorry that it took so long and there was a
relatively dry period in Megaparsec's evolution in the last few years!

I have to be frank, this release would be possible without AI. The main
constraint is not that I am not clever enough, I simply do not have the time
anymore. At this stage in my life and career I cannot spend hours and hours
outside of my paid work in order to get some implementation details right or
to tune performance to perfection. AI does it and it does it very well—its
first attempt at a problem is often better than what mine would have been.
Seriously. In some areas it is spectacular, but in others it is still not
great. High-level design is not its strong suit, at least not by default. AI
works best when it is correctly constrained and setting up right constraints
is a big part of software engineering—that hasn't changed. Another
interesting aspect of AI is that it tends to pile on top rather than rethink
and seek simplifications—another reason to stay vigilant while using it.

I understand the tension that the Haskell community has with AI. I think it
has to do with the kind of people Haskell attracts—people who care about
their code and take it as a form of art. We humans need something to be
proud of and it would seem that AI is taking it away from us. My position is
that for now, at least, that *something* still can be intention and
judgment, which is what I, as its human maintainer, contributed to
Megaparsec 10.

Happy parsing!

[tilia]: https://github.com/mrkkrp/tilia
[lynceus]: https://github.com/mrkkrp/lynceus
[lynceus-hackage]: https://hackage.haskell.org/package/lynceus
[perf-events]: https://en.wikipedia.org/wiki/Perf_%28Linux%29
