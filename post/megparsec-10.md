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
technical debt. I wanted version 10 to be faster and use less memory by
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
Lynceus benchmark takes one second to run.

## Performance improvements

TODO

## Parse errors

TODO

## Indentation-sensitive parsing, redone

TODO

## Using Megaparsec with external lexers

TODO

## On AI

TODO

## Conclusion

TODO

[tilia]: https://github.com/mrkkrp/tilia
[lynceus]: https://github.com/mrkkrp/lynceus
[lynceus-hackage]: https://hackage.haskell.org/package/lynceus
[perf-events]: https://en.wikipedia.org/wiki/Perf_%28Linux%29
