Work in progress, no results yet.

# fortran-bug-checks

Which check catches a harmless-looking bug in modernized Fortran?

This repository takes ten routines from the SLATEC library, rewrites them in modern Fortran, and plants bugs in the rewrite.
Three checks then try to catch the bugs.
The idea comes from [An Agentic Workflow for Legacy HPC Modernization](https://arxiv.org/abs/2608.12249).
In that work, a packed integer was stored in an array declared `REAL`.
The code compiled, about 10,000 random trials never reached the path, and the first standard whole-program test caught the error.

## The number, the baseline and the failure rule

These three lines were written before the first run and do not change.

- **Number:** the share of planted bugs that escape each check, compared bit for bit with the original code.
- **Baseline:** random tests, 10,000 independent calls per routine.
- **Failure rule:** the experiment fails if random tests catch every bug.

## The three checks

All three compare result bits against the original routines.
They differ only in the inputs and call sequences that they use.

| Check | Inputs |
| --- | --- |
| random | 10,000 independent calls per routine, documented argument ranges, fixed seed |
| boundary | a short list per routine, made only from its documentation |
| whole programs | SLATEC quick-check programs, which we did not write |

All three checks are committed before the first bug is planted, and they do not change afterwards.
A bug counts only if a separate search finds an input where its result differs from the original.

## Third-party code and licenses

| Files | Source | License |
| --- | --- | --- |
| `original/` (10 routines) | [netlib.org/slatec/src](https://netlib.org/slatec/src/), SLATEC 4.1 | public domain, [SLATEC guide](https://netlib.org/slatec/guide) section 4 |
| `third_party/slatec/src/` (routines that those need) | same | same |
| `third_party/slatec/chk/` (quick-check programs) | [netlib.org/slatec/chk](https://netlib.org/slatec/chk/) | same |

The guide says: "The Library is in the public domain and distributed by the Energy Science and Technology Software Center."
The third-party files are unchanged.
Their author names stay in their prologues.
Every prologue names SLATEC as its library, and no file carries a copyright or license notice of its own.

Our own code is under the MIT license.

## Related work

- [VIT](https://github.com/NatLabRockies/vit) translates Fortran to C++ one function at a time and checks each step against calls captured from a real run.
- [NecroFort](https://github.com/hvmathan/necrofort) ports Fortran 77 to Rust and tests it against gfortran with property tests.
- [LAFT](https://github.com/NCAR/LAFT) translates a Fortran weather scheme to JAX and validates it against the Fortran reference.

Those projects translate code.
This one does not judge a translator.
It measures the checks: it plants known bugs and counts which checks miss them.
