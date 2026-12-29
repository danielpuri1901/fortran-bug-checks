# fortran-bug-checks

**Which tests catch the bugs that slip in when old code is rewritten?**

A lot of science still runs on old Fortran code.
When somebody rewrites it, a small mistake can change the results, and nobody notices.
In this project, an AI agent rewrote ten old math routines.
Then it added bugs on purpose, and 185 of them changed a result.

**Result:**

| Test | Bugs missed, of 185 |
|---|---|
| edge cases from the manual | 2 |
| 10,000 random inputs per routine | 43 |
| the test programs that come with the library | 65 |

**Why Fortran:** Fortran is from 1957 and is one of the oldest languages still in use.
The European weather center makes its forecasts with it.

**Limit:** the same AI agent wrote the bugs and the edge cases, so the 2 looks better than it is.

<details>
<summary>How to run it, all numbers, and how it was tested</summary>

Which check catches a harmless-looking bug in modernized Fortran?

## Result

An AI agent rewrote ten SLATEC routines in modern Fortran, then planted 390 bugs in the rewrite by fixed rules.
64 did not compile.
185 of the rest have a proven wrong output, and the table counts those.

| Check | Bugs that escape | Share |
| --- | --- | --- |
| random tests (baseline) | 43 of 185 | 23.2% |
| boundary tests from the documentation | 2 of 185 | 1.1% |
| SLATEC quick-check programs | 65 of 185 | 35.1% |

Random tests did not catch everything, so the failure rule did not trigger.

In the paper, the whole-program tests won and random tests missed the bug.
Here the whole programs miss more than the random tests.
One reason is size: the paper used 51 tests of a large package, and we used three small test programs.
So "run the real program" helps only as far as the program reaches the changed code with the right values.

Do not read 1.1% as a general property of boundary tests.
The same agent wrote them and the bug generator, it knew the six kinds of bug at that time, and many planted bugs sit exactly on a boundary.
The quick-check programs are the one check that the agent did not write.

What random tests and whole programs miss is different:

- Whole programs catch 12 bugs that random tests miss.
- Random tests catch 34 bugs that whole programs miss.
- 31 bugs escape both, and boundary tests catch all 31.

Of the 43 bugs that random tests miss, 41 need an input that is exactly some value, such as a knot, a limit or zero.
One needs a value below about 1e-45, and one needs a second call.
[`random_misses.csv`](random_misses.csv) has one line for each.

No bug escapes all three checks.
Boundary tests alone catch 31 bugs, random tests alone 2, and whole programs alone none.
The two bugs that boundary tests miss are a local copy of a shared variable in `DXRED` and one changed sign test in `DXADD`.

## By kind of bug

"Escape" counts are out of the bugs with a proven wrong output.

| Kind | Planted | Do not compile | No difference found | Wrong output | Escape random | Escape boundary | Escape programs |
| --- | --- | --- | --- | --- | --- | --- | --- |
| wrong type | 106 | 35 | 49 | 22 | 1 | 0 | 12 |
| implicit typing | 45 | 26 | 5 | 14 | 1 | 0 | 2 |
| shared memory | 54 | 0 | 1 | 53 | 0 | 1 | 4 |
| SAVE | 21 | 0 | 6 | 15 | 0 | 0 | 5 |
| single precision | 52 | 3 | 46 | 3 | 1 | 0 | 0 |
| limits | 112 | 0 | 34 | 78 | 40 | 1 | 42 |
| all | 390 | 64 | 141 | 185 | 43 | 2 | 65 |
| mean of the six shares | | | | | 16.1% | 0.5% | 27.3% |

Limit bugs drive the random result: 40 of the 43 misses.

Most single-precision bugs change nothing, because constants such as 1.0 are exact in both precisions.

## Other measurements

| Measurement | Bugs that escape | Share |
| --- | --- | --- |
| random tests with a relative tolerance of 1e-6 instead of bits | 48 of 185 | 25.9% |
| only what the quick checks print, print level 3 | 84 of 185 | 45.4% |
| only what the quick checks print, print level 1 | 101 of 185 | 54.6% |

`gfortran -Wall -Wextra -Wconversion` adds a warning for 56 of the 185.
It warns for all 22 wrong-type and all 14 implicit-typing bugs, but for only 2 of the 78 limit bugs and none of the SAVE bugs.

The witness search found 182 of the 185.
The other 3 were caught by a check only.
"No difference found" does not mean that a bug is harmless.

## What Fortran made easier, and where it did not help

The compiler rejected 64 bugs before any test ran, mostly through kind rules and module interfaces.
For example, this planted bug does not compile:

```fortran
real :: it                    ! was: integer
...
lgtemp(i) = mod(it, 1000)     ! Error: 'a' and 'p' arguments of 'mod' intrinsic must have the same type
```

This needs `-std=f2008`.
23 of the 64 messages name a GNU or legacy extension.
I expect plain `gfortran` to accept most of those, but I did not test it.

The same kind of bug compiles when no statement mixes the two kinds:

```fortran
integer(2) :: ka1             ! was: integer
ka1 = ka/m                    ! compiles, and overflows when ka/m is 32768
```

Nothing in the language helps with a `<` that must be `<=`.

## How to run

You need Linux with `gfortran`, `gcov`, `objcopy` and `patch`.
The results come from gfortran 13.3 on Ubuntu 24.04.

```sh
python3 tools/run.py selftest      # clean code passes, a deliberate break is caught
python3 tools/plant.py             # writes bugs/*.patch
python3 tools/run.py measure 0 1   # all bugs in one go, takes a long time
python3 tools/run.py report        # writes results/bugs.csv and results/summary.json
```

[The workflow](.github/workflows/measure.yml) does the same in 16 parallel jobs, and fails if a new run differs from the committed results.

## Limits

- One rewrite, one author. The same AI agent wrote the modern code, the random and boundary checks and the bug generator.
- Planted bugs are not a sample of real bugs.
- Ten routines, one compiler, one set of flags.
- The quick checks are small programs. The paper used a much larger test suite.

## How the experiment works

This repository takes ten routines from the SLATEC library, rewrites them in modern Fortran, and plants bugs in the rewrite.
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

Four limits follow from the design.

- The random inputs have log-uniform magnitudes and indices, not uniform ones. This makes the baseline stronger.
- Independent random calls cannot test state between calls. `DBSPVN` is only called with `INDEX=1` and `DINTRV` with `ILO=1`. This holds by construction, and it is the point of the baseline.
- `DXSET` acts once per process, so the random check uses 100 processes with one random setup each.
- None of the ten routines uses `EQUIVALENCE`. The shared-memory bugs are about `COMMON` only.

A second measurement, not the main number, compares only what the quick-check programs print and their exit code.
The main whole-program check is stricter than a user's view, because it logs the bits of the calls that the quick checks and SLATEC library code make into the ten routines, not calls between the ten.
We run the programs at print level 1 (quiet) and 3 (the most) for this measurement.

All three checks are committed before the first bug is planted, and they do not change afterwards.
They are frozen at commit [`0ed29a8`](https://github.com/danielpuri1901/fortran-bug-checks/commit/0ed29a8), where the clean modern code first gave the same bits as the original ([run](https://github.com/danielpuri1901/fortran-bug-checks/actions/runs/52273455438)).
No bug was planted before it.

## The paper and this experiment

| Item | Paper | Here | Gap |
| --- | --- | --- | --- |
| Code | GAMESS integral routines, 56,448 lines | ten SLATEC routines | far smaller, and numerical library code, not a chemistry kernel |
| Who rewrites | AI agents | one rewrite by an AI agent | this does not measure a translator |
| Bugs | the defects that happened | planted, six kinds | planted bugs are not a sample of real defects |
| Random check | about 10,000 trials per synthetic driver | 10,000 independent calls per routine, fixed seed | same idea |
| Extra check | none | boundary cases from the documentation | new here |
| Whole programs | 49 standard tests and 2 more calculations | SLATEC quick-check programs | much smaller programs |
| Comparison | chemistry-relevant lines, bit for bit | output bits of the calls into the ten routines, not calls between them | finer than printed output |

Run settings: `-O1 -ffp-contract=off`, `-std=legacy` for the originals, `-std=f2008` for the modern code, and `-finit-integer=-858993460 -finit-real=snan -finit-logical=true` for both, so that a lost value gives the same result on every run.

## How the bugs are planted

These rules were written before the first bug existed.

`tools/plant.py` applies each rule at every matching site in the four modules of `modern/`.
One bug changes one thing: one statement, one declaration, or one name in one routine.
Each bug is a patch file in `bugs/`.

| Kind | Rule |
| --- | --- |
| wrong type | An integer that holds a packed, split or scaled value becomes default `REAL`, and in a second bug a 16-bit integer. |
| implicit typing | One variable loses its declaration and its module loses `IMPLICIT NONE`, where the I-N rule gives the name another type or kind. |
| shared memory | Two neighbours of the same type in a former `COMMON` block swap places in one routine, or one routine gets a local copy of a shared variable. |
| SAVE | A needed `SAVE` is lost, or a local variable gets an initial value in its declaration and so keeps its value between calls. |
| single precision | The constants of one statement lose `_dp`. |
| limits | One loop limit or one size comparison is off by one. |

A bug that does not compile is dropped and counted by rule.

A bug counts only with a witness: a legal call, or sequence of calls, inside the documented contract, where the output bits differ from the original.
A separate program (`tools/witness.f90`) searches for witnesses with its own seeds.
A bug that one of the three checks catches also has a witness, and the results say how many the search missed.
A bug without a witness is listed as "no difference found", which does not mean that it is harmless.

The main number is the share that escapes each check, over all bugs with a witness.
Limits and constants have many sites, so the results also give the share per kind and the plain mean over the six kinds.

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
The prologues of `DBSPVN` and `DINTRV` say that Carl de Boor wrote them and D. E. Amos modified them.
The other routines are by Amos (`DGAMLN`), Lozier and Smith (the six extended-range routines) and Jones (`J4SAVE`).
`support/machine.f90` is ours, because SLATEC ships its machine constants commented out.

Our own code is under the MIT license.

## Related work

- [VIT](https://github.com/NatLabRockies/vit) translates Fortran to C++ one function at a time and checks each step against calls captured from a real run.
- [NecroFort](https://github.com/hvmathan/necrofort) ports Fortran 77 to Rust and tests it against gfortran with property tests.
- [LAFT](https://github.com/NCAR/LAFT) translates a Fortran weather scheme to JAX and validates it against the Fortran reference.

Those projects translate code.
This one does not judge a translator.
It measures the checks: it plants known bugs and counts which checks miss them.

</details>
