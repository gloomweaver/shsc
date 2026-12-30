# Results

How the run time came down in December 2026, idea by idea: [speed.md](speed.md).

## Large programs, version 0.3.3, 2026-12-30

A build after an edit in the program's own module, in the same VM with other work in it.
CPU time is that of all cores, memory the peak of the compiler itself, size that of the
stripped program. `web`, `splices` and `server` are in `tools/packages-check`, `pandoc` is a
program that converts Markdown to HTML with the library.

| | 0.3.0: CPU, memory, size | 0.3.2 | 0.3.3 |
| --- | --- | --- | --- |
| web | 2.9 s, 567 MB, 8.4 MB | 3.8 s, 618 MB, 9.1 MB | 3.0 s, 370 MB, 8.2 MB |
| splices | 4.4 s, 862 MB, 6.8 MB | 4.0 s, 726 MB, 7.3 MB | 4.0 s, 515 MB, 6.5 MB |
| server | does not compile | 3.8 s, 747 MB, 6.9 MB | 3.7 s, 530 MB, 5.9 MB |
| pandoc | does not compile | 24.1 s, 2459 MB, 59.8 MB | 20.7 s, 1443 MB, 50.6 MB |
| web `-O` | 60 s, 583 MB, 10.8 MB | 69 s, 694 MB, 11.3 MB | 65 s, 529 MB, 11.4 MB |
| splices `-O` | 42 s, 845 MB, 9.0 MB | 45 s, 817 MB, 9.3 MB | 45 s, 514 MB, 9.3 MB |
| server `-O` | does not compile | 41 s, 754 MB, 8.4 MB | 40 s, 532 MB, 8.4 MB |

`-O` starts several clangs at a time, whose memory is not counted here. For pandoc they
need more than 9 GB together, with 0.3.2 as with 0.3.3, so that build was not finished.

After 0.3.6 the C is in files of at most 6 MB, and only as many clangs run at once as fit
into the memory that is free, also within a container's limit. A program with all of
`ghc-lib`, 220 MB of C, then builds with `-O` within 6 GB (4.1 GB at the peak, 6 minutes on a
busy machine). Before, it would have needed about 25 GB.

nofib, run times relative to `ghc -O1`: 1.43 for `shsc build` and 1.16 for `shsc build -O`,
about the same as in 0.3.1. With 0.3.4 they are 1.27 and 1.08 (30 December 2026, best of 3
runs, with other work in the VM). Side by side with 0.3.4 (`tools/speed.py`, CPU time, 70
programs), 0.3.5 went from 1.07 to 1.03 with `-O`, and from 1.31 to 1.34 without.

## Version 0.3.1 against GHC, 2026-12-30

`tools/nofib.py bench`, measured as described in the next section, with more other work
in the VM.

| geometric mean of 73 programs | compile time | run time | program size |
| --- | --- | --- | --- |
| `ghc -O0` | 296 ms, 1.3x faster | 132 ms, 3.2x slower | 7.9 MB, about the same |
| `ghc -O1` (baseline) | 394 ms | 41 ms | 7.6 MB |
| `shsc build` | 44 ms, 9.0x faster | 60 ms, 1.5x slower | 0.36 MB, 21x smaller |
| `shsc build -O` | 395 ms, about the same | 49 ms, 1.2x slower | 0.44 MB, 17x smaller |

The mean ratio of run times is 1.45 for `shsc build` and 1.18 for `shsc build -O`; it was
1.78 and 1.56 in 0.1.0. Peak memory: 12.0, 10.7, 10.0 and 9.3 MB.

- Of 69 programs that take 20 ms or more with `ghc -O1`, 26 are at least as fast with
  `shsc build -O`, and 11 with `shsc build`. Furthest behind with `-O`: integrate 4.9 times,
  cryptarithm2 3.5 times, gen_regexps and dom-lt 3.3 times.
- What made the difference: overloaded recursive functions are specialised, loops over a
  list that another loop makes need no list, `INLINE` and `UNPACK` pragmas count, strict
  fields hold machine values without a box, and, only with `-O`, loops get versions for
  what they have just built.

<details><summary>All programs</summary>

```
                                            -O0                              -O1                             shsc                           shsc-O
program         compile      run  memory   size  compile      run  memory   size  compile      run  memory   size  compile      run  memory   size
bernouilli       0.252s   0.068s    11.7   7.66   0.344s   0.041s    11.4   7.37   0.070s   0.033s    18.5   0.34   0.689s   0.029s    18.7   0.40
digits-of-e1     0.247s   0.094s    10.8   7.66   0.349s   0.033s    10.2   7.37   0.079s   0.033s     6.3   0.34   0.687s   0.027s     6.6   0.40
digits-of-e2     0.265s   0.059s    11.0   7.66   0.310s   0.036s    10.4   7.37   0.034s   0.037s     6.4   0.34   0.341s   0.037s     6.5   0.40
exp3_8           0.238s   0.054s    15.0   7.38   0.268s   0.059s    14.9   7.37   0.035s   0.117s     6.4   0.27   0.304s   0.067s     6.6   0.33
gen_regexps      0.317s   0.449s    11.0   7.66   0.285s   0.081s    10.0   7.37   0.035s   0.338s     6.4   0.27   0.281s   0.265s     6.6   0.33
integrate        0.288s   0.259s    11.0   7.66   0.263s   0.033s    10.7   7.37   0.050s   0.180s    52.2   0.41   0.565s   0.161s    52.2   0.53
kahan            0.224s   3.951s    11.0   7.79   0.251s   0.070s    10.2   7.37   0.036s   0.095s     6.3   0.27   0.260s   0.083s     6.3   0.33
paraffins        0.257s   0.066s    11.1   7.66   0.331s   0.032s    10.6   7.37   0.044s   0.036s     6.3   0.34   0.356s   0.032s     6.6   0.40
primes           0.222s   0.111s    12.6   7.66   0.252s   0.050s    10.8   7.37   0.034s   0.150s    22.1   0.27   0.311s   0.145s     8.6   0.33
queens           0.215s   1.444s    12.2   7.59   0.239s   0.159s    10.2   7.37   0.035s   0.115s     6.2   0.27   0.277s   0.082s     6.3   0.33
rfib             0.194s   0.489s    10.8   7.37   0.223s   0.030s     6.5   7.37   0.047s   0.118s     4.0   0.41   0.460s   0.026s     4.1   0.53
tak              0.199s   0.491s    10.5   7.37   0.272s   0.033s     6.3   7.37   0.033s   0.069s     3.8   0.27   0.285s   0.020s     3.9   0.33
wheel-sieve1     0.232s   0.277s    12.6   7.66   0.268s   0.042s    10.4   7.37   0.034s   0.045s     6.3   0.27   0.348s   0.034s     6.6   0.40
wheel-sieve2     0.236s   0.109s    12.7   7.66   0.280s   0.044s    10.9   7.37   0.039s   0.048s    18.6   0.34   0.355s   0.041s    19.0   0.40
x2n1             0.259s   1.952s    11.4   8.59   0.252s   0.054s     6.2   7.37   0.039s   0.181s     6.4   0.34   0.426s   0.137s     6.5   0.40
ansi             0.230s   0.046s    12.6   7.66   0.276s   0.056s    10.6   7.38   0.035s   0.076s     6.5   0.34   0.330s   0.055s     6.6   0.40
atom             0.226s   0.068s    12.8   7.66   0.260s   0.052s    12.2   7.37   0.050s   0.091s    20.1   0.41   0.457s   0.074s    19.7   0.53
awards           0.245s   0.098s    10.6   7.66   0.337s   0.049s    10.4   7.37   0.038s   0.045s     6.3   0.34   0.435s   0.044s     6.3   0.40
banner           0.229s   0.001s     6.0   7.61   0.291s   0.001s     6.0   7.60   0.026s   0.001s     3.9   0.29   0.232s   0.001s     4.1   0.40
boyer            0.279s   0.108s    12.7   7.66   0.479s   0.062s    10.7   7.39   0.036s   0.074s    19.1   0.41   0.387s   0.071s    19.1   0.47
boyer2           0.287s   0.129s    12.8   7.67   0.483s   0.052s    11.4   7.45   0.036s   0.066s    19.7   0.35   0.423s   0.054s    19.7   0.47
calendar         0.276s   0.091s    10.8   7.66   0.337s   0.047s    10.1   7.59   0.037s   0.067s     6.3   0.34   0.320s   0.065s     6.4   0.40
cichelli         0.271s   0.144s    17.8   7.66   0.365s   0.067s    16.2   7.38   0.035s   0.080s    31.4   0.34   0.318s   0.077s    32.4   0.40
circsim          0.341s   0.107s    12.8   7.66   0.560s   0.104s    11.0   7.44   0.062s   0.102s    19.1   0.41   0.801s   0.095s    19.1   0.47
clausify         0.249s   0.221s    12.7   7.66   0.823s   0.096s    10.6   7.37   0.065s   0.144s    24.0   0.34   0.691s   0.121s    23.7   0.40
constraints      0.578s   0.478s    11.1   7.66   0.506s   0.150s    12.4   7.37   0.036s   0.144s     6.4   0.34   0.345s   0.155s     6.6   0.40
cryptarithm1     0.406s   0.782s    10.7   7.59   0.244s   0.138s    10.2   7.37   0.031s   0.175s     6.4   0.34   0.306s   0.184s     6.6   0.40
cryptarithm2     0.274s   0.270s    13.1   8.95   0.362s   0.054s    10.8   7.37   0.037s   0.197s     9.4   0.34   0.332s   0.189s     9.5   0.40
cse              0.247s   0.103s    10.3   7.59   0.410s   0.039s    10.5   7.59   0.032s   0.048s     6.1   0.28   0.262s   0.045s     6.3   0.40
dom-lt           0.583s   0.636s    14.5  14.03   0.782s   0.087s    12.5  14.02   0.057s   0.331s    20.8   0.48   0.599s   0.284s    20.8   0.60
eliza            0.273s   0.107s    11.2   7.67   0.368s   0.040s    10.7   7.39   0.036s   0.043s     6.6   0.35   0.373s   0.041s     6.6   0.54
exact-reals      0.328s   0.245s    11.6   7.73   0.671s   0.033s    11.1   7.45   0.095s   0.097s     7.2   0.41   0.490s   0.088s     6.9   0.47
expert           0.336s   0.068s    10.9   7.67   0.470s   0.041s    11.0   7.66   0.046s   0.047s     6.6   0.41   0.550s   0.044s     6.9   0.53
fft2             0.288s   0.175s    12.6   8.60   0.410s   0.056s    11.5   8.60   0.091s   0.095s    11.0   0.48   0.654s   0.072s    11.2   0.60
fibheaps         0.282s   0.901s    13.2   8.08   0.353s   0.073s    10.6   7.37   0.037s   0.110s    10.5   0.34   0.420s   0.099s     6.9   0.40
fish             0.261s   0.108s    12.1   7.60   0.427s   0.041s    10.3   7.38   0.034s   0.078s    19.3   0.36   0.325s   0.079s    19.5   0.40
gcd              0.206s   0.075s    10.6   7.37   0.226s   0.035s    10.2   7.37   0.038s   0.024s     6.2   0.27   0.470s   0.021s     6.4   0.40
integer          0.214s   0.097s    10.5   7.37   0.237s   0.036s    10.6   7.37   0.036s   0.073s    40.0   0.34   0.351s   0.048s     6.4   0.40
knights          0.313s   0.104s    10.7   7.66   0.425s   0.073s    10.8   7.44   0.037s   0.036s     6.3   0.34   0.337s   0.030s     6.5   0.40
lambda           0.375s   0.291s    13.0   8.95   0.400s   0.036s    10.7   8.95   0.038s   0.059s     8.8   0.34   0.332s   0.053s     9.1   0.47
last-piece       0.322s   0.336s    12.8  11.57   0.372s   0.166s    12.2  11.56   0.035s   0.266s   103.3   0.29   0.280s   0.230s   102.5   0.33
lcss             0.222s   0.082s    11.0   7.66   0.296s   0.051s    10.9   7.37   0.032s   0.068s     6.4   0.27   0.255s   0.064s     6.6   0.40
life             0.213s   0.043s    10.9   7.66   0.279s   0.020s    10.4   7.37   0.031s   0.025s     6.3   0.34   0.285s   0.024s     6.4   0.40
mandel           0.243s   0.118s    11.4   8.66   0.277s   0.041s    10.9   8.60   0.058s   0.069s     9.0   0.34   0.349s   0.059s     6.4   0.47
mandel2          0.237s   0.043s    11.1   7.66   0.304s   0.004s    10.2   7.37   0.038s   0.008s     6.5   0.34   0.325s   0.003s     6.3   0.40
mate             0.387s   0.076s    11.1   7.88   1.104s   0.023s    10.5   7.51   0.081s   0.025s     6.7   0.48   0.929s   0.013s     6.9   0.60
minimax        not measured
multiplier       0.378s   0.107s    11.0   7.67   0.898s   0.045s    10.4   7.45   0.038s   0.052s     6.6   0.34   0.354s   0.050s     6.7   0.47
para             0.491s   0.340s    12.8   7.73   0.684s   0.065s    10.7   7.45   0.063s   0.195s    55.6   0.34   0.926s   0.196s    10.7   0.47
power            0.575s   0.307s    11.1   7.66   0.803s   0.045s    10.6   7.44   0.094s   0.057s     6.9   0.41   0.658s   0.041s     6.9   0.60
pretty           0.266s   0.001s     6.6   7.66   0.319s   0.001s     6.3   7.37   0.023s   0.001s     4.0   0.20   0.188s   0.001s     4.0   0.27
primetest        0.267s   0.043s    11.5   7.66   0.314s   0.032s    10.3   7.37   0.037s   0.052s     6.7   0.34   0.314s   0.052s     6.7   0.40
puzzle           0.270s   0.216s    12.6   7.66   0.383s   0.064s    12.1   7.37   0.037s   0.076s    20.8   0.34   0.324s   0.064s    20.9   0.40
rewrite          0.411s   0.173s    10.9   7.73   0.527s   0.029s    10.6   7.44   0.043s   0.054s     6.3   0.41   0.406s   0.052s     6.6   0.53
scc              0.201s   0.001s     6.1   7.59   0.260s   0.001s     6.1   7.37   0.020s   0.001s     3.9   0.20   0.128s   0.001s     3.9   0.20
secretary      not measured
simple           0.565s   0.345s    44.0   7.94   1.654s   0.057s    36.1   7.64   0.085s   0.106s    55.8   0.75   0.941s   0.098s    56.0   0.99
sorting          0.267s   0.066s    18.7   7.66   0.336s   0.046s    21.6   7.37   0.046s   0.075s    16.1   0.34   0.385s   0.069s    16.1   0.40
sphere           0.302s   0.402s    12.8   7.74   0.542s   0.045s    10.4   7.44   0.045s   0.168s    13.1   0.41   0.446s   0.079s     6.6   0.47
treejoin         0.235s   0.248s    14.3   7.66   0.270s   0.088s    13.9   7.37   0.039s   0.219s    29.1   0.27   0.199s   0.196s    29.1   0.27
comp_lab_zift    0.367s   0.109s    12.7   7.67   0.500s   0.050s    10.4   7.45   0.076s   0.054s     6.8   0.41   0.451s   0.049s     6.9   0.53
event            0.283s   0.084s    11.3   7.66   0.328s   0.043s    10.6   7.38   0.038s   0.040s    10.6   0.27   0.321s   0.032s    10.7   0.40
fft              0.323s   0.119s    11.6   8.60   0.410s   0.041s    11.0   8.60   0.055s   0.039s    10.9   0.48   0.520s   0.034s    11.0   0.60
genfft           0.311s   0.096s    12.1   7.66   0.349s   0.036s    10.3   7.37   0.040s   0.042s     6.3   0.34   0.388s   0.042s     6.4   0.47
ida              0.317s   0.152s    11.0   7.66   0.692s   0.056s    10.4   7.38   0.063s   0.079s     6.4   0.34   0.780s   0.042s     6.6   0.47
listcompr        0.301s   0.051s    10.8   7.67   0.339s   0.040s    10.1   7.38   0.039s   0.049s     6.3   0.35   0.351s   0.046s     6.4   0.47
listcopy         0.290s   0.055s    10.7   7.67   0.334s   0.045s    10.1   7.38   0.037s   0.048s     6.3   0.35   0.355s   0.046s     6.4   0.47
nucleic2         0.824s   0.148s    12.6   8.13   0.890s   0.042s    10.9   7.76   0.072s   0.060s     8.0   0.69   0.390s   0.038s     8.2   0.73
parstof          0.536s   0.236s    12.9   7.89   0.905s   0.048s    11.5   7.54   0.064s   0.055s    21.8   0.70   0.565s   0.044s    21.9   0.80
sched            0.269s   0.109s    11.0   7.66   0.342s   0.038s    10.2   7.38   0.043s   0.064s     6.4   0.35   0.308s   0.069s     6.6   0.40
solid            0.402s   1.386s    14.1   7.80   0.424s   0.087s    11.9   7.44   0.061s   0.208s    19.9   0.54   0.557s   0.147s    19.9   0.66
transform        0.499s   0.084s    11.9   7.87   0.837s   0.043s    10.7   7.52   0.056s   0.044s    10.8   0.68   0.782s   0.040s    11.4   0.93
typecheck        0.284s   0.080s    27.8   7.46   0.382s   0.046s    10.4   7.45   0.040s   0.045s     6.6   0.42   0.357s   0.038s     6.7   0.53
wang             0.274s   0.102s    11.4   7.66   0.323s   0.046s    10.5   7.38   0.049s   0.055s     6.9   0.41   0.401s   0.043s     7.0   0.53
wave4main        0.305s   0.333s    11.2   7.66   0.626s   0.092s    10.4   7.37   0.052s   0.102s     6.4   0.34   0.365s   0.051s     6.6   0.47
geometric mean   0.296s   0.132s    12.0   7.86   0.394s   0.041s    10.7   7.59   0.044s   0.060s    10.0   0.36   0.395s   0.049s     9.3   0.44  (73 programs)
-O0     relative to ghc -O1: compile 0.751, run 3.182, memory 1.120, size 1.035
-O1     relative to ghc -O1: compile 1.000, run 1.000, memory 1.000, size 1.000
shsc    relative to ghc -O1: compile 0.111, run 1.447, memory 0.933, size 0.047
shsc-O  relative to ghc -O1: compile 1.002, run 1.182, memory 0.874, size 0.058
```

</details>

## All four compilers in one run, 2026-12-29 (version 0.1.0, commit b7acaa7)

`tools/nofib.py bench`: nofib's small and medium programs with their FAST input, GHC
9.10.3 and clang 20.1.2, in a VM (18 cores, Linux on aarch64). Compile time is the best
of 2 full builds with linking, run time the best of 3, memory the peak in MB of the
running program, size that of the stripped program in MB. Two programs were measured at
a time, with a little other work in the VM.

| geometric mean of 73 programs | compile time | run time | program size |
| --- | --- | --- | --- |
| `ghc -O0` | 271 ms, 1.3x faster | 127 ms, 3.2x slower | 7.9 MB, about the same |
| `ghc -O1` (baseline) | 350 ms | 40 ms | 7.6 MB |
| `shsc build` | 44 ms, 8.0x faster | 71 ms, 1.8x slower | 0.33 MB, 23x smaller |
| `shsc build -O` | 338 ms, about the same | 63 ms, 1.6x slower | 0.44 MB, 17x smaller |

The means are of the times themselves; for geometric means, their ratio is also the mean
of the ratios. Peak memory: 12.0, 10.7, 10.5 and 10.2 MB.

- Of 69 programs that take 20 ms or more with `ghc -O1`, 9 are at least as fast with
  `shsc build -O`. Furthest behind: integrate 6.4 times, gen_regexps and mandel 4.3
  times, dom-lt and lambda 4.1 times.
- shsc compiles the parts of its library that a program uses every time; GHC links a
  library that was compiled before. shsc uses several cores, GHC was run without `-j`.
- libc and libm are shared in all programs, GHC's also need libgmp (0.5 MB).
- Not measured: minimax (too slow with `ghc -O0`) and secretary (GHC cannot build it
  here).

<details><summary>All programs</summary>

```
                                            -O0                              -O1                             shsc                           shsc-O
program         compile      run  memory   size  compile      run  memory   size  compile      run  memory   size  compile      run  memory   size
bernouilli       0.205s   0.048s    11.7   7.66   0.237s   0.026s    11.4   7.37   0.035s   0.034s    18.5   0.28   0.338s   0.034s    18.7   0.40
digits-of-e1     0.205s   0.085s    11.0   7.66   0.224s   0.025s    10.2   7.37   0.034s   0.027s     6.2   0.28   0.323s   0.022s     6.4   0.40
digits-of-e2     0.201s   0.055s    11.0   7.66   0.232s   0.031s    10.4   7.37   0.034s   0.053s     6.5   0.28   0.267s   0.051s     6.7   0.40
exp3_8           0.189s   0.048s    15.0   7.38   0.209s   0.052s    14.9   7.37   0.030s   0.105s     6.4   0.27   0.259s   0.061s     6.6   0.33
gen_regexps      0.210s   0.399s    10.9   7.66   0.247s   0.067s    10.0   7.37   0.042s   0.318s     6.5   0.21   0.188s   0.288s     6.6   0.27
integrate        0.194s   0.230s    11.1   7.66   0.217s   0.028s    10.7   7.37   0.042s   0.123s    52.6   0.41   0.431s   0.178s    52.7   0.53
kahan            0.221s   2.989s    11.0   7.79   0.223s   0.067s    10.2   7.37   0.035s   0.092s     6.1   0.27   0.210s   0.083s     6.3   0.33
paraffins        0.262s   0.060s    11.1   7.66   0.265s   0.029s    10.6   7.37   0.045s   0.039s     6.3   0.34   0.278s   0.038s     6.4   0.40
primes           0.185s   0.097s    12.6   7.66   0.207s   0.044s    10.8   7.37   0.030s   0.138s    22.5   0.28   0.215s   0.132s     8.7   0.34
queens           0.169s   1.319s    12.2   7.59   0.206s   0.147s    10.2   7.37   0.035s   0.149s     6.3   0.27   0.227s   0.139s     6.4   0.33
rfib             0.207s   0.481s    10.8   7.37   0.190s   0.029s     6.5   7.37   0.042s   0.114s     4.1   0.41   0.397s   0.028s     4.0   0.47
tak              0.176s   0.483s    10.5   7.37   0.193s   0.036s     6.3   7.37   0.031s   0.069s     4.0   0.27   0.229s   0.020s     3.9   0.33
wheel-sieve1     0.197s   0.259s    12.6   7.66   0.219s   0.048s    10.4   7.37   0.039s   0.139s    19.9   0.28   0.255s   0.105s    12.5   0.40
wheel-sieve2     0.195s   0.099s    12.7   7.66   0.230s   0.036s    10.9   7.37   0.034s   0.043s    18.9   0.28   0.261s   0.041s    19.1   0.40
x2n1             0.235s   1.803s    11.4   8.59   0.204s   0.051s     6.2   7.37   0.038s   0.193s     6.3   0.28   0.279s   0.161s     6.5   0.40
ansi             0.196s   0.044s    12.6   7.66   0.228s   0.051s    10.6   7.38   0.032s   0.122s    26.8   0.28   0.250s   0.105s    27.1   0.40
atom             0.189s   0.064s    12.8   7.66   0.215s   0.049s    12.2   7.37   0.044s   0.107s    20.2   0.41   0.394s   0.092s    20.2   0.53
awards           0.208s   0.095s    10.7   7.66   0.236s   0.046s    10.4   7.37   0.036s   0.074s     6.3   0.34   0.319s   0.071s     6.4   0.40
banner           0.197s   0.001s     5.9   7.61   0.241s   0.001s     6.0   7.60   0.029s   0.001s     3.9   0.29   0.189s   0.001s     3.9   0.41
boyer            0.246s   0.105s    12.7   7.66   0.385s   0.060s    10.7   7.39   0.036s   0.066s    19.1   0.34   0.332s   0.066s    19.1   0.47
boyer2           0.238s   0.119s    12.8   7.67   0.332s   0.052s    11.4   7.45   0.036s   0.099s    19.9   0.35   0.330s   0.075s    19.9   0.47
calendar         0.224s   0.084s    10.8   7.66   0.317s   0.045s    10.1   7.59   0.037s   0.068s     6.3   0.28   0.262s   0.070s     6.4   0.40
cichelli         0.229s   0.138s    17.6   7.66   0.323s   0.059s    16.2   7.38   0.036s   0.085s    30.5   0.28   0.334s   0.081s    30.7   0.40
circsim          0.296s   0.105s    12.8   7.66   0.544s   0.065s    11.0   7.44   0.043s   0.070s    19.1   0.34   0.349s   0.070s    19.0   0.47
clausify         0.236s   0.163s    12.7   7.66   0.269s   0.056s    10.6   7.37   0.035s   0.126s     8.7   0.34   0.286s   0.116s     8.8   0.40
constraints      0.248s   0.277s    11.0   7.66   0.327s   0.145s    12.4   7.37   0.035s   0.186s     6.4   0.28   0.287s   0.191s     6.6   0.40
cryptarithm1     0.194s   0.774s    10.7   7.59   0.226s   0.139s    10.2   7.37   0.032s   0.197s     6.5   0.27   0.243s   0.190s     6.6   0.34
cryptarithm2     0.241s   0.271s    13.1   8.95   0.296s   0.056s    10.8   7.37   0.040s   0.215s     9.6   0.27   0.265s   0.217s     9.8   0.40
cse              0.252s   0.104s    10.3   7.59   0.272s   0.040s    10.4   7.59   0.035s   0.081s     6.1   0.28   0.239s   0.072s     6.4   0.34
dom-lt           0.439s   0.617s    14.5  14.03   0.815s   0.091s    12.7  14.02   0.065s   0.450s    20.0   0.54   0.542s   0.374s    20.0   0.67
eliza            0.233s   0.115s    11.2   7.67   0.319s   0.042s    10.7   7.39   0.037s   0.060s     6.4   0.35   0.371s   0.055s     6.6   0.54
exact-reals      0.308s   0.230s    11.6   7.73   0.627s   0.031s    11.1   7.45   0.081s   0.091s     6.9   0.34   0.400s   0.086s     7.0   0.47
expert           0.287s   0.065s    10.9   7.67   0.376s   0.040s    11.0   7.66   0.043s   0.060s     6.6   0.41   0.417s   0.056s     7.0   0.53
fft2             0.243s   0.161s    12.6   8.60   0.324s   0.053s    11.5   8.60   0.055s   0.108s    11.4   0.48   0.500s   0.097s    11.4   0.60
fibheaps         0.257s   0.714s    13.3   8.08   0.379s   0.070s    10.6   7.37   0.043s   0.188s     7.1   0.34   0.342s   0.185s     7.4   0.47
fish             0.241s   0.099s    12.2   7.60   0.335s   0.042s    10.2   7.38   0.036s   0.132s    35.8   0.36   0.287s   0.077s    19.5   0.40
gcd              0.194s   0.076s    10.6   7.37   0.215s   0.040s    10.2   7.37   0.040s   0.027s     6.2   0.28   0.287s   0.026s     6.4   0.40
integer          0.199s   0.095s    10.5   7.37   0.220s   0.036s    10.6   7.37   0.038s   0.054s     6.1   0.34   0.309s   0.055s     6.4   0.40
knights          0.286s   0.107s    10.7   7.66   0.395s   0.075s    10.6   7.44   0.037s   0.039s     6.3   0.27   0.325s   0.031s     6.5   0.40
lambda           0.339s   0.267s    13.0   8.95   0.394s   0.037s    10.7   8.95   0.042s   0.185s    18.1   0.34   0.325s   0.150s    18.4   0.47
last-piece       0.278s   0.342s    12.8  11.57   0.399s   0.175s    12.2  11.56   0.045s   0.300s   181.0   0.29   0.292s   0.286s   181.2   0.33
lcss             0.206s   0.069s    11.0   7.66   0.274s   0.050s    10.9   7.37   0.036s   0.078s     6.5   0.27   0.240s   0.073s     6.6   0.34
life             0.205s   0.044s    10.9   7.66   0.259s   0.023s    10.6   7.37   0.038s   0.030s     6.2   0.28   0.267s   0.027s     6.5   0.40
mandel           0.238s   0.121s    11.4   8.66   0.331s   0.039s    10.9   8.60   0.044s   0.076s     9.1   0.34   1.108s   0.167s     6.4   0.47
mandel2          0.233s   0.196s    11.0   7.66   1.278s   0.016s    10.4   7.37   0.233s   0.023s     6.4   0.28   1.094s   0.006s     6.7   0.40
mate             1.629s   0.091s    11.1   7.88   0.950s   0.025s    10.7   7.51   0.117s   0.016s     6.7   0.41   0.824s   0.014s     6.9   0.60
minimax        not measured
multiplier       0.391s   0.081s    11.0   7.67   0.479s   0.047s    10.4   7.45   0.036s   0.055s     6.5   0.34   0.324s   0.053s     6.7   0.40
para             0.299s   0.320s    12.8   7.73   1.690s   0.113s    10.8   7.45   0.121s   0.134s    11.0   0.34   0.696s   0.139s    10.9   0.47
power            0.413s   0.201s    11.1   7.66   0.509s   0.040s    10.6   7.44   0.059s   0.070s     6.8   0.41   0.535s   0.063s     7.0   0.53
pretty           0.305s   0.001s     6.6   7.66   0.377s   0.001s     6.3   7.37   0.032s   0.001s     4.0   0.20   0.194s   0.001s     4.0   0.27
primetest        0.328s   0.057s    11.5   7.66   0.367s   0.039s    10.3   7.37   0.061s   0.127s     6.5   0.28   0.356s   0.117s     6.7   0.40
puzzle           0.327s   0.253s    12.6   7.66   0.567s   0.071s    12.1   7.37   0.053s   0.137s    31.3   0.27   0.375s   0.097s    31.4   0.40
rewrite          0.356s   0.159s    10.9   7.73   0.585s   0.030s    10.6   7.44   0.051s   0.085s     6.2   0.41   0.412s   0.082s     6.6   0.53
scc              0.223s   0.001s     6.1   7.59   0.244s   0.001s     6.1   7.37   0.027s   0.001s     3.9   0.20   0.153s   0.001s     3.8   0.20
secretary      not measured
simple           0.614s   0.326s    44.0   7.94   1.408s   0.043s    36.1   7.64   0.082s   0.105s    58.9   0.75   0.887s   0.099s    59.0   1.13
sorting          0.219s   0.059s    21.1   7.66   0.275s   0.042s    21.1   7.37   0.037s   0.086s    16.0   0.34   0.289s   0.075s    16.2   0.40
sphere           0.254s   0.358s    12.8   7.74   0.429s   0.039s    10.4   7.44   0.044s   0.161s    13.5   0.41   0.411s   0.082s     6.6   0.47
treejoin         0.221s   0.255s    14.3   7.66   0.308s   0.095s    13.2   7.37   0.033s   0.249s    30.7   0.21   0.228s   0.271s    31.7   0.27
comp_lab_zift    0.606s   0.160s    12.7   7.67   0.867s   0.078s    10.4   7.45   0.094s   0.137s    20.2   0.34   0.510s   0.113s    19.9   0.53
event            0.376s   0.100s    11.3   7.66   0.414s   0.052s    10.5   7.38   0.051s   0.061s     6.8   0.28   0.272s   0.041s     7.0   0.33
fft              0.317s   0.111s    11.6   8.60   0.357s   0.031s    11.0   8.60   0.057s   0.046s    11.2   0.41   0.406s   0.048s    11.3   0.53
genfft           0.296s   0.098s    12.1   7.66   0.315s   0.036s    10.3   7.37   0.040s   0.084s    19.6   0.34   0.302s   0.089s    19.9   0.47
ida              0.379s   0.188s    11.0   7.66   0.405s   0.048s    10.4   7.38   0.047s   0.063s     6.4   0.28   0.304s   0.059s     6.4   0.40
listcompr        0.245s   0.047s    10.8   7.67   0.283s   0.037s    10.1   7.38   0.036s   0.044s     6.4   0.28   0.269s   0.046s     6.5   0.47
listcopy         0.246s   0.052s    10.7   7.67   0.284s   0.041s    10.1   7.38   0.036s   0.050s     6.3   0.28   0.245s   0.049s     6.4   0.47
nucleic2         0.696s   0.143s    12.6   8.13   0.733s   0.039s    10.9   7.76   0.070s   0.067s     7.7   0.62   0.475s   0.049s     7.9   0.73
parstof          0.643s   0.226s    13.0   7.89   0.815s   0.046s    11.5   7.54   0.060s   0.120s    22.3   0.64   0.813s   0.072s    22.6   1.06
sched            0.251s   0.110s    11.0   7.66   0.303s   0.036s    10.2   7.38   0.037s   0.061s     6.4   0.28   0.233s   0.065s     6.6   0.40
solid            0.364s   1.321s    14.0   7.80   0.395s   0.087s    11.9   7.44   0.064s   0.202s    19.9   0.54   0.738s   0.147s    20.3   0.93
transform        0.483s   0.083s    11.9   7.87   0.784s   0.045s    10.7   7.52   0.057s   0.047s    10.9   0.62   0.625s   0.041s    11.5   0.93
typecheck        0.268s   0.075s    27.8   7.46   0.358s   0.046s    10.4   7.45   0.040s   0.070s    35.4   0.35   0.281s   0.060s    25.8   0.47
wang             0.264s   0.102s    11.4   7.66   0.302s   0.042s    10.6   7.38   0.047s   0.072s     7.0   0.41   0.345s   0.062s     7.2   0.53
wave4main        0.279s   0.278s    11.2   7.66   0.337s   0.045s    10.4   7.37   0.048s   0.141s     7.3   0.34   0.307s   0.124s     7.0   0.40
geometric mean   0.271s   0.127s    12.0   7.86   0.350s   0.040s    10.7   7.59   0.044s   0.071s    10.5   0.33   0.338s   0.063s    10.2   0.44  (73 programs)
-O0     relative to ghc -O1: compile 0.772, run 3.170, memory 1.122, size 1.035
-O1     relative to ghc -O1: compile 1.000, run 1.000, memory 1.000, size 1.000
shsc    relative to ghc -O1: compile 0.126, run 1.777, memory 0.983, size 0.043
shsc-O  relative to ghc -O1: compile 0.965, run 1.562, memory 0.954, size 0.058
```

</details>

## Optimized builds through clang, 2026-12-29 (commit b10c947)

`shsc build -O`, with clang 20, next to normal builds, on the same 73 nofib
programs. `minimax` takes too long with `ghc -O0`, and GHC cannot build
`secretary` here.

| `shsc build -O` relative to (geometric mean, 73 programs) | compile time | run time | program memory |
| --- | --- | --- | --- |
| `shsc build` | 8.10 | 0.86 | 0.97 |
| `ghc -O0` | 1.33 | 0.49 | 0.85 |
| `ghc -O1` | 1.04 | 1.55 | 0.95 |

The C is split into parts that are compiled at the same time, on up to 16 cores
(18 here); two programs were measured at a time. As one file (commit 8471e8b),
compiling took 2.41 times as long as `ghc -O1`.

Of 68 programs that take over 20 ms, 7 are at least as fast as with `ghc -O1`.
Furthest behind: dom-lt 8.1 times, lambda 5.0 times, exact-reals 4.8 times, integrate 4.4 times, gen_regexps 4.4 times, cryptarithm2 4.0 times.

<details><summary>All programs</summary>

```
shsc-O                      shsc                       -O0                       -O1
program         compile      run      MB  compile      run      MB  compile      run      MB
bernouilli       1.209s   0.097s    18.7   0.202s   0.098s    18.5   0.862s   0.143s    11.7   0.912s   0.095s    11.4
digits-of-e1     1.027s   0.082s     6.4   0.201s   0.086s     6.2   0.882s   0.144s    10.8   0.994s   0.034s    10.2
digits-of-e2     0.709s   0.053s     6.7   0.039s   0.055s     6.5   0.210s   0.055s    11.0   0.243s   0.032s    10.4
exp3_8           0.632s   0.063s     6.6   0.034s   0.107s     6.4   0.198s   0.049s    15.0   0.215s   0.053s    14.9
gen_regexps      0.157s   0.280s     6.6   0.027s   0.291s     6.5   0.197s   0.396s    11.0   0.234s   0.064s    10.0
integrate        0.398s   0.123s    52.7   0.047s   0.117s    52.6   0.209s   0.230s    11.0   0.210s   0.028s    10.7
kahan            0.219s   0.083s     6.3   0.036s   0.089s     6.1   0.240s   3.028s    11.0   0.211s   0.065s    10.4
paraffins        0.319s   0.037s     6.4   0.040s   0.038s     6.3   0.199s   0.058s    11.1   0.262s   0.029s    10.6
primes           0.238s   0.134s     8.7   0.044s   0.199s    22.6   0.308s   0.140s    12.6   0.363s   0.062s    10.8
queens           0.399s   0.164s     6.4   0.032s   0.153s     6.3   0.194s   1.332s    12.2   0.216s   0.148s    10.2
rfib             0.400s   0.026s     4.0   0.043s   0.114s     4.1   0.160s   0.449s    10.8   0.183s   0.029s     6.5
tak              0.197s   0.019s     3.9   0.032s   0.066s     3.9   0.158s   0.456s    10.6   0.197s   0.035s     6.3
wheel-sieve1     0.250s   0.122s    12.5   0.032s   0.124s    19.8   0.191s   0.256s    12.6   0.266s   0.047s    10.4
wheel-sieve2     0.242s   0.038s    19.1   0.033s   0.042s    18.8   0.194s   0.098s    12.7   0.242s   0.035s    10.9
x2n1             0.279s   0.155s     6.4   0.041s   0.186s     6.3   0.198s   1.755s    11.4   0.214s   0.052s     6.2
ansi             0.238s   0.102s    27.1   0.031s   0.105s    26.8   0.200s   0.043s    12.6   0.233s   0.050s    10.6
atom             0.393s   0.088s    20.2   0.043s   0.104s    20.2   0.203s   0.061s    12.8   0.222s   0.048s    12.2
awards           0.327s   0.068s     6.4   0.037s   0.068s     6.3   0.200s   0.089s    10.6   0.239s   0.056s    10.4
banner           0.249s   0.001s     3.9   0.028s   0.001s     3.9   0.201s   0.001s     5.9   0.238s   0.001s     6.0
boyer            0.331s   0.062s    19.1   0.035s   0.066s    19.1   0.240s   0.107s    12.7   0.369s   0.060s    10.7
boyer2           0.288s   0.073s    19.9   0.037s   0.083s    19.9   0.253s   0.132s    12.8   0.561s   0.054s    11.4
calendar         0.241s   0.086s     6.4   0.053s   0.089s     6.2   0.383s   0.121s    10.8   0.453s   0.049s    10.1
cichelli         0.537s   0.116s    30.8   0.070s   0.129s    30.5   0.655s   0.197s    17.6   0.511s   0.074s    16.2
circsim          0.697s   0.105s    19.0   0.073s   0.103s    19.1   0.419s   0.166s    12.8   0.499s   0.059s    11.0
clausify         0.579s   0.122s     8.8   0.037s   0.122s     8.7   0.315s   0.158s    12.7   0.251s   0.052s    10.6
constraints      0.284s   0.183s     6.6   0.036s   0.172s     6.6   0.251s   0.257s    11.0   0.315s   0.139s    12.4
cryptarithm1     0.246s   0.180s     6.6   0.031s   0.184s     6.4   0.188s   0.753s    10.7   0.209s   0.127s    10.2
cryptarithm2     0.279s   0.205s     9.8   0.035s   0.204s     9.6   0.238s   0.256s    13.1   0.294s   0.051s    10.8
cse              0.240s   0.068s     6.4   0.034s   0.074s     6.1   0.227s   0.129s    10.3   0.592s   0.044s    10.5
dom-lt           0.675s   0.646s    20.0   0.208s   0.713s    19.9   0.666s   0.674s    14.3   0.712s   0.080s    12.7
eliza            0.675s   0.072s     6.7   0.111s   0.122s     6.4   0.414s   0.175s    11.2   0.465s   0.047s    10.7
exact-reals      0.801s   0.120s     6.8   0.059s   0.090s     6.9   0.385s   0.227s    11.6   0.588s   0.025s    11.1
expert           0.611s   0.055s     7.0   0.042s   0.058s     6.6   0.287s   0.063s    11.0   0.375s   0.038s    11.0
fft2             0.663s   0.094s    11.4   0.058s   0.100s    11.5   0.237s   0.157s    12.6   0.409s   0.104s    11.5
fibheaps         0.335s   0.210s     7.4   0.046s   0.205s     7.0   0.316s   1.346s    13.2   0.340s   0.073s    10.6
fish             0.302s   0.079s    19.5   0.041s   0.169s    35.8   0.287s   0.133s    12.2   0.715s   0.047s    10.2
gcd              0.652s   0.027s     6.4   0.048s   0.026s     6.2   0.218s   0.081s    10.6   0.223s   0.038s    10.2
integer          0.448s   0.055s     6.4   0.043s   0.056s     6.1   0.204s   0.096s    10.5   0.231s   0.037s    10.6
knights          0.471s   0.032s     6.5   0.039s   0.040s     6.3   0.297s   0.112s    10.7   0.482s   0.073s    10.6
lambda           0.345s   0.169s    18.4   0.042s   0.169s    18.1   0.281s   0.256s    13.0   0.372s   0.034s    10.7
last-piece       0.274s   0.281s   181.2   0.040s   0.277s   181.1   0.273s   0.321s    12.8   0.357s   0.156s    12.1
lcss             0.241s   0.070s     6.6   0.032s   0.072s     6.5   0.203s   0.065s    11.0   0.213s   0.052s    10.9
life             0.231s   0.025s     6.6   0.041s   0.029s     6.2   0.188s   0.042s    10.9   0.235s   0.020s    10.4
mandel           0.312s   0.055s     6.4   0.041s   0.069s     9.1   0.220s   0.110s    11.4   0.266s   0.036s    10.9
mandel2          0.256s   0.005s     6.7   0.038s   0.008s     6.4   0.207s   0.042s    11.0   0.262s   0.004s    10.2
mate             0.388s   0.013s     6.9   0.060s   0.016s     6.7   0.309s   0.042s    11.1   0.515s   0.020s    10.5
minimax        not measured
multiplier       0.267s   0.051s     6.7   0.033s   0.052s     6.6   0.248s   0.069s    11.0   0.403s   0.040s    10.4
para             0.292s   0.104s    11.0   0.038s   0.106s    11.0   0.283s   0.302s    12.8   0.518s   0.053s    10.7
power            0.389s   0.055s     7.0   0.053s   0.060s     6.8   0.295s   0.180s    11.1   0.488s   0.036s    10.6
pretty           0.325s   0.001s     4.0   0.033s   0.001s     4.0   0.390s   0.001s     6.6   0.498s   0.001s     6.3
primetest        0.374s   0.111s     6.7   0.039s   0.113s     6.5   0.255s   0.044s    11.5   0.293s   0.033s    10.3
puzzle           0.345s   0.092s    31.4   0.039s   0.101s    31.3   0.248s   0.204s    12.6   0.322s   0.059s    12.1
rewrite          0.386s   0.071s     6.6   0.041s   0.074s     6.2   0.304s   0.149s    10.9   0.441s   0.028s    10.6
scc              0.132s   0.001s     3.8   0.024s   0.001s     3.9   0.183s   0.001s     6.1   0.208s   0.001s     6.1
secretary      not measured
simple           0.881s   0.099s    59.0   0.076s   0.104s    59.1   0.506s   0.311s    44.0   1.402s   0.045s    36.1
sorting          0.309s   0.076s    16.1   0.038s   0.086s    16.0   0.226s   0.059s    21.1   0.281s   0.042s    21.1
sphere           0.380s   0.078s     6.6   0.044s   0.161s    13.5   0.260s   0.361s    12.8   0.418s   0.038s    10.4
treejoin         0.174s   0.155s    31.7   0.028s   0.169s    30.7   0.189s   0.204s    15.2   0.215s   0.077s    13.8
comp_lab_zift    0.304s   0.071s    20.0   0.041s   0.074s    20.2   0.300s   0.097s    12.7   0.414s   0.047s    10.4
event            0.233s   0.039s     7.0   0.035s   0.050s     6.8   0.233s   0.079s    11.3   0.269s   0.038s    10.5
fft              0.368s   0.041s    11.3   0.076s   0.044s    11.1   0.255s   0.103s    11.6   0.323s   0.030s    11.0
genfft           0.280s   0.078s    20.0   0.037s   0.079s    19.6   0.251s   0.089s    12.1   0.289s   0.032s    10.3
ida              0.314s   0.055s     6.4   0.038s   0.056s     6.4   0.251s   0.143s    11.0   0.308s   0.041s    10.4
listcompr        0.256s   0.043s     6.4   0.036s   0.047s     6.3   0.244s   0.047s    10.8   0.282s   0.037s    10.1
listcopy         0.265s   0.046s     6.5   0.037s   0.052s     6.2   0.253s   0.054s    10.7   0.286s   0.041s    10.1
nucleic2         0.362s   0.040s     7.9   0.063s   0.066s     7.7   0.699s   0.161s    12.6   1.392s   0.050s    10.9
parstof          1.724s   0.106s    22.6   0.105s   0.158s    22.3   0.717s   0.232s    12.9   0.950s   0.054s    11.5
sched            0.501s   0.075s     6.6   0.071s   0.091s     6.3   0.369s   0.112s    11.0   0.339s   0.039s    10.1
solid            0.762s   0.146s    20.4   0.061s   0.199s    19.9   0.383s   1.439s    14.1   0.476s   0.098s    11.9
transform        1.011s   0.047s    11.5   0.133s   0.062s    10.9   0.863s   0.090s    11.9   0.828s   0.046s    10.7
typecheck        0.393s   0.066s    25.8   0.043s   0.075s    35.4   0.294s   0.079s    27.8   0.367s   0.179s    10.4
wang             1.186s   0.192s     7.2   0.132s   0.130s     7.0   1.073s   0.292s    11.5   1.223s   0.111s    10.8
wave4main        1.070s   0.260s     7.1   0.196s   0.312s     7.3   1.113s   1.301s    11.1   1.221s   0.125s    10.4
shsc relative to ghc shsc over 73 programs (geometric mean): compile 8.102, run 0.86, memory 0.97
shsc relative to ghc -O0 over 73 programs (geometric mean): compile 1.325, run 0.49, memory 0.85
shsc relative to ghc -O1 over 73 programs (geometric mean): compile 1.044, run 1.55, memory 0.95
```

</details>

## With our own collector, 2026-12-29

Same method as below: `tools/nofib.py bench`, other work in the VM.

| shsc relative to (geometric mean, 73 programs) | compile time | run time | program memory |
| --- | --- | --- | --- |
| `ghc -O0` | 0.157 | 0.57 | 0.91 |
| `ghc -O1` | 0.124 | 1.80 | 1.02 |

61 of the 69 programs that run for 10 ms or more are faster than with `ghc -O0`.
The slowest in comparison are primetest (2.8 times), ansi (2.6), exp3_8 (2.2)
and atom (1.8). Before survivors aged once in the nursery, the figures were 0.63
and 1.96 for run time, 1.53 and 1.72 for memory: lazy lists that had been used up
were copied to the old generation.

GHC's suite gives 323 of 348 and nofib 74 of 75 as before, also with
`SHSC_GC_STRESS=2`.

```
                                    shsc                       -O0                       -O1
program         compile      run      MB  compile      run      MB  compile      run      MB
bernouilli       0.034s   0.036s    18.6   0.207s   0.044s    11.7   0.233s   0.025s    11.4
digits-of-e1     0.033s   0.027s     6.4   0.211s   0.082s    11.0   0.221s   0.027s    10.2
digits-of-e2     0.034s   0.052s     6.7   0.191s   0.053s    11.0   0.227s   0.031s    10.4
exp3_8           0.029s   0.105s     6.4   0.179s   0.047s    15.0   0.204s   0.052s    14.9
gen_regexps      0.025s   0.285s    19.4   0.195s   0.396s    10.9   0.245s   0.065s    10.0
integrate        0.042s   0.119s    52.9   0.191s   0.225s    11.0   0.211s   0.028s    10.7
kahan            0.034s   0.091s     6.2   0.188s   2.923s    11.0   0.196s   0.064s    10.2
paraffins        0.041s   0.038s     6.3   0.206s   0.059s    11.1   0.264s   0.029s    10.6
primes           0.030s   0.135s    21.3   0.185s   0.098s    12.6   0.207s   0.044s    10.8
queens           0.030s   0.147s     6.3   0.183s   1.290s    12.2   0.194s   0.144s    10.3
rfib             0.042s   0.112s     4.1   0.161s   0.450s    10.8   0.188s   0.029s     6.5
tak              0.030s   0.066s     3.9   0.163s   0.474s    10.5   0.194s   0.033s     6.4
wheel-sieve1     0.033s   0.124s    20.2   0.199s   0.248s    12.6   0.220s   0.037s    10.4
wheel-sieve2     0.034s   0.042s    18.8   0.192s   0.095s    12.7   0.230s   0.036s    10.9
x2n1             0.038s   0.221s    35.5   0.199s   1.740s    11.4   0.199s   0.051s     6.2
ansi             0.032s   0.110s    26.8   0.202s   0.042s    12.6   0.227s   0.051s    10.6
atom             0.045s   0.105s    20.3   0.183s   0.060s    12.8   0.218s   0.049s    12.2
awards           0.037s   0.067s     6.3   0.204s   0.092s    10.6   0.230s   0.046s    10.4
banner           0.027s   0.001s     3.9   0.190s   0.001s     5.9   0.230s   0.001s     6.0
boyer            0.033s   0.064s    18.9   0.233s   0.100s    12.7   0.347s   0.058s    10.7
boyer2           0.037s   0.083s    19.8   0.238s   0.117s    12.8   0.312s   0.049s    11.4
calendar         0.034s   0.064s     6.2   0.215s   0.073s    10.8   0.261s   0.043s    10.1
cichelli         0.034s   0.088s    30.6   0.230s   0.132s    17.6   0.306s   0.058s    16.2
circsim          0.042s   0.066s    19.1   0.285s   0.099s    12.8   0.454s   0.057s    11.0
clausify         0.036s   0.123s     8.6   0.205s   0.148s    12.7   0.244s   0.051s    10.6
constraints      0.035s   0.170s     6.4   0.236s   0.261s    11.0   0.315s   0.138s    12.4
cryptarithm1     0.029s   0.181s     6.4   0.187s   0.709s    10.7   0.200s   0.126s    10.2
cryptarithm2     0.034s   0.204s     9.5   0.220s   0.248s    13.1   0.270s   0.051s    10.8
cse              0.032s   0.072s     6.1   0.211s   0.095s    10.3   0.277s   0.037s    10.5
dom-lt           0.064s   0.407s    19.9   0.396s   0.560s    14.5   0.659s   0.081s    12.5
eliza            0.035s   0.057s     6.4   0.220s   0.104s    11.2   0.295s   0.039s    10.7
exact-reals      0.046s   0.084s     6.8   0.285s   0.223s    11.6   0.531s   0.025s    11.1
expert           0.041s   0.057s     6.6   0.266s   0.061s    11.0   0.340s   0.037s    11.0
fft2             0.049s   0.097s    11.5   0.230s   0.153s    12.6   0.294s   0.050s    11.5
fibheaps         0.041s   0.187s     7.0   0.219s   0.650s    13.3   0.306s   0.065s    10.6
fish             0.033s   0.117s    35.8   0.199s   0.092s    12.2   0.294s   0.039s    10.3
gcd              0.031s   0.023s     6.2   0.176s   0.074s    10.6   0.202s   0.034s    10.2
integer          0.033s   0.052s     6.3   0.187s   0.090s    10.5   0.204s   0.035s    10.6
knights          0.033s   0.037s     6.4   0.265s   0.102s    10.7   0.364s   0.065s    10.6
lambda           0.035s   0.160s    18.4   0.259s   0.258s    13.0   0.350s   0.033s    10.7
last-piece       0.042s   0.281s   181.1   0.263s   0.318s    12.8   0.337s   0.156s    12.2
lcss             0.029s   0.071s     6.4   0.189s   0.066s    11.0   0.211s   0.048s    10.9
life             0.031s   0.027s     6.4   0.198s   0.043s    10.9   0.235s   0.022s    10.4
mandel           0.061s   0.070s     9.0   0.234s   0.110s    11.4   0.265s   0.036s    10.9
mandel2          0.034s   0.008s     6.6   0.208s   0.035s    11.0   0.248s   0.003s    10.2
mate             0.043s   0.013s     6.7   0.319s   0.043s    11.1   0.538s   0.020s    10.5
minimax        not measured
multiplier       0.033s   0.052s     6.5   0.248s   0.069s    11.2   0.411s   0.040s    10.4
para             0.037s   0.106s    10.8   0.277s   0.300s    12.8   0.483s   0.053s    10.7
power            0.038s   0.054s     7.0   0.221s   0.161s    11.1   0.318s   0.031s    10.6
pretty           0.024s   0.001s     4.0   0.211s   0.001s     6.6   0.253s   0.001s     6.3
primetest        0.033s   0.102s     6.5   0.247s   0.037s    11.5   0.262s   0.029s    10.4
puzzle           0.032s   0.089s    31.3   0.222s   0.196s    12.6   0.309s   0.058s    12.1
rewrite          0.039s   0.072s     6.3   0.305s   0.150s    10.9   0.431s   0.027s    10.6
scc              0.022s   0.001s     3.9   0.173s   0.001s     6.1   0.191s   0.001s     6.1
secretary      not measured
simple           0.072s   0.100s    59.0   0.496s   0.310s    44.0   1.356s   0.041s    36.1
sorting          0.035s   0.086s    16.1   0.218s   0.059s    21.1   0.267s   0.041s    20.5
sphere           0.041s   0.158s    13.5   0.248s   0.357s    12.8   0.412s   0.038s    10.5
treejoin         0.026s   0.166s    30.5   0.189s   0.203s    15.2   0.217s   0.076s    13.3
comp_lab_zift    0.040s   0.074s    20.2   0.294s   0.096s    12.7   0.407s   0.045s    10.4
event            0.034s   0.049s     6.9   0.231s   0.077s    11.3   0.269s   0.040s    10.6
fft              0.050s   0.044s    11.0   0.253s   0.104s    11.6   0.329s   0.030s    11.0
genfft           0.036s   0.081s    19.6   0.250s   0.089s    12.1   0.285s   0.032s    10.2
ida              0.037s   0.056s     6.2   0.247s   0.143s    11.0   0.321s   0.041s    10.4
listcompr        0.036s   0.044s     6.2   0.256s   0.048s    10.8   0.293s   0.037s    10.1
listcopy         0.037s   0.050s     6.2   0.269s   0.053s    10.7   0.291s   0.042s    10.1
nucleic2         0.068s   0.067s     7.7   0.735s   0.146s    12.6   0.787s   0.039s    10.9
parstof          0.061s   0.120s    22.2   0.525s   0.227s    12.9   0.848s   0.046s    11.5
sched            0.036s   0.060s     6.4   0.247s   0.108s    11.0   0.294s   0.035s    10.2
solid            0.056s   0.196s    19.9   0.366s   1.298s    14.1   0.381s   0.085s    11.9
transform        0.053s   0.044s    10.9   0.447s   0.083s    11.9   0.742s   0.042s    10.7
typecheck        0.037s   0.067s    35.4   0.263s   0.075s    27.8   0.342s   0.045s    10.4
wang             0.046s   0.072s     7.2   0.239s   0.099s    11.4   0.286s   0.042s    10.5
wave4main        0.043s   0.137s     7.2   0.260s   0.268s    11.2   0.317s   0.045s    10.4
```

## After tuning the collector, 2026-12-29 (commit 22f245a)

Same method as below. Programs start with a 16 MB heap that grows to twice the
live data.

| shsc relative to (geometric mean, 73 programs) | compile time | run time | program memory |
| --- | --- | --- | --- |
| `ghc -O0` | 0.153 | 0.99 | 1.64 |
| `ghc -O1` | 0.120 | 3.11 | 1.84 |

Garbage collection still takes 43% of the run time in the median program (69
programs, sampled with `tools/prof/sample.c`): 86% in integrate, 76% in
last-piece, 0% in rfib and tak.

```
                                     shsc                       -O0                       -O1
program         compile      run      MB  compile      run      MB  compile      run      MB
bernouilli       0.033s   0.069s    19.7   0.200s   0.045s    11.7   0.239s   0.027s    11.4
digits-of-e1     0.032s   0.042s    19.7   0.197s   0.082s    11.0   0.228s   0.027s    10.2
digits-of-e2     0.035s   0.089s    19.8   0.203s   0.053s    11.0   0.238s   0.030s    10.4
exp3_8           0.032s   0.130s    19.9   0.186s   0.047s    15.0   0.213s   0.052s    14.9
gen_regexps      0.025s   0.662s    20.0   0.207s   0.398s    10.9   0.235s   0.064s    10.0
integrate        0.040s   1.040s   166.7   0.194s   0.226s    11.1   0.212s   0.028s    10.8
kahan            0.033s   0.188s    19.9   0.178s   2.850s    11.0   0.198s   0.066s    10.4
paraffins        0.039s   0.079s    19.7   0.198s   0.059s    11.1   0.260s   0.028s    10.7
primes           0.029s   0.175s    28.4   0.177s   0.099s    12.6   0.193s   0.043s    10.8
queens           0.028s   0.248s    19.7   0.193s   1.306s    12.2   0.198s   0.144s    10.3
rfib             0.041s   0.112s     2.6   0.159s   0.454s    10.8   0.183s   0.029s     6.6
tak              0.028s   0.066s     2.3   0.159s   0.453s    10.5   0.186s   0.033s     6.4
wheel-sieve1     0.032s   0.204s    19.7   0.198s   0.252s    12.6   0.221s   0.038s    10.4
wheel-sieve2     0.033s   0.071s    19.7   0.202s   0.097s    12.7   0.226s   0.035s    10.9
x2n1             0.037s   0.305s    19.9   0.196s   1.751s    11.4   0.210s   0.052s     6.2
ansi             0.031s   0.179s    19.7   0.194s   0.042s    12.6   0.221s   0.050s    10.6
atom             0.041s   0.203s    20.7   0.184s   0.062s    12.8   0.219s   0.048s    12.3
awards           0.033s   0.120s    19.7   0.203s   0.091s    10.8   0.223s   0.045s    10.4
banner           0.026s   0.001s     2.4   0.205s   0.001s     5.9   0.262s   0.001s     6.0
boyer            0.032s   0.131s    19.9   0.260s   0.102s    12.7   0.334s   0.059s    10.7
boyer2           0.034s   0.185s    19.7   0.242s   0.121s    12.8   0.323s   0.050s    11.4
calendar         0.035s   0.139s    19.7   0.226s   0.073s    10.8   0.262s   0.043s    10.1
cichelli         0.034s   0.158s    19.7   0.227s   0.131s    17.6   0.305s   0.058s    16.2
circsim          0.037s   0.115s    19.9   0.286s   0.097s    12.8   0.456s   0.058s    11.0
clausify         0.032s   0.114s    20.0   0.211s   0.156s    12.7   0.247s   0.052s    10.6
constraints      0.034s   0.308s    19.7   0.235s   0.267s    11.0   0.328s   0.136s    12.4
cryptarithm1     0.030s   0.392s    56.1   0.186s   0.720s    10.7   0.204s   0.129s    10.2
cryptarithm2     0.033s   0.316s    19.7   0.229s   0.252s    13.1   0.276s   0.053s    10.8
cse              0.031s   0.130s    19.7   0.217s   0.096s    10.3   0.262s   0.038s    10.5
dom-lt           0.061s   0.699s    20.2   0.379s   0.552s    14.3   0.675s   0.081s    12.7
eliza            0.034s   0.109s    19.8   0.218s   0.102s    11.2   0.308s   0.039s    10.7
exact-reals      0.045s   0.109s    19.9   0.276s   0.212s    11.6   0.543s   0.026s    11.1
expert           0.039s   0.128s    19.9   0.266s   0.062s    11.0   0.348s   0.037s    11.0
fft2             0.047s   0.154s    20.1   0.227s   0.152s    12.6   0.302s   0.051s    11.5
fibheaps         0.037s   0.308s    19.8   0.216s   0.652s    13.2   0.299s   0.066s    10.6
fish             0.032s   0.175s    46.1   0.194s   0.093s    12.2   0.292s   0.039s    10.1
gcd              0.030s   0.045s    19.7   0.180s   0.070s    10.6   0.194s   0.035s    10.4
integer          0.032s   0.093s    19.7   0.183s   0.089s    10.5   0.202s   0.035s    10.6
knights          0.032s   0.053s    19.7   0.269s   0.102s    10.7   0.362s   0.067s    10.6
lambda           0.035s   0.202s    19.7   0.264s   0.249s    13.0   0.353s   0.034s    10.7
last-piece       0.041s   0.622s   245.2   0.256s   0.316s    12.8   0.336s   0.155s    12.2
lcss             0.030s   0.128s    19.7   0.182s   0.063s    11.0   0.208s   0.047s    10.9
life             0.032s   0.056s    19.7   0.188s   0.042s    10.9   0.232s   0.020s    10.6
mandel           0.039s   0.105s    19.9   0.223s   0.110s    11.4   0.259s   0.036s    10.9
mandel2          0.034s   0.022s    19.7   0.203s   0.037s    11.0   0.247s   0.004s    10.2
mate             0.041s   0.019s    19.9   0.307s   0.042s    11.1   0.514s   0.020s    10.5
minimax        not measured
multiplier       0.032s   0.093s    19.8   0.253s   0.069s    11.0   0.400s   0.041s    10.4
para             0.036s   0.185s    19.9   0.286s   0.304s    12.8   0.478s   0.052s    10.7
power            0.039s   0.102s    19.9   0.225s   0.158s    11.1   0.333s   0.031s    10.7
pretty           0.023s   0.001s     2.5   0.209s   0.001s     6.6   0.247s   0.001s     6.3
primetest        0.034s   0.116s    19.7   0.208s   0.038s    11.5   0.249s   0.029s    10.3
puzzle           0.031s   0.119s    19.7   0.214s   0.194s    12.6   0.303s   0.058s    12.0
rewrite          0.037s   0.134s    19.9   0.283s   0.150s    10.9   0.416s   0.027s    10.6
scc              0.022s   0.001s     2.3   0.170s   0.001s     6.1   0.190s   0.001s     6.1
secretary      not measured
simple           0.068s   0.281s    80.6   0.495s   0.317s    43.9   1.423s   0.047s    36.1
sorting          0.037s   0.164s    28.9   0.217s   0.058s    21.1   0.267s   0.044s    21.4
sphere           0.043s   0.150s    20.0   0.254s   0.364s    12.8   0.441s   0.039s    10.4
treejoin         0.027s   0.231s    31.7   0.194s   0.210s    14.5   0.228s   0.078s    13.7
comp_lab_zift    0.041s   0.140s    20.3   0.312s   0.098s    12.7   0.428s   0.047s    10.4
event            0.035s   0.078s    19.9   0.242s   0.079s    11.3   0.285s   0.040s    10.7
fft              0.051s   0.078s    19.9   0.264s   0.104s    11.6   0.339s   0.031s    11.0
genfft           0.038s   0.166s    20.0   0.263s   0.091s    12.1   0.335s   0.034s    10.2
ida              0.037s   0.103s    19.7   0.259s   0.145s    11.0   0.316s   0.042s    10.4
listcompr        0.036s   0.097s    19.7   0.261s   0.048s    10.8   0.307s   0.038s    10.2
listcopy         0.038s   0.112s    19.7   0.259s   0.055s    10.7   0.285s   0.043s    10.2
nucleic2         0.064s   0.093s    20.2   0.690s   0.145s    12.6   0.736s   0.039s    10.9
parstof          0.058s   0.201s    19.9   0.530s   0.234s    13.0   0.820s   0.047s    11.5
sched            0.036s   0.127s    19.7   0.254s   0.109s    11.0   0.298s   0.035s    10.1
solid            0.055s   0.913s    20.2   0.379s   1.305s    14.1   0.390s   0.086s    11.9
transform        0.052s   0.087s    20.0   0.461s   0.081s    11.9   0.758s   0.043s    10.7
typecheck        0.038s   0.232s    42.6   0.268s   0.076s    27.8   0.345s   0.046s    10.3
wang             0.046s   0.126s    20.0   0.250s   0.100s    11.4   0.297s   0.044s    10.5
wave4main        0.043s   0.222s    20.0   0.268s   0.271s    11.2   0.321s   0.044s    10.4
shsc relative to ghc -O0 over 73 programs (geometric mean): compile 0.153, run 0.99, memory 1.64
shsc relative to ghc -O1 over 73 programs (geometric mean): compile 0.120, run 3.11, memory 1.84
```

## Speed against GHC, 2026-12-29 (commit 43e6acc)

`tools/nofib.py bench`: nofib's small and medium programs with their FAST input.
Release build of shsc against GHC 9.10.3, in the same VM (8 cores, Linux on
aarch64). Compile time is the best of 2 full builds with linking, run time the
best of 3. MB is the peak memory of the running program.

| shsc relative to (geometric mean, 73 programs) | compile time | run time | program memory |
| --- | --- | --- | --- |
| `ghc -O0` | 0.155 (6.5x faster) | 1.22 (22% slower) | 0.39 |
| `ghc -O1` | 0.121 (8.3x faster) | 3.80 (3.8x slower) | 0.43 |

Of the 70 programs that run for at least 10 ms with `ghc -O0`, shsc's is faster
than `-O0`'s in 23 and faster than `-O1`'s in one.

| compile one program | shsc | `ghc -O0` | `ghc -O1` |
| --- | --- | --- | --- |
| hello world, mean time | 22 ms | 147 ms | 199 ms |
| hello world, compiler memory | 14 MB | 160 MB | 163 MB |
| simple (1,124 lines), time | 64 ms | 470 ms | 1294 ms |
| simple, compiler memory | 39 MB | 204 MB | 254 MB |

| size of compiled programs, as built / stripped | shsc | `ghc -O0` | `ghc -O1` |
| --- | --- | --- | --- |
| hello world | 0.16 / 0.14 MB | 12.5 / 7.4 MB | 12.5 / 7.4 MB |
| simple | 0.73 / 0.61 MB | 13.5 / 7.9 MB | 12.9 / 7.6 MB |
| geometric mean of the 73 | 0.33 / 0.27 MB | 13.4 / 7.9 MB | 12.9 / 7.6 MB |

libc and libm are shared in all of them; shsc's needed libgc (0.2 MB) as well at that time, GHC's
libgmp (0.5 MB). The shsc binary is 30.8 MB, stripped 3.9 MB.

What to keep in mind:

- Other work was running in the VM, and two programs were measured at a time.
- shsc compiles the parts of its library that a program uses every time; GHC
  links a library that was compiled before. shsc uses several cores for code
  generation (hello world takes 23 ms on one), GHC was run without `-j`.
- Not measured: minimax (shsc's program does not finish in a minute) and
  secretary (GHC cannot build it here, System.Random is missing).
- The slowest against `-O1`: integrate 65x, solid 12x, gen_regexps 10x,
  dom-lt 9x.

```
                                     shsc                       -O0                       -O1
program         compile      run      MB  compile      run      MB  compile      run      MB
bernouilli       0.032s   0.124s     3.9   0.197s   0.044s    11.7   0.228s   0.025s    11.4
digits-of-e1     0.032s   0.052s     2.6   0.190s   0.082s    11.0   0.219s   0.025s    10.2
digits-of-e2     0.033s   0.110s     2.8   0.187s   0.054s    11.0   0.227s   0.031s    10.4
exp3_8           0.028s   0.147s     3.2   0.173s   0.047s    15.0   0.200s   0.051s    14.9
gen_regexps      0.026s   0.639s     2.9   0.204s   0.399s    11.0   0.239s   0.066s    10.0
integrate        0.038s   1.872s   113.2   0.182s   0.224s    11.0   0.217s   0.029s    10.8
kahan            0.036s   0.227s     2.7   0.179s   2.839s    11.0   0.196s   0.066s    10.4
paraffins        0.043s   0.101s     2.8   0.209s   0.059s    11.1   0.261s   0.028s    10.7
primes           0.029s   0.162s    14.4   0.174s   0.095s    12.6   0.192s   0.043s    10.8
queens           0.028s   0.320s     2.5   0.171s   1.301s    12.2   0.188s   0.143s    10.3
rfib             0.038s   0.112s     2.5   0.158s   0.450s    10.8   0.182s   0.028s     6.6
tak              0.027s   0.066s     2.3   0.160s   0.472s    10.5   0.190s   0.034s     6.4
wheel-sieve1     0.031s   0.294s     3.7   0.188s   0.250s    12.6   0.228s   0.046s    10.3
wheel-sieve2     0.031s   0.087s     4.5   0.185s   0.096s    12.7   0.220s   0.035s    10.9
x2n1             0.036s   0.384s     2.7   0.186s   1.738s    11.4   0.208s   0.051s     6.2
ansi             0.032s   0.275s     3.0   0.188s   0.042s    12.6   0.218s   0.049s    10.6
atom             0.041s   0.304s     7.3   0.187s   0.061s    12.8   0.208s   0.047s    12.3
awards           0.033s   0.148s     2.6   0.200s   0.091s    10.8   0.235s   0.046s    10.4
banner           0.026s   0.001s     2.4   0.187s   0.001s     5.9   0.232s   0.001s     6.0
boyer            0.035s   0.207s     4.7   0.235s   0.100s    12.7   0.347s   0.058s    10.7
boyer2           0.034s   0.280s     7.5   0.243s   0.119s    12.8   0.304s   0.048s    11.4
calendar         0.033s   0.161s     2.7   0.205s   0.072s    10.8   0.254s   0.042s    10.1
cichelli         0.031s   0.161s    14.3   0.216s   0.127s    17.6   0.291s   0.057s    16.2
circsim          0.038s   0.188s     4.6   0.280s   0.096s    12.8   0.423s   0.057s    11.0
clausify         0.032s   0.162s     3.5   0.209s   0.151s    12.7   0.231s   0.052s    10.6
constraints      0.033s   0.377s     2.8   0.219s   0.259s    11.0   0.305s   0.136s    12.4
cryptarithm1     0.028s   0.377s     3.2   0.180s   0.725s    10.7   0.192s   0.128s    10.2
cryptarithm2     0.033s   0.379s     2.8   0.215s   0.247s    13.1   0.270s   0.051s    10.8
cse              0.029s   0.151s     2.6   0.210s   0.094s    10.3   0.255s   0.038s    10.4
dom-lt           0.060s   0.735s    12.0   0.378s   0.553s    14.5   0.653s   0.082s    12.7
eliza            0.034s   0.158s     3.3   0.214s   0.103s    11.2   0.339s   0.046s    10.7
exact-reals      0.049s   0.124s     3.1   0.279s   0.214s    11.6   0.547s   0.027s    11.1
expert           0.040s   0.187s     3.0   0.268s   0.063s    11.0   0.369s   0.038s    11.0
fft2             0.047s   0.175s     4.3   0.233s   0.151s    12.6   0.298s   0.050s    11.5
fibheaps         0.037s   0.379s     3.4   0.227s   0.664s    13.3   0.307s   0.066s    10.6
fish             0.033s   0.184s    40.1   0.198s   0.093s    12.2   0.305s   0.040s    10.1
gcd              0.030s   0.060s     2.6   0.177s   0.075s    10.6   0.208s   0.035s    10.4
integer          0.035s   0.107s     2.8   0.184s   0.089s    10.5   0.205s   0.035s    10.6
knights          0.031s   0.053s     3.5   0.268s   0.102s    10.7   0.379s   0.066s    10.6
lambda           0.038s   0.251s     3.1   0.269s   0.255s    13.0   0.365s   0.035s    10.7
last-piece       0.038s   1.216s   178.2   0.271s   0.319s    12.8   0.333s   0.156s    12.2
lcss             0.031s   0.153s     2.9   0.196s   0.066s    11.0   0.222s   0.049s    10.9
life             0.033s   0.062s     3.5   0.187s   0.041s    10.9   0.232s   0.022s    10.6
mandel           0.039s   0.112s     3.7   0.216s   0.110s    11.4   0.254s   0.036s    10.9
mandel2          0.033s   0.024s     2.7   0.199s   0.037s    11.0   0.241s   0.003s    10.2
mate             0.042s   0.022s     2.9   0.290s   0.042s    11.1   0.490s   0.019s    10.5
minimax        not measured
multiplier       0.031s   0.137s     3.3   0.240s   0.069s    11.0   0.386s   0.040s    10.4
para             0.038s   0.190s     4.7   0.267s   0.301s    12.8   0.459s   0.051s    10.7
power            0.036s   0.135s     3.7   0.215s   0.159s    11.1   0.306s   0.030s    10.7
pretty           0.023s   0.001s     2.5   0.199s   0.001s     6.6   0.236s   0.001s     6.3
primetest        0.041s   0.132s     4.0   0.206s   0.036s    11.5   0.255s   0.028s    10.3
puzzle           0.031s   0.147s     2.7   0.210s   0.190s    12.6   0.293s   0.057s    12.0
rewrite          0.036s   0.155s     3.0   0.279s   0.150s    10.9   0.401s   0.027s    10.6
scc              0.021s   0.001s     2.3   0.166s   0.001s     6.1   0.185s   0.001s     6.1
secretary      not measured
simple           0.064s   0.309s    65.0   0.470s   0.298s    43.9   1.294s   0.039s    36.1
sorting          0.032s   0.261s    12.3   0.202s   0.058s    21.1   0.252s   0.041s    20.5
sphere           0.038s   0.188s     3.3   0.238s   0.358s    12.8   0.396s   0.038s    10.4
treejoin         0.025s   0.193s    21.6   0.181s   0.202s    14.8   0.206s   0.078s    13.7
comp_lab_zift    0.038s   0.119s     8.3   0.282s   0.095s    12.7   0.397s   0.047s    10.4
event            0.033s   0.085s     4.7   0.225s   0.078s    11.3   0.259s   0.039s    10.7
fft              0.047s   0.110s     3.5   0.263s   0.106s    11.6   0.321s   0.034s    11.0
genfft           0.035s   0.153s     6.6   0.249s   0.089s    12.1   0.292s   0.033s    10.2
ida              0.034s   0.115s     2.7   0.241s   0.141s    11.0   0.298s   0.041s    10.4
listcompr        0.036s   0.133s     2.7   0.244s   0.047s    10.8   0.270s   0.037s    10.3
listcopy         0.033s   0.127s     2.7   0.235s   0.051s    10.7   0.269s   0.041s    10.3
nucleic2         0.061s   0.110s     3.3   0.666s   0.140s    12.6   0.699s   0.039s    10.9
parstof          0.056s   0.234s     6.6   0.499s   0.224s    12.9   0.774s   0.046s    11.5
sched            0.034s   0.162s     2.7   0.234s   0.108s    11.0   0.284s   0.034s    10.1
solid            0.052s   1.174s     9.6   0.368s   1.285s    14.1   0.414s   0.094s    11.9
transform        0.067s   0.183s     4.7   0.444s   0.082s    11.9   0.709s   0.043s    10.7
typecheck        0.035s   0.352s    27.5   0.257s   0.078s    27.8   0.350s   0.043s    10.3
wang             0.042s   0.156s     3.4   0.246s   0.098s    11.4   0.276s   0.042s    10.5
wave4main        0.041s   0.296s     3.8   0.259s   0.266s    11.2   0.306s   0.043s    10.4
shsc relative to ghc -O0 over 73 programs (geometric mean): compile 0.155, run 1.22, memory 0.39
shsc relative to ghc -O1 over 73 programs (geometric mean): compile 0.121, run 3.80, memory 0.43
```

## Packages from Hackage, 2026-12-30

| | |
| --- | --- |
| `.cabal` files on Hackage that can be read | 157,742 of 157,742, in 4 s |
| Resolver against cabal 3.16, 160 random packages, GHC 9.10.3's own packages taken as given | 94 solved by both, 56 by neither, 10 differ |
| Well-known packages (aeson, lens, pandoc, text, vector, ...) that resolve and fetch | 30 of 30 |
| ... whose modules all compile | 30 of 30 |
| Random packages that need only base, containers, array, split, void or pretty: resolve and fetch | 145 of 150 |
| ... whose modules all compile | 122 of 150 |

The 10 that differ: cabal also wants system libraries (3) and the dependencies of
executables (6), and one needs a bytestring that was pinned for the comparison only.

"Compiles" means that a program which imports every exposed module builds and runs
(`tools/packages.py small 150`); measured for 0.3.5. Of the 28 in the
sample that do not compile, nearly each has a gap of
its own, such as names that clash with newer ones in base, missing instances and syntax for
types that is not read yet.

Seven programs that use 30 packages, among them one with a web server, a client and tests
in hspec, one with lenses, one with splices and JSON, and a server and a client made with
servant, print the same as with GHC 9.10.3, also with `-O`: `tools/packages-check/run.sh`.

## Builds after a change

29 December 2026, best of 7 runs in the VM, milliseconds. "Before" is the compiler
without saved results; the programs are byte for byte the same.

| Program that uses | Build before | Now | Language server, one edit, before | Now |
| --- | --- | --- | --- | --- |
| only `base` | 22 | 15 | 5 | 1 |
| `text` | 282 | 67 | 115 | 13 |
| `vector` | 184 | 41 | 75 | 9 |
| `megaparsec` | 315 | 77 | 143 | 15 |
| `QuickCheck` | 315 | 92 | | |

The first build with a set of modules writes up to 50 MB, which takes it about 10 ms. An input at the prompt takes 7 ms instead of 20, and with
`text` about 17 instead of 150. `shsc lint` on the 54 programs of `tests/run` takes 83 ms
instead of 280.

`tests/run` and 25 packages from Hackage were each built without saved results, while
saving them, and with them. Nothing differed.

## Formatter

`shsc fmt` on 29 December 2026. Every file is checked as `docs/fmt.md` says.

| | |
| --- | --- |
| Base library, nofib, GHC's and Ormolu's tests: files this parser can read | 11,338 formatted, 4 refused |
| Files of those it cannot read, or with CPP and the like, left alone | 2,608 |
| GHC 9.10.3 reads the file the same before and after (`-ddump-parsed`), five random samples | 5,171 of 5,177 |
| Checking all 132 files of the base library | 0.08 s |

Three of the six are files that GHC must reject. In the other three only parentheses
around a context differ, which Ormolu adds as well.

Against Ormolu 0.9.0 (`tools/ormolu-check.py`), files that both can format:

| | Same | Differ | Lines that differ |
| --- | --- | --- | --- |
| Base library | 124 | 0 | 0 % |
| nofib | 426 | 23 | 0.4 % |
| GHC, all of its Haskell files | 9,177 | 402 | 1.5 % |

Most of what differs is on purpose; `docs/fmt.md` has the list.

## Lint

`shsc lint` on 29 December 2026, against the warnings of GHC 9.10.3 (`tools/lint-check.py`)
on the 305 files of nofib's `spectral`, `real` and `imaginary` that both read.

| Rule | Both | Only GHC | Only shsc |
| --- | --- | --- | --- |
| `missing-pattern`, `unreachable` | 379 | 157 | 0 |
| `unused-import` | 114 | 11 | 1 |
| `unused-definition` | 72 | 1,237 | 1 |
| `shadowing` | 327 | 222 | 0 |

Both findings that only shsc has are right: one name in an import list and one function
that only calls itself, which GHC reports on another line. Most of what only GHC has is in
files with CPP, where the rules hold back, names of the Prelude that are hidden, and unused
parts of patterns. The whole base library takes 0.5 s, 515 files of nofib 1.7 s.
