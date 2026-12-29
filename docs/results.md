# Results

## Optimized builds through clang, 2026-12-29 (commit 8471e8b)

`shsc build -O`, with clang 20, next to normal builds, on the same 73 nofib
programs. `minimax` was not measured and GHC cannot build `secretary` here.

| `shsc build -O` relative to (geometric mean, 73 programs) | compile time | run time | program memory |
| --- | --- | --- | --- |
| `shsc build` | 20.1 | 0.88 | 0.98 |
| `ghc -O0` | 3.10 | 0.49 | 0.90 |
| `ghc -O1` | 2.41 | 1.60 | 1.01 |

Of 69 programs that take over 20 ms, 10 are at least as fast as with `ghc -O1`.
Furthest behind: dom-lt 5.2 times, primetest 5.1, integrate 4.5, x2n1 4.3,
gen_regexps 3.9. Compiling takes 0.8 s (median) against 0.33 s, nearly all of it
in clang.

<details><summary>All programs</summary>

```
shsc-O                      shsc                       -O0                       -O1
program         compile      run      MB  compile      run      MB  compile      run      MB
bernouilli       0.856s   0.038s    18.5   0.043s   0.048s    18.5   0.309s   0.060s    11.7   0.247s   0.026s    11.4
digits-of-e1     0.774s   0.027s     6.2   0.047s   0.031s     6.4   0.316s   0.103s    10.8   0.238s   0.025s    10.2
digits-of-e2     0.708s   0.050s     6.5   0.033s   0.053s     6.5   0.195s   0.054s    11.0   0.227s   0.032s    10.4
exp3_8           0.538s   0.098s     6.4   0.030s   0.105s     6.4   0.185s   0.046s    15.0   0.202s   0.051s    14.9
gen_regexps      0.344s   0.259s    20.3   0.026s   0.292s    20.9   0.206s   0.396s    11.0   0.233s   0.066s    10.0
integrate        0.903s   0.127s    52.7   0.043s   0.121s    52.8   0.184s   0.222s    11.0   0.211s   0.028s    10.7
kahan            0.536s   0.085s     6.1   0.035s   0.089s     6.1   0.179s   2.987s    11.0   0.200s   0.064s    10.2
paraffins        0.742s   0.037s     6.4   0.039s   0.038s     6.4   0.198s   0.058s    11.1   0.259s   0.028s    10.6
primes           0.564s   0.136s     8.5   0.036s   0.157s    20.9   0.225s   0.110s    12.6   0.323s   0.052s    11.0
queens           0.908s   0.175s     6.4   0.036s   0.159s     6.3   0.186s   1.311s    12.2   0.187s   0.143s    10.2
rfib             0.805s   0.026s     4.0   0.040s   0.112s     4.1   0.160s   0.445s    10.8   0.181s   0.029s     6.5
tak              0.517s   0.018s     3.9   0.029s   0.066s     3.9   0.160s   0.458s    10.5   0.184s   0.033s     6.2
wheel-sieve1     0.634s   0.101s    19.7   0.032s   0.126s    20.7   0.186s   0.251s    12.6   0.214s   0.046s    10.4
wheel-sieve2     0.648s   0.037s    18.9   0.032s   0.042s    19.1   0.192s   0.094s    12.7   0.222s   0.035s    10.9
x2n1             0.711s   0.217s    35.3   0.054s   0.356s    37.3   0.342s   1.756s    11.4   0.197s   0.051s     6.2
ansi             0.627s   0.141s    26.9   0.039s   0.132s    26.8   0.275s   0.049s    12.6   0.371s   0.062s    10.6
atom             1.231s   0.093s    20.1   0.046s   0.104s    20.2   0.190s   0.061s    12.8   0.214s   0.047s    12.3
awards           0.781s   0.070s     6.3   0.038s   0.067s     6.3   0.201s   0.090s    10.8   0.232s   0.045s    10.4
banner           0.406s   0.001s     3.9   0.028s   0.001s     3.9   0.194s   0.001s     5.9   0.234s   0.001s     6.0
boyer            0.840s   0.068s    19.1   0.039s   0.069s    19.1   0.246s   0.102s    12.7   0.349s   0.059s    10.7
boyer2           0.800s   0.080s    19.8   0.042s   0.084s    19.8   0.240s   0.120s    12.8   0.311s   0.048s    11.4
calendar         0.665s   0.066s     6.3   0.036s   0.066s     6.2   0.211s   0.072s    10.8   0.256s   0.049s    10.2
cichelli         0.651s   0.066s    30.6   0.033s   0.076s    30.5   0.221s   0.133s    17.6   0.329s   0.057s    16.2
circsim          0.912s   0.064s    19.1   0.040s   0.065s    19.1   0.276s   0.100s    12.8   0.440s   0.057s    11.0
clausify         0.716s   0.110s     8.7   0.035s   0.121s     8.7   0.220s   0.149s    12.7   0.248s   0.052s    10.6
constraints      0.700s   0.180s     6.4   0.034s   0.171s     6.4   0.227s   0.260s    11.0   0.310s   0.136s    12.4
cryptarithm1     0.587s   0.195s     6.4   0.030s   0.184s     6.5   0.183s   0.707s    10.7   0.211s   0.128s    10.2
cryptarithm2     0.696s   0.227s     9.8   0.045s   0.276s     9.6   0.361s   0.320s    13.3   0.832s   0.110s    10.9
cse              0.808s   0.094s     6.2   0.044s   0.082s     6.1   0.331s   0.110s    10.3   0.662s   0.096s    10.6
dom-lt           2.600s   0.418s    19.8   0.063s   0.404s    19.8   0.391s   0.554s    14.3   0.667s   0.081s    12.6
eliza            1.403s   0.062s     6.4   0.067s   0.066s     6.6   0.346s   0.141s    11.2   0.513s   0.044s    10.7
exact-reals      0.972s   0.082s     6.8   0.050s   0.084s     6.9   0.279s   0.215s    11.6   0.549s   0.026s    11.1
expert           1.018s   0.121s     6.7   0.106s   0.074s     6.7   0.530s   0.104s    11.0   0.631s   0.042s    11.0
fft2             1.693s   0.135s    11.1   0.095s   0.137s    11.5   0.518s   0.272s    12.6   0.511s   0.053s    11.5
fibheaps         1.148s   0.173s     7.2   0.051s   0.343s     7.0   0.464s   1.529s    13.1   0.664s   0.126s    10.4
fish             0.852s   0.120s    22.3   0.049s   0.274s    35.7   0.442s   0.203s    12.3   0.680s   0.048s    10.4
gcd              1.302s   0.029s    10.5   0.074s   0.030s    10.4   0.383s   0.123s    10.6   0.407s   0.046s    10.2
integer          1.507s   0.093s     6.3   0.048s   0.089s     6.3   0.184s   0.090s    10.5   0.207s   0.035s    10.6
knights          0.711s   0.030s     6.4   0.034s   0.037s     6.4   0.278s   0.104s    10.7   0.361s   0.069s    10.6
lambda           0.736s   0.140s    18.1   0.036s   0.157s    18.1   0.428s   0.279s    13.0   0.438s   0.037s    10.7
last-piece       0.639s   0.279s   180.9   0.056s   0.299s   181.0   0.252s   0.317s    12.8   0.365s   0.160s    12.2
lcss             0.640s   0.071s     6.4   0.033s   0.073s     6.5   0.199s   0.068s    11.0   0.226s   0.050s    10.9
life             0.666s   0.027s     6.2   0.034s   0.029s     6.2   0.197s   0.043s    10.9   0.273s   0.021s    10.4
mandel           0.879s   0.056s     6.3   0.047s   0.073s     9.1   0.236s   0.110s    11.4   0.285s   0.036s    10.9
mandel2          0.664s   0.004s     6.5   0.035s   0.007s     6.5   0.206s   0.037s    11.0   0.239s   0.003s    10.2
mate             1.154s   0.012s     6.7   0.043s   0.013s     6.7   0.303s   0.043s    11.1   0.527s   0.022s    10.7
minimax        not measured
multiplier       1.829s   0.096s     6.6   0.093s   0.106s     6.5   0.868s   0.191s    11.0   1.503s   0.096s    10.4
para             2.678s   0.290s    18.6   0.109s   0.213s    11.1   0.807s   0.668s    12.8   0.928s   0.085s    10.7
power            1.861s   0.068s     6.9   0.056s   0.084s     6.7   0.391s   0.248s    11.1   0.719s   0.090s    10.9
pretty           1.002s   0.001s     4.0   0.033s   0.001s     4.0   0.700s   0.002s     6.6   0.907s   0.001s     6.3
primetest        2.305s   0.185s     6.5   0.048s   0.144s     6.6   0.425s   0.050s    11.5   0.504s   0.036s    10.3
puzzle           1.197s   0.123s    31.3   0.047s   0.133s    31.4   0.359s   0.290s    12.6   0.519s   0.065s    12.1
rewrite          1.771s   0.097s     6.4   0.074s   0.104s     6.2   0.532s   0.213s    10.9   0.735s   0.031s    10.6
scc              0.461s   0.001s     3.9   0.028s   0.001s     3.9   0.296s   0.001s     6.1   0.330s   0.001s     6.1
secretary      not measured
simple           2.717s   0.108s    58.5   0.083s   0.114s    59.0   0.552s   0.348s    44.0   1.555s   0.051s    36.1
sorting          1.037s   0.115s    15.9   0.075s   0.127s    16.0   0.414s   0.087s    17.1   0.500s   0.051s    21.6
sphere           1.138s   0.084s     6.6   0.046s   0.172s    13.8   0.276s   0.363s    12.8   0.423s   0.040s    10.4
treejoin         0.393s   0.153s    31.7   0.028s   0.174s    30.5   0.188s   0.205s    15.2   0.213s   0.077s    13.8
comp_lab_zift    0.952s   0.068s    19.9   0.041s   0.072s    20.2   0.304s   0.099s    12.7   0.421s   0.046s    10.4
event            0.604s   0.044s     6.8   0.035s   0.055s     6.8   0.233s   0.077s    11.3   0.270s   0.039s    10.5
fft              1.010s   0.042s    11.1   0.052s   0.044s    11.1   0.286s   0.104s    11.6   0.320s   0.030s    11.0
genfft           0.708s   0.078s    19.8   0.037s   0.079s    19.6   0.248s   0.089s    12.1   0.289s   0.032s    10.3
ida              0.710s   0.054s     6.3   0.036s   0.055s     6.3   0.249s   0.142s    11.0   0.307s   0.042s    10.4
listcompr        0.656s   0.043s     6.3   0.037s   0.047s     6.3   0.260s   0.048s    10.8   0.297s   0.037s    10.1
listcopy         0.682s   0.049s    18.5   0.036s   0.052s     6.3   0.244s   0.051s    10.7   0.282s   0.044s    10.1
nucleic2         0.886s   0.040s     7.8   0.063s   0.066s     7.7   0.681s   0.143s    12.6   0.731s   0.044s    10.9
parstof          2.296s   0.094s    22.2   0.072s   0.119s    22.4   0.534s   0.236s    13.0   0.784s   0.046s    11.5
sched            0.657s   0.065s     6.4   0.037s   0.060s     6.4   0.245s   0.110s    11.0   0.294s   0.035s    10.1
solid            1.196s   0.144s    19.9   0.056s   0.196s    19.9   0.363s   1.293s    14.1   0.475s   0.089s    11.9
transform        2.400s   0.042s    11.2   0.058s   0.045s    11.0   0.467s   0.084s    11.9   1.430s   0.048s    10.7
typecheck        1.500s   0.111s    25.6   0.090s   0.120s    35.4   0.542s   0.124s    27.8   0.699s   0.058s    10.4
wang             1.792s   0.102s     6.7   0.098s   0.072s     7.2   0.363s   0.145s    11.4   0.484s   0.049s    10.5
wave4main        1.236s   0.184s     7.0   0.055s   0.185s     7.2   0.427s   0.441s    11.2   0.517s   0.061s    10.4
shsc relative to ghc shsc over 73 programs (geometric mean): compile 20.110, run 0.88, memory 0.98
shsc relative to ghc -O0 over 73 programs (geometric mean): compile 3.096, run 0.49, memory 0.90
shsc relative to ghc -O1 over 73 programs (geometric mean): compile 2.411, run 1.60, memory 1.01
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

## Packages from Hackage, 2026-12-29

| | |
| --- | --- |
| `.cabal` files on Hackage that can be read | 157,742 of 157,742, in 4 s |
| Resolver against cabal 3.16, 160 random packages, GHC 9.10.3's own packages taken as given | 94 solved by both, 56 by neither, 10 differ |
| Well-known packages (aeson, lens, pandoc, text, vector, ...) that resolve and fetch | 30 of 30 |
| ... whose modules all compile | 2 of 30 (split, void) |
| Random packages that need only base, containers, array, split, void or pretty: resolve and fetch | 145 of 150 |
| ... whose modules all compile | 60 of 150 |

The 10 that differ: cabal also wants system libraries (3) and the dependencies of
executables (6), and one needs a bytestring that was pinned for the comparison only.

"Compiles" means that a program which imports every exposed module builds and runs
(`tools/packages.py small 150`). What stops the others is the compiler. Most often:
associated types, data and type families, default signatures, infix heads of types and
classes (``class e `Has` t``, `data a :+: b`), infix type operators in classes and
contexts, promoted constructors (`'[]`), `deriving Typeable`, and the modules
`Data.Data`, `Data.Coerce`, `Data.Foldable1`, `Data.Functor.Contravariant`,
`GHC.Stack`, `GHC.Generics`, `Foreign.*` and `Text.ParserCombinators.ReadP`.

## Formatter

`shsc fmt` on 29 December 2026. Every file is checked as `docs/fmt.md` says.

| | |
| --- | --- |
| Base library, nofib, GHC's and Ormolu's tests: files this parser can read | 8,683 formatted, 3 refused |
| Files of those it cannot read, or with CPP and the like, left alone | 5,263 |
| GHC 9.10.3 reads the file the same before and after (`-ddump-parsed`), three random samples | 3,090 of 3,093 |
| Checking all 132 files of the base library | 0.08 s |

The three are files that GHC must reject.

Against Ormolu 0.9.0 (`tools/ormolu-check.py`), files that both can format:

| | Same | Differ | Lines that differ |
| --- | --- | --- | --- |
| Base library | 124 | 0 | 0 % |
| nofib | 422 | 22 | 0.4 % |
| GHC, all of its Haskell files | 6,800 | 319 | 1.9 % |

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
