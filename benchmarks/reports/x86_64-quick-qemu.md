# x86_64-quick-qemu comparison

Architecture: `x86_64`. Profile: `quick`.

Measurement policy: `qemu-tcg-plugin-guest-insns-v1:qemu-11.2.0:rustc-1.100.1`.

Current workload contract: `f964978c3f2727738d08eb354c707228e98f8c924b0b457a2bdd7cb864a12f88`.

Instruction counts include runtime and startup work; they are not elapsed-time speed ratios.

Snapshots are independent. Stale values are retained for provenance and excluded from ratios.

## Stored versions and coverage

| Language             | Version / compiler commit                | Measured                         | Current rows | Audited current rows | Build flags  | Runtime flags |
| -------------------- | ---------------------------------------- | -------------------------------- | ------------ | -------------------- | ------------ | ------------- |
| Darklang             | 221a0cc772d9dc44a647482d0aa2a728bd63f370 | 2026-12-22T00:02:46.297997+00:00 | 29/29        | 29/29                | not recorded | not recorded  |
| Rust                 | 221a0cc772d9dc44a647482d0aa2a728bd63f370 | 2026-12-22T00:02:46.297997+00:00 | 29/29        | 29/29                | not recorded | not recorded  |
| Haskell              | not recorded                             | not recorded                     | 0/29         | 0/0                  | not recorded | not recorded  |
| Python               | not recorded                             | not recorded                     | 0/29         | 0/0                  | not recorded | not recorded  |
| Node                 | not recorded                             | not recorded                     | 0/29         | 0/0                  | not recorded | not recorded  |
| Roc                  | not recorded                             | not recorded                     | 0/29         | 0/0                  | not recorded | not recorded  |
| OCaml 5              | not recorded                             | not recorded                     | 0/29         | 0/0                  | not recorded | not recorded  |
| Koka                 | not recorded                             | not recorded                     | 0/29         | 0/0                  | not recorded | not recorded  |
| Darklang interpreter | not recorded                             | not recorded                     | 0/29         | 0/0                  | not recorded | not recorded  |

Audited means the implementation's algorithm and source have a current reviewed parity contract.
Output validation alone does not establish algorithm parity.

## Absolute instructions

| Benchmark       |   Darklang |       Rust |      Haskell |       Python |         Node |          Roc |      OCaml 5 |         Koka | Darklang interpreter |
| --------------- | ---------: | ---------: | -----------: | -----------: | -----------: | -----------: | -----------: | -----------: | -------------------: |
| ackermann       |  2,840,993 |  1,756,887 | not measured | not measured | not measured | not measured | not measured | not measured |         not measured |
| binary_trees    |    938,795 |  4,501,922 | not measured | not measured | not measured | not measured | not measured | not measured |         not measured |
| collatz         |    760,257 |    841,580 | not measured | not measured | not measured | not measured | not measured | not measured |         not measured |
| edigits         |  2,382,373 |    322,845 | not measured | not measured | not measured | not measured | not measured | not measured |         not measured |
| factorial       |      5,426 |    302,578 | not measured | not measured | not measured | not measured | not measured | not measured |         not measured |
| fannkuch        |    333,507 |    297,932 | not measured | not measured | not measured | not measured | not measured | not measured |         not measured |
| fasta           |    429,139 |    327,415 | not measured | not measured | not measured | not measured | not measured | not measured |         not measured |
| fft             |  2,659,039 |    492,850 | not measured | not measured | not measured | not measured | not measured | not measured |         not measured |
| fib             |    341,628 |    507,768 | not measured | not measured | not measured | not measured | not measured | not measured |         not measured |
| huffman         |  3,622,032 |    384,569 | not measured | not measured | not measured | not measured | not measured | not measured |         not measured |
| leibniz         |  2,152,887 |  1,093,511 | not measured | not measured | not measured | not measured | not measured | not measured |         not measured |
| mandelbrot      |  1,359,284 |  1,258,227 | not measured | not measured | not measured | not measured | not measured | not measured |         not measured |
| matmul          |     57,253 |    299,870 | not measured | not measured | not measured | not measured | not measured | not measured |         not measured |
| merkletrees     |    592,903 |    653,065 | not measured | not measured | not measured | not measured | not measured | not measured |         not measured |
| myers_diff      |  1,442,273 |    522,058 | not measured | not measured | not measured | not measured | not measured | not measured |         not measured |
| nbody           |    118,419 |    351,002 | not measured | not measured | not measured | not measured | not measured | not measured |         not measured |
| nqueen          |    529,475 |    694,518 | not measured | not measured | not measured | not measured | not measured | not measured |         not measured |
| nsieve          |    441,933 |    296,816 | not measured | not measured | not measured | not measured | not measured | not measured |         not measured |
| pisum           |    155,022 |    375,183 | not measured | not measured | not measured | not measured | not measured | not measured |         not measured |
| primes          |    156,041 |    393,741 | not measured | not measured | not measured | not measured | not measured | not measured |         not measured |
| quicksort       |    247,581 |    315,126 | not measured | not measured | not measured | not measured | not measured | not measured |         not measured |
| raytracer       |  1,818,837 |    490,547 | not measured | not measured | not measured | not measured | not measured | not measured |         not measured |
| regex_lite      |    308,905 |    345,760 | not measured | not measured | not measured | not measured | not measured | not measured |         not measured |
| spectral_norm   |    225,024 |    305,976 | not measured | not measured | not measured | not measured | not measured | not measured |         not measured |
| string_equality |    752,228 |    735,447 | not measured | not measured | not measured | not measured | not measured | not measured |         not measured |
| sum_to_n        |     54,542 |    294,721 | not measured | not measured | not measured | not measured | not measured | not measured |         not measured |
| tak             | 56,730,993 | 42,400,451 | not measured | not measured | not measured | not measured | not measured | not measured |         not measured |
| tinytemplate    | 98,636,375 |    668,897 | not measured | not measured | not measured | not measured | not measured | not measured |         not measured |
| warden          |    244,921 |    303,633 | not measured | not measured | not measured | not measured | not measured | not measured |         not measured |

## Instructions relative to Rust

Ratios for unaudited implementations are informational comparisons of validated output.

| Benchmark       | Darklang |   Rust |     Haskell |      Python |        Node |         Roc |     OCaml 5 |        Koka | Darklang interpreter |
| --------------- | -------: | -----: | ----------: | ----------: | ----------: | ----------: | ----------: | ----------: | -------------------: |
| ackermann       |   1.617x | 1.000x | unavailable | unavailable | unavailable | unavailable | unavailable | unavailable |          unavailable |
| binary_trees    |   0.209x | 1.000x | unavailable | unavailable | unavailable | unavailable | unavailable | unavailable |          unavailable |
| collatz         |   0.903x | 1.000x | unavailable | unavailable | unavailable | unavailable | unavailable | unavailable |          unavailable |
| edigits         |   7.379x | 1.000x | unavailable | unavailable | unavailable | unavailable | unavailable | unavailable |          unavailable |
| factorial       |   0.018x | 1.000x | unavailable | unavailable | unavailable | unavailable | unavailable | unavailable |          unavailable |
| fannkuch        |   1.119x | 1.000x | unavailable | unavailable | unavailable | unavailable | unavailable | unavailable |          unavailable |
| fasta           |   1.311x | 1.000x | unavailable | unavailable | unavailable | unavailable | unavailable | unavailable |          unavailable |
| fft             |   5.395x | 1.000x | unavailable | unavailable | unavailable | unavailable | unavailable | unavailable |          unavailable |
| fib             |   0.673x | 1.000x | unavailable | unavailable | unavailable | unavailable | unavailable | unavailable |          unavailable |
| huffman         |   9.418x | 1.000x | unavailable | unavailable | unavailable | unavailable | unavailable | unavailable |          unavailable |
| leibniz         |   1.969x | 1.000x | unavailable | unavailable | unavailable | unavailable | unavailable | unavailable |          unavailable |
| mandelbrot      |   1.080x | 1.000x | unavailable | unavailable | unavailable | unavailable | unavailable | unavailable |          unavailable |
| matmul          |   0.191x | 1.000x | unavailable | unavailable | unavailable | unavailable | unavailable | unavailable |          unavailable |
| merkletrees     |   0.908x | 1.000x | unavailable | unavailable | unavailable | unavailable | unavailable | unavailable |          unavailable |
| myers_diff      |   2.763x | 1.000x | unavailable | unavailable | unavailable | unavailable | unavailable | unavailable |          unavailable |
| nbody           |   0.337x | 1.000x | unavailable | unavailable | unavailable | unavailable | unavailable | unavailable |          unavailable |
| nqueen          |   0.762x | 1.000x | unavailable | unavailable | unavailable | unavailable | unavailable | unavailable |          unavailable |
| nsieve          |   1.489x | 1.000x | unavailable | unavailable | unavailable | unavailable | unavailable | unavailable |          unavailable |
| pisum           |   0.413x | 1.000x | unavailable | unavailable | unavailable | unavailable | unavailable | unavailable |          unavailable |
| primes          |   0.396x | 1.000x | unavailable | unavailable | unavailable | unavailable | unavailable | unavailable |          unavailable |
| quicksort       |   0.786x | 1.000x | unavailable | unavailable | unavailable | unavailable | unavailable | unavailable |          unavailable |
| raytracer       |   3.708x | 1.000x | unavailable | unavailable | unavailable | unavailable | unavailable | unavailable |          unavailable |
| regex_lite      |   0.893x | 1.000x | unavailable | unavailable | unavailable | unavailable | unavailable | unavailable |          unavailable |
| spectral_norm   |   0.735x | 1.000x | unavailable | unavailable | unavailable | unavailable | unavailable | unavailable |          unavailable |
| string_equality |   1.023x | 1.000x | unavailable | unavailable | unavailable | unavailable | unavailable | unavailable |          unavailable |
| sum_to_n        |   0.185x | 1.000x | unavailable | unavailable | unavailable | unavailable | unavailable | unavailable |          unavailable |
| tak             |   1.338x | 1.000x | unavailable | unavailable | unavailable | unavailable | unavailable | unavailable |          unavailable |
| tinytemplate    | 147.461x | 1.000x | unavailable | unavailable | unavailable | unavailable | unavailable | unavailable |          unavailable |
| warden          |   0.807x | 1.000x | unavailable | unavailable | unavailable | unavailable | unavailable | unavailable |          unavailable |

## Aggregate comparisons

Fixed workload sets keep averages comparable as language coverage grows.
Geometric means are informational unless every included row is audited.

### Original 21 workloads

`ackermann`, `binary_trees`, `collatz`, `edigits`, `factorial`, `fannkuch`, `fasta`, `fib`, `leibniz`, `mandelbrot`, `matmul`, `merkletrees`, `nbody`, `nqueen`, `nsieve`, `pisum`, `primes`, `quicksort`, `spectral_norm`, `sum_to_n`, `tak`.

| Language             | Instructions / Rust | Total instructions | Current rows | Parity     |
| -------------------- | ------------------: | -----------------: | -----------: | ---------- |
| Darklang             |              0.653x |         70,853,475 |        21/21 | audited    |
| Rust                 |              1.000x |         57,591,134 |        21/21 | audited    |
| Haskell              |         unavailable |        unavailable |         0/21 | incomplete |
| Python               |         unavailable |        unavailable |         0/21 | incomplete |
| Node                 |         unavailable |        unavailable |         0/21 | incomplete |
| Roc                  |         unavailable |        unavailable |         0/21 | incomplete |
| OCaml 5              |         unavailable |        unavailable |         0/21 | incomplete |
| Koka                 |         unavailable |        unavailable |         0/21 | incomplete |
| Darklang interpreter |         unavailable |        unavailable |         0/21 | incomplete |

### All 29 workloads

`ackermann`, `binary_trees`, `collatz`, `edigits`, `factorial`, `fannkuch`, `fasta`, `fft`, `fib`, `huffman`, `leibniz`, `mandelbrot`, `matmul`, `merkletrees`, `myers_diff`, `nbody`, `nqueen`, `nsieve`, `pisum`, `primes`, `quicksort`, `raytracer`, `regex_lite`, `spectral_norm`, `string_equality`, `sum_to_n`, `tak`, `tinytemplate`, `warden`.

| Language             | Instructions / Rust | Total instructions | Current rows | Parity     |
| -------------------- | ------------------: | -----------------: | -----------: | ---------- |
| Darklang             |              1.072x |        180,338,085 |        29/29 | audited    |
| Rust                 |              1.000x |         61,534,895 |        29/29 | audited    |
| Haskell              |         unavailable |        unavailable |         0/29 | incomplete |
| Python               |         unavailable |        unavailable |         0/29 | incomplete |
| Node                 |         unavailable |        unavailable |         0/29 | incomplete |
| Roc                  |         unavailable |        unavailable |         0/29 | incomplete |
| OCaml 5              |         unavailable |        unavailable |         0/29 | incomplete |
| Koka                 |         unavailable |        unavailable |         0/29 | incomplete |
| Darklang interpreter |         unavailable |        unavailable |         0/29 | incomplete |
