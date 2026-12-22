# x86_64 QEMU Benchmark Results

Canonical quick-profile guest instruction counts under pinned QEMU.

**Compiler:** `221a0cc772d9dc44a647482d0aa2a728bd63f370` - Refresh development toolchains on December upstream
**Generated:** 2026-12-22T00:02:46.297997+00:00
**Track:** `x86_64-quick-qemu`
**Measurement policy:** `qemu-tcg-plugin-guest-insns-v1:qemu-11.2.0:rustc-1.100.1`
**Overall Dark/Rust:** `1.071684x`

| Benchmark       | Dark instructions | Rust instructions | Dark/Rust |
| --------------- | ----------------: | ----------------: | --------: |
| ackermann       |         2,840,993 |         1,756,887 |    1.617x |
| binary_trees    |           938,795 |         4,501,922 |    0.209x |
| collatz         |           760,257 |           841,580 |    0.903x |
| edigits         |         2,382,373 |           322,845 |    7.379x |
| factorial       |             5,426 |           302,578 |    0.018x |
| fannkuch        |           333,507 |           297,932 |    1.119x |
| fasta           |           429,139 |           327,415 |    1.311x |
| fft             |         2,659,039 |           492,850 |    5.395x |
| fib             |           341,628 |           507,768 |    0.673x |
| huffman         |         3,622,032 |           384,569 |    9.418x |
| leibniz         |         2,152,887 |         1,093,511 |    1.969x |
| mandelbrot      |         1,359,284 |         1,258,227 |    1.080x |
| matmul          |            57,253 |           299,870 |    0.191x |
| merkletrees     |           592,903 |           653,065 |    0.908x |
| myers_diff      |         1,442,273 |           522,058 |    2.763x |
| nbody           |           118,419 |           351,002 |    0.337x |
| nqueen          |           529,475 |           694,518 |    0.762x |
| nsieve          |           441,933 |           296,816 |    1.489x |
| pisum           |           155,022 |           375,183 |    0.413x |
| primes          |           156,041 |           393,741 |    0.396x |
| quicksort       |           247,581 |           315,126 |    0.786x |
| raytracer       |         1,818,837 |           490,547 |    3.708x |
| regex_lite      |           308,905 |           345,760 |    0.893x |
| spectral_norm   |           225,024 |           305,976 |    0.735x |
| string_equality |           752,228 |           735,447 |    1.023x |
| sum_to_n        |            54,542 |           294,721 |    0.185x |
| tak             |        56,730,993 |        42,400,451 |    1.338x |
| tinytemplate    |        98,636,375 |           668,897 |  147.461x |
| warden          |           244,921 |           303,633 |    0.807x |
