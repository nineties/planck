## Machine

Every version is measured on the same machine: Debian GNU/Linux 13 (trixie), Intel(R) Xeon(R) Platinum 8481C CPU @ 2.70GHz, 15.6 GiB memory, 4 cores.

## Versions

Each column of the tables below is one measured version, named by its tag or branch and the short commit. The commit is in this table.

| version | commit | date | run by |
|---|---|---|---|
| main (220b5fd) | [220b5fd](https://github.com/nineties/planck/commit/220b5fdac37914dbd35731bab35f2a624f990f4f) | 2026-11-23 | planck0 v0.1.5 |
| main (9fb8acd) | [9fb8acd](https://github.com/nineties/planck/commit/9fb8acd04825685849ef08a693bbb7e268da1ca8) | 2026-11-25 | planck0 v0.1.6 |
| main (3a9e872) | [3a9e872](https://github.com/nineties/planck/commit/3a9e872a2b73e6b3f812aab7d5d410047e8ea9a0) | 2026-11-25 | planck0 v0.1.6 |
| main (0f8a49a) | [0f8a49a](https://github.com/nineties/planck/commit/0f8a49aa5b0ca5410312a24b6ec7390a0d063bb8) | 2026-11-25 | planck0 v0.1.7 |
| main (9a459be) | [9a459be](https://github.com/nineties/planck/commit/9a459be80113e8c985eef43eda09803c1f774058) | 2026-11-28 | planck0 v0.1.12 |
| bench-new-syntax (0b054b3) | [0b054b3](https://github.com/nineties/planck/commit/0b054b322c3e0ae151acf711b83d3926cb351d54) | 2026-11-29 | planck0 v0.1.16 |
| main (cc4ae10) | [cc4ae10](https://github.com/nineties/planck/commit/cc4ae1053979ce43e0ee26491d97a04f7f63d4ee) | 2026-12-01 | planck0 v0.1.18 |
| 42b528a (42b528a) | [42b528a](https://github.com/nineties/planck/commit/42b528a59a6cc027b2e096845b9ba1c6868c39d8) | 2026-12-13 | planck0 v0.1.19 |

## Time per benchmark (seconds, median)

| benchmark | main (220b5fd) | main (9fb8acd) | main (3a9e872) | main (0f8a49a) | main (9a459be) | bench-new-syntax (0b054b3) | main (cc4ae10) | 42b528a (42b528a) |
|---|---:|---:|---:|---:|---:|---:|---:|---:|
| use_libs | 1.968 | 2.208 | 2.154 | 2.434 | 2.029 | 3.115 | 3.489 | 3.604 |
| recursion | 0.139 | 0.152 | 0.150 | 0.216 | 0.150 | 0.244 | 0.262 | 0.267 |
| match | 0.708 | 0.576 | 0.574 | 0.825 | 0.571 | 0.871 | 1.084 | 0.949 |
| partial_fusion | 0.587 | 0.750 | 0.726 | 1.064 | 0.747 | 1.124 | 1.030 | 1.219 |
| list_lib | 2.362 | 2.344 | 2.345 | 2.395 | 2.311 | 1.296 | 1.507 | 1.445 |
| vector_table | 0.445 | 0.399 | 0.395 | 0.444 | 0.332 | 0.627 | 0.494 | 0.498 |
| strings | 0.550 | 0.579 | 0.573 | 0.179 | 0.147 | 0.192 | 0.205 | 0.201 |
| bigint | 1.336 | 1.805 | 0.897 | 0.406 | 0.374 | 0.586 | 0.578 | 0.572 |
| bytes_bitset | 0.304 | 0.448 | 0.532 | 0.533 | 0.398 | 0.877 | 1.470 | 1.581 |
| effects_nondet | 0.283 | 0.429 | 0.301 | 0.370 | 0.310 | 0.546 | 0.737 | 0.593 |
| effects_state | 0.216 | 0.223 | 0.220 | 0.289 | 0.226 | 0.341 | 0.363 | 0.363 |
| exceptions | 1.079 | 0.925 | 1.079 | 1.330 | 1.010 | 1.397 | 1.463 | 1.470 |
| macro | 0.766 | 1.087 | 0.730 | 0.971 | 0.779 | 1.011 | 1.058 | 1.279 |
| gc_alloc | 2.885 | 1.973 | 1.983 | 10.998 | 49.821 | 13.067 | 0.884 | 0.980 |
| pretty_error | 1.388 | 2.894 | 2.885 | 3.086 | 2.582 | 2.963 | 3.068 | 3.015 |
| modules_records | 1.076 | 1.485 | 1.517 | 2.000 | 1.559 | 29.633 | 29.593 | 29.461 |
| loops_closures | 1.867 | 1.957 | 1.903 | 2.056 | 1.599 | 2.417 | 2.166 | 2.488 |
| getopt | 0.169 | 0.216 | 0.213 | 0.248 | 0.200 | 0.827 | 0.872 | 0.913 |
| syntax_extension | 0.348 | 3.633 | 2.757 | 0.675 | 0.467 | 0.628 | 0.978 | 0.720 |
| startup | 8.988 | 10.182 | 10.227 | 10.930 | 9.539 | 19.589 | 21.914 | 21.030 |
| build_by_planck0 | - | - | - | - | - | - | - | 934.303 |
| build_by_planck | - | - | - | - | - | - | - | 745.213 |

## Allocated memory per benchmark (MiB)

| benchmark | main (220b5fd) | main (9fb8acd) | main (3a9e872) | main (0f8a49a) | main (9a459be) | bench-new-syntax (0b054b3) | main (cc4ae10) | 42b528a (42b528a) |
|---|---:|---:|---:|---:|---:|---:|---:|---:|
| use_libs | 55.120 | 61.246 | 61.573 | 57.274 | 55.224 | 79.436 | 87.265 | 87.259 |
| recursion | 5.365 | 5.547 | 5.559 | 5.558 | 5.532 | 6.659 | 6.691 | 6.691 |
| match | 23.548 | 23.972 | 23.994 | 23.992 | 23.938 | 26.388 | 26.454 | 26.454 |
| partial_fusion | 34.570 | 34.800 | 34.812 | 34.811 | 34.783 | 36.124 | 36.162 | 36.162 |
| list_lib | 10.509 | 10.812 | 10.826 | 9.151 | 9.113 | 44.239 | 44.211 | 41.419 |
| vector_table | 8.929 | 12.064 | 12.095 | 11.256 | 10.126 | 12.978 | 12.842 | 12.842 |
| strings | 4.594 | 5.245 | 5.266 | 5.097 | 4.918 | 6.198 | 6.171 | 6.137 |
| bigint | 57.913 | 58.051 | 58.061 | 34.715 | 34.688 | 35.727 | 35.758 | 35.758 |
| bytes_bitset | 7.698 | 12.146 | 12.171 | 12.861 | 11.410 | 19.841 | 36.600 | 36.533 |
| effects_nondet | 8.622 | 9.292 | 9.341 | 9.329 | 9.207 | 16.937 | 17.044 | 17.095 |
| effects_state | 10.329 | 10.673 | 10.708 | 10.697 | 10.651 | 12.653 | 12.708 | 12.708 |
| exceptions | 46.038 | 46.214 | 46.227 | 46.224 | 46.200 | 47.174 | 47.200 | 47.200 |
| macro | 25.861 | 31.905 | 27.355 | 27.352 | 27.157 | 29.628 | 29.686 | 29.686 |
| gc_alloc | 54.162 | 54.424 | 54.444 | 54.440 | 54.405 | 57.755 | 57.798 | 57.798 |
| pretty_error | 31.066 | 56.575 | 56.587 | 58.218 | 49.055 | 76.059 | 77.524 | 75.433 |
| modules_records | 26.067 | 44.096 | 44.106 | 44.096 | 34.448 | 99.213 | 99.267 | 99.265 |
| loops_closures | 41.677 | 41.828 | 41.846 | 41.838 | 41.815 | 42.767 | 42.794 | 42.794 |
| getopt | 4.992 | 6.168 | 6.190 | 5.799 | 5.623 | 10.003 | 11.030 | 10.821 |
| syntax_extension | 11.471 | 12.571 | 12.567 | 12.532 | 12.473 | 18.554 | 18.703 | 18.703 |

