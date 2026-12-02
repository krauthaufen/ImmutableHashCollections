The comparison of FDA with the trie on all operations is in [fda-vs-trie.md](fda-vs-trie.md); the ordered maps were not rerun, see [2026-11](../2026-11/README.md).

# Hash maps

Time and allocation per element (per call for computeDelta), `int` keys and values. Best value per column in bold.

## add

**.NET 10.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 | N = 100000 |
|---|---:|---:|---:|---:|---:|
| HashMapOkasaki | 36.4 ns | 74.2 ns | **107.2 ns** | 247.8 ns | 657.9 ns |
| HashMapAdaptiveOld | 69.5 ns | 117.0 ns | 170.1 ns | 312.8 ns | 798.3 ns |
| FDA | 53.4 ns | 103.3 ns | 137.7 ns | 301.1 ns | 739.1 ns |
| Hamt | 33.6 ns | 67.9 ns | 109.2 ns | **154.6 ns** | 426.7 ns |
| ImTools | **25.0 ns** | 68.5 ns | 130.1 ns | 290.6 ns | 668.9 ns |
| FSharpMap | 42.9 ns | 86.4 ns | 130.2 ns | 268.6 ns | 598.6 ns |
| FSharpX | 127.8 ns | 171.0 ns | 238.1 ns | 446.6 ns | 829.0 ns |
| ImmutableDictionary | 94.6 ns | 147.6 ns | 207.9 ns | 432.6 ns | 869.9 ns |
| HashCollections | 43.8 ns | 78.0 ns | 139.7 ns | 306.7 ns | 645.9 ns |
| LanguageExt | 67.8 ns | **62.0 ns** | 134.5 ns | 162.5 ns | **364.5 ns** |

**.NET 8.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 | N = 100000 |
|---|---:|---:|---:|---:|---:|
| HashMapOkasaki | 42.5 ns | 77.7 ns | 108.4 ns | 235.0 ns | 655.5 ns |
| HashMapAdaptiveOld | 84.2 ns | 132.6 ns | 196.2 ns | 317.1 ns | 849.1 ns |
| FDA | 62.0 ns | 129.4 ns | 174.8 ns | 282.2 ns | 756.5 ns |
| Hamt | 44.2 ns | 80.5 ns | **108.0 ns** | **148.7 ns** | 434.9 ns |
| ImTools | **27.4 ns** | **70.3 ns** | 132.1 ns | 267.5 ns | 661.6 ns |
| FSharpMap | 51.0 ns | 94.2 ns | 137.1 ns | 239.2 ns | 617.5 ns |
| FSharpX | 136.1 ns | 180.2 ns | 279.2 ns | 386.4 ns | 843.7 ns |
| ImmutableDictionary | 106.7 ns | 165.2 ns | 228.0 ns | 412.1 ns | 876.5 ns |
| HashCollections | 41.3 ns | 92.2 ns | 158.7 ns | 312.2 ns | 720.1 ns |
| LanguageExt | 73.3 ns | 79.4 ns | 152.2 ns | 182.4 ns | **377.8 ns** |

**.NET 10.0, allocated**

| | N = 10 | N = 100 | N = 1000 | N = 10000 | N = 100000 |
|---|---:|---:|---:|---:|---:|
| HashMapOkasaki | 244 B | 395 B | 554 B | 712 B | 872 B |
| HashMapAdaptiveOld | 298 B | 428 B | 561 B | 694 B | 827 B |
| FDA | 251 B | 403 B | 562 B | 720 B | 880 B |
| Hamt | 246 B | 495 B | 677 B | 911 B | 1.1 KB |
| ImTools | **118 B** | **233 B** | **332 B** | **433 B** | **537 B** |
| FSharpMap | 254 B | 430 B | 585 B | 750 B | 916 B |
| FSharpX | 496 B | 663 B | 963 B | 1.2 KB | 1.3 KB |
| ImmutableDictionary | 331 B | 510 B | 700 B | 889 B | 1.1 KB |
| HashCollections | 242 B | 948 B | 1.3 KB | 1.9 KB | 2.5 KB |
| LanguageExt | 342 B | 485 B | 798 B | 994 B | 1.1 KB |

## applyDelta (10 edits)

**.NET 10.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 | N = 100000 |
|---|---:|---:|---:|---:|---:|
| FDA | 274.8 ns | 610.5 ns | 1.06 us | 1.35 us | 2.00 us |
| Hamt | **120.1 ns** | **404.1 ns** | **678.2 ns** | **925.7 ns** | **1.04 us** |

**.NET 8.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 | N = 100000 |
|---|---:|---:|---:|---:|---:|
| FDA | 311.8 ns | 658.9 ns | 1.23 us | 1.49 us | 2.11 us |
| Hamt | **146.1 ns** | **461.8 ns** | **828.5 ns** | **1.01 us** | **1.22 us** |

**.NET 10.0, allocated**

| | N = 10 | N = 100 | N = 1000 | N = 10000 | N = 100000 |
|---|---:|---:|---:|---:|---:|
| FDA | 1.4 KB | 2.8 KB | 4.8 KB | 5.7 KB | **7.6 KB** |
| Hamt | **600 B** | **1.9 KB** | **3.8 KB** | **5.6 KB** | 8.1 KB |

## computeDelta (10 edits)

**.NET 10.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 | N = 100000 |
|---|---:|---:|---:|---:|---:|
| HashMapOkasaki | 393.6 ns | 1.49 us | 3.20 us | 3.85 us | 5.76 us |
| HashMapAdaptiveOld | 1.09 us | 8.41 us | 85.41 us | 878.08 us | 9.67 ms |
| FDA | 123.5 ns | **257.8 ns** | **456.4 ns** | **549.5 ns** | 780.2 ns |
| Hamt | **61.7 ns** | 285.8 ns | 480.3 ns | 623.9 ns | **754.7 ns** |

**.NET 8.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 | N = 100000 |
|---|---:|---:|---:|---:|---:|
| HashMapOkasaki | 443.6 ns | 1.72 us | 3.47 us | 4.42 us | 6.10 us |
| HashMapAdaptiveOld | 1.37 us | 10.77 us | 101.33 us | 1.07 ms | 12.09 ms |
| FDA | 153.0 ns | 289.4 ns | **524.1 ns** | **612.0 ns** | 847.1 ns |
| Hamt | **72.0 ns** | **283.4 ns** | 532.6 ns | 671.4 ns | **820.4 ns** |

**.NET 10.0, allocated**

| | N = 10 | N = 100 | N = 1000 | N = 10000 | N = 100000 |
|---|---:|---:|---:|---:|---:|
| HashMapOkasaki | 1.5 KB | 4.6 KB | 9.5 KB | 11.8 KB | 17.0 KB |
| HashMapAdaptiveOld | 3.5 KB | 18.1 KB | 158.9 KB | 1.5 MB | 15.3 MB |
| FDA | 568 B | 744 B | 832 B | 832 B | 832 B |
| Hamt | **192 B** | **216 B** | **360 B** | **696 B** | **360 B** |

## lookup (missing)

**.NET 10.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 | N = 100000 |
|---|---:|---:|---:|---:|---:|
| HashMapOkasaki | 3.9 ns | 6.1 ns | 10.3 ns | 53.6 ns | 110.6 ns |
| HashMapAdaptiveOld | 8.9 ns | 14.8 ns | 19.4 ns | 62.2 ns | 100.0 ns |
| FDA | 4.9 ns | 9.7 ns | 14.0 ns | 59.1 ns | 115.6 ns |
| Hamt | **1.4 ns** | **1.9 ns** | **2.2 ns** | **3.0 ns** | **9.2 ns** |
| ImTools | 1.7 ns | 4.1 ns | 8.5 ns | 52.7 ns | 132.8 ns |
| FSharpMap | 3.2 ns | 6.5 ns | 9.6 ns | 51.2 ns | 94.2 ns |
| FSharpX | 18.9 ns | 23.6 ns | 29.3 ns | 40.0 ns | 47.4 ns |
| ImmutableDictionary | 2.1 ns | 3.3 ns | 6.4 ns | 48.2 ns | 92.0 ns |
| HashCollections | 6.1 ns | 6.5 ns | 6.6 ns | 9.1 ns | 11.5 ns |
| LanguageExt | 3.1 ns | 4.8 ns | 6.5 ns | 11.0 ns | 21.8 ns |

**.NET 8.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 | N = 100000 |
|---|---:|---:|---:|---:|---:|
| HashMapOkasaki | 4.4 ns | 5.7 ns | 9.8 ns | 54.8 ns | 112.4 ns |
| HashMapAdaptiveOld | 10.3 ns | 17.2 ns | 23.5 ns | 65.8 ns | 109.6 ns |
| FDA | 6.5 ns | 11.6 ns | 14.2 ns | 56.4 ns | 118.7 ns |
| Hamt | 1.8 ns | **2.4 ns** | **2.7 ns** | **3.5 ns** | **10.1 ns** |
| ImTools | **1.7 ns** | 4.4 ns | 8.2 ns | 51.3 ns | 132.1 ns |
| FSharpMap | 3.1 ns | 5.9 ns | 9.3 ns | 49.7 ns | 91.7 ns |
| FSharpX | 21.8 ns | 29.9 ns | 34.8 ns | 47.1 ns | 54.4 ns |
| ImmutableDictionary | 2.6 ns | 4.0 ns | 7.5 ns | 46.5 ns | 91.4 ns |
| HashCollections | 3.2 ns | 4.1 ns | 4.6 ns | 6.2 ns | 18.6 ns |
| LanguageExt | 5.0 ns | 9.9 ns | 13.7 ns | 18.1 ns | 28.8 ns |

**.NET 10.0, allocated**

| | N = 10 | N = 100 | N = 1000 | N = 10000 | N = 100000 |
|---|---:|---:|---:|---:|---:|
| HashMapOkasaki | **0 B** | **0 B** | **0 B** | **0 B** | **0 B** |
| HashMapAdaptiveOld | **0 B** | **0 B** | **0 B** | **0 B** | **0 B** |
| FDA | **0 B** | **0 B** | **0 B** | **0 B** | **0 B** |
| Hamt | **0 B** | **0 B** | **0 B** | **0 B** | **0 B** |
| ImTools | **0 B** | **0 B** | **0 B** | **0 B** | **0 B** |
| FSharpMap | **0 B** | **0 B** | **0 B** | **0 B** | **0 B** |
| FSharpX | 24 B | 24 B | 24 B | 24 B | 24 B |
| ImmutableDictionary | **0 B** | **0 B** | **0 B** | **0 B** | **0 B** |
| HashCollections | **0 B** | **0 B** | **0 B** | **0 B** | **0 B** |
| LanguageExt | 5 B | 5 B | **0 B** | **0 B** | **0 B** |

## ofArray

**.NET 10.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 | N = 100000 |
|---|---:|---:|---:|---:|---:|
| HashMapOkasaki | 12.2 ns | 23.5 ns | 34.1 ns | 93.0 ns | 167.4 ns |
| HashMapAdaptiveOld | 39.2 ns | 79.3 ns | 122.1 ns | 213.7 ns | 576.7 ns |
| FDA | 18.2 ns | 29.4 ns | 43.3 ns | 97.4 ns | 172.0 ns |
| Hamt | **10.9 ns** | **18.2 ns** | **18.4 ns** | **20.6 ns** | **41.1 ns** |
| ImTools | 12.1 ns | 35.7 ns | 85.6 ns | 197.2 ns | 452.9 ns |
| FSharpMap | 20.6 ns | 48.0 ns | 81.5 ns | 171.5 ns | 407.0 ns |
| FSharpX | 76.0 ns | 78.8 ns | 111.3 ns | 159.1 ns | 230.4 ns |
| ImmutableDictionary | 23.1 ns | 43.8 ns | 65.4 ns | 151.7 ns | 241.1 ns |
| HashCollections | 23.1 ns | 43.1 ns | 91.1 ns | 183.4 ns | 421.4 ns |
| LanguageExt | 29.3 ns | 63.5 ns | 95.6 ns | 122.9 ns | 281.6 ns |

**.NET 8.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 | N = 100000 |
|---|---:|---:|---:|---:|---:|
| HashMapOkasaki | 13.8 ns | 25.4 ns | 35.7 ns | 93.9 ns | 160.8 ns |
| HashMapAdaptiveOld | 50.4 ns | 89.3 ns | 140.1 ns | 256.1 ns | 615.2 ns |
| FDA | 21.6 ns | 39.9 ns | 68.8 ns | 104.8 ns | 178.8 ns |
| Hamt | **11.6 ns** | **18.8 ns** | **20.0 ns** | **20.8 ns** | **39.7 ns** |
| ImTools | 14.0 ns | 38.5 ns | 90.7 ns | 203.6 ns | 456.4 ns |
| FSharpMap | 22.1 ns | 58.3 ns | 95.8 ns | 190.5 ns | 443.8 ns |
| FSharpX | 93.1 ns | 92.9 ns | 129.1 ns | 200.1 ns | 252.4 ns |
| ImmutableDictionary | 31.9 ns | 47.1 ns | 75.3 ns | 158.9 ns | 242.1 ns |
| HashCollections | 28.0 ns | 53.5 ns | 100.0 ns | 209.2 ns | 460.7 ns |
| LanguageExt | 35.1 ns | 74.8 ns | 109.2 ns | 142.3 ns | 321.4 ns |

**.NET 10.0, allocated**

| | N = 10 | N = 100 | N = 1000 | N = 10000 | N = 100000 |
|---|---:|---:|---:|---:|---:|
| HashMapOkasaki | 75 B | 80 B | 80 B | 80 B | 80 B |
| HashMapAdaptiveOld | 227 B | 348 B | 482 B | 614 B | 747 B |
| FDA | 83 B | 88 B | 88 B | 88 B | 88 B |
| Hamt | 64 B | 85 B | 69 B | 60 B | 70 B |
| ImTools | 71 B | 163 B | 271 B | 374 B | 477 B |
| FSharpMap | 137 B | 290 B | 450 B | 611 B | 778 B |
| FSharpX | 222 B | 193 B | 263 B | 302 B | 197 B |
| ImmutableDictionary | **60 B** | **57 B** | **56 B** | **56 B** | **56 B** |
| HashCollections | 158 B | 514 B | 1.0 KB | 1.6 KB | 2.1 KB |
| LanguageExt | 172 B | 442 B | 663 B | 818 B | 1.1 KB |

## lookup (existing)

**.NET 10.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 | N = 100000 |
|---|---:|---:|---:|---:|---:|
| HashMapOkasaki | 4.9 ns | 8.7 ns | 13.6 ns | 56.5 ns | 108.3 ns |
| HashMapAdaptiveOld | 20.8 ns | 26.0 ns | 32.7 ns | 76.1 ns | 109.6 ns |
| FDA | 6.9 ns | 11.5 ns | 15.3 ns | 61.2 ns | 119.8 ns |
| Hamt | 1.9 ns | **2.4 ns** | **3.0 ns** | **4.3 ns** | **11.3 ns** |
| ImTools | **1.6 ns** | 3.5 ns | 8.1 ns | 63.7 ns | 132.3 ns |
| FSharpMap | 2.7 ns | 5.3 ns | 8.4 ns | 47.9 ns | 81.7 ns |
| FSharpX | 54.1 ns | 59.9 ns | 62.7 ns | 78.1 ns | 93.2 ns |
| ImmutableDictionary | 2.1 ns | 3.5 ns | 6.7 ns | 42.6 ns | 76.8 ns |
| HashCollections | 6.5 ns | 6.8 ns | 7.0 ns | 7.2 ns | 12.8 ns |
| LanguageExt | 8.4 ns | 6.8 ns | 8.6 ns | 11.2 ns | 21.0 ns |

**.NET 8.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 | N = 100000 |
|---|---:|---:|---:|---:|---:|
| HashMapOkasaki | 5.6 ns | 6.2 ns | 10.6 ns | 56.9 ns | 110.1 ns |
| HashMapAdaptiveOld | 22.9 ns | 29.4 ns | 35.6 ns | 80.7 ns | 117.6 ns |
| FDA | 8.6 ns | 11.4 ns | 16.2 ns | 64.1 ns | 122.2 ns |
| Hamt | 2.3 ns | **2.9 ns** | **3.4 ns** | **4.8 ns** | **12.5 ns** |
| ImTools | **1.6 ns** | 3.6 ns | 9.1 ns | 61.6 ns | 133.1 ns |
| FSharpMap | 2.7 ns | 5.4 ns | 9.2 ns | 45.6 ns | 78.8 ns |
| FSharpX | 55.2 ns | 63.3 ns | 68.4 ns | 84.1 ns | 93.4 ns |
| ImmutableDictionary | 2.2 ns | 4.3 ns | 8.3 ns | 43.1 ns | 77.5 ns |
| HashCollections | 7.7 ns | 8.7 ns | 8.2 ns | 9.5 ns | 21.6 ns |
| LanguageExt | 14.3 ns | 18.1 ns | 22.4 ns | 27.3 ns | 38.5 ns |

**.NET 10.0, allocated**

| | N = 10 | N = 100 | N = 1000 | N = 10000 | N = 100000 |
|---|---:|---:|---:|---:|---:|
| HashMapOkasaki | **0 B** | **0 B** | **0 B** | **0 B** | **0 B** |
| HashMapAdaptiveOld | 48 B | 48 B | 48 B | 48 B | 48 B |
| FDA | **0 B** | **0 B** | **0 B** | **0 B** | **0 B** |
| Hamt | **0 B** | **0 B** | **0 B** | **0 B** | **0 B** |
| ImTools | **0 B** | **0 B** | **0 B** | **0 B** | **0 B** |
| FSharpMap | **0 B** | **0 B** | **0 B** | **0 B** | **0 B** |
| FSharpX | 24 B | 24 B | 24 B | 24 B | 24 B |
| ImmutableDictionary | **0 B** | **0 B** | **0 B** | **0 B** | **0 B** |
| HashCollections | **0 B** | **0 B** | **0 B** | **0 B** | **0 B** |
| LanguageExt | 24 B | 2 B | **0 B** | **0 B** | 0 B |

## remove

**.NET 10.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 | N = 100000 |
|---|---:|---:|---:|---:|---:|
| HashMapOkasaki | 17.2 ns | 40.2 ns | 68.4 ns | 160.5 ns | 345.6 ns |
| HashMapAdaptiveOld | 39.8 ns | 72.9 ns | 112.5 ns | 202.7 ns | 394.7 ns |
| FDA | 25.4 ns | 55.1 ns | 91.7 ns | 189.2 ns | 404.5 ns |
| Hamt | 17.7 ns | **38.3 ns** | **64.7 ns** | **101.2 ns** | **219.1 ns** |
| ImTools | **13.0 ns** | 40.2 ns | 80.4 ns | 210.9 ns | 362.7 ns |
| FSharpMap | 20.5 ns | 46.5 ns | 83.4 ns | 167.4 ns | 344.0 ns |
| FSharpX | 105.9 ns | 150.8 ns | 221.6 ns | 321.6 ns | 611.0 ns |
| ImmutableDictionary | 32.3 ns | 71.2 ns | 116.7 ns | 257.9 ns | 487.4 ns |
| HashCollections | 49.7 ns | 79.5 ns | 135.1 ns | 201.9 ns | 385.6 ns |
| LanguageExt | 27.8 ns | 42.9 ns | 75.0 ns | 112.5 ns | 219.4 ns |

**.NET 8.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 | N = 100000 |
|---|---:|---:|---:|---:|---:|
| HashMapOkasaki | 19.9 ns | **45.4 ns** | 75.0 ns | 167.5 ns | 359.0 ns |
| HashMapAdaptiveOld | 49.5 ns | 85.8 ns | 142.0 ns | 213.8 ns | 443.6 ns |
| FDA | 34.0 ns | 76.3 ns | 128.3 ns | 209.0 ns | 447.3 ns |
| Hamt | 24.0 ns | 47.7 ns | **73.3 ns** | **109.3 ns** | **246.2 ns** |
| ImTools | **14.2 ns** | 45.8 ns | 94.9 ns | 227.2 ns | 405.6 ns |
| FSharpMap | 22.6 ns | 53.1 ns | 86.2 ns | 173.9 ns | 387.3 ns |
| FSharpX | 114.1 ns | 162.8 ns | 223.1 ns | 351.4 ns | 645.2 ns |
| ImmutableDictionary | 34.5 ns | 76.8 ns | 138.4 ns | 277.6 ns | 541.5 ns |
| HashCollections | 53.6 ns | 83.0 ns | 141.0 ns | 218.5 ns | 445.8 ns |
| LanguageExt | 36.2 ns | 54.4 ns | 96.0 ns | 128.1 ns | 264.3 ns |

**.NET 10.0, allocated**

| | N = 10 | N = 100 | N = 1000 | N = 10000 | N = 100000 |
|---|---:|---:|---:|---:|---:|
| HashMapOkasaki | 77 B | 216 B | 376 B | 537 B | 696 B |
| HashMapAdaptiveOld | 144 B | 260 B | 393 B | 527 B | 660 B |
| FDA | 77 B | 216 B | 376 B | 537 B | 696 B |
| Hamt | 134 B | 288 B | 508 B | 753 B | 955 B |
| ImTools | **55 B** | **159 B** | **287 B** | **417 B** | **545 B** |
| FSharpMap | 131 B | 288 B | 445 B | 609 B | 775 B |
| FSharpX | 454 B | 599 B | 899 B | 1.1 KB | 1.3 KB |
| ImmutableDictionary | 137 B | 298 B | 488 B | 678 B | 865 B |
| HashCollections | 159 B | 513 B | 1.0 KB | 1.6 KB | 2.1 KB |
| LanguageExt | 150 B | 305 B | 504 B | 731 B | 930 B |

## toArray

**.NET 10.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 | N = 100000 |
|---|---:|---:|---:|---:|---:|
| HashMapOkasaki | 7.5 ns | 12.9 ns | 15.7 ns | 19.1 ns | 50.2 ns |
| HashMapAdaptiveOld | 147.9 ns | 194.2 ns | 224.8 ns | 284.4 ns | 522.8 ns |
| FDA | 6.4 ns | 6.1 ns | 7.6 ns | 8.3 ns | 45.1 ns |
| Hamt | **4.8 ns** | **5.6 ns** | **5.7 ns** | **5.5 ns** | 32.1 ns |
| ImTools | 17.4 ns | 12.4 ns | 13.9 ns | 15.4 ns | 24.6 ns |
| FSharpMap | 11.2 ns | 10.5 ns | 11.8 ns | 13.1 ns | 98.9 ns |
| FSharpX | 61.6 ns | 55.3 ns | 76.1 ns | 164.1 ns | 227.7 ns |
| ImmutableDictionary | 18.2 ns | 21.6 ns | 13.2 ns | 13.1 ns | **21.5 ns** |
| HashCollections | 22.4 ns | 23.5 ns | 28.4 ns | 34.7 ns | 56.3 ns |
| LanguageExt | 10.8 ns | 10.2 ns | 11.9 ns | 19.6 ns | 32.9 ns |

**.NET 8.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 | N = 100000 |
|---|---:|---:|---:|---:|---:|
| HashMapOkasaki | 8.1 ns | 13.3 ns | 16.0 ns | 18.7 ns | 52.6 ns |
| HashMapAdaptiveOld | 182.8 ns | 213.8 ns | 254.4 ns | 309.8 ns | 567.0 ns |
| FDA | 7.4 ns | 7.3 ns | 8.1 ns | 9.4 ns | 49.0 ns |
| Hamt | **6.6 ns** | **6.2 ns** | **6.4 ns** | **6.9 ns** | 34.1 ns |
| ImTools | 22.5 ns | 16.6 ns | 16.2 ns | 18.3 ns | 47.0 ns |
| FSharpMap | 11.7 ns | 11.8 ns | 12.6 ns | 14.7 ns | 100.2 ns |
| FSharpX | 73.9 ns | 71.0 ns | 91.7 ns | 183.1 ns | 243.8 ns |
| ImmutableDictionary | 14.9 ns | 10.8 ns | 11.7 ns | 13.0 ns | **27.3 ns** |
| HashCollections | 22.6 ns | 25.2 ns | 27.7 ns | 38.1 ns | 64.0 ns |
| LanguageExt | 11.4 ns | 11.8 ns | 13.7 ns | 21.4 ns | 44.7 ns |

**.NET 10.0, allocated**

| | N = 10 | N = 100 | N = 1000 | N = 10000 | N = 100000 |
|---|---:|---:|---:|---:|---:|
| HashMapOkasaki | 37 B | 32 B | 32 B | 32 B | 32 B |
| HashMapAdaptiveOld | 664 B | 780 B | 899 B | 1004 B | 1.1 KB |
| FDA | 34 B | 32 B | 32 B | 32 B | 32 B |
| Hamt | 34 B | 32 B | 32 B | 32 B | 32 B |
| ImTools | 68 B | 33 B | 25 B | 34 B | 29 B |
| FSharpMap | 63 B | 64 B | 64 B | 64 B | 64 B |
| FSharpX | 175 B | 151 B | 193 B | 203 B | 148 B |
| ImmutableDictionary | **10 B** | **8 B** | **8 B** | **8 B** | **8 B** |
| HashCollections | 129 B | 122 B | 115 B | 100 B | 118 B |
| LanguageExt | 62 B | 51 B | 46 B | 49 B | 50 B |

## update

**.NET 10.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 | N = 100000 |
|---|---:|---:|---:|---:|---:|
| HashMapOkasaki | 28.2 ns | 55.4 ns | 86.7 ns | 202.5 ns | 609.3 ns |
| HashMapAdaptiveOld | 58.9 ns | 98.3 ns | 155.1 ns | 259.1 ns | 737.7 ns |
| FDA | 43.7 ns | 78.0 ns | 120.5 ns | 244.1 ns | 674.1 ns |
| Hamt | **14.5 ns** | **39.3 ns** | **59.7 ns** | **99.0 ns** | **322.5 ns** |
| ImTools | 21.1 ns | 47.4 ns | 87.7 ns | 215.1 ns | 533.3 ns |
| FSharpMap | 24.7 ns | 54.1 ns | 84.6 ns | 181.0 ns | 451.2 ns |
| FSharpX | 142.0 ns | 177.1 ns | 252.5 ns | 371.0 ns | 820.6 ns |
| ImmutableDictionary | 46.8 ns | 86.5 ns | 143.6 ns | 298.5 ns | 622.3 ns |
| HashCollections | 20.0 ns | 51.6 ns | 92.2 ns | 184.7 ns | 561.2 ns |
| LanguageExt | 26.9 ns | 45.0 ns | 73.2 ns | 115.5 ns | 327.6 ns |

**.NET 8.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 | N = 100000 |
|---|---:|---:|---:|---:|---:|
| HashMapOkasaki | 33.2 ns | 60.0 ns | 95.3 ns | 223.4 ns | 619.9 ns |
| HashMapAdaptiveOld | 75.8 ns | 121.9 ns | 187.6 ns | 314.2 ns | 804.0 ns |
| FDA | 51.7 ns | 93.8 ns | 155.4 ns | 266.3 ns | 684.0 ns |
| Hamt | **18.9 ns** | **48.6 ns** | **65.3 ns** | **107.3 ns** | 332.4 ns |
| ImTools | 22.9 ns | 54.1 ns | 99.2 ns | 243.7 ns | 550.0 ns |
| FSharpMap | 30.1 ns | 57.2 ns | 97.8 ns | 195.9 ns | 471.5 ns |
| FSharpX | 150.7 ns | 185.0 ns | 250.2 ns | 396.2 ns | 830.0 ns |
| ImmutableDictionary | 53.7 ns | 106.8 ns | 175.0 ns | 320.4 ns | 649.2 ns |
| HashCollections | 25.3 ns | 59.1 ns | 101.9 ns | 213.8 ns | 599.9 ns |
| LanguageExt | 39.0 ns | 60.0 ns | 92.5 ns | 129.3 ns | **331.9 ns** |

**.NET 10.0, allocated**

| | N = 10 | N = 100 | N = 1000 | N = 10000 | N = 100000 |
|---|---:|---:|---:|---:|---:|
| HashMapOkasaki | 205 B | 364 B | 527 B | 686 B | 845 B |
| HashMapAdaptiveOld | 288 B | 421 B | 556 B | 689 B | 822 B |
| FDA | 213 B | 372 B | 535 B | 694 B | 853 B |
| Hamt | 125 B | 411 B | 539 B | 805 B | 1.0 KB |
| ImTools | **121 B** | **237 B** | **362 B** | **493 B** | **624 B** |
| FSharpMap | 177 B | 325 B | 483 B | 646 B | 813 B |
| FSharpX | 551 B | 684 B | 971 B | 1.2 KB | 1.4 KB |
| ImmutableDictionary | 203 B | 368 B | 557 B | 745 B | 932 B |
| HashCollections | 163 B | 822 B | 1.1 KB | 1.8 KB | 2.4 KB |
| LanguageExt | 167 B | 406 B | 554 B | 810 B | 1.0 KB |

