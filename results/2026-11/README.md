# Hash maps

Time and allocation per element (per call for computeDelta), `int` keys and values. Best value per column in bold.

## add

**.NET 10.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 | N = 100000 |
|---|---:|---:|---:|---:|---:|
| HashMapOkasaki | 30.8 ns | 56.1 ns | **88.1 ns** | 216.8 ns | 649.6 ns |
| HashMapAdaptiveOld | 59.0 ns | 97.5 ns | 155.6 ns | 268.6 ns | 791.0 ns |
| FDA | 47.2 ns | 83.4 ns | 124.6 ns | 257.3 ns | 741.3 ns |
| ImTools | **20.2 ns** | 53.4 ns | 115.1 ns | 248.8 ns | 645.9 ns |
| FSharpMap | 36.8 ns | 73.3 ns | 107.9 ns | 215.9 ns | 589.0 ns |
| FSharpX | 101.5 ns | 143.1 ns | 199.1 ns | 361.7 ns | 768.3 ns |
| ImmutableDictionary | 81.6 ns | 124.6 ns | 191.0 ns | 381.9 ns | 842.1 ns |
| HashCollections | 34.5 ns | 65.1 ns | 122.2 ns | 251.9 ns | 569.9 ns |
| LanguageExt | 49.9 ns | **51.2 ns** | 114.3 ns | **158.8 ns** | **373.7 ns** |

**.NET 8.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 | N = 100000 |
|---|---:|---:|---:|---:|---:|
| HashMapOkasaki | 34.8 ns | 63.1 ns | **94.9 ns** | 240.5 ns | 668.0 ns |
| HashMapAdaptiveOld | 72.9 ns | 115.4 ns | 169.9 ns | 329.8 ns | 853.1 ns |
| FDA | 53.1 ns | 107.0 ns | 158.7 ns | 285.3 ns | 748.6 ns |
| ImTools | **23.2 ns** | **57.0 ns** | 122.9 ns | 267.8 ns | 648.3 ns |
| FSharpMap | 43.5 ns | 81.4 ns | 121.0 ns | 240.2 ns | 597.6 ns |
| FSharpX | 125.2 ns | 146.6 ns | 213.2 ns | 379.4 ns | 771.9 ns |
| ImmutableDictionary | 94.5 ns | 137.8 ns | 212.8 ns | 415.9 ns | 861.9 ns |
| HashCollections | 35.1 ns | 74.8 ns | 138.5 ns | 300.7 ns | 614.6 ns |
| LanguageExt | 60.2 ns | 65.6 ns | 132.5 ns | **179.4 ns** | **383.6 ns** |

**.NET 10.0, allocated**

| | N = 10 | N = 100 | N = 1000 | N = 10000 | N = 100000 |
|---|---:|---:|---:|---:|---:|
| HashMapOkasaki | 244 B | 395 B | 554 B | 712 B | 872 B |
| HashMapAdaptiveOld | 298 B | 428 B | 561 B | 694 B | 827 B |
| FDA | 251 B | 403 B | 562 B | 720 B | 880 B |
| ImTools | **118 B** | **233 B** | **332 B** | **433 B** | **537 B** |
| FSharpMap | 254 B | 430 B | 585 B | 750 B | 916 B |
| FSharpX | 496 B | 663 B | 963 B | 1.2 KB | 1.3 KB |
| ImmutableDictionary | 331 B | 510 B | 700 B | 889 B | 1.1 KB |
| HashCollections | 242 B | 948 B | 1.3 KB | 1.9 KB | 2.5 KB |
| LanguageExt | 342 B | 485 B | 798 B | 994 B | 1.1 KB |

## computeDelta (10 edits)

**.NET 10.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 | N = 100000 |
|---|---:|---:|---:|---:|---:|
| HashMapOkasaki | 375.7 ns | 1.40 us | 3.21 us | 3.82 us | 5.34 us |
| HashMapAdaptiveOld | 1.03 us | 8.17 us | 79.89 us | 885.66 us | 10.30 ms |
| FDA | **130.8 ns** | **267.6 ns** | **462.8 ns** | **545.3 ns** | **787.0 ns** |

**.NET 8.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 | N = 100000 |
|---|---:|---:|---:|---:|---:|
| HashMapOkasaki | 428.0 ns | 1.50 us | 3.35 us | 4.43 us | 6.21 us |
| HashMapAdaptiveOld | 1.30 us | 10.46 us | 101.76 us | 1.06 ms | 11.72 ms |
| FDA | **151.5 ns** | **290.9 ns** | **514.4 ns** | **609.2 ns** | **841.2 ns** |

**.NET 10.0, allocated**

| | N = 10 | N = 100 | N = 1000 | N = 10000 | N = 100000 |
|---|---:|---:|---:|---:|---:|
| HashMapOkasaki | 1.5 KB | 4.6 KB | 9.5 KB | 11.8 KB | 17.0 KB |
| HashMapAdaptiveOld | 3.5 KB | 18.1 KB | 158.9 KB | 1.5 MB | 15.3 MB |
| FDA | **568 B** | **744 B** | **832 B** | **832 B** | **832 B** |

## lookup (missing)

**.NET 10.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 | N = 100000 |
|---|---:|---:|---:|---:|---:|
| HashMapOkasaki | 4.0 ns | 5.5 ns | 9.7 ns | 54.2 ns | 113.8 ns |
| HashMapAdaptiveOld | 9.0 ns | 15.0 ns | 21.2 ns | 60.4 ns | 100.8 ns |
| FDA | 4.9 ns | 9.5 ns | 12.7 ns | 57.5 ns | 123.1 ns |
| ImTools | **1.7 ns** | 4.1 ns | 8.7 ns | 53.4 ns | 132.9 ns |
| FSharpMap | 3.1 ns | 5.8 ns | 11.8 ns | 48.9 ns | 94.3 ns |
| FSharpX | 18.1 ns | 21.5 ns | 28.0 ns | 40.9 ns | 46.7 ns |
| ImmutableDictionary | 2.1 ns | **3.2 ns** | 6.5 ns | 46.8 ns | 91.7 ns |
| HashCollections | 6.0 ns | 6.5 ns | 6.6 ns | **6.7 ns** | **11.6 ns** |
| LanguageExt | 3.0 ns | 5.0 ns | **6.4 ns** | 11.0 ns | 21.9 ns |

**.NET 8.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 | N = 100000 |
|---|---:|---:|---:|---:|---:|
| HashMapOkasaki | 3.8 ns | 7.9 ns | 9.9 ns | 54.0 ns | 112.3 ns |
| HashMapAdaptiveOld | 10.2 ns | 16.8 ns | 23.3 ns | 67.7 ns | 109.3 ns |
| FDA | 6.7 ns | 11.4 ns | 15.8 ns | 61.9 ns | 120.6 ns |
| ImTools | **1.7 ns** | 4.4 ns | 8.4 ns | 51.4 ns | 130.3 ns |
| FSharpMap | 3.1 ns | 5.9 ns | 9.3 ns | 49.6 ns | 92.0 ns |
| FSharpX | 20.4 ns | 27.1 ns | 33.4 ns | 44.1 ns | 52.1 ns |
| ImmutableDictionary | 2.1 ns | **4.1 ns** | 7.7 ns | 46.5 ns | 92.1 ns |
| HashCollections | 3.2 ns | 4.1 ns | **4.7 ns** | **6.1 ns** | **18.4 ns** |
| LanguageExt | 4.7 ns | 9.8 ns | 13.6 ns | 18.2 ns | 28.7 ns |

**.NET 10.0, allocated**

| | N = 10 | N = 100 | N = 1000 | N = 10000 | N = 100000 |
|---|---:|---:|---:|---:|---:|
| HashMapOkasaki | **0 B** | **0 B** | **0 B** | **0 B** | **0 B** |
| HashMapAdaptiveOld | **0 B** | **0 B** | **0 B** | **0 B** | **0 B** |
| FDA | **0 B** | **0 B** | **0 B** | **0 B** | **0 B** |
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
| HashMapOkasaki | 12.7 ns | **23.3 ns** | **33.6 ns** | **93.3 ns** | **162.6 ns** |
| HashMapAdaptiveOld | 38.4 ns | 76.5 ns | 117.8 ns | 212.5 ns | 551.9 ns |
| FDA | 18.0 ns | 30.2 ns | 40.8 ns | 98.4 ns | 170.4 ns |
| ImTools | **12.6 ns** | 37.5 ns | 87.6 ns | 197.5 ns | 442.0 ns |
| FSharpMap | 20.7 ns | 49.1 ns | 81.4 ns | 170.8 ns | 402.5 ns |
| FSharpX | 70.8 ns | 79.3 ns | 109.4 ns | 158.0 ns | 218.0 ns |
| ImmutableDictionary | 23.3 ns | 43.6 ns | 65.3 ns | 152.4 ns | 240.9 ns |
| HashCollections | 21.6 ns | 42.9 ns | 87.3 ns | 181.7 ns | 422.3 ns |
| LanguageExt | 29.4 ns | 63.1 ns | 97.0 ns | 121.0 ns | 272.0 ns |

**.NET 8.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 | N = 100000 |
|---|---:|---:|---:|---:|---:|
| HashMapOkasaki | **14.1 ns** | **25.9 ns** | **37.4 ns** | **94.9 ns** | **158.9 ns** |
| HashMapAdaptiveOld | 51.8 ns | 94.0 ns | 138.1 ns | 250.0 ns | 646.3 ns |
| FDA | 21.0 ns | 39.7 ns | 67.6 ns | 103.9 ns | 203.0 ns |
| ImTools | 14.6 ns | 41.0 ns | 91.8 ns | 211.1 ns | 438.5 ns |
| FSharpMap | 22.2 ns | 56.5 ns | 93.8 ns | 186.4 ns | 415.0 ns |
| FSharpX | 91.5 ns | 92.4 ns | 129.9 ns | 192.9 ns | 238.8 ns |
| ImmutableDictionary | 31.8 ns | 46.6 ns | 75.1 ns | 158.0 ns | 235.3 ns |
| HashCollections | 28.9 ns | 53.2 ns | 102.4 ns | 203.4 ns | 429.3 ns |
| LanguageExt | 34.6 ns | 71.3 ns | 110.9 ns | 135.4 ns | 308.3 ns |

**.NET 10.0, allocated**

| | N = 10 | N = 100 | N = 1000 | N = 10000 | N = 100000 |
|---|---:|---:|---:|---:|---:|
| HashMapOkasaki | 75 B | 80 B | 80 B | 80 B | 80 B |
| HashMapAdaptiveOld | 227 B | 348 B | 482 B | 614 B | 747 B |
| FDA | 83 B | 88 B | 88 B | 88 B | 88 B |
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
| HashMapOkasaki | 4.8 ns | 5.9 ns | 10.5 ns | 56.3 ns | 109.1 ns |
| HashMapAdaptiveOld | 20.2 ns | 25.4 ns | 32.0 ns | 73.0 ns | 112.4 ns |
| FDA | 7.3 ns | 10.5 ns | 16.3 ns | 61.5 ns | 123.0 ns |
| ImTools | **1.6 ns** | 3.6 ns | 8.3 ns | 62.2 ns | 132.1 ns |
| FSharpMap | 2.7 ns | 5.0 ns | 8.5 ns | 48.0 ns | 80.9 ns |
| FSharpX | 49.3 ns | 55.8 ns | 62.4 ns | 76.2 ns | 86.7 ns |
| ImmutableDictionary | 2.0 ns | **3.5 ns** | **6.8 ns** | 43.0 ns | 77.6 ns |
| HashCollections | 6.5 ns | 6.8 ns | 7.0 ns | **7.2 ns** | **12.8 ns** |
| LanguageExt | 8.7 ns | 6.8 ns | 8.6 ns | 11.1 ns | 21.0 ns |

**.NET 8.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 | N = 100000 |
|---|---:|---:|---:|---:|---:|
| HashMapOkasaki | 4.5 ns | 8.6 ns | 14.6 ns | 56.6 ns | 110.4 ns |
| HashMapAdaptiveOld | 21.8 ns | 27.9 ns | 36.6 ns | 80.7 ns | 121.5 ns |
| FDA | 8.5 ns | 11.4 ns | 16.2 ns | 63.2 ns | 123.4 ns |
| ImTools | **1.6 ns** | **3.7 ns** | 8.7 ns | 63.0 ns | 132.9 ns |
| FSharpMap | 2.7 ns | 5.6 ns | 9.2 ns | 45.7 ns | 80.5 ns |
| FSharpX | 53.0 ns | 57.7 ns | 68.3 ns | 83.2 ns | 93.9 ns |
| ImmutableDictionary | 2.2 ns | 4.1 ns | **8.5 ns** | 42.9 ns | 77.7 ns |
| HashCollections | 7.8 ns | 8.2 ns | 8.7 ns | **9.3 ns** | **20.4 ns** |
| LanguageExt | 14.3 ns | 18.2 ns | 22.6 ns | 27.1 ns | 39.2 ns |

**.NET 10.0, allocated**

| | N = 10 | N = 100 | N = 1000 | N = 10000 | N = 100000 |
|---|---:|---:|---:|---:|---:|
| HashMapOkasaki | **0 B** | **0 B** | **0 B** | **0 B** | **0 B** |
| HashMapAdaptiveOld | 48 B | 48 B | 48 B | 48 B | 48 B |
| FDA | **0 B** | **0 B** | **0 B** | **0 B** | **0 B** |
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
| HashMapOkasaki | 17.1 ns | 42.5 ns | **67.2 ns** | 161.6 ns | 354.2 ns |
| HashMapAdaptiveOld | 39.5 ns | 71.5 ns | 114.3 ns | 191.5 ns | 414.1 ns |
| FDA | 25.0 ns | 56.7 ns | 92.7 ns | 190.4 ns | 405.9 ns |
| ImTools | **12.8 ns** | **41.0 ns** | 82.6 ns | 210.8 ns | 366.1 ns |
| FSharpMap | 18.9 ns | 47.9 ns | 82.2 ns | 159.4 ns | 343.2 ns |
| FSharpX | 104.8 ns | 141.4 ns | 219.6 ns | 334.1 ns | 606.4 ns |
| ImmutableDictionary | 31.4 ns | 70.3 ns | 116.9 ns | 260.3 ns | 482.7 ns |
| HashCollections | 49.6 ns | 76.6 ns | 133.3 ns | 197.2 ns | 396.6 ns |
| LanguageExt | 27.5 ns | 41.6 ns | 75.5 ns | **114.3 ns** | **215.0 ns** |

**.NET 8.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 | N = 100000 |
|---|---:|---:|---:|---:|---:|
| HashMapOkasaki | 19.6 ns | **43.2 ns** | **81.2 ns** | 168.7 ns | 369.7 ns |
| HashMapAdaptiveOld | 46.2 ns | 83.2 ns | 129.1 ns | 217.2 ns | 440.9 ns |
| FDA | 33.7 ns | 73.3 ns | 130.1 ns | 205.7 ns | 444.4 ns |
| ImTools | **14.5 ns** | 47.8 ns | 94.7 ns | 224.2 ns | 399.2 ns |
| FSharpMap | 21.9 ns | 54.2 ns | 89.6 ns | 172.0 ns | 358.2 ns |
| FSharpX | 111.8 ns | 160.7 ns | 229.1 ns | 346.1 ns | 612.0 ns |
| ImmutableDictionary | 33.1 ns | 72.2 ns | 132.5 ns | 273.0 ns | 512.5 ns |
| HashCollections | 53.8 ns | 82.3 ns | 141.5 ns | 211.4 ns | 428.4 ns |
| LanguageExt | 35.5 ns | 55.1 ns | 88.9 ns | **127.8 ns** | **255.4 ns** |

**.NET 10.0, allocated**

| | N = 10 | N = 100 | N = 1000 | N = 10000 | N = 100000 |
|---|---:|---:|---:|---:|---:|
| HashMapOkasaki | 77 B | 216 B | 376 B | 537 B | 696 B |
| HashMapAdaptiveOld | 144 B | 260 B | 393 B | 527 B | 660 B |
| FDA | 77 B | 216 B | 376 B | 537 B | 696 B |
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
| HashMapOkasaki | 8.0 ns | 12.9 ns | 15.5 ns | 18.8 ns | 46.8 ns |
| HashMapAdaptiveOld | 150.5 ns | 179.3 ns | 215.2 ns | 273.2 ns | 504.6 ns |
| FDA | **6.0 ns** | **6.5 ns** | **7.1 ns** | **8.2 ns** | 42.8 ns |
| ImTools | 16.4 ns | 13.4 ns | 13.9 ns | 15.6 ns | 22.9 ns |
| FSharpMap | 10.4 ns | 10.4 ns | 12.0 ns | 12.8 ns | 106.3 ns |
| FSharpX | 59.4 ns | 53.6 ns | 73.7 ns | 159.8 ns | 218.0 ns |
| ImmutableDictionary | 18.1 ns | 13.0 ns | 13.3 ns | 12.7 ns | **18.3 ns** |
| HashCollections | 22.0 ns | 23.2 ns | 26.2 ns | 34.1 ns | 55.3 ns |
| LanguageExt | 10.3 ns | 10.3 ns | 11.6 ns | 19.4 ns | 31.9 ns |

**.NET 8.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 | N = 100000 |
|---|---:|---:|---:|---:|---:|
| HashMapOkasaki | 7.9 ns | 13.6 ns | 15.6 ns | 18.4 ns | 49.4 ns |
| HashMapAdaptiveOld | 186.0 ns | 215.1 ns | 250.3 ns | 304.7 ns | 548.6 ns |
| FDA | **7.5 ns** | **7.6 ns** | **7.5 ns** | **9.6 ns** | 44.7 ns |
| ImTools | 23.9 ns | 15.2 ns | 17.5 ns | 19.2 ns | 45.8 ns |
| FSharpMap | 12.1 ns | 12.3 ns | 12.8 ns | 14.5 ns | 108.4 ns |
| FSharpX | 78.2 ns | 67.8 ns | 92.2 ns | 188.9 ns | 232.3 ns |
| ImmutableDictionary | 14.1 ns | 10.7 ns | 11.6 ns | 12.3 ns | **26.1 ns** |
| HashCollections | 22.5 ns | 28.3 ns | 27.3 ns | 36.3 ns | 65.7 ns |
| LanguageExt | 11.1 ns | 12.0 ns | 13.7 ns | 21.2 ns | 44.3 ns |

**.NET 10.0, allocated**

| | N = 10 | N = 100 | N = 1000 | N = 10000 | N = 100000 |
|---|---:|---:|---:|---:|---:|
| HashMapOkasaki | 37 B | 32 B | 32 B | 32 B | 32 B |
| HashMapAdaptiveOld | 664 B | 780 B | 899 B | 1004 B | 1.1 KB |
| FDA | 34 B | 32 B | 32 B | 32 B | 32 B |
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
| HashMapOkasaki | 28.4 ns | 53.1 ns | 85.5 ns | 202.4 ns | 618.2 ns |
| HashMapAdaptiveOld | 59.7 ns | 94.0 ns | 153.5 ns | 265.5 ns | 710.7 ns |
| FDA | 43.4 ns | 80.2 ns | 119.0 ns | 242.6 ns | 680.6 ns |
| ImTools | **20.0 ns** | 47.5 ns | 89.6 ns | 218.8 ns | 518.0 ns |
| FSharpMap | 26.5 ns | 53.1 ns | 91.0 ns | 181.9 ns | 440.1 ns |
| FSharpX | 135.9 ns | 176.4 ns | 239.7 ns | 370.6 ns | 741.4 ns |
| ImmutableDictionary | 43.9 ns | 86.8 ns | 150.3 ns | 298.0 ns | 621.3 ns |
| HashCollections | 20.8 ns | 52.7 ns | 90.9 ns | 184.7 ns | 507.5 ns |
| LanguageExt | 27.7 ns | **45.6 ns** | **74.4 ns** | **112.6 ns** | **305.5 ns** |

**.NET 8.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 | N = 100000 |
|---|---:|---:|---:|---:|---:|
| HashMapOkasaki | 33.5 ns | 59.4 ns | 94.1 ns | 220.9 ns | 625.6 ns |
| HashMapAdaptiveOld | 74.7 ns | 119.2 ns | 170.6 ns | 304.9 ns | 815.4 ns |
| FDA | 53.7 ns | 101.0 ns | 159.4 ns | 266.6 ns | 708.1 ns |
| ImTools | **23.5 ns** | **54.9 ns** | 101.1 ns | 246.4 ns | 550.8 ns |
| FSharpMap | 30.5 ns | 61.7 ns | 97.7 ns | 193.7 ns | 457.4 ns |
| FSharpX | 146.4 ns | 182.7 ns | 248.1 ns | 391.4 ns | 754.2 ns |
| ImmutableDictionary | 54.1 ns | 98.6 ns | 169.8 ns | 322.0 ns | 633.9 ns |
| HashCollections | 25.1 ns | 59.8 ns | 100.2 ns | 212.0 ns | 542.2 ns |
| LanguageExt | 39.5 ns | 60.0 ns | **90.1 ns** | **130.3 ns** | **327.6 ns** |

**.NET 10.0, allocated**

| | N = 10 | N = 100 | N = 1000 | N = 10000 | N = 100000 |
|---|---:|---:|---:|---:|---:|
| HashMapOkasaki | 205 B | 364 B | 527 B | 686 B | 845 B |
| HashMapAdaptiveOld | 288 B | 421 B | 556 B | 689 B | 822 B |
| FDA | 213 B | 372 B | 535 B | 694 B | 853 B |
| ImTools | **121 B** | **237 B** | **362 B** | **493 B** | **624 B** |
| FSharpMap | 177 B | 325 B | 483 B | 646 B | 813 B |
| FSharpX | 551 B | 684 B | 971 B | 1.2 KB | 1.4 KB |
| ImmutableDictionary | 203 B | 368 B | 557 B | 745 B | 932 B |
| HashCollections | 163 B | 822 B | 1.1 KB | 1.8 KB | 2.4 KB |
| LanguageExt | 167 B | 406 B | 554 B | 810 B | 1.0 KB |

# Ordered maps

Time per benchmark call, `int` keys and values; F# `Map` is FSharp.Core's. Best value per column in bold.

## applyDelta

**.NET 10.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 |
|---|---:|---:|---:|---:|
| Yam | **285.6 ns** | **3.66 us** | **35.74 us** | **613.90 us** |

**.NET 8.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 |
|---|---:|---:|---:|---:|
| Yam | **355.2 ns** | **3.67 us** | **42.84 us** | **700.73 us** |

**.NET 10.0, allocated**

| | N = 10 | N = 100 | N = 1000 | N = 10000 |
|---|---:|---:|---:|---:|
| Yam | **1.5 KB** | **15.3 KB** | **165.8 KB** | **1.6 MB** |

## applyDeltaAndGetEffective

**.NET 10.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 |
|---|---:|---:|---:|---:|
| Yam | **394.9 ns** | **4.57 us** | **51.76 us** | **926.64 us** |

**.NET 8.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 |
|---|---:|---:|---:|---:|
| Yam | **474.6 ns** | **5.42 us** | **62.83 us** | **1.01 ms** |

**.NET 10.0, allocated**

| | N = 10 | N = 100 | N = 1000 | N = 10000 |
|---|---:|---:|---:|---:|
| Yam | **2.2 KB** | **23.2 KB** | **241.6 KB** | **2.4 MB** |

## unionWith

**.NET 10.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 |
|---|---:|---:|---:|---:|
| Yam | **214.6 ns** | **2.38 us** | **30.14 us** | **544.94 us** |

**.NET 8.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 |
|---|---:|---:|---:|---:|
| Yam | **256.3 ns** | **2.75 us** | **33.97 us** | **615.54 us** |

**.NET 10.0, allocated**

| | N = 10 | N = 100 | N = 1000 | N = 10000 |
|---|---:|---:|---:|---:|
| Yam | **1.3 KB** | **13.1 KB** | **146.5 KB** | **1.4 MB** |

## union

**.NET 10.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 |
|---|---:|---:|---:|---:|
| Yam | **215.3 ns** | **2.48 us** | **30.33 us** | **542.03 us** |

**.NET 8.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 |
|---|---:|---:|---:|---:|
| Yam | **251.8 ns** | **2.72 us** | **33.36 us** | **612.07 us** |

**.NET 10.0, allocated**

| | N = 10 | N = 100 | N = 1000 | N = 10000 |
|---|---:|---:|---:|---:|
| Yam | **1.3 KB** | **12.9 KB** | **143.0 KB** | **1.4 MB** |

## add

**.NET 10.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 |
|---|---:|---:|---:|---:|
| Yam | 366.1 ns | 7.41 us | 111.08 us | 2.36 ms |
| Map | **343.1 ns** | **6.60 us** | **103.25 us** | **1.82 ms** |

**.NET 8.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 |
|---|---:|---:|---:|---:|
| Yam | 424.0 ns | 8.01 us | 128.87 us | 2.82 ms |
| Map | **404.2 ns** | **7.27 us** | **111.79 us** | **1.94 ms** |

**.NET 10.0, allocated**

| | N = 10 | N = 100 | N = 1000 | N = 10000 |
|---|---:|---:|---:|---:|
| Yam | 2.7 KB | 43.8 KB | 628.1 KB | 7.9 MB |
| Map | **2.2 KB** | **36.6 KB** | **531.6 KB** | **6.7 MB** |

## applyDeltaNaive

**.NET 10.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 |
|---|---:|---:|---:|---:|
| Yam | **547.0 ns** | **10.10 us** | **139.31 us** | **2.49 ms** |

**.NET 8.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 |
|---|---:|---:|---:|---:|
| Yam | **587.9 ns** | **11.28 us** | **157.28 us** | **2.73 ms** |

**.NET 10.0, allocated**

| | N = 10 | N = 100 | N = 1000 | N = 10000 |
|---|---:|---:|---:|---:|
| Yam | **3.2 KB** | **51.7 KB** | **699.1 KB** | **8.6 MB** |

## computeDelta

**.NET 10.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 |
|---|---:|---:|---:|---:|
| Yam | **285.1 ns** | **3.01 us** | **35.45 us** | **622.54 us** |

**.NET 8.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 |
|---|---:|---:|---:|---:|
| Yam | **279.7 ns** | **3.28 us** | **38.49 us** | **670.47 us** |

**.NET 10.0, allocated**

| | N = 10 | N = 100 | N = 1000 | N = 10000 |
|---|---:|---:|---:|---:|
| Yam | **1.5 KB** | **15.3 KB** | **167.0 KB** | **1.6 MB** |

## computeDeltaNaive

**.NET 10.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 |
|---|---:|---:|---:|---:|
| Yam | **907.1 ns** | **18.51 us** | **284.32 us** | **4.84 ms** |

**.NET 8.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 |
|---|---:|---:|---:|---:|
| Yam | **1.00 us** | **20.09 us** | **313.35 us** | **5.61 ms** |

**.NET 10.0, allocated**

| | N = 10 | N = 100 | N = 1000 | N = 10000 |
|---|---:|---:|---:|---:|
| Yam | **5.1 KB** | **94.0 KB** | **1.3 MB** | **17.3 MB** |

## containsKey_all

**.NET 10.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 |
|---|---:|---:|---:|---:|
| Yam | 27.8 ns | 539.5 ns | 9.12 us | 529.15 us |
| Map | **25.0 ns** | **490.3 ns** | **8.96 us** | **480.75 us** |

**.NET 8.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 |
|---|---:|---:|---:|---:|
| Yam | 27.3 ns | 572.7 ns | 9.25 us | 524.86 us |
| Map | **26.4 ns** | **473.5 ns** | **8.15 us** | **483.08 us** |

## containsKey_nonexisting

**.NET 10.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 |
|---|---:|---:|---:|---:|
| Yam | 4.7 ns | 7.5 ns | 9.4 ns | 13.3 ns |
| Map | **4.0 ns** | **6.5 ns** | **7.8 ns** | **11.0 ns** |

**.NET 8.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 |
|---|---:|---:|---:|---:|
| Yam | **4.2 ns** | **7.2 ns** | 8.6 ns | 12.5 ns |
| Map | 4.3 ns | 7.3 ns | **8.4 ns** | **11.7 ns** |

## enumerate

**.NET 10.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 |
|---|---:|---:|---:|---:|
| Map | 146.8 ns | 1.33 us | 13.24 us | 172.79 us |
| MapNew | **97.3 ns** | **1.00 us** | **9.96 us** | **95.89 us** |

**.NET 8.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 |
|---|---:|---:|---:|---:|
| Map | 164.6 ns | 1.59 us | 15.41 us | 175.49 us |
| MapNew | **102.7 ns** | **970.0 ns** | **10.13 us** | **112.80 us** |

**.NET 10.0, allocated**

| | N = 10 | N = 100 | N = 1000 | N = 10000 |
|---|---:|---:|---:|---:|
| Map | 808 B | 7.4 KB | 72.9 KB | 735.3 KB |
| MapNew | **400 B** | **3.9 KB** | **39.1 KB** | **390.6 KB** |

## exists

**.NET 10.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 |
|---|---:|---:|---:|---:|
| Yam | 14.0 ns | **126.9 ns** | **1.54 us** | **17.22 us** |
| Map | **13.1 ns** | 144.8 ns | 1.70 us | 17.64 us |

**.NET 8.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 |
|---|---:|---:|---:|---:|
| Yam | 16.4 ns | 162.7 ns | 1.85 us | 20.33 us |
| Map | **15.6 ns** | **161.6 ns** | **1.75 us** | **19.19 us** |

## fold

**.NET 10.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 |
|---|---:|---:|---:|---:|
| Map | **14.4 ns** | **139.6 ns** | 1.60 us | 17.07 us |
| MapNew | 16.8 ns | 152.5 ns | **1.37 us** | **15.23 us** |

**.NET 8.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 |
|---|---:|---:|---:|---:|
| Map | **16.8 ns** | **143.5 ns** | 1.78 us | **17.40 us** |
| MapNew | 19.7 ns | 169.3 ns | **1.62 us** | 17.46 us |

## foldBack

**.NET 10.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 |
|---|---:|---:|---:|---:|
| Map | **14.9 ns** | **139.1 ns** | 1.60 us | 17.08 us |
| MapNew | 16.8 ns | 154.0 ns | **1.39 us** | **15.45 us** |

**.NET 8.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 |
|---|---:|---:|---:|---:|
| Map | **16.6 ns** | **145.0 ns** | 1.79 us | **17.54 us** |
| MapNew | 19.6 ns | 169.8 ns | **1.60 us** | 17.54 us |

## ofArray

**.NET 10.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 |
|---|---:|---:|---:|---:|
| Yam | **126.2 ns** | **3.18 us** | **49.15 us** | **1.16 ms** |
| Map | 196.8 ns | 5.32 us | 90.31 us | 1.83 ms |

**.NET 8.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 |
|---|---:|---:|---:|---:|
| Yam | **139.3 ns** | **3.35 us** | **53.92 us** | **1.35 ms** |
| Map | 219.3 ns | 5.40 us | 96.85 us | 2.04 ms |

**.NET 10.0, allocated**

| | N = 10 | N = 100 | N = 1000 | N = 10000 |
|---|---:|---:|---:|---:|
| Yam | **496 B** | **5.0 KB** | **48.6 KB** | **486.4 KB** |
| Map | 1.3 KB | 28.2 KB | 441.5 KB | 5.8 MB |

## remove

**.NET 10.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 |
|---|---:|---:|---:|---:|
| Yam | 272.5 ns | 6.61 us | 110.10 us | 2.10 ms |
| Map | **264.8 ns** | **6.23 us** | **97.47 us** | **1.80 ms** |

**.NET 8.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 |
|---|---:|---:|---:|---:|
| Yam | **315.5 ns** | 7.08 us | 124.27 us | 2.30 ms |
| Map | 329.9 ns | **6.86 us** | **109.74 us** | **1.88 ms** |

**.NET 10.0, allocated**

| | N = 10 | N = 100 | N = 1000 | N = 10000 |
|---|---:|---:|---:|---:|
| Yam | 1.6 KB | 36.1 KB | 545.9 KB | 7.1 MB |
| Map | **1.6 KB** | **34.1 KB** | **500.8 KB** | **6.4 MB** |

## remove_all

**.NET 10.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 |
|---|---:|---:|---:|---:|
| Map | **190.4 ns** | 4.93 us | **81.27 us** | 1.78 ms |
| MapNew | 202.8 ns | **4.90 us** | 83.89 us | **1.64 ms** |

**.NET 8.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 |
|---|---:|---:|---:|---:|
| Map | **219.1 ns** | **5.21 us** | 89.84 us | 1.80 ms |
| MapNew | 225.1 ns | 5.39 us | **87.62 us** | **1.77 ms** |

**.NET 10.0, allocated**

| | N = 10 | N = 100 | N = 1000 | N = 10000 |
|---|---:|---:|---:|---:|
| Map | 1.2 KB | 26.9 KB | 435.0 KB | 5.8 MB |
| MapNew | **1.0 KB** | **23.7 KB** | **391.8 KB** | **5.3 MB** |

## toArray

**.NET 10.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 |
|---|---:|---:|---:|---:|
| Yam | **56.2 ns** | **518.2 ns** | **6.03 us** | **68.89 us** |
| Map | 102.5 ns | 1.06 us | 11.37 us | 124.59 us |

**.NET 8.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 |
|---|---:|---:|---:|---:|
| Yam | **69.6 ns** | **647.4 ns** | **6.53 us** | **76.52 us** |
| Map | 120.2 ns | 1.23 us | 12.52 us | 147.27 us |

**.NET 10.0, allocated**

| | N = 10 | N = 100 | N = 1000 | N = 10000 |
|---|---:|---:|---:|---:|
| Yam | **344 B** | **3.1 KB** | **31.3 KB** | **312.5 KB** |
| Map | 664 B | 6.3 KB | 62.5 KB | 625.0 KB |

## toSeq_enum

**.NET 10.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 |
|---|---:|---:|---:|---:|
| Map | 224.9 ns | 1.92 us | 19.58 us | 227.93 us |
| MapNew | **204.3 ns** | **1.80 us** | **18.24 us** | **187.78 us** |

**.NET 8.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 |
|---|---:|---:|---:|---:|
| Map | 279.3 ns | 2.28 us | 22.51 us | 262.55 us |
| MapNew | **234.1 ns** | **1.99 us** | **19.97 us** | **190.13 us** |

**.NET 10.0, allocated**

| | N = 10 | N = 100 | N = 1000 | N = 10000 |
|---|---:|---:|---:|---:|
| Map | 1.2 KB | 9.9 KB | 96.5 KB | 969.9 KB |
| MapNew | **816 B** | **6.4 KB** | **62.7 KB** | **625.2 KB** |

## tryFind

**.NET 10.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 |
|---|---:|---:|---:|---:|
| Map | 6.0 ns | 9.3 ns | **10.0 ns** | 13.9 ns |
| MapNew | **5.7 ns** | **8.8 ns** | 11.3 ns | **12.3 ns** |

**.NET 8.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 |
|---|---:|---:|---:|---:|
| Map | **6.3 ns** | 9.7 ns | **10.4 ns** | 15.0 ns |
| MapNew | 6.9 ns | **9.5 ns** | 12.2 ns | **13.7 ns** |

**.NET 10.0, allocated**

| | N = 10 | N = 100 | N = 1000 | N = 10000 |
|---|---:|---:|---:|---:|
| Map | **24 B** | **24 B** | **24 B** | **24 B** |
| MapNew | **24 B** | **24 B** | **24 B** | **24 B** |

## tryFind_nonexisting

**.NET 10.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 |
|---|---:|---:|---:|---:|
| Map | 4.4 ns | 6.8 ns | 8.5 ns | 12.0 ns |
| MapNew | **3.0 ns** | **5.6 ns** | **8.2 ns** | **11.2 ns** |

**.NET 8.0, time**

| | N = 10 | N = 100 | N = 1000 | N = 10000 |
|---|---:|---:|---:|---:|
| Map | 3.8 ns | 6.8 ns | **8.1 ns** | **12.0 ns** |
| MapNew | **3.4 ns** | **6.6 ns** | 9.8 ns | 13.0 ns |

