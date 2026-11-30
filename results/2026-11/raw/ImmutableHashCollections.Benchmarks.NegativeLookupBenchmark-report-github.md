```

BenchmarkDotNet v0.15.8, Linux Manjaro Linux
AMD Ryzen 7 7700X 2.99GHz, 1 CPU, 16 logical and 8 physical cores
.NET SDK 10.0.112
  [Host]    : .NET 10.0.12 (10.0.12, 42.42.42.42424), X64 RyuJIT x86-64-v4 DEBUG
  .NET 10.0 : .NET 10.0.12 (10.0.12, 42.42.42.42424), X64 RyuJIT x86-64-v4
  .NET 8.0  : .NET 8.0.31 (8.0.31, 8.0.3126.42015), X64 RyuJIT x86-64-v4

IterationTime=250ms  MaxIterationCount=15  MaxWarmupIterationCount=8  
MinIterationCount=10  

```
| Method                          | Job       | Runtime   | N      | Mean             | Error          | StdDev        | Median           | Ratio | RatioSD | Gen0     | Allocated | Alloc Ratio |
|-------------------------------- |---------- |---------- |------- |-----------------:|---------------:|--------------:|-----------------:|------:|--------:|---------:|----------:|------------:|
| **HashMapOkasaki_containsKey**      | **.NET 10.0** | **.NET 10.0** | **10**     |         **39.72 ns** |       **0.038 ns** |      **0.025 ns** |         **39.71 ns** |  **0.59** |    **0.01** |        **-** |         **-** |          **NA** |
| HashMapAdaptiveOld_containsKey  | .NET 10.0 | .NET 10.0 | 10     |         89.89 ns |       1.457 ns |      0.964 ns |         89.98 ns |  1.34 |    0.02 |        - |         - |          NA |
| FDA_containsKey                 | .NET 10.0 | .NET 10.0 | 10     |         48.94 ns |       0.509 ns |      0.337 ns |         48.79 ns |  0.73 |    0.01 |        - |         - |          NA |
| ImTools_containsKey             | .NET 10.0 | .NET 10.0 | 10     |         16.70 ns |       0.156 ns |      0.103 ns |         16.72 ns |  0.25 |    0.00 |        - |         - |          NA |
| FSharpMap_containsKey           | .NET 10.0 | .NET 10.0 | 10     |         30.94 ns |       0.082 ns |      0.054 ns |         30.95 ns |  0.46 |    0.01 |        - |         - |          NA |
| FSharpX_containsKey             | .NET 10.0 | .NET 10.0 | 10     |        180.96 ns |       7.958 ns |      7.444 ns |        185.57 ns |  2.70 |    0.12 |   0.0138 |     240 B |          NA |
| ImmutableDictionary_containsKey | .NET 10.0 | .NET 10.0 | 10     |         21.10 ns |       0.090 ns |      0.060 ns |         21.10 ns |  0.31 |    0.00 |        - |         - |          NA |
| HashCollections_containsKey     | .NET 10.0 | .NET 10.0 | 10     |         60.49 ns |       0.071 ns |      0.047 ns |         60.49 ns |  0.90 |    0.01 |        - |         - |          NA |
| LanguageExt_containsKey         | .NET 10.0 | .NET 10.0 | 10     |         29.60 ns |       0.963 ns |      0.854 ns |         29.62 ns |  0.44 |    0.01 |   0.0028 |      48 B |          NA |
| HashMapOkasaki_containsKey      | .NET 8.0  | .NET 8.0  | 10     |         38.24 ns |       0.036 ns |      0.024 ns |         38.23 ns |  0.57 |    0.01 |        - |         - |          NA |
| HashMapAdaptiveOld_containsKey  | .NET 8.0  | .NET 8.0  | 10     |        102.14 ns |       0.920 ns |      0.609 ns |        102.29 ns |  1.52 |    0.03 |        - |         - |          NA |
| FDA_containsKey                 | .NET 8.0  | .NET 8.0  | 10     |         67.11 ns |       1.297 ns |      1.083 ns |         66.30 ns |  1.00 |    0.02 |        - |         - |          NA |
| ImTools_containsKey             | .NET 8.0  | .NET 8.0  | 10     |         17.00 ns |       0.113 ns |      0.074 ns |         16.98 ns |  0.25 |    0.00 |        - |         - |          NA |
| FSharpMap_containsKey           | .NET 8.0  | .NET 8.0  | 10     |         30.94 ns |       0.477 ns |      0.316 ns |         30.91 ns |  0.46 |    0.01 |        - |         - |          NA |
| FSharpX_containsKey             | .NET 8.0  | .NET 8.0  | 10     |        204.09 ns |       0.725 ns |      0.432 ns |        204.02 ns |  3.04 |    0.05 |   0.0140 |     240 B |          NA |
| ImmutableDictionary_containsKey | .NET 8.0  | .NET 8.0  | 10     |         21.30 ns |       0.565 ns |      0.528 ns |         21.20 ns |  0.32 |    0.01 |        - |         - |          NA |
| HashCollections_containsKey     | .NET 8.0  | .NET 8.0  | 10     |         32.06 ns |       0.042 ns |      0.025 ns |         32.07 ns |  0.48 |    0.01 |        - |         - |          NA |
| LanguageExt_containsKey         | .NET 8.0  | .NET 8.0  | 10     |         47.17 ns |       1.717 ns |      1.606 ns |         46.86 ns |  0.70 |    0.03 |   0.0029 |      48 B |          NA |
|                                 |           |           |        |                  |                |               |                  |       |         |          |           |             |
| **HashMapOkasaki_containsKey**      | **.NET 10.0** | **.NET 10.0** | **100**    |        **545.18 ns** |       **8.383 ns** |      **4.989 ns** |        **544.77 ns** |  **0.48** |    **0.00** |        **-** |         **-** |          **NA** |
| HashMapAdaptiveOld_containsKey  | .NET 10.0 | .NET 10.0 | 100    |      1,499.30 ns |       5.755 ns |      3.807 ns |      1,499.73 ns |  1.31 |    0.01 |        - |         - |          NA |
| FDA_containsKey                 | .NET 10.0 | .NET 10.0 | 100    |        945.57 ns |      10.819 ns |      6.438 ns |        945.98 ns |  0.83 |    0.01 |        - |         - |          NA |
| ImTools_containsKey             | .NET 10.0 | .NET 10.0 | 100    |        409.19 ns |       0.674 ns |      0.446 ns |        409.11 ns |  0.36 |    0.00 |        - |         - |          NA |
| FSharpMap_containsKey           | .NET 10.0 | .NET 10.0 | 100    |        575.78 ns |       8.178 ns |      5.409 ns |        573.47 ns |  0.50 |    0.01 |        - |         - |          NA |
| FSharpX_containsKey             | .NET 10.0 | .NET 10.0 | 100    |      2,146.97 ns |      37.676 ns |     31.461 ns |      2,134.72 ns |  1.88 |    0.03 |   0.1362 |    2400 B |          NA |
| ImmutableDictionary_containsKey | .NET 10.0 | .NET 10.0 | 100    |        324.25 ns |       2.057 ns |      1.360 ns |        323.66 ns |  0.28 |    0.00 |        - |         - |          NA |
| HashCollections_containsKey     | .NET 10.0 | .NET 10.0 | 100    |        652.83 ns |       1.005 ns |      0.665 ns |        652.50 ns |  0.57 |    0.00 |        - |         - |          NA |
| LanguageExt_containsKey         | .NET 10.0 | .NET 10.0 | 100    |        503.99 ns |      23.702 ns |     22.170 ns |        502.41 ns |  0.44 |    0.02 |   0.0285 |     480 B |          NA |
| HashMapOkasaki_containsKey      | .NET 8.0  | .NET 8.0  | 100    |        785.57 ns |      21.831 ns |     20.421 ns |        792.32 ns |  0.69 |    0.02 |        - |         - |          NA |
| HashMapAdaptiveOld_containsKey  | .NET 8.0  | .NET 8.0  | 100    |      1,680.13 ns |      14.336 ns |      9.482 ns |      1,685.22 ns |  1.47 |    0.01 |        - |         - |          NA |
| FDA_containsKey                 | .NET 8.0  | .NET 8.0  | 100    |      1,143.10 ns |       9.959 ns |      6.587 ns |      1,140.09 ns |  1.00 |    0.01 |        - |         - |          NA |
| ImTools_containsKey             | .NET 8.0  | .NET 8.0  | 100    |        442.13 ns |       1.665 ns |      1.102 ns |        442.62 ns |  0.39 |    0.00 |        - |         - |          NA |
| FSharpMap_containsKey           | .NET 8.0  | .NET 8.0  | 100    |        590.64 ns |       6.918 ns |      4.576 ns |        589.42 ns |  0.52 |    0.00 |        - |         - |          NA |
| FSharpX_containsKey             | .NET 8.0  | .NET 8.0  | 100    |      2,706.61 ns |       9.519 ns |      5.664 ns |      2,707.48 ns |  2.37 |    0.01 |   0.1412 |    2400 B |          NA |
| ImmutableDictionary_containsKey | .NET 8.0  | .NET 8.0  | 100    |        407.29 ns |       2.613 ns |      1.729 ns |        406.95 ns |  0.36 |    0.00 |        - |         - |          NA |
| HashCollections_containsKey     | .NET 8.0  | .NET 8.0  | 100    |        410.09 ns |       0.549 ns |      0.363 ns |        410.11 ns |  0.36 |    0.00 |        - |         - |          NA |
| LanguageExt_containsKey         | .NET 8.0  | .NET 8.0  | 100    |        984.18 ns |       2.968 ns |      1.963 ns |        983.61 ns |  0.86 |    0.00 |   0.0356 |     624 B |          NA |
|                                 |           |           |        |                  |                |               |                  |       |         |          |           |             |
| **HashMapOkasaki_containsKey**      | **.NET 10.0** | **.NET 10.0** | **1000**   |      **9,698.12 ns** |      **15.174 ns** |      **7.936 ns** |      **9,696.69 ns** |  **0.62** |    **0.02** |        **-** |         **-** |          **NA** |
| HashMapAdaptiveOld_containsKey  | .NET 10.0 | .NET 10.0 | 1000   |     21,164.61 ns |     927.487 ns |    867.571 ns |     21,901.29 ns |  1.34 |    0.07 |        - |         - |          NA |
| FDA_containsKey                 | .NET 10.0 | .NET 10.0 | 1000   |     12,650.02 ns |     125.424 ns |     74.638 ns |     12,669.37 ns |  0.80 |    0.03 |        - |         - |          NA |
| ImTools_containsKey             | .NET 10.0 | .NET 10.0 | 1000   |      8,652.90 ns |      20.944 ns |     13.853 ns |      8,654.84 ns |  0.55 |    0.02 |        - |         - |          NA |
| FSharpMap_containsKey           | .NET 10.0 | .NET 10.0 | 1000   |     11,817.83 ns |      54.821 ns |     28.672 ns |     11,825.48 ns |  0.75 |    0.02 |        - |         - |          NA |
| FSharpX_containsKey             | .NET 10.0 | .NET 10.0 | 1000   |     27,962.49 ns |     250.799 ns |    149.247 ns |     27,960.26 ns |  1.78 |    0.06 |   1.3428 |   24000 B |          NA |
| ImmutableDictionary_containsKey | .NET 10.0 | .NET 10.0 | 1000   |      6,524.48 ns |       6.828 ns |      4.516 ns |      6,523.44 ns |  0.41 |    0.01 |        - |         - |          NA |
| HashCollections_containsKey     | .NET 10.0 | .NET 10.0 | 1000   |      6,619.77 ns |      10.460 ns |      6.919 ns |      6,620.55 ns |  0.42 |    0.01 |        - |         - |          NA |
| LanguageExt_containsKey         | .NET 10.0 | .NET 10.0 | 1000   |      6,417.89 ns |      11.800 ns |      7.805 ns |      6,415.00 ns |  0.41 |    0.01 |        - |         - |          NA |
| HashMapOkasaki_containsKey      | .NET 8.0  | .NET 8.0  | 1000   |      9,856.32 ns |     191.033 ns |    113.681 ns |      9,794.19 ns |  0.63 |    0.02 |        - |         - |          NA |
| HashMapAdaptiveOld_containsKey  | .NET 8.0  | .NET 8.0  | 1000   |     23,310.54 ns |      23.002 ns |     13.688 ns |     23,315.81 ns |  1.48 |    0.05 |        - |         - |          NA |
| FDA_containsKey                 | .NET 8.0  | .NET 8.0  | 1000   |     15,758.22 ns |     565.767 ns |    529.219 ns |     15,469.75 ns |  1.00 |    0.05 |        - |         - |          NA |
| ImTools_containsKey             | .NET 8.0  | .NET 8.0  | 1000   |      8,373.76 ns |      19.413 ns |     12.840 ns |      8,378.55 ns |  0.53 |    0.02 |        - |         - |          NA |
| FSharpMap_containsKey           | .NET 8.0  | .NET 8.0  | 1000   |      9,282.77 ns |      83.739 ns |     49.832 ns |      9,258.77 ns |  0.59 |    0.02 |        - |         - |          NA |
| FSharpX_containsKey             | .NET 8.0  | .NET 8.0  | 1000   |     33,429.19 ns |     428.017 ns |    283.107 ns |     33,493.76 ns |  2.12 |    0.07 |   1.3158 |   24000 B |          NA |
| ImmutableDictionary_containsKey | .NET 8.0  | .NET 8.0  | 1000   |      7,688.78 ns |      63.086 ns |     41.728 ns |      7,708.43 ns |  0.49 |    0.02 |        - |         - |          NA |
| HashCollections_containsKey     | .NET 8.0  | .NET 8.0  | 1000   |      4,737.54 ns |       4.003 ns |      2.382 ns |      4,736.94 ns |  0.30 |    0.01 |        - |         - |          NA |
| LanguageExt_containsKey         | .NET 8.0  | .NET 8.0  | 1000   |     13,630.38 ns |     106.237 ns |     70.269 ns |     13,612.74 ns |  0.87 |    0.03 |   0.9255 |   16080 B |          NA |
|                                 |           |           |        |                  |                |               |                  |       |         |          |           |             |
| **HashMapOkasaki_containsKey**      | **.NET 10.0** | **.NET 10.0** | **10000**  |    **541,949.70 ns** |   **1,197.659 ns** |    **712.708 ns** |    **541,565.85 ns** |  **0.88** |    **0.00** |        **-** |         **-** |          **NA** |
| HashMapAdaptiveOld_containsKey  | .NET 10.0 | .NET 10.0 | 10000  |    603,579.08 ns |   1,440.325 ns |    952.686 ns |    604,048.06 ns |  0.98 |    0.00 |        - |         - |          NA |
| FDA_containsKey                 | .NET 10.0 | .NET 10.0 | 10000  |    575,401.06 ns |   2,687.944 ns |  1,777.909 ns |    575,750.68 ns |  0.93 |    0.00 |        - |         - |          NA |
| ImTools_containsKey             | .NET 10.0 | .NET 10.0 | 10000  |    533,884.74 ns |   5,746.424 ns |  3,800.903 ns |    533,740.67 ns |  0.86 |    0.01 |        - |         - |          NA |
| FSharpMap_containsKey           | .NET 10.0 | .NET 10.0 | 10000  |    489,419.67 ns |     952.939 ns |    498.405 ns |    489,364.17 ns |  0.79 |    0.00 |        - |         - |          NA |
| FSharpX_containsKey             | .NET 10.0 | .NET 10.0 | 10000  |    408,748.82 ns |   4,745.033 ns |  2,823.693 ns |    408,706.86 ns |  0.66 |    0.00 |  12.8205 |  240000 B |          NA |
| ImmutableDictionary_containsKey | .NET 10.0 | .NET 10.0 | 10000  |    468,152.17 ns |   1,728.534 ns |  1,143.318 ns |    467,972.60 ns |  0.76 |    0.00 |        - |         - |          NA |
| HashCollections_containsKey     | .NET 10.0 | .NET 10.0 | 10000  |     67,143.51 ns |     126.089 ns |     83.400 ns |     67,111.31 ns |  0.11 |    0.00 |        - |         - |          NA |
| LanguageExt_containsKey         | .NET 10.0 | .NET 10.0 | 10000  |    109,636.75 ns |      66.139 ns |     43.747 ns |    109,644.10 ns |  0.18 |    0.00 |        - |         - |          NA |
| HashMapOkasaki_containsKey      | .NET 8.0  | .NET 8.0  | 10000  |    540,483.07 ns |   1,971.688 ns |  1,304.150 ns |    540,628.87 ns |  0.87 |    0.00 |        - |         - |          NA |
| HashMapAdaptiveOld_containsKey  | .NET 8.0  | .NET 8.0  | 10000  |    676,581.07 ns |   2,110.578 ns |  1,396.017 ns |    676,849.58 ns |  1.09 |    0.00 |        - |         - |          NA |
| FDA_containsKey                 | .NET 8.0  | .NET 8.0  | 10000  |    618,729.18 ns |   3,151.776 ns |  2,084.705 ns |    618,892.91 ns |  1.00 |    0.00 |        - |         - |          NA |
| ImTools_containsKey             | .NET 8.0  | .NET 8.0  | 10000  |    513,668.07 ns |   7,451.253 ns |  4,928.543 ns |    513,740.28 ns |  0.83 |    0.01 |        - |         - |          NA |
| FSharpMap_containsKey           | .NET 8.0  | .NET 8.0  | 10000  |    495,618.47 ns |     727.481 ns |    481.183 ns |    495,749.33 ns |  0.80 |    0.00 |        - |         - |          NA |
| FSharpX_containsKey             | .NET 8.0  | .NET 8.0  | 10000  |    440,787.76 ns |   5,337.814 ns |  3,530.634 ns |    440,100.09 ns |  0.71 |    0.01 |  12.5000 |  240000 B |          NA |
| ImmutableDictionary_containsKey | .NET 8.0  | .NET 8.0  | 10000  |    464,510.21 ns |     855.385 ns |    565.784 ns |    464,398.62 ns |  0.75 |    0.00 |        - |         - |          NA |
| HashCollections_containsKey     | .NET 8.0  | .NET 8.0  | 10000  |     61,293.51 ns |      48.112 ns |     25.163 ns |     61,296.02 ns |  0.10 |    0.00 |        - |         - |          NA |
| LanguageExt_containsKey         | .NET 8.0  | .NET 8.0  | 10000  |    181,508.41 ns |     643.497 ns |    382.935 ns |    181,479.51 ns |  0.29 |    0.00 |   6.5407 |  110880 B |          NA |
|                                 |           |           |        |                  |                |               |                  |       |         |          |           |             |
| **HashMapOkasaki_containsKey**      | **.NET 10.0** | **.NET 10.0** | **100000** | **11,383,358.65 ns** | **105,495.512 ns** | **62,778.687 ns** | **11,402,658.82 ns** |  **0.94** |    **0.01** |        **-** |         **-** |          **NA** |
| HashMapAdaptiveOld_containsKey  | .NET 10.0 | .NET 10.0 | 100000 | 10,082,892.22 ns | 114,206.769 ns | 75,540.706 ns | 10,033,415.75 ns |  0.84 |    0.01 |        - |         - |          NA |
| FDA_containsKey                 | .NET 10.0 | .NET 10.0 | 100000 | 12,307,921.64 ns |  90,335.469 ns | 53,757.189 ns | 12,281,486.64 ns |  1.02 |    0.01 |        - |         - |          NA |
| ImTools_containsKey             | .NET 10.0 | .NET 10.0 | 100000 | 13,291,751.97 ns |  34,943.109 ns | 23,112.703 ns | 13,288,775.63 ns |  1.10 |    0.01 |        - |         - |          NA |
| FSharpMap_containsKey           | .NET 10.0 | .NET 10.0 | 100000 |  9,429,582.41 ns |  39,438.992 ns | 26,086.451 ns |  9,422,921.84 ns |  0.78 |    0.01 |        - |         - |          NA |
| FSharpX_containsKey             | .NET 10.0 | .NET 10.0 | 100000 |  4,671,230.49 ns |  45,044.878 ns | 26,805.484 ns |  4,663,914.95 ns |  0.39 |    0.00 | 140.6250 | 2400000 B |          NA |
| ImmutableDictionary_containsKey | .NET 10.0 | .NET 10.0 | 100000 |  9,167,864.87 ns |  30,287.833 ns | 20,033.526 ns |  9,172,748.50 ns |  0.76 |    0.01 |        - |         - |          NA |
| HashCollections_containsKey     | .NET 10.0 | .NET 10.0 | 100000 |  1,155,806.45 ns |   6,099.335 ns |  4,034.332 ns |  1,156,494.38 ns |  0.10 |    0.00 |        - |         - |          NA |
| LanguageExt_containsKey         | .NET 10.0 | .NET 10.0 | 100000 |  2,189,328.61 ns |   9,550.042 ns |  6,316.762 ns |  2,191,369.35 ns |  0.18 |    0.00 |        - |         - |          NA |
| HashMapOkasaki_containsKey      | .NET 8.0  | .NET 8.0  | 100000 | 11,226,356.76 ns |  97,009.583 ns | 64,165.833 ns | 11,250,609.38 ns |  0.93 |    0.01 |        - |         - |          NA |
| HashMapAdaptiveOld_containsKey  | .NET 8.0  | .NET 8.0  | 100000 | 10,928,322.41 ns | 128,884.937 ns | 85,249.406 ns | 10,900,224.14 ns |  0.91 |    0.01 |        - |         - |          NA |
| FDA_containsKey                 | .NET 8.0  | .NET 8.0  | 100000 | 12,056,505.74 ns | 132,772.182 ns | 87,820.578 ns | 12,022,930.05 ns |  1.00 |    0.01 |        - |         - |          NA |
| ImTools_containsKey             | .NET 8.0  | .NET 8.0  | 100000 | 13,029,079.68 ns |  55,672.064 ns | 33,129.552 ns | 13,023,782.27 ns |  1.08 |    0.01 |        - |         - |          NA |
| FSharpMap_containsKey           | .NET 8.0  | .NET 8.0  | 100000 |  9,195,022.35 ns |  22,926.939 ns | 15,164.750 ns |  9,187,987.09 ns |  0.76 |    0.01 |        - |         - |          NA |
| FSharpX_containsKey             | .NET 8.0  | .NET 8.0  | 100000 |  5,208,706.38 ns |  65,088.022 ns | 38,732.838 ns |  5,208,667.52 ns |  0.43 |    0.00 | 125.0000 | 2400000 B |          NA |
| ImmutableDictionary_containsKey | .NET 8.0  | .NET 8.0  | 100000 |  9,212,879.24 ns |  39,788.951 ns | 26,317.927 ns |  9,205,337.27 ns |  0.76 |    0.01 |        - |         - |          NA |
| HashCollections_containsKey     | .NET 8.0  | .NET 8.0  | 100000 |  1,837,296.37 ns |  13,674.132 ns |  9,044.592 ns |  1,839,770.17 ns |  0.15 |    0.00 |        - |         - |          NA |
| LanguageExt_containsKey         | .NET 8.0  | .NET 8.0  | 100000 |  2,871,203.84 ns |  20,685.465 ns | 13,682.155 ns |  2,875,694.82 ns |  0.24 |    0.00 |  62.5000 | 1078560 B |          NA |
