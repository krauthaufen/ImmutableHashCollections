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
| Method                          | Job       | Runtime   | N      | Mean             | Error          | StdDev         | Ratio | RatioSD | Gen0     | Allocated | Alloc Ratio |
|-------------------------------- |---------- |---------- |------- |-----------------:|---------------:|---------------:|------:|--------:|---------:|----------:|------------:|
| **HashMapOkasaki_containsKey**      | **.NET 10.0** | **.NET 10.0** | **10**     |         **48.12 ns** |       **1.399 ns** |       **1.309 ns** |  **0.57** |    **0.01** |        **-** |         **-** |          **NA** |
| HashMapAdaptiveOld_containsKey  | .NET 10.0 | .NET 10.0 | 10     |        201.73 ns |       6.979 ns |       6.528 ns |  2.37 |    0.07 |   0.0287 |     480 B |          NA |
| FDA_containsKey                 | .NET 10.0 | .NET 10.0 | 10     |         73.35 ns |       1.484 ns |       1.159 ns |  0.86 |    0.01 |        - |         - |          NA |
| ImTools_containsKey             | .NET 10.0 | .NET 10.0 | 10     |         15.79 ns |       0.039 ns |       0.026 ns |  0.19 |    0.00 |        - |         - |          NA |
| FSharpMap_containsKey           | .NET 10.0 | .NET 10.0 | 10     |         26.83 ns |       0.127 ns |       0.075 ns |  0.32 |    0.00 |        - |         - |          NA |
| FSharpX_containsKey             | .NET 10.0 | .NET 10.0 | 10     |        492.63 ns |       1.497 ns |       0.891 ns |  5.80 |    0.01 |   0.0138 |     240 B |          NA |
| ImmutableDictionary_containsKey | .NET 10.0 | .NET 10.0 | 10     |         20.34 ns |       0.123 ns |       0.081 ns |  0.24 |    0.00 |        - |         - |          NA |
| HashCollections_containsKey     | .NET 10.0 | .NET 10.0 | 10     |         64.75 ns |       0.178 ns |       0.118 ns |  0.76 |    0.00 |        - |         - |          NA |
| LanguageExt_containsKey         | .NET 10.0 | .NET 10.0 | 10     |         86.64 ns |       6.151 ns |       5.754 ns |  1.02 |    0.07 |   0.0143 |     240 B |          NA |
| HashMapOkasaki_containsKey      | .NET 8.0  | .NET 8.0  | 10     |         45.39 ns |       0.164 ns |       0.097 ns |  0.53 |    0.00 |        - |         - |          NA |
| HashMapAdaptiveOld_containsKey  | .NET 8.0  | .NET 8.0  | 10     |        218.03 ns |       3.665 ns |       2.650 ns |  2.57 |    0.03 |   0.0280 |     480 B |          NA |
| FDA_containsKey                 | .NET 8.0  | .NET 8.0  | 10     |         84.99 ns |       0.233 ns |       0.138 ns |  1.00 |    0.00 |        - |         - |          NA |
| ImTools_containsKey             | .NET 8.0  | .NET 8.0  | 10     |         15.67 ns |       0.061 ns |       0.036 ns |  0.18 |    0.00 |        - |         - |          NA |
| FSharpMap_containsKey           | .NET 8.0  | .NET 8.0  | 10     |         26.78 ns |       0.163 ns |       0.097 ns |  0.32 |    0.00 |        - |         - |          NA |
| FSharpX_containsKey             | .NET 8.0  | .NET 8.0  | 10     |        530.36 ns |       0.722 ns |       0.430 ns |  6.24 |    0.01 |   0.0128 |     240 B |          NA |
| ImmutableDictionary_containsKey | .NET 8.0  | .NET 8.0  | 10     |         21.82 ns |       0.322 ns |       0.168 ns |  0.26 |    0.00 |        - |         - |          NA |
| HashCollections_containsKey     | .NET 8.0  | .NET 8.0  | 10     |         78.25 ns |       0.375 ns |       0.248 ns |  0.92 |    0.00 |        - |         - |          NA |
| LanguageExt_containsKey         | .NET 8.0  | .NET 8.0  | 10     |        143.19 ns |       0.508 ns |       0.336 ns |  1.68 |    0.00 |   0.0283 |     480 B |          NA |
|                                 |           |           |        |                  |                |                |       |         |          |           |             |
| **HashMapOkasaki_containsKey**      | **.NET 10.0** | **.NET 10.0** | **100**    |        **586.78 ns** |       **0.281 ns** |       **0.167 ns** |  **0.52** |    **0.01** |        **-** |         **-** |          **NA** |
| HashMapAdaptiveOld_containsKey  | .NET 10.0 | .NET 10.0 | 100    |      2,539.77 ns |      74.612 ns |      69.792 ns |  2.23 |    0.06 |   0.2852 |    4800 B |          NA |
| FDA_containsKey                 | .NET 10.0 | .NET 10.0 | 100    |      1,052.61 ns |       9.062 ns |       5.994 ns |  0.93 |    0.01 |        - |         - |          NA |
| ImTools_containsKey             | .NET 10.0 | .NET 10.0 | 100    |        360.58 ns |       0.575 ns |       0.380 ns |  0.32 |    0.00 |        - |         - |          NA |
| FSharpMap_containsKey           | .NET 10.0 | .NET 10.0 | 100    |        501.67 ns |       2.931 ns |       1.744 ns |  0.44 |    0.01 |        - |         - |          NA |
| FSharpX_containsKey             | .NET 10.0 | .NET 10.0 | 100    |      5,579.49 ns |      14.349 ns |       7.505 ns |  4.90 |    0.05 |   0.1334 |    2400 B |          NA |
| ImmutableDictionary_containsKey | .NET 10.0 | .NET 10.0 | 100    |        352.85 ns |      32.035 ns |      29.965 ns |  0.31 |    0.03 |        - |         - |          NA |
| HashCollections_containsKey     | .NET 10.0 | .NET 10.0 | 100    |        678.86 ns |       0.236 ns |       0.140 ns |  0.60 |    0.01 |        - |         - |          NA |
| LanguageExt_containsKey         | .NET 10.0 | .NET 10.0 | 100    |        676.64 ns |       1.545 ns |       0.919 ns |  0.59 |    0.01 |   0.0108 |     192 B |          NA |
| HashMapOkasaki_containsKey      | .NET 8.0  | .NET 8.0  | 100    |        860.12 ns |      69.091 ns |      64.628 ns |  0.76 |    0.06 |        - |         - |          NA |
| HashMapAdaptiveOld_containsKey  | .NET 8.0  | .NET 8.0  | 100    |      2,794.18 ns |      55.822 ns |      40.363 ns |  2.46 |    0.04 |   0.2774 |    4800 B |          NA |
| FDA_containsKey                 | .NET 8.0  | .NET 8.0  | 100    |      1,137.92 ns |      19.702 ns |      13.032 ns |  1.00 |    0.02 |        - |         - |          NA |
| ImTools_containsKey             | .NET 8.0  | .NET 8.0  | 100    |        369.36 ns |       3.918 ns |       2.592 ns |  0.32 |    0.00 |        - |         - |          NA |
| FSharpMap_containsKey           | .NET 8.0  | .NET 8.0  | 100    |        557.63 ns |       6.029 ns |       4.707 ns |  0.49 |    0.01 |        - |         - |          NA |
| FSharpX_containsKey             | .NET 8.0  | .NET 8.0  | 100    |      5,772.94 ns |      23.796 ns |      15.740 ns |  5.07 |    0.06 |   0.1385 |    2400 B |          NA |
| ImmutableDictionary_containsKey | .NET 8.0  | .NET 8.0  | 100    |        412.31 ns |      32.721 ns |      30.607 ns |  0.36 |    0.03 |        - |         - |          NA |
| HashCollections_containsKey     | .NET 8.0  | .NET 8.0  | 100    |        821.78 ns |       1.432 ns |       0.947 ns |  0.72 |    0.01 |        - |         - |          NA |
| LanguageExt_containsKey         | .NET 8.0  | .NET 8.0  | 100    |      1,816.59 ns |       8.321 ns |       5.504 ns |  1.60 |    0.02 |   0.2826 |    4800 B |          NA |
|                                 |           |           |        |                  |                |                |       |         |          |           |             |
| **HashMapOkasaki_containsKey**      | **.NET 10.0** | **.NET 10.0** | **1000**   |     **10,487.28 ns** |      **10.894 ns** |       **6.483 ns** |  **0.65** |    **0.01** |        **-** |         **-** |          **NA** |
| HashMapAdaptiveOld_containsKey  | .NET 10.0 | .NET 10.0 | 1000   |     32,037.34 ns |     469.087 ns |     310.272 ns |  1.98 |    0.04 |   2.7778 |   48000 B |          NA |
| FDA_containsKey                 | .NET 10.0 | .NET 10.0 | 1000   |     16,276.56 ns |      90.504 ns |      59.863 ns |  1.00 |    0.02 |        - |         - |          NA |
| ImTools_containsKey             | .NET 10.0 | .NET 10.0 | 1000   |      8,289.54 ns |      79.083 ns |      52.308 ns |  0.51 |    0.01 |        - |         - |          NA |
| FSharpMap_containsKey           | .NET 10.0 | .NET 10.0 | 1000   |      8,453.96 ns |      27.413 ns |      14.337 ns |  0.52 |    0.01 |        - |         - |          NA |
| FSharpX_containsKey             | .NET 10.0 | .NET 10.0 | 1000   |     62,432.77 ns |     217.709 ns |     129.555 ns |  3.85 |    0.08 |   1.2450 |   24000 B |          NA |
| ImmutableDictionary_containsKey | .NET 10.0 | .NET 10.0 | 1000   |      6,812.12 ns |     502.397 ns |     469.943 ns |  0.42 |    0.03 |        - |         - |          NA |
| HashCollections_containsKey     | .NET 10.0 | .NET 10.0 | 1000   |      6,988.38 ns |       6.852 ns |       4.532 ns |  0.43 |    0.01 |        - |         - |          NA |
| LanguageExt_containsKey         | .NET 10.0 | .NET 10.0 | 1000   |      8,579.13 ns |       4.497 ns |       2.676 ns |  0.53 |    0.01 |        - |         - |          NA |
| HashMapOkasaki_containsKey      | .NET 8.0  | .NET 8.0  | 1000   |     14,583.90 ns |   1,087.579 ns |     908.178 ns |  0.90 |    0.06 |        - |         - |          NA |
| HashMapAdaptiveOld_containsKey  | .NET 8.0  | .NET 8.0  | 1000   |     36,562.46 ns |   1,212.266 ns |   1,133.954 ns |  2.26 |    0.08 |   2.8409 |   48000 B |          NA |
| FDA_containsKey                 | .NET 8.0  | .NET 8.0  | 1000   |     16,204.57 ns |     366.102 ns |     342.452 ns |  1.00 |    0.03 |        - |         - |          NA |
| ImTools_containsKey             | .NET 8.0  | .NET 8.0  | 1000   |      8,705.64 ns |      36.956 ns |      21.992 ns |  0.54 |    0.01 |        - |         - |          NA |
| FSharpMap_containsKey           | .NET 8.0  | .NET 8.0  | 1000   |      9,243.48 ns |      75.009 ns |      49.614 ns |  0.57 |    0.01 |        - |         - |          NA |
| FSharpX_containsKey             | .NET 8.0  | .NET 8.0  | 1000   |     68,287.79 ns |     289.928 ns |     172.532 ns |  4.22 |    0.09 |   1.3706 |   24000 B |          NA |
| ImmutableDictionary_containsKey | .NET 8.0  | .NET 8.0  | 1000   |      8,513.60 ns |     142.894 ns |      94.515 ns |  0.53 |    0.01 |        - |         - |          NA |
| HashCollections_containsKey     | .NET 8.0  | .NET 8.0  | 1000   |      8,717.47 ns |       8.351 ns |       5.524 ns |  0.54 |    0.01 |        - |         - |          NA |
| LanguageExt_containsKey         | .NET 8.0  | .NET 8.0  | 1000   |     22,582.77 ns |      74.109 ns |      38.761 ns |  1.39 |    0.03 |   2.7958 |   48000 B |          NA |
|                                 |           |           |        |                  |                |                |       |         |          |           |             |
| **HashMapOkasaki_containsKey**      | **.NET 10.0** | **.NET 10.0** | **10000**  |    **562,552.53 ns** |   **1,426.816 ns** |     **943.750 ns** |  **0.89** |    **0.00** |        **-** |         **-** |          **NA** |
| HashMapAdaptiveOld_containsKey  | .NET 10.0 | .NET 10.0 | 10000  |    729,810.22 ns |   5,216.235 ns |   3,450.216 ns |  1.16 |    0.01 |  28.4091 |  480000 B |          NA |
| FDA_containsKey                 | .NET 10.0 | .NET 10.0 | 10000  |    614,961.60 ns |     545.422 ns |     360.763 ns |  0.97 |    0.00 |        - |         - |          NA |
| ImTools_containsKey             | .NET 10.0 | .NET 10.0 | 10000  |    621,908.75 ns |  11,316.570 ns |   7,485.211 ns |  0.98 |    0.01 |        - |         - |          NA |
| FSharpMap_containsKey           | .NET 10.0 | .NET 10.0 | 10000  |    479,544.40 ns |   1,140.180 ns |     754.159 ns |  0.76 |    0.00 |        - |         - |          NA |
| FSharpX_containsKey             | .NET 10.0 | .NET 10.0 | 10000  |    761,829.86 ns |   4,413.212 ns |   2,626.232 ns |  1.21 |    0.01 |  11.9048 |  240000 B |          NA |
| ImmutableDictionary_containsKey | .NET 10.0 | .NET 10.0 | 10000  |    429,537.37 ns |     868.460 ns |     516.807 ns |  0.68 |    0.00 |        - |         - |          NA |
| HashCollections_containsKey     | .NET 10.0 | .NET 10.0 | 10000  |     71,543.80 ns |      26.472 ns |      15.753 ns |  0.11 |    0.00 |        - |         - |          NA |
| LanguageExt_containsKey         | .NET 10.0 | .NET 10.0 | 10000  |    111,313.91 ns |      72.420 ns |      47.901 ns |  0.18 |    0.00 |        - |         - |          NA |
| HashMapOkasaki_containsKey      | .NET 8.0  | .NET 8.0  | 10000  |    566,175.65 ns |   1,531.774 ns |     801.147 ns |  0.90 |    0.00 |        - |         - |          NA |
| HashMapAdaptiveOld_containsKey  | .NET 8.0  | .NET 8.0  | 10000  |    806,624.20 ns |   5,013.684 ns |   2,983.563 ns |  1.28 |    0.01 |  28.1250 |  480000 B |          NA |
| FDA_containsKey                 | .NET 8.0  | .NET 8.0  | 10000  |    631,564.34 ns |   4,921.875 ns |   3,255.515 ns |  1.00 |    0.01 |        - |         - |          NA |
| ImTools_containsKey             | .NET 8.0  | .NET 8.0  | 10000  |    630,439.44 ns |   5,663.719 ns |   3,746.200 ns |  1.00 |    0.01 |        - |         - |          NA |
| FSharpMap_containsKey           | .NET 8.0  | .NET 8.0  | 10000  |    456,903.62 ns |   1,964.862 ns |   1,169.258 ns |  0.72 |    0.00 |        - |         - |          NA |
| FSharpX_containsKey             | .NET 8.0  | .NET 8.0  | 10000  |    831,639.66 ns |   3,087.826 ns |   1,837.516 ns |  1.32 |    0.01 |  11.0294 |  240000 B |          NA |
| ImmutableDictionary_containsKey | .NET 8.0  | .NET 8.0  | 10000  |    428,811.36 ns |     348.784 ns |     182.421 ns |  0.68 |    0.00 |        - |         - |          NA |
| HashCollections_containsKey     | .NET 8.0  | .NET 8.0  | 10000  |     92,539.68 ns |     142.566 ns |      74.565 ns |  0.15 |    0.00 |        - |         - |          NA |
| LanguageExt_containsKey         | .NET 8.0  | .NET 8.0  | 10000  |    270,803.56 ns |   1,601.650 ns |   1,059.392 ns |  0.43 |    0.00 |  28.0172 |  480000 B |          NA |
|                                 |           |           |        |                  |                |                |       |         |          |           |             |
| **HashMapOkasaki_containsKey**      | **.NET 10.0** | **.NET 10.0** | **100000** | **10,910,296.53 ns** | **104,040.464 ns** |  **61,912.811 ns** |  **0.88** |    **0.01** |        **-** |         **-** |          **NA** |
| HashMapAdaptiveOld_containsKey  | .NET 10.0 | .NET 10.0 | 100000 | 11,243,279.21 ns |  77,344.692 ns |  51,158.725 ns |  0.91 |    0.00 | 285.7143 | 4800000 B |          NA |
| FDA_containsKey                 | .NET 10.0 | .NET 10.0 | 100000 | 12,296,225.57 ns | 121,101.852 ns |  72,065.770 ns |  1.00 |    0.01 |        - |         - |          NA |
| ImTools_containsKey             | .NET 10.0 | .NET 10.0 | 100000 | 13,205,199.10 ns |  59,439.933 ns |  39,315.835 ns |  1.07 |    0.00 |        - |         - |          NA |
| FSharpMap_containsKey           | .NET 10.0 | .NET 10.0 | 100000 |  8,085,446.93 ns |  24,219.312 ns |  16,019.575 ns |  0.66 |    0.00 |        - |         - |          NA |
| FSharpX_containsKey             | .NET 10.0 | .NET 10.0 | 100000 |  8,667,366.68 ns | 156,724.105 ns | 103,663.292 ns |  0.70 |    0.01 | 142.8571 | 2400000 B |          NA |
| ImmutableDictionary_containsKey | .NET 10.0 | .NET 10.0 | 100000 |  7,760,678.39 ns |  32,353.376 ns |  21,399.755 ns |  0.63 |    0.00 |        - |         - |          NA |
| HashCollections_containsKey     | .NET 10.0 | .NET 10.0 | 100000 |  1,284,110.78 ns |   5,450.551 ns |   3,605.202 ns |  0.10 |    0.00 |        - |         - |          NA |
| LanguageExt_containsKey         | .NET 10.0 | .NET 10.0 | 100000 |  2,095,779.36 ns |   8,113.494 ns |   4,828.210 ns |  0.17 |    0.00 |        - |     288 B |          NA |
| HashMapOkasaki_containsKey      | .NET 8.0  | .NET 8.0  | 100000 | 11,036,269.02 ns |  61,986.627 ns |  32,420.205 ns |  0.89 |    0.00 |        - |         - |          NA |
| HashMapAdaptiveOld_containsKey  | .NET 8.0  | .NET 8.0  | 100000 | 12,150,011.72 ns | 225,423.394 ns | 149,103.618 ns |  0.98 |    0.01 | 263.1579 | 4800000 B |          NA |
| FDA_containsKey                 | .NET 8.0  | .NET 8.0  | 100000 | 12,335,294.15 ns |  52,317.217 ns |  27,362.916 ns |  1.00 |    0.00 |        - |         - |          NA |
| ImTools_containsKey             | .NET 8.0  | .NET 8.0  | 100000 | 13,289,177.59 ns |  47,406.052 ns |  28,210.581 ns |  1.08 |    0.00 |        - |         - |          NA |
| FSharpMap_containsKey           | .NET 8.0  | .NET 8.0  | 100000 |  8,047,276.28 ns | 128,122.130 ns |  84,744.856 ns |  0.65 |    0.01 |        - |         - |          NA |
| FSharpX_containsKey             | .NET 8.0  | .NET 8.0  | 100000 |  9,391,205.50 ns | 125,289.654 ns |  74,557.864 ns |  0.76 |    0.01 | 125.0000 | 2400000 B |          NA |
| ImmutableDictionary_containsKey | .NET 8.0  | .NET 8.0  | 100000 |  7,770,861.48 ns |  33,716.589 ns |  22,301.436 ns |  0.63 |    0.00 |        - |         - |          NA |
| HashCollections_containsKey     | .NET 8.0  | .NET 8.0  | 100000 |  2,039,096.92 ns |   5,933.571 ns |   3,924.690 ns |  0.17 |    0.00 |        - |         - |          NA |
| LanguageExt_containsKey         | .NET 8.0  | .NET 8.0  | 100000 |  3,915,265.25 ns |  43,121.648 ns |  28,522.300 ns |  0.32 |    0.00 | 281.2500 | 4800096 B |          NA |
