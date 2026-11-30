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
| Method                          | Job       | Runtime   | N      | Mean            | Error         | StdDev        | Ratio     | RatioSD | Gen0      | Allocated  | Alloc Ratio |
|-------------------------------- |---------- |---------- |------- |----------------:|--------------:|--------------:|----------:|--------:|----------:|-----------:|------------:|
| **HashMapOkasaki_computeDelta**     | **.NET 10.0** | **.NET 10.0** | **10**     |        **375.7 ns** |       **4.25 ns** |       **2.53 ns** |      **2.48** |    **0.02** |    **0.0900** |     **1512 B** |        **2.66** |
| HashMapAdaptiveOld_computeDelta | .NET 10.0 | .NET 10.0 | 10     |      1,028.6 ns |       7.59 ns |       5.02 ns |      6.79 |    0.04 |    0.2105 |     3576 B |        6.30 |
| FDA_computeDelta                | .NET 10.0 | .NET 10.0 | 10     |        130.8 ns |       2.47 ns |       1.78 ns |      0.86 |    0.01 |    0.0338 |      568 B |        1.00 |
| HashMapOkasaki_computeDelta     | .NET 8.0  | .NET 8.0  | 10     |        428.0 ns |       8.39 ns |       7.44 ns |      2.82 |    0.05 |    0.0903 |     1512 B |        2.66 |
| HashMapAdaptiveOld_computeDelta | .NET 8.0  | .NET 8.0  | 10     |      1,300.4 ns |      10.88 ns |       7.20 ns |      8.58 |    0.05 |    0.2258 |     3816 B |        6.72 |
| FDA_computeDelta                | .NET 8.0  | .NET 8.0  | 10     |        151.5 ns |       0.86 ns |       0.57 ns |      1.00 |    0.01 |    0.0335 |      568 B |        1.00 |
|                                 |           |           |        |                 |               |               |           |         |           |            |             |
| **HashMapOkasaki_computeDelta**     | **.NET 10.0** | **.NET 10.0** | **100**    |      **1,400.7 ns** |      **13.60 ns** |       **8.09 ns** |      **4.81** |    **0.03** |    **0.2754** |     **4680 B** |        **6.29** |
| HashMapAdaptiveOld_computeDelta | .NET 10.0 | .NET 10.0 | 100    |      8,171.4 ns |      52.32 ns |      34.61 ns |     28.09 |    0.16 |    1.0988 |    18552 B |       24.94 |
| FDA_computeDelta                | .NET 10.0 | .NET 10.0 | 100    |        267.6 ns |       4.73 ns |       3.13 ns |      0.92 |    0.01 |    0.0435 |      744 B |        1.00 |
| HashMapOkasaki_computeDelta     | .NET 8.0  | .NET 8.0  | 100    |      1,495.5 ns |      30.31 ns |      28.35 ns |      5.14 |    0.10 |    0.2779 |     4680 B |        6.29 |
| HashMapAdaptiveOld_computeDelta | .NET 8.0  | .NET 8.0  | 100    |     10,463.4 ns |      91.90 ns |      60.79 ns |     35.97 |    0.24 |    1.2458 |    20976 B |       28.19 |
| FDA_computeDelta                | .NET 8.0  | .NET 8.0  | 100    |        290.9 ns |       1.78 ns |       1.18 ns |      1.00 |    0.01 |    0.0440 |      744 B |        1.00 |
|                                 |           |           |        |                 |               |               |           |         |           |            |             |
| **HashMapOkasaki_computeDelta**     | **.NET 10.0** | **.NET 10.0** | **1000**   |      **3,206.1 ns** |      **61.45 ns** |      **57.48 ns** |      **6.23** |    **0.11** |    **0.5762** |     **9688 B** |       **11.64** |
| HashMapAdaptiveOld_computeDelta | .NET 10.0 | .NET 10.0 | 1000   |     79,890.5 ns |     511.92 ns |     304.64 ns |    155.31 |    0.66 |    9.4697 |   162744 B |      195.61 |
| FDA_computeDelta                | .NET 10.0 | .NET 10.0 | 1000   |        462.8 ns |       7.06 ns |       4.67 ns |      0.90 |    0.01 |    0.0485 |      832 B |        1.00 |
| HashMapOkasaki_computeDelta     | .NET 8.0  | .NET 8.0  | 1000   |      3,353.7 ns |      63.20 ns |      52.77 ns |      6.52 |    0.10 |    0.5746 |     9688 B |       11.64 |
| HashMapAdaptiveOld_computeDelta | .NET 8.0  | .NET 8.0  | 1000   |    101,764.9 ns |   1,065.50 ns |     704.76 ns |    197.83 |    1.38 |   11.0294 |   186744 B |      224.45 |
| FDA_computeDelta                | .NET 8.0  | .NET 8.0  | 1000   |        514.4 ns |       2.09 ns |       1.24 ns |      1.00 |    0.00 |    0.0492 |      832 B |        1.00 |
|                                 |           |           |        |                 |               |               |           |         |           |            |             |
| **HashMapOkasaki_computeDelta**     | **.NET 10.0** | **.NET 10.0** | **10000**  |      **3,817.8 ns** |      **72.77 ns** |      **60.76 ns** |      **6.27** |    **0.10** |    **0.7095** |    **12120 B** |       **14.57** |
| HashMapAdaptiveOld_computeDelta | .NET 10.0 | .NET 10.0 | 10000  |    885,663.3 ns |   4,554.95 ns |   2,710.58 ns |  1,453.72 |    7.23 |   93.7500 |  1602744 B |    1,926.38 |
| FDA_computeDelta                | .NET 10.0 | .NET 10.0 | 10000  |        545.3 ns |       2.92 ns |       1.74 ns |      0.90 |    0.00 |    0.0479 |      832 B |        1.00 |
| HashMapOkasaki_computeDelta     | .NET 8.0  | .NET 8.0  | 10000  |      4,432.1 ns |     112.93 ns |     105.63 ns |      7.27 |    0.17 |    0.7077 |    12120 B |       14.57 |
| HashMapAdaptiveOld_computeDelta | .NET 8.0  | .NET 8.0  | 10000  |  1,061,820.9 ns |   7,033.13 ns |   4,651.98 ns |  1,742.87 |   10.13 |  108.3333 |  1842744 B |    2,214.84 |
| FDA_computeDelta                | .NET 8.0  | .NET 8.0  | 10000  |        609.2 ns |       3.90 ns |       2.58 ns |      1.00 |    0.01 |    0.0487 |      832 B |        1.00 |
|                                 |           |           |        |                 |               |               |           |         |           |            |             |
| **HashMapOkasaki_computeDelta**     | **.NET 10.0** | **.NET 10.0** | **100000** |      **5,344.1 ns** |     **105.11 ns** |      **87.77 ns** |      **6.35** |    **0.10** |    **1.0290** |    **17368 B** |       **20.88** |
| HashMapAdaptiveOld_computeDelta | .NET 10.0 | .NET 10.0 | 100000 | 10,297,164.8 ns | 159,363.38 ns |  83,350.13 ns | 12,240.50 |   95.83 |  888.8889 | 16002744 B |   19,234.07 |
| FDA_computeDelta                | .NET 10.0 | .NET 10.0 | 100000 |        787.0 ns |       5.76 ns |       3.81 ns |      0.94 |    0.00 |    0.0468 |      832 B |        1.00 |
| HashMapOkasaki_computeDelta     | .NET 8.0  | .NET 8.0  | 100000 |      6,208.2 ns |     152.48 ns |     142.63 ns |      7.38 |    0.16 |    1.0246 |    17368 B |       20.88 |
| HashMapAdaptiveOld_computeDelta | .NET 8.0  | .NET 8.0  | 100000 | 11,718,207.3 ns | 217,267.47 ns | 113,635.09 ns | 13,929.72 |  129.66 | 1095.2381 | 18402744 B |   22,118.68 |
| FDA_computeDelta                | .NET 8.0  | .NET 8.0  | 100000 |        841.2 ns |       2.98 ns |       1.56 ns |      1.00 |    0.00 |    0.0473 |      832 B |        1.00 |
