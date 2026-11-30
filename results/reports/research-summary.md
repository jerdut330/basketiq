# Association Rule Mining Algorithms for Market Basket Analysis

2026-11-28

## Data and scope

Workbook SHA-256 `bcbe73b35f5b7babf197fb0cb983a11f5d9ff929078d4aa53d171b1f2df2e980`. 1,067,371 lines; 39,734 cleaned transactions; 4,727 products.

Chen (2012). [Online Retail II](https://doi.org/10.24432/C5CG6D). UCI Machine Learning Repository. CC BY 4.0.

## Research targets

The largest observed matched speedup was 1.44× in a validated configuration.
4 of 4 configurations passed the complete itemset and count checks.
758 frozen rules were stable with training and hold-out lift both above 1.

## Benchmark and correctness

Mode `research`. Bounded itemset lengths 1–3. Requested repetitions 3. Mining threads 1.
60 of 60 planned runs succeeded. 42 successful runs had an attributable mining-window peak.

### Fastest algorithms by fully validated configuration

```text
 fraction support fastest    seconds apriori_seconds smallest_peak
     0.25    0.02   ECLAT 0.03222489      0.04131198            NA
     0.25    0.01 Apriori 0.05057883      0.05057883            NA
     1.00    0.01   ECLAT 0.18244696      0.19127488            NA
     1.00    0.02 Apriori 0.11882496      0.11882496            NA
 lowest_peak_algorithm
                  <NA>
                  <NA>
                  <NA>
                  <NA>
```

### Runtime, memory, itemsets and matched speedup by configuration

```text
 fraction support   method algorithm successful attempted planned median_sec
     0.25    0.02  apriori   Apriori          3         3       3 0.04131198
     0.25    0.02    eclat     ECLAT          3         3       3 0.03222489
     0.25    0.02 fpgrowth FP-Growth          3         3       3 0.07192016
     0.25    0.02    relim     RElim          3         3       3 0.04348207
     0.25    0.02      sam       SaM          3         3       3 0.10135007
     0.25    0.01  apriori   Apriori          3         3       3 0.05057883
     0.25    0.01    eclat     ECLAT          3         3       3 0.06175399
     0.25    0.01 fpgrowth FP-Growth          3         3       3 0.08873510
     0.25    0.01    relim     RElim          3         3       3 0.05957508
     0.25    0.01      sam       SaM          3         3       3 0.28059983
     1.00    0.02  apriori   Apriori          3         3       3 0.11882496
     1.00    0.02    eclat     ECLAT          3         3       3 0.14765191
     1.00    0.02 fpgrowth FP-Growth          3         3       3 0.20174909
     1.00    0.02    relim     RElim          3         3       3 0.16237593
     1.00    0.02      sam       SaM          3         3       3 0.42389894
     1.00    0.01  apriori   Apriori          3         3       3 0.19127488
     1.00    0.01    eclat     ECLAT          3         3       3 0.18244696
     1.00    0.01 fpgrowth FP-Growth          3         3       3 0.46777892
     1.00    0.01    relim     RElim          3         3       3 0.23267412
     1.00    0.01      sam       SaM          3         3       3 1.41893792
   mean_sec      sd_sec    min_sec    max_sec peak_observations median_peak_mib
 0.04121637 0.004507229 0.03666210 0.04567504                 1        240.9414
 0.03532632 0.005775549 0.03176403 0.04199004                 2        240.7441
 0.07777500 0.026667106 0.05452180 0.10688305                 3        240.7305
 0.04110567 0.005949836 0.03433490 0.04550004                 1        240.6289
 0.10189104 0.006715804 0.09546208 0.10886097                 2        240.9375
 0.05582333 0.013201401 0.04605007 0.07084107                 1        240.7734
 0.06064502 0.006768049 0.05339098 0.06679010                 3        241.0352
 0.10081967 0.026442279 0.08257890 0.13114500                 2        241.2402
 0.06311735 0.007178059 0.05839896 0.07137799                 2        240.7422
 0.27081402 0.026893167 0.24039817 0.29144406                 0              NA
 0.11680865 0.016374855 0.09951901 0.13208199                 1        249.8398
 0.14354897 0.030760329 0.11094308 0.17205191                 3        248.2109
 0.21174868 0.045919418 0.17165303 0.26184392                 3        251.0312
 0.15915966 0.014616358 0.14320302 0.17190003                 2        248.5918
 0.43795133 0.035697989 0.41141796 0.47853708                 3        248.7539
 0.18433698 0.020438304 0.16133285 0.20040321                 2        250.5918
 0.18908230 0.039895977 0.15292001 0.23187995                 3        250.3438
 0.47519732 0.050210129 0.42910910 0.52870393                 3        260.6523
 0.27772466 0.087474583 0.22195792 0.37854195                 3        248.7578
 1.42432761 0.061996465 1.36520195 1.48884296                 2        248.6934
 mean_peak_mib sd_peak_mib min_peak_mib max_peak_mib itemset_count
      240.9414          NA     240.9414     240.9414           333
      240.7441  0.40603397     240.4570     241.0312           333
      240.7682  0.43287760     240.3555     241.2188           333
      240.6289          NA     240.6289     240.6289           333
      240.9375  0.19334951     240.8008     241.0742           333
      240.7734          NA     240.7734     240.7734          1369
      241.1107  0.23581373     240.9219     241.3750          1369
      241.2402  0.06905340     241.1914     241.2891          1369
      240.7422  0.11048543     240.6641     240.8203          1369
            NA          NA           NA           NA          1369
      249.8398          NA     249.8398     249.8398           323
      247.9193  0.74711903     247.0703     248.4766           323
      251.0990  0.19645499     250.9453     251.3203           323
      248.5918  0.17401456     248.4688     248.7148           323
      248.8112  0.13448699     248.7148     248.9648           323
      250.5918  0.15191747     250.4844     250.6992          1337
      250.2005  0.74092546     249.3984     250.8594          1337
      260.5339  0.33077274     260.1602     260.7891          1337
      248.7487  0.06493468     248.6797     248.8086          1337
      248.6934  0.16296602     248.5781     248.8086          1337
 matched_speedup
       1.0000000
       1.1376950
       0.5744145
       0.9079548
       0.4076167
       1.0000000
       0.8625066
       0.5189612
       0.8660913
       0.2103961
       1.0000000
       0.8945498
       0.5889740
       0.8134333
       0.2803144
       1.0000000
       0.8842726
       0.3790462
       0.7268623
       0.1346033
```

### Scalability across dataset fractions at fixed support

Median runtime increased in 10 of 10 matched comparisons when the invoice fraction increased.

```text
 support algorithm from to runtime_multiple itemset_multiple
    0.02   Apriori 0.25  1         2.876283        0.9699700
    0.02     ECLAT 0.25  1         4.581921        0.9699700
    0.02 FP-Growth 0.25  1         2.805181        0.9699700
    0.02     RElim 0.25  1         3.734320        0.9699700
    0.02       SaM 0.25  1         4.182522        0.9699700
    0.01   Apriori 0.25  1         3.781718        0.9766253
    0.01     ECLAT 0.25  1         2.954416        0.9766253
    0.01 FP-Growth 0.25  1         5.271633        0.9766253
    0.01     RElim 0.25  1         3.905561        0.9766253
    0.01       SaM 0.25  1         5.056802        0.9766253
 mining_peak_change_mib
               8.898438
               7.466797
              10.300781
               7.962891
               7.816406
               9.818359
               9.308594
              19.412109
               8.015625
                     NA
```

### Scalability across support thresholds at fixed dataset fraction

Median runtime increased in 10 of 10 matched comparisons when minimum support decreased.

```text
 fraction algorithm from   to runtime_multiple itemset_multiple
     0.25   Apriori 0.02 0.01         1.224314         4.111111
     0.25     ECLAT 0.02 0.01         1.916344         4.111111
     0.25 FP-Growth 0.02 0.01         1.233800         4.111111
     0.25     RElim 0.02 0.01         1.370107         4.111111
     0.25       SaM 0.02 0.01         2.768620         4.111111
     1.00   Apriori 0.02 0.01         1.609720         4.139319
     1.00     ECLAT 0.02 0.01         1.235656         4.139319
     1.00 FP-Growth 0.02 0.01         2.318617         4.139319
     1.00     RElim 0.02 0.01         1.432935         4.139319
     1.00       SaM 0.02 0.01         3.347350         4.139319
 mining_peak_change_mib
            -0.16796875
             0.29101562
             0.50976562
             0.11328125
                     NA
             0.75195312
             2.13281250
             9.62109375
             0.16601562
            -0.06054688
```

### Algorithm guidance from completed comparisons

```text
                scenario      algorithm               measure configurations
 Smallest tested dataset ECLAT, Apriori Lowest median runtime              2
  Largest tested dataset ECLAT, Apriori Lowest median runtime              2
  Highest tested support ECLAT, Apriori Lowest median runtime              2
   Lowest tested support Apriori, ECLAT Lowest median runtime              2
 winning_configurations
                      1
                      1
                      1
                      1
```

## Strongest selected rules

```text
                       rule    support confidence     lift count
 22745|22748 <U+2192> 22746 0.01029345  0.7342908 51.73105   409
 22746|22748 <U+2192> 22745 0.01029345  0.8628692 48.76991   409
 22745|22746 <U+2192> 22748 0.01029345  0.8872017 47.50953   409
       22746 <U+2192> 22745 0.01160215  0.8173759 46.19860   461
       22745 <U+2192> 22746 0.01160215  0.6557610 46.19860   461
       22746 <U+2192> 22748 0.01192933  0.8404255 45.00467   474
       22748 <U+2192> 22746 0.01192933  0.6388140 45.00467   474
       22745 <U+2192> 22748 0.01401822  0.7923186 42.42856   557
       22748 <U+2192> 22745 0.01401822  0.7506739 42.42856   557
       22579 <U+2192> 22578 0.01099814  0.7902351 40.88438   437
       22578 <U+2192> 22579 0.01099814  0.5690104 40.88438   437
     84596F <U+2192> 84596B 0.01150148  0.7442997 40.34653   457
```

## Temporal hold-out

758 of 883 frozen rules were stable (85.8%).

```text
                      stability   N
                       Unstable 122
                         Stable 758
 Unevaluable: antecedent absent   2
 Unevaluable: consequent absent   1
```

## Retail applications

Candidate bundles, related-product placements and inventory coordination opportunities based on joint purchases.
```text
                                                                             products
 POPPY'S PLAYHOUSE BEDROOM + POPPY'S PLAYHOUSE LIVINGROOM + POPPY'S PLAYHOUSE KITCHEN
                             POPPY'S PLAYHOUSE BEDROOM + POPPY'S PLAYHOUSE LIVINGROOM
                             POPPY'S PLAYHOUSE LIVINGROOM + POPPY'S PLAYHOUSE KITCHEN
                                POPPY'S PLAYHOUSE BEDROOM + POPPY'S PLAYHOUSE KITCHEN
              WOODEN STAR CHRISTMAS SCANDINAVIAN + WOODEN TREE CHRISTMAS SCANDINAVIAN
                    SMALL DOLLY MIX DESIGN ORANGE BOWL + SMALL MARSHMALLOWS PINK BOWL
 count     lift          stability
   409 51.73105 No hold-out result
   461 46.19860             Stable
   474 45.00467             Stable
   557 42.42856             Stable
   437 40.88438 No hold-out result
   457 40.34653 No hold-out result
```

## Interpretation

Measured wall-clock time includes the common interface conversion and native result construction. Short runs are sensitive to timer resolution and host load.
The OS may report an unavailable mining peak if the worker's earlier high-water mark cannot be separated from the mining interval.
Runtime and peak memory should be read across dataset fractions and thresholds in the summary. The results apply to this machine and these bounded mining settings.
Rules describe co-purchase associations. Test suggested promotions before evaluating any causal impact.
