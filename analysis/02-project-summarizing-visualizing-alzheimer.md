Project: Summarizing and Visualizing the Alzheimer Data
================
Zachary Colinco
02/25/26

``` r
library(tidyverse)
library(janitor)
```

Save this file in your project folder inside your class folder. Import
the Alzheimer data.

``` r
alz <- read_csv("../data/alzheimer_data.csv")
```
V
Consider the following objectives:

- Objective 1: Explore the association between the gender of a person
  and their diagnosis, while also considering other potential
  confounding variables that might impact this association.

- Objective 2: Compare various cognitive tests from the Behavioral
  Survey Data to MRI Measurement Data in terms of prediction accuracy in
  the diagnosis of Alzheimer’s disease.

- Objective 3: Investigate the differences between the left or right
  parietal lobe cortical gray matter volume and the total frontal lobe
  cortical gray matter volume in the diagnosis of Alzheimer’s while
  controlling for other variables such as gender, age, and education.

**1. Pick one objective. Consider the variables involved in your
objective and classify them as categorical or numerical.**

<center>

Objective 3
</center>

Numerical: parietal lobe gray matter volume (right), total total frontal
lobe gray matter volume

Categorical: Diagnosis, gender, age, education

**2. Glimpse the data and determine if the variables in your objective
were stored as the correct type by R. If not, then determine what is the
best type of variable that you will need to change it to.**

``` r
glimpse(alz)
```

    ## Rows: 2,700
    ## Columns: 57
    ## $ id        <chr> "S060833", "S932623", "S755478", "S852291", "S011143", "S069…
    ## $ diagnosis <dbl> 0, 0, 0, 0, 1, 0, 0, 2, 0, 2, 0, 0, 0, 1, 0, 1, 2, 2, 2, 1, …
    ## $ age       <dbl> 74, 56, 77, 74, 75, 72, 64, 78, 73, 81, 66, 65, 66, 73, 78, …
    ## $ educ      <dbl> 12, 16, 18, 20, 14, 16, 16, 17, 18, 13, 16, 16, 17, 20, 13, …
    ## $ female    <dbl> 0, 1, 1, 1, 0, 1, 1, 0, 1, 0, 1, 1, 0, 1, 1, 1, 0, 0, 1, 1, …
    ## $ height    <dbl> 65.0, 62.0, 65.0, 62.0, 62.0, 61.8, 60.0, 69.0, 65.0, 71.0, …
    ## $ weight    <dbl> 233, 110, 137, 112, 127, 141, 124, 152, 131, 197, 134, 144, …
    ## $ bpsys     <dbl> 148, 110, 144, 120, 145, 107, 112, 134, 122, 120, 150, 126, …
    ## $ bpdias    <dbl> 100, 75, 60, 60, 61, 65, 70, 74, 60, 70, 85, 78, 60, 72, 80,…
    ## $ hrate     <dbl> 72, 60, 64, 72, 58, 83, 76, 70, 60, 76, 60, 60, 76, 60, 68, …
    ## $ cdrglob   <dbl> 0.5, 0.0, 0.0, 0.0, 0.5, 0.0, 0.0, 0.5, 0.0, 1.0, 0.0, 0.0, …
    ## $ naccgds   <dbl> 5, 1, 0, 0, 4, 1, 2, 0, 0, 5, 0, 1, 0, 0, 0, 6, 3, 1, 3, 4, …
    ## $ delsev    <dbl> 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, …
    ## $ hallsev   <dbl> 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, …
    ## $ agitsev   <dbl> 0, 0, 0, 0, 0, 0, 0, 0, 1, 0, 0, 2, 0, 0, 0, 1, 0, 0, 0, 0, …
    ## $ depdsev   <dbl> 2, 1, 0, 0, 0, 0, 0, 0, 0, 1, 0, 2, 0, 0, 0, 3, 0, 0, 0, 0, …
    ## $ anxsev    <dbl> 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1, 0, 0, 0, 0, 0, 0, 2, 0, …
    ## $ elatsev   <dbl> 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, …
    ## $ apasev    <dbl> 0, 0, 0, 0, 0, 0, 0, 0, 0, 3, 0, 1, 0, 0, 0, 2, 1, 0, 0, 0, …
    ## $ disnsev   <dbl> 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1, 0, 0, 0, 0, …
    ## $ irrsev    <dbl> 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 2, 0, 0, 0, 2, 0, 0, 0, 0, …
    ## $ motsev    <dbl> 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, …
    ## $ nitesev   <dbl> 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1, 0, 0, 0, 0, 0, 0, 0, 0, …
    ## $ appsev    <dbl> 0, 0, 0, 0, 3, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, …
    ## $ bills     <dbl> 0, 0, 0, 0, 0, 0, 0, 0, 0, 2, 0, 0, 0, 0, 0, 0, 8, 1, 3, 2, …
    ## $ taxes     <dbl> 0, 0, 0, 0, 0, 0, 0, 0, 0, 2, 0, 0, 0, 0, 0, 1, 8, 2, 3, 3, …
    ## $ shopping  <dbl> 0, 0, 0, 0, 1, 0, 0, 0, 0, 1, 0, 0, 0, 0, 0, 0, 1, 0, 2, 1, …
    ## $ games     <dbl> 0, 0, 0, 0, 0, 0, 0, 0, 0, 8, 0, 0, 8, 0, 0, 8, 3, 0, 1, 0, …
    ## $ stove     <dbl> 0, 0, 0, 0, 0, 0, 0, 0, 0, 2, 0, 0, 0, 0, 0, 1, 0, 0, 0, 0, …
    ## $ mealprep  <dbl> 0, 0, 0, 0, 0, 0, 0, 0, 0, 1, 0, 0, 8, 0, 0, 1, 3, 8, 0, 0, …
    ## $ events    <dbl> 0, 0, 0, 0, 0, 0, 0, 0, 0, 1, 0, 0, 0, 0, 0, 0, 3, 0, 0, 2, …
    ## $ payattn   <dbl> 0, 0, 0, 0, 0, 0, 0, 0, 0, 1, 0, 0, 0, 0, 0, 1, 2, 1, 1, 1, …
    ## $ remdates  <dbl> 1, 0, 0, 0, 0, 0, 0, 0, 0, 2, 0, 0, 0, 0, 0, 0, 3, 0, 1, 2, …
    ## $ travel    <dbl> 0, 0, 0, 0, 0, 0, 0, 0, 0, 2, 0, 0, 0, 0, 0, 0, 3, 0, 3, 1, …
    ## $ naccmmse  <dbl> 30, 29, 30, 30, 27, 30, 30, 26, 29, 28, 30, 30, 29, 30, 29, …
    ## $ memunits  <dbl> 8, 17, 19, 11, 6, 16, 11, 6, 4, 3, 14, 9, 13, 17, 14, 12, 9,…
    ## $ digif     <dbl> 7, 11, 7, 6, 8, 7, 8, 9, 4, 7, 12, 9, 6, 10, 7, 6, 1, 8, 5, …
    ## $ animals   <dbl> 17, 25, 19, 23, 19, 14, 28, 14, 14, 16, 16, 21, 11, 14, 21, …
    ## $ traila    <dbl> 49, 16, 38, 54, 40, 44, 31, 69, 53, 34, 46, 27, 22, 38, 38, …
    ## $ trailb    <dbl> 130, 47, 83, 100, 67, 100, 55, 168, 123, 90, 118, 72, 47, 85…
    ## $ naccicv   <dbl> 1389.520, 1366.945, 1367.420, 1359.850, 1367.420, 1240.390, …
    ## $ csfvol    <dbl> 381.840, 366.622, 343.176, 332.880, 390.415, 345.600, 310.43…
    ## $ lhippo    <dbl> 2.2900, 3.2606, 2.6990, 3.0600, 2.9342, 3.2100, 3.6800, 1.73…
    ## $ rhippo    <dbl> 2.9200, 3.3321, 2.5028, 3.0000, 3.2890, 3.0600, 3.8200, 2.30…
    ## $ frcort    <dbl> 160.570, 187.874, 163.214, 165.120, 149.138, 140.220, 195.24…
    ## $ lparcort  <dbl> 46.7100, 43.1023, 40.1172, 46.0700, 40.2664, 42.9700, 48.740…
    ## $ rparcort  <dbl> 47.7300, 43.8414, 38.2377, 46.3700, 42.1025, 43.1300, 48.240…
    ## $ ltempcor  <dbl> 57.9700, 60.3437, 58.8357, 54.2100, 57.3215, 55.2600, 66.770…
    ## $ rtempcor  <dbl> 58.5800, 58.7091, 51.5753, 56.1600, 54.4138, 51.6100, 60.530…
    ## $ lcac      <dbl> 3.3200, 3.7060, 3.2748, 2.6300, 3.8628, 2.2600, 2.7800, 2.98…
    ## $ rcac      <dbl> 1.9800, 2.1906, 1.7054, 1.4400, 1.5277, 1.9300, 1.8600, 1.36…
    ## $ lent      <dbl> 3.2000, 3.6755, 3.6207, 4.3300, 4.2328, 3.8200, 4.5000, 2.73…
    ## $ rent      <dbl> 3.7300, 4.6463, 2.5787, 4.1000, 4.4572, 3.4900, 4.3700, 2.58…
    ## $ lparhip   <dbl> 3.5800, 3.5534, 3.7515, 3.6000, 3.7079, 4.0700, 5.1100, 3.63…
    ## $ rparhip   <dbl> 3.6800, 4.1952, 3.6703, 3.9200, 3.4988, 4.0100, 5.1300, 3.12…
    ## $ lposcin   <dbl> 3.7500, 3.9091, 3.8686, 3.4500, 3.1321, 3.4500, 4.3700, 4.38…
    ## $ rposcin   <dbl> 3.4400, 4.2362, 3.7062, 3.5300, 2.9051, 2.9200, 4.1800, 3.85…

<center>

Objective 2
</center>

No, because all the scores from the behavioral survey data use a scale
to score each variable that can be categorized; is not continuous so
they would be stored as a fct data type. Furthermore diagnosis should
also be fct with only 3 categories used by the study.

The MRI scores on the other hand are stored correctly as dbl, being a
continuous variable that may cannot be categorized easily.

<center>

Objective 3
</center>

Yes, because the cortical gray matter volumes are correctly stored as
dbl.

The variables diagnosis, gender, age, and education are incorrectly
stored as they should be fct. (pick one)

**3. Summarize each variable individually. If the variable is
categorical then use a relative frequency distribution. If the variable
is numerical then find the mean, sd, and five-number summary. Write a
sentence describing findings for each.**

``` r
tabyl(alz, female) 
```

    ##  female    n   percent
    ##       0 1151 0.4262963
    ##       1 1549 0.5737037

``` r
# Most of the participants are females with a frequency close to 58%
tabyl(alz, age) 
```

    ##  age   n      percent
    ##   21   4 0.0014814815
    ##   22   3 0.0011111111
    ##   23   1 0.0003703704
    ##   24   1 0.0003703704
    ##   25   3 0.0011111111
    ##   26   3 0.0011111111
    ##   27   2 0.0007407407
    ##   28   4 0.0014814815
    ##   29   3 0.0011111111
    ##   30   3 0.0011111111
    ##   31   3 0.0011111111
    ##   35   2 0.0007407407
    ##   36   1 0.0003703704
    ##   37   5 0.0018518519
    ##   38   1 0.0003703704
    ##   39   2 0.0007407407
    ##   40   5 0.0018518519
    ##   41   2 0.0007407407
    ##   42   5 0.0018518519
    ##   43   7 0.0025925926
    ##   44   4 0.0014814815
    ##   45  12 0.0044444444
    ##   46   8 0.0029629630
    ##   47  18 0.0066666667
    ##   48  14 0.0051851852
    ##   49  15 0.0055555556
    ##   50  18 0.0066666667
    ##   51  19 0.0070370370
    ##   52  18 0.0066666667
    ##   53  31 0.0114814815
    ##   54  25 0.0092592593
    ##   55  30 0.0111111111
    ##   56  53 0.0196296296
    ##   57  40 0.0148148148
    ##   58  46 0.0170370370
    ##   59  42 0.0155555556
    ##   60  59 0.0218518519
    ##   61  51 0.0188888889
    ##   62  43 0.0159259259
    ##   63  62 0.0229629630
    ##   64  83 0.0307407407
    ##   65  80 0.0296296296
    ##   66  70 0.0259259259
    ##   67  82 0.0303703704
    ##   68 101 0.0374074074
    ##   69  86 0.0318518519
    ##   70  96 0.0355555556
    ##   71  61 0.0225925926
    ##   72 118 0.0437037037
    ##   73  96 0.0355555556
    ##   74 112 0.0414814815
    ##   75 108 0.0400000000
    ##   76  89 0.0329629630
    ##   77 108 0.0400000000
    ##   78  90 0.0333333333
    ##   79  87 0.0322222222
    ##   80  80 0.0296296296
    ##   81  99 0.0366666667
    ##   82  60 0.0222222222
    ##   83  61 0.0225925926
    ##   84  61 0.0225925926
    ##   85  48 0.0177777778
    ##   86  40 0.0148148148
    ##   87  33 0.0122222222
    ##   88  32 0.0118518519
    ##   89  12 0.0044444444
    ##   90   8 0.0029629630
    ##   91   8 0.0029629630
    ##   92   8 0.0029629630
    ##   93   5 0.0018518519
    ##   94   5 0.0018518519
    ##   95   2 0.0007407407
    ##   96   2 0.0007407407
    ##  100   1 0.0003703704

``` r
# Most participants fell into the or close to the senior citizen age range
tabyl(alz, educ) 
```

    ##  educ   n      percent
    ##     0   7 0.0025925926
    ##     1   2 0.0007407407
    ##     2   8 0.0029629630
    ##     3   8 0.0029629630
    ##     4  10 0.0037037037
    ##     5  10 0.0037037037
    ##     6  21 0.0077777778
    ##     7  11 0.0040740741
    ##     8  32 0.0118518519
    ##     9  14 0.0051851852
    ##    10  26 0.0096296296
    ##    11  27 0.0100000000
    ##    12 462 0.1711111111
    ##    13 114 0.0422222222
    ##    14 290 0.1074074074
    ##    15  73 0.0270370370
    ##    16 650 0.2407407407
    ##    17  64 0.0237037037
    ##    18 545 0.2018518519
    ##    19  56 0.0207407407
    ##    20 244 0.0903703704
    ##    21  13 0.0048148148
    ##    22   6 0.0022222222
    ##    23   2 0.0007407407
    ##    24   3 0.0011111111
    ##    25   2 0.0007407407

``` r
# The majority of participants had completed high school with a good number of participants also having spent an additional 4-years likely for their bachelor's degrees
tabyl(alz, diagnosis)
```

    ##  diagnosis    n   percent
    ##          0 1534 0.5681481
    ##          1  613 0.2270370
    ##          2  553 0.2048148

``` r
# more than half of the clinical data regarding the final diagnosis of participants had normal cognition
```

``` r
alz |>
  summarize(
    mean   = mean(lparcort, na.rm = TRUE),
    median = median(lparcort, na.rm = TRUE),
    sd     = sd(lparcort, na.rm = TRUE),
    min    = quantile(lparcort, 0,    na.rm = TRUE),
    q25    = quantile(lparcort, 0.25, na.rm = TRUE),
    q50    = quantile(lparcort, 0.50, na.rm = TRUE),
    q75    = quantile(lparcort, 0.75, na.rm = TRUE),
    max    = quantile(lparcort, 1,    na.rm = TRUE)
  )
```

    ## # A tibble: 1 × 8
    ##    mean median    sd   min   q25   q50   q75   max
    ##   <dbl>  <dbl> <dbl> <dbl> <dbl> <dbl> <dbl> <dbl>
    ## 1  46.8   46.7  6.53  3.51  42.5  46.7  51.2  67.5

``` r
# The average amount of gray matter in the right parietal lobe was 47 cc's with an sd of 6 cc's

alz |>
  summarize(
    mean = mean(frcort, na.rm = TRUE),
    median = median(frcort, na.rm = TRUE),
    sd = sd(frcort, na.rm = TRUE),
    min = quantile(frcort, 0, na.rm = TRUE),
    q25 = quantile(frcort, 0.25, na.rm = TRUE),
    q50 = quantile(frcort, 0.50, na.rm = TRUE),
    q75 = quantile(frcort, 0.75, na.rm = TRUE),
    max = quantile(frcort, 1, na.rm = TRUE)
  )
```

    ## # A tibble: 1 × 8
    ##    mean median    sd   min   q25   q50   q75   max
    ##   <dbl>  <dbl> <dbl> <dbl> <dbl> <dbl> <dbl> <dbl>
    ## 1  171.   171.  23.7  94.6  155.  171.  186.  279.

``` r
# The average amount of gray matter in the frontal lobe was 170 cc's with an sd of 23 cc's
```

**4. Explore the variables individually by creating an appropriate graph
for each and color them as desired. Write a couple of sentences for each
graph to describe them and talk about anything that you can conclude
from what you see. Use specific details (values) if possible.**

``` r
ggplot(data = alz, aes(x = age)) + geom_histogram(binwidth = 8, color = "black", fill = "#a4c2f4")
```

![](02-project-summarizing-visualizing-alzheimer_files/figure-gfm/unnamed-chunk-6-1.png)<!-- -->

``` r
# As noted before, most of the participants were much older, falling closer to  the 65-80 age range; skewed right
ggplot(data = alz, aes(x = female)) + geom_bar(color = "black", fill = "#a4c2f4")
```

![](02-project-summarizing-visualizing-alzheimer_files/figure-gfm/unnamed-chunk-6-2.png)<!-- -->

``` r
# A decent amount of participants were females in the study
ggplot(data = alz, aes(x = educ)) + geom_histogram(binwidth = 5, color = "black", fill = "#a4c2f4")
```

![](02-project-summarizing-visualizing-alzheimer_files/figure-gfm/unnamed-chunk-6-3.png)<!-- -->

``` r
# The large majority of participants had a post-secondary education with about 1200 participants having 13-15 years of education

ggplot(data = alz, aes(x = frcort)) + geom_histogram(color = "black", fill = "#a4c2f4")
```

    ## `stat_bin()` using `bins = 30`. Pick better value `binwidth`.

![](02-project-summarizing-visualizing-alzheimer_files/figure-gfm/unnamed-chunk-6-4.png)<!-- -->

``` r
# a very notable outlier in frontal lobe gray matter volume at around 300 cc's for one participant; the median falls close to 140 cc's. The distribution is essentially symmetric, forming a decent bell curve.

ggplot(data = alz, aes(x = rparcort)) + geom_boxplot(color = "black", fill = "#a4c2f4")
```

![](02-project-summarizing-visualizing-alzheimer_files/figure-gfm/unnamed-chunk-6-5.png)<!-- -->

``` r
# a very notable outlier in right cortical lobe gray matter volume at around 10 cc's for one participant; the median falls close to about 48 cc's
```

5.  Resources

**paste any external resources here!**
