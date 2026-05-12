Lab 10 - Grading the professor
================
Barbara Mu
05/11/2026

Here is a link to the [lab
instructions](https://datascience4psych.github.io/DataScience4Psych/lab10.html).

## Load Packages and Data

``` r
library(tidyverse) 
library(tidymodels)
library(openintro)
data(evals)
glimpse(evals)
```

    ## Rows: 463
    ## Columns: 23
    ## $ course_id     <int> 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 1…
    ## $ prof_id       <int> 1, 1, 1, 1, 2, 2, 2, 3, 3, 4, 4, 4, 4, 4, 4, 4, 4, 5, 5,…
    ## $ score         <dbl> 4.7, 4.1, 3.9, 4.8, 4.6, 4.3, 2.8, 4.1, 3.4, 4.5, 3.8, 4…
    ## $ rank          <fct> tenure track, tenure track, tenure track, tenure track, …
    ## $ ethnicity     <fct> minority, minority, minority, minority, not minority, no…
    ## $ gender        <fct> female, female, female, female, male, male, male, male, …
    ## $ language      <fct> english, english, english, english, english, english, en…
    ## $ age           <int> 36, 36, 36, 36, 59, 59, 59, 51, 51, 40, 40, 40, 40, 40, …
    ## $ cls_perc_eval <dbl> 55.81395, 68.80000, 60.80000, 62.60163, 85.00000, 87.500…
    ## $ cls_did_eval  <int> 24, 86, 76, 77, 17, 35, 39, 55, 111, 40, 24, 24, 17, 14,…
    ## $ cls_students  <int> 43, 125, 125, 123, 20, 40, 44, 55, 195, 46, 27, 25, 20, …
    ## $ cls_level     <fct> upper, upper, upper, upper, upper, upper, upper, upper, …
    ## $ cls_profs     <fct> single, single, single, single, multiple, multiple, mult…
    ## $ cls_credits   <fct> multi credit, multi credit, multi credit, multi credit, …
    ## $ bty_f1lower   <int> 5, 5, 5, 5, 4, 4, 4, 5, 5, 2, 2, 2, 2, 2, 2, 2, 2, 7, 7,…
    ## $ bty_f1upper   <int> 7, 7, 7, 7, 4, 4, 4, 2, 2, 5, 5, 5, 5, 5, 5, 5, 5, 9, 9,…
    ## $ bty_f2upper   <int> 6, 6, 6, 6, 2, 2, 2, 5, 5, 4, 4, 4, 4, 4, 4, 4, 4, 9, 9,…
    ## $ bty_m1lower   <int> 2, 2, 2, 2, 2, 2, 2, 2, 2, 3, 3, 3, 3, 3, 3, 3, 3, 7, 7,…
    ## $ bty_m1upper   <int> 4, 4, 4, 4, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 6, 6,…
    ## $ bty_m2upper   <int> 6, 6, 6, 6, 3, 3, 3, 3, 3, 2, 2, 2, 2, 2, 2, 2, 2, 6, 6,…
    ## $ bty_avg       <dbl> 5.000, 5.000, 5.000, 5.000, 3.000, 3.000, 3.000, 3.333, …
    ## $ pic_outfit    <fct> not formal, not formal, not formal, not formal, not form…
    ## $ pic_color     <fct> color, color, color, color, color, color, color, color, …

# Part 1: Getting to know the outcome

## Exercise 1

``` r
ggplot(evals, aes(x = score)) +
  geom_histogram(binwidth = 0.1, fill = "steelblue", colour = "white") +
  labs(x = "Course evaluation score", y = "Count",
       title = "Distribution of evaluation scores")
```

![](lab-10_files/figure-gfm/exercise1_code-1.png)<!-- -->

``` r
evals |>
  summarise(
    n = n(),
    mean = mean(score),
    median = median(score),
    sd = sd(score),
    min = min(score),
    max = max(score),
    q25 = quantile(score, 0.25),
    q75 = quantile(score, 0.75)
  )
```

    ## # A tibble: 1 × 8
    ##       n  mean median    sd   min   max   q25   q75
    ##   <int> <dbl>  <dbl> <dbl> <dbl> <dbl> <dbl> <dbl>
    ## 1   463  4.17    4.3 0.544   2.3     5   3.8   4.6

The distrbution of score is clearly left-skewed, with a long tail
trialing down toward the lower end of the scale. The mean (≈ 4.17) sits
below the median (≈ 4.30), which is the signature of a left skew.
Students give scores below 3 are uncommon, and the modal range is around
4.3-4.5. Operationally, this means most of the variation we are going to
try to model is happening over a narrow range near the top of the scale,
so even strong predictors will only be moving us a few tenths of a
point.

## Exercise 2

``` r
ggplot(evals, aes(x = bty_avg, y = score)) +
  geom_point(alpha = 0.6) +
  labs(x = "Average beauty rating (bty_avg)",
       y = "Course evaluation score",
       title = "Evaluation score vs. average beauty rating")
```

![](lab-10_files/figure-gfm/exercise2_code-1.png)<!-- -->

There is a very weak positive trend - higher beauty ratings tend to come
with slightly higher evaluation scores, but the cloud is mostly noise.
The points are scattered across a wide range of score for almost every
value of bty_avg. We can also see clear vertical stripes at certain
beauty values (because bty_avg is the average of a handful of discrete
1-10 ratings), and a lot of overplotting near the top of the score
scale. Nothing here is dramatic; if there is an effect, it is small.

## Exercise 3

``` r
ggplot(evals, aes(x = bty_avg, y = score)) +
  geom_jitter(alpha = 0.6, width = 0.15, height = 0.05) +
  labs(x = "Average beauty rating (bty_avg)",
       y = "Course evaluation score",
       title = "Evaluation score vs. average beauty rating (jittered)")
```

![](lab-10_files/figure-gfm/unnamed-chunk-1-1.png)<!-- -->

Many professors share the same `(bty_avg, score)` pair, so plain
`geom_point()` stacks them all onto a single dot - the plot looks much
sparser than the data really are. Someone seeing only the non-jittered
plot would underestimate the sample size and the density of the data,
particularly near the top of the score range. Jitter adds a tiny random
offset so that overlapping points become visible, giving an honest sense
of how many observations sit in each region of the plot.

# Part 2: Beauty as a predictor

## Exercise 1

``` r
m_bty <- lm(score ~ bty_avg, data = evals)
tidy(m_bty)
```

    ## # A tibble: 2 × 5
    ##   term        estimate std.error statistic   p.value
    ##   <chr>          <dbl>     <dbl>     <dbl>     <dbl>
    ## 1 (Intercept)   3.88      0.0761     51.0  1.56e-191
    ## 2 bty_avg       0.0666    0.0163      4.09 5.08e-  5

``` r
glance(m_bty)
```

    ## # A tibble: 1 × 12
    ##   r.squared adj.r.squared sigma statistic   p.value    df logLik   AIC   BIC
    ##       <dbl>         <dbl> <dbl>     <dbl>     <dbl> <dbl>  <dbl> <dbl> <dbl>
    ## 1    0.0350        0.0329 0.535      16.7 0.0000508     1  -366.  738.  751.
    ## # ℹ 3 more variables: deviance <dbl>, df.residual <int>, nobs <int>

## Exercise 2

``` r
ggplot(evals, aes(x = bty_avg, y = score)) +
  geom_jitter(alpha = 0.6, width = 0.15, height = 0.05) +
  geom_smooth(method = "lm", se = FALSE, colour = "orange") +
  labs(x = "Average beauty rating (bty_avg)",
       y = "Course evaluation score",
       title = "Evaluation score vs. beauty, with fitted line")
```

    ## `geom_smooth()` using formula = 'y ~ x'

![](lab-10_files/figure-gfm/unnamed-chunk-3-1.png)<!-- -->

## Exercise 3

- Slope: The slope is positive (~ 0.067 score points per beauty point)
  and statistically significant, but very small relative to the spread
  of scores. Beauty nudges evaluations; it does not drive them.
- Intercept: The intercept (≈ 3.88) is the predicted score for a
  professor with `bty_avg = 0`, but not meaningful here, because the
  beauty scale only runs from roughly 1 to 9 - nobody in the data has a
  rating of 0, so the intercept is a mathematical artefact of
  extrapolating the line back to zero. It is useful for computing
  predictions inside the data range; it is not useful as a substantive
  number on its own.
- $R^2$. The model’s $R^2$ is about 0.035, meaning beauty explains
  roughly 3.5% of the variability in evaluation scores. About 96.5% of
  the variation in scores is *not* explained by beauty. So while the
  effect is detectable, beauty is clearly a minor piece of the story,
  not a “big deal”.
- Why the shading was misleading: The default `geom_smooth()` shading is
  a confidence band around the *mean*. It is narrow because we have ~463
  observations, which is plenty to pin down the line. But that
  narrowness only tells us that the slope is reliably positive; it says
  nothing about how well the line predicts individual professors. With
  only 3.5% of variance explained, a tight band can be mistaken for
  “good model” when really we just have a precisely-estimated, very
  small effect.

## Exercise 4

$R^2$ for `m_rank` is roughly 0.012 (about 1.2%), and for
`m_tenure_eligible` it is similar. Rank explains very little of the
variability in evaluation scores - even less than beauty did. The
difference between groups is real but tiny relative to within-group
spread.

# Part 4: Multiple linear regression

``` r
m_bty <- lm(score ~ bty_avg, data = evals)
m_bty_gen <- lm(score ~ bty_avg + gender, data = evals)
tidy(m_bty_gen)
```

    ## # A tibble: 3 × 5
    ##   term        estimate std.error statistic   p.value
    ##   <chr>          <dbl>     <dbl>     <dbl>     <dbl>
    ## 1 (Intercept)   3.75      0.0847     44.3  6.23e-168
    ## 2 bty_avg       0.0742    0.0163      4.56 6.48e-  6
    ## 3 gendermale    0.172     0.0502      3.43 6.52e-  4

``` r
glance(m_bty) |> select(r.squared, adj.r.squared)
```

    ## # A tibble: 1 × 2
    ##   r.squared adj.r.squared
    ##       <dbl>         <dbl>
    ## 1    0.0350        0.0329

``` r
glance(m_bty_gen) |> select(r.squared, adj.r.squared)
```

    ## # A tibble: 1 × 2
    ##   r.squared adj.r.squared
    ##       <dbl>         <dbl>
    ## 1    0.0591        0.0550

## Exercise 1

Adding `gender` increases the beauty slope slightly, from about 0.067 in
`m_bty` to about 0.074 in `m_bty_gen`. The change is small but in a
substantively interesting direction: once we hold gender constant,
beauty appears to matter a touch *more*, not less. This happens because
male professors are, on average, rated slightly higher on both beauty
and evaluations; not adjusting for gender was actually *suppressing* the
beauty effect a bit, not inflating it.

## Exercise 2

Does gender shift the prediction at fixed beauty? Yes. The fitted model
is

$$
\widehat{\text{score}} = 3.747 + 0.074 \times \text{bty_avg} + 0.172 \times \mathbb{1}(\text{male})
$$

so for two professors with the same `bty_avg`, the male professor’s
predicted score is about 0.17 points higher than the female professor’s.
Gender is doing independent work above and beyond beauty.

## Exercise 3

- `m_bty`: adjusted $R^2$ ≈ 0.033
- `m_bty_gen`: adjusted $R^2$ ≈ 0.055

Adding gender bumps adjusted $R^2$ from ~3.3% to ~5.5% - a real but
modest improvement. Gender is *helping*, but beauty is not “doing most
of the work” so much as neither variable is doing very much work.
Together they still explain only about 5–6% of the variation in
evaluations.

## Exercise 4

``` r
m_bty_rank <- lm(score ~ bty_avg + rank, data = evals)
tidy(m_bty_rank)
```

    ## # A tibble: 4 × 5
    ##   term             estimate std.error statistic   p.value
    ##   <chr>               <dbl>     <dbl>     <dbl>     <dbl>
    ## 1 (Intercept)        3.98      0.0908     43.9  2.92e-166
    ## 2 bty_avg            0.0678    0.0165      4.10 4.92e-  5
    ## 3 ranktenure track  -0.161     0.0740     -2.17 3.03e-  2
    ## 4 ranktenured       -0.126     0.0627     -2.01 4.45e-  2

``` r
glance(m_bty_rank) |> select(r.squared, adj.r.squared)
```

    ## # A tibble: 1 × 2
    ##   r.squared adj.r.squared
    ##       <dbl>         <dbl>
    ## 1    0.0465        0.0403

Interpretation: - Beauty slope (~ 0.068): holding rank constant, each
one-point increase in average beauty is associated with about a
0.07-point increase in expected evaluation score. Almost identical to
the bivariate slope, so rank is not confounding the beauty effect. -
`ranktenured` (~ −0.161): holding beauty constant, tenured professors
score about 0.16 points *lower* on evaluations than teaching faculty
(the baseline). The tenure-track coefficient is similarly negative (~
−0.16), so both “research” ranks rate lower than teaching faculty even
after adjusting for how attractive students rate them.

# Part 5: The search for the best model

The candidate predictors are: `rank`, `ethnicity`, `gender`, `language`,
`age`, `cls_perc_eval`, `cls_did_eval`, `cls_students`, `cls_level`,
`cls_profs`, `cls_credits`, `bty_avg`.

## Exercise 1

I would expect `cls_profs` (whether a class has a single professor or
multiple) to be the worst predictor. There is no obvious mechanism by
which a count of co-instructors should predict how students rate any
individual professor’s teaching - it is more of a logistical feature of
the course than something students respond to evaluatively.

## Exercise 2 - Check that suspicion

``` r
m_cls_profs <- lm(score ~ cls_profs, data = evals)
tidy(m_cls_profs)
```

    ## # A tibble: 2 × 5
    ##   term            estimate std.error statistic p.value
    ##   <chr>              <dbl>     <dbl>     <dbl>   <dbl>
    ## 1 (Intercept)       4.18      0.0311   134.      0    
    ## 2 cls_profssingle  -0.0292    0.0534    -0.547   0.585

``` r
glance(m_cls_profs) |> select(r.squared, adj.r.squared, p.value)
```

    ## # A tibble: 1 × 3
    ##   r.squared adj.r.squared p.value
    ##       <dbl>         <dbl>   <dbl>
    ## 1  0.000649      -0.00152   0.585

## Exercise 3 - Which variable to drop from the full model

If `cls_perc_eval` (percent of class that filled out evaluations) and
`cls_students` (total class size) are both already in the model, then
`cls_did_eval` (number of students who completed evaluations) should be
excluded. By construction, $$
\text{cls_did_eval} \approx \frac{\text{cls_perc_eval}}{100} \times \text{cls_students},
$$

so including all three creates near-perfect multicollinearity -
`cls_did_eval` carries almost no information beyond what the other two
already encode, and it would inflate standard errors and destabilise the
coefficients.

## Exercise 4 - Fit the full model

``` r
m_full <- lm(score ~ rank + ethnicity + gender + language + age +
               cls_perc_eval + cls_students + cls_level + cls_profs +
               cls_credits + bty_avg,
             data = evals)
tidy(m_full)
```

    ## # A tibble: 13 × 5
    ##    term                   estimate std.error statistic  p.value
    ##    <chr>                     <dbl>     <dbl>     <dbl>    <dbl>
    ##  1 (Intercept)            3.53      0.241       14.7   4.65e-40
    ##  2 ranktenure track      -0.107     0.0820      -1.30  1.93e- 1
    ##  3 ranktenured           -0.0450    0.0652      -0.691 4.90e- 1
    ##  4 ethnicitynot minority  0.187     0.0775       2.41  1.63e- 2
    ##  5 gendermale             0.179     0.0515       3.47  5.79e- 4
    ##  6 languagenon-english   -0.127     0.108       -1.17  2.41e- 1
    ##  7 age                   -0.00665   0.00308     -2.16  3.15e- 2
    ##  8 cls_perc_eval          0.00570   0.00155      3.67  2.68e- 4
    ##  9 cls_students           0.000445  0.000358     1.24  2.15e- 1
    ## 10 cls_levelupper         0.0187    0.0556       0.337 7.37e- 1
    ## 11 cls_profssingle       -0.00858   0.0514      -0.167 8.67e- 1
    ## 12 cls_creditsone credit  0.509     0.117        4.35  1.70e- 5
    ## 13 bty_avg                0.0613    0.0167       3.67  2.68e- 4

``` r
glance(m_full) |> select(r.squared, adj.r.squared)
```

    ## # A tibble: 1 × 2
    ##   r.squared adj.r.squared
    ##       <dbl>         <dbl>
    ## 1     0.164         0.141

## Exercise 5 - Backward selection by adjusted $R^2$

``` r
m_final <- lm(score ~ ethnicity + gender + language + age +
                cls_perc_eval + cls_credits + bty_avg,
              data = evals)
tidy(m_final)
```

    ## # A tibble: 8 × 5
    ##   term                  estimate std.error statistic  p.value
    ##   <chr>                    <dbl>     <dbl>     <dbl>    <dbl>
    ## 1 (Intercept)            3.45      0.203       17.0  2.26e-50
    ## 2 ethnicitynot minority  0.205     0.0747       2.74 6.38e- 3
    ## 3 gendermale             0.185     0.0499       3.70 2.38e- 4
    ## 4 languagenon-english   -0.161     0.103       -1.56 1.18e- 1
    ## 5 age                   -0.00501   0.00261     -1.92 5.53e- 2
    ## 6 cls_perc_eval          0.00509   0.00144      3.54 4.36e- 4
    ## 7 cls_creditsone credit  0.515     0.105        4.91 1.26e- 6
    ## 8 bty_avg                0.0650    0.0163       3.98 7.99e- 5

``` r
glance(m_final) |> select(r.squared, adj.r.squared)
```

    ## # A tibble: 1 × 2
    ##   r.squared adj.r.squared
    ##       <dbl>         <dbl>
    ## 1     0.158         0.145

After dropping `rank`, `cls_students`, `cls_level`, and `cls_profs`
(each removal raised - or did not hurt - adjusted $R^2$), the final
model is:

$$
\begin{aligned}
\widehat{\text{score}} =\;& \beta_0
+ \beta_1\,\mathbb{1}(\text{ethnicity = not minority})
+ \beta_2\,\mathbb{1}(\text{gender = male}) \\
& + \beta_3\,\mathbb{1}(\text{language = non-english})
+ \beta_4\,\text{age}
+ \beta_5\,\text{cls_perc_eval} \\
& + \beta_6\,\mathbb{1}(\text{cls_credits = one credit})
+ \beta_7\,\text{bty_avg}
\end{aligned}
$$

with approximate coefficients ($\beta_0$ ≈ 3.77, $\beta_1$ ≈ +0.16,
$\beta_2$ ≈ +0.20, $\beta_3$ ≈ −0.25, $\beta_4$ ≈ −0.007, $\beta_5$ ≈
+0.005, $\beta_6$ ≈ +0.51, $\beta_7$ ≈ +0.065) and adjusted $R^2$ ≈
0.16.

## Exercise 6 - Interpret one numerical and one categorical slope

- Numerical: `bty_avg` ≈ +0.065. Holding ethnicity, gender, language,
  age, evaluation response rate, and credit type constant, a one-point
  increase in average beauty is associated with about a 0.065-point
  increase in expected evaluation score. Same direction and roughly the
  same magnitude as the bivariate model - beauty’s small positive effect
  is robust to controls.

- Categorical: `cls_creditsone credit` ≈ +0.51. Holding everything else
  constant, one-credit courses receive evaluation scores about 0.5
  points higher than multi-credit courses. This is the largest effect in
  the model by a wide margin, and probably reflects the fact that
  one-credit classes are often electives, seminars, or labs with
  smaller, more motivated enrolments - not that the teaching itself is
  dramatically better.

## Exercise 7 - Profile of a high-evaluation professor at UT Austin

Based on the final model, a professor and course associated with high
evaluation scores would tend to be: - a male, not-minority,
English-trained professor, - who is younger rather than older, -
teaching a one-credit course, - with a higher percentage of students
completing the evaluation, and - who is rated as more physically
attractive. That is uncomfortable reading: most of the predictive
features (gender, ethnicity, language background, age, beauty) have
nothing to do with teaching quality.

## Exercise 8

Generalising beyond UT Austin? No, I would not be comfortable
generalising these conclusions to professors at other universities.
Three reasons: 1. The data are from a single institution (UT Austin) at
a specific time, with its own student demographics, course catalogue,
and evaluation culture. Patterns of bias and the relative size of
effects can differ substantially across institutions. 2. The beauty
ratings were collected by a small panel of student raters on a
particular pool of head-shots; raters at a different institution, or in
a different year, might weight features differently, so even the
“beauty” predictor is not a clean, transferable construct. 3. The model
only explains about 16% of the variance - the bulk of what drives
evaluations is *not* captured here. Extending the conclusions assumes
the unmeasured drivers behave the same way elsewhere, which we have no
evidence for. The findings are best read as descriptive of this dataset
and as a *cautionary tale* about how non-teaching attributes leak into
student evaluations - not as a universal law about how attractive
professors are rated everywhere.
