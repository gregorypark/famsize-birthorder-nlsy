ols_specs
================

``` r
library(tidyverse)
library(fixest)
library(modelsummary)

analysis <- read_rds("../birthorder_wages/analysis.rds") |>
  mutate(sex = if_else(female == 1, "women", "men"),
         mom_age_cat = cut(mom_age_birth, c(13, 19, 24, 29, 34, 50),
                           labels = c("<20", "20-24", "25-29", "30-34", "35+")),
         mom_age_cat = fct_na_value_to_level(mom_age_cat, "missing"))
```

All run separately by sex, weighted with the custom weights, SEs
clustered by family. Missing mother’s age gets its own category.
Firstborns are the omitted birth order; only children are firstborns
picked up by `only_child`.

Dropping anyone missing a control loses about 20% of the sample (mostly
father’s education, which is usually missing when there’s no father in
the home). That subsample isn’t random, and the custom weights are built
for the full analysis sample. So instead, missing values are set to 0
and each gets a `_miss` dummy. Every regression then runs on the full
analysis sample.

``` r
m <- analysis |>
  mutate(across(c(afqt, mom_educ, dad_educ, parent_profmgr, home_learning), list(miss = ~ as.integer(is.na(.x)))),
         across(c(afqt, mom_educ, dad_educ, parent_profmgr, home_learning), ~ replace_na(.x, 0)))

setFixest_fml(..bg = ~ race + mom_educ + dad_educ + parent_profmgr + home_learning +
                mom_educ_miss + dad_educ_miss + parent_profmgr_miss + home_learning_miss,
              ..med = ~ afqt + educ + afqt_miss)
```

Table helpers. `by_sex` names each split model “spec men” / “spec
women”; `reg_table` prints coefficients with clustered SEs in
parentheses. \* p \< 0.1, \*\* p \< 0.05, \*\*\* p \< 0.01. `bg_omit`
hides the background controls.

``` r
by_sex <- function(...) {
  imap(list(...), \(m, nm) set_names(as.list(m), paste(nm, c("men", "women")))) |>
    list_flatten(name_spec = "{inner}")
}

reg_table <- function(models, ...) {
  modelsummary(models, output = "data.frame", stars = c("*" = .1, "**" = .05, "***" = .01), fmt = 3,
               gof_map = c("nobs", "r.squared"),
               coef_rename = \(x) str_replace(x, "::", " = "), ...) |>
    mutate(term = if_else(statistic == "std.error", "", term)) |>
    select(-part, -statistic) |>
    knitr::kable()
}

bg_omit <- "race|educ_|_miss|mom_educ|dad_educ|profmgr|home_learning"
```

## Spec 1: Family size

``` r
s1 <- feols(ln_wage ~ fam_size + only_child | byear + mom_age_cat, m,
            split = ~sex, weights = ~wt, cluster = ~fam_id)
reg_table(by_sex(`1` = s1))
```

| term       | 1 men        | 1 women      |
|:-----------|:-------------|:-------------|
| fam_size   | -0.047\*\*\* | -0.037\*\*\* |
|            | (0.004)      | (0.005)      |
| only_child | -0.138\*\*\* | -0.081       |
|            | (0.053)      | (0.054)      |
| Num.Obs.   | 3768         | 3727         |
| R2         | 0.063        | 0.052        |

## Spec 2: Background controls, without and with birth order

``` r
s2a <- feols(ln_wage ~ fam_size + only_child + ..bg | byear + mom_age_cat, m,
             split = ~sex, weights = ~wt, cluster = ~fam_id)
s2b <- feols(ln_wage ~ i(bo, ref = "1") + fam_size + only_child + ..bg | byear + mom_age_cat, m,
             split = ~sex, weights = ~wt, cluster = ~fam_id)
reg_table(by_sex(`1` = s1, `2a` = s2a, `2b` = s2b), coef_omit = bg_omit)
```

| term | 1 men | 1 women | 2a men | 2a women | 2b men | 2b women |
|:---|:---|:---|:---|:---|:---|:---|
| fam_size | -0.047\*\*\* | -0.037\*\*\* | -0.014\*\*\* | -0.014\*\*\* | -0.015\*\*\* | -0.008 |
|  | (0.004) | (0.005) | (0.004) | (0.005) | (0.005) | (0.006) |
| only_child | -0.138\*\*\* | -0.081 | -0.036 | -0.010 | -0.044 | -0.035 |
|  | (0.053) | (0.054) | (0.049) | (0.051) | (0.051) | (0.054) |
| bo = 2 |  |  |  |  | -0.026 | -0.027 |
|  |  |  |  |  | (0.026) | (0.028) |
| bo = 3 |  |  |  |  | -0.014 | -0.069\*\* |
|  |  |  |  |  | (0.029) | (0.033) |
| bo = 4 |  |  |  |  | 0.041 | -0.092\*\* |
|  |  |  |  |  | (0.033) | (0.036) |
| bo = 5+ |  |  |  |  | -0.022 | -0.071 |
|  |  |  |  |  | (0.039) | (0.044) |
| Num.Obs. | 3768 | 3727 | 3768 | 3727 | 3768 | 3727 |
| R2 | 0.063 | 0.052 | 0.188 | 0.147 | 0.190 | 0.150 |

Background controls, for reference:

``` r
reg_table(by_sex(`2a` = s2a, `2b` = s2b))
```

| term                | 2a men       | 2a women     | 2b men       | 2b women    |
|:--------------------|:-------------|:-------------|:-------------|:------------|
| fam_size            | -0.014\*\*\* | -0.014\*\*\* | -0.015\*\*\* | -0.008      |
|                     | (0.004)      | (0.005)      | (0.005)      | (0.006)     |
| only_child          | -0.036       | -0.010       | -0.044       | -0.035      |
|                     | (0.049)      | (0.051)      | (0.051)      | (0.054)     |
| racehispanic        | 0.027        | 0.186\*\*\*  | 0.028        | 0.177\*\*\* |
|                     | (0.027)      | (0.026)      | (0.027)      | (0.026)     |
| raceblack           | -0.169\*\*\* | 0.016        | -0.169\*\*\* | 0.013       |
|                     | (0.020)      | (0.020)      | (0.020)      | (0.020)     |
| mom_educ            | 0.016\*\*\*  | 0.024\*\*\*  | 0.016\*\*\*  | 0.023\*\*\* |
|                     | (0.005)      | (0.005)      | (0.005)      | (0.005)     |
| dad_educ            | 0.017\*\*\*  | 0.019\*\*\*  | 0.017\*\*\*  | 0.018\*\*\* |
|                     | (0.004)      | (0.004)      | (0.004)      | (0.003)     |
| parent_profmgr      | 0.103\*\*\*  | 0.091\*\*\*  | 0.103\*\*\*  | 0.092\*\*\* |
|                     | (0.025)      | (0.027)      | (0.025)      | (0.026)     |
| home_learning       | 0.067\*\*\*  | 0.064\*\*\*  | 0.067\*\*\*  | 0.065\*\*\* |
|                     | (0.010)      | (0.011)      | (0.010)      | (0.011)     |
| mom_educ_miss       | 0.089        | 0.210\*\*\*  | 0.095        | 0.205\*\*\* |
|                     | (0.058)      | (0.065)      | (0.058)      | (0.066)     |
| dad_educ_miss       | 0.100\*\*    | 0.149\*\*\*  | 0.098\*\*    | 0.142\*\*\* |
|                     | (0.045)      | (0.045)      | (0.045)      | (0.045)     |
| parent_profmgr_miss | 0.010        | -0.040       | 0.008        | -0.038      |
|                     | (0.036)      | (0.032)      | (0.036)      | (0.032)     |
| home_learning_miss  | 0.031        | -0.005       | 0.027        | 0.001       |
|                     | (0.084)      | (0.073)      | (0.084)      | (0.074)     |
| bo = 2              |              |              | -0.026       | -0.027      |
|                     |              |              | (0.026)      | (0.028)     |
| bo = 3              |              |              | -0.014       | -0.069\*\*  |
|                     |              |              | (0.029)      | (0.033)     |
| bo = 4              |              |              | 0.041        | -0.092\*\*  |
|                     |              |              | (0.033)      | (0.036)     |
| bo = 5+             |              |              | -0.022       | -0.071      |
|                     |              |              | (0.039)      | (0.044)     |
| Num.Obs.            | 3768         | 3727         | 3768         | 3727        |
| R2                  | 0.188        | 0.147        | 0.190        | 0.150       |

### Spec 2 robustness checks

Family size as dummies instead of linear.

``` r
s1_dum <- feols(ln_wage ~ i(fam_size_cat, ref = "1") | byear + mom_age_cat, m,
                split = ~sex, weights = ~wt, cluster = ~fam_id)
s2a_dum <- feols(ln_wage ~ i(fam_size_cat, ref = "1") + ..bg | byear + mom_age_cat, m,
                 split = ~sex, weights = ~wt, cluster = ~fam_id)
s2b_dum <- feols(ln_wage ~ i(bo, ref = "1") + i(fam_size_cat, ref = "1") + ..bg | byear + mom_age_cat, m,
                 split = ~sex, weights = ~wt, cluster = ~fam_id)
reg_table(by_sex(`1 dummies` = s1_dum, `2a dummies` = s2a_dum, `2b dummies` = s2b_dum),
          coef_omit = bg_omit)
```

| term | 1 dummies men | 1 dummies women | 2a dummies men | 2a dummies women | 2b dummies men | 2b dummies women |
|:---|:---|:---|:---|:---|:---|:---|
| fam_size_cat = 2 | 0.105\* | 0.045 | 0.038 | 0.009 | 0.048 | 0.024 |
|  | (0.056) | (0.058) | (0.052) | (0.054) | (0.054) | (0.056) |
| fam_size_cat = 3 | 0.030 | 0.028 | -0.010 | -0.014 | -0.004 | 0.020 |
|  | (0.053) | (0.055) | (0.050) | (0.052) | (0.052) | (0.055) |
| fam_size_cat = 4 | 0.028 | -0.039 | 0.018 | -0.039 | 0.006 | 0.013 |
|  | (0.054) | (0.055) | (0.050) | (0.052) | (0.054) | (0.057) |
| fam_size_cat = 5 | -0.087 | -0.076 | -0.059 | -0.053 | -0.067 | 0.007 |
|  | (0.056) | (0.056) | (0.051) | (0.053) | (0.056) | (0.059) |
| fam_size_cat = 6+ | -0.184\*\*\* | -0.169\*\*\* | -0.060 | -0.085\* | -0.061 | -0.024 |
|  | (0.053) | (0.054) | (0.049) | (0.051) | (0.056) | (0.059) |
| bo = 2 |  |  |  |  | -0.021 | -0.027 |
|  |  |  |  |  | (0.026) | (0.028) |
| bo = 3 |  |  |  |  | 0.004 | -0.070\*\* |
|  |  |  |  |  | (0.030) | (0.034) |
| bo = 4 |  |  |  |  | 0.058 | -0.091\*\* |
|  |  |  |  |  | (0.035) | (0.039) |
| bo = 5+ |  |  |  |  | -0.008 | -0.071 |
|  |  |  |  |  | (0.039) | (0.044) |
| Num.Obs. | 3768 | 3727 | 3768 | 3727 | 3768 | 3727 |
| R2 | 0.061 | 0.051 | 0.189 | 0.148 | 0.191 | 0.150 |

Is linear family size enough? Each spec below is 1, 2a, or 2b with
dummies for family sizes 3, 4, 5, and 6+ added on top of linear family
size and `only_child`. That model nests the linear one: the linear model
is the special case where all four dummies are zero.

The Wald test (family-clustered SEs) asks whether they are jointly zero.
Sizes 1 and 2 need no dummy, since `only_child` and the linear term
already fit them exactly.

``` r
lin_test <- list(
  `1` = ln_wage ~ fam_size + only_child + i(fam_size_cat, ref = c("1", "2")) | byear + mom_age_cat,
  `2a` = ln_wage ~ fam_size + only_child + i(fam_size_cat, ref = c("1", "2")) + ..bg | byear + mom_age_cat,
  `2b` = ln_wage ~ i(bo, ref = "1") + fam_size + only_child + i(fam_size_cat, ref = c("1", "2")) + ..bg |
    byear + mom_age_cat)

lin_res <- imap(lin_test, \(f, spec) {
  map(c(men = "men", women = "women"), \(s) {
    w <- wald(feols(f, filter(m, sex == s), weights = ~wt, cluster = ~fam_id),
              keep = "^fam_size_cat::", print = FALSE)
    tibble(spec = spec, F = w$stat, df = w$df1, p = w$p)
  }) |> bind_rows(.id = "sex")
}) |>
  bind_rows()
knitr::kable(lin_res, digits = 3)
```

| sex   | spec |     F |  df |     p |
|:------|:-----|------:|----:|------:|
| men   | 1    | 1.656 |   4 | 0.157 |
| women | 1    | 0.765 |   4 | 0.548 |
| men   | 2a   | 1.574 |   4 | 0.178 |
| women | 2a   | 0.432 |   4 | 0.786 |
| men   | 2b   | 1.753 |   4 | 0.135 |
| women | 2b   | 0.074 |   4 | 0.990 |

Running 2b without the mother’s age dummies, to see how much they move
the birth order coefficients.

``` r
s2b_nomom <- feols(ln_wage ~ i(bo, ref = "1") + fam_size + only_child + ..bg | byear, m,
                   split = ~sex, weights = ~wt, cluster = ~fam_id)
reg_table(by_sex(`2b` = s2b, `2b no mom age` = s2b_nomom), coef_omit = bg_omit)
```

| term       | 2b men       | 2b women   | 2b no mom age men | 2b no mom age women |
|:-----------|:-------------|:-----------|:------------------|:--------------------|
| bo = 2     | -0.026       | -0.027     | -0.012            | 0.000               |
|            | (0.026)      | (0.028)    | (0.025)           | (0.027)             |
| bo = 3     | -0.014       | -0.069\*\* | 0.011             | -0.017              |
|            | (0.029)      | (0.033)    | (0.027)           | (0.031)             |
| bo = 4     | 0.041        | -0.092\*\* | 0.075\*\*         | -0.027              |
|            | (0.033)      | (0.036)    | (0.030)           | (0.033)             |
| bo = 5+    | -0.022       | -0.071     | 0.028             | 0.029               |
|            | (0.039)      | (0.044)    | (0.035)           | (0.038)             |
| fam_size   | -0.015\*\*\* | -0.008     | -0.017\*\*\*      | -0.012\*\*          |
|            | (0.005)      | (0.006)    | (0.005)           | (0.006)             |
| only_child | -0.044       | -0.035     | -0.035            | -0.005              |
|            | (0.051)      | (0.054)    | (0.051)           | (0.053)             |
| Num.Obs.   | 3768         | 3727       | 3768              | 3727                |
| R2         | 0.190        | 0.150      | 0.186             | 0.139               |

2b on the full sample vs only those with every control and AFQT. If the
coefficients barely move, dropping the missing would not have mattered
much either.

``` r
cc <- filter(m, if_all(ends_with("_miss"), ~ .x == 0))

s2b_cc <- feols(ln_wage ~ i(bo, ref = "1") + fam_size + only_child + ..bg | byear + mom_age_cat, cc,
                split = ~sex, weights = ~wt, cluster = ~fam_id)
reg_table(by_sex(full = s2b, `complete case` = s2b_cc), coef_omit = bg_omit)
```

| term       | full men     | full women | complete case men | complete case women |
|:-----------|:-------------|:-----------|:------------------|:--------------------|
| bo = 2     | -0.026       | -0.027     | -0.032            | -0.024              |
|            | (0.026)      | (0.028)    | (0.029)           | (0.031)             |
| bo = 3     | -0.014       | -0.069\*\* | -0.034            | -0.094\*\*\*        |
|            | (0.029)      | (0.033)    | (0.033)           | (0.036)             |
| bo = 4     | 0.041        | -0.092\*\* | 0.042             | -0.129\*\*\*        |
|            | (0.033)      | (0.036)    | (0.039)           | (0.039)             |
| bo = 5+    | -0.022       | -0.071     | -0.042            | -0.079              |
|            | (0.039)      | (0.044)    | (0.046)           | (0.050)             |
| fam_size   | -0.015\*\*\* | -0.008     | -0.014\*\*        | -0.008              |
|            | (0.005)      | (0.006)    | (0.006)           | (0.007)             |
| only_child | -0.044       | -0.035     | -0.049            | -0.031              |
|            | (0.051)      | (0.054)    | (0.060)           | (0.058)             |
| Num.Obs.   | 3768         | 3727       | 2737              | 2774                |
| R2         | 0.190        | 0.150      | 0.178             | 0.139               |

Robustness (Black et al. Table VI): birth order effects within each
family size, so family size is held fixed exactly. Same controls as 2b.
Family sizes 2-5; 6+ mixes sizes. Family size and `only_child` are
constant within each group, so they drop out.

``` r
sizes <- filter(m, fam_size %in% 2:5)

size_men <- feols(ln_wage ~ i(bo, ref = "1") + ..bg | byear + mom_age_cat, filter(sizes, sex == "men"),
                  split = ~fam_size, weights = ~wt, cluster = ~fam_id)
size_women <- feols(ln_wage ~ i(bo, ref = "1") + ..bg | byear + mom_age_cat, filter(sizes, sex == "women"),
                    split = ~fam_size, weights = ~wt, cluster = ~fam_id)
```

Men:

``` r
reg_table(set_names(as.list(size_men), paste("size", 2:5)), coef_omit = bg_omit)
```

| term     | size 2  | size 3  | size 4  | size 5  |
|:---------|:--------|:--------|:--------|:--------|
| bo = 2   | 0.008   | -0.039  | 0.020   | -0.053  |
|          | (0.047) | (0.050) | (0.057) | (0.076) |
| bo = 3   |         | 0.002   | 0.024   | -0.052  |
|          |         | (0.061) | (0.059) | (0.072) |
| bo = 4   |         |         | 0.086   | -0.032  |
|          |         |         | (0.065) | (0.084) |
| bo = 5+  |         |         |         | 0.062   |
|          |         |         |         | (0.093) |
| Num.Obs. | 482     | 810     | 683     | 488     |
| R2       | 0.218   | 0.147   | 0.215   | 0.243   |

Women:

``` r
reg_table(set_names(as.list(size_women), paste("size", 2:5)), coef_omit = bg_omit)
```

| term     | size 2  | size 3  | size 4  | size 5  |
|:---------|:--------|:--------|:--------|:--------|
| bo = 2   | -0.053  | -0.000  | -0.063  | -0.009  |
|          | (0.054) | (0.054) | (0.064) | (0.098) |
| bo = 3   |         | -0.049  | -0.064  | -0.137  |
|          |         | (0.065) | (0.069) | (0.099) |
| bo = 4   |         |         | -0.090  | -0.070  |
|          |         |         | (0.076) | (0.099) |
| bo = 5+  |         |         |         | -0.094  |
|          |         |         |         | (0.110) |
| Num.Obs. | 481     | 740     | 708     | 539     |
| R2       | 0.200   | 0.122   | 0.105   | 0.221   |

## Omitted variable bias: family size from 2a to 2b

The change in the family size coefficient when birth order enters is the
OVB formula applied to 2a:
$\omega_{2a} - \omega_{2b} = \sum_k \beta_k * \pi_k$, where $\beta_k$ is
the birth order coefficient from 2b and $\pi_k$ is how strongly family
size predicts being that birth order. The identity is exact, so `check`
should equal `omega_2a - omega_2b`.

``` r
bo_k <- c("2", "3", "4", "5+")
m_bo <- m |> mutate(bo_2 = as.integer(bo == "2"), bo_3 = as.integer(bo == "3"),
                    bo_4 = as.integer(bo == "4"), bo_5p = as.integer(bo == "5+"))

ovb <- map(c(men = 1, women = 2), \(s) {
  pi_k <- map_dbl(paste0("bo_", c("2", "3", "4", "5p")), \(v) {
    aux <- feols(as.formula(paste(v, "~ fam_size + only_child + ..bg | byear + mom_age_cat")),
                 filter(m_bo, sex == c("men", "women")[s]), weights = ~wt)
    coef(aux)["fam_size"]
  })
  beta_k <- coef(s2b[[s]])[paste0("bo::", bo_k)]
  tibble(term = paste0("bo = ", bo_k), beta_2b = beta_k, pi = pi_k, contribution = beta_k * pi_k)
})

options(knitr.kable.NA = "")
map(ovb, \(x) add_row(x, term = "sum", contribution = sum(x$contribution))) |>
  bind_rows(.id = "sex") |>
  knitr::kable(digits = 4)
```

| sex   | term    | beta_2b |      pi | contribution |
|:------|:--------|--------:|--------:|-------------:|
| men   | bo = 2  | -0.0262 | -0.0534 |       0.0014 |
| men   | bo = 3  | -0.0137 | -0.0179 |       0.0002 |
| men   | bo = 4  |  0.0413 |  0.0131 |       0.0005 |
| men   | bo = 5+ | -0.0217 |  0.0983 |      -0.0021 |
| men   | sum     |         |         |       0.0001 |
| women | bo = 2  | -0.0270 | -0.0542 |       0.0015 |
| women | bo = 3  | -0.0690 | -0.0056 |       0.0004 |
| women | bo = 4  | -0.0918 |  0.0153 |      -0.0014 |
| women | bo = 5+ | -0.0709 |  0.0893 |      -0.0063 |
| women | sum     |         |         |      -0.0059 |

``` r
omega <- tibble(sex = c("men", "women"),
       omega_2a = map_dbl(s2a, \(x) coef(x)["fam_size"]),
       omega_2b = map_dbl(s2b, \(x) coef(x)["fam_size"]),
       change = omega_2a - omega_2b,
       check = map_dbl(ovb, \(x) sum(x$contribution)))
knitr::kable(omega, digits = 4)
```

| sex   | omega_2a | omega_2b |  change |   check |
|:------|---------:|---------:|--------:|--------:|
| men   |  -0.0145 |  -0.0145 |  0.0001 |  0.0001 |
| women |  -0.0140 |  -0.0081 | -0.0059 | -0.0059 |

## Spec 3: Mediators, without and with birth order

3a and 3b add AFQT and education to 2a and 2b.

``` r
s3a <- feols(ln_wage ~ fam_size + only_child + ..bg + ..med | byear + mom_age_cat, m,
             split = ~sex, weights = ~wt, cluster = ~fam_id)
s3b <- feols(ln_wage ~ i(bo, ref = "1") + fam_size + only_child + ..bg + ..med | byear + mom_age_cat, m,
             split = ~sex, weights = ~wt, cluster = ~fam_id)
s23 <- by_sex(`2a` = s2a, `2b` = s2b, `3a` = s3a, `3b` = s3b)
```

Men:

``` r
reg_table(s23[str_ends(names(s23), " men")], coef_omit = bg_omit)
```

| term       | 2a men       | 2b men       | 3a men      | 3b men      |
|:-----------|:-------------|:-------------|:------------|:------------|
| fam_size   | -0.014\*\*\* | -0.015\*\*\* | -0.004      | -0.006      |
|            | (0.004)      | (0.005)      | (0.004)     | (0.005)     |
| only_child | -0.036       | -0.044       | -0.042      | -0.039      |
|            | (0.049)      | (0.051)      | (0.045)     | (0.048)     |
| bo = 2     |              | -0.026       |             | -0.010      |
|            |              | (0.026)      |             | (0.024)     |
| bo = 3     |              | -0.014       |             | 0.014       |
|            |              | (0.029)      |             | (0.027)     |
| bo = 4     |              | 0.041        |             | 0.075\*\*   |
|            |              | (0.033)      |             | (0.031)     |
| bo = 5+    |              | -0.022       |             | 0.011       |
|            |              | (0.039)      |             | (0.036)     |
| afqt       |              |              | 0.130\*\*\* | 0.129\*\*\* |
|            |              |              | (0.012)     | (0.012)     |
| educ       |              |              | 0.044\*\*\* | 0.044\*\*\* |
|            |              |              | (0.005)     | (0.005)     |
| Num.Obs.   | 3768         | 3768         | 3768        | 3768        |
| R2         | 0.188        | 0.190        | 0.299       | 0.301       |

Women:

``` r
reg_table(s23[str_ends(names(s23), "women")], coef_omit = bg_omit)
```

| term       | 2a women     | 2b women   | 3a women    | 3b women    |
|:-----------|:-------------|:-----------|:------------|:------------|
| fam_size   | -0.014\*\*\* | -0.008     | -0.004      | -0.004      |
|            | (0.005)      | (0.006)    | (0.004)     | (0.005)     |
| only_child | -0.010       | -0.035     | -0.030      | -0.040      |
|            | (0.051)      | (0.054)    | (0.048)     | (0.050)     |
| bo = 2     |              | -0.027     |             | 0.001       |
|            |              | (0.028)    |             | (0.025)     |
| bo = 3     |              | -0.069\*\* |             | -0.038      |
|            |              | (0.033)    |             | (0.030)     |
| bo = 4     |              | -0.092\*\* |             | -0.019      |
|            |              | (0.036)    |             | (0.034)     |
| bo = 5+    |              | -0.071     |             | 0.008       |
|            |              | (0.044)    |             | (0.041)     |
| afqt       |              |            | 0.138\*\*\* | 0.139\*\*\* |
|            |              |            | (0.013)     | (0.013)     |
| educ       |              |            | 0.065\*\*\* | 0.064\*\*\* |
|            |              |            | (0.005)     | (0.005)     |
| Num.Obs.   | 3727         | 3727       | 3727        | 3727        |
| R2         | 0.147        | 0.150      | 0.293       | 0.294       |

## Extension: Booth-Kee birth order index

Index = birth order / ((family size + 1) / 2), averages 1 within every
family size. Same controls as 2b.

``` r
ext <- feols(ln_wage ~ bk_index + fam_size + only_child + ..bg | byear + mom_age_cat, m,
             split = ~sex, weights = ~wt, cluster = ~fam_id)
reg_table(by_sex(ext = ext), coef_omit = bg_omit)
```

| term       | ext men      | ext women    |
|:-----------|:-------------|:-------------|
| bk_index   | 0.009        | -0.055\*\*   |
|            | (0.025)      | (0.027)      |
| fam_size   | -0.015\*\*\* | -0.014\*\*\* |
|            | (0.004)      | (0.005)      |
| only_child | -0.035       | -0.013       |
|            | (0.049)      | (0.051)      |
| Num.Obs.   | 3768         | 3727         |
| R2         | 0.188        | 0.149        |

Robustness (Booth and Kee 2009). First, 2b and the index model without
only children, whose birth order and index are fixed at 1. Second,
instead of a linear index, dummies for index \< 0.8 (early born) and
index \> 1.2 (late born), with 0.8-1.2 (middle) omitted, also without
only children.

``` r
no_only <- filter(m, only_child == 0) |>
  mutate(bk_early = as.integer(bk_index < 0.8),
         bk_late = as.integer(bk_index > 1.2))

s2b_no <- feols(ln_wage ~ i(bo, ref = "1") + fam_size + ..bg | byear + mom_age_cat, no_only,
                split = ~sex, weights = ~wt, cluster = ~fam_id)
ext_no <- feols(ln_wage ~ bk_index + fam_size + ..bg | byear + mom_age_cat, no_only,
                split = ~sex, weights = ~wt, cluster = ~fam_id)
ext_dum <- feols(ln_wage ~ bk_early + bk_late + fam_size + ..bg | byear + mom_age_cat, no_only,
                 split = ~sex, weights = ~wt, cluster = ~fam_id)
reg_table(by_sex(`2b no only` = s2b_no, `ext no only` = ext_no, `ext dummies` = ext_dum),
          coef_omit = bg_omit)
```

| term | 2b no only men | 2b no only women | ext no only men | ext no only women | ext dummies men | ext dummies women |
|:---|:---|:---|:---|:---|:---|:---|
| bo = 2 | -0.025 | -0.028 |  |  |  |  |
|  | (0.026) | (0.028) |  |  |  |  |
| bo = 3 | -0.012 | -0.071\*\* |  |  |  |  |
|  | (0.029) | (0.033) |  |  |  |  |
| bo = 4 | 0.043 | -0.095\*\*\* |  |  |  |  |
|  | (0.033) | (0.036) |  |  |  |  |
| bo = 5+ | -0.018 | -0.076\* |  |  |  |  |
|  | (0.039) | (0.044) |  |  |  |  |
| fam_size | -0.015\*\*\* | -0.008 | -0.015\*\*\* | -0.014\*\*\* | -0.014\*\*\* | -0.013\*\*\* |
|  | (0.005) | (0.006) | (0.004) | (0.005) | (0.004) | (0.005) |
| bk_index |  |  | 0.012 | -0.059\*\* |  |  |
|  |  |  | (0.025) | (0.028) |  |  |
| bk_early |  |  |  |  | 0.012 | 0.066\*\*\* |
|  |  |  |  |  | (0.023) | (0.025) |
| bk_late |  |  |  |  | 0.015 | 0.008 |
|  |  |  |  |  | (0.022) | (0.024) |
| Num.Obs. | 3634 | 3604 | 3634 | 3604 | 3634 | 3604 |
| R2 | 0.191 | 0.152 | 0.190 | 0.151 | 0.190 | 0.152 |

## Paper tables

Main tables: one per sex, columns 1, 2a, 2b, 3a, 3b. Background controls
are included but not shown. Written to `paper/tables/` as LaTeX with
`fixest::etable`, which uses \* p \< 0.1, \*\* p \< 0.05, \*\*\* p \<
0.01.

``` r
dir.create("../paper/tables", showWarnings = FALSE)

dict <- c(fam_size = "Family size", only_child = "Only child",
          "bo::2" = "Second born", "bo::3" = "Third born", "bo::4" = "Fourth born",
          "bo::5+" = "Fifth or later born", afqt = "AFQT (standardized)", educ = "Years of schooling",
          ln_wage = "Log hourly wage", byear = "Birth year", mom_age_cat = "Mother's age at birth")

paper_table <- function(s, file) {
  mods <- list(s1[[s]], s2a[[s]], s2b[[s]], s3a[[s]], s3b[[s]])
  args <- list(mods, dict = dict, headers = list(Specification = c("1", "2a", "2b", "3a", "3b")),
               keep = c("%^fam_size$", "%^only_child$", "%^bo::", "%^afqt$", "%^educ$"),
               order = c("%fam_size", "%only_child", "%bo::", "%afqt", "%educ"),
               extralines = list("Background controls" = c("No", "Yes", "Yes", "Yes", "Yes")),
               fitstat = ~ n + r2, digits = "r3", digits.stats = 3, se.below = TRUE,
               signif.code = c("***" = 0.01, "**" = 0.05, "*" = 0.10))
  do.call(etable, c(args, tex = TRUE, float = FALSE, file = file, replace = TRUE))
  do.call(etable, args)
}
```

Table 1, men:

``` r
paper_table(1, "../paper/tables/ols_men.tex")
```

Table 2, women:

``` r
paper_table(2, "../paper/tables/ols_women.tex")
```

Robustness table for 2b: full sample, complete case (no missing controls
or AFQT), and no mother’s age dummies, by sex. Written to
`paper/tables/robust.tex`.

``` r
rob_args <- list(list(s2b[[1]], s2b_cc[[1]], s2b_nomom[[1]], s2b[[2]], s2b_cc[[2]], s2b_nomom[[2]]),
                 dict = dict,
                 headers = list(Sex = list(Men = 3, Women = 3)),
                 keep = c("%^fam_size$", "%^only_child$", "%^bo::"),
                 order = c("%fam_size", "%only_child", "%bo::"),
                 extralines = list("Complete cases only" = rep(c("No", "Yes", "No"), 2)),
                 fitstat = ~ n + r2, digits = "r3", digits.stats = 3, se.below = TRUE,
                 signif.code = c("***" = 0.01, "**" = 0.05, "*" = 0.10))
do.call(etable, c(rob_args, tex = TRUE, float = FALSE, file = "../paper/tables/robust.tex", replace = TRUE))
```

Linearity test table, written to `paper/tables/lintest.tex`.

``` r
lin_res |>
  mutate(cell = sprintf("%.2f [%.3f]", F, p)) |>
  select(spec, sex, cell) |>
  pivot_wider(names_from = sex, values_from = cell) |>
  mutate(spec = paste("Specification", spec)) |>
  knitr::kable(format = "latex", booktabs = TRUE, escape = FALSE, align = "lcc",
               col.names = c("", "Men", "Women")) |>
  writeLines("../paper/tables/lintest.tex")
```

OVB table: the 2a-to-2b decomposition of the family size coefficient, by
sex. Written to `paper/tables/ovb.tex`.

``` r
f3 <- \(x) sprintf("%.3f", x)
f4 <- \(x) sprintf("%.4f", x)
ovb_rows <- map(ovb, \(x) {
  tibble(term = c("Second born", "Third born", "Fourth born", "Fifth or later born"),
         beta = f3(x$beta_2b), pi = f3(x$pi), contribution = f4(x$contribution))
}) |>
  bind_cols(.name_repair = "minimal")
ovb_rows <- ovb_rows[, c(1, 2, 3, 4, 6, 7, 8)]
names(ovb_rows) <- c("term", "beta_m", "pi_m", "c_m", "beta_w", "pi_w", "c_w")

summary_rows <- tibble(
  term = c("Sum: $\\omega_{2a} - \\omega_{2b}$", "$\\omega_{2a}$", "$\\omega_{2b}$"),
  beta_m = "", pi_m = "", c_m = f4(c(omega$check[1], omega$omega_2a[1], omega$omega_2b[1])),
  beta_w = "", pi_w = "", c_w = f4(c(omega$check[2], omega$omega_2a[2], omega$omega_2b[2])))

bind_rows(ovb_rows, summary_rows) |>
  knitr::kable(format = "latex", booktabs = TRUE, escape = FALSE, align = "lcccccc",
               col.names = c("", "$\\beta_k$", "$\\pi_k$", "$\\beta_k \\pi_k$",
                             "$\\beta_k$", "$\\pi_k$", "$\\beta_k \\pi_k$"),
               linesep = c("", "", "", "\\midrule", "", "")) |>
  kableExtra::add_header_above(c(" " = 1, "Men" = 3, "Women" = 3)) |>
  writeLines("../paper/tables/ovb.tex")
```

Booth-Kee table: the index model with and without only children, and the
early/late dummies, by sex. Written to `paper/tables/bk.tex`.

``` r
bk_dict <- c(dict, bk_index = "Birth order index", bk_early = "Early born (index $<$ 0.8)",
             bk_late = "Late born (index $>$ 1.2)")
bk_args <- list(list(ext[[1]], ext_no[[1]], ext_dum[[1]], ext[[2]], ext_no[[2]], ext_dum[[2]]),
                dict = bk_dict,
                headers = list(Sex = list(Men = 3, Women = 3)),
                keep = c("%^bk_index$", "%^bk_early$", "%^bk_late$", "%^fam_size$", "%^only_child$"),
                order = c("%bk_index", "%bk_early", "%bk_late", "%fam_size", "%only_child"),
                extralines = list("Only children included" = rep(c("Yes", "No", "No"), 2)),
                fitstat = ~ n + r2, digits = "r3", digits.stats = 3, se.below = TRUE,
                signif.code = c("***" = 0.01, "**" = 0.05, "*" = 0.10))
do.call(etable, c(bk_args, tex = TRUE, float = FALSE, file = "../paper/tables/bk.tex", replace = TRUE))
```
