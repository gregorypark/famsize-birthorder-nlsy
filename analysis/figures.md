figures
================

``` r
library(tidyverse)
library(fixest)
library(patchwork)

analysis <- read_rds("../birthorder_wages/analysis.rds") |>
  mutate(sex = if_else(female == 1, "Women", "Men"),
         mom_age_cat = cut(mom_age_birth, c(13, 19, 24, 29, 34, 50),
                           labels = c("<20", "20-24", "25-29", "30-34", "35+")),
         mom_age_cat = fct_na_value_to_level(mom_age_cat, "missing"))

m <- analysis |>
  mutate(across(c(afqt, mom_educ, dad_educ, parent_profmgr, home_learning), list(miss = ~ as.integer(is.na(.x)))),
         across(c(afqt, mom_educ, dad_educ, parent_profmgr, home_learning), ~ replace_na(.x, 0)))

setFixest_fml(..bg = ~ race + mom_educ + dad_educ + parent_profmgr + home_learning +
                mom_educ_miss + dad_educ_miss + parent_profmgr_miss + home_learning_miss,
              ..med = ~ afqt + educ + afqt_miss)

dir.create("../paper/figures", showWarnings = FALSE)

theme_paper <- theme_minimal(base_size = 11, base_family = "Times") +
  theme(panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank(),
        panel.grid.major.y = element_line(color = "grey90", linewidth = 0.3),
        axis.line.x = element_line(color = "grey40", linewidth = 0.3),
        strip.text = element_text(face = "bold", size = 11),
        legend.position = "top",
        plot.title.position = "plot")
```

Same models as `ols_specs.Rmd`, estimated by sex.

``` r
s1 <- feols(ln_wage ~ fam_size + only_child | byear + mom_age_cat, m,
            split = ~sex, weights = ~wt, cluster = ~fam_id)
s2a <- feols(ln_wage ~ fam_size + only_child + ..bg | byear + mom_age_cat, m,
             split = ~sex, weights = ~wt, cluster = ~fam_id)
s2b <- feols(ln_wage ~ i(bo, ref = "1") + fam_size + only_child + ..bg | byear + mom_age_cat, m,
             split = ~sex, weights = ~wt, cluster = ~fam_id)
s3a <- feols(ln_wage ~ fam_size + only_child + ..bg + ..med | byear + mom_age_cat, m,
             split = ~sex, weights = ~wt, cluster = ~fam_id)
s3b <- feols(ln_wage ~ i(bo, ref = "1") + fam_size + only_child + ..bg + ..med | byear + mom_age_cat, m,
             split = ~sex, weights = ~wt, cluster = ~fam_id)
sexes <- c("Men", "Women")
```

## A: predicted wage by birth order and family size

Inspired by Figure I of Black et al. (2005). Men and women pooled, each
point is that family size’s coefficient plus the birth order
coefficient, measured against a firstborn in a 2-child family, so it is
the predicted log wage gap relative to that child with the same
controls. Shaded bands are 95% CIs from family-clustered SEs, for the
linear combination at each point.

The model imposes the same birth order effects in every family size, so
every panel has the same shape; the panels differ only in their level
(the family size effect).

Initially wanted only child as the reference, but only 134 men and 123
women are only children, so every point measured against them inherits a
noisy baseline, and splitting by sex halves the precision of the birth
order coefficients.

``` r
s2b_dum_pool <- feols(ln_wage ~ i(bo, ref = "1") + i(fam_size_cat, ref = "1") + female + ..bg |
                        byear + mom_age_cat, m, weights = ~wt, cluster = ~fam_id)

# Estimate and SE of sum(b[plus]) - sum(b[minus])
lincom <- function(mod, plus, minus = character()) {
  b <- coef(mod)
  v <- vcov(mod)
  l <- setNames(rep(0, length(b)), names(b))
  l[plus] <- l[plus] + 1
  l[minus] <- l[minus] - 1
  tibble(est = sum(l * b), se = sqrt(drop(t(l) %*% v %*% l)))
}

bo_lv <- c("1", "2", "3", "4", "5+")
pred <- map(c("2", "3", "4", "5", "6+"), \(size) {
  n_bo <- if (size == "6+") 5 else min(as.integer(size), 5)
  map(bo_lv[seq_len(n_bo)], \(k) {
    plus <- c(paste0("fam_size_cat::", size), if (k != "1") paste0("bo::", k))
    lincom(s2b_dum_pool, plus, "fam_size_cat::2") |> mutate(size = size, bo = k)
  }) |> bind_rows()
}) |> bind_rows() |>
  mutate(bo = factor(bo, bo_lv),
         size = factor(paste(size, "children"), paste(c("2", "3", "4", "5", "6+"), "children")),
         lo = est - 1.96 * se, hi = est + 1.96 * se)

pred |> select(size, bo, est, se) |> knitr::kable(digits = 3)
```

| size        | bo  |    est |    se |
|:------------|:----|-------:|------:|
| 2 children  | 1   |  0.000 | 0.000 |
| 2 children  | 2   | -0.025 | 0.018 |
| 3 children  | 1   | -0.029 | 0.024 |
| 3 children  | 2   | -0.054 | 0.030 |
| 3 children  | 3   | -0.066 | 0.030 |
| 4 children  | 1   | -0.025 | 0.026 |
| 4 children  | 2   | -0.050 | 0.030 |
| 4 children  | 3   | -0.062 | 0.029 |
| 4 children  | 4   | -0.045 | 0.030 |
| 5 children  | 1   | -0.067 | 0.028 |
| 5 children  | 2   | -0.092 | 0.032 |
| 5 children  | 3   | -0.104 | 0.030 |
| 5 children  | 4   | -0.087 | 0.031 |
| 5 children  | 5+  | -0.105 | 0.033 |
| 6+ children | 1   | -0.082 | 0.028 |
| 6+ children | 2   | -0.107 | 0.032 |
| 6+ children | 3   | -0.118 | 0.031 |
| 6+ children | 4   | -0.102 | 0.031 |
| 6+ children | 5+  | -0.119 | 0.029 |

``` r
fig_a <- ggplot(pred, aes(bo, est, group = size)) +
  geom_hline(yintercept = 0, color = "grey40", linewidth = 0.3) +
  geom_ribbon(aes(ymin = lo, ymax = hi), fill = "#2a78d6", alpha = 0.18) +
  geom_line(color = "#2a78d6", linewidth = 0.7) +
  geom_point(color = "#2a78d6", size = 2, shape = 21, fill = "white", stroke = 0.9) +
  facet_wrap(~size, nrow = 1, scales = "free_x") +
  labs(x = "Birth order",
       y = "Log hourly wage relative to\na firstborn in a 2-child family") +
  theme_paper

fig_a
```

![](figures_files/figure-gfm/unnamed-chunk-3-1.png)<!-- -->

``` r
ggsave("../paper/figures/fig_a_birthorder_famsize.pdf", fig_a, width = 7.5, height = 3.2, device = pdf)
```

## B: coefficients across specifications

Left: the family size coefficient in each specification Right: birth
order coefficients before (2b) and after (3b) the mediators enter. Bars
are 95% confidence intervals from family-clustered SEs.

``` r
ci <- function(mod, terms, spec, s) {
  tibble(sex = s, spec = spec, term = terms,
         est = coef(mod)[terms], se = se(mod)[terms])
}

fs <- map2(seq_along(sexes), sexes, \(i, s) {
  bind_rows(ci(s1[[i]], "fam_size", "1", s), ci(s2a[[i]], "fam_size", "2a", s),
            ci(s2b[[i]], "fam_size", "2b", s), ci(s3a[[i]], "fam_size", "3a", s),
            ci(s3b[[i]], "fam_size", "3b", s))
}) |> bind_rows()

bo_terms <- paste0("bo::", c("2", "3", "4", "5+"))
bo <- map2(seq_along(sexes), sexes, \(i, s) {
  bind_rows(ci(s2b[[i]], bo_terms, "2b: background controls", s), ci(s3b[[i]], bo_terms, "3b: + AFQT, schooling", s))
}) |> bind_rows() |>
  mutate(term = factor(str_remove(term, "bo::"), c("2", "3", "4", "5+")))

sex_cols <- c(Men = "#2a78d6", Women = "#eb6834")
dodge <- position_dodge(width = 0.5)

fig_b1 <- ggplot(fs, aes(spec, est, color = sex, shape = sex)) +
  geom_hline(yintercept = 0, color = "grey40", linewidth = 0.3) +
  geom_errorbar(aes(ymin = est - 1.96 * se, ymax = est + 1.96 * se), width = 0, linewidth = 0.6,
                position = dodge) +
  geom_point(size = 2.4, position = dodge) +
  scale_color_manual(values = sex_cols, name = NULL) +
  scale_shape_manual(values = c(Men = 16, Women = 17), name = NULL) +
  labs(title = "Family size coefficient", x = "Specification", y = "Coefficient on family size") +
  theme_paper

fig_b2 <- ggplot(bo, aes(term, est, color = sex, shape = spec, group = interaction(sex, spec))) +
  geom_hline(yintercept = 0, color = "grey40", linewidth = 0.3) +
  geom_errorbar(aes(ymin = est - 1.96 * se, ymax = est + 1.96 * se), width = 0, linewidth = 0.6,
                position = dodge) +
  geom_point(size = 2.4, position = dodge, fill = "white", stroke = 0.9) +
  facet_wrap(~sex) +
  scale_color_manual(values = sex_cols, guide = "none") +
  scale_shape_manual(values = c(16, 21), name = NULL) +
  labs(title = "Birth order coefficients (firstborn = 0)", x = "Birth order", y = "Coefficient") +
  theme_paper

fig_b <- fig_b1 + fig_b2 + plot_layout(widths = c(1, 2))
fig_b
```

![](figures_files/figure-gfm/unnamed-chunk-4-1.png)<!-- -->

``` r
ggsave("../paper/figures/fig_b_coefficients.pdf", fig_b, width = 7.5, height = 3.6, device = pdf)
```
