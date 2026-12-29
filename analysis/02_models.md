# 2. Model building and results


``` r
source(here::here("R", "setup.R"))
source(here::here("R", "models.R"))
nba  <- load_nba()
ml   <- fit_models(nba, REML = FALSE)   # for comparing fixed effects
reml <- fit_models(nba, REML = TRUE)    # for comparing random effects
final <- ml$M5
```

Singular fit messages are expected for models with random usage slopes:
there is too little data per team to estimate the slope variance well.

## Table 2: One-way ANOVA

``` r
tab2 <- anova(lm(ts ~ team, data = nba))
tab2
```

    Analysis of Variance Table

    Response: ts
               Df Sum Sq Mean Sq F value   Pr(>F)   
    team       29 1152.4  39.739  1.8017 0.008457 **
    Residuals 296 6528.7  22.056                    
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
invisible(save_table(as_tibble(as.data.frame(tab2), rownames = "source"), "table2_anova"))
```

## Null model (M0) and Figure 2

``` r
summary(ml$M0)
```

    Linear mixed model fit by maximum likelihood  ['lmerMod']
    Formula: ts ~ 1 + (1 | team)
       Data: data

          AIC       BIC    logLik -2*log(L)  df.resid 
       1956.0    1967.3    -975.0    1950.0       323 

    Scaled residuals: 
        Min      1Q  Median      3Q     Max 
    -3.2217 -0.6142 -0.0375  0.5967  2.9791 

    Random effects:
     Groups   Name        Variance Std.Dev.
     team     (Intercept)  1.526   1.235   
     Residual             22.027   4.693   
    Number of obs: 326, groups:  team, 30

    Fixed effects:
                Estimate Std. Error t value
    (Intercept)  57.7176     0.3453   167.1

``` r
v0 <- var_parts(ml$M0)$variance    # [1] team, [2] residual
c(ICC = v0[1] / sum(v0))
```

           ICC 
    0.06478846 

``` r
confint(ml$M0, parm = "(Intercept)", method = "Wald")
```

                   2.5 %   97.5 %
    (Intercept) 57.04078 58.39451

``` r
team_effects <- function(m) {
  as.data.frame(ranef(m, condVar = TRUE)) |>
    mutate(lo = condval - 1.96 * condsd, hi = condval + 1.96 * condsd)
}
re0 <- team_effects(ml$M0) |>
  mutate(across(c(condval, lo, hi), ~ .x + fixef(ml$M0)[[1]]), grp = fct_reorder(grp, condval))
fig2 <- ggplot(re0, aes(condval, grp)) +
  geom_vline(xintercept = fixef(ml$M0)[[1]], linetype = "dashed", color = "grey50") +
  geom_linerange(aes(xmin = lo, xmax = hi), color = "grey60") +
  geom_point(size = 2, color = blue) +
  labs(title = "Estimated team average TS% (null model)",
       subtitle = "Dashed line = overall average; bars = 95% intervals",
       x = "True shooting %", y = NULL)
save_fig(fig2, "fig02_null_team_means", 8, 7)
```

![](02_models_files/figure-commonmark/unnamed-chunk-3-1.png)

## Table A1: Model sequence

``` r
steps <- paste0("M", 0:7)
previous <- c(M1 = "M0", M2 = "M1", M3 = "M2", M4 = "M3", M5 = "M4", M6 = "M5", M7 = "M6")

tabA1 <- map_dfr(steps, function(s) {
  m <- ml[[s]]
  row <- tibble(model = s, parameters = attr(logLik(m), "df"),
                deviance_ml = -2 * as.numeric(logLik(m)), aic_ml = AIC(m))
  if (s == "M0") return(row)
  p <- previous[[s]]
  # M6 changes only the random part, so it is tested with REML
  test <- if (s == "M6") {
    lrt(reml[[p]], reml[[s]])
  } else if (attr(logLik(m), "df") < attr(logLik(ml[[p]]), "df")) {
    lrt(m, ml[[p]])
  } else {
    lrt(ml[[p]], m)
  }
  bind_cols(row, tibble(compared_with = p), test)
})
save_table(tabA1, "tableA1_model_building")
```

    # A tibble: 8 × 8
      model parameters deviance_ml aic_ml compared_with  chisq    df   p_value
      <chr>      <int>       <dbl>  <dbl> <chr>          <dbl> <int>     <dbl>
    1 M0             3       1950.  1956. <NA>          NA        NA NA       
    2 M1             7       1891.  1905. M0            59.2       4  4.25e-12
    3 M2             9       1890.  1908. M1             1.26      2  5.33e- 1
    4 M3            11       1885.  1907. M2             4.79      2  9.11e- 2
    5 M4            10       1885.  1905. M3             0.319     1  5.72e- 1
    6 M5             9       1886.  1904. M4             1.02      1  3.13e- 1
    7 M6            11       1886.  1908. M5             0.219     2  8.96e- 1
    8 M7            13       1885.  1911. M6             1.05      2  5.92e- 1

``` r
# Removing one M1 predictor at a time
map_dfr(c("usage_c", "pos_group", "mpg_c"), function(v) {
  smaller <- lmer(update(formulas$M1, paste(". ~ . -", v)), data = nba, REML = FALSE)
  bind_cols(tibble(removed = v), lrt(smaller, ml$M1))
})
```

    # A tibble: 3 × 4
      removed    chisq    df  p_value
      <chr>      <dbl> <int>    <dbl>
    1 usage_c    0.886     1 3.47e- 1
    2 pos_group 53.5       2 2.41e-12
    3 mpg_c      5.93      1 1.49e- 2

``` r
# Random slope test allowing for a variance on its boundary
x <- lrt(reml$M5, reml$M6)$chisq
c(p_mixture = 0.5 * pchisq(x, 1, lower.tail = FALSE) + 0.5 * pchisq(x, 2, lower.tail = FALSE))
```

    p_mixture 
    0.7681633 

## Section 3.3 and Table 3: Full model (REML)

``` r
summary(reml$full)
```

    Linear mixed model fit by REML ['lmerMod']
    Formula: ts ~ usage_c * pace_c + pos_group + mpg_c + tpa_c + (1 + usage_c |  
        team)
       Data: data

    REML criterion at convergence: 1907.4

    Scaled residuals: 
        Min      1Q  Median      3Q     Max 
    -3.1606 -0.6050 -0.0449  0.6558  3.0930 

    Random effects:
     Groups   Name        Variance  Std.Dev. Corr  
     team     (Intercept) 1.995e+00 1.41230        
              usage_c     5.675e-04 0.02382  -1.00 
     Residual             1.837e+01 4.28651        
    Number of obs: 326, groups:  team, 30

    Fixed effects:
                       Estimate Std. Error t value
    (Intercept)      56.5240338  0.4453657 126.916
    usage_c          -0.0495056  0.0520236  -0.952
    pace_c            0.1877497  0.1890454   0.993
    pos_groupForward  0.7216098  0.5391608   1.338
    pos_groupCenter   4.9619598  0.6671976   7.437
    mpg_c             0.1024837  0.0409344   2.504
    tpa_c             0.0644239  0.1016551   0.634
    usage_c:pace_c    0.0003822  0.0226545   0.017

    Correlation of Fixed Effects:
                (Intr) usag_c pace_c ps_grF ps_grC mpg_c  tpa_c 
    usage_c     -0.117                                          
    pace_c      -0.028 -0.018                                   
    ps_grpFrwrd -0.556  0.100  0.047                            
    pos_grpCntr -0.448  0.110  0.026  0.376                     
    mpg_c        0.015 -0.573  0.058 -0.045 -0.016              
    tpa_c       -0.012 -0.021  0.218  0.027 -0.024  0.037       
    usag_c:pc_c -0.015  0.105 -0.059  0.070 -0.025 -0.014  0.015
    optimizer (nloptwrap) convergence code: 0 (OK)
    boundary (singular) fit: see help('isSingular')

``` r
var_parts(reml$full)
```

         group       term1   term2      variance  sd_or_corr
    1     team (Intercept)    <NA>  1.9945908029  1.41229983
    2     team     usage_c    <NA>  0.0005674854  0.02382195
    3     team (Intercept) usage_c -0.0336437391 -1.00000000
    4 Residual        <NA>    <NA> 18.3741900479  4.28651257

``` r
isSingular(reml$full)
```

    [1] TRUE

``` r
confint(reml$full, parm = "pos_groupCenter", method = "Wald")
```

                       2.5 %   97.5 %
    pos_groupCenter 3.654276 6.269643

``` r
lrt(reml$full_noslope, reml$full)   # random slope
```

    # A tibble: 1 × 3
      chisq    df p_value
      <dbl> <int>   <dbl>
    1 0.215     2   0.898

``` r
lrt(ml$full_noint, ml$full)         # usage x pace
```

    # A tibble: 1 × 3
         chisq    df p_value
         <dbl> <int>   <dbl>
    1 0.000339     1   0.985

## Section 3.4: Final model (M5, ML)

``` r
summary(final)
```

    Linear mixed model fit by maximum likelihood  ['lmerMod']
    Formula: ts ~ usage_c * pos_group + mpg_c + (1 | team)
       Data: data

          AIC       BIC    logLik -2*log(L)  df.resid 
       1904.1    1938.1    -943.0    1886.1       317 

    Scaled residuals: 
        Min      1Q  Median      3Q     Max 
    -3.1702 -0.5967 -0.0462  0.6558  3.2217 

    Random effects:
     Groups   Name        Variance Std.Dev.
     team     (Intercept)  1.921   1.386   
     Residual             17.751   4.213   
    Number of obs: 326, groups:  team, 30

    Fixed effects:
                             Estimate Std. Error t value
    (Intercept)              56.52562    0.43857 128.885
    usage_c                  -0.02506    0.06712  -0.373
    pos_groupForward          0.73872    0.52836   1.398
    pos_groupCenter           4.74411    0.66222   7.164
    mpg_c                     0.09607    0.04020   2.390
    usage_c:pos_groupForward  0.04924    0.09322   0.528
    usage_c:pos_groupCenter  -0.21250    0.11700  -1.816

    Correlation of Fixed Effects:
                (Intr) usag_c ps_grF ps_grC mpg_c  us_:_F
    usage_c     -0.102                                   
    ps_grpFrwrd -0.557  0.105                            
    pos_grpCntr -0.441  0.068  0.368                     
    mpg_c        0.015 -0.434 -0.048 -0.012              
    usg_c:ps_gF  0.071 -0.580 -0.034 -0.045 -0.021       
    usg_c:ps_gC  0.056 -0.481 -0.055  0.119  0.019  0.338

``` r
fixed <- as_tibble(coef(summary(final)), rownames = "term") |>
  rename(estimate = Estimate, se = `Std. Error`, t = `t value`) |>
  mutate(lower = estimate - 1.96 * se, upper = estimate + 1.96 * se,
         p_approx = 2 * pnorm(-abs(t)))
save_table(fixed, "final_model_fixed_effects")
```

    # A tibble: 7 × 7
      term                     estimate     se       t   lower   upper p_approx
      <chr>                       <dbl>  <dbl>   <dbl>   <dbl>   <dbl>    <dbl>
    1 (Intercept)               56.5    0.439  129.    55.7    57.4    0       
    2 usage_c                   -0.0251 0.0671  -0.373 -0.157   0.106  7.09e- 1
    3 pos_groupForward           0.739  0.528    1.40  -0.297   1.77   1.62e- 1
    4 pos_groupCenter            4.74   0.662    7.16   3.45    6.04   7.84e-13
    5 mpg_c                      0.0961 0.0402   2.39   0.0173  0.175  1.69e- 2
    6 usage_c:pos_groupForward   0.0492 0.0932   0.528 -0.133   0.232  5.97e- 1
    7 usage_c:pos_groupCenter   -0.212  0.117   -1.82  -0.442   0.0168 6.93e- 2

``` r
var_parts(final)
```

         group       term1 term2  variance sd_or_corr
    1     team (Intercept)  <NA>  1.921046   1.386018
    2 Residual        <NA>  <NA> 17.750804   4.213170

``` r
# Usage slope for each position, per 10 usage points
b <- fixef(final); V <- as.matrix(vcov(final))
terms <- list(Guard   = "usage_c",
              Forward = c("usage_c", "usage_c:pos_groupForward"),
              Center  = c("usage_c", "usage_c:pos_groupCenter"))
slopes <- map_dfr(terms, function(k) {
  est <- sum(b[k]); se <- sqrt(sum(V[k, k]))
  tibble(per_10_usage = 10 * est, lower = 10 * (est - 1.96 * se),
         upper = 10 * (est + 1.96 * se), p_approx = 2 * pnorm(-abs(est / se)))
}, .id = "position")
save_table(slopes, "final_model_usage_slopes")
```

    # A tibble: 3 × 5
      position per_10_usage lower  upper p_approx
      <chr>           <dbl> <dbl>  <dbl>    <dbl>
    1 Guard          -0.251 -1.57  1.06    0.709 
    2 Forward         0.242 -1.27  1.75    0.754 
    3 Center         -2.38  -4.40 -0.354   0.0213

## Table 4: Variance explained

``` r
v5 <- var_parts(final)$variance
tab4 <- tibble(model = c("Null", "Final"), tau0_sq = c(v0[1], v5[1]), sigma_sq = c(v0[2], v5[2])) |>
  mutate(level1_explained = 1 - sigma_sq / v0[2], level2_explained = 1 - tau0_sq / v0[1])
save_table(tab4, "table4_variance_explained")
```

    # A tibble: 2 × 5
      model tau0_sq sigma_sq level1_explained level2_explained
      <chr>   <dbl>    <dbl>            <dbl>            <dbl>
    1 Null     1.53     22.0            0                0    
    2 Final    1.92     17.8            0.194           -0.259

## Figures 5 and 6: Position effects

These use models that include the team predictors (M2 and M3).

``` r
# Fixed-effect predictions with standard errors
add_ci <- function(newdata, m) {
  X <- model.matrix(delete.response(terms(formula(m, fixed.only = TRUE))), newdata)
  newdata$fit <- as.vector(X %*% fixef(m))
  newdata$se  <- sqrt(rowSums((X %*% as.matrix(vcov(m))) * X))
  newdata
}
levs <- levels(nba$pos_group)

pos_pred <- tibble(pos_group = factor(levs, levs), usage_c = 0, mpg_c = 0, pace_c = 0, tpa_c = 0) |>
  add_ci(ml$M2)
set.seed(4740)
fig5 <- ggplot(nba, aes(pos_group, ts, color = pos_group)) +
  geom_jitter(width = 0.15, height = 0, alpha = 0.35) +
  geom_errorbar(data = pos_pred, aes(y = fit, ymin = fit - 1.96 * se, ymax = fit + 1.96 * se),
                width = 0.15, color = "black") +
  geom_point(data = pos_pred, aes(y = fit), color = "black", size = 3.5) +
  scale_color_manual(values = pos_cols, guide = "none") +
  labs(title = "Centers shoot about 5 points better",
       subtitle = "Dots = players; black = model estimate (other variables at average)",
       x = NULL, y = "True shooting %")
save_fig(fig5, "fig05_ts_by_position")
```

![](02_models_files/figure-commonmark/unnamed-chunk-8-1.png)

``` r
# Prediction grid over each position's observed usage range
usage_grid <- nba |>
  group_by(pos_group) |>
  summarise(usage = list(seq(min(usage), max(usage), 0.5))) |>
  unnest(usage) |>
  mutate(usage_c = usage - mean(nba$usage), mpg_c = 0, pace_c = 0, tpa_c = 0)

usage_plot <- function(m, title, subtitle, band) {
  pred <- add_ci(usage_grid, m)
  p <- ggplot(nba, aes(usage, ts, color = pos_group, fill = pos_group)) +
    geom_point(alpha = 0.25)
  if (band) p <- p + geom_ribbon(data = pred, aes(y = fit, ymin = fit - 1.96 * se,
                                                  ymax = fit + 1.96 * se),
                                 alpha = 0.15, color = NA)
  p + geom_line(data = pred, aes(y = fit), linewidth = 1.4) +
    scale_color_manual(values = pos_cols) + scale_fill_manual(values = pos_cols) +
    labs(title = title, subtitle = subtitle, x = "Usage rate (%)", y = "True shooting %",
         color = NULL, fill = NULL) +
    theme(legend.position = "top")
}
save_fig(usage_plot(ml$M3, "Only centers lose efficiency as usage rises",
                    "Lines = model estimates (minutes, pace, 3PA rate at average)", FALSE),
         "fig06_usage_by_position")
```

![](02_models_files/figure-commonmark/unnamed-chunk-8-2.png)

## Figures 7 and 8: Final model

``` r
re5 <- team_effects(final) |> mutate(grp = fct_reorder(grp, condval))
re5 |> filter(lo > 0 | hi < 0) |> select(team = grp, condval, lo, hi)
```

      team   condval         lo          hi
    1  CHO -1.927635 -3.7631498 -0.09211973
    2  CLE  2.119283  0.2366723  4.00189413

``` r
fig7 <- ggplot(re5, aes(condval, grp)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey50") +
  geom_linerange(aes(xmin = lo, xmax = hi), color = "grey60") +
  geom_point(color = blue, size = 2) +
  labs(title = "Estimated team random intercepts (final model)",
       subtitle = "Deviation of team average TS% from the overall average",
       x = "Deviation in TS% points (95% interval)", y = NULL)
save_fig(fig7, "fig07_team_intercepts", 8, 7)
```

![](02_models_files/figure-commonmark/unnamed-chunk-9-1.png)

``` r
save_fig(usage_plot(final, "Usage and TS% by position (final model)",
                    "Lines = model estimates with 95% bands", TRUE),
         "fig08_final_usage_by_position")
```

![](02_models_files/figure-commonmark/unnamed-chunk-9-2.png)

## Figure A1: Team slopes, separate regressions vs. multilevel (M6)

``` r
team_info <- nba |>
  group_by(team) |>
  summarise(lo = min(usage), hi = max(usage), mean_ts = mean(ts), mean_usage = mean(usage))
ols <- nba |>
  group_by(team) |>
  summarise(slope = coef(lm(ts ~ usage))[[2]]) |>
  mutate(type = "A. Separate regression for each team")
shrunk <- coef(reml$M6)$team |>
  rownames_to_column("team") |>
  transmute(team, slope = usage_c, type = "B. Multilevel model with random slopes")

# Lines are drawn through each team's mean, to compare slopes only.
# Panel B shows each team's baseline (guard) slope.
figA1 <- bind_rows(ols, shrunk) |>
  left_join(team_info, by = "team") |>
  pivot_longer(c(lo, hi), values_to = "usage") |>
  mutate(ts = mean_ts + slope * (usage - mean_usage)) |>
  ggplot(aes(usage, ts, group = team)) +
  geom_line(color = blue, alpha = 0.7) +
  facet_wrap(~ type) +
  coord_cartesian(ylim = c(50, 66)) +
  labs(title = "Usage slopes by team: data vs. multilevel model",
       x = "Usage rate (%)", y = "True shooting %")
save_fig(figA1, "figA1_team_slopes", 11, 5.5)
```

![](02_models_files/figure-commonmark/unnamed-chunk-10-1.png)

## Figure A2: Usage by team pace (M7)

``` r
pace_q <- quantile(nba$team_pace, c(0.1, 0.9))
predA2 <- expand_grid(usage = seq(8, 35, 0.5), pace = unname(pace_q)) |>
  mutate(usage_c = usage - mean(nba$usage), pace_c = pace - mean(nba$team_pace),
         pos_group = factor("Guard", levels(nba$pos_group)), mpg_c = 0,
         team_type = sprintf("%s team (pace %.1f)",
                             if_else(pace == min(pace), "Slower", "Faster"), pace))
predA2$fit <- predict(reml$M7, newdata = predA2, re.form = NA)
figA2 <- ggplot(predA2, aes(usage, fit, color = team_type)) +
  geom_line(linewidth = 1.4) +
  scale_color_manual(values = c("#E8710A", blue)) +
  coord_cartesian(ylim = c(52, 60)) +
  labs(title = "Predicted TS% by usage for slower and faster teams",
       subtitle = "Guard with average minutes",
       x = "Usage rate (%)", y = "Predicted true shooting %", color = NULL) +
  theme(legend.position = "top")
save_fig(figA2, "figA2_usage_by_pace")
```

![](02_models_files/figure-commonmark/unnamed-chunk-11-1.png)
