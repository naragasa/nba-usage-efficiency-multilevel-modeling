# 3. Diagnostics for the final model


``` r
source(here::here("R", "setup.R"))
source(here::here("R", "models.R"))
nba <- load_nba()
final <- lmer(formulas$M5, data = nba, REML = FALSE)
d <- nba |> mutate(fitted = fitted(final), resid = resid(final), std_resid = resid / sigma(final))
```

## Figure 9

``` r
smooth <- geom_smooth(method = "loess", formula = y ~ x, se = FALSE, color = "grey30", linewidth = 0.7)
p1 <- ggplot(d, aes(fitted, resid)) + geom_point(alpha = 0.5, color = blue) +
  geom_hline(yintercept = 0, linetype = "dashed") + smooth +
  labs(title = "Residuals vs. fitted", x = "Fitted TS%", y = "Residual (TS% points)")
p2 <- ggplot(d, aes(sample = resid)) + stat_qq(alpha = 0.5, color = blue) + stat_qq_line() +
  labs(title = "Normal Q-Q: player residuals", x = "Theoretical quantiles", y = "Residual quantiles")
p3 <- ggplot(d, aes(fitted, sqrt(abs(std_resid)))) + geom_point(alpha = 0.5, color = blue) + smooth +
  labs(title = "Scale-location", x = "Fitted TS%", y = expression(sqrt("|standardized residual|")))
save_fig(p1 | p2 | p3, "fig09_diagnostics", 12, 4)
```

![](03_diagnostics_files/figure-commonmark/unnamed-chunk-2-1.png)

## Unusual observations

``` r
# Players more than 2 SD from the mean TS%
d |> filter(abs(ts - mean(ts)) > 2 * sd(ts)) |> count(pos_group, high = ts > mean(d$ts))
```

    # A tibble: 4 × 3
      pos_group high      n
      <fct>     <lgl> <int>
    1 Guard     FALSE     3
    2 Forward   FALSE     3
    3 Forward   TRUE      1
    4 Center    TRUE     10
