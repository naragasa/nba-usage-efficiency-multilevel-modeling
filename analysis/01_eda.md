# 1. Exploratory data analysis


``` r
source(here::here("R", "setup.R"))
nba <- load_nba()
```

## Sample

``` r
nba |> count(team) |> summarise(teams = n(), players = sum(n), min = min(n), mean = mean(n), max = max(n))
```

    # A tibble: 1 × 5
      teams players   min  mean   max
      <int>   <int> <int> <dbl> <int>
    1    30     326     6  10.9    15

``` r
nba |> summarise(across(c(usage, minutes_per_game, team_pace, team_3pa_rate), mean))
```

    # A tibble: 1 × 4
      usage minutes_per_game team_pace team_3pa_rate
      <dbl>            <dbl>     <dbl>         <dbl>
    1  19.3             24.5      98.9         0.421

``` r
nba |> summarise(mean = mean(ts), median = median(ts), sd = sd(ts), min = min(ts), max = max(ts))
```

    # A tibble: 1 × 5
       mean median    sd   min   max
      <dbl>  <dbl> <dbl> <dbl> <dbl>
    1  57.7   57.4  4.86  41.9  72.4

## Figure 1: Multilevel structure

``` r
boxes <- tibble(
  x = c(4, 1, 3, 5, 7, 1, 3, 5, 7),
  y = c(3, 2, 2, 2, 2, 1, 1, 1, 1),
  label = c("Level 2: 30 NBA teams",
            "Team 1\nWarriors", "Team 2\nNuggets", "Team 29\nKnicks", "Team 30\nTimberwolves",
            "Stephen Curry\n(example player)", "Nikola Jokić\n(example player)",
            "Jalen Brunson\n(example player)", "Anthony Edwards\n(example player)"))
links <- tibble(x = c(4, 4, 4, 4, 1, 3, 5, 7), y = rep(c(2.8, 1.75), each = 4),
                xend = c(1, 3, 5, 7, 1, 3, 5, 7), yend = rep(c(2.25, 1.25), each = 4))
fig1 <- ggplot() +
  geom_segment(data = links, aes(x, y, xend = xend, yend = yend), color = "grey40") +
  geom_label(data = boxes, aes(x, y, label = label), fill = "#EDF5F7", size = 3) +
  coord_cartesian(xlim = c(0, 8), ylim = c(0.7, 3.3)) + theme_void()
save_fig(fig1, "fig01_structure", 8, 3.5)
```

![](01_eda_files/figure-commonmark/unnamed-chunk-3-1.png)

## Figures 3 and 4: Correlations

``` r
level1 <- nba |> select(ts, usage, minutes_per_game) |> cor() |> round(3)
level2 <- nba |>
  group_by(team) |>
  summarise(mean_ts = mean(ts), team_pace = first(team_pace),
            team_3pa_rate = first(team_3pa_rate), mean_usage = mean(usage)) |>
  select(-team) |> cor() |> round(3)
level1
```

                         ts  usage minutes_per_game
    ts                1.000 -0.030            0.099
    usage            -0.030  1.000            0.574
    minutes_per_game  0.099  0.574            1.000

``` r
level2
```

                  mean_ts team_pace team_3pa_rate mean_usage
    mean_ts         1.000     0.081         0.113     -0.450
    team_pace       0.081     1.000        -0.214     -0.110
    team_3pa_rate   0.113    -0.214         1.000      0.055
    mean_usage     -0.450    -0.110         0.055      1.000

``` r
invisible(save_table(as_tibble(level1, rownames = "variable"), "fig03_cor_level1"))
invisible(save_table(as_tibble(level2, rownames = "variable"), "fig04_cor_level2"))

# Assist rate was left out of the models because it overlaps with usage
cor(nba$usage, nba$assist_rate)
```

    [1] 0.6566595

## TS% by position

``` r
nba |> group_by(pos_group) |> summarise(n = n(), mean_ts = mean(ts), r_usage_ts = cor(usage, ts))
```

    # A tibble: 3 × 4
      pos_group     n mean_ts r_usage_ts
      <fct>     <int>   <dbl>      <dbl>
    1 Guard       143    56.5     0.0441
    2 Forward     122    57.1     0.0900
    3 Center       61    61.3    -0.173 
