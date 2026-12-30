# The Cost of Being a Superstar

**Does a bigger offensive role make an NBA player less efficient?** A multilevel analysis of
326 players on 30 teams (2024-25 season), using R and `lme4`.

*Team project for STAT 4740, Multilevel and Mixed Modeling, at Cal Poly - San Luis Obispo (Fall 2026).*

**Repository by Nico Ragasa** · [GitHub](https://github.com/naragasa)

![Usage and true shooting percentage by position](figures/fig08_final_usage_by_position.png)

## Key terms

- **True shooting percentage (TS%):** how efficiently a player scores, accounting for two-pointers, three-pointers and free throws. Higher is better.
- **Usage rate:** the estimated share of a team's plays that a player finishes (with a shot, free throws or a turnover) while on the court. Higher means a bigger offensive role.
- **Position:** players are grouped as guards (usually smaller ball handlers), forwards (versatile wing and frontcourt players) or centers (usually the tallest, playing near the basket).
- **Pace:** the number of possessions a team has per game, adjusted to 48 minutes.
- **3-point attempt rate:** the share of a team's shot attempts that are three-pointers.

## Findings

- For guards and forwards, we detected no association between usage rate and true shooting percentage.
- For centers, 10 more points of usage went with about 2.4 points lower TS% (95% CI: 0.4 to 4.4).
  The gap between the center and guard slopes was only borderline (p ≈ 0.07), so treat this as suggestive.
- Only about 6.5% of the variation in TS% was between teams. We detected no association with team
  pace or 3-point attempt rate.

**Read more:** [Full report](report/final_report.pdf) · [Exploration](analysis/01_eda.md) · [Models](analysis/02_models.md) · [Diagnostics](analysis/03_diagnostics.md)

## Method

Players (level 1) nested in teams (level 2), with TS% as the response. We compared nested linear
mixed models using likelihood ratio tests and AIC. The final model has usage, position, usage × position,
minutes per game and a random intercept for team.

## Limitations

- These are associations, not causal effects. Efficient players may also be given more shots.
- Inefficient high-usage players tend to lose their role, which can hide a cost of high usage.
- With about 11 players per team, random usage slopes could not be estimated reliably (singular fit).
- The usage × position interaction was added after looking at the data.

## Repository

| Path | Contents |
|---|---|
| `R/` | Download, cleaning, model definitions and helpers |
| `analysis/` | Exploratory analysis, models and diagnostics (Quarto) |
| `figures/`, `tables/` | Generated output, numbered as in the report |
| `report/final_report.pdf` | Full written report |

## Reproduce

Install [Quarto](https://quarto.org) and these R packages:

```r
install.packages(c("dplyr", "tidyr", "readr", "purrr", "tibble", "forcats",
                   "ggplot2", "lme4", "patchwork", "here", "knitr", "rmarkdown"))
```

Then, from the project root:

```bash
Rscript run_all.R
```

## Authors

Lin Khant, Gil Lazar and Nico Ragasa

**My contribution:** I developed the research question and defined the initial variables and units.
I then used R to carry out the exploratory data analysis at the player and team levels, looking at variable
distributions, correlations between variables, and interactions. I also compared our fitted models,
checked the diagnostics of our final model, and discussed its effectiveness and findings.

## AI assistance

After the course, I used Claude (Anthropic) to help reorganize the code and construct this repository.
It also wrote some new code, including code for models and figures in the report missing from my original files, and drafted the README.
I reviewed the results.
