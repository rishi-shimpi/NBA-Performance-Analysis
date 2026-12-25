# Decoding NBA performance

A statistical analysis in R of 12,844 NBA player-seasons (2,551 players, 1996-97 to 2022-23). It asks two questions:
what helps a player score more, and which types of player exist beyond the listed positions?

- **[Full analysis with code and charts](nba_performance_analysis.md)**
- **[Four-page report for a general reader](report/decoding_the_nba.pdf)**

## Main findings

| Question | Method | Result |
|---|---|---|
| Does extra usage raise scoring equally for everyone? | Linear model with an interaction | No. One more percentage point of usage goes with 0.92 more points per game for first-round picks, against 0.16 for undrafted players |
| Does the interaction improve the model? | ANOVA, AIC | Yes. R² rises from 0.47 to 0.55 |
| Who averages 10 or more points? | Logistic regression on usage, shooting efficiency and games played | AUC 0.93, accuracy 85% |
| Do players differ in how they turn usage into points? | Linear mixed-effects models | Yes. Letting the slope vary by player lowers AIC from 69,867 to 65,560 |
| Which player types exist? (2022-23 season) | Hierarchical and k-means clustering | Three: primary creators, rim runners and role players |

![Points against usage by draft round, without and with an interaction](nba_performance_analysis_files/figure-gfm/unnamed-chunk-23-1.png)

## Limitations

- These are associations, not causes. Better players are also given more usage.
- The logistic model was scored on the data it was fitted to, so its accuracy on new seasons could be lower.
- The clusters overlap. The silhouette score was highest for two clusters; three were kept because they are easier to
  interpret. The two clustering methods agree only moderately (adjusted Rand index 0.39).
- The data says little about defence, injuries or how well a player fits a team.

## Run it

1. Download the data as described in [data/README.md](data/README.md).
2. Install the packages:

   ```r
   install.packages(c("tidyverse", "rio", "broom", "patchwork", "marginaleffects", "pROC", "lme4", "lmerTest",
                      "Metrics", "cluster", "vegan", "mclust", "knitr", "rmarkdown"))
   ```

3. Render the analysis, which takes under a minute:

   ```r
   rmarkdown::render("nba_performance_analysis.Rmd")
   ```

## About

Written by Rishi Shimpi as coursework for a statistics module in the BSc Financial Mathematics at Loughborough University, 2026.
Use of generative AI in the analysis is declared at the end of the [full analysis](nba_performance_analysis.md#declaration-of-generative-ai).
Claude was used later to prepare this repository: the README, the headings and the GitHub formatting.
