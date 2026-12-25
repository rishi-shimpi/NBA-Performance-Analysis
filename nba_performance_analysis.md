Decoding NBA Performance
================
Rishi Shimpi

- [1. Installing and loading
  packages](#1-installing-and-loading-packages)
- [2. Load the NBA player details data set file-
  all_seasons.csv](#2-load-the-nba-player-details-data-set-file--all_seasonscsv)
- [3. Observations from raw data](#3-observations-from-raw-data)
- [4. Clean the dataset](#4-clean-the-dataset)
- [5. Derive Variables](#5-derive-variables)
- [6. Final check and write cleaned data set to a new
  file](#6-final-check-and-write-cleaned-data-set-to-a-new-file)
- [7. Numerical and graphical
  summaries](#7-numerical-and-graphical-summaries)
  - [NUMERICAL INSIGHTS](#numerical-insights)
  - [GRAPHICAL INSIGHTS](#graphical-insights)
- [8. Relationships between
  variables](#8-relationships-between-variables)
  - [Scatterplots with trend lines](#scatterplots-with-trend-lines)
  - [Mean by category, with error
    bars](#mean-by-category-with-error-bars)
  - [Grouped boxplot](#grouped-boxplot)
- [9. Linear model with an
  interaction](#9-linear-model-with-an-interaction)
- [10. Logistic regression](#10-logistic-regression)
- [11. Linear mixed-effects models](#11-linear-mixed-effects-models)
- [12. Clustering: two methods
  compared](#12-clustering-two-methods-compared)
  - [\* Agglomerative Clustering
    Method](#-agglomerative-clustering-method)
  - [\* K-Means Clustering Method](#-k-means-clustering-method)
  - [\*Comparisons of Agglomerative and K-means
    results.](#comparisons-of-agglomerative-and-k-means-results)
- [Declaration of Generative AI](#declaration-of-generative-ai)

------------------------------------------------------------------------

# 1. Installing and loading packages

Load standard libraries for use

``` r
library(tidyverse)
library(rio)
library(dplyr)
library(readr)
```

# 2. Load the NBA player details data set file- all_seasons.csv

Load the data downloaded from kaggle Sport:
<https://www.kaggle.com/datasets/justinas/nba-players-data>

``` r
nba_data <- import("data/all_seasons.csv", stringsAsFactors = FALSE)
```

After importing the data, it is useful to visually inspect the dataset
before before cleaning it

``` r
# head(nba_data) #print the first five rows in the console
# tail(nba_data) #print the last five rows in the console
# print("Dimensions of  Data:")
# print(dim(nba_data))
glimpse(nba_data)
#View(nba_data)
```

# 3. Observations from raw data

Based on the initial inspection, the file all_seasons.csv is a dataset
of NBA player statistics spanning multiple seasons starting from 1996 to
2023. The dataset contains 12,844 entries. It contains the following
data:

1.  Player Information

player_name: The name of the NBA player.  
team_abbreviation: The 3-letter code for the player’s team (e.g., LAL
for Lakers, HOU for Rockets).  
age: The player’s age during that season.  
player_height: Height in centimeters.  
player_weight: Weight in kilograms.  
college: The college the player attended (contains some missing
values).  
country: The player’s country of origin.

2.  Draft History

draft_year: The year the player was drafted.  
draft_round: The round in which they were picked.  
draft_number: The specific pick number.

Note: These columns are stored as text, most likely to handle Undrafted
players.

3.  Performance Statistics

gp (Games Played): Total games played in the season.  
pts (Points): Average points per game.  
reb (Rebounds): Average rebounds per game.  
ast (Assists): Average assists per game.  
net_rating: The team’s point differential per 100 possessions while the
player is on the court.  
oreb_pct & dreb_pct: The percentage of available offensive and defensive
rebounds a player grabbed while on the floor.  
usg_pct (Usage Percentage): An estimate of the percentage of team plays
used by a player while they were on the floor.  
ts_pct (True Shooting Percentage): A measure of shooting efficiency that
takes into account 2-point field goals, 3-point field goals, and free
throws.  
ast_pct: The percentage of teammate field goals a player assisted on
while on the floor.

4.  Season

season: The specific NBA season (e.g., “1996-97”, “2022-23”).

There are key insights that needs to be arrived at for the players:

A. Shooting Efficiency (ts_pct): There is a steady increase in True
Shooting percentage in recent years, and the increased volume of
three-point shooting.  
B. Physical Trends: By analyzing avg_height over time, understand if the
players are getting smaller compared to the 1990s.  
C. Globalization: The country variable allows to track the influx of
international talent, which has grown significantly since 1996.

------------------------------------------------------------------------

# 4. Clean the dataset

Clean the data set as well as create derived variables one at a time,
and confirming if it executed without errors

### a. Remove the first column which is index only

``` r
nba_data_cleaned <- nba_data %>%
  select(-1)
ncol(nba_data_cleaned)
```

    ## [1] 21

### b. The college column has missing values, replace the missing values with ‘None’

``` r
nba_data_cleaned <- nba_data_cleaned %>%
  mutate(college = replace_na(college, "None"))
# Verify that there are no more missing values in that column
sum(is.na(nba_data_cleaned$college))
```

    ## [1] 0

``` r
#check we have not lost any rows
dim(nba_data_cleaned)
```

    ## [1] 12844    21

# 5. Derive Variables

### a. Undrafted Flag

``` r
#The draft columns has 'Undrafted'. Let's create a boolean flag.
nba_data_cleaned <- nba_data_cleaned %>% mutate(is_undrafted = draft_year == "Undrafted")
ncol(nba_data_cleaned)
```

    ## [1] 22

### b. Season Start

``` r
#create a column season_start_year and use the data from season column to pick start of the year ignoring value after - (dash)
nba_data_cleaned <- nba_data_cleaned %>%
  mutate(season_start_year = as.integer(str_sub(season, 1, 4)))
ncol(nba_data_cleaned)
```

    ## [1] 23

### c. Atheletism of the player with BMI

``` r
nba_data_cleaned <- nba_data_cleaned %>% mutate(bmi = player_weight / ((player_height / 100) ^ 2))
ncol(nba_data_cleaned)
```

    ## [1] 24

### d. Convert some columns to Integer

``` r
# utility function to convert strings to integer
convert_to_int <- function(val) {
  num <- suppressWarnings(as.integer(val))
  if (is.na(num)) {
    return(-1L)
  } else {
    return(num)
  }
}
# convert draft year, draft round and number to int, handle special case if undrafted then substitute with -1
nba_data_cleaned <- nba_data_cleaned %>%
  mutate(
    draft_year_numeric = sapply(draft_year, convert_to_int),
    draft_round_numeric = sapply(draft_round, convert_to_int),
    draft_number_numeric = sapply(draft_number, convert_to_int)
  )
ncol(nba_data_cleaned)
```

    ## [1] 27

# 6. Final check and write cleaned data set to a new file

``` r
#Missing values check:
colSums(is.na(nba_data_cleaned))
```

    ##          player_name    team_abbreviation                  age 
    ##                    0                    0                    0 
    ##        player_height        player_weight              college 
    ##                    0                    0                    0 
    ##              country           draft_year          draft_round 
    ##                    0                    0                    0 
    ##         draft_number                   gp                  pts 
    ##                    0                    0                    0 
    ##                  reb                  ast           net_rating 
    ##                    0                    0                    0 
    ##             oreb_pct             dreb_pct              usg_pct 
    ##                    0                    0                    0 
    ##               ts_pct              ast_pct               season 
    ##                    0                    0                    0 
    ##         is_undrafted    season_start_year                  bmi 
    ##                    0                    0                    0 
    ##   draft_year_numeric  draft_round_numeric draft_number_numeric 
    ##                    0                    0                    0

``` r
head(nba_data_cleaned)
```

    ##        player_name team_abbreviation age player_height player_weight
    ## 1 Randy Livingston               HOU  22        193.04      94.80073
    ## 2 Gaylon Nickerson               WAS  28        190.50      86.18248
    ## 3     George Lynch               VAN  26        203.20     103.41898
    ## 4   George McCloud               LAL  30        203.20     102.05820
    ## 5     George Zidek               DEN  23        213.36     119.74829
    ## 6   Gerald Wilkins               ORL  33        198.12     102.05820
    ##                 college country draft_year draft_round draft_number gp  pts reb
    ## 1       Louisiana State     USA       1996           2           42 64  3.9 1.5
    ## 2 Northwestern Oklahoma     USA       1994           2           34  4  3.8 1.3
    ## 3        North Carolina     USA       1993           1           12 41  8.3 6.4
    ## 4         Florida State     USA       1989           1            7 64 10.2 2.8
    ## 5                  UCLA     USA       1995           1           22 52  2.8 1.7
    ## 6 Tennessee-Chattanooga     USA       1985           2           47 80 10.6 2.2
    ##   ast net_rating oreb_pct dreb_pct usg_pct ts_pct ast_pct  season is_undrafted
    ## 1 2.4        0.3    0.042    0.071   0.169  0.487   0.248 1996-97        FALSE
    ## 2 0.3        8.9    0.030    0.111   0.174  0.497   0.043 1996-97        FALSE
    ## 3 1.9       -8.2    0.106    0.185   0.175  0.512   0.125 1996-97        FALSE
    ## 4 1.7       -2.7    0.027    0.111   0.206  0.527   0.125 1996-97        FALSE
    ## 5 0.3      -14.1    0.102    0.169   0.195  0.500   0.064 1996-97        FALSE
    ## 6 2.2       -5.8    0.031    0.064   0.203  0.503   0.143 1996-97        FALSE
    ##   season_start_year      bmi draft_year_numeric draft_round_numeric
    ## 1              1996 25.44000               1996                   2
    ## 2              1996 23.74811               1994                   2
    ## 3              1996 25.04683               1993                   1
    ## 4              1996 24.71727               1989                   1
    ## 5              1996 26.30530               1995                   1
    ## 6              1996 26.00107               1985                   2
    ##   draft_number_numeric
    ## 1                   42
    ## 2                   34
    ## 3                   12
    ## 4                    7
    ## 5                   22
    ## 6                   47

``` r
# Check for any remaining NAs
sum(is.na(nba_data_cleaned))
```

    ## [1] 0

``` r
# Save to CSV
write_csv(nba_data_cleaned, 'data/all_seasons_cleaned.csv')
```

# 7. Numerical and graphical summaries

## NUMERICAL INSIGHTS

### Categories with Numerals

``` r
numeric_summary <- nba_data_cleaned %>%
  select(age, player_height, player_weight, gp, pts, reb, ast, 
         net_rating, oreb_pct, dreb_pct, usg_pct, ts_pct, ast_pct, bmi) %>%
  summary()
print(numeric_summary)
```

    ##       age        player_height   player_weight          gp       
    ##  Min.   :18.00   Min.   :160.0   Min.   : 60.33   Min.   : 1.00  
    ##  1st Qu.:24.00   1st Qu.:193.0   1st Qu.: 90.72   1st Qu.:31.00  
    ##  Median :26.00   Median :200.7   Median : 99.79   Median :57.00  
    ##  Mean   :27.05   Mean   :200.6   Mean   :100.26   Mean   :51.15  
    ##  3rd Qu.:30.00   3rd Qu.:208.3   3rd Qu.:108.86   3rd Qu.:73.00  
    ##  Max.   :44.00   Max.   :231.1   Max.   :163.29   Max.   :85.00  
    ##       pts              reb              ast           net_rating      
    ##  Min.   : 0.000   Min.   : 0.000   Min.   : 0.000   Min.   :-250.000  
    ##  1st Qu.: 3.600   1st Qu.: 1.800   1st Qu.: 0.600   1st Qu.:  -6.400  
    ##  Median : 6.700   Median : 3.000   Median : 1.200   Median :  -1.300  
    ##  Mean   : 8.213   Mean   : 3.558   Mean   : 1.825   Mean   :  -2.226  
    ##  3rd Qu.:11.500   3rd Qu.: 4.700   3rd Qu.: 2.400   3rd Qu.:   3.200  
    ##  Max.   :36.100   Max.   :16.300   Max.   :11.700   Max.   : 300.000  
    ##     oreb_pct          dreb_pct         usg_pct           ts_pct      
    ##  Min.   :0.00000   Min.   :0.0000   Min.   :0.0000   Min.   :0.0000  
    ##  1st Qu.:0.02100   1st Qu.:0.0960   1st Qu.:0.1490   1st Qu.:0.4820  
    ##  Median :0.04000   Median :0.1305   Median :0.1810   Median :0.5250  
    ##  Mean   :0.05407   Mean   :0.1406   Mean   :0.1846   Mean   :0.5131  
    ##  3rd Qu.:0.08300   3rd Qu.:0.1790   3rd Qu.:0.2170   3rd Qu.:0.5630  
    ##  Max.   :1.00000   Max.   :1.0000   Max.   :1.0000   Max.   :1.5000  
    ##     ast_pct            bmi       
    ##  Min.   :0.0000   Min.   :18.93  
    ##  1st Qu.:0.0660   1st Qu.:23.72  
    ##  Median :0.1030   Median :24.78  
    ##  Mean   :0.1316   Mean   :24.85  
    ##  3rd Qu.:0.1790   3rd Qu.:25.91  
    ##  Max.   :1.0000   Max.   :34.83

*Player Biometrics*:

The average height of a player across all seasons is roughly 200.56 cm
(~6’7”), and the average weight is 100.26 kg (~221 lbs). The heights
range from a minimum of 160.02 cm up to 231.14 cm.

*Age*:

The average age of players is 27 years old, with the oldest recorded age
in the dataset being 44.

*Scoring (pts)*:

The average points per game (PPG) for a player in a season is 8.21.
However, there’s a large variance ranging from 0 PPG up to a maximum of
36.1 PPG.

*Efficiency (ts_pct)*:

The median True Shooting Percentage (which accounts for 2-pointers,
3-pointers, and free throws) is 52.5%

*Efficiency (ast_pct)*:

The median assisted field goals Percentage is 10.30%

``` r
# Find the number of unique categories for all text/character columns
unique_counts <- nba_data_cleaned %>%
  summarise(across(where(is.character), n_distinct))

# View the result
print(unique_counts)
```

    ##   player_name team_abbreviation college country draft_year draft_round
    ## 1        2551                36     355      82         48           9
    ##   draft_number season
    ## 1           76     27

``` r
frequent_name <- nba_data_cleaned %>%
  count(player_name, sort = TRUE)
# print Top-3
print(head(frequent_name, 3))
```

    ##      player_name  n
    ## 1   Vince Carter 22
    ## 2  Dirk Nowitzki 21
    ## 3 Jamal Crawford 20

*player_name*:

There are 2551 unique players in this dataset. The most frequent player
is *Vince Carter*, appearing in 22 different seasons, one of the longest
playing players in the dataset.

``` r
frequent_year <- nba_data_cleaned %>%
  count(draft_year, sort = TRUE)
# print Top-3
print(head(frequent_year, 3))
```

    ##   draft_year    n
    ## 1  Undrafted 2358
    ## 2       1998  454
    ## 3       2003  435

*draft_year*:

The most frequent label is “Undrafted” (2,358 times), this could be
indicative of undrafted signings or entries before 1995.

### Categories with Description

#### Countries

``` r
# Count how many records belong to each country and sort from highest to lowest
country_summary <- nba_data_cleaned %>%
  count(country, sort = TRUE)
# print Top-10
print(head(country_summary, 10))
```

    ##      country     n
    ## 1        USA 10721
    ## 2     Canada   205
    ## 3     France   190
    ## 4  Australia   100
    ## 5      Spain    93
    ## 6     Brazil    86
    ## 7   Slovenia    76
    ## 8     Turkey    76
    ## 9    Croatia    72
    ## 10    Serbia    70

``` r
# show this in bar chart- Country 
# For the ggplot: reorder the countries by 'n' (the count) for the bars to be sorted
  nba_data_cleaned %>%
    count(country, sort = TRUE) %>%
      head(10) %>%
        ggplot(aes(x = reorder(country, n), y = n)) +
        geom_col(fill = "steelblue") +  # Use a solid color for the bars
        
        labs(title = "Top 10 Countries by NBA Player Seasons",
             x = "Country",
             y = "Number of Player Seasons") +
        theme_minimal()
```

![](nba_performance_analysis_files/figure-gfm/unnamed-chunk-15-1.png)<!-- -->

*Country*:

There are 82 unique countries represented. The USA accounts for major
portion with 10,721 entries,  
followed by international growth over the years

#### Colleges

``` r
# Do the same for the top 10 colleges
college_summary <- nba_data_cleaned %>%
  count(college, sort = TRUE)
# print Top-10
print(head(college_summary, 10))
```

    ##           college    n
    ## 1            None 1854
    ## 2        Kentucky  447
    ## 3            Duke  410
    ## 4  North Carolina  355
    ## 5            UCLA  318
    ## 6         Arizona  293
    ## 7          Kansas  289
    ## 8     Connecticut  235
    ## 9        Michigan  197
    ## 10        Florida  193

``` r
# 
# Start the ggplot: reorder the college by 'n' (the count) so the bars are sorted
  nba_data_cleaned %>%
    count(college, sort = TRUE) %>%
      head(10) %>%
        ggplot(aes(x = reorder(college, n), y = n)) +
        geom_col(fill = "darkorange") +  # Use a solid color for the bars
        
        labs(title = "Top 10 Colleges by NBA Player Seasons",
             x = "College",
             y = "Number of Player Seasons") +
        theme_minimal()
```

![](nba_performance_analysis_files/figure-gfm/unnamed-chunk-16-1.png)<!-- -->

*College*:

There are 356 distinct colleges. The most frequent source of players is
Kentucky, appearing 447 times.

## GRAPHICAL INSIGHTS

### Performance Matrics

``` r
nba_data_cleaned %>%
  select(pts, reb, ast, gp) %>%
  
  # Reshape the data from 'wide' to 'long' format
  # This makes it easy for ggplot to group them into separate panels
  pivot_longer(cols = everything(), 
               names_to = "Metric", 
               values_to = "Value") %>%
  
  # Create the ggplot
  ggplot(aes(x = Value, fill = Metric)) +
  
  # Use a histogram with 30 bins for the distributions
  geom_histogram(bins = 30, color = "white", alpha = 0.8) +
  
#I did a Google search and found facet wrap
  #  facet wrap creates the 2x2 grid (scales="free" ensures each plot has its own x-axis range)
  facet_wrap(~ Metric, scales = "free") +
  
  # Apply formatting and clean labels
  theme_minimal() +
  labs(title = "Distribution of Key Performance Metrics",
       subtitle = "Comparing per Game-  Points, Rebounds, Assists, and Games Played",
       x = "Value",
       y = "Count") +
  
  # No legend since the facet titles already tell us which is which
  theme(legend.position = "none")
```

![](nba_performance_analysis_files/figure-gfm/unnamed-chunk-17-1.png)<!-- -->

*Games Played (gp)*:

A right-skewed distribution. Many players play nearly an entire 82-game
season, while others play very few games.

*PTS, REB, and AST*:

A left-skewed distribution (a long tail to the right). A majority of
players average low single digits, while a small handful of superstars
trail off into the 20s and 30s.

### Physical Attributes Matrics

``` r
nba_data_cleaned %>%
  select(age, player_height, player_weight, bmi) %>%
  
  # Reshape the data from 'wide' to 'long' format
  # This makes it easy for ggplot to group them into separate panels
  pivot_longer(cols = everything(), 
               names_to = "Metric", 
               values_to = "Value") %>%
  
  # Create the ggplot
  ggplot(aes(x = Value, fill = Metric)) +
  
  # Use a histogram with 30 bins for the distributions
  geom_histogram(bins = 30, color = "white", alpha = 0.8) +
  
  # Facet wrap creates the 2x2 grid (scales="free" ensures each plot has its own x-axis range)
  facet_wrap(~ Metric, scales = "free") +
  
  # Apply formatting and clean labels
  theme_minimal() +
  labs(title = "Distribution of Key Physical Metrics",
       subtitle = "Comparing by Age, Height, Weight and BMI",
       x = "Value",
       y = "Count") +
  
  # Hide the legend since the facet titles already tell us which is which
  theme(legend.position = "none")
```

![](nba_performance_analysis_files/figure-gfm/unnamed-chunk-18-1.png)<!-- -->

*Age (age)*:

This is a classic left-skewed distribution. The bulk of players are
between 23 and 27 years old.  
The sharp drop-off after age 30 visually highlights how physically
demanding the league is leaving only a thin “tail” of players in their
late 30s.

*Height (player_height) & Weight (player_weight)*:

These both roughly follow a normal distribution, but they are heavily
shifted compared to the general population. The peak height is right
around 200cm (approx. 6’7”).

*BMI (bmi)*:

The BMI distribution is also a tightly clustered bell curve, generally
peaking around 24-26.  
This indicates that while NBA players are extraordinarily tall, their
weight-to-height ratio is relatively standard and well-maintained across
the league. The BMI for NBA players is likely driven by muscle mass
rather than fat but theoretical BMI does not distinguish this.

# 8. Relationships between variables

## Scatterplots with trend lines

``` r
nba_data_cleaned %>%
  # Filter the draft_round down to the 2 main categories
  filter(draft_round %in% c("1", "Undrafted")) %>%
  
  # Select the continuous variables and our grouping category
  select(pts, draft_round, player_height, usg_pct, ts_pct) %>%
  
  # pivot the continuous predictor variables into 'long' format
  pivot_longer(cols = c(player_height, usg_pct, ts_pct), 
               names_to = "Predictor", 
               values_to = "Predictor_Value") %>%
  
  #make the scatterplot
  ggplot(aes(x = Predictor_Value, y = pts)) +
  
  # Add the semi-transparent scatter points to handle dense overplotting
  geom_point(alpha = 0.2, color = "lightblue") +
  
  # Add the smooth trend line (method = "loess" creates a non-linear curve)
  geom_smooth(method = "loess", color = "red", linewidth = 0.5, se = FALSE) +
  
  # Grid to create the 3x3 layout
  # Rows = Draft Round, Columns = The 3 different continuous variables
  facet_grid(draft_round ~ Predictor, scales = "free_x") +
  
  #I did a Google search for clean theme
  # Apply clean theme
  theme_bw() +
  labs(title = "Scatterplots of Points vs. Player Height, Usage, and True Shooting",
       subtitle = "Faceted by Draft Round, with LOESS smooth trend lines",
       x = "Predictor Value",
       y = "Points Per Game (pts)") +
  
  # Make the panel headers bold for readability
  theme(strip.text = element_text(face = "bold", size = 10))
```

    ## `geom_smooth()` using formula = 'y ~ x'

![](nba_performance_analysis_files/figure-gfm/unnamed-chunk-19-1.png)<!-- -->

**Observations and insights about NBA scoring**

*1. Points vs. Usage Percentage (usg_pct)*

<u>The Trend:</u> This is by far the strongest relationship in the
dataset. Across all draft rounds, the red smooth trend line shoots
diagonally up and to the right. Usage Percentage measures how many of a
team’s plays a player uses while on the floor. players who use more
possessions score more points.

<u>Draft Differences:</u> Look at the top-right corner of the usg_pct
plots. The 1st Round panel has far more data points clustered at the
extreme high end (Usage \> 0.30 and Points \> 25). First-rounders are
much more likely to become “franchise stars” who dominate the ball
compared to 2nd rounders or undrafted players.

*2. Points vs. True Shooting Percentage (ts_pct)*

<u>The Trend:</u> True shooting combines 2-pointers, 3-pointers, and
free throws into a single efficiency metric. The trend line shows a
positive correlation—more efficient players tend to score more points.
However, the line drops off or flattens at the extreme high end of
ts_pct (around 0.70+).

Falttening of this curve–\> It means Players with incredibly high True
Shooting percentages are usually “role players” who only take a few,
very high-percentage shots per game (like dunks), so their total points
stay relatively low.

*3. Points vs. Player Height (player_height)*

<u>The Trend:</u> The red line is almost perfectly flat across both
draft rounds. This indicates there is virtually zero correlation between
a player’s height and how many points they score per game. Note that
this is after controlling for position of the role who score more points
despite being shorter suggesting that the playing style matters more
than height.

The reason –\> While one have to be tall to play in the NBA, guards who
are relatively shorter are often the primary scorers, while extreme big
men over 7’1” often act as rebounders and defenders rather than volume
scorers, balancing the trend line completely flat.

## Mean by category, with error bars

``` r
#  Calculate the mean and standard error for the categories
summary_stats <- nba_data_cleaned %>%
  # Filter to the 3 main draft categories for a clean chart
  filter(draft_round %in% c("1", "2", "Undrafted")) %>%
  
  # Group by the categorical variable
  group_by(draft_round) %>%
  
  # Calculate mean, standard deviation, count, and standard error (SE)
  summarize(
    mean_pts = mean(pts, na.rm = TRUE),
    sd_pts = sd(pts, na.rm = TRUE),
    n = n(),
    se_pts = sd_pts / sqrt(n)  # Standard Error formula
  ) %>%
  
  # Sort the dataset from highest mean to lowest mean
  arrange(desc(mean_pts))


#  Create the bar chart with error bars
ggplot(summary_stats, aes(x = reorder(draft_round, -mean_pts), y = mean_pts)) +
  
  # Add the solid bars (geom_col automatically uses the y-values provided)
  geom_col(fill = "lightblue", alpha = 0.85) +
  
  # Add the error bars using  calculated Standard Error (SE)
  geom_errorbar(aes(ymin = mean_pts - se_pts, 
                    ymax = mean_pts + se_pts), 
                width = 0.15,        # Controls how wide the "caps" are
                color = "red", 
                linewidth = 0.5) +
  
  # Clean up the theme and labels
  theme_minimal() +
  labs(title = "Mean Points Per Game by Draft Round",
       subtitle = "Error bars represent +/- 1 Standard Error",
       x = "Draft Round",
       y = "Mean Points Per Game (pts)") +
  
  # Make the axis text  larger and bolder 
  theme(axis.text = element_text(size = 11, face = "bold"))
```

![](nba_performance_analysis_files/figure-gfm/unnamed-chunk-20-1.png)<!-- -->

**Observations and insights from Chart and Error Bars**

*The Bars (Mean)*:

The height of each bar represents the average (mean) Points Per Game for
all players in that specific category. Note that 1st Round draft picks
score significantly more points on average than 2nd Round picks or
Undrafted players.

*The Error Bars*:

The small “I-beams” at the top of each bar indicate the Standard Error
(SE) or Confidence Interval.  
They represent the uncertainty around the calculated mean.  
The error bars are small because standard error shrinks as sample size
grows which in our case is 12,000 data records.

## Grouped boxplot

``` r
set.seed(42) # added this as per my research so that the sample is reproducible, the same seed is used in k-means clustering as well.

 nba_data_cleaned %>%

  # Filter to the 3 main draft categories
  filter(draft_round %in% c("1", "2", "Undrafted")) %>%
  
  # Create a new categorical variable: "USA" vs "International"
  mutate(player_origin = ifelse(country == "USA", "USA", "International")) %>%
  
  #  Sample the data to 3000
  sample_n(3000) %>%
  
  # Set up the ggplot (x = categories, y = continuous, color/fill = subgroups)
  ggplot(aes(x = draft_round, y = pts, color = player_origin)) +
  
  # Add the boxplot layer
  geom_boxplot(
    aes(fill = player_origin), # Fill the boxes slightly
    alpha = 0.2,               # Make boxes highly transparent
    outlier.shape = NA,        # Hide default outliers (jitter will draw them)
    position = position_dodge(width = 0.8) # Keep subgroup boxes side-by-side
  ) +
  
  # Add the raw data points using jitter
  geom_jitter(
    position = position_jitterdodge(jitter.width = 0.2, dodge.width = 0.8),
    alpha = 0.4,               # Semi-transparent dots
    size = 1.5                 # Adjust dot size
  ) +
  
  #  Clean up 
  theme_bw() +
  labs(title = "Distribution of Points by Draft Round and Origin",
       subtitle = "Boxplot overlaid with raw jittered data points",
       x = "Draft Round",
       y = "Points Per Game (pts)",
       color = "Player Origin",
       fill = "Player Origin") +
  
  # Make legend and text look clean
  theme(legend.position = "bottom",
        axis.text = element_text(size = 11))
```

![](nba_performance_analysis_files/figure-gfm/unnamed-chunk-21-1.png)<!-- -->

**Observations and insights from Chart and Error Bars**

*Continuous Variable: Points (pts)*

*First Categorical Variable (X-axis): Draft Round (draft_round: 1, 2,
Undrafted)*

*Second Categorical Variable (Color): Player Origin (USA
vs. International)*

<u>Draft Matters:</u>

Round 1:

The median points (center line) is noticeably higher than the other
groups. The distribution also has a much longer upper tail, indicating
that star scorers (20+ PPG) are overwhelmingly first-round picks.

Round 2 & Undrafted:

These distributions are much more compressed towards the bottom (0-10
PPG), reflecting the reality that most players in these categories fill
role-player spots.

International vs. USA:

Similarity: Generally, the distributions for USA and International
players are quite similar within each draft category. This suggests that
once a player makes it to the NBA, their origin is less predictive of
scoring output than their draft status.

International Stars in Round 1: While the medians are close, the jitter
points show a significant number of high-scoring International players
in Round 1, confirming the global reach of top-tier talent.

# 9. Linear model with an interaction

``` r
# Prepare the dataset for regression
model_data <- nba_data_cleaned %>%
  # Filter to the 3 main draft groups
  filter(draft_round %in% c("1", "2", "Undrafted")) %>%
  
  # Rename and convert to a factor so the regression handles it correctly
  mutate(draft_category = factor(draft_round, levels = c("Undrafted", "1", "2")))

# Fit Model 1: Main Effects (No Interaction)
model_1 <- lm(pts ~ usg_pct + draft_category, data = model_data)

# Fit Model 2: Interaction Model
model_2 <- lm(pts ~ usg_pct * draft_category, data = model_data)

# View the detailed statistical output for both models
summary(model_1)
```

    ## 
    ## Call:
    ## lm(formula = pts ~ usg_pct + draft_category, data = model_data)
    ## 
    ## Residuals:
    ##     Min      1Q  Median      3Q     Max 
    ## -60.576  -2.634   0.020   2.857  14.662 
    ## 
    ## Coefficients:
    ##                 Estimate Std. Error t value Pr(>|t|)    
    ## (Intercept)      -6.1662     0.1527  -40.37   <2e-16 ***
    ## usg_pct          65.7205     0.7456   88.14   <2e-16 ***
    ## draft_category1   3.4887     0.1052   33.16   <2e-16 ***
    ## draft_category2   1.0222     0.1198    8.53   <2e-16 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Residual standard error: 4.386 on 12790 degrees of freedom
    ## Multiple R-squared:  0.4692, Adjusted R-squared:  0.4691 
    ## F-statistic:  3768 on 3 and 12790 DF,  p-value: < 2.2e-16

``` r
summary(model_2)
```

    ## 
    ## Call:
    ## lm(formula = pts ~ usg_pct * draft_category, data = model_data)
    ## 
    ## Residuals:
    ##     Min      1Q  Median      3Q     Max 
    ## -40.080  -2.466  -0.017   2.691  17.815 
    ## 
    ## Coefficients:
    ##                         Estimate Std. Error t value Pr(>|t|)    
    ## (Intercept)               2.0261     0.2681   7.556 4.42e-14 ***
    ## usg_pct                  16.4106     1.5354  10.688  < 2e-16 ***
    ## draft_category1          -9.8920     0.3247 -30.463  < 2e-16 ***
    ## draft_category2          -2.8545     0.3780  -7.552 4.59e-14 ***
    ## usg_pct:draft_category1  75.8684     1.7827  42.558  < 2e-16 ***
    ## usg_pct:draft_category2  24.4982     2.1271  11.517  < 2e-16 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Residual standard error: 4.055 on 12788 degrees of freedom
    ## Multiple R-squared:  0.5463, Adjusted R-squared:  0.5462 
    ## F-statistic:  3080 on 5 and 12788 DF,  p-value: < 2.2e-16

``` r
# Compare the two models to see if the Interaction effect is statistically significant
anova(model_1, model_2)
```

    ## Analysis of Variance Table
    ## 
    ## Model 1: pts ~ usg_pct + draft_category
    ## Model 2: pts ~ usg_pct * draft_category
    ##   Res.Df    RSS Df Sum of Sq      F    Pr(>F)    
    ## 1  12790 246076                                  
    ## 2  12788 210306  2     35770 1087.5 < 2.2e-16 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
# using glm and using AIC
# Fit Model 1: Main Effects (No Interaction)
model_1_glm <- glm(pts ~ usg_pct + draft_category, data = model_data)

# Fit Model 2: Interaction Model
model_2_glm <- glm(pts ~ usg_pct * draft_category, data = model_data)
AIC(model_1_glm, model_2_glm)
```

    ##             df      AIC
    ## model_1_glm  5 74145.36
    ## model_2_glm  7 72139.73

**Observations and insights from With and w/o Interaction **

1.  Model 1 (No Interaction)

Findings:It has an R^2 of ~0.469, meaning Usage Percentage and Draft
Category alone explain about 47% of the variance in a player’s Points
Per Game. It confirms that holding usage constant, 1st-rounders score
about 3.5 points more per game than undrafted players.

AIC for this model which is another measure using glm is 74,145.

2.  Model 2 (With Interaction) Findings:

The interaction model is significantly better! The R^2 jumps to ~0.546
(nearly 55%). But this still leaves 45% of the variance unexplained,
meaning there are other factor that exist to account for this 45% of
unknown variance.

The anova(model_1, model_2) with p-value \< 0.001, confirms that the
relationship between Usage and Points genuinely depends on how a player
was drafted. AIC for this model which is another measure using glm is
72,139, which is what we expect i.e., lower than model 1 (no
interaction).

The main Insight from the Interaction Model:

The model reveals a massive difference in efficiency of usage. For an
Undrafted player, a 1-unit increase in Usage Percentage corresponds to a
relatively modest increase in Points Per Game (slope approx 16.4
measured in proportion so 0.164 ).However, for a 1st-Round pick, that
identical 1-unit increase in Usage Percentage corresponds to a big
acceleration in points (slope approx 16.4 + 75.8 = 92.2 measured in
proportion 0.922). Statistically, this proves that giving the ball
(Usage) to a 1st-round draft pick translates into points at a much
higher, steeper rate than giving the same usage to an undrafted player.
so 0.164 points per game for undrafted player v/s 0.922 for a first
round pick player.

``` r
# import  "broom" and "patchwork" libraries
# broom helps add model predictions to data; patchwork combines plots side-by-side
library(broom)
library(patchwork)

# Add the predicted points from our Parallel Model (model_1) to the dataset
model_data <- model_data %>%
  mutate(pred_pts_mod1 = predict(model_1, newdata = .))

# Create Plot 1: Parallel Slopes (Using our manual predictions)
plot_1 <- ggplot(model_data, aes(x = usg_pct, color = draft_category)) +
  # Add the raw scatter points (transparent to prevent overplotting)
  geom_point(aes(y = pts), alpha = 0.2, size = 1) +
  # Draw the parallel lines using the predicted values from Model 1
  geom_line(aes(y = pred_pts_mod1), linewidth = 1.5) +
  # Formatting
  theme_bw() +
  labs(title = "Model 1: No Interaction",
       subtitle = "(Forced Parallel Slopes)",
       x = "Usage Percentage",
       y = "Points Per Game") +
  theme(legend.position = "none") # Hide legend on the left plot

# Create Plot 2: Interaction Effects (ggplot does this automatically!)
plot_2 <- ggplot(model_data, aes(x = usg_pct, y = pts, color = draft_category)) +
  # Add the raw scatter points
  geom_point(alpha = 0.2, size = 1) +
  # geom_smooth with method="lm" automatically calculates independent regression lines!
  geom_smooth(method = "lm", se = FALSE, linewidth = 1.5) +
  # Formatting
  theme_bw() +
  labs(title = "Model 2: Interaction Effects",
       subtitle = "(Different Slopes)",
       x = "Usage Percentage",
       y = "", # Hide y-axis label to keep it clean
       color = "Draft Round")

# Combine them side-by-side using the patchwork package
final_plot <- plot_1 + plot_2

# Display the final image
final_plot
```

![](nba_performance_analysis_files/figure-gfm/unnamed-chunk-23-1.png)<!-- -->

**Observations and insights from the Graphs**

<u>Left Graph (Model 1: No Interaction):</u>

Here, the model forces the lines to be parallel. It assumes that an
increase in usg_pct benefits everyone equally. Here the green line (1st
Round)  
just shifted higher up the Y-axis than the blue line (2nd Round).

<u>Right Graph (Model 2: Interaction Effects):</u>

This is the significantly better model that our ANOVA/AIC with glm test
confirmed. The lines are not parallel. As Usage Percentage moves to the
right, the green line (1st Round) shoots up at a much steeper angle,
proving that 1st-rounders turn high usage into high points much more
efficiently than undrafted players.

The interaction plot (shown above) visually confirms this.

<u>Round 1 (Green Line):</u> Steep upward slope. High usage = High
points.

<u> Round 2/Undrafted (Blue/Orange lines):</u> Much flatter slopes.
Increasing usage yields diminishing returns in points.

This demonstrates why the interaction term is essential: it captures the
different mechanisms by which different types of players contribute to
scoring.

# 10. Logistic regression

Logistic regression provides probability of outcome in terms of binary
yes or no. We will pick Points scored per game (pts) \> 10 pts as
probability measure dependent on Usage Percentage (usg_pct) True
Shooting % (ts_pct) and Games Played (gp) Model glm with family =
binomial. Use Predict() and marginaleffects

``` r
# Install marginaleffects 
library(marginaleffects) 

# Create the binary outcome variable
model_data <- nba_data_cleaned %>%
  # if Points >= 10, 0 otherwise
  mutate(high_scorer = ifelse(pts >= 10, 1, 0)) %>%
  # Keep only the variables we need for the model to keep it clean
  select(high_scorer, usg_pct, ts_pct, gp) %>%
  drop_na()

#  Fit the Logistic Regression Model
log_model <- glm(high_scorer ~ usg_pct + ts_pct + gp, 
                 data = model_data, 
                 family = "binomial")

# view the  summary,  coefficients are in "log-odds"
summary(log_model)
```

    ## 
    ## Call:
    ## glm(formula = high_scorer ~ usg_pct + ts_pct + gp, family = "binomial", 
    ##     data = model_data)
    ## 
    ## Coefficients:
    ##               Estimate Std. Error z value Pr(>|z|)    
    ## (Intercept) -18.974815   0.401839  -47.22   <2e-16 ***
    ## usg_pct      41.451154   0.856578   48.39   <2e-16 ***
    ## ts_pct       12.294560   0.485944   25.30   <2e-16 ***
    ## gp            0.061444   0.001617   38.00   <2e-16 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## (Dispersion parameter for binomial family taken to be 1)
    ## 
    ##     Null deviance: 15989.4  on 12843  degrees of freedom
    ## Residual deviance:  8343.3  on 12840  degrees of freedom
    ## AIC: 8351.3
    ## 
    ## Number of Fisher Scoring iterations: 6

``` r
# using avg_slopes - interpret the coefficients from log_model above using Average Marginal Effects (AME) - from marginal effects package which provides straight fwd probabilities
avg_slopes(log_model)
```

    ## 
    ##     Term Estimate Std. Error    z Pr(>|z|)     S  2.5 %  97.5 %
    ##  gp       0.00634   0.000124 51.0   <0.001   Inf 0.0061 0.00658
    ##  ts_pct   1.26870   0.044948 28.2   <0.001 579.8 1.1806 1.35679
    ##  usg_pct  4.27741   0.044056 97.1   <0.001   Inf 4.1911 4.36376
    ## 
    ## Type: response
    ## Comparison: dY/dX

**Observations and insights from Interpretation of Logistic
coefficients**

*usg_pct*:

1 percentage point increase in usage rate (0.01 units) increases the
probability of scoring 10+ PPG by approximately 0.043 (4.3 percentage
points)

*ts_pct*:

All else constant, higher shooting efficiency increases the probability
of being a double-digit scorer (more than 10 pts) A 1% point increase in
ts_pct (0.01 units) increases the probability of being a double digit
scorer by approx. 0.013 (1.27 percentage points) Calculation: 0.01 ×
1.26870 = 0.01269 ≈ 0.013

*gp*:

For every additional game played in the season, the probability of being
a 10+ point scorer increases by 0.634%.”

``` r
# Using predict() now, check the validity of the logistic model.

model_data <- model_data %>%
  mutate(
    # Get the raw predicted probability (e.g., 0.85 = 85% chance)
    predicted_prob = predict(log_model, type = "response"),
    
    #I assume a player scoring >10 pts 60% of the time is a high scorer
    # Classify as a high scorer (1) if the probability is over 60%
    predicted_class = ifelse(predicted_prob > 0.60, 1, 0)
  )

#  Evaluate Accuracy
# Calculate what percentage of predictions matched the actual outcome
accuracy <- mean(model_data$high_scorer == model_data$predicted_class)
print(paste("Model Accuracy:", round(accuracy * 100, 2), "%"))
```

    ## [1] "Model Accuracy: 85.26 %"

``` r
#  View the Confusion Matrix
# This shows True Positives, True Negatives, False Positives, and False Negatives
table(Actual = model_data$high_scorer, Predicted = model_data$predicted_class)
```

    ##       Predicted
    ## Actual    0    1
    ##      0 8335  473
    ##      1 1420 2616

**Observations and insights from Interpretation of confusion matrix**

*Model Accuracy*

Shows 85.26% confirming that usage, games played and efficiency are
strong predictors of players scoring more than 10 pts in a game.

*Confusion Matrix*

8335 and 2616 in the table above shows the correct guesses (very high)
and the off diagonal numbers 1420, 473 shows the model failed to predict
right players. so 1420 false negatives meaning players who do scrore 10+
points but the model did not predict it. 473 are false positives meaning
players predicted to be high scorers who are not.

``` r
#finally draw ROC curve for the model

library(pROC)

# Create the ROC 
# Input   the actual outcomes and the predicted probabilities from our model_data
roc_obj <- roc(response = model_data$high_scorer, 
               predictor = model_data$predicted_prob)

#    AUC = area under the curve
cat("The Area Under the Curve is:", auc(roc_obj))
```

    ## The Area Under the Curve is: 0.9269163

``` r
#  Draw the ROC Curve using ggroc() 
ggroc(roc_obj, colour = "steelblue", linewidth = 1.5) +
  
  # Add the gray "random guessing" reference line
  geom_abline(intercept = 1, slope = 1, linetype = "dashed", color = "darkgray", linewidth = 1) +
  
  # Format the plot 
  theme_minimal() +
  labs(
    title = "ROC Curve: Predicting 10+ Points Per Game",
    subtitle = paste("Logistic Regression Model AUC =", round(auc(roc_obj), 3)),
    x = "Specificity (1 - False Positive Rate)",
    y = "Sensitivity (True Positive Rate)"
  ) +
  
  #  axis text
  theme(plot.title = element_text(face = "bold", size = 14),
        axis.text = element_text(size = 11))
```

![](nba_performance_analysis_files/figure-gfm/unnamed-chunk-27-1.png)<!-- -->

**Observations and insights from Interpretation of ROC **

*True Positives (sensitivity) -Y Axis*.

The blue line is our logistic regression model.. and it bows well above
the diagonal line, indicating that our model is quite accurate.

*specificity \[X-Axis (1- False Positive Rate)\]*

Means mistakenly predicting a player who has not scored more than 10 pts
per game. The

*AUC -area under curve*

Shows 0.927 which means our model has 92.7% chance of predicting
probability of randomly selected player who scores 10+ pts

# 11. Linear mixed-effects models

One observation to select response variable and predictor variables
based on the NBA data –\> Same player for e.g. LeBron or Kevin Duran
appear multiple times across different seasons. So it will be godd to
select player name (player_name) as random effect variable v/s points
per game (pts) as response variable v/s usage percentage (usg_pct) as
fixed effect variable in the model. Random effect of player is that, it
assumes adjustment for superstar players like Lebron/Durant score more
irrespective of their ages.

``` r
library(lme4)
library(lmerTest)

# *First model*- Random Intercept Model - assumes that age, and usage percentage is same for all players.
# 
mdata <- nba_data_cleaned %>%
  select(pts, usg_pct, age, player_name) %>%
  drop_na() # drop rows that dont have these values


# The (1 | player_name)  to create a unique baseline intercept for each player
mm1 <- lmer(pts ~ usg_pct + age + (1 | player_name), data = mdata)

## Extracting random effects
#We can extract the estimate of the effect of each player on pts scored
#nbhds <- ranef(mm1)$player_name
#nbhds

# *Second Model* - Random Intercept and random slope  - we introduce slope to give an indication that if LeBron/ Durant have 1% increase in usage then they can score more than if that 1% usage was for another player.
# 
# The (usg_pct | player_name)  to create a unique intercept AND a unique usage slope for each player
 mm2 <- lmer(pts ~ usg_pct + age + (usg_pct | player_name), data = mdata, 
                                                            control = lmerControl(optimizer = "bobyqa",
                                                                                  optCtrl = list(maxfun = 100000)))
 
 #Note- added the optimizer = bobyqa since I had issues with convergence (it was negative).This was from the search online for how to tune the model for congergence
 
#Extracting random effects
#We can extract the estimate of the effect of each player on pts scored

#nbhds <- ranef(mm2)$player_name
#nbhds
 #print summaries of both
 summary(mm1)
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: pts ~ usg_pct + age + (1 | player_name)
    ##    Data: mdata
    ## 
    ## REML criterion at convergence: 69866
    ## 
    ## Scaled residuals: 
    ##      Min       1Q   Median       3Q      Max 
    ## -12.1022  -0.4961   0.0337   0.5818   5.8015 
    ## 
    ## Random effects:
    ##  Groups      Name        Variance Std.Dev.
    ##  player_name (Intercept) 13.66    3.696   
    ##  Residual                 9.31    3.051   
    ## Number of obs: 12844, groups:  player_name, 2551
    ## 
    ## Fixed effects:
    ##               Estimate Std. Error         df t value Pr(>|t|)    
    ## (Intercept) -1.930e+00  3.101e-01  1.261e+04  -6.225 4.98e-10 ***
    ## usg_pct      5.416e+01  8.203e-01  1.274e+04  66.023  < 2e-16 ***
    ## age         -5.504e-02  8.853e-03  1.270e+04  -6.217 5.21e-10 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##         (Intr) usg_pc
    ## usg_pct -0.634       
    ## age     -0.847  0.215

``` r
 summary(mm2)
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: pts ~ usg_pct + age + (usg_pct | player_name)
    ##    Data: mdata
    ## Control: lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 1e+05))
    ## 
    ## REML criterion at convergence: 65556.2
    ## 
    ## Scaled residuals: 
    ##     Min      1Q  Median      3Q     Max 
    ## -6.8355 -0.5259 -0.0101  0.5692  4.5038 
    ## 
    ## Random effects:
    ##  Groups      Name        Variance Std.Dev. Corr  
    ##  player_name (Intercept)   34.854  5.904         
    ##              usg_pct     2076.219 45.566   -0.97 
    ##  Residual                   6.342  2.518         
    ## Number of obs: 12844, groups:  player_name, 2551
    ## 
    ## Fixed effects:
    ##               Estimate Std. Error         df t value Pr(>|t|)    
    ## (Intercept)   -1.14316    0.28866 5573.15283  -3.960 7.58e-05 ***
    ## usg_pct       44.43177    1.27763 2074.65047  34.777  < 2e-16 ***
    ## age           -0.02486    0.00715 9574.09295  -3.477 0.000509 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##         (Intr) usg_pc
    ## usg_pct -0.727       
    ## age     -0.756  0.137

``` r
 # Compare Models using anova as it is very compact format and needs only one line of code v/s the excercises in the classroom.
 anova(mm1, mm2)
```

    ## Data: mdata
    ## Models:
    ## mm1: pts ~ usg_pct + age + (1 | player_name)
    ## mm2: pts ~ usg_pct + age + (usg_pct | player_name)
    ##     npar   AIC   BIC logLik -2*log(L)  Chisq Df Pr(>Chisq)    
    ## mm1    5 69867 69904 -34928     69857                         
    ## mm2    7 65560 65613 -32773     65546 4310.3  2  < 2.2e-16 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

**Observations and insights from Interpretation of both models**

*Model 1: Random Intercept Model*

In the first model, we assume that every player has a different baseline
for scoring (some players are naturally 20-point scorers, others are
5-point scorers). However, we assume that the effect of aging and usage
on points is the same across all players.

*Model 2: Random Intercept and Random Slope Model*

In the second model, we allow the baseline to vary for each player, but
we also allow the slope of usg_pct to vary for each player. Model
Convergence: The initial model encountered convergence issues, which
were resolved by using the bobyqa optimizer with increased iterations
(maxfun = 100,000).

*Random Effects Variance*

The usage_pct slope variance of 2076.22 is huge, which proves that
players differ significantly in how they convert usage percentage into
points. The strong negative correlation of-0.97 between random
intercepts and slopes shows a pattern- players who already score at high
baselines (superstars) show diminishing returns from increased usage,
while role players gain more points per unit increase in usage when
given opportunities. This suggests that superstars may already be
operating near their scoring ceiling. Note that I had the convergence
challenge and the fine tuning that was needed to use bobyqa optimizer.
So this correlation of -0.97 should be interpreted with caution.

*Fixed Effects Estimate*

The fixed effect of usg_pct dropped from 54.16 (Model 1) to 44.43 (Model
2) because Model 2 accounts for player specific variation in how usage
translates to points. The negative coefficient for age shows that
holding usage and player identity constant, players score slightly fewer
points as they get older (but this effect weakened in Model 2 from
-0.055 to -0.025).

The ANOVA Output Model 2 is superior to model 1 because of AIC
improvement (69867 to 65560). This confirms the superstar scoring
ability varies by player - usage does not scale linearly for all
players.

``` r
#Draw a bar chart of the top and bottom players by random effect


# Extract the random intercepts from our previously fitted Model 1 (mm1)
# ranef() isolates the unique player baselines
# 
player_effects <- ranef(mm1)$player_name %>%
  
  # Convert the rownames (Player Names) into an actual column
  rownames_to_column(var = "player_name") %>%
  
  # Rename the default column name to Intercept
  rename(random_intercept = `(Intercept)`) %>%
  
  # Sort from highest intercept to lowest
  arrange(desc(random_intercept))

#  Use the absolute top and bottom 10 players
top_10 <- head(player_effects, 10)
bottom_10 <- tail(player_effects, 10)

# Combine them into one dataset for plotting
plot_data <- bind_rows(top_10, bottom_10) %>%
  
  # Create a logical column so ggplot knows how to color them (Blue for +, Red for -)
  mutate(is_positive = random_intercept > 0)

# Create the horizontal bar chart
ggplot(plot_data, aes(x = reorder(player_name, random_intercept), y = random_intercept)) +
  
  # Add the bars and map the fill color to our logical column
  geom_col(aes(fill = is_positive), width = 0.7) +
  
  # Flip the axes so player names are easily readable on the Y-axis
  coord_flip() +
  
  # Manually set the colors to match standard +/- reporting
  scale_fill_manual(values = c("TRUE" = "steelblue", "FALSE" = "firebrick")) +
  
  # Add a strong zero line down the middle
  geom_hline(yintercept = 0, color = "black", linewidth = 1) +
  
  # Format the chart 
  theme_minimal() +
  labs(
    title = "Top & Bottom 10 Players by Random Effect",
    subtitle = "Baseline Scoring Ability (Adjusted for Age and Usage Percentage)",
    x = "Player Name",
    y = "Random Intercept (Points Above/Below Average)"
  ) +
  
  # Remove the  TRUE/FALSE legend
  theme(legend.position = "none",
        axis.text.y = element_text(face = "bold", size = 10))
```

![](nba_performance_analysis_files/figure-gfm/unnamed-chunk-29-1.png)<!-- -->

**Observations and insights from Interpretaion of the bar chart**

In a mixed-effects model, the Random Intercept represents a player’s
baseline scoring ability, independent from how old they are or how high
their usage percentage is.

The Blue Bars (Top 10): Players like Kevin Durant, and LeBron James are
at the top. This model confirms that even if you gave a perfectly
average NBA player the exact same high usage percentage at the exact
same age, they still would not score nearly as many points as these
superstars. These best/elite players have a baseline scoring effect that
guarantees them an extra 5 to 7 points per game simply because of who
they are.

The Red Bars (Bottom 10): These are players who score significantly
fewer points than expected given their age and usage rate. Often,
players with massive negative intercepts are either extreme defensive
specialists who don’t shoot, or highly inefficient offensive players.

``` r
# use the predict to check the accuracy of model
# 
# Install the metrics package to  calculate MAE and RMSE
# added knitr so we can export html cleanly (without this html generation runs into errors)
library(Metrics)
library(knitr)

model_data <- nba_data_cleaned %>%
  select(pts, usg_pct, age, player_name) %>%
  drop_na()
# Re-Add the predictions from both models directly into  dataset
model_data <- model_data %>%
  mutate(
    # Predict points using Model 1 (Random Intercept only)
    pred_pts_mod1 = predict(mm1),
    
    # Predict points using Model 2 (Random Intercept + Random Slope)
    pred_pts_mod2 = predict(mm2)
  )

# View a side-by-side comparison of Actual vs. Predicted for the top and bottom 10 players

model_data %>%
  select(player_name, pts, pred_pts_mod1, pred_pts_mod2) %>%
  arrange(desc(pts)) %>%  
  
  # Grab rows 1 through 10, AND the last 10 rows
  slice(1:10, (n() - 9):n()) %>% 
  
  # Print all 20 rows to the console
kable(n = 20)
```

| player_name        |  pts | pred_pts_mod1 | pred_pts_mod2 |
|:-------------------|-----:|--------------:|--------------:|
| James Harden       | 36.1 |    29.6088672 |    37.4173322 |
| Kobe Bryant        | 35.4 |    27.7937435 |    32.6373050 |
| James Harden       | 34.3 |    27.3874617 |    32.4813015 |
| Joel Embiid        | 33.1 |    26.6162938 |    28.6329855 |
| Allen Iverson      | 33.0 |    27.6649679 |    30.8327104 |
| Luka Doncic        | 32.4 |    27.2627836 |    29.7392436 |
| Damian Lillard     | 32.2 |    26.7579251 |    30.8043639 |
| Tracy McGrady      | 32.1 |    22.5447605 |    28.2068978 |
| Kevin Durant       | 32.0 |    28.2342939 |    31.0502144 |
| Stephen Curry      | 32.0 |    26.0947243 |    30.7317731 |
| Jon Teske          |  0.0 |     0.8550013 |     1.7272733 |
| Jordan Bell        |  0.0 |    -3.5083799 |    -0.0705300 |
| Jordan Goodwin     |  0.0 |     6.8274962 |     2.3979996 |
| Sam Dekker         |  0.0 |    -1.9711807 |    -0.2996385 |
| Trayvon Palmer     |  0.0 |    -0.2213853 |     0.1766521 |
| Sterling Brown     |  0.0 |     0.6741721 |     0.5479509 |
| Michael Foster Jr. |  0.0 |    -1.2286822 |    -0.2525395 |
| Deonte Burton      |  0.0 |     1.0446788 |     2.5557932 |
| Frank Jackson      |  0.0 |     9.2480580 |     6.8234889 |
| Alondes Williams   |  0.0 |     1.8212667 |     3.2099872 |

``` r
# Calculate the Mean Absolute Error (MAE)
# "On average, how many points per game was our prediction off by?"
mae_mod1 <- mae(actual = model_data$pts, predicted = model_data$pred_pts_mod1)
mae_mod2 <- mae(actual = model_data$pts, predicted = model_data$pred_pts_mod2)

cat(" Model 1 MAE:", round(mae_mod1, 2), "points")
```

Model 1 MAE: 2.1 points

``` r
cat(" Model 2 MAE:", round(mae_mod2, 2), "points")
```

Model 2 MAE: 1.73 points

``` r
round(mae_mod1, 2) #points
```

\[1\] 2.1

``` r
round(mae_mod2, 2) #points
```

\[1\] 1.73

``` r
#Calculate the Root Mean Squared Error (RMSE)
# (regression accuracy; lower is  better)
rmse_mod1 <- rmse(actual = model_data$pts, predicted = model_data$pred_pts_mod1)
rmse_mod2 <- rmse(actual = model_data$pts, predicted = model_data$pred_pts_mod2)

cat(" Model 1 RMSE:", round(rmse_mod1, 2), "points")
```

Model 1 RMSE: 2.8 points

``` r
cat(" Model 2 RMSE:", round(rmse_mod2, 2), "points")
```

Model 2 RMSE: 2.27 points

``` r
round(rmse_mod1, 2) #points
```

\[1\] 2.8

``` r
round(rmse_mod2, 2) #points
```

\[1\] 2.27

**Observations and insights from Interpretation of predict()**

*Accuracy*

Accuracy of the mixed effects model is High because a mixed-effects
model uses the baseline ability of each specific player, the average
error (MAE) drops to 1.73 from 2.1 points per game.So this means the
model on average is off by 1.73 points per game.

The RMSE for Model 2 (which gives each player a unique “superstar
efficiency” slope) is 2.27 lower than Model 1 of 2.8. This proves that
tracking how a specific player responds to an increase in usage predicts
with higher accruracy than just treating every player’s usage
identically.

So for the Top 10 players (like James Harden’s 36.1 PPG season), the
predictions are high but might slightly underpredict their actual
scoring.

For the Bottom 10 players (who scored 0 PPG), the models predicts a
number very close to 0.

------------------------------------------------------------------------

# 12. Clustering: two methods compared

and comparison/contrasting of the the cluster structures obtained from
each method

Using cluster analysis methods:

1.  Agglomerative Hierarchical Clustering
2.  K-Means: For measuring the distances between players to group them,
    using continuous variables. These variables are part of player’s
    playing style

The following variables are selected for both models:

*player_height and reb which are Rebounds*

*pts -Points and usg_pct - Usage Percentage*

*ast -Assists*

*ts_pct -True Shooting Percentage*

## \* Agglomerative Clustering Method

``` r
library(cluster)   # For silhouette()
library(vegan)     # For vegdist()
library(mclust)    # For later comparison of cluster model


# Preparing the dataset and selecting season 2022-2023, with players  who have at least played 15 games so we select established players.

# Prepare the Data
cluster_data <- nba_data_cleaned %>%
  filter(season == "2022-23", gp > 15) %>%
  # Select the specific continuous variables for playstyle
  select(player_name, player_height, pts, reb, ast, usg_pct, ts_pct) %>%
  # Set player names as row names for visualization tracking
  column_to_rownames("player_name")

# Create the Model Matrix
mat_data <- model.matrix(~ . - 1, data = cluster_data)

# Calculate Gower Distance
gower.dist <- vegdist(mat_data, method = "gower")

# Do  Agglomerative Hierarchical Clustering 
hc_model_gower <- hclust(gower.dist, method = "complete")
```

``` r
# the cut syntax and $upper came through a research online for what is the best way to visualize 
# dendogram for coming up clusters.
plot(cut(as.dendrogram(hc_model_gower), h = 0.5)$upper,
     main = "Dendrogram (Agglomerative, Gower Distance)",
     ylab = "Height",
     xlab = "")

# Add a red line showing where 3 clusters are divided.
abline(h = 0.5, col = "red", lty = 2, lwd = 1.5)
```

![](nba_performance_analysis_files/figure-gfm/unnamed-chunk-32-1.png)<!-- -->

*We divide players into 3 distinct clusters.*

The above Dendrogram is used to look at what are the distinct branches I
can use. I played around with h=0.85 and h=0.5. The dendrogram confirms
three distinct branches. The red line shows the height at which the tree
is cut to produce three clusters, corresponding to the 3 clusters below
of the player types.

The initial choice of 3 clusters is derived mainly from the way
basketball players are divided into different roles they perform: 1.
Primary players who score and pass like point forwards 2. Rebound
players are the tall and big players 3. Wing-men players who defend
periphery and score low volume of points.

If we select less than 3 clusters then it would divide superstars and
everyone else. If we select higher number of clusters then it will
create too many role player groups.  
Hence 3 clusters is an ideal choice to start the clustering analysis.

``` r
k_chosen <- 3
cluster_data$Cluster <- as.factor(cutree(hc_model_gower, k = k_chosen))

# Cluster Sizes and Proportions


print("--- 1. Number of Players in Each Cluster ---")
```

\[1\] “— 1. Number of Players in Each Cluster —”

``` r
cluster_counts <- table(cluster_data$Cluster)
print(cluster_counts)
```

1 2 3 303 64 83

``` r
cat("--- 2. Proportion of Players in Each Cluster ---")
```

— 2. Proportion of Players in Each Cluster —

``` r
cluster_props <- prop.table(cluster_counts)
print(round(cluster_props, 3)) 
```

    1     2     3 

0.673 0.142 0.184

``` r
#  Box Plots Against Each Cluster

# Reshape data for ggplot
long_data <- cluster_data %>%
  rownames_to_column("player_name") %>%
  pivot_longer(cols = c(player_height, pts, reb, ast, usg_pct, ts_pct),
               names_to = "Variable",
               values_to = "Value")

# Create the faceted box plots
box_plots <- ggplot(long_data, aes(x = Cluster, y = Value, fill = Cluster)) +
  geom_boxplot(alpha = 0.7, outlier.shape = 16, outlier.alpha = 0.5) +
  facet_wrap(~ Variable, scales = "free_y") +
  theme_bw() +
  scale_fill_brewer(palette = "Set2") +
  labs(title = "Distribution of Playstyle Variables by Cluster",
       subtitle = "Agglomerative Clustering ",
       x = "Assigned Cluster",
       y = "Variable Value") +
  theme(legend.position = "none")

print(box_plots)
```

![](nba_performance_analysis_files/figure-gfm/unnamed-chunk-35-1.png)<!-- -->

**Observations and insights from Interpretation from Box Plots
(Agglomerative)**

The Proportions: Because we are using Gower distance, there is a one big
cluster of 67.3% of the players—the “average” players and two much
smaller clusters of 14.2% and 18.4% representing other players like pure
centers and high-usage guards.

The Box Plots: Interpretation–\> Cluster 2 has a box plot showing large
values for pts, ast and usg_pct but average player_height, so Cluster 2
is the “Primary Scoring Guards” group.

``` r
#  Silhouette Plot for Each Cluster
# Calculate silhouette object
sil_hc_gower <- silhouette(as.numeric(as.character(cluster_data$Cluster)), gower.dist)

# Plot the silhouette
plot(sil_hc_gower, 
     col = c("#66C2A5", "#FC8D62", "#8DA0CB"), 
     border = NA, 
     main = paste("Silhouette Plot for", k_chosen, "Clusters (Gower)"),
     cex.names = 0.8)
```

![](nba_performance_analysis_files/figure-gfm/unnamed-chunk-36-1.png)<!-- -->

``` r
print(summary(sil_hc_gower)$clus.avg.widths)
```

        1         2         3 

0.3526138 0.3984025 0.1211225

``` r
# Plot of Mean Silhouette Width to Find Optimal 'k'


# Function to calculate average silhouette width for a specific k
calc_sil_width <- function(k) {
  temp_clusters <- cutree(hc_model_gower, k = k)
  temp_sil <- silhouette(temp_clusters, gower.dist)
  return(summary(temp_sil)$avg.width)
}

# Test k values from 2 to 10
k_values <- 2:10
avg_sil_widths <- sapply(k_values, calc_sil_width)

# Combine into a data frame
optimal_k_data <- data.frame(k = k_values, sil_width = avg_sil_widths)

# Create the optimal k plot
optimal_k_plot <- ggplot(optimal_k_data, aes(x = k, y = sil_width)) +
  geom_line(color = "steelblue", linewidth = 1) +
  geom_point(color = "firebrick", size = 3) +
  geom_vline(xintercept = k_values[which.max(avg_sil_widths)], 
             linetype = "dashed", color = "darkgray") +
  scale_x_continuous(breaks = k_values) +
  theme_minimal() +
  labs(title = "Optimal Number of Clusters",
       subtitle = "Determined by Maximum Average Silhouette Width",
       x = "Number of Clusters (k)",
       y = "Average Silhouette Width")

print(optimal_k_plot)
```

![](nba_performance_analysis_files/figure-gfm/unnamed-chunk-37-1.png)<!-- -->

**Observations and insights from Interpretation of Silhouette Plots,
Optimal KPlot **

Positive values -to the right: The player is well-matched to their
cluster. Zero values: The player sits exactly on the border between two
different clusters. Negative values -to the left: The player has likely
been placed in the wrong cluster.

Average Silhouette Width: A score closer to 1 is excellent, while a
score near 0 indicates highly overlapping, bad clusters. We see that the
average width is =0.32 across 3 clusters. It shows to some degree we
have overlapping clusters.

The Optimal KPlot: The line graph is highest for “best” number of
clusters. The highest point on the Y-axis (Average Silhouette Width)
shows that there are 2 clusters  
in this data set. But as explained before we went with 3 clusers to
start with based on the player types. Choosing 2 clusters will render
super stars v/s everyone else which is not a fair classification.

## \* K-Means Clustering Method

From the classroom example, because k-means works by taking means, by
definition it cannot handle factors that have more than 2 levels. So we
have to use Scaling. Because K-Means natively relies on
Euclidean/straight-line distance) rather than Gower distance, it does
not automatically handle variables measured on different scales. Hence
we have to scale the data, player_height, ts_pct . We can use the
scale() function to standardize the data, Z-score scaling before running
the model

``` r
#  K-MEANS CLUSTERING

#  Prepare the Data
cluster_data_km <- nba_data_cleaned %>%
  # Filter to the latest season and remove players with very few games to reduce noise
  filter(season == "2022-23", gp > 15) %>%
  #  same variables used in the Agglomerative method
  select(player_name, player_height, pts, reb, ast, usg_pct, ts_pct) %>%
  # Set player names as row names so they are preserved 
  column_to_rownames("player_name")

# Scale the Data 
#  standardize each column to have a mean of 0 and standard deviation of 1 so that Points and True Shooting Percentage have equal weight.
scaled_data_km <- scale(cluster_data_km)

# Do K-Means Clustering
set.seed(42) # Set a random seed for  K-Means to start randomly
k_chosen <- 3

# Run the K-Means algorithm. 
# nstart = 25 so that it can use 25 different random starting points and then pick the right one.
kmeans_model <- kmeans(scaled_data_km, centers = k_chosen, nstart = 25)

# Attach the resulting cluster assignments to the  dataset
cluster_data_km$Cluster <- as.factor(kmeans_model$cluster)
```

``` r
#  Cluster Sizes and Proportions

print("--- 1. Number of Players in Each Cluster (K-Means) ---")
```

\[1\] “— 1. Number of Players in Each Cluster (K-Means) —”

``` r
# table() counts the raw number of players placed into each of the 3 groups
cluster_counts_km <- table(cluster_data_km$Cluster)
print(cluster_counts_km)
```

1 2 3 201 87 162

``` r
print("--- 2. Proportion of Players in Each Cluster (K-Means) ---")
```

\[1\] “— 2. Proportion of Players in Each Cluster (K-Means) —”

``` r
# prop.table() converts those raw counts into percentages (0 to 1)
cluster_props_km <- prop.table(cluster_counts_km)
print(round(cluster_props_km, 3)) 
```

    1     2     3 

0.447 0.193 0.360

``` r
#  Box Plots Against Each Cluster


# Reshape the data from 'wide' to 'long' format so ggplot can easily create multiple panels
long_data_km <- cluster_data_km %>%
  rownames_to_column("player_name") %>%
  pivot_longer(cols = c(player_height, pts, reb, ast, usg_pct, ts_pct),
               names_to = "Variable",
               values_to = "Value")

# Create the faceted box plots
box_plots_km <- ggplot(long_data_km, aes(x = Cluster, y = Value, fill = Cluster)) +
  # Draw the boxplots, making outliers slightly transparent
  geom_boxplot(alpha = 0.7, outlier.shape = 16, outlier.alpha = 0.5) +
  # Create a separate panel for each variable, allowing the Y-axis to scale naturally
  facet_wrap(~ Variable, scales = "free_y") +
  theme_bw() +
  scale_fill_brewer(palette = "Set1") + # Using a different color palette than Agglomerative
  labs(title = "Distribution of Playstyle Variables by Cluster",
       subtitle = "K-Means Clustering (Scaled Euclidean)",
       x = "Assigned Cluster",
       y = "Variable Value") +
  theme(legend.position = "none") # Hide the redundant legend

# Render the plot
print(box_plots_km)
```

![](nba_performance_analysis_files/figure-gfm/unnamed-chunk-41-1.png)<!-- -->

**Observations and insights from Interpretation from Box Plots
(K-Means)**

The Proportions: We have well distributed clusters with K Means- 44.7%,
19.3% and 36%  
compared to Agglomerative which saw one big cluster with 67% of players.

The Box Plots: Interpretation–\> Cluster 2 has a box plot showing large
values for pts, ast and usg_pct but average player_height, so Cluster 2
is the Primary Scoring group just like we saw for Agglomerative method
of clustering.

``` r
# Silhouette Plot for Each Cluster


# calculate a silhouette score, to use distance matrix. 
# find  Euclidean distances.
dist_matrix_eucl <- dist(scaled_data_km, method = "euclidean")

# Calculate the silhouette object comparing the K-Means assignments against the distance matrix
sil_km <- silhouette(kmeans_model$cluster, dist_matrix_eucl)

# Draw the  silhouette plot
plot(sil_km, 
     col = c("#E41A1C", "#377EB8", "#4DAF4A"), # Custom colors matching 'Set1' palette
     border = NA, 
     main = paste("Silhouette Plot for K-Means (k =", k_chosen, ")"),
     cex.names = 0.8)
```

![](nba_performance_analysis_files/figure-gfm/unnamed-chunk-42-1.png)<!-- -->

``` r
#print("--- 4. Average Silhouette Width PER Cluster (K-Means) ---")
# Print the exact mathematical width for each cluster
print(summary(sil_km)$clus.avg.widths)
```

        1         2         3 

0.2778161 0.2817678 0.2024550

``` r
#  Plot of Mean Silhouette Width to Find Optimal 'k'


# Create a custom function that runs K-Means for a given 'k' and returns the average silhouette width
calc_sil_width_km <- function(k) {
  # Run K-Means for the specific k
  temp_km <- kmeans(scaled_data_km, centers = k, nstart = 25)
  # Calculate silhouette scores
  temp_sil <- silhouette(temp_km$cluster, dist_matrix_eucl)
  # Extract and return just the overall average width
  return(summary(temp_sil)$avg.width)
}

# Test k values from 2 to 10 to see which one performs best mathematically
k_values <- 2:10
# sapply() runs the custom function on every number from 2 to 10 automatically
avg_sil_widths_km <- sapply(k_values, calc_sil_width_km)

# Combine the results into a data frame for plotting
optimal_k_data_km <- data.frame(k = k_values, sil_width = avg_sil_widths_km)

# Create the optimal k plot
optimal_k_plot_km <- ggplot(optimal_k_data_km, aes(x = k, y = sil_width)) +
  geom_line(color = "darkgreen", linewidth = 1) +
  geom_point(color = "black", size = 3) +
  # Add a vertical dashed line exactly where the silhouette width is highest
  geom_vline(xintercept = k_values[which.max(avg_sil_widths_km)], 
             linetype = "dashed", color = "darkgray") +
  scale_x_continuous(breaks = k_values) +
  theme_minimal() +
  labs(title = "Optimal Number of Clusters (K-Means)",
       subtitle = "Determined by Maximum Average Silhouette Width",
       x = "Number of Clusters (k)",
       y = "Average Silhouette Width")

# Render the plot
print(optimal_k_plot_km)
```

![](nba_performance_analysis_files/figure-gfm/unnamed-chunk-43-1.png)<!-- -->

``` r
  #I researched online to find out how to use ggplot with geom_point which would would give a clean distribution
cluster_data_km %>%
  rownames_to_column(var = "player_name") %>%
  
  ggplot(aes(x = usg_pct, y = pts, color = Cluster)) +
  
  # Plot ALL players as dots
  geom_point(size = 2, alpha = 0.7) +
  
  # Label only the anchor players, dont want to print all the players, too messy 
  geom_label(
    data = . %>% filter(player_name %in% c(
      "Giannis Antetokounmpo", "Luka Doncic",
      "Deandre Ayton", "Ja Morant", "P.J. Tucker"
    )),
    aes(label = player_name),
    size = 3,
    nudge_y = 1.5,
    show.legend = FALSE
  ) +
  
  scale_color_manual(
    values = c("1" = "red", "2" = "green3", "3" = "blue"),
    labels = c("1" = "Role Players",
               "2" = "Primary Creators",
               "3" = "Rim Runners")
  ) +
  
  theme_minimal() +
  labs(
    title = "NBA Player Archetypes (2022-23 Season)",
    subtitle = "450 players grouped by playing style",
    x = "Usage (Ball Possession %)",
    y = "Points Per Game",
    color = "Player Type"
  )
```

![](nba_performance_analysis_files/figure-gfm/unnamed-chunk-44-1.png)<!-- -->

**Observations and insights from Interpretation of Silhouette Plots,
Optimal KPlot and Distribution of players in 3 clusters.**

Average Silhouette Width: We see that the average width with K Means
Clustering is =0.25 across 3 clusters. With Agglomerative we saw it is
0.32 so it means K means clustering has more overlapping clusters
because silhoutte width of 0.25 is closer to zero than 0.32 of
agglomerartive clustering.

The Optimal KPlot: The line graph is highest for “best” number of
clusters. The highest point on the Y-axis (Average Silhouette Width)
shows that there are 2 clusters in this data set, which is same
conclusion as Agglomerative method .

Note that the choice to use 3 clusters was deliberate as explained above
with my knowledge of basketball and how players are slotted into
different roles. Statistically or mathematically to arrive at this
conclusion would have been difficult without the knowledge of the game.

## \*Comparisons of Agglomerative and K-means results.

To compare how much two different clustering models converge to the same
conclusion, i.e. on how to group NBA players, calculate the Adjusted
Rand Index (ARI).

The Comparison Metric: Adjusted Rand Index (ARI) measures the similarity
between two different cluster assignments, correcting for the
probability of players being grouped together by random chance.

A score of 1.0 means both methods grouped the exact same players
together perfectly.

A score of 0.0 means the agreement is no better than random guessing

``` r
# Calculate the Adjusted Rand Index
# We compare the Cluster column from our Agglomerative data with the Cluster column from K-Means
ari_score <- adjustedRandIndex(cluster_data$Cluster, cluster_data_km$Cluster)

cat("Adjusted Rand Index between Agglomerative and K-Means:", round(ari_score, 3))
```

Adjusted Rand Index between Agglomerative and K-Means: 0.393

ARI score between 2 clustering methods is 0.393, a moderate score.  
So it means that Agglomerative and K-Means compare the NBA players in a
very different way. This is attributable to Gower v/s Eucledian
distances used between these methods as well as the different cluster
sizes between the two models.

To confirm which clusters the players went to, we add a cross-tabulation
table

``` r
library(ggplot2)

 # I did research online to find how to compare clusters. Used ggplot to compare as a heatmap
tab <- as.data.frame(table(
  Agglomerative = cluster_data$Cluster,
  KMeans = cluster_data_km$Cluster
))

ggplot(tab, aes(x = KMeans, y = Agglomerative, fill = Freq)) +
  geom_tile(color = "white") +
  geom_text(aes(label = Freq)) +
  scale_fill_gradient(low = "lightblue", high = "green") +
  labs(title = "Cluster Comparison Heatmap") +
  theme_minimal()
```

![](nba_performance_analysis_files/figure-gfm/unnamed-chunk-46-1.png)<!-- -->

**Describing and Contrasting the Cluster Models**

Agglomerative is better to find outliers and superstars. It successfully
identified the players who were separated from the rest of the players.
The cross tabulation shows that Cluster 2 is highly stable across both
clustering methods, indicating a well defined and distinct group.

However, Cluster 1 from the agglomerative method is split across KMeans
clusters 1 and 3, suggesting that KMeans identifies additional structure
within this group.

Cluster 3 shows moderate agreement, with most observations aligning but
some overlap.

Overall, this indicates partial consistency between the two methods,
with differences in how cluster boundaries are defined.

K-Means is better at categorizing roles of the players.

### The top 5 players from each K-Means cluster

We now try to list 5 best players from each of the 3 k-means clusters

``` r
# Extract the top 5  players from each K-Means cluster

# group the players using k-means cluster.
top_players_km <- cluster_data_km %>%
  
  # transpose player names
  rownames_to_column(var = "player_name") %>%
  
  # use 3 clusters
  group_by(Cluster) %>%
  
  # Sort players within each cluster by Usage Percentage (highest to lowest)
  arrange(desc(usg_pct), desc(pts)) %>%
  
  # Grab exactly the top 5 players from each group
  slice_head(n = 5) %>%
  
  # Select only the most relevant columns 
  select(Cluster, player_name, pts, reb, ast, usg_pct)

# Print the list
top_players_km %>%
  rename(
    Points = pts,
    Rebounds = reb,
    Assists = ast,
    Usage = usg_pct
  ) %>%
   mutate(across(c(Points, Rebounds, Assists, Usage),
                ~ round(as.numeric(.), 2))) %>%
  knitr::kable(caption = "Top NBA Players by Cluster sorted by Highest Usage")
```

| Cluster | player_name           | Points | Rebounds | Assists | Usage |
|:--------|:----------------------|-------:|---------:|--------:|------:|
| 1       | Duane Washington Jr.  |    7.9 |      1.2 |     2.0 |  0.30 |
| 1       | Bones Hyland          |   11.8 |      2.4 |     3.1 |  0.27 |
| 1       | Cam Thomas            |   10.6 |      1.7 |     1.4 |  0.27 |
| 1       | Kenneth Lofton Jr.    |    5.0 |      2.1 |     0.8 |  0.27 |
| 1       | Talen Horton-Tucker   |   10.7 |      3.2 |     3.8 |  0.25 |
| 2       | Giannis Antetokounmpo |   31.1 |     11.8 |     5.7 |  0.37 |
| 2       | Joel Embiid           |   33.1 |     10.2 |     4.2 |  0.37 |
| 2       | Luka Doncic           |   32.4 |      8.6 |     8.0 |  0.37 |
| 2       | Ja Morant             |   26.2 |      5.9 |     8.1 |  0.34 |
| 2       | Damian Lillard        |   32.2 |      4.8 |     7.3 |  0.33 |
| 3       | Luka Garza            |    6.5 |      2.3 |     0.6 |  0.24 |
| 3       | Jaren Jackson Jr.     |   18.6 |      6.8 |     1.0 |  0.24 |
| 3       | Naz Reid              |   11.5 |      4.9 |     1.1 |  0.24 |
| 3       | Deandre Ayton         |   18.0 |     10.0 |     1.7 |  0.23 |
| 3       | Jonas Valanciunas     |   14.1 |     10.2 |     1.8 |  0.23 |

Top NBA Players by Cluster sorted by Highest Usage

**Conclusion about Archetype Basketball Players**

K-Means successfully identified functional basketball roles, referring
to the table above of top 5 players from each cluster, we can conclude
the following about the type of players corresponding to each cluster:

*Cluster 1 – Role Players, Low-to-Mid Usage (SHOWN AS RED DOTS IN THE
PLOT ABOVE)*

This cluster represents role players who have offensive roles but not
primary responsibilities

Usage- Medium ~0.25–0.30 Scoring: Low to moderate 5–12 PPG pts per game
Names: Duane Washington Jr., Bones Hyland, Cam Thomas, Talen
Horton-Tucker, Kenneth Lofton Jr.

*Cluster 2 – Primary Creators - Elite High-Usage Superstars (SHOWN AS
GREEN DOTS IN THE PLOT ABOVE)*

This cluser represents Superstars, play makers through high assists,
offensive players, with strong rebounds

Usage: Very high ~0.33–0.37 Scoring- Elite 26–33 pts per game Names:
Giannis Antetokounmpo, Luka Doncic, Ja Morant

*Cluster 3 – Rim Runners, Low-Usage Contributors (SHOWN AS BLUE DOTS IN
THE PLOT ABOVE)*

This cluser represents Rim Runner, complimentary players, low assists
and good rebounds.

Usage- Low ~0.23–0.24 Scoring- Moderate 6–18 pts per game Names- Deandre
Ayton, Jonas Valanciunas, Jaren Jackson Jr., Naz Reid, Luka Garza

# Declaration of Generative AI

I acknowledge the use of gemini.google.com to generate materials for
background research and independent study and/or that I have adapted to
include within the work submitted for assessment. I confirm that all use
of AI content is acknowledged and referenced appropriately.

The following parts of my project used Gemini and google searches

1.  Suggestions to use bobqa for convergence for k-means cluster
    analysis
2.  Suggestion and code generation for heatmap to compare the two
    clustering methods: agglomerative and k-means
3.  A plot of 3 clusters using k-means method to graphically represent
    450 players for clarity
4.  Suggestions for including some of the formatting code to work with
    html and pdf knitting
5.  On some of the graphs using ggplot, the suggested code from Gemini
    was used
6.  In general, whenever I ran into compilation errors, I searched on
    google to find solutions
